"""State what must hold between values, beside the fields (``rules``).

The data model states three kinds of thing, and together they are the graph that
checks a configuration before a run:

- a parameter: a field, with its unit, its limits and ``read_when``;
- a calculation: a value worked out from others (``value_uses``);
- a rule: one line of condition and one sentence for the user.

The rules stand in ``supy.data_model.rules`` as data, one file for each subject
(``core.rule_file``). This module says what a rule is and how it is judged.

Whoever adds a rule states nothing about order or about other rules. A rule is
judged in the runs that use all its values, and every rule is judged, whatever
the others give. Only a value that is itself missing or unusable holds a rule back
(``supy.data_model.validation.rule_check``).
"""

from __future__ import annotations

import ast
from collections.abc import Callable, Mapping, Sequence
from dataclasses import dataclass, field
from decimal import ROUND_CEILING, ROUND_FLOOR, Context, Decimal
from functools import cached_property
from itertools import permutations
import math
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
    ast.In: lambda value, numbers: any(_equal(value, number) for number in numbers),
})
#: ``x is one of 1, 2``, or ``x is 1``. Names of methods are read by ``Choice``.
_NUMBER = r"-?\d+(?:\.\d+)?"
_ONE_OF = re.compile(rf"(.+?) is (?:one of )?({_NUMBER}(?:, {_NUMBER})*)")
#: Stands for every entry of a list, as in ``height[i + 1] > height[i]``.
_EACH = "i"
_COMBINE: Mapping[type, Callable[[float, float], float]] = MappingProxyType({
    ast.Add: operator.add,
    ast.Sub: operator.sub,
    ast.Mult: operator.mul,
})


def _names(node: ast.AST) -> tuple[str, ...]:
    """Return the values that one side of a condition names, in order."""
    if isinstance(node, ast.Tuple):  # The numbers of ``is one of``.
        return ()
    if isinstance(node, ast.BinOp) and type(node.op) in _COMBINE:
        return tuple(dict.fromkeys((*_names(node.left), *_names(node.right))))
    if isinstance(node, ast.Constant) and type(node.value) in {int, float}:
        return ()
    if isinstance(node, (ast.Name, ast.Attribute)):
        parts = ast.unparse(node)
        if parts == _EACH:
            raise ValueError(f"{_EACH!r} stands only inside brackets")
        if parts.replace(".", "").replace("_", "").isalnum():
            return (parts,)
    if isinstance(node, ast.Subscript):
        _offset(node.slice)
        return _names(node.value)
    said = f"{ast.unparse(node)!r} is no value, number, sum or product"
    if isinstance(node, ast.BinOp) and isinstance(node.op, ast.Div):
        said += "; instead of a / b < c write a < c * b"
    elif isinstance(node, ast.Call):
        said += "; what needs more is a calculated value (value_uses)"
    raise ValueError(said)


def _offset(entry: ast.expr) -> tuple[bool, int]:
    """Read what stands in brackets: whether it moves with ``i``, and the number."""
    text = ast.unparse(entry).replace(" ", "")
    found = re.fullmatch(r"(i)?(?:(?:^|\+)(\d+))?", text)
    if not text or found is None:
        raise ValueError(f"[{text}] is not [0], [1] and so on, [i], or [i + 1]")
    return bool(found[1]), int(found[2] or 0)


def _entries(node: ast.AST) -> tuple[tuple[str, bool, int], ...]:
    """Return the entries of lists in one side: the list, and what is in brackets."""
    return tuple(
        (ast.unparse(part.value), *_offset(part.slice))
        for part in ast.walk(node)
        if isinstance(part, ast.Subscript)
    )


def _worked_out(node: ast.AST, values: Mapping[str, Any], at: int = 0) -> Any:
    if isinstance(node, ast.Tuple):
        return ast.literal_eval(node)
    if isinstance(node, ast.BinOp):
        sides = (
            _worked_out(node.left, values, at),
            _worked_out(node.right, values, at),
        )
        return _COMBINE[type(node.op)](*sides)
    if isinstance(node, ast.Constant):
        return node.value
    if isinstance(node, ast.Subscript):
        moves, offset = _offset(node.slice)
        return values[ast.unparse(node.value)][offset + at * moves]
    return values[ast.unparse(node)]


def _shown(number: float, digits: int, side: str | None = None) -> str:
    """Write *number* as it is where that is short, else rounded.

    With *side*, ``ROUND_FLOOR`` or ``ROUND_CEILING``, never to the other side of it.
    """
    exact = f"{number:.15g}"
    crossed = {
        ROUND_FLOOR: float(exact) > number,
        ROUND_CEILING: float(exact) < number,
    }
    if len(exact) <= 7 and not crossed.get(side):
        return exact
    digits = max(digits, len(str(int(abs(number)))))
    if side is not None and math.isfinite(number):
        rounded = Context(prec=digits, rounding=side).create_decimal(Decimal(number))
        number = float(rounded)
    return f"{number:.{digits}g}"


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
        if one_of := _ONE_OF.fullmatch(text):
            text = f"{one_of[1]} in ({one_of[2]},)"
        elif re.search(r"\bin\b", text):
            raise ValueError(f"{text!r}: say 'is one of' and the numbers")
        try:
            tree = ast.parse(text, mode="eval").body
        except SyntaxError as error:
            raise ValueError(f"{text!r} cannot be read: {error.msg}") from None
        if (
            not isinstance(tree, ast.Compare)
            or len(tree.ops) != 1
            or type(tree.ops[0]) not in _COMPARE
        ):
            raise ValueError(
                f"{text!r} is not one comparison with <, <=, >, >=, == or 'is one "
                "of'; two "
                "conditions that both have to hold are two rules"
            )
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
    def limit(self) -> float | None:
        """The number that one value is held against; None for any other condition."""
        one_value = isinstance(self.left, ast.Name | ast.Attribute)
        alone = one_value and isinstance(self.right, ast.Constant)
        return self.right.value if alone else None

    @property
    def target(self) -> float | None:
        """The number that one value has to equal; None for any other condition."""
        return self.limit if self.kind is ast.Eq else None

    @property
    def allowed_sides(self) -> dict[str, str]:
        """How to round a value that stands alone, so that the condition allows it."""
        rounding = {
            ast.Lt: (ROUND_CEILING, ROUND_FLOOR),
            ast.LtE: (ROUND_CEILING, ROUND_FLOOR),
            ast.Gt: (ROUND_FLOOR, ROUND_CEILING),
            ast.GtE: (ROUND_FLOOR, ROUND_CEILING),
        }.get(self.kind, ())
        return {
            ast.unparse(part): side
            for part, side in zip((self.left, self.right), rounding, strict=False)
            if isinstance(part, ast.Name | ast.Attribute)
        }

    @property
    def entries(self) -> tuple[tuple[str, bool, int], ...]:
        """The entries of lists that are named; empty for a condition on numbers."""
        return tuple(dict.fromkeys((*_entries(self.left), *_entries(self.right))))

    def judged(self, values: Mapping[str, Any]) -> dict[int, bool]:
        """Return whether the condition is met, by ``i``.

        ``i`` runs from 0 for as long as every list named has the entry. Without an
        ``i`` the condition is one test, and 0 stands for that.
        """
        lengths = [
            len(values[name]) - offset for name, moves, offset in self.entries if moves
        ]
        found = {
            at: self.met(values, at) for at in range(min(lengths) if lengths else 1)
        }
        return {at: met for at, met in found.items() if met is not None}

    def met(self, values: Mapping[str, Any], at: int = 0) -> bool | None:
        """Return whether the condition is met for one ``i``.

        None where a list has no such entry, or nothing in it: whether a list is
        complete is not for the rules on its entries.
        """
        for name, moves, offset in self.entries:
            place = offset + at * moves
            if place >= len(values[name]) or values[name][place] is None:
                return None
        return _COMPARE[self.kind](
            _worked_out(self.left, values, at), _worked_out(self.right, values, at)
        )

    @property
    def for_each(self) -> bool:
        """Whether the condition is one for every entry of a list."""
        return any(moves for _, moves, _ in self.entries)


@dataclass(frozen=True)
class Choice:
    """The other form of a condition: a method is one of some."""

    method: str
    options: tuple[str, ...]

    @classmethod
    def read(cls, text: str) -> Choice | None:
        """Read ``x is a`` or ``x is one of a, b``; None for another form."""
        found = re.fullmatch(
            r"([\w.]+) is (?:(?!one )(\w+)|one of (\w+(?:, \w+)*))", text
        )
        return found and cls(found[1], tuple((found[2] or found[3]).split(", ")))

    @property
    def names(self) -> tuple[str, ...]:
        """The method, as the one name in it."""
        return (self.method,)


def _read(text: str) -> Comparison | Choice:
    chosen = None if _ONE_OF.fullmatch(text) else Choice.read(text)
    return chosen or Comparison.read(text)


@dataclass(frozen=True)
class Rule:
    """One condition, and what to tell the user where it is not met.

    Attributes
    ----------
    condition : str
        A comparison, or a choice of methods.

        A comparison names fields of the site (``zdm_in``), fields of the blocks in
        it (``land_cover.bldgs.bldgh``) and calculated values (``canopy_height`` for
        the result ``@canopy_height`` of ``value_uses``, ``land_cover.area_total`` for
        one of a block). ``==`` allows for rounding. ``land_cover.surface.sfr`` stands
        for each surface that has the value in turn, and so does
        ``initial_states.surface.soilstore``.
        ``height[i]`` is an entry of a list, counted from 0, and the condition then
        has to hold for every ``i``: ``height[i + 1] > height[i]``. For the vertical
        layers these are the layers in use (``nlayer``). For a daily profile ``[i]``
        stands for each step of the working day and of the holiday, as in
        ``stebbs.profile_appliance[i] >= 0``. Where only some
        numbers will do, they are listed: ``type_traffic_rate is one of 1, 2``.

        A choice names an option of ``model.physics``, spelt as in the file, and what
        a file may give for it: ``storage_heat is one of ehc, stebbs``, or ``net_radiation is spartacus``.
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
    passes, fails : list of dict
        Examples, at least one of each: a site that meets the rule and one that does
        not. Each gives what differs from the sample configuration, by the names used
        in the rules; ``{}`` is the sample itself. ``snow`` alone is the method, and
        ``snow.snow_albedo_max`` a value in the block of that name. A whole block
        cannot be given. A number given for a daily profile stands for all its steps,
        and ``PROFILE.holiday.144`` is one step. They are run as tests, and the rule
        has to be judged in both.
    skips : list of dict, optional
        Examples in which ``when`` does not hold, so that the rule is not judged. A
        rule that has a ``when`` and was confirmed on an issue needs one.
    issue, sheet : int, optional
        The issue on which the rule was asked for, and the number of the review
        sheet that was confirmed there. The oldest rules have neither.
    name : str
        A permanent name for programs and for the list of rules. The user's report
        does not show it.
    when : str, optional
        Judge the rule only where this holds. It is written like the condition, and
        several parts are joined by ``and``: ``net_radiation is spartacus and
        bldgs.sfr > 0``. With ``building_frac[i] > 0`` the rule is judged for the
        layers that have buildings. Leave it out where it would only say that the run
        uses the values of the condition: that is known from the fields.
    yardstick : list of str, optional
        Fields named in the rule that serve only as a comparison. The rule is then
        also judged in runs that do not use them. Where one is left out, the user is
        told that the check was not made; a default does not take its place.
    """

    condition: str
    message: str = field(kw_only=True)
    gives: Literal["cannot run", "doubt"] = field(kw_only=True)
    source: str = field(kw_only=True)
    passes: Sequence[Mapping[str, Any]] = field(kw_only=True)
    fails: Sequence[Mapping[str, Any]] = field(kw_only=True)
    name: str = field(kw_only=True)
    when: str | None = field(default=None, kw_only=True)
    yardstick: Sequence[str] = field(default=(), kw_only=True)
    skips: Sequence[Mapping[str, Any]] = field(default=(), kw_only=True)
    issue: int | None = field(default=None, kw_only=True)
    sheet: int | None = field(default=None, kw_only=True)

    def __post_init__(self) -> None:
        """Refuse a rule that cannot be read or that leaves the user without a word."""
        for name in ("message", "source"):
            if not getattr(self, name).strip():
                raise ValueError(f"rule {self.condition!r} has no {name}")
        if not re.fullmatch(r"[a-z][a-z0-9_]*", self.name):
            raise ValueError(
                f"rule {self.condition!r}: {self.name!r} is no name_like_this"
            )
        if not (self.passes and self.fails):
            raise ValueError(
                f"rule {self.condition!r} needs an example that passes and one that fails"
            )
        if (self.issue is None) != (self.sheet is None):
            raise ValueError(f"rule {self.condition!r} needs both issue and sheet")
        if self.issue and bool(self.when) != bool(self.skips):
            raise ValueError(
                f"rule {self.condition!r} needs an example outside its when"
                if self.when
                else f"rule {self.condition!r} has no when, so it skips nothing"
            )
        if unknown := [name for name in self.yardstick if name not in self.names]:
            raise ValueError(
                f"rule {self.condition!r} does not name its yardstick {unknown[0]!r}"
            )
        if self.gives not in {"cannot run", "doubt"}:
            raise ValueError(f"rule {self.condition!r} gives {self.gives!r}")
        if any(part.for_each for part in self.when_compared) and not (
            self.comparison and self.comparison.for_each
        ):
            raise ValueError(f"rule {self.condition!r} has no [i], but its when has")
        shown = {name for _, name, *_ in Formatter().parse(self.message) if name}
        if unknown := sorted(shown - set(self.names) | (shown & self.lists)):
            raise ValueError(
                f"rule {self.condition!r} shows {', '.join(unknown)}, "
                "which it does not name as one number or method"
            )

    @cached_property
    def _test(self) -> Comparison | Choice:
        return _read(self.condition)

    @cached_property
    def _when(self) -> tuple[Comparison | Choice, ...]:
        return tuple(map(_read, self.when.split(" and "))) if self.when else ()

    @property
    def choice(self) -> Choice | None:
        """The condition as a choice of methods; None where it is a comparison."""
        return self._test if isinstance(self._test, Choice) else None

    @property
    def comparison(self) -> Comparison | None:
        """The condition as a comparison; None where it is a choice of methods."""
        return self._test if isinstance(self._test, Comparison) else None

    @property
    def when_chosen(self) -> tuple[Choice, ...]:
        """The parts of ``when`` that are choices of methods."""
        return tuple(part for part in self._when if isinstance(part, Choice))

    @property
    def when_compared(self) -> tuple[Comparison, ...]:
        """The parts of ``when`` that are comparisons."""
        return tuple(part for part in self._when if isinstance(part, Comparison))

    @property
    def names(self) -> tuple[str, ...]:
        """The values and methods that the rule names, those of the condition first."""
        parts = (self._test, *self._when)
        return tuple(dict.fromkeys(name for part in parts for name in part.names))

    @property
    def compared(self) -> tuple[Comparison, ...]:
        """All comparisons in the rule."""
        return (*filter(None, (self.comparison,)), *self.when_compared)

    @property
    def lists(self) -> set[str]:
        """The values that are lists; the report shows the entries concerned."""
        return {name for part in self.compared for name, *_ in part.entries}

    def judged(self, values: Mapping[str, Any]) -> dict[int, bool]:
        """Return whether the comparison is met, by ``i``, wherever ``when`` holds."""
        return {
            at: met
            for at, met in self.comparison.judged(values).items()
            if all(part.met(values, at) for part in self.when_compared)
        }

    def tell(self, values: Mapping[str, Any]) -> str:
        """Return the message with the numbers of a configuration in it.

        A long number is rounded, but never so far that it looks equal to another
        number of the rule or changes places with it. A value that is a highest one for
        the other side is rounded down and a lowest one up, so that the number shown
        can be used as it stands. A method is given as text.
        """
        texts = {name: v for name, v in values.items() if isinstance(v, str)}
        numbers = {n: v for n, v in values.items() if n not in {*texts, *self.lists}}
        numbers |= {str(n): n for part in self.compared for n in part.numbers}
        sides = self.comparison.allowed_sides if self.comparison else {}
        for digits in range(4, 18):
            texts |= {
                name: _shown(number, digits, sides.get(name))
                for name, number in numbers.items()
            }
            if all(
                (numbers[a] < numbers[b]) == (float(texts[a]) < float(texts[b]))
                for a, b in permutations(numbers, 2)
            ):
                break
        return re.sub(r"\{([\w.]+)\}", lambda name: texts[name[1]], self.message)
