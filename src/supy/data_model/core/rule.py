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
from dataclasses import dataclass, field, replace
from decimal import ROUND_CEILING, ROUND_FLOOR, Context, Decimal
from functools import cached_property
from itertools import permutations
import math
import operator
import re
from string import Formatter
from types import MappingProxyType
from typing import Any, Literal

__all__ = ["Between", "Comparison", "NotBetween", "Rule", "gives_reason"]

#: How far apart two equal numbers may be. Fractions typed with a few digits do not
#: add up to exactly 1; the engine allows the same difference (gh#3524), and the
#: last part keeps the last bit of a sum such as 1.000001 from deciding.
_ROUNDING = 1e-6 + 1e-9


def _equal(left: float, right: float) -> bool:
    return abs(left - right) <= _ROUNDING * max(1.0, abs(left), abs(right))


class Between(ast.cmpop):
    """``x is between 1 and 2``, both numbers included; Python has no sign for it."""


class NotBetween(ast.cmpop):
    """``x is not between 1 and 2``: neither of the two numbers will do."""


_COMPARE: Mapping[type, Callable[[float, float], bool]] = MappingProxyType({
    ast.Lt: operator.lt,
    ast.LtE: operator.le,
    ast.Gt: operator.gt,
    ast.GtE: operator.ge,
    ast.Eq: _equal,
    ast.In: lambda value, numbers: any(_equal(value, number) for number in numbers),
    Between: lambda value, ends: ends[0] <= value <= ends[1],
    NotBetween: lambda value, ends: not ends[0] <= value <= ends[1],
})
_NONE: Mapping[str, Any] = MappingProxyType({})
#: ``x is one of 1, 2``, or ``x is 1``. Names of methods are read by ``Choice``.
_NUMBER = r"-?\d+(?:\.\d+)?"
_ONE_OF = re.compile(rf"(.+?) is (?:one of )?({_NUMBER}(?:, {_NUMBER})*)")
_ENDS = rf"is (?:not )?between {_NUMBER} and {_NUMBER}"
_BETWEEN = re.compile(rf"(.+?) is (not )?between ({_NUMBER}) and ({_NUMBER})")
#: Between the parts of ``when``, but not between the two numbers of ``_ENDS``.
_AND = re.compile(rf" and (?!{_NUMBER}(?: and |$))")
#: One value, as a condition names it: ``z``, ``height[i]`` or ``walls[i].alb``.
_VALUE = r"[A-Za-z_][\w.]*(?:\[[^\]]*\][\w.]*)?"
#: ``each of a, b >= 0``: one comparison for each of several values.
_EACH_OF = re.compile(
    rf"each of ({_VALUE}(?:, {_VALUE})+) "
    rf"((?:<=|>=|<|>|==) (?:{_VALUE}|{_NUMBER})|{_ENDS})"
)
#: Stands for each surface in turn, as in ``land_cover.surface.sfr``.
_SURFACE = re.compile(r"(?<=\.)surface(?=\.)")
#: Stands for every entry of a list, as in ``height[i + 1] > height[i]``.
_EACH = "i"
_COMBINE: Mapping[type, Callable[[float, float], float]] = MappingProxyType({
    ast.Add: operator.add,
    ast.Sub: operator.sub,
    ast.Mult: operator.mul,
})


class _EntryLast(ast.NodeTransformer):
    """Read ``walls[i].alb`` as the entry ``i`` of a list ``walls.alb``, and ``-1`` as one number."""

    def visit_Attribute(self, node: ast.Attribute) -> ast.expr:
        """Put the brackets behind the name that follows them."""
        block = self.visit(node.value)
        if isinstance(block, ast.Subscript):
            inner = ast.Attribute(block.value, node.attr, node.ctx)
            return ast.Subscript(inner, block.slice, node.ctx)
        return ast.Attribute(block, node.attr, node.ctx)

    def visit_UnaryOp(self, node: ast.UnaryOp) -> ast.expr:
        """Read the sign of ``-23.5`` as part of the number."""
        held = node.operand
        if isinstance(node.op, ast.USub) and isinstance(held, ast.Constant):
            return ast.Constant(-held.value)
        return self.generic_visit(node)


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
        if any(isinstance(part, ast.Subscript) for part in ast.walk(node.value)):
            raise ValueError(
                f"{ast.unparse(node).partition('[')[0]!r} has two brackets; for a list inside a layer "
                "name a value that the program works out from it, as in walls[i].NAME"
            )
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
        if between := _BETWEEN.fullmatch(text):
            low, high = float(between[3]), float(between[4])
            if low >= high:
                raise ValueError(f"{text!r}: the lower number comes first")
            held = cls.read(f"{between[1]} is one of {between[3]}, {between[4]}")
            return replace(held, kind=NotBetween if between[2] else Between)
        if re.search(r"\bbetween\b", text):
            raise ValueError(
                f"{text!r}: say 'x is between 1 and 2' or 'x is not between 1 and 2', "
                "with two numbers, which are both included"
            )
        if one_of := _ONE_OF.fullmatch(text):
            text = f"{one_of[1]} in ({one_of[2]},)"
        elif re.search(r"\bin\b", text):
            raise ValueError(f"{text!r}: say 'is one of' and the numbers")
        try:
            tree = _EntryLast().visit(ast.parse(text, mode="eval").body)
        except SyntaxError as error:
            raise ValueError(f"{text!r} cannot be read: {error.msg}") from None
        if (
            not isinstance(tree, ast.Compare)
            or len(tree.ops) != 1
            or type(tree.ops[0]) not in _COMPARE
        ):
            raise ValueError(
                f"{text!r} is not one comparison with <, <=, >, >=, ==, 'is one "
                "of' or 'is between'; two conditions that both have to hold are two rules"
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

    @staticmethod
    def of(side: ast.expr, values: Mapping[str, Any]) -> Any:
        """Return what one side comes to."""
        return _worked_out(side, values)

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


@dataclass(frozen=True)
class Given:
    """The third form of a condition: whether the file gives a value.

    A default does not count, and neither does an empty value.
    """

    values: tuple[str, ...]
    wanted: Literal["given", "not given", "together"]

    @classmethod
    def read(cls, text: str) -> Given | None:
        """Read ``x is given`` or one of its relatives; None for another form."""
        if found := re.fullmatch(r"([\w.]+) is (given|not given)", text):
            return cls((found[1],), found[2])
        found = re.fullmatch(r"([\w.]+) and ([\w.]+) are given together", text)
        if found is None and re.search(r"\bgiven\b", text):
            raise ValueError(
                f"{text!r}: say 'x is given', 'x is not given' or, in a condition, "
                "'x and y are given together'"
            )
        return found and cls((found[1], found[2]), "together")

    @property
    def names(self) -> tuple[str, ...]:
        """No value: a rule can do without the ones that it asks for in this way."""
        return ()

    def met(self, given: Mapping[str, bool]) -> bool:
        """Return whether the condition is met, from what the file gives."""
        held = {given[name] for name in self.values}
        return (
            len(held) == 1
            if self.wanted == "together"
            else held == {self.wanted == "given"}
        )


@dataclass(frozen=True)
class EachOf:
    """One comparison for each of several values, as in ``each of a, b >= 0``."""

    values: tuple[str, ...]
    asked: str

    @classmethod
    def read(cls, text: str) -> EachOf | None:
        """Read a condition on several values; None for another form."""
        if not text.startswith("each of "):
            return None
        found = _EACH_OF.fullmatch(text)
        if found is None:
            raise ValueError(
                f"{text!r}: say 'each of a, b, c', then <, <=, >, >= or ==, and one "
                "number or one other value, or 'is between 1 and 2'"
            )
        values = tuple(found[1].split(", "))
        if len(set(values)) < len(values):
            raise ValueError(f"{text!r} names a value twice")
        return cls(values, found[2])

    def conditions(self) -> dict[str, str]:
        """Return the condition on each value, by the value as it is written."""
        return {value: f"{value} {self.asked}" for value in self.values}

    @property
    def names(self) -> tuple[str, ...]:
        """The values that are named, each once."""
        read = map(Comparison.read, self.conditions().values())
        return tuple(dict.fromkeys(name for one in read for name in one.names))


def _read(text: str) -> Comparison | Choice | Given | EachOf:
    if _ONE_OF.fullmatch(text) and not text.startswith("each of "):
        return Comparison.read(text)
    found = EachOf.read(text) or Given.read(text) or Choice.read(text)
    return found or Comparison.read(text)


#: How many sentences the plain words of a rule may have.
_SENTENCES = 3
#: What is no plain word: a name with ``_`` or a dot in it, a surface in short, code.
_NO_WORD = re.compile(
    r"\w+_\w*|[A-Za-z]\w*\.[A-Za-z]\w*|\b(?:sfr|bldgs|evetr|dectr|bsoil)\b|[\[\]`<>=]"
)


#: What says why, in ``not_when`` and ``differs``.
_WHY = re.compile(r"\bbecause\b(.*)", re.DOTALL)


def gives_reason(text: str) -> bool:
    """Whether an entry of ``not_when`` says itself why the rule is not judged."""
    return bool(_WHY.search(text))


def _check_said(entry: str, text: str) -> None:
    """Refuse an entry that says nothing, such as ``-``, or that gives no reason."""
    why = _WHY.search(text)
    said = [text, why[1]] if why else [text]
    if any(len(re.findall(r"[^\W\d_]{2,}", part)) < 2 for part in said):
        raise ValueError(f"{entry} has the entry {text!r}, which says nothing")
    if entry == "differs" and not why:
        raise ValueError(f"{entry}: {text!r} gives no reason; add 'because ...'")


def _check_plain(text: str) -> None:
    """Refuse a name from the file, or a sign, where plain words belong."""
    if found := _NO_WORD.search(text):
        raise ValueError(
            f"{found[0]!r} is no plain word: say it as one would to somebody who has "
            "never seen the file"
        )


@dataclass(frozen=True)
class Rule:
    """One condition, and what to tell the user where it is not met.

    Attributes
    ----------
    condition : str
        A comparison, a choice of methods, or whether a value is given.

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
        ``x is between 1 and 2`` and ``x is not between 1 and 2`` hold a value against
        a range, of which both numbers are part.

        A choice names an option of ``model.physics``, spelt as in the file, and what
        a file may give for it: ``storage_heat is one of ehc, stebbs``, or ``net_radiation is spartacus``.

        ``walls[i].alb`` is the value of a layer in a list of blocks, and is used like
        an entry of a list. ``each of a, b, c >= 0`` is one rule for several values,
        each judged and reported for itself; on the right stands a number or one other
        value. Settings outside the site are named with ``model.control.`` in front,
        and ``strict_initial_state_bounds`` by itself.

        ``x is given``, ``x is not given`` and ``x and y are given together`` (both or
        neither) ask whether the file has a value that is not empty. A default does
        not count. A value named only in this way neither narrows where the rule is
        judged nor holds it back.
    message : str
        What is wrong and what to do about it, in a sentence or two. A value that
        the condition names can be shown: ``{zdm_in}`` stands for its number, and
        ``{storage_heat}`` for the chosen method. In a rule on one value, or on
        ``each of`` several, ``{name}`` is the one that fails and ``{value}`` its
        number. For a list these are the numbers that fail, up to three of them.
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
        Examples in which the rule is not judged: ``when`` does not hold there, or the
        run does not use the values. A rule that has a ``when`` and was confirmed on an
        issue needs one.
    words : str, optional
        The rule for the person who asked for it, in at most three plain sentences,
        with units and dates and without any name from the file. Rules that belong
        together have the same words, and stand together on the review sheet. A rule
        that was confirmed on an issue needs them.
    not_when : list of str, optional
        When the rule is not judged, in plain words, one entry for each reason. Each
        says why, after ``because``. Only where the model does not use the value then
        is that left out: the review sheet adds it.
    differs : list of str, optional
        Where the rule does something else than the form asked for, in plain words,
        one entry for each departure, each with its reason after ``because``.
    called : dict, optional
        What the review sheet calls a value, by its name in the rule. For a value that
        ``words`` calls something else than the data model does.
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
        told that the check was not made; a default does not take its place. Where all
        values of the condition are yardsticks, the rule is about what is written and
        not about the run: it is judged wherever they are given, also for a number
        that the run could not use, and nothing is said where they are left out.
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
    words: str | None = field(default=None, kw_only=True)
    not_when: Sequence[str] = field(default=(), kw_only=True)
    differs: Sequence[str] = field(default=(), kw_only=True)
    called: Mapping[str, str] = field(default_factory=dict, kw_only=True)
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
        if self.issue and self.when and not self.skips:
            raise ValueError(
                f"rule {self.condition!r} needs an example outside its when"
            )
        if self.issue and not self.words:
            raise ValueError(f"rule {self.condition!r} needs its words")
        self._check_words()
        if unknown := [name for name in self.yardstick if name not in self.names]:
            raise ValueError(
                f"rule {self.condition!r} does not name its yardstick {unknown[0]!r}"
            )
        if self.gives not in {"cannot run", "doubt"}:
            raise ValueError(f"rule {self.condition!r} gives {self.gives!r}")
        if re.search(r"\bgiven together\b", self.when or ""):
            raise ValueError(
                f"rule {self.condition!r}: 'given together' stands only in the condition"
            )
        if any(part.for_each for part in self.when_compared) and not (
            self.parts or (self.comparison and self.comparison.for_each)
        ):
            raise ValueError(f"rule {self.condition!r} has no [i], but its when has")
        self._check_shown()

    def _check_words(self) -> None:
        """Refuse words for people that hold a name from the file or say nothing."""
        for text in (
            *(self.words or "", *self.not_when, *self.differs),
            *self.called.values(),
        ):
            _check_plain(text)
        for entry in ("not_when", "differs"):
            for text in getattr(self, entry):
                _check_said(entry, text)
        if len(re.findall(r"[.!?](?=\s+[A-Z]|\s*$)", self.words or "")) > _SENTENCES:
            raise ValueError(f"the words have more than {_SENTENCES} sentences")

    def _check_shown(self) -> None:
        """Refuse a message that shows what the rule has no single number or text for."""
        if unknown := sorted({*self.called} - {*self.names, *self.asked_for}):
            raise ValueError(
                f"rule {self.condition!r} does not name {unknown[0]!r}, which called has"
            )
        shown = {name for _, name, *_ in Formatter().parse(self.message) if name}
        known = set(self.names)
        if self.parts:  # Which of the values fails is not known before.
            known.intersection_update(*(one.names for one in self.parts.values()))
            known |= {"name", "value"}
        elif self.subject:
            known.add("name")
            if self.comparison and len(self.comparison.entries) <= 1:
                known.add("value")
        if unknown := sorted(shown - known | (shown & self.lists)):
            raise ValueError(
                f"rule {self.condition!r} shows {', '.join(unknown)}, "
                "which it does not name as one number or method"
            )

    @cached_property
    def parts(self) -> dict[str, Rule]:
        """The rule on each value of ``each of``, by the value; empty for others."""
        if not self.each_of:
            return {}
        found = {}
        for own, condition in self.each_of.conditions().items():
            named = {*Comparison.read(condition).names}
            named.update(
                *(
                    (*part.names, *part.values)
                    if isinstance(part, Given)
                    else part.names
                    for part in self._when
                )
            )
            message = self.message.replace("{name}", re.sub(r"\[.*?\]", "", own))
            if "[" not in own:  # Of a list, the entries that fail are shown.
                message = message.replace("{value}", f"{{{own}}}")
            found[own] = replace(
                self,
                condition=condition,
                message=message,
                called={k: v for k, v in self.called.items() if k in named},
                yardstick=[name for name in self.yardstick if name in named],
            )
        return found

    def on(self, surface: str) -> Rule:
        """Return the rule for one surface, named in place of ``surface``."""

        def named(text: str) -> str:
            return _SURFACE.sub(surface, text)

        return replace(
            self,
            condition=named(self.condition),
            message=named(self.message),
            when=self.when and named(self.when),
            yardstick=[*map(named, self.yardstick)],
            called={named(name): words for name, words in self.called.items()},
        )

    @cached_property
    def _test(self) -> Comparison | Choice | Given | EachOf:
        return _read(self.condition)

    @cached_property
    def _when(self) -> tuple[Comparison | Choice | Given, ...]:
        return tuple(map(_read, _AND.split(self.when))) if self.when else ()

    @property
    def choice(self) -> Choice | None:
        """The condition as a choice of methods; None where it is a comparison."""
        return self._test if isinstance(self._test, Choice) else None

    @property
    def comparison(self) -> Comparison | None:
        """The condition as a comparison; None where it is a choice of methods."""
        return self._test if isinstance(self._test, Comparison) else None

    @property
    def each_of(self) -> EachOf | None:
        """The condition where it is one on several values."""
        return self._test if isinstance(self._test, EachOf) else None

    @property
    def given(self) -> Given | None:
        """The condition where it asks whether a value is given."""
        return self._test if isinstance(self._test, Given) else None

    @property
    def subject(self) -> str | None:
        """The one value that the condition is about; None where it names several."""
        test = self.comparison or self.given
        held = test.names or getattr(test, "values", ()) if test else ()
        return held[0] if len(held) == 1 else None

    @property
    def when_given(self) -> tuple[Given, ...]:
        """The parts of ``when`` that ask whether a value is given."""
        return tuple(part for part in self._when if isinstance(part, Given))

    @property
    def asked_for(self) -> tuple[str, ...]:
        """The values of which the rule asks whether they are given."""
        parts = filter(None, (self.given, *self.when_given))
        return tuple(dict.fromkeys(name for part in parts for name in part.values))

    @property
    def on_what_is_written(self) -> bool:
        """Whether the rule is about the file alone: it compares only yardsticks."""
        return bool(self.comparison) and set(self.comparison.names) <= {*self.yardstick}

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
        """The values and methods that the rule names, those of the condition first.

        Not those of which it only asks whether they are given.
        """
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

    def tell(self, values: Mapping[str, Any], own: Mapping[str, str] = _NONE) -> str:
        """Return the message with the numbers of a configuration in it.

        *own* holds the texts for ``{name}`` and, for the entries of a list,
        ``{value}`` in a rule on one value.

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
        texts |= {"name": self.subject, "value": texts.get(self.subject), **own}
        return re.sub(r"\{([\w.]+)\}", lambda name: texts[name[1]], self.message)
