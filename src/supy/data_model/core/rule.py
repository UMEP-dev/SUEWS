"""Say what a validation rule is: one condition, and what to tell where it is not met.

The rules stand as data in ``supy.data_model.rules``; ``core.rule_file`` reads them.
``validation.rule_binding`` ties each to the fields and calculations that it names.
"""

from __future__ import annotations

from collections.abc import Callable, Container, Iterator, Mapping, Sequence
from dataclasses import dataclass, replace
from decimal import ROUND_CEILING, ROUND_FLOOR, ROUND_HALF_EVEN, Context, Decimal
from functools import cached_property
import math
import operator
import re
from types import MappingProxyType
from typing import Any, Literal

__all__ = [
    "ROUNDING",
    "Choice",
    "Comparison",
    "Given",
    "Numbers",
    "Rule",
    "RuleError",
    "in_list",
    "written_in_full",
]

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
#: A value that a condition compares: a name, an entry of a list, such as ``a.b[i]``, or
#: a value of a block in a list, such as ``walls[i].alb``.
_TERM = rf"{_NAME}(?:\[(?:i(?: \+ [1-9])?|\d+)\](?:\.{_NAME})?)?"
_FACTOR = rf"(?:{_TERM}|{_NUMBER})"
_PRODUCT = rf"{_FACTOR}(?:\s*\*\s*{_FACTOR})*"
_SIDE = rf"{_PRODUCT}(?:\s*[-+]\s*{_PRODUCT})*"
_CONDITION = re.compile(rf"\s*({_SIDE})\s*([<>]=?|==)\s*({_SIDE})\s*", re.ASCII)
#: One part of a sum, with its sign.
_PART = re.compile(rf"([-+]?)\s*({_PRODUCT})", re.ASCII)
_NUMBERS = re.compile(
    rf"\s*({_TERM})\s+is\s+(?:(not\s+)?between\s+({_NUMBER})\s+and\s+({_NUMBER})"
    rf"|(?:one\s+of\s+)?({_NUMBER}(?:\s*,\s*{_NUMBER})*))\s*",
    re.ASCII,
)
_GIVEN = re.compile(
    rf"\s*({_NAME})\s+(?:is\s+(not\s+)?given|and\s+({_NAME})\s+are\s+given\s+together)\s*",
    re.ASCII,
)
_EACH_OF = re.compile(
    rf"\s*each\s+of\s+({_TERM}(?:\s*,\s*{_TERM})+)\s*((?:[<>]=?|==|is\s).*)",
    re.ASCII | re.DOTALL,
)
#: Between the parts of ``when``, but not between the two numbers of a range.
_AND = re.compile(rf"\s+and\s+(?!{_NUMBER}(?:\s|$))")
#: Stands for each surface in turn, as in ``land_cover.surface.sfr``, or for each column
#: of the forcing file, as in ``forcing.column.rows_outside``. A driver is a column that
#: every run needs, an observation one that an option of the model can ask for.
_IN_TURN = re.compile(
    r"(?<!\bforcing\.)\bsurface(?=\.\w)|(?<=\bforcing\.)(?:column|driver)(?=\.)"
    r"|(?<=\brun\.)observation(?=\.)|(?<=\bneeds\.)observation\b",
    re.ASCII,
)
#: What stands in front of a fact about the forcing or about a saved state.
_OF_A_FILE = ("forcing.", "run.", "saved.")
_WORD = r"[A-Za-z]\w*"
_CHOICE = re.compile(
    rf"\s*({_NAME})\s+is\s+(?:one\s+of\s+({_WORD}(?:\s*,\s*{_WORD})+)|({_WORD}))\s*",
    re.ASCII,
)
#: A value that a text shows, such as ``{z}`` or ``{usual_height.above_mean.lowest}``. A
#: brace that stands for itself is doubled.
_SHOWN = re.compile(rf"\{{\{{|\}}\}}|\{{({_TERM})\}}", re.ASCII)
#: A number is shown with this many digits, unless it is written with a few more.
_DIGITS, _WRITTEN = 4, 7

#: What a condition is worked out with: a number, the name of the method chosen, the
#: time at which the run starts or ends, or whether a value is given.
Values = Mapping[str, Any]
#: The same before the entries of a list are taken one by one.
WithLists = Mapping[str, Any]


class RuleError(ValueError):
    """A rule that cannot be read, or that names what the data model does not have."""


def in_list(term: str) -> tuple[str, bool, int | None]:
    """Return the list in ``a[i + 1]``, whether the entry moves with ``i``, and by how far.

    ``a[0]`` is an entry that does not move. A value of a block in a list, such as
    ``walls[i].alb``, is an entry of the list ``walls.*.alb``. The last is None for a
    name that stands for one value.
    """
    name, bracket, rest = term.partition("[")
    if not bracket:
        return name, False, None
    index, _, inner = rest.partition("]")
    moves = index.startswith("i")
    offset = int((index[4:] or 0) if moves else index)
    return f"{name}.*{inner}" if inner else name, moves, offset


def _rounded(number: float, rounding: str) -> str:
    """Write a number, rounded where it is long."""
    text = f"{number:.{_WRITTEN}g}"
    if float(text) == number:  # ruff: ignore[float-equality-comparison]
        return text
    exact = Decimal(number)
    digits = max(_DIGITS, exact.adjusted() + 1)
    rounded = Context(prec=digits, rounding=rounding).create_decimal(exact)
    return f"{float(rounded):.{digits}g}"


def _is_number(value: Any) -> bool:
    return isinstance(value, (int, float)) and not isinstance(value, bool)


def _shown_in(text: str | None) -> tuple[str, ...]:
    """Return the names of the values that *text* shows."""
    found = (part[1] for part in _SHOWN.finditer(text or ""))
    return tuple(dict.fromkeys(filter(None, found)))


def _plainly(value: Any) -> str:
    """Write a value that no limit in the condition depends on."""
    return _rounded(value, ROUND_HALF_EVEN) if _is_number(value) else str(value)


def written_in_full(value: Any) -> str:
    """Write a value of a file so that it can be found there and told from a limit."""
    if not _is_number(value):
        return str(value)
    text = f"{value:.15g}"
    return text if float(text) == value else repr(value)  # ruff: ignore[float-equality-comparison]


@dataclass(frozen=True)
class Comparison:
    """A condition: a value, and how it has to stand to another value or a number.

    Each of the two can be a sum, a difference or a product of values and numbers.
    ``==`` allows for rounding, of up to ``ROUNDING``.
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
        ends = [float(n) for n in re.findall(rf"(?<![\w.]){_NUMBER}", text)]
        if found is None or not _terms(found[1]) or not all(map(math.isfinite, ends)):
            raise RuleError(
                f"the condition {text!r} is not a value, one of < <= > >= ==, and "
                "another value or an ordinary number, nor a method with 'is' and an "
                "option, or 'is one of' and several. A value can be worked out with + - "
                "and * (a + 2 * b) or stand in a list (a[i], a[i + 1], a[0], a[i].b). "
                "It can also be 'is one of' some numbers, 'is between 1 and 2', 'is not "
                "between', 'is given' or 'is not given', and begin with 'each of a, b'. "
                "What needs more is a calculated value, or a second rule"
            )
        if found[1].strip() == found[3].strip():
            raise RuleError(f"in {text!r} a value is held against itself")
        right = found[3] if _terms(found[3]) else sum(_worth(found[3], {}))
        if not isinstance(right, str) and not math.isfinite(right):
            raise RuleError(f"in {text!r} a number is too large")
        return cls(found[1], found[2], right)

    @property
    def names(self) -> tuple[str, ...]:
        """The values that are named, an entry of a list with its index."""
        return tuple(dict.fromkeys((*_terms(self.left), *_terms(self.right))))

    @property
    def parts(self) -> tuple[tuple[str, ...], ...]:
        """The values in each part of a sum, those of a product together."""
        return tuple(
            names
            for side in (self.left, self.right)
            for _, product in _products(side)
            if (names := tuple(_terms(product)))
        )

    def holds(self, values: Values) -> bool:
        """Return whether the condition is met with these values."""
        left, right = (_total(side, values) for side in (self.left, self.right))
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
        if not _is_number(value):
            return str(value)
        if self.sign == "==":
            for digits in range(_DIGITS, 17):
                texts = {n: f"{values[n]:.{digits}g}" for n in self.names}
                if not self.holds({n: float(text) for n, text in texts.items()}):
                    return texts[name]
            return repr(value)
        left, right = _terms(self.left), _terms(self.right)
        lower = self.right if self.sign in {">", ">="} else self.left
        is_equal = [values[n] for n in left] == [values[n] for n in right]
        is_lower = name in _terms(lower)
        side = lower if is_lower else self.right if lower is self.left else self.left
        less = any(s == "-" and name in _terms(part) for s, part in _products(side))
        up = is_lower != less and not is_equal
        return _rounded(value, ROUND_CEILING if up else ROUND_FLOOR)


def _products(side: str | float) -> list[tuple[str, str]]:
    """Return the parts of a sum, each with its sign; none for a number."""
    return _PART.findall(side) if isinstance(side, str) else []


def _terms(side: str | float) -> list[str]:
    """Return the values that one side of a comparison names; none for a number."""
    return [
        factor
        for _, product in _products(side)
        for factor in re.split(r"\s*\*\s*", product)
        if not re.fullmatch(_NUMBER, factor)
    ]


def _worth(side: str, values: Values) -> Iterator[Any]:
    """Yield what each part of a sum comes to."""
    for sign, product in _products(side):
        factors = [
            float(factor) if re.fullmatch(_NUMBER, factor) else values[factor]
            for factor in re.split(r"\s*\*\s*", product)
        ]
        if len(factors) > 1 or sign == "-":
            yield math.prod(factors, start=-1.0 if sign == "-" else 1.0)
        else:
            yield factors[0]


def _total(side: str | float, values: Values) -> Any:
    """Return what one side of a comparison comes to."""
    if not isinstance(side, str):
        return side
    first, *others = _worth(side, values)
    return sum(others, start=first) if others else first


@dataclass(frozen=True)
class Numbers:
    """The form of a condition that lists the numbers a value can have, or a range.

    ``wanted`` is ``one of``, ``between`` or ``not between``. Both ends of a range are
    part of it. ``one of`` is exact, as the numbers stand for choices of the model.
    """

    value: str
    wanted: Literal["one of", "between", "not between"]
    numbers: tuple[float, ...]

    @classmethod
    def read(cls, text: str) -> Numbers | None:
        """Read ``x is one of 1, 2`` or ``x is between 1 and 2``; None for another form."""
        found = _NUMBERS.fullmatch(text)
        if found is None:
            return None
        written = found[5].split(",") if found[5] else (found[3], found[4])
        numbers = tuple(map(float, written))
        if not all(map(math.isfinite, numbers)):
            raise RuleError(f"in {text!r} a number is too large")
        if found[5]:
            return cls(found[1], "one of", numbers)
        ends = numbers
        if ends[0] >= ends[1]:
            raise RuleError(f"in {text!r} the lower number has to come first")
        return cls(found[1], "not between" if found[2] else "between", ends)

    @property
    def names(self) -> tuple[str, ...]:
        """The one value that is named."""
        return (self.value,)

    @property
    def parts(self) -> tuple[tuple[str, ...], ...]:
        """The same as for a comparison."""
        return (self.names,)

    def holds(self, values: Values) -> bool:
        """Return whether the value is one of the numbers, or in or out of the range."""
        value = values[self.value]
        if self.wanted == "one of":
            return value in self.numbers
        low, high = self.numbers
        return (low <= value <= high) == (self.wanted == "between")

    def shown(self, name: str, values: Values) -> str:
        """Write the value with so many digits that it still fails as shown."""
        value = values[name]
        for digits in (_WRITTEN, *range(_DIGITS, 17)):
            text = f"{value:.{digits}g}"
            is_whole = digits != _WRITTEN or float(text) == value  # ruff: ignore[float-equality-comparison]
            if is_whole and not self.holds({name: float(text)}):
                return text
        return repr(value)


@dataclass(frozen=True)
class Given:
    """The form of a condition that asks whether the file gives a value.

    A default does not count, and neither does an empty value or block.
    """

    asked: tuple[str, ...]
    wanted: Literal["given", "not given", "together"]

    @classmethod
    def read(cls, text: str) -> Given | None:
        """Read ``x is given`` or one of its relatives; None for another form."""
        found = _GIVEN.fullmatch(text)
        if found is None:
            return None
        if found[3]:
            return cls((found[1], found[3]), "together")
        return cls((found[1],), "not given" if found[2] else "given")

    @property
    def names(self) -> tuple[str, ...]:
        """No value: a rule does not wait for those that it asks for in this way."""
        return ()

    def holds(self, values: Values) -> bool:
        """Return whether it is so. *values* has True or False for ``x is given``."""
        held = {values[f"{name} is given"] for name in self.asked}
        if self.wanted == "together":
            return len(held) == 1
        return held == {self.wanted == "given"}


@dataclass(frozen=True)
class Choice:
    """The form of a condition that says which method has to be chosen."""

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


#: What a condition can be, or a part of ``when``.
Condition = Comparison | Choice | Numbers | Given


def _read(text: str) -> Condition:
    found = Given.read(text) or Numbers.read(text) or Choice.read(text)
    return found or Comparison.read(text)


@dataclass(frozen=True, kw_only=True)
class Rule:
    """One condition that a site has to meet, and what to tell where it does not.

    Attributes
    ----------
    name : str
        A permanent name, such as ``forcing_height_above_canopy``.
    condition : str
        A value, one of ``<``, ``<=``, ``>``, ``>=`` and ``==``, and another value or
        a number. Either can be worked out with ``+``, ``-`` and ``*`` from values and
        numbers. Values are named from the ``properties`` of the site: a field
        (``zdm_in``, ``land_cover.bldgs.bldgh``) or a result of ``value_uses``
        (``canopy_height`` for ``@canopy_height``). Those at the start of the run have
        ``initial_states.`` in front, and settings of the file ``model.control.``.
        What is worked out from all sites of the file together has ``all_sites.`` in
        front; a rule on it is judged once. ``==`` allows for rounding.

        - ``a[i]`` and ``a[i + 1]`` stand for the entries of a list with a value for
          each layer, or for the steps of a daily profile, of the working day and then
          of the holiday. The condition then has to be met for every ``i``, from 0 on,
          for which there are all entries that it names. ``a[0]`` is the first entry,
          and ``walls[i].alb`` the value of a block in a list.
        - ``x is one of 1, 2``, ``x is between 1 and 2`` and ``x is not between 1 and
          2`` hold a value against numbers. Both ends of a range are part of it.
        - ``storage_heat is one of ehc, stebbs`` says which method has to be chosen, an
          option of ``model.physics`` with the names that a file gives it, or for one
          written with settings the name of its family (``emissions is simple``). A
          switch is ``true`` or ``false``.
        - ``x is given``, ``x is not given`` and ``x and y are given together`` (both
          or neither) ask whether the file has a value or a block that is not empty. A
          default does not count.
        - ``each of a, b, c >= 0`` is one rule for several values, each judged and
          reported for itself. The end is that of any condition on one value.
        - ``land_cover.surface.sfr`` stands for each surface that has the value.
        - ``forcing.qn.rows_missing`` is a fact about the forcing file
          (``validation.forcing_facts`` has them all). ``forcing.column.`` stands for
          each column that has limits, and ``forcing.driver.`` for each that every run
          needs. Without such a file the rule is not judged.
        - ``run.qn.rows_missing`` is a fact about the rows of the forcing that the run
          takes, at its time step. ``run.observation.`` stands for each column that an
          option can need, and ``model.physics.needs.observation > 0`` in ``when`` says
          that one does. A rule is on the file or on the run, not on both.
        - ``saved.paved.soilstore`` is a fact about the saved state that a run goes on
          from, for a rule that a new run is not judged by. Most rules need none: for
          such a run ``initial_states.paved.soilstore`` is the saved value.
        - A time, such as ``run.time.first`` or ``model.control.start_time``, can be
          held against another time and shown in the message, and nothing else. It is
          no number and no ``yardstick``.
    message : str
        What is wrong and what to do about it. ``{zdm_in}`` stands for the number of
        a value that the rule names, or for the name of the method chosen, and
        ``{i}`` for the ``i`` at which the condition is not met. Where the condition
        begins with one value, or with ``each of`` several, ``{name}`` is the one that
        fails and ``{value}`` its number. A fact about a file, such as
        ``{forcing.file.name}``, can be shown also where the condition does not name it.
        What ``when`` names and is worked out from options of the model alone is shown
        as these options: ``net_radiation: observed``. A brace that stands for itself is
        written twice: ``net_radiation: {{narp: {{ldown: air}}}}``.
    gives : {"cannot run", "doubt"}
        ``cannot run`` where the model stops or a result is invalid; ``doubt`` where
        the model can calculate but the value is unusual.
    code : str
        What is wrong, as one of the codes in ``validation.problem_codes``, such as
        ``value.out_of_range``.
    category : str
        The part of the report that a finding belongs to, such as ``LAND_COVER``.
    source : str
        What the rule rests on: the place in the model or the paper. It says so where
        there is none.
    passes, fails : sequence of mapping
        Examples, at least one of each: what differs from the sample configuration in
        a site that meets the rule, and in one that does not. ``{}`` is the sample.
        Fields are named as in the condition, options of ``model.physics`` by their
        name in the file. ``all_sites[i].gridiv: [1, 2]`` makes as many sites, numbered
        from 1 and otherwise alike.
    when : str, optional
        Where the rule applies, written like the condition; several parts that all
        have to hold are joined by ``and``: ``net_radiation is spartacus and
        land_cover.bldgs.sfr > 0``. Elsewhere the rule is not judged. A value that
        the run does not use needs no ``when``: the field says so itself. In every
        example the rule applies. A part on ``a[i]`` picks the entries that the
        condition is judged for.
    yardstick : sequence of str, optional
        Fields of the condition that serve only as a comparison. The rule is then also
        judged in runs that do not use them, also with a number outside their limits,
        wherever the file gives them. A default counts only where the run uses it.
    skips : sequence of mapping, optional
        Examples of runs in which the rule is not judged.
    judged_where : {"read", "needed"}, optional
        ``needed`` where the condition counts only in a run that needs its values. The
        model also reads values that it then makes no use of, such as the traffic in a
        run without CO2, and these can hold ``-999``. The default is ``read``. It is
        for values that a file gives, not for calculated ones.
    suggestion : str, optional
        What to do about it in one sentence, shown beside the message. Values stand in
        it as in the message, and any other value of the run can: a suggestion is left
        out where the run has no such value.
    reported_as : str, optional
        The id that a finding is reported under, where that is not the name of the rule.
        Several rules can share one.
    reported_at : str, optional
        The end of the path of the value to point at, such as ``bldgs.sfr``, where that
        is not the first one in the condition.

    Notes
    -----
    A rule never makes a value necessary. Where one that it names is left out and the
    run does not need it, the rule is not judged.
    """

    name: str
    condition: str
    message: str
    gives: Literal["cannot run", "doubt"]
    code: str
    category: str
    source: str
    passes: Sequence[Mapping[str, Any]]
    fails: Sequence[Mapping[str, Any]]
    when: str | None = None
    yardstick: Sequence[str] = ()
    skips: Sequence[Mapping[str, Any]] = ()
    judged_where: Literal["read", "needed"] = "read"
    suggestion: str | None = None
    reported_as: str | None = None
    reported_at: str | None = None

    def __post_init__(self) -> None:
        """Refuse a rule that says nothing, or shows what its condition does not name."""
        for called, name in (("name", self.name), ("reported_as", self.reported_as)):
            if name is not None and not re.fullmatch(r"[a-z][a-z0-9_]*", name):
                raise RuleError(f"the {called} has to be written like_this")
        held = {
            "message": self.message.strip(),
            "source": self.source.strip(),
            "passes": self.passes,
            "fails": self.fails,
            "when": self.when is None or self.when.strip(),
            "suggestion": self.suggestion is None or self.suggestion.strip(),
        }
        if empty := [entry for entry, value in held.items() if not value]:
            raise RuleError(f"{empty[0]} is empty")
        if self.gives not in {"cannot run", "doubt"}:
            raise RuleError(f"gives is {self.gives!r}, not 'cannot run' or 'doubt'")
        if self.judged_where not in {"read", "needed"}:
            where = self.judged_where
            raise RuleError(f"judged_where is {where!r}, not 'read' or 'needed'")
        if self.each:
            return  # Each part holds to the rest by itself.
        self._check_names()

    def _check_names(self) -> None:
        """Refuse what does not go together with the condition."""
        named = {*self.requires.names, *(n for p in self.applies for n in p.names)}
        if any(p.wanted == "together" for p in self.applies if isinstance(p, Given)):
            raise RuleError("'are given together' can stand only in the condition")
        moving = {name for name, (moves, _) in self._in_lists.items() if moves}
        if moving and not moving.intersection(self.requires.names):
            raise RuleError("when names an entry [i] of a list, and the condition none")
        if unknown := [name for name in self.yardstick if name not in named]:
            raise RuleError(f"the yardstick {unknown[0]!r} is not named in the rule")
        named |= {"i"} if moving else set()
        named |= {"name"} if self.subject else set()
        named |= {"value"} if self.subject in self.requires.names else set()
        named |= {*self.shows}
        if unknown := [n for n in _shown_in(self.message) if n not in named]:
            raise RuleError(
                f"the message shows {unknown[0]!r}, which the condition does not name"
            )
        own = {"i", "name", "value"} - named
        if unknown := [n for n in _shown_in(self.suggestion) if n in own]:
            raise RuleError(
                f"the suggestion shows {unknown[0]!r}, which stands for nothing here"
            )
        for called, text in (
            ("message", self.message),
            ("suggestion", self.suggestion),
        ):
            if re.search(r"[{}]", _SHOWN.sub("", text or "")):
                raise RuleError(
                    f"a brace in the {called} is not around the name of a value"
                )

    @cached_property
    def each(self) -> tuple[Rule, ...]:
        """The rule on each value of ``each of``; none for any other condition."""
        found = _EACH_OF.fullmatch(self.condition)
        if found is None:
            return ()
        values = re.split(r"\s*,\s*", found[1])
        if twice := [value for value in values if values.count(value) > 1]:
            raise RuleError(f"each of names {twice[0]!r} twice")
        return tuple(
            replace(
                self,
                condition=f"{value} {found[2]}",
                yardstick=[y for y in self.yardstick if y not in values or y == value],
            )
            for value in values
        )

    @property
    def in_turn(self) -> str | None:
        """What the rule is on each of, such as ``surface`` or ``column``, or None."""
        text = f"{self.condition} {self.when or ''} {self.message} {self.suggestion}"
        found = dict.fromkeys(_IN_TURN.findall(text))
        if len(found) > 1:
            raise RuleError(f"it is on each {' and each '.join(found)} at once")
        return next(iter(found), None)

    def on(self, one: str) -> Rule:
        """Return the rule for one surface or column, named in place of all."""
        return replace(
            self,
            condition=_IN_TURN.sub(one, self.condition),
            message=_IN_TURN.sub(one, self.message),
            when=self.when and _IN_TURN.sub(one, self.when),
            suggestion=self.suggestion and _IN_TURN.sub(one, self.suggestion),
            yardstick=[_IN_TURN.sub(one, name) for name in self.yardstick],
        )

    @property
    def shows(self) -> tuple[str, ...]:
        """What the message alone names: a fact about a file, or a result beside another.

        That is ``usual.most`` where the condition is on ``usual.least``.
        """
        named = {*self.requires.names, *(n for p in self.applies for n in p.names)}
        beside = {name.rpartition(".")[0] for name in self.requires.names} - {""}
        return tuple(
            n
            for n in _shown_in(self.message)
            if n not in named
            and (n.startswith(_OF_A_FILE) or n.rpartition(".")[0] in beside)
        )

    @property
    def suggests(self) -> tuple[str, ...]:
        """What the suggestion shows beside the values that the rule is judged on."""
        named = {*self.requires.names, *(n for p in self.applies for n in p.names)}
        own = named | {"i", "name", "value"}
        return tuple(name for name in _shown_in(self.suggestion) if name not in own)

    @property
    def rule_id(self) -> str:
        """The id that a finding is reported under."""
        return self.reported_as or self.name

    def says(self, name: str) -> bool:
        """Return whether the message or the suggestion shows the value called *name*."""
        return name in {*_shown_in(self.message), *_shown_in(self.suggestion)}

    @cached_property
    def requires(self) -> Condition:
        """The condition, read."""
        return _read(self.condition)

    @cached_property
    def applies(self) -> tuple[Condition, ...]:
        """The parts of ``when``, read. Without it there are none."""
        if self.when is None:
            return ()
        return tuple(map(_read, _AND.split(self.when)))

    @property
    def asks(self) -> tuple[Given, ...]:
        """The parts that ask whether a value is given, the condition first."""
        parts = (self.requires, *self.applies)
        return tuple(part for part in parts if isinstance(part, Given))

    @property
    def subject(self) -> str | None:
        """The one value that the condition is on; None where it begins with several."""
        requires = self.requires
        if isinstance(requires, Comparison):
            return requires.left if requires.left in requires.names else None
        held = requires.asked if isinstance(requires, Given) else requires.names
        return held[0] if len(held) == 1 else None

    @cached_property
    def _in_lists(self) -> dict[str, tuple[bool, int]]:
        """The entries of lists that are named: whether each moves with ``i``, and how far."""
        names = (n for part in (self.requires, *self.applies) for n in part.names)
        entries = ((name, in_list(name)[1:]) for name in names)
        return {name: entry for name, entry in entries if entry[1] is not None}

    def by_entry(self, part: Condition) -> bool:
        """Return whether a part of ``when`` picks the entries to judge."""
        return any(name in self._in_lists for name in part.names)

    def cases(self, values: WithLists) -> Iterator[Values]:
        """Yield the values that the condition has to be met with.

        There is one case, *values* as they are, or one for each ``i`` where the
        rule names entries of lists. *values* has the whole list for each entry. An
        entry that is None, and one that ``when`` does not pick, gives no case.
        """
        if not self._in_lists:
            yield values
            return
        held = self._in_lists.items()
        ends = [len(values[term]) - offset for term, (moves, offset) in held if moves]
        for i in range(min(ends, default=1)):
            places = {term: offset + i * moves for term, (moves, offset) in held}
            entries = {
                term: values[term][at]
                for term, at in places.items()
                if at < len(values[term])
            }
            case = {**values, **entries, "i": i}
            if None in entries.values() or len(entries) < len(places):
                continue
            if all(part.holds(case) for part in self.applies if self.by_entry(part)):
                yield case

    def tell(self, values: Values, in_full: Container[float] = ()) -> str:
        """Return the message with the values of a case in it.

        ``entry`` in *values* says how to call the entry of a list in place of ``[i]``,
        and ``called`` what a calculated value is about in the file. The numbers
        *in_full* are not rounded, as the reader is told them in other words too.
        """
        return self._filled(self.message, values, in_full)

    def suggest(self, values: Values, in_full: Container[float] = ()) -> str | None:
        """Return the suggestion, if there is one, in the same way."""
        return self.suggestion and self._filled(self.suggestion, values, in_full)

    def _filled(self, text: str, values: Values, in_full: Container[float]) -> str:
        """Return *text* with the values of a case in it."""

        def shown(name: str) -> str:
            if name == "name":
                called = values.get("called", self.subject)
                return called.replace("[i]", values.get("entry", "[i]"))
            if name == "value":
                name = self.subject
            if _is_number(values[name]) and values[name] in in_full:
                return written_in_full(values[name])
            if name in self.requires.names:
                return self.requires.shown(name, values)
            if name in self.shows or name in self.suggests:
                return written_in_full(values[name])
            return _plainly(values[name])

        return _SHOWN.sub(lambda m: shown(m[1]) if m[1] else m[0][0], text)
