"""Templates that let a validator rule be a definition instead of a function.

A :class:`Definition` states one rule: the fields it reads, the templates its
values must satisfy, and the words it reports. :func:`judge` compares values
with a definition, and :meth:`Definition.statement` writes the same definition
out as the rulebook text, so the check and its description cannot differ.

There are five templates, one per form of rule: :class:`Within` (a value
inside a limit), :class:`InOrder` (two values in order), :class:`AddsUpTo` (a
set that adds up to a total), :class:`OneOf` (one of a few allowed values) and
:class:`Present` (an input that must be given). Each can carry a condition,
:class:`Above` or :class:`Among`, on another field of the same rule.

Design constraints
------------------
- Definitions hold data only. A rule that needs a calculation, a comparison
  across list items or the choice of a repair keeps a function.
- Nothing here reads a configuration. The caller unwraps and coerces each
  value as its route does, and binds it to the name the definition gives it.
- No imports from ``pipeline`` or ``catalogue``, so that the core models can
  use the same definitions.
"""

from __future__ import annotations

from collections.abc import Collection, Iterator, Mapping
from dataclasses import dataclass, field, replace
from itertools import product
import re
from typing import Any, override

from ...core.type import is_finite_real_number
from ..read_conditions import absent_field_code
from .site_kernels import scalar_value_code

#: The codes ``scalar_value_code`` chooses from.
_SCALAR_CODES: tuple[str, ...] = (
    "field.missing",
    "field.needed_by_scheme",
    "value.not_finite",
    "value.out_of_range",
    "value.wrong_type",
)
_ABSENT_CODES: tuple[str, ...] = _SCALAR_CODES[:2]


@dataclass(frozen=True, kw_only=True)
class Finding:
    """What a rule reports for one fault.

    In a definition the texts are ``str.format`` patterns, and ``code`` is
    empty where the refused value decides it. :func:`judge` returns copies
    with ``code``, ``path`` and the texts filled in.

    Patterns can use ``{field}`` (the refused field's name), ``{value}`` (its
    value), ``{got}`` (the value, shortened if it is a number), the name of any
    field in the rule, and the facts the caller passes, such as ``{site}``.
    """

    message: str
    fix: str = ""
    #: Shorter message for a note written beside the field in the YAML file.
    note: str = ""
    code: str = ""
    path: str = ""


def _is_plain_number(value: Any) -> bool:
    return isinstance(value, (int, float)) and not isinstance(value, bool)


def _join(items: Collection[Any], last: str) -> str:
    texts = [str(item) for item in items]
    if len(texts) < 2:
        return "".join(texts)
    return f"{', '.join(texts[:-1])} {last} {texts[-1]}"


# ---------------------------------------------------------------------------
# Conditions
# ---------------------------------------------------------------------------


@dataclass(frozen=True)
class Above:
    """The template applies only while *field* is a number above *limit*."""

    field: str
    limit: float

    def holds(self, values: Mapping[str, Any]) -> bool:
        """Return whether *values* meet the condition."""
        value = values.get(self.field)
        return is_finite_real_number(value) and value > self.limit

    def words(self) -> str:
        """Return the condition as a clause for the rulebook."""
        return f"{self.field} is above {self.limit:g}"


@dataclass(frozen=True)
class Among:
    """The template applies only while *field* is one of *options*."""

    field: str
    options: tuple[int, ...]

    def holds(self, values: Mapping[str, Any]) -> bool:
        """Return whether *values* meet the condition."""
        value = values.get(self.field)
        return _is_plain_number(value) and value in self.options

    def words(self) -> str:
        """Return the condition as a clause for the rulebook."""
        return f"{self.field} is {_join(self.options, 'or')}"


# ---------------------------------------------------------------------------
# Templates
# ---------------------------------------------------------------------------


@dataclass(frozen=True)
class Fault:
    """One departure from a template, before it is worded."""

    field: str
    value: Any
    finding: Finding
    facts: Mapping[str, Any] = field(default_factory=dict)


@dataclass(frozen=True, kw_only=True)
class Template:
    """The part every template shares: the field it judges, and when."""

    field: str
    when: Above | Among | None = None

    @property
    def fields(self) -> tuple[str, ...]:
        """Names of the fields this template reads."""
        return (self.field, *((self.when.field,) if self.when else ()))

    @property
    def codes(self) -> tuple[str, ...]:
        """Problem codes this template can report."""
        raise NotImplementedError

    def requirements(self) -> tuple[str, ...]:
        """Return the words that follow "must be" in the rulebook."""
        raise NotImplementedError

    def faults(
        self, values: Mapping[str, Any], supplied: Collection[str] | None
    ) -> Iterator[Fault]:
        """Yield each departure of *values* from this template."""
        raise NotImplementedError


@dataclass(frozen=True, kw_only=True)
class Within(Template):
    """A value inside a limit.

    Null is left to the checks for missing values. Anything else that is not a
    finite number is refused.
    """

    finding: Finding
    above: float | None = None
    at_least: float | None = None
    at_most: float | None = None
    unit: str = ""

    @property
    @override
    def codes(self) -> tuple[str, ...]:
        return _SCALAR_CODES

    @override
    def requirements(self) -> tuple[str, ...]:
        if self.at_least is not None and self.at_most is not None:
            text = f"between {self.at_least:g} and {self.at_most:g}"
        else:
            text = " and ".join(
                f"{words} {limit:g}"
                for words, limit in (
                    ("above", self.above),
                    ("at least", self.at_least),
                    ("at most", self.at_most),
                )
                if limit is not None
            )
        return ("finite", f"{text} {self.unit}".rstrip())

    @override
    def faults(self, values, supplied):
        value = values.get(self.field)
        if value is None:
            return
        if not (
            is_finite_real_number(value)
            and (self.above is None or value > self.above)
            and (self.at_least is None or value >= self.at_least)
            and (self.at_most is None or value <= self.at_most)
        ):
            yield Fault(self.field, value, self.finding)


@dataclass(frozen=True, kw_only=True)
class InOrder(Template):
    """A value below another. Compared only when both are finite numbers."""

    below: str
    finding: Finding

    @property
    @override
    def fields(self) -> tuple[str, ...]:
        return (self.field, self.below, *super().fields[1:])

    @property
    @override
    def codes(self) -> tuple[str, ...]:
        return (self.finding.code,)

    @override
    def requirements(self) -> tuple[str, ...]:
        return (f"less than ``{self.below}``",)

    @override
    def faults(self, values, supplied):
        low, high = values.get(self.field), values.get(self.below)
        if (
            is_finite_real_number(low)
            and is_finite_real_number(high)
            and float(low) >= float(high)
        ):
            yield Fault(self.field, low, self.finding)


@dataclass(frozen=True, kw_only=True)
class OneOf(Template):
    """One of a few allowed numbers, each with its meaning.

    Null is left to the checks for missing values. Everything else is refused.
    """

    allowed: Mapping[int, str]
    finding: Finding

    @property
    @override
    def codes(self) -> tuple[str, ...]:
        return (self.finding.code,)

    @override
    def requirements(self) -> tuple[str, ...]:
        meanings = [f"{key} ({text})" for key, text in self.allowed.items()]
        return (_join(meanings, "or"),)

    @override
    def faults(self, values, supplied):
        value = values.get(self.field)
        if value is not None and not (
            _is_plain_number(value) and value in tuple(self.allowed)
        ):
            yield Fault(self.field, value, self.finding)


@dataclass(frozen=True, kw_only=True)
class Present(Template):
    """An input that must be given, and not as null.

    A caller that passes the supplied fields also refuses a field that only
    carries its default.
    """

    finding: Finding

    @property
    @override
    def codes(self) -> tuple[str, ...]:
        return _ABSENT_CODES

    @override
    def requirements(self) -> tuple[str, ...]:
        return ("set",)

    @override
    def faults(self, values, supplied):
        if values.get(self.field) is None or (
            supplied is not None and self.field not in supplied
        ):
            yield Fault(self.field, None, self.finding)


@dataclass(frozen=True)
class Total:
    """The sum of one set of values, and what a message says about it."""

    total: float
    difference: float
    largest: str
    listing: str


@dataclass(frozen=True, kw_only=True)
class AddsUpTo(Template):
    """A set of values, each from 0 to *total*, that add up to *total*.

    *field* is read once for each part, and the caller binds the values by
    part. A difference up to ``exact_within`` passes, and one up to
    ``near_within`` is reported with ``near``, which the rule may turn into a
    warning. The first unusable part ends the check, as no sum can be taken.
    """

    parts: tuple[str, ...]
    part: str
    total: float
    exact_within: float
    near_within: float
    not_a_number: Finding
    outside: Finding
    all_zero: Finding
    near: Finding
    off: Finding

    @property
    @override
    def codes(self) -> tuple[str, ...]:
        return (*_SCALAR_CODES, self.all_zero.code, self.near.code, self.off.code)

    @override
    def requirements(self) -> tuple[str, ...]:
        return (
            f"a number from 0 to {self.total:g}, and the values must add up to "
            f"{self.total:g}. A difference of up to {self.exact_within:g} passes, "
            f"one of up to {self.near_within:g} is a warning, and a larger one is "
            "an error. The values cannot all be zero",
        )

    def add(self, values: Mapping[str, float]) -> Total:
        """Add *values* in the order of :attr:`parts`."""
        order = {part: index for index, part in enumerate(self.parts)}
        ordered = sorted(
            values.items(), key=lambda item: (order.get(item[0], len(order)), item[0])
        )
        total = sum(value for _, value in ordered)
        return Total(
            total=total,
            difference=abs(total - self.total),
            largest=max(ordered, key=lambda item: item[1])[0],
            listing=", ".join(f"{part}={value:.4f}" for part, value in ordered),
        )

    @override
    def faults(self, values, supplied):
        for part, value in values.items():
            number = is_finite_real_number(value)
            if not (number and 0.0 <= value <= self.total):
                finding = self.outside if number else self.not_a_number
                yield Fault(self.field, value, finding, {self.part: part})
                return
        result = self.add(values) if values else None
        if result is None or result.total == 0.0:
            yield Fault("", None, self.all_zero)
        elif result.difference > self.exact_within:
            near = result.difference <= self.near_within
            yield Fault(
                self.field,
                None,
                self.near if near else self.off,
                {
                    self.part: result.largest,
                    "total": result.total,
                    "difference": result.difference,
                    "listing": result.listing,
                    "near_within": self.near_within,
                },
            )


# ---------------------------------------------------------------------------
# Definitions
# ---------------------------------------------------------------------------


@dataclass(frozen=True, kw_only=True)
class Definition:
    """One rule, stated as data."""

    rule_id: str
    category: str
    #: Path of each field below ``sites.*.properties``. A ``{name}`` in a path
    #: takes each value ``each`` gives it.
    fields: Mapping[str, str]
    clauses: tuple[Template, ...]
    each: Mapping[str, tuple[str, ...]] = field(default_factory=dict)
    #: Options under ``model`` that decide whether the rule applies.
    options: tuple[str, ...] = ()
    #: Site fields that only name the site in a finding.
    identity: tuple[str, ...] = ("name", "gridiv")
    when_description: str = "always"
    #: What the templates cannot say, such as which check reports a null.
    remark: str = ""

    def __post_init__(self) -> None:
        """Refuse a definition whose fields and templates disagree."""
        used = {name for clause in self.clauses for name in clause.fields}
        if used != set(self.fields):
            raise ValueError(
                f"Rule {self.rule_id!r}: fields and templates name different "
                f"fields: {sorted(used ^ set(self.fields))}"
            )

    def reads(self) -> tuple[str, ...]:
        """Return the path of every field the rule reads."""
        return (
            *(f"sites.*.{name}" for name in self.identity),
            *self.options,
            *(
                f"sites.*.properties.{path.format(**dict(zip(self.each, chosen, strict=True)))}"
                for chosen in product(*self.each.values())
                for path in self.fields.values()
            ),
        )

    def codes(self) -> tuple[str, ...]:
        """Return the problem codes the rule can report."""
        return tuple(sorted({code for clause in self.clauses for code in clause.codes}))

    def report_path(self, name: str, facts: Mapping[str, Any]) -> str:
        """Return the path a finding gives for *name*, below its site.

        A finding names a surface without its ``land_cover`` block.
        """
        return self.fields[name].format(**facts).removeprefix("land_cover.")

    def statement(self) -> str:
        """Return the rulebook text of the rule."""
        scope = "".join(
            f"on each {name} ({_join([f'``{value}``' for value in values], 'and')})"
            for name, values in self.each.items()
        )
        groups: dict[tuple[Any, str], list[str]] = {}
        for clause in self.clauses:
            key = (clause.when, clause.field)
            groups.setdefault(key, []).extend(clause.requirements())
        sentences = []
        for (when, name), requirements in groups.items():
            condition = f"when {_quote(when.words(), when.field)}" if when else ""
            lead = ", ".join(part for part in (scope, condition) if part)
            text = f"``{name}`` must be {_join(requirements, 'and')}."
            sentences.append(f"{lead[0].upper()}{lead[1:]}, {text}" if lead else text)
        return " ".join([*sentences, self.remark]).strip()


def _quote(text: str, name: str) -> str:
    return re.sub(rf"\b{re.escape(name)}\b", f"``{name}``", text)


def judge(
    rule: Definition,
    values: Mapping[str, Any],
    *,
    supplied: Collection[str] | None = None,
    **facts: Any,
) -> list[Finding]:
    """Return what *rule* reports about *values*.

    Parameters
    ----------
    rule : Definition
        The rule to apply.
    values : mapping of str to Any
        The value of each field, unwrapped, by the name the definition gives
        it. An omitted name counts as null.
    supplied : collection of str, optional
        The fields the user wrote. Give it to refuse a needed input that only
        carries its default.
    **facts
        Words for the message patterns, such as the site label, and the value
        of each name in ``rule.each``.

    Returns
    -------
    list of Finding
        One finding per fault, in the order of the templates.
    """
    findings = []
    for clause in rule.clauses:
        if clause.when is not None and not clause.when.holds(values):
            continue
        for fault in clause.faults(values, supplied):
            known = {**facts, **fault.facts}
            path = rule.report_path(fault.field, known) if fault.field else ""
            value, pattern = fault.value, fault.finding
            words = {
                **values,
                **known,
                "field": fault.field,
                "value": value,
                "got": f"{value:g}" if is_finite_real_number(value) else repr(value),
            }
            code = pattern.code or (
                absent_field_code(path)
                if value is None
                else scalar_value_code(value, path)
            )
            findings.append(
                replace(
                    pattern,
                    message=pattern.message.format(**words),
                    fix=pattern.fix.format(**words),
                    note=pattern.note.format(**words),
                    code=code,
                    path=path,
                )
            )
    return findings
