"""Let the dependency graph answer for a rule of the catalogue.

The relations of such a rule are declared once, on the classes that hold its
fields (``expects``, ``core.expectation``), with the rule's ID as ``check``.
The graph works out where each applies and judges it; this module words what
fails as findings of the rule. The rule keeps its ID, its page in the rulebook
and its problem codes.

A value that cannot be used is reported once, as a fault of its field, and holds
back every relation that rests on it.
"""

from __future__ import annotations

from collections.abc import Mapping
from functools import cache
import operator
import re
from typing import TYPE_CHECKING

import numpy as np
from pydantic import BaseModel

from ...core.type import RefValue
from ..expectations import _UsableValues, judge, only_check
from ..field_verdicts import judge_fields
from ..read_conditions import _parse_path, compile_activation_graph
from ..rules.site_kernels import scalar_value_code
from ..rules.typed_view import as_float
from .rules_core import RulesRegistry, ValidationResult

if TYPE_CHECKING:
    from ..expectations import Verdict
    from ..field_verdicts import FieldVerdict
    from .rules_core import ValidationContext

_SITE = re.compile(r"sites\[(\d+)\](?:\.|$)")
_COMPARED = {
    "<": "less than",
    "<=": "less than or equal to",
    ">": "greater than",
    ">=": "greater than or equal to",
}
_BOUNDS = {"ge": ">=", "gt": ">", "le": "<=", "lt": "<"}
_HOLDS = {
    ">=": operator.ge,
    ">": operator.gt,
    "<=": operator.le,
    "<": operator.lt,
}


def findings_from_graph(
    context: ValidationContext,
    rule_id: str,
    *,
    advice: str | None = None,
    advice_in_message: bool = False,
    reports_missing: bool = False,
) -> list[ValidationResult]:
    """Return what the graph finds wrong for the rule *rule_id*.

    These are the relations declared for the rule that do not hold, and the
    fields in its ``judges_alone`` whose value cannot be used.

    Parameters
    ----------
    context : ValidationContext
        What the rule is given.
    rule_id : str
        The rule, as named by ``Expect.check``.
    advice : str, optional
        What to do about a finding. ``{surface}`` stands for the land cover.
    advice_in_message : bool
        Whether the message gives the advice as well. Loading a configuration
        shows the message alone.
    reports_missing : bool
        Whether the rule also reports a needed field without a value, where
        its block is there.

    Returns
    -------
    list of ValidationResult
        One result per relation and per field that is not in order.

    Notes
    -----
    The document of *context* holds the values of a saved state in place of the
    configured starting values. A rule on starting values needs both, so it
    cannot be answered here yet.
    """
    document = context.view.raw if context.model is None else context.model
    graph = only_check(rule_id)
    names = {site.index: site for site in context.view.sites}

    def result(path: str, code: str, said: str, status: str = "ERROR"):
        site = names[int(_SITE.match(path)[1])]
        fix = advice and advice.format(surface=_surface(path))
        if fix and advice_in_message:
            said += f"; {fix[0].lower()}{fix[1:]}"
        return ValidationResult(
            status=status,
            category=RulesRegistry.get_metadata(rule_id).category,
            parameter=_short(path),
            site_index=site.index,
            site_gridid=site.model_gridiv,
            message=f"{site.model_name}: {said}",
            suggested_value=fix,
            code=code,
            path=path,
        )

    def is_asked(path: str) -> bool:
        index = int(_SITE.match(path)[1])
        return index in names and not any(
            (index, part) in context.blocked_instances for part in path.split(".")
        )

    values = _UsableValues(document, context.saved_states, graph=graph)
    alone = RulesRegistry.get_metadata(rule_id).judges_alone
    results = []
    for fault in judge_fields(values, tuple(p for p in alone if p in graph.nodes)):
        wanted = fault.state == "refused" or (
            reports_missing and fault.state == "missing"
        )
        # The block around the fields is no matter of this rule.
        if wanted and fault.pattern in alone and is_asked(fault.path):
            results.append(result(fault.path, *_of_field(values, fault)))
    for failed in judge(document, context.saved_states, graph=graph).failures:
        declared = failed.expected.declared
        if declared.check == rule_id and is_asked(failed.path):
            code, said = _of_relation(failed)
            status = "WARNING" if declared.warns else "ERROR"
            results.append(result(failed.path, code, said, status))
    return results


def _short(path: str) -> str:
    """Name a field of a site the way the findings on surfaces do."""
    inside = _SITE.sub("", path, count=1)
    return inside.removeprefix("properties.").removeprefix("land_cover.")


def _surface(path: str) -> str:
    _, found, rest = path.partition(".land_cover.")
    return rest.split(".")[0] if found else ""


def _of_relation(failed: Verdict) -> tuple[str, str]:
    """Return the problem code of a relation that fails, and what to say."""
    op = failed.expected.declared.op
    limits = failed.expected.limits
    value = f"{_short(failed.path)} ({failed.value})"
    if op == "within":
        low, high = failed.limits
        return "value.out_of_range", f"{value} must be in range [{low:g}, {high:g}]"
    if op not in _COMPARED:
        raise NotImplementedError(f"no wording for the relation {op!r}")
    if isinstance(limits[0], str):
        place = _at_same_site(limits[0], failed.path)
        other = f"{_short(place)} ({failed.limits[0]})"
        return "value.wrong_order", f"{value} must be {_COMPARED[op]} {other}"
    return (
        "value.out_of_range",
        f"{value} must be {_COMPARED[op]} {failed.limits[0]:g}",
    )


def _at_same_site(pattern: str, path: str) -> str:
    """Return the place of *pattern* that belongs to the field at *path*."""
    indices = iter(re.findall(r"\[(\d+)\]", path))
    return re.sub(r"\.\*", lambda _: f"[{next(indices)}]", pattern)


def _of_field(values: _UsableValues, fault: FieldVerdict) -> tuple[str, str]:
    """Return the problem code of a field that is not in order, and what to say."""
    on_model = isinstance(values.config, BaseModel)
    value = values._walk(_parse_path(fault.path)[0])
    if isinstance(value, RefValue):
        value = value.value
    elif isinstance(value, Mapping) and "value" in value and not on_model:
        value = value["value"]
    name = _short(fault.path)
    if fault.state == "missing" or value is None:
        code = scalar_value_code(None, fault.pattern)
        default = "" if on_model else " (omit the field to use its default)"
        return code, f"{name} needs a value{default}"
    if isinstance(value, str) and not on_model:
        number = as_float(value)  # A file may hold a number in quotes.
        value = value if number is None else number
    if isinstance(value, np.generic):
        value = value.item()
    if isinstance(value, (Mapping, list, tuple)):
        kind = "a block" if isinstance(value, Mapping) else "a list"
        return "value.wrong_type", f"{name} must be a number, got {kind}"
    code = scalar_value_code(value, fault.pattern)
    if code == "value.not_finite":
        return code, f"{name} ({value}) must be a finite number"
    if code == "value.out_of_range":
        limits = _limits(fault.pattern)
        if any(not _HOLDS[sign](value, limit) for sign, limit in limits.items()):
            return code, f"{name} ({value}) must be {_in_words(limits)}"
        if not on_model:  # The fault is what stands beside the number.
            said = f"{name} must be a number, or a block of 'value' and 'ref' alone"
            return "value.wrong_type", said
    return "value.wrong_type", f"{name} must be a number, got {value!r}"


@cache
def _limits(pattern: str) -> Mapping[str, float]:
    """Return the limits declared for the field, by the sign of each."""
    node = compile_activation_graph().nodes[pattern]
    return {
        sign: getattr(rule, name)
        for rule in node.owner.model_fields[node.name].metadata
        for name, sign in _BOUNDS.items()
        if getattr(rule, name, None) is not None
    }


def _in_words(limits: Mapping[str, float]) -> str:
    if set(limits) == {">=", "<="}:
        return f"in range [{limits['>=']:g}, {limits['<=']:g}]"
    return " and ".join(f"{_COMPARED[sign]} {n:g}" for sign, n in limits.items())
