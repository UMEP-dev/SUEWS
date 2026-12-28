"""Bind model-local comparisons to graph positions and evaluate one block."""

from collections.abc import Mapping
from dataclasses import dataclass
from operator import lt
from types import MappingProxyType
from typing import Literal

from ..core.constraints import Compare, _declared_bounds
from .read_conditions import ActivationGraph, FieldNode
from .rules import typed_view
from .source_values import _default

_OPERATORS = MappingProxyType({"<": lt})


@dataclass(frozen=True, slots=True)
class BoundField:
    """One operand at its graph position, with its tightest model bounds."""

    node: FieldNode
    lower: float | None
    upper: float | None
    lower_strict: bool = False
    upper_strict: bool = False


def _bind_field(node: FieldNode) -> BoundField:
    limits: dict[str, float] = {}
    for key, value in _declared_bounds(node.owner, node.name):
        if value is None:
            continue
        # Repeated constraints can resolve differently on a scalar and a union.
        if key in limits and limits[key] != value:
            raise ValueError(f"Conflicting {key} bounds for {node.path}")
        limits[key] = value

    ge, le = limits.get("ge"), limits.get("le")
    gt, lt = limits.get("gt"), limits.get("lt")
    # Both limits apply on a mixed side, so a strict limit wins a tie.
    lower_strict = gt is not None and (ge is None or gt >= ge)
    upper_strict = lt is not None and (le is None or lt <= le)
    return BoundField(
        node,
        gt if lower_strict else ge,
        lt if upper_strict else le,
        lower_strict,
        upper_strict,
    )


@dataclass(frozen=True, slots=True)
class FieldProblem:
    """A malformed raw entry or a number outside its field's bounds."""

    field: BoundField
    value: object
    reason: Literal["malformed", "below", "above"]


@dataclass(frozen=True, slots=True)
class ComparisonProblem:
    """A declared relation that failed for two readable numbers."""

    comparison: Compare[BoundField]
    left_value: int | float
    right_value: int | float


def _read(
    mapping: Mapping[str, object], node: FieldNode, kind: typed_view.Kind
) -> typed_view.FieldRead:
    """Apply a declared scalar default only when the local key is absent."""
    entry = typed_view.read_field(mapping, node.name, kind)
    if entry.state != "missing":
        return entry
    default = _default(node.owner, node.name)
    if default is None:
        return entry
    return typed_view.read_field(None, node.name, kind, default=default, renames=False)


@dataclass(frozen=True, slots=True)
class ComparisonPlan:
    """Comparisons at one owner path, in declaration order."""

    fields: tuple[BoundField, ...]
    comparisons: tuple[Compare[BoundField], ...]
    kind: typed_view.Kind

    def evaluate(
        self, mapping: Mapping[str, object]
    ) -> tuple[FieldProblem | ComparisonProblem, ...]:
        """Read each operand once and return field problems before comparisons."""
        problems: list[FieldProblem | ComparisonProblem] = []
        values: dict[str, int | float] = {}
        for field in self.fields:
            entry = _read(mapping, field.node, self.kind)
            if entry.state == "malformed":
                problems.append(FieldProblem(field, entry.raw, "malformed"))
            elif entry.state == "value":
                value = entry.value
                # An out-of-range number still participates in comparisons.
                values[field.node.name] = value
                if field.lower is not None and (
                    value < field.lower or (field.lower_strict and value == field.lower)
                ):
                    problems.append(FieldProblem(field, value, "below"))
                if field.upper is not None and (
                    value > field.upper or (field.upper_strict and value == field.upper)
                ):
                    problems.append(FieldProblem(field, value, "above"))

        for comparison in self.comparisons:
            left = values.get(comparison.left.node.name)
            right = values.get(comparison.right.node.name)
            if left is None or right is None:
                continue
            if not _OPERATORS[comparison.op](left, right):
                problems.append(ComparisonProblem(comparison, left, right))
        return tuple(problems)


def bind_comparisons(
    graph: ActivationGraph, owner_path: str, *, kind: typed_view.Kind
) -> ComparisonPlan:
    """Bind the owner's ``_comparisons`` to its immediate fields.

    Use the exact graph pattern for ``owner_path``, or the empty string for
    the root. All operands share the supplied numeric reading policy.
    """
    if not isinstance(kind, typed_view.Kind) or kind is typed_view.Kind.BOOL:
        raise ValueError(f"Expected a numeric field kind, got {kind!r}")
    nodes = {
        node.name: node
        for node in graph.nodes.values()
        if node.owner_path == owner_path
    }
    if not nodes:
        raise ValueError(f"Unknown comparison owner path {owner_path!r}")
    owner = next(iter(nodes.values())).owner
    fields: dict[str, BoundField] = {}

    def bind(name: str) -> BoundField:
        if name not in nodes:
            raise ValueError(f"Unknown local field {name!r} at {owner_path!r}")
        if name not in fields:
            fields[name] = _bind_field(nodes[name])
        return fields[name]

    declarations: tuple[Compare[str], ...] = getattr(owner, "_comparisons", ())
    comparisons = []
    # The same directed relation is one check, in first-declaration order.
    for declaration in dict.fromkeys(declarations):
        if declaration.op not in _OPERATORS:
            raise ValueError(f"Unsupported comparison operator {declaration.op!r}")
        comparisons.append(
            Compare(bind(declaration.left), declaration.op, bind(declaration.right))
        )
    return ComparisonPlan(tuple(fields.values()), tuple(comparisons), kind)
