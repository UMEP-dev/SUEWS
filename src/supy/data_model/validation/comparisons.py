"""Bind model-local comparisons to graph positions and evaluate one block."""

from collections.abc import Iterable, Mapping
from dataclasses import dataclass
from operator import lt
from types import MappingProxyType
from typing import Annotated, Any, Literal, Protocol, get_args, get_origin

from ..core.constraints import Compare, _declared_bounds
from .read_conditions import ActivationGraph, FieldNode
from .rules import typed_view
from .source_values import _default

_OPERATORS = MappingProxyType({"<": lt})


class Operand(Protocol):
    """One side of a bound comparison, named by its address in the field graph."""

    @property
    def address(self) -> str:
        """Return the address under which the operand's value is supplied."""


@dataclass(frozen=True, slots=True)
class BoundField:
    """One operand at its graph position, with its tightest model bounds."""

    node: FieldNode
    lower: float | None
    upper: float | None
    lower_strict: bool = False
    upper_strict: bool = False

    @property
    def address(self) -> str:
        """Return the field's position in the graph."""
        return self.node.path


def _has_annotated_part(annotation: Any) -> bool:
    """Return whether a part of a type, or a named type, may carry limits."""
    return (
        get_origin(annotation) is Annotated
        or hasattr(annotation, "__value__")  # a named type, ``type X = ...``
        or any(map(_has_annotated_part, get_args(annotation)))
    )


def _bind_field(node: FieldNode) -> BoundField:
    info = node.owner.model_fields[node.name]
    # Neither is read below; ignoring it would drop a limit or a default unseen.
    if _has_annotated_part(info.annotation):
        raise ValueError(f"Limits inside the type of {node.path}")
    if info.default_factory_takes_validated_data:
        raise ValueError(f"The default of {node.path} depends on other fields")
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

    comparison: Compare[Operand]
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


def compare_values(
    comparisons: Iterable[Compare[Operand]], values: Mapping[str, int | float]
) -> tuple[ComparisonProblem, ...]:
    """Judge the comparisons of one instance whose operands both have a value.

    *values* is keyed by operand address, so a field and a value derived from
    it stay apart. An operand without an entry leaves its comparisons unjudged.
    """
    problems = []
    for comparison in comparisons:
        left = values.get(comparison.left.address)
        right = values.get(comparison.right.address)
        if left is None or right is None:
            continue
        if not _OPERATORS[comparison.op](left, right):
            problems.append(ComparisonProblem(comparison, left, right))
    return tuple(problems)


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
        problems: list[FieldProblem] = []
        values: dict[str, int | float] = {}
        for field in self.fields:
            entry = _read(mapping, field.node, self.kind)
            if entry.state == "malformed":
                problems.append(FieldProblem(field, entry.raw, "malformed"))
            elif entry.state == "value":
                value = entry.value
                # An out-of-range number still participates in comparisons.
                values[field.address] = value
                if field.lower is not None and (
                    value < field.lower or (field.lower_strict and value == field.lower)
                ):
                    problems.append(FieldProblem(field, value, "below"))
                if field.upper is not None and (
                    value > field.upper or (field.upper_strict and value == field.upper)
                ):
                    problems.append(FieldProblem(field, value, "above"))
        return (*problems, *compare_values(self.comparisons, values))


def bind_comparisons(
    graph: ActivationGraph, owner_path: str, *, kind: typed_view.Kind
) -> ComparisonPlan:
    """Bind the owner's ``_comparisons`` to its immediate fields.

    Use the exact graph pattern for ``owner_path``, or the empty string for
    the root. All operands share the supplied numeric reading policy. An owner
    that declares no comparison is refused, a misspelt ``_comparisons`` included.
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
    # An empty plan never finds a problem, so it would pass for a satisfied one.
    if not declarations:
        raise ValueError(
            f"No _comparisons declared by {owner.__name__} at {owner_path!r}"
        )
    comparisons = []
    # The same directed relation is one check, in first-declaration order.
    for declaration in dict.fromkeys(declarations):
        if declaration.op not in _OPERATORS:
            raise ValueError(f"Unsupported comparison operator {declaration.op!r}")
        comparisons.append(
            Compare(bind(declaration.left), declaration.op, bind(declaration.right))
        )
    return ComparisonPlan(tuple(fields.values()), tuple(comparisons), kind)
