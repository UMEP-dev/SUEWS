"""Present a single surface range comparison without registering a check."""

from dataclasses import dataclass

from ...core.field_names import bridge_columns
from ..comparisons import (
    BoundField,
    ComparisonPlan,
    ComparisonProblem,
    FieldProblem,
    bind_comparisons,
)
from ..read_conditions import compile_activation_graph
from ..rules.hard_invariants import InvariantViolation
from ..rules.land_cover_kernels import VEGETATED_SURFACES
from ..rules.site_kernels import scalar_value_code
from ..rules.typed_view import WAVE1_FIELD_KINDS, SiteView
from .rules_core import RuleMetadata, ValidationContext, ValidationResult


def _label(field: BoundField, value: object) -> str:
    node = field.node
    return f"{bridge_columns(node.owner.__name__)[node.name]} ({value})"


@dataclass(frozen=True, slots=True)
class _SurfaceRange:
    """Render the two endpoints of a surface range in model declaration order."""

    plan: ComparisonPlan
    category: str
    surface: str
    description: str

    def __call__(self, context: ValidationContext) -> list[ValidationResult]:
        """Judge every unblocked surface, including those with zero area."""
        results = []
        for site in context.view.sites:
            if (site.index, self.surface) in context.blocked_instances:
                continue
            block = site.model_surface(self.surface)
            if block is None:
                continue
            for problem in self.plan.evaluate(block):
                results.append(self._result(site, problem))
        return results

    def _result(
        self, site: SiteView, problem: FieldProblem | ComparisonProblem
    ) -> ValidationResult:
        if isinstance(problem, FieldProblem):
            (comparison,) = self.plan.comparisons
            field = problem.field
            parameter = f"{self.surface}.{field.node.name}"
            code = scalar_value_code(problem.value, parameter)
            detail = (
                f"{_label(field, problem.value)} must be in range "
                f"[{field.lower}, {field.upper}]"
            )
        else:
            comparison = problem.comparison
            parameter = f"{self.surface}.{comparison.left.node.name}"
            code = "value.wrong_order"
            detail = (
                f"{_label(comparison.left, problem.left_value)} must be less than "
                f"{_label(comparison.right, problem.right_value)}"
            )
        left, right = comparison.left, comparison.right
        return ValidationResult.from_violation(
            InvariantViolation(
                code=code,
                category=self.category,
                parameter=parameter,
                site_index=site.index,
                site_gridid=site.model_gridiv,
                message=f"{site.model_name} {self.description}: {detail}",
                suggested_value=(
                    f"Set {left.lower} <= {left.node.name} {comparison.op} "
                    f"{right.node.name} <= {right.upper}"
                ),
            )
        )


def bind_surface_range(metadata: RuleMetadata) -> _SurfaceRange:
    """Locate the surface from the catalogue and take the order from its model."""
    graph = compile_activation_graph()
    nodes = [graph.nodes[path] for path in metadata.judges_together]
    (owner_path,) = {node.owner_path for node in nodes}
    (kind,) = {WAVE1_FIELD_KINDS[node.name] for node in nodes}
    plan = bind_comparisons(graph, owner_path, kind=kind)
    paths = {field.node.path for field in plan.fields}
    if (
        len(plan.comparisons) != 1
        or len(paths) != 2
        or paths != set(metadata.judges_together)
        or paths != set(metadata.judges_alone)
    ):
        raise ValueError(f"{metadata.rule_id} must judge one pair of surface fields")
    surface = graph.nodes[owner_path].name
    description = dict(VEGETATED_SURFACES)[surface]
    return _SurfaceRange(plan, metadata.category, surface, description)
