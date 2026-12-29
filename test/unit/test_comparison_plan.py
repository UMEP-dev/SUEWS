"""Exercise local comparison plans independently of any validator rule."""

from collections import Counter, UserDict
from dataclasses import dataclass
from typing import Annotated, ClassVar

from annotated_types import Interval as NumericInterval
from pydantic import BaseModel, Field, PositiveInt, create_model
from typing_extensions import TypeAliasType
import pytest

from supy.data_model.core.constraints import Compare
from supy.data_model.validation.comparisons import (
    ComparisonProblem,
    FieldProblem,
    bind_comparisons,
    compare_values,
)
from supy.data_model.validation.read_conditions import compile_activation_graph
from supy.data_model.validation.rules.typed_view import Kind

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]


class Interval(BaseModel):
    start: int
    pivot: int = Field(default=5, ge=0, le=10)
    end: int = Field(ge=2)

    _comparisons: ClassVar[tuple[Compare[str], ...]] = (
        Compare("pivot", "<", "end"),
        Compare("start", "<", "pivot"),
        Compare("start", "<", "end"),
    )


class Batch(BaseModel):
    reference: Interval
    samples: list[Interval]


@pytest.fixture
def plan():
    return bind_comparisons(
        compile_activation_graph(Batch), "samples.*", kind=Kind.INT_NO_BOOL
    )


def test_binding_reuses_fields_at_the_exact_graph_position():
    graph = compile_activation_graph(Batch)
    for path in ("reference", "samples.*"):
        bound = bind_comparisons(graph, path, kind=Kind.INT_NO_BOOL)
        pivot, end, start = bound.fields
        assert pivot.node is graph.nodes[f"{path}.pivot"]
        assert end.node is graph.nodes[f"{path}.end"]
        assert start.node is graph.nodes[f"{path}.start"]
        assert (pivot.lower, pivot.upper) == (0, 10)
        assert (end.lower, end.upper) == (2, None)
        assert (start.lower, start.upper) == (None, None)

        for comparison, (left, right) in zip(
            bound.comparisons, ((pivot, end), (start, pivot), (start, end)), strict=True
        ):
            assert comparison.left is left
            assert comparison.right is right
            assert comparison.op == "<"


def test_operand_cannot_reach_a_field_on_another_owner():
    class Outer(BaseModel):
        start: int
        inner: Interval
        _comparisons: ClassVar[tuple[Compare[str], ...]] = (
            Compare("start", "<", "inner.end"),
        )

    graph = compile_activation_graph(Outer)
    assert "inner.end" in graph.nodes
    with pytest.raises(ValueError, match="Unknown local field"):
        bind_comparisons(graph, "", kind=Kind.INT_NO_BOOL)


def test_unknown_operator_is_never_interpreted_as_less_than():
    class Invalid(Interval):
        _comparisons: ClassVar[tuple[Compare[str], ...]] = (
            Compare("start", "?", "end"),
        )

    graph = compile_activation_graph(Invalid)
    with pytest.raises(ValueError, match="Unsupported comparison operator"):
        bind_comparisons(graph, "", kind=Kind.INT_NO_BOOL)


@pytest.mark.parametrize(
    ("path", "kind", "message"),
    [
        ("samples.*", Kind.BOOL, "Expected a numeric field kind"),
        ("samples", Kind.INT_NO_BOOL, "Unknown comparison owner path"),
    ],
)
def test_binding_refuses_a_boolean_kind_and_an_unknown_block(path, kind, message):
    graph = compile_activation_graph(Batch)
    with pytest.raises(ValueError, match=message):
        bind_comparisons(graph, path, kind=kind)


class NoDeclaration(BaseModel):
    start: int
    end: int


class EmptyDeclaration(NoDeclaration):
    _comparisons: ClassVar[tuple[Compare[str], ...]] = ()


class MisspeltDeclaration(NoDeclaration):
    _comparison: ClassVar[tuple[Compare[str], ...]] = (Compare("start", "<", "end"),)


@pytest.mark.parametrize(
    "model", [NoDeclaration, EmptyDeclaration, MisspeltDeclaration]
)
def test_binding_refuses_a_block_that_declares_no_comparison(model):
    graph = compile_activation_graph(model)
    with pytest.raises(
        ValueError, match=f"No _comparisons declared by {model.__name__}"
    ):
        bind_comparisons(graph, "", kind=Kind.INT_NO_BOOL)


def assert_field(problem, field, value, reason):
    assert isinstance(problem, FieldProblem)
    assert problem.field is field
    assert problem.value == value
    assert problem.reason == reason


def assert_comparison(problem, comparison, left, right):
    assert isinstance(problem, ComparisonProblem)
    assert problem.comparison is comparison
    assert (problem.left_value, problem.right_value) == (left, right)


def test_each_field_read_once_then_all_failed_comparisons_in_order(plan):
    reads = Counter()

    class CountedInput(UserDict):
        def __getitem__(self, key):
            reads[key] += 1
            return super().__getitem__(key)

    sample = CountedInput(start=12, end=1, pivot="11")
    pivot, end, _ = plan.fields
    first, second, third = plan.comparisons

    above, below, a, b, c = plan.evaluate(sample)

    assert reads == {"pivot": 1, "end": 1, "start": 1}
    assert_field(above, pivot, 11, "above")
    assert_field(below, end, 1, "below")
    assert_comparison(a, first, 11, 1)
    assert_comparison(b, second, 12, 11)
    assert_comparison(c, third, 12, 1)


def test_repeated_relation_runs_once_in_first_declaration_order():
    class Reordered(Interval):
        _comparisons: ClassVar[tuple[Compare[str], ...]] = (
            Compare("start", "<", "end"),
            Compare("pivot", "<", "end"),
            Compare("start", "<", "end"),
        )

    bound = bind_comparisons(
        compile_activation_graph(Reordered), "", kind=Kind.INT_NO_BOOL
    )
    start, end, pivot = bound.fields
    assert (start.node.name, end.node.name, pivot.node.name) == (
        "start",
        "end",
        "pivot",
    )
    first, second = bound.comparisons

    below, above, a, b = bound.evaluate({"pivot": 11, "end": 1, "start": 3})

    assert_field(below, end, 1, "below")
    assert_field(above, pivot, 11, "above")
    assert_comparison(a, first, 3, 1)
    assert_comparison(b, second, 11, 1)


def test_omission_uses_default_only_where_declared(plan):
    first, second, _ = plan.comparisons
    (equal_end,) = plan.evaluate({"end": 5})
    (equal_start,) = plan.evaluate({"start": 5})
    assert_comparison(equal_end, first, 5, 5)
    assert_comparison(equal_start, second, 5, 5)


@pytest.mark.parametrize("pivot", [None, {}], ids=["null", "placeholder"])
def test_unavailable_pivot_blocks_only_its_consumers(plan, pivot):
    (independent,) = plan.evaluate({"start": 7, "pivot": pivot, "end": 3})
    assert_comparison(independent, plan.comparisons[2], 7, 3)


@pytest.mark.parametrize("raw", [{"value": "unknown"}, True], ids=["wrapped", "bool"])
def test_malformed_pivot_keeps_raw_input_and_independent_failure(plan, raw):
    malformed, independent = plan.evaluate({"start": 7, "pivot": raw, "end": 3})
    assert_field(malformed, plan.fields[0], raw, "malformed")
    assert_comparison(independent, plan.comparisons[2], 7, 3)


def test_each_sample_supplies_fresh_values_at_inclusive_limits(plan):
    assert plan.evaluate({"start": -1, "pivot": 0, "end": 2}) == ()
    pivot_end, start_end = plan.evaluate({"start": 9, "pivot": 10, "end": 8})
    assert_comparison(pivot_end, plan.comparisons[0], 10, 8)
    assert_comparison(start_end, plan.comparisons[2], 9, 8)
    assert plan.evaluate({"start": 9, "pivot": 10, "end": 11}) == ()


def test_one_sided_strict_limits_keep_all_readable_relations():
    class OpenInterval(Interval):
        start: int = Field(lt=5)
        end: int = Field(gt=5)

    plan = bind_comparisons(
        compile_activation_graph(OpenInterval), "", kind=Kind.INT_NO_BOOL
    )
    _, end, start = plan.fields
    assert plan.evaluate({"start": -1, "end": 11}) == ()

    # Both endpoints equal the omitted pivot's default.
    below, above, *relations = plan.evaluate({"start": 5, "end": 5})
    assert_field(below, end, 5, "below")
    assert_field(above, start, 5, "above")
    for problem, comparison in zip(relations, plan.comparisons, strict=True):
        assert_comparison(problem, comparison, 5, 5)


def test_mixed_limits_apply_the_tighter_bound_on_each_side():
    class MixedInterval(Interval):
        pivot: int = Field(default=5, ge=0, gt=2, le=8, lt=10)
        end: int = Field(ge=5, gt=3, le=12, lt=10)

    plan = bind_comparisons(
        compile_activation_graph(MixedInterval), "", kind=Kind.INT_NO_BOOL
    )
    pivot, end, _ = plan.fields
    # Effective intervals are (2, 8] and [5, 10).
    assert plan.evaluate({"pivot": 3, "end": 5}) == ()
    assert plan.evaluate({"pivot": 8, "end": 9}) == ()
    for low, high in ((2, 10), (1, 11)):
        below, above = plan.evaluate({"pivot": low, "end": high})
        assert_field(below, pivot, low, "below")
        assert_field(above, end, high, "above")
    above, below, order = plan.evaluate({"pivot": 9, "end": 4})
    assert_field(above, pivot, 9, "above")
    assert_field(below, end, 4, "below")
    assert_comparison(order, plan.comparisons[0], 9, 4)


def test_a_strict_limit_wins_over_an_equal_inclusive_one():
    class Tied(Interval):
        pivot: int = Field(default=5, ge=0, gt=0, le=10, lt=10)

    plan = bind_comparisons(compile_activation_graph(Tied), "", kind=Kind.INT_NO_BOOL)
    pivot = plan.fields[0]

    assert (pivot.lower, pivot.upper) == (0, 10)
    assert pivot.lower_strict and pivot.upper_strict
    (below,) = plan.evaluate({"start": -1, "pivot": 0, "end": 20})
    assert_field(below, pivot, 0, "below")
    (above,) = plan.evaluate({"start": -1, "pivot": 10, "end": 20})
    assert_field(above, pivot, 10, "above")


def test_grouped_limit_keeps_an_earlier_bound_on_the_other_side():
    class Grouped(Interval):
        start: Annotated[int, Field(ge=0), NumericInterval(lt=5)]

    plan = bind_comparisons(
        compile_activation_graph(Grouped), "", kind=Kind.INT_NO_BOOL
    )
    (below,) = plan.evaluate({"start": -1})
    assert_field(below, plan.fields[2], -1, "below")
    assert plan.evaluate({"start": 0}) == ()


def test_binding_refuses_ambiguous_repeated_limits():
    class Repeated(Interval):
        start: Annotated[int, Field(gt=-1)] = Field(gt=0)

    with pytest.raises(ValueError, match=r"Conflicting gt bounds.*start"):
        bind_comparisons(compile_activation_graph(Repeated), "", kind=Kind.INT_NO_BOOL)


@pytest.mark.parametrize(
    "annotation", [PositiveInt | None, TypeAliasType("AboveZero", PositiveInt)]
)
def test_binding_refuses_a_limit_inside_the_type(annotation):
    inside = create_model("Inside", __base__=Interval, start=(annotation, ...))

    with pytest.raises(ValueError, match=r"Limits inside the type of start"):
        bind_comparisons(compile_activation_graph(inside), "", kind=Kind.INT_NO_BOOL)


def test_binding_refuses_a_default_taken_from_other_fields():
    class Dependent(Interval):
        end: int = Field(default_factory=lambda data: data["pivot"])

    with pytest.raises(ValueError, match=r"default of end depends on other fields"):
        bind_comparisons(compile_activation_graph(Dependent), "", kind=Kind.INT_NO_BOOL)


@pytest.mark.parametrize(
    ("kind", "start", "pivot", "expected"),
    [
        (Kind.FLOAT, 5.5, 5, (5.5, 5.0)),
        (Kind.INT_NO_BOOL, 5.5, 5, "malformed"),
        (Kind.FLOAT, True, 1, (1.0, 1.0)),
        (Kind.FLOAT_NO_BOOL, True, 1, "malformed"),
    ],
)
def test_the_supplied_numeric_policy_decides_what_is_read(kind, start, pivot, expected):
    plan = bind_comparisons(compile_activation_graph(Interval), "", kind=kind)
    (problem,) = plan.evaluate({"start": start, "pivot": pivot, "end": 9})
    if expected == "malformed":
        assert problem.reason == expected
    else:
        assert (problem.left_value, problem.right_value) == expected


@pytest.mark.parametrize(
    ("declaration", "sample", "before", "after"),
    [
        ({"ge": 4}, {"start": 1, "pivot": 3, "end": 9}, [], [(3, "below")]),
        ({"le": 8}, {"start": 1, "pivot": 9, "end": 11}, [], [(9, "above")]),
        ({"default": 9}, {"start": 1, "end": 7}, [], [(9, 7)]),
        (
            {"default": ..., "default_factory": lambda: 9},
            {"start": 1, "end": 7},
            [],
            [(9, 7)],
        ),
        ({"default": ...}, {"start": 5, "end": 9}, [(5, 5)], []),
    ],
    ids=["lower", "upper", "default", "factory", "required"],
)
def test_changing_one_declaration_changes_only_its_own_outcome(
    declaration, sample, before, after
):
    def outcome(**changed):
        settings = {"default": 5, "ge": 0, "le": 10} | changed
        if settings["default"] is ...:
            del settings["default"]
        model = create_model("One", __base__=Interval, pivot=(int, Field(**settings)))
        plan = bind_comparisons(
            compile_activation_graph(model), "", kind=Kind.INT_NO_BOOL
        )
        return [
            (problem.value, problem.reason)
            if isinstance(problem, FieldProblem)
            else (problem.left_value, problem.right_value)
            for problem in plan.evaluate(sample)
        ]

    assert outcome() == before
    assert outcome(**declaration) == after


def test_declared_order_is_the_order_that_is_checked():
    class Flipped(Interval):
        _comparisons: ClassVar[tuple[Compare[str], ...]] = (
            Compare("end", "<", "start"),
        )

    plan = bind_comparisons(
        compile_activation_graph(Flipped), "", kind=Kind.INT_NO_BOOL
    )
    (problem,) = plan.evaluate({"start": 3, "end": 9})
    assert_comparison(problem, plan.comparisons[0], 9, 3)
    assert plan.evaluate({"start": 9, "end": 3}) == ()


def test_declaration_adds_nothing_to_the_graph_or_the_schema():
    class Undeclared(Interval):
        _comparisons: ClassVar[tuple[Compare[str], ...]] = ()

    graph = compile_activation_graph(Interval)
    assert graph.sources == frozenset()
    assert graph.gated == graph.edges == {}
    assert graph.nodes.keys() == compile_activation_graph(Undeclared).nodes.keys()
    declared, undeclared = (
        model.model_json_schema() | {"title": ""} for model in (Interval, Undeclared)
    )
    assert declared == undeclared


def test_operands_are_kept_apart_by_their_graph_position(plan):
    reference = bind_comparisons(
        compile_activation_graph(Batch), "reference", kind=Kind.INT_NO_BOOL
    )
    _, _, sample_start = plan.fields
    _, _, reference_start = reference.fields
    assert reference_start.address == "reference.start"
    assert sample_start.address == "samples.*.start"

    # The same field of the same class, at two positions.
    relation = Compare(reference_start, "<", sample_start)
    values = {reference_start.address: 9, sample_start.address: 1}
    (problem,) = compare_values((relation,), values)
    assert_comparison(problem, relation, 9, 1)


def test_operand_can_be_a_value_that_is_not_a_field(plan):
    @dataclass(frozen=True)
    class Result:
        address: str

    pivot, _, start = plan.fields
    first = Result(f"{start.address}@first")
    relation = Compare(first, "<", pivot)
    # The field that the result comes from has a value of its own.
    values = {start.address: 1, first.address: 7, pivot.address: 5}

    (problem,) = compare_values((relation, plan.comparisons[1]), values)

    assert_comparison(problem, relation, 7, 5)
    # Without its value the relation is not judged, not even against zero.
    assert compare_values((relation,), {start.address: 1, pivot.address: -1}) == ()
