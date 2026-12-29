"""Judge the deciduous porosity with a check that is not registered.

A catalogue row cannot exercise an unregistered callable, distinguish its
direct findings from withheld ones, or detect a call whose result is discarded.
The registered rule asks the dependency graph instead. It judges the order only
where there are deciduous trees, and only between two numbers in range, so the
two are no longer compared result by result.
"""

from contextlib import contextmanager
from copy import deepcopy
from dataclasses import FrozenInstanceError
import sys

from edited_sample import edit, sample_with
from pydantic import Field
import pytest

from supy import validate_config
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.core.site import DectrProperties
from supy.data_model.validation.catalogue import RulesRegistry, ValidationContext
from supy.data_model.validation.catalogue.land_cover_rules import (
    validate_deciduous_porosity_range,
)
from supy.data_model.validation.catalogue.surface_constraints import bind_surface_range
from supy.data_model.validation.catalogue.waiting import per_surface
from supy.data_model.validation.comparisons import ComparisonPlan
from supy.data_model.validation.model_judge import model_context
from supy.data_model.validation.read_conditions import (
    compile_activation_graph,
    pattern_of,
)

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

RULE = "deciduous_porosity_range"
COVER = "sites[0].properties.land_cover"
MINIMUM = f"{COVER}.dectr.porosity_min_deciduous"
MAXIMUM = f"{COVER}.dectr.porosity_max_deciduous"
ORDER = "value.wrong_order"
RANGE = "value.out_of_range"


@pytest.fixture
def adapter():
    return bind_surface_range(RulesRegistry.get_metadata(RULE))


def test_plan_binds_the_strict_order_at_the_deciduous_surface(adapter):
    plan = adapter.plan
    assert isinstance(plan, ComparisonPlan)
    with pytest.raises(FrozenInstanceError):
        adapter.plan = plan

    nodes = compile_activation_graph().nodes
    (order,) = plan.comparisons
    assert order.left.node is nodes[pattern_of(MINIMUM)]
    assert order.op == "<"
    assert order.right.node is nodes[pattern_of(MAXIMUM)]
    meta = RulesRegistry.get_metadata(RULE)
    paths = {field.node.path for field in plan.fields}
    assert paths == set(meta.judges_alone) == set(meta.judges_together)
    assert meta.waits_for == per_surface(
        "sfr", order.left.node.name, order.right.node.name, surfaces=("dectr",)
    )


def _bind_porosity(monkeypatch, minimum, maximum):
    fields = DectrProperties.model_fields
    for path, limits in ((MINIMUM, minimum), (MAXIMUM, maximum)):
        name = path.rsplit(".", 1)[-1]
        field = deepcopy(fields[name])
        field.metadata = limits.metadata
        monkeypatch.setitem(fields, name, field)
    return bind_surface_range(RulesRegistry.get_metadata(RULE))


def _assert_remedy(result, *inequalities):
    assert "None" not in result.message
    remedy = "".join(result.suggested_value.split())
    assert "None" not in remedy
    for inequality in inequalities:
        assert inequality.replace(" ", "") in remedy
    assert "porosity_min_deciduous<porosity_max_deciduous" in remedy


def test_remedy_excludes_ordered_pair_above_minimum_field_limit(monkeypatch):
    check = _bind_porosity(monkeypatch, Field(ge=0.1, le=0.5), Field(ge=0.1, le=0.9))
    (result,) = check(ValidationContext(sample_with({MINIMUM: 0.6, MAXIMUM: 0.7})))

    assert result.code == RANGE
    assert "[0.1,0.5]" in result.message.replace(" ", "")
    _assert_remedy(
        result,
        "0.1 <= porosity_min_deciduous <= 0.5",
        "0.1 <= porosity_max_deciduous <= 0.9",
    )


def test_equal_numeric_limits_with_different_open_ends(monkeypatch):
    check = _bind_porosity(monkeypatch, Field(ge=0.1, lt=0.9), Field(gt=0.1, le=0.9))
    results = check(ValidationContext(sample_with({MINIMUM: 0.9, MAXIMUM: 0.1})))

    assert [result.code for result in results] == [RANGE, RANGE, ORDER]
    assert "[0.1,0.9)" in results[0].message.replace(" ", "")
    assert "(0.1,0.9]" in results[1].message.replace(" ", "")
    for result in results:
        _assert_remedy(
            result,
            "0.1 <= porosity_min_deciduous",
            "porosity_min_deciduous < 0.9",
            "0.1 < porosity_max_deciduous",
            "porosity_max_deciduous <= 0.9",
        )


def test_equal_strict_limits_keep_the_short_correction(monkeypatch):
    limits = Field(gt=0.1, lt=0.9)
    check = _bind_porosity(monkeypatch, limits, limits)
    (result,) = check(ValidationContext(sample_with({MINIMUM: 0.1, MAXIMUM: 0.8})))
    assert result.code == RANGE
    assert "(0.1, 0.9)" in result.message
    assert result.suggested_value == (
        "Set 0.1 < porosity_min_deciduous < porosity_max_deciduous < 0.9"
    )


def test_one_sided_limits_are_strict_when_bounds_tie(monkeypatch):
    check = _bind_porosity(monkeypatch, Field(le=0.5, lt=0.5), Field(ge=0.4, gt=0.4))
    results = check(ValidationContext(sample_with({MINIMUM: 0.5, MAXIMUM: 0.4})))

    assert [result.code for result in results] == [RANGE, RANGE, ORDER]
    assert "0.5]" not in results[0].message.replace(" ", "")
    assert "[0.4" not in results[1].message.replace(" ", "")
    for result in results:
        _assert_remedy(
            result, "porosity_min_deciduous < 0.5", "0.4 < porosity_max_deciduous"
        )


def _run(adapter, context, *, invalid_paths=()):
    """Return what the check says by itself, and in place of the registered rule."""
    isolated = RulesRegistry(rule_ids=(RULE,))
    isolated.rules = {RULE: adapter}

    direct = adapter(context)
    results, records = isolated.run_validation_with_records(
        context, invalid_paths=invalid_paths
    )
    (record,) = records
    assert record.rule_id == RULE
    assert record.issue_count == len(results)
    return direct, results, record


@pytest.mark.parametrize(
    "edits, codes, held",
    [
        pytest.param({}, [], (), id="sample-at-inclusive-limits"),
        pytest.param({MINIMUM: 0.4, MAXIMUM: 0.4}, [ORDER], (), id="equal"),
        pytest.param({MINIMUM: 0.7, MAXIMUM: 0.3}, [ORDER], (), id="reversed"),
        pytest.param({MINIMUM: ..., MAXIMUM: 0.15}, [ORDER], (), id="default-minimum"),
        pytest.param({MINIMUM: None, MAXIMUM: 0.15}, [], (MINIMUM,), id="null-minimum"),
        pytest.param({MAXIMUM: ..., MINIMUM: 0.65}, [ORDER], (), id="default-maximum"),
        pytest.param(
            {MAXIMUM: {"value": "bad"}},
            ["value.wrong_type"],
            (MAXIMUM,),
            id="malformed",
        ),
        pytest.param(
            {MINIMUM: 0.95, MAXIMUM: 0.05},
            [RANGE, RANGE, ORDER],
            (MINIMUM, MAXIMUM),
            id="both-outside",
        ),
    ],
)
def test_raw_porosity(adapter, edits, codes, held):
    direct, results, record = _run(adapter, ValidationContext(sample_with(edits)))

    assert [r.code for r in direct] == codes
    assert all(r.status == "ERROR" for r in direct)
    assert [r.code for r in results] == ([] if held else codes)
    assert record.blocked_by == held
    assert (record.status, record.reason) == (
        ("blocked", "invalid_input") if held else ("completed", None)
    )


def test_no_trees_no_porosity(adapter):
    # Transfer the sample's tree fraction to paving to keep the total unchanged.
    edits = {f"{COVER}.dectr.sfr": 0.0, f"{COVER}.paved.sfr": 0.45, MAXIMUM: 0.1}
    direct, results, record = _run(adapter, ValidationContext(sample_with(edits)))

    assert [r.code for r in direct] == [ORDER]
    assert results == []
    assert record.status == "not_applicable"


@pytest.mark.parametrize(
    "low, high, codes",
    [
        (0.3, 0.6, []),
        (0.5, 0.5, [ORDER]),
        (0.05, 0.95, [RANGE, RANGE]),
        (0.95, 0.05, [RANGE, RANGE, ORDER]),
        (float("inf"), 0.7, ["value.not_finite"]),
    ],
)
def test_live_porosity(adapter, sample_config_loaded, low, high, codes):
    config = sample_config_loaded.model_copy(deep=True)
    trees = config.sites[0].properties.land_cover.dectr
    trees.porosity_min_deciduous.value = low
    trees.porosity_max_deciduous.value = high

    direct, results, record = _run(adapter, model_context(config, (RULE,)))

    assert [r.code for r in direct] == codes
    assert [r.code for r in results] == codes
    assert record.status == "completed"
    assert record.blocks == bool(codes)


@pytest.mark.parametrize("live", [False, True], ids=["raw", "edited"])
def test_only_the_site_with_a_refused_operand_is_held(adapter, live):
    data = sample_with({"sites[0].gridiv": 17})
    data["sites"].append({**deepcopy(data["sites"][0]), "gridiv": 42, "name": "Second"})
    if live:
        config = SUEWSConfig.from_dict(data)
        for site in config.sites:
            site.properties.land_cover.dectr.porosity_min_deciduous.value = 0.9
        config.sites[1].properties.land_cover.dectr.porosity_max_deciduous.value = 0.4
        context = model_context(config, (RULE,))
        # A built model is not loaded again. Supply the earlier refusal explicitly.
        invalid_paths = (MINIMUM,)
        first_code = ORDER
    else:
        context = ValidationContext(
            edit(
                data, {MINIMUM: "bad", MAXIMUM: 0.1, MAXIMUM.replace("[0]", "[1]"): 0.1}
            )
        )
        invalid_paths = ()
        first_code = "value.wrong_type"

    direct, results, record = _run(adapter, context, invalid_paths=invalid_paths)

    assert [(r.site_index, r.site_gridid, r.code) for r in direct] == [
        (0, 17, first_code),
        (1, 42, ORDER),
    ]
    assert [(r.site_index, r.site_gridid, r.code) for r in results] == [(1, 42, ORDER)]
    assert (record.status, record.reason, record.blocked_by) == (
        "blocked",
        "invalid_input",
        (MINIMUM,),
    )
    assert (record.issue_count, record.blocks, record.verdict) == (
        1,
        True,
        "needs_input",
    )


@contextmanager
def _registered_only(adapter):
    """Observe calls even when the caller throws away the return value."""
    watched = {
        validate_deciduous_porosity_range.__code__: "registered",
        bind_surface_range.__code__: "bind",
        type(adapter).__call__.__code__: "adapter",
        ComparisonPlan.evaluate.__code__: "evaluate",
    }
    seen = set()

    def observe(frame, event, arg):
        if event == "call" and frame.f_code in watched:
            seen.add(watched[frame.f_code])

    previous = sys.getprofile()
    try:
        sys.setprofile(observe)
        yield
    finally:
        sys.setprofile(previous)
    assert seen == {"registered"}


def test_public_validation_loading_and_handoff_use_only_the_registered_rule(
    adapter, sample_yaml_path
):
    with _registered_only(adapter):
        sample = validate_config(
            sample_yaml_path, mode="public", forcing="off", science_fixes="suggest"
        )
    assert not [error for error in sample.errors if error.rule_id == RULE]

    equal = {MAXIMUM: 0.1}
    with _registered_only(adapter):
        report = validate_config(
            sample_with(equal), mode="public", forcing="off", science_fixes="suggest"
        )
    assert [error.code for error in report.errors if error.rule_id == RULE] == [ORDER]

    with (
        _registered_only(adapter),
        pytest.raises(ValueError, match="porosity_min_deciduous"),
    ):
        SUEWSConfig.from_dict(sample_with(equal))
    with _registered_only(adapter):
        config = SUEWSConfig.from_yaml(str(sample_yaml_path))
    with _registered_only(adapter):
        config.validate_for_engine()

    config.sites[0].properties.land_cover.dectr.porosity_max_deciduous.value = 0.1
    with (
        _registered_only(adapter),
        pytest.raises(ValueError, match="porosity_min_deciduous"),
    ):
        config.validate_for_engine()
