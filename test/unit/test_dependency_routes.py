"""Time, direct contributions and cost of following the activation graph."""

from dataclasses import replace
from time import monotonic

import pytest

from supy.data_model.core import SUEWSConfig
from supy.data_model.core.provides_to import (
    AFTER_THE_PASSES,
    BEFORE_THE_PASSES,
    FIRST_PASS,
    LATER_PASSES,
    NEXT_PASS,
    NONE,
    SAME_PASS,
    SETUP,
    START_OF_A_RUN,
    demanded_for,
    goes_into,
    only,
    receipt_time,
)
from supy.data_model.doc_utils import ModelDocExtractor
from supy.data_model.validation.read_conditions import (
    Atom,
    _and,  # ruff: ignore[import-private-name] -- exercise tuple ordering directly
    compile_activation_graph,
)

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]


@pytest.mark.parametrize(
    ("previous", "phase", "delay"),
    [
        (AFTER_THE_PASSES, SAME_PASS, 1),
        (AFTER_THE_PASSES, NEXT_PASS, 1),
        (AFTER_THE_PASSES, BEFORE_THE_PASSES, 1),
        (AFTER_THE_PASSES, AFTER_THE_PASSES, 0),
        (LATER_PASSES, FIRST_PASS, 1),
        (LATER_PASSES, SAME_PASS, 0),
        (LATER_PASSES, NEXT_PASS, 0),
        (FIRST_PASS, NEXT_PASS, 0),
        (FIRST_PASS, SAME_PASS, 0),
        (BEFORE_THE_PASSES, START_OF_A_RUN, None),
        (START_OF_A_RUN, SETUP, None),
        (SETUP, START_OF_A_RUN, 0),
    ],
)
def test_time_order(previous, phase, delay):
    link = goes_into("snow", "water", at=phase, outputs=NONE)
    result = receipt_time(0, previous, link)
    if delay is None:
        assert result is None
    else:
        assert result[0] == delay
    if phase not in {SETUP, START_OF_A_RUN}:
        assert receipt_time(0, previous, replace(link, step=1))[0] == 1


def test_diagnosed_temperature_reaches_daily_weather_next_step():
    graph = compile_activation_graph()
    path = next(p for p in graph.value_fields if p.endswith(".z0m_in"))
    routes = [
        r
        for r in graph.output_routes(path, max_links=2)
        if r.process == "daily_weather"
    ]
    # DailyState reads the saved temperature. The current after-pass
    # diagnosis only supplies local air for CO2 and conductance.
    assert routes
    assert all(r.timing[0][:2] == (1, SAME_PASS) for r in routes)
    assert all(r.path[-2].transfer.step == 1 for r in routes)
    assert any(
        r.process == "daily_weather"
        and r.timing[0][1] == AFTER_THE_PASSES
        and r.delay_steps == 2
        for r in graph.output_routes(path, max_links=2, max_steps=2)
    )
    assert all(r.delay_steps == 1 for r in routes)
    assert not any(
        r.process == "daily_weather"
        for r in graph.output_routes(path, max_links=2, max_steps=0)
    )


@pytest.mark.parametrize("suffix", ["grass.soil_store_capacity", "model.control.tstep"])
def test_two_links_finish(suffix):
    graph = compile_activation_graph()
    path = next(p for p in graph.value_fields if p.endswith(suffix))
    start = monotonic()
    routes = list(graph.output_routes(path, max_links=2))
    assert any(len(r.timing) == 2 for r in routes)
    assert monotonic() - start < 90


def test_pruning_retains_order_and_distinct_tuples():
    a, b, c = (Atom((name,), "gt", 0) for name in "abc")
    assert _and(((a, b, c), (b, a), (c,), (a, b), (c,)), ((),)) == (
        (b, a),
        (c,),
        (a, b),
    )


def test_direct_scope_and_printed_demand(monkeypatch):
    base = compile_activation_graph()
    path = "sites.*.properties.land_cover.water.flowchange"
    node = base.nodes[path]
    extra = node.owner.model_fields[node.name].json_schema_extra
    target = "input.configuration"
    others = [e for e in extra["provides_to"] if e["process"] != target]
    schema = SUEWSConfig.model_json_schema()
    pages = ModelDocExtractor().extract_all_models()
    for scope in (None, only("SUEWS.FlowCh"), NONE):
        entries = [*others, demanded_for(target), goes_into(target, outputs=scope)]
        monkeypatch.setitem(extra, "provides_to", entries)
        graph = replace(base)
        assert graph.derived_condition(path) == base.derived_condition(path)
        (route,) = [
            r for r in graph.output_routes(path, max_links=0) if r.process == target
        ]
        assert route.unnarrowed == (scope is None)
        if scope is not None:
            assert route.outputs == (("output.SUEWS.FlowCh",) if scope != NONE else ())
        assert SUEWSConfig.model_json_schema() == schema
        current = ModelDocExtractor().extract_all_models()
        current["metadata"]["generated_at"] = pages["metadata"]["generated_at"]
        assert current == pages
