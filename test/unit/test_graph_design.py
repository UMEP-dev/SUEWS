"""Regression checks for the provision compiler."""

from dataclasses import replace
from inspect import signature

from pydantic import BaseModel, ConfigDict, Field
import pytest

from supy.data_model.core.model import KdownSplitMethod, ModelPhysics
from supy.data_model.core.provides_to import (
    always_runs,
    goes_into,
    outputs,
    owns,
    starts,
)
from supy.data_model.core.read_when import always
from supy.data_model.validation.provisions import (
    PROCESSES,
    collect_processes,
    compile_provisions,
)
from supy.data_model.validation.read_conditions import (
    ALWAYS,
    NEVER,
    ReadConditionError,
    compile_activation_graph,
)
from supy.data_model.validation.value_uses import RunValues, compile_uses

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

BLOCK = "sites.*.properties.spartacus"
BEAM = BLOCK + "@direct_albedo.grass"
ENGINE = "net_radiation.spartacus"


@pytest.mark.parametrize("scheme", [KdownSplitMethod, ModelPhysics])
def test_missing_starts(monkeypatch, scheme):
    monkeypatch.delattr(scheme, "_starts", raising=False)
    with pytest.raises(ReadConditionError, match="@starts"):
        collect_processes(ModelPhysics, "model.physics")


@pytest.mark.parametrize("declare", [starts, owns, always_runs])
def test_duplicate_decorator(declare):
    with pytest.raises(ValueError, match="twice"):
        declare()(declare()(type("Scheme", (), {})))


@pytest.mark.parametrize("consumer", ["unknown", "snow"])
def test_shadowed_consumer(consumer):
    class Example(BaseModel):
        model_config = ConfigDict(
            json_schema_extra={"provides_to": [goes_into(consumer)]}
        )
        value: float = Field(
            json_schema_extra={"provides_to": [goes_into("energy_balance")]}
        )

    with pytest.raises(ReadConditionError, match=consumer):
        compile_provisions(
            compile_activation_graph.__wrapped__(Example),
            {
                name: replace(PROCESSES[name], runs_when=always(), feeds=())
                for name in ("energy_balance", "snow")
            },
        )


def test_group_and_name():
    assert "output.SUEWS.QH" in PROCESSES["energy_balance"].outputs


def test_output_requires_a_group_even_for_one_name():
    with pytest.raises(ValueError, match="group"):
        outputs("QH")


def test_raw_output_requires_a_group():
    process = replace(PROCESSES["energy_balance"], feeds=(), outputs=("output.QH",))
    with pytest.raises(ReadConditionError, match="group"):
        compile_provisions(
            compile_activation_graph.__wrapped__(BaseModel), {process.name: process}
        )


@pytest.mark.parametrize("result", ["configured", "start"])
def test_selection_by_argument(result):
    graph = compile_activation_graph()
    use = graph.uses[f"sites.*.initial_states.grass.alb_id@{result}"]
    values = RunValues({"sites": [{"initial_states": {"grass": {"alb_id": 0.3}}}]})
    reversed_use = replace(use, reads=use.reads[::-1])
    assert values._selected(reversed_use, ["0"]) == values._selected(use, ["0"])


def test_calculation_independent_of_shipped_condition():
    graph = compile_activation_graph()
    switch = BLOCK + ".use_sw_direct_albedo"
    nodes = dict(graph.nodes)
    nodes[switch] = replace(nodes[switch], condition=NEVER)
    assert (
        compile_uses(replace(graph, nodes=nodes))[BEAM].condition
        == graph.uses[BEAM].condition
    )


def test_direct_and_calculated_routes():
    graph = compile_activation_graph()
    edges = graph.provides_to("sites.*.properties.land_cover.grass.alb_min")
    targets = {edge.target for edge in edges if edge.kind == "value"}
    assert "vegetation_state" in targets
    assert "sites.*.initial_states.grass.alb_id@fallback" in targets
    assert set(signature(goes_into).parameters) == {
        "process",
        "quantities",
        "affects",
        "when",
        "outputs",
        "step",
        "at",
        "during",
        "key",
    }


def test_upper_bound_consumer():
    graph = compile_activation_graph()
    assert {e.target for e in graph.provides_to(BEAM)} == {
        "validator.spartacus_direct_albedo"
    }
    edges = graph.provides_to(BLOCK + ".ground_albedo_dir_mult_fact")
    assert (ENGINE, "value") in {(e.target, e.kind) for e in edges}


def test_resolved_parent_and_run_condition():
    graph = compile_activation_graph()
    process = PROCESSES["storage_heat.ohm.dynamic"]
    assert process.parent == "storage_heat.ohm"
    assert graph.provisions.runs[process.name]


def test_redefined_field_must_account_for_base_consumer():
    class Base(BaseModel):
        value: float = Field(
            json_schema_extra={"provides_to": [goes_into("energy_balance")]}
        )

    class Child(Base):
        value: float = Field(
            json_schema_extra={"provides_to": [goes_into("stability")]}
        )

    with pytest.raises(ReadConditionError, match="energy_balance"):
        compile_provisions(
            compile_activation_graph.__wrapped__(Child),
            {
                name: replace(PROCESSES[name], runs_when=always(), feeds=())
                for name in ("energy_balance", "stability")
            },
        )


def test_parent_cannot_be_declared(monkeypatch):
    process = replace(PROCESSES["energy_balance"], parent="snow")
    monkeypatch.setattr(ModelPhysics, "_always_runs", (process,))
    with pytest.raises(ReadConditionError, match="energy_balance.*parent"):
        collect_processes(ModelPhysics, "model.physics")


def test_all_weather_accumulators_are_required_by_the_bridge():
    graph = compile_activation_graph()
    fields = {
        p for p in graph.value_fields if p.startswith("sites.*.initial_states.hdd_id.")
    }
    assert fields
    assert fields == {
        edge.source
        for edge in graph.provisions.edges
        if edge.source in fields
        and edge.kind == "demand"
        and edge.target == "input.configuration"
        and edge.condition == ALWAYS
    }


def test_starting_albedo_changes_only_its_own_daily_albedo_directly():
    graph = compile_activation_graph()
    for tile in ("Grass", "DecTr", "EveTr"):
        source = f"sites.*.initial_states.{tile.lower()}.alb_id@start"
        (receipt,) = [
            edge
            for edge in graph.provides_to(source)
            if edge.target == "vegetation_state"
        ]
        assert receipt.outputs == (f"output.DailyState.Alb{tile}",)
        routes = [r for r in graph.output_routes(source, max_links=1) if r.possible]
        assert routes
        assert all(f"alb{tile}_id" in r.path[-1].transfer.quantities for r in routes)


def test_onward_filter_applies_at_the_next_process_too():
    graph = compile_activation_graph()
    routes = [
        r
        for r in graph.output_routes("leaf_area", max_links=2)
        if len(r.timing) == 2 and r.path[0].target == "vegetation_state"
    ]
    assert any(r.process == "roughness" for r in routes)
    for route in routes:
        if route.process == "roughness":
            assert route.path[0].transfer.quantities[0].startswith("DecTr ")
    assert not any(
        r.path[0].transfer.quantities == ("kup, lup",)
        for r in graph.output_routes("net_radiation.spartacus", max_links=2)
        if len(r.timing) == 2
    )


def test_unknown_onward_quantity_lists_available_names():
    graph = compile_activation_graph()
    processes = dict(PROCESSES)
    leaves = processes["leaf_area"]
    feeds = tuple(
        replace(link, affects=("wrong",))
        if link.process == "vegetation_state"
        else link
        for link in leaves.feeds
    )
    processes["leaf_area"] = replace(leaves, feeds=feeds)
    with pytest.raises(ReadConditionError, match="wrong.*porosity_id"):
        compile_provisions(graph, processes)


def test_ohm_coefficient_names_its_own_column():
    graph = compile_activation_graph()
    for tile in ("paved", "bldgs"):
        for name in ("a1", "a2", "a3"):
            path = f"sites.*.properties.land_cover.{tile}.ohm_coef.summer_dry.{name}"
            edges = graph.provides_to(path)
            assert any(e.outputs == (f"output.DailyState.{name}",) for e in edges)


def test_materials_reach_their_own_temperature_even_with_a_shared_layer_class():
    graph = compile_activation_graph()
    for tile in ("Paved", "Bldgs", "EveTr", "DecTr", "Grass", "BSoil", "Water"):
        layers = f"sites.*.properties.land_cover.{tile.lower()}.thermal_layers"
        for name in ("k", "rho_cp"):
            (receipt,) = [
                edge
                for edge in graph.provides_to(f"{layers}.{name}")
                if edge.target == "surface_temperature" and edge.kind == "value"
            ]
            assert receipt.outputs == (f"output.SUEWS.Ts_{tile}_dyohm",)
