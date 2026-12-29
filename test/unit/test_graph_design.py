"""Regression checks for the provision compiler."""

from dataclasses import replace
from hashlib import sha256
from inspect import signature
import json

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


@pytest.mark.parametrize("consumer", ["unknown", "snow.melt"])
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
                for name in ("energy_balance", "snow.melt")
            },
        )


def test_group_and_name():
    assert "output.SUEWS.QH" in PROCESSES["energy_balance"].feeds


def test_output_requires_a_group_even_for_one_name():
    with pytest.raises(ValueError, match="group"):
        outputs("QH")


def test_raw_output_requires_a_group():
    process = replace(PROCESSES["energy_balance"], feeds=("output.QH",))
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
    assert set(signature(goes_into).parameters) == {"process", "when"}


def test_upper_bound_consumer():
    graph = compile_activation_graph()
    assert {e.target for e in graph.provides_to(BEAM)} == {
        "validator.spartacus_direct_albedo"
    }
    edges = graph.provides_to(BLOCK + ".ground_albedo_dir_mult_fact")
    assert (ENGINE, "value") in {(e.target, e.kind) for e in edges}


def test_resolved_parent_and_run_condition():
    graph = compile_activation_graph()
    process = PROCESSES["storage_heat.ohm.snow"]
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


def _condition_key(condition):
    """Ignore ordering of alternatives, tests and enumerated choices."""

    def atom_key(atom):
        operand = atom.operand
        if isinstance(operand, frozenset):
            operand = sorted(operand)
        return atom.paths, atom.op, operand, sorted(atom.domain or ()), atom.boolean

    return sorted(sorted(map(atom_key, way)) for way in condition)


def test_reviewed_provision_graph():
    """Compare each kind separately, including the condition of every route.

    Review changed records against the previous checkout before updating these
    digests. An unchanged field union can conceal a lost direct edge.
    """
    graph = compile_activation_graph()
    records = {
        "runs": [
            (name, PROCESSES[name].parent, _condition_key(condition))
            for name, condition in graph.provisions.runs.items()
        ]
    }
    for edge in graph.provisions.edges:
        records.setdefault(edge.kind, []).append((
            edge.source,
            edge.target,
            _condition_key(edge.condition),
        ))
    actual = {
        kind: sha256(json.dumps(sorted(rows)).encode()).hexdigest()
        for kind, rows in records.items()
    }
    assert actual == {
        "choice": "75ba26c0b86fb58779bfa802a3d6ef17e96991127af9b72f38edb62a59ebf99e",
        "demand": "993fbf268b36e63b2f7cd748ee4548b1b5d3aa20b54f6e065d5fe54d45e1137d",
        "feeds": "afdf0f815c5df1084f38d51f8b26c201ddab899daa9cc066551f68220f931d52",
        "runs": "892eeac80c76eb975f3f624c792851ef2cd0afeb8a1bfd975a1caa9f3f201cbd",
        "value": "b720c6cf9c3c297011e5b48388942c4386da2b4b07df7b3194ecd97ed4dbb402",
    }
