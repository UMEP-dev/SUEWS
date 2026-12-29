"""Regression checks for the provision compiler."""

from base64 import b64encode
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


def _condition_key(condition):
    """Ignore ordering of alternatives, tests and enumerated choices."""

    def atom_key(atom):
        operand = atom.operand
        if isinstance(operand, frozenset):
            operand = sorted(operand)
        return atom.paths, atom.op, operand, sorted(atom.domain or ()), atom.boolean

    return sorted(sorted(map(atom_key, way)) for way in condition)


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


def _records():
    """Group incoming links and runs by target, outgoing feeds by producer."""
    graph = compile_activation_graph()
    records = {
        name: [("run", name, PROCESSES[name].parent, _condition_key(condition))]
        for name, condition in graph.provisions.runs.items()
    }
    for edge in graph.provisions.edges:
        name = edge.source if edge.kind == "feeds" else edge.target
        link = edge.transfer
        details = (
            ()
            if link is None
            else (
                json.dumps((
                    link.key,
                    link.quantities,
                    link.step,
                    link.at,
                    link.during,
                    link.outputs.patterns,
                    edge.outputs,
                )),
            )
        )
        records.setdefault(name, []).append((
            edge.kind,
            edge.source,
            edge.target,
            _condition_key(edge.condition),
            *details,
        ))
    return {name: sorted(rows) for name, rows in records.items()}


def _digests(records):
    return {
        name: b64encode(sha256(json.dumps(rows).encode()).digest()).decode()
        for name, rows in records.items()
    }


# Review the named links against the previous checkout before changing a digest.
_REVIEWED = {
    "anthropogenic_co2": "2iKBs16xgQGQZw1GO7iCisNRXR4gTyqLSsuwtWNEE4Q=",
    "anthropogenic_heat": "L4DzdjLhYyAN0S28EoUhKv6R7FXpjnty+EO8FAfIfa0=",
    "anthropogenic_heat.detailed": "k4TOdTR4IvOnUiOk4cX4xngkKYHFIdc1QlKXGO50lT0=",
    "anthropogenic_heat.j11": "NZltpYyrzr9mdZn0XxRmjKN0m52GvUuHxk97mVfXmcc=",
    "anthropogenic_heat.l11": "VSD6wftRiS4ao0u9R5jNYvMThOprsyi6d1DqmSXXdgs=",
    "anthropogenic_heat.l11_updated": "kodQRxiRFtdEVEjsDL1/Ykj+0NSOA8CXSMbLXy1zJGA=",
    "beers": "NQKfinu6zI5LsNTjuAiXiGx6SrtoqALjdd1/1dMSM1k=",
    "biogenic_co2": "d39iZn/UrBB0VEsLy5NypaWXeN54JBC0u9BHcH02qgQ=",
    "bulk_albedo": "1yjzvCJ9hisfMmYvWBp/vQl0WDlPwKp9QJLbXAetKC8=",
    "daily_weather": "CgFZgq34zgtJR3cGTi+FC7L+T+SnLx6GIIlcXqoOSeo=",
    "drainage": "QKFtvUXUy0vAdpUTNX4ujjt9xTltedo1DpqXKu7pXt8=",
    "energy_balance": "Frm8BoGkXBVnJzg0Ddwpe7QOm+vHY04t66k/VnFkXHg=",
    "evaporation": "5eoWRq7t3wffe4EAskSnTW09PmlNGqqdY0JTwQNf51I=",
    "input.configuration": "sfdZu0Fbta67keSVGJnywNDdFjuRcOafirtIULHcgk8=",
    "input.forcing": "e+QwRQDb0sa/NR47XIEoj4BAYcIZDyhp14jaE3xu/Oo=",
    "leaf_area": "PuG4wr/Ct8x7KUGY2lZcx/UMewGAu7CMfERF2H/PNz0=",
    "leaf_area.growth": "LprNvdKbdK6a3yxIzSL8HnMqTRt0xZbqXlyjgp0i+hQ=",
    "local_time": "1Na0aXOdWDbYUhJd159hXtK+di5aq0fpVWrjuujhMaQ=",
    "lumps": "5KLBlcKmDhoUdMgLWev0VB4XUjSOFdu0TlHz6KaEuUg=",
    "net_radiation": "pMgAA6ibZ8HD7rKy+hznVUaZ5Vn3a7B/wLDoKYQHbRU=",
    "net_radiation.narp": "CnBG+Et+B4XWQefYsO80kQznbZ8Nq2PrDdhG3KV/WTk=",
    "net_radiation.spartacus": "f2+txapu4kzUW5OBywE8HZLCXObnaeIyTB05QHQhC/Y=",
    "output_files": "L+dZ9vDUu/+lU6zkMYmgUpHhWmSMcVkBXcscZn5g+GI=",
    "roughness": "nSbmL7zYVxpiTKwX+oz6DMPwSTg/Zvcxqd609IayP2o=",
    "roughness_length_heat": "NBn6EZgKFP9nnA9MzP/7LJvzB2Np12aQSnGt2ABNqJU=",
    "roughness_sublayer": "gP/hTcwgRow54iYjQCH0A5Mz/9dicz0mlfFxMKVTogU=",
    "roughness_sublayer_level": "rPho2h45KEzcu+JPppjgWzmA1yz0rtVi7sDZ91uk+DQ=",
    "sites.*.initial_states.dectr.alb_id@configured": "JAsvzXOW7PJS/270USpPnrIlrWkR6M0HGwWewWuYVlk=",
    "sites.*.initial_states.dectr.alb_id@fallback": "5OrvfkDdu23flvF40PNAD7b6/dyjYj6Huq7HLlMb9q0=",
    "sites.*.initial_states.dectr.alb_id@parsed": "OFTrV45XDlQADJeD+32PAqafDqZRoLyzTTJbnrWCxVo=",
    "sites.*.initial_states.dectr.alb_id@start": "xWFEHq/gzlZu+lVujXWTd+J2msJD91CKcH0x+cw+Rr8=",
    "sites.*.initial_states.evetr.alb_id@configured": "Oq93kUicfoTyPXmQgIQoJ9wILbX3qjKXJU8ZOgbtLl8=",
    "sites.*.initial_states.evetr.alb_id@fallback": "XOiAQyw5saGZ3519IYXV02zAk+0vl+0w9S0YqOoG364=",
    "sites.*.initial_states.evetr.alb_id@parsed": "KgHdVM1S3ftRSXi9JxEcsJVjx2NXQ1/qXyGjCZdBivo=",
    "sites.*.initial_states.evetr.alb_id@start": "mIllTSu7/LXIjA/dDowF3xLdYkBazWXtjOvWWYhhhzU=",
    "sites.*.initial_states.grass.alb_id@configured": "My7XaSGTyZdH1Cvuntqo/lMyJNlGJF0LV+HGHA34Rks=",
    "sites.*.initial_states.grass.alb_id@fallback": "n7KiDYPTTQru8PH1tlOsWK1zdHL3UJvGIRFOzWlCCHI=",
    "sites.*.initial_states.grass.alb_id@parsed": "Oc3ZK4HEzOHdyQQyN16zM3nxezL3szGoFouKFCQDe3I=",
    "sites.*.initial_states.grass.alb_id@start": "M8ll3MaId6U5AdHRJ0hS4F2MLQ8hxIQrcYmK0Asl0E0=",
    "sites.*.properties.land_cover.bldgs@highest_albedo": "gJhIqrcQgAb662CgATGp4fe6TMAGEuag9ZrdGDGKcIg=",
    "sites.*.properties.land_cover.bsoil@highest_albedo": "GaJPQUC862zg2MNy4Xe0I3Zp+uClvgRdN01jw5NtRns=",
    "sites.*.properties.land_cover.dectr@highest_albedo": "U2HK5T7jAGBAzXQwEkpMyQXhzAmaRsdzYPRpUHUFtb4=",
    "sites.*.properties.land_cover.evetr@highest_albedo": "drlrYsXUAvO8bdTkHtjcZV13YQMVEwoyEhZI8L4smas=",
    "sites.*.properties.land_cover.grass@highest_albedo": "BUfEaFNvQMLa+Kx2hr+OihFmFHndn0JlmnEKa4kp88w=",
    "sites.*.properties.land_cover.paved@highest_albedo": "C49c8qR50pYFcILTRg+rILu4gq6jqGmaCQ2ep7Xl5uA=",
    "sites.*.properties.land_cover.water@highest_albedo": "eyKsxHn1xsYogbW56RQDq2AWugf2px5cmVjDTouTTKs=",
    "sites.*.properties.spartacus@direct_albedo.bsoil": "5uF4ZsLNswipkCcT3mhBRLz+5KSbQ44d3VkwNXoXafA=",
    "sites.*.properties.spartacus@direct_albedo.grass": "tyHIYqvSVYXnspWUXUjKVrpqmxB6mBRNQYEffxZLmmQ=",
    "sites.*.properties.spartacus@direct_albedo.mean": "ZxqNcvtbX0tgdkEA2GmthN/2jLRGYo2kEZO5lZGTAJg=",
    "sites.*.properties.spartacus@direct_albedo.paved": "Tr5Sf0FvxyZj6A6l6HUzxd/FA9KduS/vk+QmE8d760I=",
    "sites.*.properties.spartacus@direct_albedo.water": "5C7FRYZISYftshA20vIlID3pSB5aAQ0s3vGNzcG5RY0=",
    "sites.*.properties.spartacus@mean_albedo": "riieWf3rLIigeDeibTQV9cwgxXelyrADg1lH/EM9vJA=",
    "snow": "VFHLtl2GE+E8eKmQh2v8+mpvGuT7AML0hL4/7VyzRNU=",
    "soil_moisture": "1fkoojRux4Gxvi9xdmY/0sbpZq7x234G2X31Ku5ELYs=",
    "soil_moisture.observed": "UpuZmSxw/9Yg2C+VLtxmH0k7+hGPuA1e6NkLM3qqzQI=",
    "stability": "iC62/aLHzRXELMBKPutMFryZ9A3+p+DXz+U/Sz3F8aA=",
    "stebbs": "/o0noHQu8e1a2rvvb7yrY9PCkb4AAtP94hKmQdHkEvM=",
    "storage_heat": "01/YNH+1lISJVG4HnlZ+xqY0koJvLP1FFHvu9IQPQzw=",
    "storage_heat.ehc": "/8O+XI++O4dl28hEo7erBQB1bCslXhmHtNMcOUlDwAQ=",
    "storage_heat.ehc.implicit": "0gcv0rmVfjX8K2/HzUu8GOSg4CiJLYX7GqbB1ny1B4M=",
    "storage_heat.ohm": "xjsXCaAzidfza/F3t+kRt+aiK9QG7XugxDBUulAPLIU=",
    "storage_heat.ohm.dynamic": "giZVxDuClG7L4Q2zdJcBKEw/fJkUViRMExfYm64HZ7s=",
    "sun_position": "KKthVmVSaOlD0MFaoqRN9EgtlePGjqU8txMhTyJO1mE=",
    "surface_conductance": "NtUwnNHiTnMClJxk7ozsaDy5b0zDqdSvIuwu90mMUNE=",
    "surface_temperature": "MJrNG/iD096V5cadIbvYNRcys1wvg9V963nPbzdOSc0=",
    "surface_water": "o0IXu5mTzVw+SBxYtroDRJJrzs+n7M3qx8p3bIK0Ks4=",
    "surface_water.facets": "3vuVdIeGxbWnxfIIzUpjbCOoa0XiWksdL9xb88uJ4Sk=",
    "validator.spartacus_direct_albedo": "vO0j0thBgBrcWbtSvNlVTq8s83IkZbfNr6iwspQoJ9A=",
    "vegetation_state": "WlNSuTLbp8v/SZ6njZ6UkWcKZ8Z49qOfWDsIvtLQA2w=",
    "water_use": "548tpJCG6OqRH4/7vQJ6+B5NbPtAgLJl7rjYskFDT/Q=",
    "water_use.modelled": "wYo/MxqE1pd+UzYl37BF2GdoJyNL4LKXL8HrodWB1UQ=",
}


def test_reviewed_provision_graph():
    actual = _digests(_records())
    changed = sorted(
        k for k in actual.keys() | _REVIEWED.keys() if actual.get(k) != _REVIEWED.get(k)
    )
    if changed:
        pytest.fail(
            "Changed provision graph. Print the affected links with\n"
            + "\n".join(
                f"python test/unit/test_graph_design.py '{name}'" for name in changed
            )
        )


if __name__ == "__main__":
    import sys

    for row in _records().get(sys.argv[1], ()):
        print(json.dumps(row))
