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
    assert len(fields) == 12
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
        records.setdefault(name, []).append((
            edge.kind,
            edge.source,
            edge.target,
            _condition_key(edge.condition),
        ))
    return {name: sorted(rows) for name, rows in records.items()}


def _digests(records):
    return {
        name: b64encode(sha256(json.dumps(rows).encode()).digest()).decode()
        for name, rows in records.items()
    }


# Review the named links against the previous checkout before changing a digest.
_REVIEWED = {
    "anthropogenic_co2": "4RvJEOVfezzTS87zZFOvfJtgLfsV+myVpPtAn8bLuKs=",
    "anthropogenic_heat": "Y+omtp0sv/A0Z+pFhbd7mOrrZSY2zNZVNQ3/ojQay0k=",
    "anthropogenic_heat.detailed": "/a26VjGu+XEMf5y0vRV41q0HjSmjF80W8HoFlHA9jfY=",
    "anthropogenic_heat.j11": "X6heDNvrBzxUSwZVuG2/eZ1K/5P1o7Vi/20wkLC5HWk=",
    "anthropogenic_heat.l11": "m96mqEhwNU4bUQ3CSF/rrAZ/Ab7h3CDijFhk2SucMLM=",
    "anthropogenic_heat.l11_updated": "3xogZLYskhEQi5OSiinvyT4kUuSptwVHHJ3p2Zp11n8=",
    "beers": "e9bwe90Z50Ys2YkqhgtIh/h7olZZI0sHloCf301ffps=",
    "biogenic_co2": "d39iZn/UrBB0VEsLy5NypaWXeN54JBC0u9BHcH02qgQ=",
    "bulk_albedo": "1yjzvCJ9hisfMmYvWBp/vQl0WDlPwKp9QJLbXAetKC8=",
    "daily_weather": "TPk0S3PjJJaYTa+v9DtIVulZphHAxpDjplzCpZB/oe4=",
    "drainage": "pXOfxdB5KFp7hsHGjzw1ud7ZKLl1KcqzCptmwbOXwII=",
    "energy_balance": "GOamJ3aXUh1kVlR1jYLL3Ea+AAlIOlpAYseegJAdnrQ=",
    "evaporation": "Z4j4kPHbzDJfxCbKnJkX4axUqrlu33kNdcn8SQoG9UE=",
    "input.configuration": "j3I1LAIrOPDEgNQ19rnXmRyEKR6BZodGoRz2rd3VpN8=",
    "input.forcing": "kOyr1FrJdpMPFMehIRbvtbsNMI5vBY8RAz4yry1wJo4=",
    "leaf_area": "gEgcP/JEVElWcuVjKFM1vjxm+/XpL6jqsdJgpOaAuYU=",
    "leaf_area.growth": "vsHL9nQwfrOv2yrTP8ivSOfPlm6xIQICy3nqlmIrQGY=",
    "local_time": "LIEHediz0l7opzAkZdNVUgdWpcxkmXikZou0vLsnT6o=",
    "lumps": "4tWawo2h/EyW5FljHgJNRgTwDFENeNvaizHfaMi1+RY=",
    "net_radiation": "lmxsNbTn8bRoE3m2UEG7G7FzCTsU13NCdmeqXzYfS7Y=",
    "net_radiation.narp": "xV0H35QfhQdQAJT1AjL6rH98KhnxT4Qhs8zri5now1A=",
    "net_radiation.spartacus": "DqptkjmmVNp6Jt66N7iu0WEUbW/1P5xkLOKXWO8NPJI=",
    "output_files": "L+dZ9vDUu/+lU6zkMYmgUpHhWmSMcVkBXcscZn5g+GI=",
    "roughness": "R9lKBJi2XjES2NLJuHPpc2i17HAC71j1R8mCH/iwm2Y=",
    "roughness_length_heat": "OS6N7oUSXBHpXBCfS/h3RlhH4D6pcQmxn+Dnav5Ldsg=",
    "roughness_sublayer": "fz2Lzeasg9EIipWSrrgg+0HuBzJjMqmT1FHtmeTCVoc=",
    "roughness_sublayer_level": "aeAwz/LZnFHGXMy/3nR3kC7XlsmltD3Z6TwtEJvUczY=",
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
    "snow": "LTGMEAo5Xp4hrCedbijpIhjOm6FtVAKnUasUmxpXZ/A=",
    "soil_moisture": "b+43eqczA/eIIWkAqkpoGne2BcILstI1a7z0QR7jUEI=",
    "soil_moisture.observed": "oRGkQs+L7/z70HQBMwTPgQzNgQwzCXwjaIlLs3iCUZc=",
    "stability": "oEDm5qV+K5Fb0ZlcfLHnHTDDYor+a+ke8OYSGmLzOjc=",
    "stebbs": "ihrfwa3c7VhrhwOeI6GRFYuj+h7AAuUhn+geBB0U81A=",
    "storage_heat": "rATUFy55M+6CB+7yURiIb26CQPTkNu/x5+27ZZ3C5Mw=",
    "storage_heat.ehc": "jaJ1HOCh+Z21JWjmWY0NjBVB6tZOjUsJjJ1ZKtEt5ic=",
    "storage_heat.ehc.implicit": "dsJLgH7xKSxzLLVJRAs0IJE1ie+qdCvweZ4LG3E02BU=",
    "storage_heat.ohm": "BOKap6LgH1QSBYv9PINZvKQnDOuVFmTwCwOW8sISFMo=",
    "storage_heat.ohm.dynamic": "7NNFLTzhqh5q9V5Ue4bVfGwrfpFlq0ZzdnoGHvoBtgo=",
    "sun_position": "bmlGkgwKIOHLa+FavZ28os9rTRDGHb78QyhWsO/4xrg=",
    "surface_conductance": "Ro9qxG8Q2ocrzbwqIqAebrA1eGr022XRH5kx6NQJmkU=",
    "surface_temperature": "fhO0Oq92VSRvAt7UyCauoPg1u9GsYL8xo85JgcLf0Qs=",
    "surface_water": "BwJh5eQVPedW9p1RYHocqUM44ma/i+lhjq+aqL4uOKQ=",
    "surface_water.facets": "fPqTnjoRv7wgR34OPbf5KAwVHXaPehMRocqvhr8jOGE=",
    "validator.spartacus_direct_albedo": "vO0j0thBgBrcWbtSvNlVTq8s83IkZbfNr6iwspQoJ9A=",
    "vegetation_state": "IGi9B6W/6/X2e1qwNZ56/59ijmbUFQH/NLnMoyjPaR4=",
    "water_use": "EOmcQefA1sUDZ+p88mHQ2rUTKxomDVxsxCTQsjVy9RA=",
    "water_use.modelled": "0tJzkmyCItDn3ExpLZQgo5Y5KyNnW2FO1VrrdHGnSB0=",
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
