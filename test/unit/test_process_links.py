"""Check transfers, their source evidence and routes through the model."""

from collections import Counter, defaultdict
from dataclasses import replace
from functools import cache, partial
import json
from pathlib import Path
import re

import pytest

from supy.data_model.core.provides_to import (
    FIRST_PASS,
    LATER_PASSES,
    NEXT_PASS,
    NONE,
    SAME_PASS,
    UNNARROWED,
    goes_into,
    only,
)
from supy.data_model.validation.condition_logic import allowed_values, difference
from supy.data_model.validation.provisions import PROCESSES, Edge, receiving_outputs
from supy.data_model.validation.read_conditions import (
    NEVER,
    Atom,
    ReadConditionError,
    compile_activation_graph,
)

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]
ROOT = Path(__file__).resolve().parents[2]


@pytest.fixture(scope="module")
def links():
    return tuple(e for e in compile_activation_graph().provisions.edges if e.transfer)


def test_ownership_and_conditions(links):
    graph = compile_activation_graph()
    owned = [a for p in PROCESSES.values() for a in p.outputs]
    assert len(owned) == len(set(owned)) == 1276
    allowed = partial(allowed_values, graph)
    counts = Counter((e.source, e.target, e.transfer.quantities) for e in links)
    for e in links:
        assert bool(e.transfer.key) == (
            counts[e.source, e.target, e.transfer.quantities] > 1
        ), e.declared
        assert set(e.outputs) <= set(PROCESSES[e.target].outputs)
        assert difference(e.condition, NEVER, allowed) is not None, e.declared
        for end in (e.source, e.target):
            assert (
                difference(e.condition, graph.provisions.runs[end], allowed) is None
            ), e.declared


def test_starting_temperatures():
    p = compile_activation_graph().provisions
    assert set(p.starting_outputs) == set(PROCESSES["surface_temperature"].outputs)
    assert len(p.starting_outputs) == 7
    for address, condition in p.starting_outputs.items():
        assert address.startswith("output.SUEWS.Ts_") and address.endswith("_dyohm")
        ((atom,),) = condition
        assert atom.paths == ("model.physics.storage_heat",)
        assert atom.operand == {8}
        assert (
            difference(
                condition,
                p.runs["surface_temperature"],
                partial(allowed_values, compile_activation_graph()),
            )
            is not None
        )


def test_scope_required_and_owned():
    with pytest.raises(ValueError, match="outputs"):
        goes_into("snow", "water")
    with pytest.raises(ValueError):
        only()
    for pattern in ("SUEWS.QH", "SUEWS.missing*"):
        with pytest.raises(ReadConditionError, match="owns no output"):
            receiving_outputs(
                PROCESSES["snow"], goes_into("snow", "water", outputs=only(pattern))
            )


def test_scope_known_empty_or_unnarrowed(links):
    empty = [e for e in links if e.transfer.outputs == NONE]
    open_scope = [e for e in links if e.transfer.outputs == UNNARROWED]
    assert len(empty) == 87 and all(not e.outputs for e in empty)
    assert len(open_scope) == 28
    assert all(not e.transfer.key.isdecimal() for e in links)
    assert all(e.outputs == PROCESSES[e.target].outputs for e in open_scope)


def test_observed_snow_cover(links):
    incoming = [e.transfer for e in links if e.target == "net_radiation.narp"]
    (observed,) = [t for t in incoming if t.quantities == ("Observed snow_fraction",)]
    assert (observed.step, observed.at, observed.outputs) == (0, FIRST_PASS, NONE)
    assert {(t.step, t.at) for t in incoming if t.quantities == ("snow_fraction",)} == {
        (1, LATER_PASSES),
        (1, SAME_PASS),
    }


def test_implicit_temperature_across_steps(links):
    temperatures = [
        e.transfer
        for e in links
        if e.source == "storage_heat.ehc.implicit"
        and e.target == "net_radiation.narp"
        and e.transfer.quantities == ("tsfc_surf",)
    ]
    assert Counter((t.step, t.at) for t in temperatures) == {
        (1, FIRST_PASS): 2,
        (0, NEXT_PASS): 2,
    }


def test_irrigation_from_soil_water():
    g = compile_activation_graph()
    field = "sites.*.initial_states.grass.soilstore"
    routes = list(g.output_routes(field))
    direct = next(r for r in routes if not r.possible and r.process == "soil_moisture")
    route = next(
        r
        for r in routes
        if r.process == "water_use.modelled" and r.path[:-1] == direct.path
    )
    assert routes.index(direct) < routes.index(route)
    assert direct.outputs == PROCESSES["soil_moisture"].outputs
    assert route.possible and not route.unnarrowed
    assert route.delay_steps == 1
    assert route.timing == (
        (1, SAME_PASS, "irrigation day opens in season with deficit"),
    )
    assert len(route.outputs) == 6
    assert all(a.startswith("output.DailyState.WU_") for a in route.outputs)
    assert all(not r.delay_steps for r in g.output_routes(field, max_steps=0))


def test_route_drops_conflicting_area_bounds():
    graph = replace(compile_activation_graph())
    field = "sites.*.properties.land_cover.grass.sfr"
    positive = ((Atom((field,), "gt", 0.5),),)
    negative = ((Atom((field,), "lt", 0.5),),)
    direct = Edge(field, "snow", "value", positive, field)
    link = goes_into("energy_balance", "flux", outputs=NONE)
    first = Edge("snow", "energy_balance", "feeds", negative, "snow", link)
    graph.provisions = replace(graph.provisions, edges=(direct, first))
    assert [r.process for r in graph.output_routes(field)] == ["snow"]
    graph.provisions = replace(
        graph.provisions, edges=(direct, replace(first, condition=positive))
    )
    assert [r.process for r in graph.output_routes(field)] == ["snow", "energy_balance"]


def test_narrowed_carbon_outputs(links):
    (edge,) = [
        e
        for e in links
        if e.source == "anthropogenic_co2" and e.target == "biogenic_co2"
    ]
    assert edge.outputs == ("output.SUEWS.Fc",)
    assert set(edge.outputs) < set(PROCESSES[edge.target].outputs)


@cache
def _routines(path):
    blocks = defaultdict(list)
    routine = "<module>"
    header = re.compile(
        r"^\s*(?:(?:pure|elemental|recursive|real(?:\([^)]*\))?|integer|logical|"
        r"pub(?:\(crate\))?|async|unsafe|const|double precision)\s+)*"
        r"(?:subroutine|function|def|fn|module\s+procedure|module)\s+(\w+)",
        re.I,
    )
    for line in (ROOT / path).read_text(encoding="utf-8").splitlines():
        if match := header.match(line):
            routine = match[1]
        blocks[routine].append(line.strip())
    return {name: "\n" + "\n".join(lines) + "\n" for name, lines in blocks.items()}


def _unique(pairs):
    result = dict(pairs)
    assert len(result) == len(pairs)
    return result


def test_evidence(links):
    evidence = json.loads(
        (ROOT / "dev-ref/process-links.json").read_text(encoding="utf-8"),
        object_pairs_hook=_unique,
    )
    assert len(links) == len(evidence) == 580
    assert {e.declared for e in links} == evidence.keys()
    assert (
        len({
            evidence[e.declared]["source_id"]
            for e in links
            if e.transfer.outputs == UNNARROWED
        })
        == 25
    )
    for edge in links:
        entry = evidence[edge.declared]
        assert {"condition_text", "notes", "unknown", "settled_by"} <= entry.keys()
        assert (entry["quantity"],) == edge.transfer.quantities
        for side in ("written_at", "read_at"):
            assert entry[side], edge.declared
            for anchor in entry[side]:
                text = _routines(anchor["path"])[anchor["routine"]]
                assert "\n" + anchor["statement"] + "\n" in text, (
                    edge.declared,
                    anchor,
                )
