"""Check transfers, their source evidence and routes through the model."""

from collections import Counter, defaultdict
from dataclasses import replace
from fnmatch import fnmatchcase
from functools import cache, partial
import json
from pathlib import Path
import re

import pytest

from supy.data_model.core.links_outputs import UNWRITTEN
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
from supy.data_model.output import OUTPUT_REGISTRY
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
    assert len(owned) == len(set(owned))
    registry = {f"output.{v.group}.{v.name}" for v in OUTPUT_REGISTRY.variables}
    exceptions = set()
    for pattern, reason in UNWRITTEN.items():
        matches = {a for a in registry if fnmatchcase(a, "output." + pattern)}
        assert matches and reason.strip(), pattern
        assert not matches & exceptions
        exceptions.update(matches)
    assert set(owned) == registry - exceptions
    field_only = {
        "input.configuration": "Reads the configuration before calculations.",
        "input.forcing": "Reads the supplied meteorological series.",
        "output_files": "Selects files and columns from output settings.",
    }
    assert set(PROCESSES) - {e.target for e in links} == field_only.keys()
    assert field_only.keys() <= {
        e.target for e in graph.provisions.edges if e.kind == "value"
    }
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
    assert empty and all(not e.outputs for e in empty)
    assert open_scope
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
    assert not direct.unnarrowed
    assert "output.SUEWS.SMDGrass" in direct.outputs
    assert {a for a in direct.outputs if a.endswith("_prev")} == {
        "output.debug.ss_Grass_prev"
    }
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
    """Verify anchors and scope reasons. Review the interpretation against the source."""
    evidence = json.loads(
        (ROOT / "dev-ref/process-links.json").read_text(encoding="utf-8"),
        object_pairs_hook=_unique,
    )
    declared = {e.declared for e in links}
    missing = declared - evidence.keys()
    unused = evidence.keys() - declared
    assert not missing and not unused, (sorted(missing), sorted(unused))
    assert len(declared) == len(links)
    for edge in links:
        entry = evidence[edge.declared]
        if edge.transfer.outputs == UNNARROWED:
            assert (entry["unknown"] or "").strip(), edge.declared
        assert {"condition_text", "notes", "unknown", "settled_by"} <= entry.keys()
        assert (entry["quantity"],) == edge.transfer.quantities
        for side in ("written_at", "read_at"):
            assert entry[side], edge.declared
            for anchor in entry[side]:
                assert anchor["statement"].strip().upper() not in {
                    "END IF",
                    "ENDIF",
                    "RETURN",
                    "ELSE",
                }
                text = _routines(anchor["path"])[anchor["routine"]]
                assert "\n" + anchor["statement"] + "\n" in text, (
                    edge.declared,
                    anchor,
                )


def test_snow_depth_follows_mass_and_density(links):
    # SnowDepth(is) = SnowPack(is) * waterDens / SnowDens(is) in SnowCalc.
    for edge in links:
        for address in edge.outputs:
            if address.startswith(("output.snow.SWE_", "output.snow.DensSnow_")):
                cover = address.rsplit("_", 1)[1]
                assert f"output.snow.Sd_{cover}" in edge.outputs, edge.declared


def test_roof_irradiance_at_the_stebbs_call(links):
    # SPARTACUS precedes the solver. BEERS updates kdown_2d and ldown_2d later.
    for column in ("Kroof_in", "Lroof_in"):
        address = f"output.STEBBS.{column}"
        incoming = [e for e in links if address in e.outputs]
        assert {(e.source, e.target, e.transfer.step) for e in incoming} == {
            ("net_radiation.spartacus", "stebbs", 0),
            ("beers", "stebbs", 1),
        }
        for edge in incoming:
            for way in edge.condition:
                methods = set.intersection(*[
                    set(a.operand)
                    for a in way
                    if a.paths == ("model.physics.net_radiation",)
                ])
                assert (1001 in methods, 1 in methods) == (
                    edge.transfer.step == 0,
                    edge.transfer.step == 1,
                )


def test_stebbs_air_before_the_profile_update(links):
    # The first call uses outdoor_air_start_temperature and a log wind law.
    incoming = [e for e in links if "output.STEBBS.Tair_2" in e.outputs]
    assert {e.source for e in incoming} == {"local_time", "roughness_sublayer"}
    (profile,) = [e for e in incoming if e.source == "roughness_sublayer"]
    assert "output.STEBBS.ws_10" in profile.outputs
    assert profile.transfer.step == 1
    assert profile.transfer.during == "after initial step"


def test_canopy_height_in_most(links):
    # RSLProfile copies Zh even when the canopy correction is off.
    (height,) = [
        e
        for e in links
        if e.target == "roughness_sublayer" and e.transfer.quantities == ("Zh",)
    ]
    assert height.source == "roughness"
    assert height.outputs == ("output.RSL.zH_RSL",)
    assert any(
        a.paths == ("model.physics.roughness_sublayer",) and 0 in a.operand
        for way in height.condition
        for a in way
    )
    for edge in links:
        if edge.source == "stability" and edge.target == "roughness_sublayer":
            assert not set(edge.outputs) & {
                "output.RSL.zH_RSL",
                "output.RSL.Lc",
                "output.RSL.PAI",
                "output.RSL.FAI",
                "output.RSL.flag_RSL",
            }


def test_grass_albedo_over_snow(links):
    # NARP forms kup_ind_snow(is) before summing the surface fluxes.
    grass = [
        e
        for e in links
        if e.target == "net_radiation.narp"
        and e.transfer.quantities == ("albGrass_id",)
        and e.outputs
    ]
    assert {e.transfer.step for e in grass} == {0, 1}
    for edge in grass:
        assert set(edge.outputs) == {
            "output.snow.Qn_GrassSnow",
            "output.snow.kup_GrassSnow",
        }
    totals = {
        a
        for e in links
        if e.source == "net_radiation.narp" and e.target == "net_radiation"
        for a in e.outputs
    }
    assert {"output.SUEWS.QN", "output.SUEWS.Kup"} <= totals


def test_wetness_before_either_water_balance(links):
    # update_debug_info reads modState_init before the current hydroState.
    for surface in ("Paved", "Bldgs", "EveTr", "DecTr", "Grass", "BSoil", "Water"):
        previous = [e for e in links if f"output.debug.st_{surface}_prev" in e.outputs]
        assert {(e.source, e.transfer.step) for e in previous} == {
            ("snow", 1),
            ("surface_water", 1),
        }
        assert all(f"output.debug.st_{surface}_next" not in e.outputs for e in previous)


def test_configuration_columns_have_explicit_values():
    graph = compile_activation_graph()
    named = {
        output
        for edge in graph.comes_from("input.configuration")
        if edge.kind == "value" and edge.narrowed
        for output in edge.outputs
    }
    assert named == set(PROCESSES["input.configuration"].outputs)


def test_final_stores_reach_the_matching_next_snapshot():
    graph = compile_activation_graph()
    for owner in ("surface_water", "soil_moisture"):
        previous = {a for a in PROCESSES[owner].outputs if a.endswith("_prev")}
        assert previous
        for edge in graph.comes_from(owner):
            if edge.kind != "value" or not edge.narrowed:
                continue
            expected = {a[:-5] + "_prev" for a in edge.outputs if a.endswith("_next")}
            if not expected:
                continue
            copied = {
                a
                for r in graph.output_routes(edge.source)
                if r.delay_steps == 1 and r.process == owner and r.path[0] == edge
                for a in r.outputs
                if a in previous
            }
            assert copied == expected, edge.source


def test_soil_deficit_routes_drainage_to_other_covers():
    graph = compile_activation_graph()
    for surface in ("grass", "evetr", "dectr", "bsoil"):
        for path in (
            f"sites.*.properties.land_cover.{surface}.soil_store_capacity",
            f"sites.*.initial_states.{surface}.soilstore",
        ):
            uses = {e.target: e for e in graph.provides_to(path) if e.kind == "value"}
            assert uses["snow"].narrowed and not uses["snow"].outputs
            assert "SnowAlb" not in uses["snow"].affects
            wet = uses["surface_water"]
            assert "output.SUEWS.StWater" in wet.outputs
            assert "output.SUEWS.StPaved" in wet.outputs
            assert f"output.SUEWS.St{surface}".lower() not in {
                a.lower() for a in wet.outputs
            }
            assert all(
                any(a.paths == ("model.physics.snow_use",) for a in way)
                for way in wet.condition
            )


def test_snow_clearing_and_melt_read_the_saved_pack():
    graph = compile_activation_graph()
    for day in ("working_day", "holiday"):
        path = f"sites.*.properties.snow.snow_profile_24hr.{day}"
        routes = [r for r in graph.output_routes(path) if r.process == "snow"]
        assert any(
            "output.snow.SnowAlb" in r.outputs and r.delay_steps == 1 for r in routes
        )
        assert all(
            "output.snow.SnowAlb" not in r.outputs for r in routes if not r.delay_steps
        )
        for column in ("output.SUEWS.QMRain", "output.snow.frMelt_Paved"):
            assert {r.delay_steps for r in routes if column in r.outputs} == {1}


def test_starting_water_and_heat_are_copied():
    graph = compile_activation_graph()
    for name, columns in {
        "water.soilstore": {"ss_Water_prev", "ss_Water_next"},
        "dqndt": {"dqndt"},
    }.items():
        direct = graph.output_routes(f"sites.*.initial_states.{name}", max_links=0)
        assert {f"output.debug.{col}" for col in columns} <= {
            out for route in direct for out in route.outputs
        }


def test_humidity_and_wind_alone_cannot_set_the_air_temperature(links):
    for edge in links:
        if edge.target != "roughness_sublayer":
            continue
        if "output.SUEWS.Q2" in edge.outputs and "output.SUEWS.T2" not in edge.outputs:
            assert edge.affects == (), edge.declared
        if edge.source == "input.forcing" and "output.SUEWS.U10" in edge.outputs:
            assert ("output.SUEWS.T2" in edge.outputs) == (edge.affects is None)


def test_area_does_not_set_unlimited_evaporation_or_roughness_indices():
    graph = compile_activation_graph()
    for field in graph.value_fields:
        if field.endswith(".sfr"):
            for edge in graph.provides_to(field):
                if edge.target == "evaporation" and edge.kind == "value":
                    assert not any(
                        col.startswith((
                            "output.debug.ev0_",
                            "output.debug.QE0_",
                            "output.debug.RSS_",
                        ))
                        for col in edge.outputs
                    )
    for field in ("z0m_in", "zdm_in"):
        for route in graph.output_routes("sites.*.properties." + field):
            assert not {"output.RSL.FAI", "output.RSL.PAI"}.intersection(route.outputs)


def test_area_and_reflected_shortwave_at_the_first_step():
    graph = compile_activation_graph()
    for name, columns in {
        "land_cover.bldgs.alb": {"BEERS.Kdown2d"},
        "land_cover.bldgs.sfr": {"debug.st_Bldgs_prev", "debug.ss_Bldgs_prev"},
        "vertical_layers.building_frac": {"debug.st_Bldgs_prev", "debug.ss_Bldgs_prev"},
        **{
            f"land_cover.{plant}.sfr": {"SUEWS.LAI"}
            for plant in ("grass", "dectr", "evetr")
        },
    }.items():
        routes = graph.output_routes(f"sites.*.properties.{name}", max_links=0)
        assert {"output." + col for col in columns} <= {
            out for route in routes for out in route.outputs
        }, name
