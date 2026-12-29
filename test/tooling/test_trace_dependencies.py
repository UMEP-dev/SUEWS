"""Exercise the dependency questions at the command boundary."""

from copy import deepcopy
from dataclasses import replace
import json
from pathlib import Path

import pytest
import yaml

from scripts.data_model import trace_dependencies as deps
from scripts.data_model.trace_dependencies import main, receipt
from supy.data_model.core.provides_to import only
from supy.data_model.validation.provisions import find_route
from supy.data_model.validation.read_conditions import (
    Atom,
    compile_activation_graph,
    with_option,
)

pytestmark = [pytest.mark.tooling, pytest.mark.contract("C-TOOLING")]
SAMPLE = str(
    Path(__file__).resolve().parents[2] / "src/supy/sample_data/sample_config.yml"
)


@pytest.fixture
def ask(capsys):
    def run(*args):
        main([*args, "--json"])
        return json.loads(capsys.readouterr().out)

    return run


def test_paved_sample(ask):
    value = ask("value", "paved.alb", "--config", SAMPLE)
    path = "sites[0].properties.land_cover.paved.alb"
    site = value["by the declarations"][path]
    assert site["read"] and "net_radiation.narp" in site["active_targets"]
    groups = ask("config", SAMPLE)
    assert "by the declarations" in groups["scope"]
    assert path not in groups["given_not_read"] + groups["use_unknown"]
    assert groups["given_not_read"] and groups["read_not_given"]
    assert "model.physics.frontal_area_index" in groups["use_unknown"]
    assert "has no effect" not in json.dumps(groups)


def test_exclusive_processes(ask):
    result = ask("path", "storage_heat.ehc", "storage_heat.ohm")
    assert result["status"] == "no declared route" and not result["cut"]


def test_search_cut_and_delay(ask):
    args = ("path", "process:soil_moisture", "water_use.modelled")
    for limits in (
        ("--links", "0"),
        ("--steps", "0"),
        ("--limit", "0"),
        ("--limit", "4"),
    ):
        answer = ask(*args, *limits)
        assert answer["cut"] and answer["status"] == "unknown"
    result = ask(*args)
    assert result["status"] == "possible route"
    assert result["route"]["delay_steps"] == 1
    assert result["route"]["transfers"][0]["during"]


def test_process_seed_and_narrowing():
    graph = compile_activation_graph()
    direct, *others = graph.output_routes("anthropogenic_co2")
    assert not direct.possible and not direct.unnarrowed
    assert any(r.process == "biogenic_co2" for r in others)
    route, cut = find_route(graph, "anthropogenic_co2", "output.SUEWS.Fc")
    assert not cut and route.outputs == ("output.SUEWS.Fc",)


def test_unknown_output_scope():
    graph = compile_activation_graph()
    link = next(
        e
        for e in graph.provisions.edges
        if e.transfer and e.transfer.outputs.patterns is None and e.outputs
    )
    process = next(r for r in graph.output_routes(link.source) if r.path == (link,))

    assert receipt(process)["outputs"] == "unknown"


def test_height(ask):
    value = ask("value", "bldgh")
    readers = {r["process"]: r for r in value["direct"]}
    assert "bldgs.sfr > 0" in readers["roughness"]["when"]
    assert readers["net_radiation.spartacus"]["outputs"]
    assert "possible_routes" not in value
    assert ask("value", "bldgh", "--next")["possible_routes"]


def test_value_outputs_and_choice_are_separate(ask):
    answer = ask("value", "frontal_area_index")
    (roughness,) = [r for r in answer["direct"] if r["process"] == "roughness"]
    assert roughness["outputs"] != "unknown"
    choices = answer["also decides whether other uses take place"]
    assert any(e["target"] == "roughness" for e in choices)


def test_albedo_cannot_supply_porosity(ask):
    graph = compile_activation_graph()
    field = "sites.*.initial_states.grass.alb_id"
    route, _ = find_route(graph, field, "roughness", max_links=1)
    assert route is None
    answer = ask("value", "grass.alb_id", "--next")
    assert any(r["quantity"] == ["albGrass_id"] for r in answer["direct"])
    assert all(r["process"] != "roughness" for r in answer["possible_routes"])


def test_daily_leaf_area(ask):
    writer = ask("output", "DailyState.LAI_Grass")["writers"][0]
    assert writer["source"] == "leaf_area"
    parents = ask("process", writer["source"])["inputs"]
    assert any(e["source"] == "leaf_area.growth" for e in parents)
    growth = ask("process", "leaf_area.growth")
    inputs = {e["source"] for e in growth["inputs"]}
    assert {
        "daily_weather",
        "sites.*.initial_states.grass.lai_id",
        "sites.*.properties.land_cover.grass.lai.gdd_base",
    } <= inputs
    assert growth["at"] and growth["outputs"] and "modelled" in growth["runs"]


def test_option_change(ask):
    delta = ask("switch", "laimethod", "modelled", "observed")
    assert "leaf_area.growth" in delta["processes"]["stop"]
    assert "sites.*.properties.land_cover.grass.lai.gdd_base" in delta["uses"]["stop"]
    result = ask("value", "narp_emissivity_snow", "--option", "snow_use", "disabled")
    assert result["by the declarations"]["read"] == "never"
    assert "not read and no declared use" in result["by the declarations"]["use"]
    assert not result["direct"]


def test_presence_is_not_a_use(ask):
    value = ask("value", "temp_daily_mean")
    assert value["demands"]
    assert [r["process"] for r in value["direct"]] == ["water_use.modelled"]
    for name in ("lenday_id", "qn_av"):
        assert ask("value", name)["uses_when"] == "unknown"


def test_calculation_inputs(ask):
    result = ask("value", "paved.alb")
    address = next(e["target"] for e in result["takes"] if "@" in e["target"])
    inputs = ask("process", address)["inputs"]
    assert result["value"] in {e["source"] for e in inputs}


def test_ambiguous_surface(capsys):
    with pytest.raises(SystemExit, match="2"):
        main(["value", "sfr"])
    assert "paved.sfr" in capsys.readouterr().err


def test_graph_export_and_diff(ask, tmp_path):
    path = tmp_path / "before.json"
    ask("export", str(path))
    assert ask("diff", str(path)) == {"changes": {}}
    saved = json.loads(path.read_text(encoding="utf-8"))
    vegetation = saved["vegetation_state"]
    for row in vegetation.values():
        if row.get("affects") == ["albGrass_id"]:
            del row["affects"]
            break
    group = saved["biogenic_co2"]
    name = next(n for n in group if n.startswith("anthropogenic_co2>"))
    group[name].update(step=1, phase="first pass", outputs=[])
    group["runs"]["when"] = []
    saved["obsolete"] = {"old": {}}
    del saved["leaf_area"]["runs"]
    # Duplicate a disjunct without changing the read condition.
    read = next(row for row in saved["values"].values() if row["when"])
    read["when"] *= 2
    path.write_text(json.dumps(saved), encoding="utf-8")
    changes = ask("diff", str(path))["changes"]
    assert list(changes) == [
        "biogenic_co2",
        "leaf_area",
        "obsolete",
        "vegetation_state",
    ]
    assert "affects" in changes["vegetation_state"][0]
    assert changes["obsolete"] == ["gone old"]
    assert changes["leaf_area"] == ["new runs"]
    details = " ".join(changes["biogenic_co2"])
    assert "step from 1 to 0" in details and "outputs new output.SUEWS.Fc" in details
    assert "phase from first pass" in details and "runs: when from never" in details


def test_earliest_and_unreachable(ask):
    for a, b in [("roughness", "sun_position"), ("daily_weather", "local_time")]:
        assert ask("path", a, b, "--limit", "0")["status"] == "no declared route"
    args = ("path", "bsoil.soilstore", "surface_temperature", "--links")
    assert "--links" in ask(*args, "1")["unknown beyond limits, raise"]
    answer = ask(*args, "2")
    assert answer["route"]["delay_steps"] == 0
    assert len(answer["route"]["transfers"]) == 2
    paths = ask("path", "dectr.lai.lai_max", "SUEWS.T2")["possible ways"]
    for name in (
        "vegetation_state",
        "surface_conductance",
        "leaf_area.growth",
        "lumps",
    ):
        assert any(row.startswith(f"step 0 {name} ->") for row in paths)
    assert ask("path", "snow", "SUEWS.QE")["route"]["delay_steps"] == 0


def test_candidate_and_retained_values(ask):
    assert ask("path", "lenday_id", "SUEWS.T2")["status"] == "unknown"
    candidate = ask("path", "input.forcing", "SUEWS.zL", "--links", "1")
    assert candidate["status"] == "unknown (candidate output)"
    assert candidate["route"]["outputs"] == "unknown"
    checked = ask("path", "input.forcing", "debug.RAsnow")
    assert "output.debug.RAsnow" in checked["route"]["outputs"]
    assert ask("output", "Ts_Paved_dyohm")["starting_value_when"]


def test_switch_detail(ask):
    snow = ask("switch", "snow_use", "disabled", "enabled")
    assert snow["reads"]["conditional"] and snow["uses"] != snow["reads"]
    assert snow["links"]["start"] and snow["links"]["stop"]
    assert ask("switch", "stebbs.enabled", "false", "true")["has to be given"]["start"][
        "model.physics.stebbs.capacitance"
    ]
    assert (
        ask("value", "stebbs.capacitance", "--option", "stebbs.enabled", "true")[
            "by the declarations"
        ]["has to be given"]
        == "always"
    )
    assert (
        ask("value", "snowalb", "--option", "snow_use", "disabled")[
            "by the declarations"
        ]["use"]
        == "unknown"
    )
    assert ask("switch", "storage_heat", "ohm", "dyohm")["has to be given"]["stop"]


def test_family():
    atom = Atom(("choice",), "in", frozenset({2}))
    assert with_option(((atom,),), "choice", [1, 2]) == ((),)


def test_names(ask, capsys):
    assert "soil_moisture" in ask("process")["processes"]
    with pytest.raises(SystemExit):
        main(["path", "soil_moisture", "water_use.modelled"])
    error = capsys.readouterr().err
    assert "process:soil_moisture" in error and "model.physics.soil_moisture" in error
    assert ask("value", "walls.emis") == ask("value", "walls.*.emis")


def test_sites_and_lists(ask, monkeypatch):
    data, _ = deps.load_config(SAMPLE)
    first = data["sites"][0]
    data["sites"].append(deepcopy(first))
    second = data["sites"][1]
    paved = second["properties"]["land_cover"]["paved"]
    paved["sfr"] = 0
    paved["alb"] = {"ref": "only"}
    monkeypatch.setattr(deps, "load_config", lambda _: (data, deps.source_view(data)))
    sites = ask("value", "paved.alb", "--config", SAMPLE)["by the declarations"]
    a, b = sites.values()
    assert a["given"] and not b["given"]
    assert "input.configuration" not in a["active_targets"]
    assert a["active_targets"] != b["active_targets"]
    layers = second["properties"]["vertical_layers"]
    for empty in ([], None, {}):
        layers["walls"] = empty
        walls = ask("value", "walls.emis", "--config", SAMPLE)["by the declarations"]
        assert "sites[0].properties.vertical_layers.walls[1].emis" in walls
        assert not walls["sites[1].properties.vertical_layers.walls"]["given"]
    first["properties"]["land_cover"]["paved"]["alb"] = None
    assert (
        "sites[0].properties.land_cover.paved.alb"
        in ask("config", SAMPLE)["read_not_given"]
    )
    paved["alb"] = None
    data["model"]["physics"]["net_radiation"] = "unrecognised"
    monkeypatch.setattr(deps, "source_view", lambda doc: doc)
    assert ask("config", SAMPLE)["unknown"]


def test_narrowed_receipt_beats_candidate():
    graph = replace(compile_activation_graph())
    source, target = "input.forcing", "output.SUEWS.zL"
    edge = next(
        e
        for e in graph.provides_to(source)
        if e.transfer and target in e.outputs and e.transfer.outputs.patterns is None
    )
    checked = replace(
        edge,
        transfer=replace(edge.transfer, outputs=only("SUEWS.zL")),
        outputs=(target,),
    )
    graph.provisions = replace(
        graph.provisions, edges=(edge, checked, *graph.comes_from(target))
    )
    route, cut = find_route(graph, source, target, max_links=1)
    assert not cut and route.path == (checked,)


@pytest.mark.parametrize("missing", ["sites", "vertical_layers", "roofs"])
def test_omitted_container(ask, tmp_path, missing):
    data = yaml.safe_load(Path(SAMPLE).read_text(encoding="utf-8"))
    props = data["sites"][0]["properties"]
    data["model"]["physics"]["net_radiation"] = {"spartacus": {"ldown": "air"}}
    holder = {
        "sites": data,
        "vertical_layers": props,
        "roofs": props["vertical_layers"],
    }[missing]
    del holder[missing]
    file = tmp_path / "omitted.yml"
    file.write_text(yaml.safe_dump(data), encoding="utf-8")
    answer = ask("value", "roofs.alb", "--config", str(file))
    (place,) = answer["by the declarations"]
    assert place.endswith(missing)
    assert answer["by the declarations"][place]["read"] is True
    assert place in ask("config", str(file))["read_not_given"]


def test_path_condition_is_local_to_one_witness(ask):
    row = ask("path", "process:roughness_sublayer", "process:daily_weather")["route"]
    assert "basic" in row["when (for this route only)"]
    assert row["delay_steps"] == 1
    assert row["other parallel links on this chain (before gates)"] > 0


def test_switch_includes_configuration_demands(ask):
    started = ask("switch", "storage_heat", "ohm", "dyohm")["has to be given"]["start"]
    assert "sites.*.properties.lambda_c" in started
    assert any(".thermal_layers." in p for p in started)


def test_supplied_albedo_skips_the_fallback(ask):
    answer = ask("value", "grass.alb_max", "--config", SAMPLE)
    target = "sites.*.initial_states.grass.alb_id@fallback"
    assert any(
        e["target"] == target and "only when missing" in e for e in answer["takes"]
    )
    assert all(
        target not in row["active_targets"]
        for row in answer["by the declarations"].values()
    )
