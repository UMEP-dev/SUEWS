"""Exercise the dependency questions at the command boundary."""

import json
from pathlib import Path

import pytest

from scripts.data_model.trace_dependencies import main, receipt
from supy.data_model.validation.provisions import find_route
from supy.data_model.validation.read_conditions import compile_activation_graph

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
    assert "has no effect" not in json.dumps(groups)


def test_exclusive_processes(ask):
    result = ask("path", "storage_heat.ehc", "storage_heat.ohm")
    assert result["status"] == "no declared route" and not result["cut"]


def test_search_cut_and_delay(ask):
    args = ("path", "soil_moisture", "water_use.modelled")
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
    assert result["by the declarations"]["use"] == "unknown"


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
    assert list(changes) == ["biogenic_co2", "leaf_area", "obsolete"]
    assert changes["obsolete"] == ["gone old"]
    assert changes["leaf_area"] == ["new runs"]
    details = " ".join(changes["biogenic_co2"])
    assert "step from 1 to 0" in details and "outputs new output.SUEWS.Fc" in details
    assert "phase from first pass" in details and "runs: when from never" in details
