"""The report that compares derived with shipped read conditions."""

from __future__ import annotations

import importlib.util
from pathlib import Path
import sys

import pytest

from supy.data_model.core.site import SPARTACUSParams
from supy.data_model.validation.read_conditions import compile_activation_graph

pytestmark = [pytest.mark.tooling, pytest.mark.contract("C-TOOLING")]

SCRIPT = (
    Path(__file__).parents[2] / "scripts" / "data_model" / "compare_read_conditions.py"
)


@pytest.fixture(scope="module")
def script():
    spec = importlib.util.spec_from_file_location("compare_read_conditions", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def _run(script, monkeypatch, capsys, *arguments):
    monkeypatch.setattr(sys, "argv", [SCRIPT.name, *arguments])
    script.main()
    return capsys.readouterr().out.splitlines()


def test_a_class_is_compared_field_by_field(script, monkeypatch, capsys):
    lines = _run(script, monkeypatch, capsys, "SnowParams")
    row = lines.index("narrower  sites.*.properties.snow.snow_depth_limit_paved")
    assert lines[row + 1 : row + 5] == [
        "    into     snow.removal",
        "    derived  snow_use is enabled, and land_cover.paved.sfr > 0",
        "    shipped  snow_use is enabled",
        "    shipped alone with  model.physics.snow_use = enabled; "
        "sites.*.properties.land_cover.paved.sfr = 0.0",
    ]


def test_the_counts_cover_every_field_of_the_choice(script, monkeypatch, capsys):
    lines = _run(
        script, monkeypatch, capsys, "--differences", "sites.*.properties.snow"
    )
    counts = {name: int(n) for name, _, n in (x.rpartition(" ") for x in lines[-6:])}
    total = counts.pop("fields       ")
    assert total == sum(counts.values()) > 20
    assert not any(line.startswith("equal  ") and "sites" in line for line in lines)


def test_the_missing_fields_are_listed_apart_from_those_of_a_calculation(
    script, monkeypatch, capsys
):
    # Without the declarations on the fields themselves, the calculations of the direct
    # albedo still take the first and nothing takes the second.
    for name in ("ground_albedo_dir_mult_fact", "air_ssa_lw"):
        extra = SPARTACUSParams.model_fields[name].json_schema_extra
        monkeypatch.delitem(extra, "provides_to")
    graph = compile_activation_graph.__wrapped__()
    monkeypatch.setattr(script, "compile_activation_graph", lambda: graph)
    lines = _run(script, monkeypatch, capsys, "--missing", "SPARTACUSParams")
    split = next(
        n for n, line in enumerate(lines) if line.endswith("calculation alone:")
    )
    factor = "sites.*.properties.spartacus.ground_albedo_dir_mult_fact"
    missing = "sites.*.properties.spartacus.air_ssa_lw"
    assert factor in lines[split:] and factor not in lines[:split]
    assert missing in lines[:split] and missing not in lines[split:]
    assert set(lines[: split - 2]) <= {*graph.undeclared, ""}


def test_an_unknown_choice_stops(script, monkeypatch):
    monkeypatch.setattr(sys, "argv", [SCRIPT.name, "SnowParam"])
    with pytest.raises(SystemExit, match="SnowParam"):
        script.main()
