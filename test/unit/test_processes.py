"""The processes that the fields provide to."""

from __future__ import annotations

import itertools
from pathlib import Path
import re

import pytest

from supy.data_model.core.provides_to import OUTPUT_PREFIX
from supy.data_model.output import OUTPUT_REGISTRY
from supy.data_model.validation.condition_logic import (
    allowed_values,
    compare_conditions,
)
from supy.data_model.validation.provisions import PROCESSES
from supy.data_model.validation.read_conditions import compile_activation_graph

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

ROOT = Path(__file__).parents[2]
_DEFINED = {
    ".f95": r"(?im)^(?!\s*end\b)[^!'\"\n]*\b(?:subroutine|function)[ \t]+{}\b",
    ".rs": r"(?m)^[^/\n]*\bfn\s+{}\b",
    ".py": r"(?m)^\s*(?:def|class)\s+{}\b",
}


def _is_defined(pointer: str) -> bool:
    """Return whether ``path:symbol`` names a routine, function or class there."""
    path, _, symbol = pointer.partition(":")
    source = ROOT / path
    if not (symbol and source.is_file()):
        return False
    pattern = _DEFINED[source.suffix].format(re.escape(symbol))
    return bool(
        re.search(pattern, source.read_text(encoding="utf-8", errors="replace"))
    )


def test_every_place_in_the_source_exists():
    missing = [
        (process.name, at)
        for process in PROCESSES.values()
        for at in process.at
        if not _is_defined(at)
    ]
    assert missing == []
    assert all(process.at for process in PROCESSES.values())


@pytest.mark.parametrize(
    "pointer",
    [
        "src/suews/src/suews_phys_snow.f95:SnowMelting",
        "src/suews/src/suews_phys_snow.f95:SnowFrac",
        "src/suews/src/suews_phys_snow.f95",
        "src/suews/src/suews_phys_hail.f95:SnowCalc",
    ],
)
def test_a_wrong_place_is_noticed(pointer):
    assert not _is_defined(pointer)


def test_every_output_that_a_process_feeds_is_written():
    written = {
        f"{variable.group}.{variable.name}" for variable in OUTPUT_REGISTRY.variables
    }
    fed = {
        target.removeprefix(OUTPUT_PREFIX)
        for process in PROCESSES.values()
        for target in process.outputs
        if target.startswith(OUTPUT_PREFIX)
    }
    assert not fed - written, ("Check core/links_outputs.py", sorted(fed - written))


def test_every_process_that_feeds_something_reaches_an_output():
    reaching = {
        name
        for name, process in PROCESSES.items()
        if process.outputs or not process.feeds
    }
    while more := {
        name
        for name, process in PROCESSES.items()
        if name not in reaching and any(t.process in reaching for t in process.feeds)
    }:
        reaching |= more
    missing = set(PROCESSES) - reaching
    assert not missing, ("Check feeds in core/links_<scheme>.py", sorted(missing))


def test_the_names_are_plain_and_differ_from_the_fields():
    graph = compile_activation_graph()
    for name in PROCESSES:
        assert re.fullmatch(r"[a-z][a-z0-9_]*(\.[a-z][a-z0-9_]*)*", name)
        assert name not in graph.nodes


def test_a_part_of_a_process_runs_only_where_the_whole_does():
    graph = compile_activation_graph()
    runs = graph.provisions.runs
    for name, whole in itertools.product(PROCESSES, repeat=2):
        if name.startswith(whole + "."):
            found = compare_conditions(
                runs[name], runs[whole], lambda p, atom: allowed_values(graph, p, atom)
            )
            assert found.relation in {"equal", "narrower"}, (name, found)
