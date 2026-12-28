"""Compare what the fields provide to with when they are declared as read.

Each field of the data model says when it is read (``read_when``) and what takes it
(``provides_to``). The second also tells when the field is read. This script sets the
two beside each other, by logic, for the fields chosen::

    python scripts/data_model/compare_read_conditions.py SnowParams
    python scripts/data_model/compare_read_conditions.py 'sites.*.initial_states.snowalb'
    python scripts/data_model/compare_read_conditions.py --missing sites.*.properties
    python scripts/data_model/compare_read_conditions.py

A choice is a class (its fields, wherever it is held) or the start of a path; without
one it takes every field. For each field it prints how the derived condition relates to
the shipped one:

``equal``      both hold in the same configurations;
``narrower``   the derived one holds only in some of those of the shipped one;
``wider``      the derived one also holds where the shipped one does not;
``other``      each holds somewhere alone.

For a difference it adds both conditions and a configuration that shows it. ``into``
names what takes the field; ``(asked for)`` marks a reader that does not use the value.
The end of the report counts the fields that do not say yet what takes them;
``--missing`` lists those instead. It also lists the fields that only a calculation
declared in ``value_uses`` takes: those count as declared, but may have other takers.
``--differences`` leaves out the fields that are equal.
"""

from __future__ import annotations

import argparse
from collections import Counter
from collections.abc import Iterable, Mapping
from pathlib import Path
import sys
from typing import Any

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "docs"))

from rulebook_field_coverage import read_when_text

from supy.data_model.core.physics_written import WRITTEN_FORMS, option_text
from supy.data_model.validation.read_conditions import (
    ActivationGraph,
    compile_activation_graph,
)


def chosen_fields(graph: ActivationGraph, choices: Iterable[str]) -> list[str]:
    """Return the value fields that *choices* name; all of them for no choice."""
    choices = [choice.rstrip(".") for choice in choices]
    if not choices:
        return list(graph.value_fields)
    found: dict[str, None] = {}
    for choice in choices:
        fields = [
            path
            for path in graph.value_fields
            if path == choice
            or path.startswith(f"{choice}.")
            or choice in {base.__name__ for base in graph.nodes[path].owner.__mro__}
        ]
        if not fields:
            raise SystemExit(f"no class and no path of the data model: {choice}")
        found.update(dict.fromkeys(fields))
    return list(found)


def _example(values: Mapping[str, Any]) -> str:
    """Write a configuration on one line, options by name."""
    texts = []
    for path, value in sorted(values.items()):
        name = path.rsplit(".", 1)[-1]
        is_option = name in WRITTEN_FORMS and not isinstance(value, bool)
        shown = option_text(name, value) if is_option else value
        texts.append(f"{path} = {shown}")
    return "; ".join(texts) or "any"


def _takers(graph: ActivationGraph, path: str) -> list[str]:
    """Return what takes the field at *path*, for a value or because it asks for it."""
    reason = graph.provisions.unused.get(path)
    if reason is not None:
        return [f"nothing: {reason}"]
    marks = {"value": "", "demand": " (asked for)", "choice": " (as a choice)"}
    return [edge.target + marks[edge.kind] for edge in graph.provides_to(path)]


def by_calculation_alone(graph: ActivationGraph, path: str) -> bool:
    """Return whether only calculations of ``value_uses`` take the value at *path*."""
    takers = [e.target for e in graph.provides_to(path) if e.kind != "choice"]
    return bool(takers) and all("@" in taker for taker in takers)


def report(
    graph: ActivationGraph, fields: Iterable[str], *, differences: bool = False
) -> Iterable[str]:
    """Yield the lines of the comparison for *fields*."""
    counts: Counter[str] = Counter()
    undeclared = set(graph.undeclared)
    for path in fields:
        if path in undeclared:
            counts["not declared"] += 1
            continue
        found = graph.compare_with_derived(path)
        counts[found.relation] += 1
        if found.relation == "equal" and differences:
            continue
        yield f"{found.relation:9} {path}"
        yield f"    into     {', '.join(_takers(graph, path))}"
        yield f"    derived  {read_when_text(graph.derived_condition(path), path)}"
        if found.relation == "equal":
            continue
        yield f"    shipped  {read_when_text(graph.condition(path), path)}"
        if found.first_only is not None:
            yield f"    derived alone with  {_example(found.first_only)}"
        if found.second_only is not None:
            yield f"    shipped alone with  {_example(found.second_only)}"
    yield ""
    for relation in ("equal", "narrower", "wider", "other", "not declared"):
        yield f"{relation:13} {counts[relation]}"
    yield f"{'fields':13} {counts.total()}"


def main() -> None:
    """Print the report that the arguments ask for."""
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter
    )
    parser.add_argument("choice", nargs="*", help="class name or start of a path")
    parser.add_argument("--missing", action="store_true", help="list undeclared fields")
    parser.add_argument("--differences", action="store_true", help="leave out equals")
    given = parser.parse_args()
    graph = compile_activation_graph()
    fields = chosen_fields(graph, given.choice)
    if given.missing:
        undeclared = set(graph.undeclared)
        missing = [path for path in fields if path in undeclared]
        alone = [path for path in fields if by_calculation_alone(graph, path)]
        print("\n".join(missing))
        print(f"\n{len(missing)} of {len(fields)} fields do not say what takes them")
        print(f"\n{len(alone)} are taken by a declared calculation alone:\n")
        print("\n".join(alone))
        return
    for line in report(graph, fields, differences=given.differences):
        print(line)


if __name__ == "__main__":
    main()
