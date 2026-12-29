"""Save and compare compiled declarations, independently of source layout."""

from collections.abc import Callable
from functools import partial
import json
from pathlib import Path

from supy.data_model.validation.condition_logic import (
    allowed_values,
    compare_conditions,
)
from supy.data_model.validation.provisions import PROCESSES
from supy.data_model.validation.read_conditions import ActivationGraph, Atom


def _encode(condition):
    return [
        [
            [
                list(a.paths),
                a.op,
                sorted(a.operand) if isinstance(a.operand, frozenset) else a.operand,
                sorted(a.domain) if a.domain is not None else None,
                a.boolean,
            ]
            for a in way
        ]
        for way in condition
    ]


def _decode(data):
    return tuple(
        tuple(
            Atom(
                tuple(paths),
                op,
                frozenset(value) if isinstance(value, list) else value,
                frozenset(domain) if domain is not None else None,
                boolean,
            )
            for paths, op, value, domain, boolean in way
        )
        for way in data
    )


def snapshot(graph: ActivationGraph) -> dict:
    """Group incoming transfers, field uses and owned outputs by process."""
    groups = {}

    def record(group, label, condition, **details):
        groups.setdefault(group, {})[label] = {"when": _encode(condition), **details}

    for name, condition in graph.provisions.runs.items():
        proc = PROCESSES[name]
        record(
            name,
            "runs",
            condition,
            parent=proc.parent,
            at=list(proc.at),
            outputs=sorted(proc.outputs),
        )
    for path in graph.value_fields:
        record("values", path + " read", graph.condition(path))
        record("values", path + " derived", graph.derived_condition(path))
    for name, condition in graph.provisions.starting_outputs.items():
        record("starting outputs", name, condition)
    for edge in graph.provisions.edges:
        onward = {} if edge.affects is None else {"affects": sorted(edge.affects)}
        if link := edge.transfer:
            record(
                edge.target,
                edge.declared,
                edge.condition,
                **onward,
                step=link.step,
                phase=link.at,
                during=link.during,
                outputs=sorted(edge.outputs) if link.outputs.patterns is not None else "unknown",
            )
        elif edge.kind != "feeds":
            scope = sorted(edge.outputs) if getattr(edge, "narrowed", False) else "unknown"
            record(
                edge.target,
                edge.kind + " " + edge.source,
                edge.condition,
                **onward,
                outputs=scope,
            )
    return groups


def _changes(before, after, allowed, describe):
    for key in sorted(before.keys() | after.keys()):
        old, new = before.get(key), after.get(key)
        if old == new:
            continue
        if key == "when":
            left, right = _decode(old), _decode(new)
            try:
                if compare_conditions(left, right, allowed).relation == "equal":
                    continue
            except KeyError:
                yield "condition uses a removed field"
                continue
            old, new = describe(left), describe(right)
        if key == "outputs" and isinstance(old, list) and isinstance(new, list):
            for status, items in (
                ("gone", set(old) - set(new)),
                ("new", set(new) - set(old)),
            ):
                if items:
                    yield f"outputs {status} " + ", ".join(sorted(items))
        else:
            yield f"{key} from {old} to {new}"


def differences(graph: ActivationGraph, before: dict, after: dict, describe: Callable) -> dict:
    """Compare condition meanings on the current schema's admissible domains."""
    result = {}
    allowed = partial(allowed_values, graph)
    for group in sorted(before.keys() | after.keys()):
        old, new = before.get(group, {}), after.get(group, {})
        rows = []
        for label in sorted(old.keys() | new.keys()):
            if label not in old or label not in new:
                rows.append(("new " if label in new else "gone ") + label)
            elif old[label] != new[label]:
                rows.extend(
                    f"changed {label}: {change}"
                    for change in _changes(old[label], new[label], allowed, describe)
                )
        if rows:
            result[group] = rows
    return result


def graph_file(graph: ActivationGraph, command: str, filename: str, describe: Callable) -> dict:
    """Export to a new file or compare the working declarations with one."""
    current = snapshot(graph)
    path = Path(filename)
    if command == "export":
        with path.open("x", encoding="utf-8") as stream:
            json.dump(current, stream, sort_keys=True)
        return {"saved": filename}
    before = json.loads(path.read_text(encoding="utf-8"))
    if not isinstance(before, dict) or "values" not in before:
        raise ValueError("expected a deps export file")
    return {"changes": differences(graph, before, current, describe)}
