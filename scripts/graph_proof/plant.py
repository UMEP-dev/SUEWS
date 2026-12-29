"""Plant faults in the declared relations and see which ones the proof notices.

Each fault changes one declaration of a class, as a slip of the pen would, and the
graph is bound again. A fault is noticed if the compiler refuses the graph or the
report has a line that it does not have without the fault. As a second net, the
packaged sample, which is known to be sound, is judged with the fault in it.

    python scripts/graph_proof/plant.py [--per-kind 12] [--seed 1]
"""

from __future__ import annotations

import argparse
from collections import defaultdict
from collections.abc import Callable, Iterator
import copy
from dataclasses import replace
from multiprocessing import get_context
import random
import time
from typing import Any
import warnings

from encode import is_plain
from prove import Prover, stated_in
from replay import sample_document

from supy.data_model.core.expectation import Expect
from supy.data_model.core.read_when import always
from supy.data_model.validation.expectations import judge
from supy.data_model.validation.read_conditions import (
    NEVER,
    ActivationGraph,
    Condition,
    ReadConditionError,
    _positions,
    compile_activation_graph,
)

TURNED = {"<": ">", ">": "<", "<=": ">=", ">=": "<=", "=": "!=", "!=": "="}
COMPARES = frozenset(TURNED)


def _number(e: Expect) -> bool:
    return e.op in COMPARES and isinstance(e.than, (int, float))


def _turn(e: Expect) -> list[Expect] | None:
    return [replace(e, op=TURNED[e.op])] if e.op in COMPARES else None


def _drop(_e: Expect) -> list[Expect]:
    return []


def _shift(by: float) -> Callable[[Expect], list[Expect] | None]:
    """Move a limit so that the relation asks for more, or for less."""

    def change(e: Expect) -> list[Expect] | None:
        if not _number(e) or e.op in {"=", "!="}:
            return None
        return [replace(e, than=e.than + (by if e.op[0] == ">" else -by))]

    return change


def _contradict(e: Expect) -> list[Expect] | None:
    """Add a relation that leaves no value, as from a second author."""
    opposite = {"<": ">=", "<=": ">", ">": "<=", ">=": "<", "=": "!=", "!=": "="}
    if e.op not in opposite or e.warns:
        return None
    return [e, replace(e, op=opposite[e.op])]


def _repeat(e: Expect) -> list[Expect] | None:
    """Add a weaker relation that says nothing new."""
    if not _number(e) or e.op not in {">=", ">"} or e.warns:
        return None
    return [e, replace(e, than=e.than - 1.0)]


def _swap(e: Expect) -> list[Expect] | None:
    if e.op not in {"<", "<=", ">", ">="} or not isinstance(e.than, str):
        return None
    if "@" in e.value:
        return None
    return [replace(e, value=e.than, than=e.value)]


def _other_option(e: Expect) -> list[Expect] | None:
    """Turn each option test of the condition round."""
    when = copy.deepcopy(dict(e.when))
    found = False
    for way in when.get("any_of", ()):
        for atom in way:
            for op, other in (("in", "not_in"), ("not_in", "in")):
                if op in atom:
                    atom[other] = atom.pop(op)
                    found = True
                    break
    return [replace(e, when=when)] if found else None


def _never(e: Expect) -> list[Expect] | None:
    """Ask for two things that exclude each other."""
    when = copy.deepcopy(dict(e.when))
    test = {"path": "model.physics.water_use", "in": ["modelled"]}
    unmet = {"path": "model.physics.water_use", "not_in": ["modelled"]}
    ways = [[*way, test, unmet] for way in when.get("any_of", [[]])]
    return [replace(e, when={"any_of": ways})]


def _wrong_field(e: Expect) -> list[Expect] | None:
    """Misspell the address."""
    return [replace(e, value=e.value + "x")] if "@" not in e.value else None


def _always(e: Expect) -> list[Expect] | None:
    return None if e.when == always() else [replace(e, when=always())]


def _choices(e: Expect) -> list[Expect] | None:
    """Leave a single choice where an option may take several."""
    if e.op != "one of" or len(e.than) < 2:
        return None
    return [replace(e, than=e.than[:1])]


KINDS: dict[str, Callable[[Expect], list[Expect] | None]] = {
    "address misspelt": _wrong_field,
    "condition that is never met": _never,
    "contradicting relation added": _contradict,
    "weaker relation added": _repeat,
    "comparison turned round": _turn,
    "two sides swapped": _swap,
    "limit too strict by 1": _shift(1.0),
    "limit too loose by 1": _shift(-1.0),
    "option test turned round": _other_option,
    "condition left out": _always,
    "choice left out": _choices,
    "relation left out": _drop,
}


def declared(graph: ActivationGraph) -> list[tuple[type, int, str]]:
    """Return each declaration that is plain at some place, once."""
    plain = {
        id(node.declared): node.address
        for node in graph.expectations.values()
        if all(is_plain(graph, a) for a in node.reads)
    }
    found = {}
    for _, cls, *_ in _positions(graph.root):
        for base in cls.__mro__:
            for i, e in enumerate(vars(base).get("expects", ())):
                if id(e) in plain:
                    found[base, i] = plain[id(e)]
    return [(base, i, address) for (base, i), address in found.items()]


def planted(graph: ActivationGraph, base: type, i: int, new: list[Expect]) -> Any:
    """Return the graph with *new* in place of declaration *i* of *base*."""
    old = vars(base)["expects"]
    base.expects = (*old[:i], *new, *old[i + 1 :])
    try:
        other = replace(graph)  # shares the fields and conditions, not the relations
        other.__dict__["uses"] = graph.uses
        _ = other.expectations
        other.__dict__["stated"] = stated_in(other)
        return other
    finally:
        base.expects = old


FIELD = "field said to be read elsewhere"


def _elsewhere(condition: Condition) -> Condition | None:
    """Return *condition* with its first option test turned round."""
    for i, way in enumerate(condition):
        for j, atom in enumerate(way):
            if atom.domain is not None:
                op = "not_in" if atom.op == "in" else "in"
                new = (*way[:j], replace(atom, op=op), *way[j + 1 :])
                return (*condition[:i], new, *condition[i + 1 :])
    return None


def misdeclared(graph: ActivationGraph, path: str) -> ActivationGraph:
    """Return the graph with a wrong ``read_when`` on the field at *path*."""
    node = graph.nodes[path]
    when = _elsewhere(node.condition)
    needed = NEVER if node.presence_condition == NEVER else when
    node = replace(node, condition=when, presence_condition=needed)
    return replace(graph, nodes={**graph.nodes, path: node})


_state: dict[str, Any] = {}


def _lines(graph: ActivationGraph) -> set[str]:
    return Prover(graph).run().faults


def _sample_failures(graph: ActivationGraph) -> set[str]:
    return {
        f"{v.path} {v.expected.address}"
        for v in judge(sample_document(), graph=graph).failures
    }


def _try(case: tuple[str, type, int, str]) -> tuple[str, str, str, bool, str]:
    kind, base, i, address = case
    warnings.simplefilter("ignore")
    graph = _state["graph"]
    try:
        if kind == FIELD:
            other = misdeclared(graph, address)
            _ = other.expectations
        else:
            other = planted(graph, base, i, KINDS[kind](vars(base)["expects"][i]))
    except (ReadConditionError, KeyError) as error:
        return kind, address, "compiler", False, str(error)
    extra = sorted(_lines(other) - _state["lines"])
    sample = bool(_sample_failures(other) - _state["sample"])
    return kind, address, "solver" if extra else "missed", sample, "; ".join(extra[:2])


def cases(graph: ActivationGraph, per_kind: int, seed: int) -> Iterator[tuple]:
    pick = random.Random(seed)
    where = declared(graph)
    for kind, change in KINDS.items():
        fits = [
            (kind, base, i, a) for base, i, a in where
            if change(vars(base)["expects"][i]) is not None
        ]  # fmt: skip
        yield from pick.sample(fits, min(per_kind, len(fits)))
    fields = sorted({
        read for node in graph.expectations.values() for read in node.reads
        if read in graph.value_fields and _elsewhere(graph.nodes[read].condition)
        and all(is_plain(graph, a) for a in node.reads)
    })  # fmt: skip
    for path in pick.sample(fields, min(per_kind, len(fields))):
        yield FIELD, object, 0, path


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--per-kind", type=int, default=12)
    parser.add_argument("--seed", type=int, default=1)
    args = parser.parse_args()
    warnings.simplefilter("ignore")
    graph = compile_activation_graph()
    _state.update(graph=graph, lines=_lines(graph), sample=_sample_failures(graph))
    todo = list(cases(graph, args.per_kind, args.seed))
    print(f"{len(declared(graph))} plain declarations, {len(todo)} faults", flush=True)
    start = time.perf_counter()
    counts: dict[str, dict[str, int]] = defaultdict(lambda: defaultdict(int))
    with get_context("fork").Pool() as pool:
        for kind, address, by, sample, why in pool.imap(_try, todo):
            counts[kind][by] += 1
            counts[kind]["missed, sample knows"] += by == "missed" and sample
            print(
                f"  {by:8} {'sample' if sample else '':6} {kind}: "
                f"{address.replace('sites.*.', '')} | {why.replace('sites.*.', '')[:220]}",
                flush=True,
            )
    for kind, found in counts.items():
        print(f"{kind}: {dict(found)}")
    print(f"{time.perf_counter() - start:.0f} s")


if __name__ == "__main__":
    main()
