"""Hold the old checks against examples that the solver makes from the new rules.

    python scripts/graph_proof/compare.py                        # every plain relation
    python scripts/graph_proof/compare.py roughness_length_order # these checks only

The solver gives several examples for each relation, each as close to the packaged
sample as the case allows:

- ``met`` and ``broken``;
- ``edge met`` and ``edge broken``: just on either side of the limit;
- one with broken values for each value of each option that decides whether the
  relation applies, and one for each other condition when it is not met.

The check that a relation restates and ``judge()`` then see the same document. A
difference says that the two do not mean the same; it does not say which is right.
"""

from __future__ import annotations

import argparse
from collections import Counter, defaultdict
from collections.abc import Iterator
from multiprocessing import get_context
import re
from typing import Any
import warnings

from encode import real
from prove import Prover, _name
from replay import _put, sample_document, written
import z3

from supy.data_model.validation.catalogue import RulesRegistry, ValidationContext
from supy.data_model.validation.expectations import _UsableValues, judge
from supy.data_model.validation.field_verdicts import judge_fields
from supy.data_model.validation.read_conditions import compile_activation_graph

STEP = 1e-3
#: What the sample leaves out and some options need. Without it a check may wait.
COMPLETE = {
    "sites.*.properties.soil_observation": {"layer_depth": 0.35, "layer_top": 0.0},
    **{
        f"sites.*.properties.land_cover.{name}.soil_field_capacity": 0.5
        for name in ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil")
    },
}
#: What an old check says of a configuration without a fault: it has not looked.
NOTICE = re.compile(r"has surface fraction 0; active-surface")


def _at_sample(prover: Prover, sample: Any) -> list[z3.BoolRef]:
    """Return one wish for each field: the value that the sample has."""
    e, wishes = prover.e, [z3.Not(prover.e.continued)]
    for path, x in e.vars.items():
        here = sample
        for step in path.split("."):
            if step == "*":
                here = here[0] if here else None
            else:
                here = here.get(step) if isinstance(here, dict) else None
        here = here.get("value") if isinstance(here, dict) else here
        if path in e.options:
            if here in e.options[path]:
                wishes.append(x == e.options[path].index(here))
        elif isinstance(here, (int, float)):
            wishes.append(x == real(here))
    return wishes + list(e.given.values())


def closest(solver: z3.Solver, wishes: list[z3.BoolRef], *must: z3.BoolRef) -> Any:
    """Return a model of *must* that gives up few of the *wishes*, or None."""
    flags = {f"wish {i}": w for i, w in enumerate(wishes)}
    solver.push()
    solver.add(*must, *(z3.Implies(z3.Bool(f), w) for f, w in flags.items()))
    while (answer := solver.check(*map(z3.Bool, flags))) == z3.unsat:
        core = [str(c) for c in solver.unsat_core()]
        if not core:
            break
        for name in core:
            del flags[name]
    model = solver.model() if answer == z3.sat else None
    solver.pop()
    return model


def edges(prover: Prover, rule: Any) -> Iterator[tuple[str, z3.BoolRef]]:
    """Give the values just on either side of each limit of *rule*."""
    node, value = rule.node, prover.e.value
    op, slack = node.declared.op, node.declared.tolerance
    if op not in {"<", "<=", ">", ">=", "=", "within"} or node.met_by is not None:
        return
    v = value(node.judged)
    ends = [value(a) if isinstance(a, str) else real(a) for a in node.limits]
    whole = z3.is_int(v)
    ways = {"within": (1, -1), "=": (1,)}.get(op, (1 if op[0] == ">" else -1,))
    for end, way in zip(ends, ways, strict=True):
        if slack:  # Well inside and well outside the tolerance.
            inner, outer = -slack / 2, -slack * 10
        elif op in {"<", ">"}:
            inner, outer = 1 if whole else STEP, 0
        else:
            inner, outer = 0, -1 if whole else -STEP
        side = "" if len(ends) == 1 else (" low" if way == 1 else " high")
        yield f"edge met{side}", z3.And(rule.met, v == end + way * real(inner))
        yield (
            f"edge broken{side}",
            z3.And(z3.Not(rule.met), v == end + way * real(outer)),
        )


def cases(prover: Prover, address: str) -> Iterator[tuple[str, z3.BoolRef]]:
    """Give the questions to ask about one relation, each with its name."""
    e, rule = prover.e, prover.rules[address]
    broken = z3.Not(rule.met)
    yield "met", z3.And(rule.applies, rule.met)
    yield "broken", rule.fails
    for name, there in edges(prover, rule):
        yield name, z3.And(rule.applies, there)
    seen = set()
    for i, way in enumerate(rule.node.condition):
        for j, atom in enumerate(way):
            rest = [e.atom(a) for k, a in enumerate(way) if k != j]
            if atom.op in {"in", "not_in"} and atom.paths[0] in e.options:
                (path,) = atom.paths
                for code, option in enumerate(e.options[path]):
                    said = f"broken, {path.rsplit('.', 1)[-1]} {_name(path, option)}"
                    key = (path, code, tuple(sorted(map(str, rest))))
                    if key not in seen:
                        seen.add(key)
                        here = z3.And(broken, e.vars[path] == code, *rest)
                        yield f"{said} [{i}]", here
                    if (path, code) not in seen and len(rule.node.condition) > 1:
                        # No other way may let the relation apply.
                        seen.add((path, code))
                        never = z3.Not(e.when(rule.node.condition))
                        yield (
                            f"{said}, off",
                            z3.And(broken, e.vars[path] == code, never),
                        )
            elif (key := (str(atom), tuple(sorted(map(str, rest))))) not in seen:
                seen.add(key)
                names = " + ".join(p.rsplit(".", 2)[-2] for p in atom.paths)
                off = z3.Not(e.atom(atom))
                yield (
                    f"broken, not {names} {atom.op} {atom.operand} [{i}]",
                    z3.And(broken, off, *rest),
                )


_graph: Any = None
_prover: Any = None


def _sample() -> Any:
    """Return the packaged sample, completed in place for every later example."""
    document = sample_document()
    for path, value in COMPLETE.items():
        _put(document, path, value)
    return document


def _old(document: Any, saved: Any, checks: list[str] | None) -> dict[str, set]:
    said: dict[str, set] = defaultdict(set)
    context = ValidationContext(document, saved_states=saved)
    found, _ = RulesRegistry(rule_ids=checks).run_validation_with_records(context)
    for r in found:
        if r.status != "PASS" and not NOTICE.search(r.message or ""):
            kind = "error" if r.status == "ERROR" else "warning"
            said[kind].add((r.rule_id, r.parameter, r.message))
    return dict(said)


def _both(document: Any, saved: Any, address: str) -> dict[str, Any]:
    """Return what the relations of a check and the check itself say of a document.

    Where they differ, ``state`` is that of the relation at *address*, and the two
    ``beside`` are what the other rules of each side say.
    """
    check = _graph.expectations[address].declared.check
    warnings.simplefilter("ignore")
    new: dict[str, set] = defaultdict(set)
    beside = set()
    verdicts = judge(document, saved, graph=_graph).verdicts
    for v in verdicts:
        if v.state != "fails":
            continue
        kind = "warning" if v.expected.declared.warns else "error"
        if v.expected.declared.check == check:
            new[kind].add(v.path)
        else:
            beside.add((kind, v.expected.declared.check, v.path))
    said = {"new": dict(new), "old": _old(document, saved, [check])}
    if set(said["new"]) != set(said["old"]):
        fields = judge_fields(_UsableValues(document, saved, graph=_graph))
        beside |= {("field", v.state, v.path) for v in fields}
        (said["state"], *_) = (
            v.state for v in verdicts if v.expected.address == address
        )
        said["new beside"] = beside
        said["old beside"] = {
            (kind, rule, path)
            for kind, those in _old(document, saved, None).items()
            for rule, path, _ in those
            if rule != check
        }
    return said


def _compared(address: str) -> list[tuple[str, str, str, Any]]:
    """Return what both say of each example of one relation; None if there is none."""
    rule, found = _prover.rules[address], []
    solver, wishes = _prover._solver(), _at_sample(_prover, _sample())
    # Alone if that is possible: only then does the check answer for this one.
    others = [z3.Not(r.fails) for a, r in _prover.rules.items() if a != address]
    for name, must in cases(_prover, address):
        model = closest(solver, wishes + others, must)
        check = rule.node.declared.check
        both = model and _both(*written(_prover, model), address)
        found.append((check, address, name, both))
    return found


def _kind(both: dict[str, Any], address: str) -> str:
    """Say in a word how the two differ."""
    more, less = (
        set(both["new"]) - set(both["old"]),
        set(both["old"]) - set(both["new"]),
    )
    if more and less:
        return "error on one side, warning on the other"
    if more:
        return f"only new {'/'.join(sorted(more))}"
    names = {
        a.split("@")[0].replace(".*", "[0]") for a in _graph.expectations[address].reads
    }
    if any(kind == "error" and at in names for kind, _, at in both["new beside"]):
        return "old names it again, the value is refused by another rule"
    return f"only old {'/'.join(sorted(less))}, new {both['state']}"


def main() -> None:
    """Compare the checks named on the command line, or all."""
    global _graph, _prover  # ruff: ignore[global-statement]
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("checks", nargs="*")
    parser.add_argument("--all", action="store_true", help="print every example")
    args = parser.parse_args()
    _graph = compile_activation_graph()
    _prover = Prover(_graph)
    wanted = [
        address
        for address, rule in _prover.rules.items()
        if not args.checks or rule.node.declared.check in args.checks
    ]
    with get_context("fork").Pool() as pool:
        found = [f for fs in pool.imap(_compared, wanted) for f in fs]
    counts: dict[str, Counter] = defaultdict(Counter)
    kinds = defaultdict(list)
    for check, address, name, both in found:
        if both is None:
            print("no such example:", address, "|", name)
            continue
        same = set(both["new"]) == set(both["old"])
        counts[check]["same" if same else "different"] += 1
        counts[check]["reported" if both["new"] else "silent"] += 1
        if not same:
            kinds[check, _kind(both, address)].append((address, name))
        if args.all or not same:
            print("same" if same else "DIFFERENT", check, "|", address, "|", name)
            for side, what in both.items():
                print(f"     {side}: {what}")
    for check, count in counts.items():
        print(check, dict(count))
    for (check, kind), those in kinds.items():
        print(f"{len(those)} times {check}: {kind}, first {those[0]}")
    total = sum(counts.values(), Counter())
    print(sum(b is not None for *_, b in found), "examples", dict(total))


if __name__ == "__main__":
    main()
