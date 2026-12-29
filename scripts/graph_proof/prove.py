"""Prove, for all values, what the plain relations of the graph promise together.

    python scripts/graph_proof/prove.py            # the four questions
    python scripts/graph_proof/prove.py --replay   # and hold each example against judge()

1. Clash: can every relation apply and hold with nothing else wrong, and can every
   choice of options and land cover be completed to a configuration without a finding?
2. Dead: can every relation fail, and can it fail alone?
3. Reach: does a relation apply only where the run reads what it compares?
4. Gaps: is every field that the run needs reported when it is not there?

"No" comes from the solver as unsatisfiable, so it covers every value within the
premises (``Encoder``). "Yes" comes with an example, which ``--replay`` puts through
the judge itself.
"""

from __future__ import annotations

import argparse
from dataclasses import dataclass, field
import time
from typing import Any

from encode import Encoder, real
import z3

from supy.data_model.core.physics_written import WRITTEN_FORMS
from supy.data_model.validation.field_verdicts import _takes_null
from supy.data_model.validation.read_conditions import (
    ALWAYS,
    NEVER,
    ActivationGraph,
    _positions,
    compile_activation_graph,
)


@dataclass
class Report:
    """The answers, each list empty where all is well."""

    impossible: list[str] = field(default_factory=list)  # applies, never all right
    clashes: list[tuple[str, list[str]]] = field(default_factory=list)
    completed: int = 0
    dead: list[tuple[str, str]] = field(default_factory=list)
    never_alone: list[tuple[str, list[str]]] = field(default_factory=list)
    vanished: list[str] = field(
        default_factory=list
    )  # stated, but nowhere in the graph
    unread: list[tuple[str, str]] = field(default_factory=list)
    gaps: list[tuple[str, str]] = field(default_factory=list)
    pairs: list[tuple[str, list[str]]] = field(default_factory=list)
    examples: list[tuple[str, str, Any]] = field(default_factory=list)
    unknown: list[str] = field(default_factory=list)
    seconds: dict[str, float] = field(default_factory=dict)

    @property
    def faults(self) -> set[str]:
        """Every fault as one line, to compare two reports."""
        return {
            *(f"impossible: {r}" for r in self.impossible),
            *(f"clash: {' + '.join(rules)}" for _, rules in self.clashes),
            *(f"dead ({why}): {r}" for r, why in self.dead),
            *(f"in no place of the graph: {r}" for r in self.vanished),
            *(f"never alone: {r} with {', '.join(o)}" for r, o in self.never_alone),
            *(f"not read: {f} in {r}" for r, f in self.unread),
            *(f"gap: {f} ({why})" for f, why in self.gaps),
            *(f"no answer: {q}" for q in self.unknown),
        }


class Prover:
    def __init__(self, graph: ActivationGraph, sample: Any = None):
        """Take *sample* to keep examples close to it where a calculation looks too."""
        self.graph = graph
        self.e = Encoder(graph)
        self.rules = self.e.rules
        self.report = Report()
        self.errors = {a: r for a, r in self.rules.items() if not r.node.declared.warns}
        self.near = self._near(sample) if sample else []

    def _near(self, sample: Any) -> list[z3.BoolRef]:
        """Return the sample values that relations left out here may refuse."""
        found = []
        for node in self.graph.expectations.values():
            for path in node.refused if node.address not in self.rules else ():
                if path not in self.e.vars or path in self.e.options:
                    continue
                here = sample
                for step in path.split("."):
                    here = here[0] if step == "*" else (here or {}).get(step)
                here = here.get("value") if isinstance(here, dict) else here
                if isinstance(here, (int, float)):
                    found.append(self.e.vars[path] == real(here))
        return found

    def _solver(self) -> z3.Solver:
        solver = z3.Solver()
        solver.set(timeout=60_000)
        solver.add(self.e.premises())
        return solver

    def _ask(self, solver: z3.Solver, what: str, *extra: z3.BoolRef) -> Any:
        """Return a model, or None if there is none. No answer is noted, never lost."""
        if self.near and solver.check(*extra, *self.near) == z3.sat:
            return solver.model()
        answer = solver.check(*extra)
        if answer == z3.unknown:
            self.report.unknown.append(what)
            return None
        return solver.model() if answer == z3.sat else None

    def run(self) -> Report:
        for name in ("clash", "complete", "dead", "reach", "gaps"):
            start = time.perf_counter()
            getattr(self, name)()
            self.report.seconds[name] = time.perf_counter() - start
        return self.report

    # --- 1. clash

    def clash(self) -> None:
        """Let each relation apply and hold while no relation is broken or open."""
        solver = self._solver()
        solver.add([z3.Not(r.fails) for r in self.errors.values()])
        solver.add([z3.Not(r.held) for r in self.rules.values()])
        for address, rule in self.rules.items():
            model = self._ask(solver, f"clash {address}", rule.applies, rule.met)
            if model is None:
                self.report.impossible.append(address)
            else:
                self.report.examples.append((address, "holds", model))

    def outer(self) -> list[z3.ExprRef]:
        """Return what a user chooses first: options, land cover, fresh or continued."""
        return [
            self.e.continued,
            *(
                x
                for path, x in self.e.vars.items()
                if path in self.e.options or path.endswith(".sfr")
            ),
        ]

    def complete(self) -> None:
        """Prove: for all options and land covers the other values can be chosen well.

        Every example of such values settles all choices that it suits. The solver
        looks for a choice that none of the examples so far suits, until there is none.
        Relations between the choices themselves (an option that needs another) are
        the premise. Warnings count as findings too.
        """
        outer = self.outer()
        chosen = {str(x) for x in outer}
        formula = {a: z3.Not(z3.Or(r.fails, r.held)) for a, r in self.rules.items()}
        fixed = {a for a, f in formula.items() if _names(f) <= chosen}
        choices, values = self._solver(), self._solver()
        choices.add([formula[a] for a in fixed])
        rest = {a: f for a, f in formula.items() if a not in fixed}
        flags = {a: z3.Bool(f"rule {a}") for a in rest}
        values.add([z3.Implies(flags[a], f) for a, f in rest.items()])
        values.set("core.minimize", True)
        whole = z3.And([*self.e.domain, *rest.values()])
        inner = [x for x in _variables(whole) if str(x) not in chosen]
        while (choice := self._ask(choices, "complete")) is not None:
            here = [x == choice.eval(x, model_completion=True) for x in outer]
            answer = values.check(*here, *flags.values(), *self.near)
            if answer != z3.sat or not self.near:
                answer = values.check(*here, *flags.values())
            if answer == z3.sat:
                model = values.model()
                suits = z3.simplify(
                    z3.substitute(
                        whole,
                        [(x, model.eval(x, model_completion=True)) for x in inner],
                    )
                )
                choices.add(z3.Not(suits))
                self.report.completed += 1
                self.report.examples.append(("", "clean", model))
                continue
            if answer == z3.unknown:
                self.report.unknown.append("complete")
                return
            core = {str(c) for c in values.unsat_core()}
            rules = sorted(a for a, f in flags.items() if str(f) in core)
            where = ", ".join(sorted(c for c in core if not c.startswith("rule ")))
            self.report.clashes.append((where, rules))
            choices.add(z3.Or([z3.Not(h) for h in here if str(h) in core]))
            if len(self.report.clashes) >= 20:
                return

    def option_pairs(self) -> None:
        """List the options, alone or in pairs, that no sound configuration has."""
        solver = self._solver()
        flags = {a: z3.Bool(f"rule {a}") for a in self.errors}
        solver.add([
            z3.Implies(f, z3.Not(self.rules[a].fails)) for a, f in flags.items()
        ])
        solver.set("core.minimize", True)
        named = [
            (f"{path.rsplit('.', 1)[-1]}={_name(path, code)}", self.e.vars[path] == i)
            for path, codes in self.e.options.items()
            if path.startswith("model.physics")
            for i, code in enumerate(codes)
        ]

        def refused(*tests: z3.BoolRef) -> list[str] | None:
            answer = solver.check(*tests, *flags.values())
            if answer == z3.unknown:
                self.report.unknown.append(f"pair {tests}")
            if answer != z3.unsat:
                return None
            core = {str(c) for c in solver.unsat_core()}
            return [a for a, f in flags.items() if str(f) in core]

        alone = {}
        for name, test in named:
            if (rules := refused(test)) is not None:
                alone[name] = rules
        self.report.pairs += alone.items()
        open_ = [(n, t) for n, t in named if n not in alone]
        for i, (name, test) in enumerate(open_):
            for other, second in open_[i + 1 :]:
                if name.split("=")[0] == other.split("=")[0]:
                    continue
                if (rules := refused(test, second)) is not None:
                    self.report.pairs.append((f"{name} + {other}", rules))

    # --- 2. dead

    def dead(self) -> None:
        """Let each relation fail, and fail without any other error.

        The compiler leaves out a relation whose options exclude each other. That is
        meant for a place such as the soil below open water, not for every place.
        """
        bound = {id(node.declared) for node in self.graph.expectations.values()}
        self.report.vanished += [
            text for stated, text in stated_in(self.graph) if id(stated) not in bound
        ]
        solver = self._solver()
        for address, rule in self.rules.items():
            model = self._ask(solver, f"dead {address}", rule.fails)
            if model is None:
                self.report.dead.append((address, self._why_dead(address)))
                continue
            others = [r.fails for a, r in self.errors.items() if a != address]
            alone = self._ask(
                solver, f"alone {address}", rule.fails, z3.Not(z3.Or(others))
            )
            if alone is None:
                with_ = [
                    a
                    for a, r in self.errors.items()
                    if a != address
                    and solver.check(rule.fails, z3.Not(r.fails)) == z3.unsat
                ]
                self.report.never_alone.append((address, with_))
            self.report.examples.append((address, "fails", alone or model))

    def _why_dead(self, address: str) -> str:
        node = self.rules[address].node
        solver = self._solver()
        when = self.e.when(node.condition)
        if solver.check(when) == z3.unsat:
            return "never applies"
        if node.met_by is not None or node.declared.op in {"given", "given with"}:
            return "other relations"
        if solver.check(when, z3.Not(self.e._relation(node))) == z3.unsat:
            return "the limits of its fields say it already"
        return "an earlier relation says it already"

    # --- 3. reach

    def reach(self) -> None:
        """Prove that what a relation compares is read wherever the relation applies."""
        solver = self._solver()
        for address, rule in self.rules.items():
            for read in rule.node.reads:
                path = read.partition("@")[0]
                node = self.graph.nodes[path]
                if node.condition == ALWAYS:
                    continue
                applies = self.e.when(rule.node.condition)
                if node.condition == NEVER:
                    is_read = z3.BoolVal(False)
                else:
                    is_read = self.e.when(node.condition)
                solver.push()
                solver.add(self.e.premises())  # a new field may have come in
                if self._ask(solver, f"reach {address}", applies, z3.Not(is_read)):
                    self.report.unread.append((address, path))
                solver.pop()

    # --- 4. gaps

    def gaps(self) -> None:
        """Find the needed fields that are not reported when they are left empty.

        ``judge_fields`` goes through every value field and reports a needed one
        without a value. It passes over three kinds, which something else has to
        report: fields that a relation wants given, fields with a fallback, and
        fields that a calculation replaces. Those are asked about here.
        """
        graph, e = self.graph, self.e
        relations = [
            node
            for node in graph.expectations.values()
            if node.declared.op in {"given", "given with"}
        ]
        related = {f for node in relations for f in node.reads}
        fallback = {
            a.partition("@")[0] for a in graph.uses if a.endswith("@configured")
        }
        replaced: dict[str, list[Any]] = {}
        for use in graph.uses.values():
            for path in use.replaces:
                replaced.setdefault(path, []).append(use)
        for path in graph.value_fields:
            node = graph.nodes[path]
            if node.presence_condition == NEVER:
                continue
            if path not in related | fallback | set(replaced):
                continue
            needed = e.when(node.presence_condition)
            empty = z3.Not(e.is_given(path))
            if path in related:
                reported = [
                    z3.And(e.when(r.condition), self._not_met(r))
                    for r in relations
                    if path in r.reads
                ]
                self._gap(path, "left to a relation", needed, empty, reported)
            elif path in fallback:
                use = graph.uses[f"{path}@fallback"]
                self._gap(path, "fallback", needed, empty, [self._works(use)])
            for use in replaced.get(path, ()):
                there = e.when(use.condition)
                self._gap(
                    path, f"replaced by {use.address}", needed,
                    z3.And(empty, there), [self._works(use)],
                )  # fmt: skip

    def _not_met(self, node: Any) -> z3.BoolRef:
        there = [self.e.is_given(a) for a in node.reads]
        if node.declared.op == "given":
            return z3.Not(there[0])
        return there[0] != there[1]

    def _works(self, use: Any) -> z3.BoolRef:
        """Return that *use* takes place and the run wants every input it needs."""
        wanted = [self.e.when(use.condition)]
        for read in use.reads:
            if read.argument in use.declared.optional or "@" in read.address:
                continue
            node = self.graph.nodes[read.address]
            asked_for = self.e.when(node.presence_condition)
            if not _takes_null(node.owner, node.name):  # its own type refuses a gap
                asked_for = z3.Or(asked_for, self.e.when(node.condition))
            wanted.append(z3.Implies(self.e.when(read.condition), asked_for))
        return z3.And(wanted)

    def _gap(self, path, why, needed, empty, reported) -> None:
        solver = self._solver()
        model = self._ask(solver, f"gap {path}", needed, empty, z3.Not(z3.Or(reported)))
        if model is not None:
            self.report.gaps.append((path, why))
            self.report.examples.append((path, "gap", model))


def stated_in(graph: ActivationGraph) -> list[tuple[Any, str]]:
    """Return every relation stated on a class of the schema, with a name for it."""
    if "stated" in graph.__dict__:  # as it was when a fault was planted
        return graph.__dict__["stated"]
    classes = {base for _, cls, *_ in _positions(graph.root) for base in cls.__mro__}
    return [
        (e, f"{base.__name__}{e.value} {e.op} {e.than}")
        for base in classes
        for e in vars(base).get("expects", ())
    ]


def _variables(formula: z3.ExprRef) -> list[z3.ExprRef]:
    seen, found, todo = set(), {}, [formula]
    while todo:
        here = todo.pop()
        if here.get_id() in seen:
            continue
        seen.add(here.get_id())
        if z3.is_const(here) and here.decl().kind() == z3.Z3_OP_UNINTERPRETED:
            found[str(here)] = here
        todo += here.children()
    return list(found.values())


def _names(formula: z3.ExprRef) -> set[str]:
    return {str(x) for x in _variables(formula)}


def _name(path: str, code: Any) -> str:
    form = WRITTEN_FORMS.get(path.rsplit(".", 1)[-1], {}).get(code, code)
    return str(form)


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--replay", action="store_true")
    parser.add_argument("--pairs", action="store_true")
    args = parser.parse_args()
    graph = compile_activation_graph()
    total = len(graph.expectations)
    sample = None
    if args.replay:
        from replay import replay, sample_document  # ruff: ignore[import-outside-top-level]

        sample = sample_document()
    start = time.perf_counter()
    prover = Prover(graph, sample)
    report = prover.run()
    if args.pairs:
        prover.option_pairs()
    took = time.perf_counter() - start
    print(
        f"{len(prover.rules)} of {total} relations are plain, "
        f"{len(prover.e.vars)} fields, {took:.1f} s {report.seconds}"
    )
    print(
        f"completed: every choice, by {report.completed} examples"
        if not report.clashes
        else "NOT every choice can be completed"
    )
    for line in sorted(report.faults):
        print(" ", line.replace("sites.*.", ""))
    for pair, rules in report.pairs:
        print(
            "  no sound configuration:",
            pair,
            "<-",
            [r.replace("sites.*.", "") for r in rules],
        )
    if args.replay:
        replay(prover, report)


if __name__ == "__main__":
    main()
