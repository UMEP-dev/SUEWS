"""Put the plain relations of the activation graph before an SMT solver.

A relation is plain if it compares values that the configuration (or a saved state)
holds, with no calculation in between. Everything is taken from the compiled graph;
no rule is written here a second time. The three answers of the judge (off, held,
holds or fails) are followed in its own order of judging, so that a value which one
relation refuses is unknown to those that come later.

Needs ``z3-solver``, which is not a dependency of the package.
"""

from __future__ import annotations

from dataclasses import dataclass
from fractions import Fraction
import sys
from typing import Any, Literal, get_args, get_origin

import z3

from supy.data_model.core.constraints import _declared_bounds
from supy.data_model.core.physics_written import WRITTEN_FORMS, readable_forms
from supy.data_model.validation.expectations import BoundExpectation
from supy.data_model.validation.read_conditions import (
    ActivationGraph,
    Atom,
    Condition,
    _arms,
    _leaf_kind,
)
from supy.data_model.validation.source_values import REFUSED, read_source

LARGEST = Fraction(sys.float_info.max)
AREA = "sites.*.properties.land_cover@area_total"


def real(value: float) -> z3.ArithRef:
    """Return *value* exactly, as the double that Python holds."""
    f = Fraction(value)
    return z3.Q(f.numerator, f.denominator)


def is_plain(graph: ActivationGraph, address: str) -> bool:
    """Return whether *address* is a field, or the start value of one."""
    return "@" not in address or start_of(graph, address) is not None


def start_of(graph: ActivationGraph, address: str) -> str | None:
    """Return the field that ``...@start`` takes in a fresh run."""
    use = graph.uses[address]
    if use.declared.select == "given":
        address = next(r.address for r in use.reads if r.argument == "given")
    elif use.declared.select == "continued":
        address = next(r.address for r in use.reads if r.argument == "fresh")
    else:
        return None
    return start_of(graph, address) if "@" in address else address


def is_flag(path: str) -> bool:
    """Return whether the block around a number takes 0 and 1 only.

    Such a check is code and declares nothing; the model is asked instead.
    """
    if ".daywat." not in path:
        return False
    refused = [read_source(path, v) is REFUSED for v in (0.0, 1.0, 0.5, 2.0, -1.0)]
    if refused != [False, False, True, True, True]:
        raise NotImplementedError(f"{path} is no flag any more")
    return True


@dataclass(frozen=True)
class Encoded:
    """What one relation gives, as formulas."""

    node: BoundExpectation
    applies: z3.BoolRef
    fails: z3.BoolRef
    held: z3.BoolRef
    met: z3.BoolRef


class Encoder:
    """The plain relations of *graph* as formulas over one place of each list."""

    def __init__(self, graph: ActivationGraph):
        self.graph = graph
        self.vars: dict[str, z3.ExprRef] = {}
        self.saved: dict[str, z3.ExprRef] = {}
        self.given: dict[str, z3.BoolRef] = {}
        self.options: dict[str, list[Any]] = {}
        self.domain: list[z3.BoolRef] = []
        self.continued = z3.Bool("continued")
        self.refused: dict[str, z3.BoolRef] = {}
        self.plain = [
            node
            for node in graph.expectations.values()
            if all(is_plain(graph, a) for a in node.reads)
        ]
        self.rules = {node.address: self._encode(node) for node in self.plain}
        self.area = self._area()

    # --- values

    def _limits(self, path: str) -> list[z3.BoolRef]:
        node, x = self.graph.nodes[path], self.vars[path]
        found = [x >= -real(sys.float_info.max), x <= real(sys.float_info.max)]
        for kind, bound in _declared_bounds(node.owner, node.name):
            if bound is not None:
                b = real(bound)
                found.append(
                    {"ge": x >= b, "gt": x > b, "le": x <= b, "lt": x < b}[kind]
                )
        return found

    def var(self, path: str) -> z3.ExprRef:
        """Return the variable of the field, its own type and limits stated once."""
        if path in self.vars:
            return self.vars[path]
        node = self.graph.nodes[path]
        annotation = node.owner.model_fields[node.name].annotation
        kind, enum = _leaf_kind(annotation)
        if kind in {"enum", "bool"}:
            if kind == "bool":
                values: list[Any] = [False, True]
            else:
                values = [m.value for m in enum]
                if node.name in WRITTEN_FORMS:
                    values = [v for v in values if v in readable_forms(node.name)]
            self.options[path] = values
            x = self.vars[path] = z3.Int(path)
            self.domain += [x >= 0, x < len(values)]
            return x
        arms = _arms(annotation)
        x = self.vars[path] = (z3.Real if float in arms else z3.Int)(path)
        choices = [
            v for arm in arms if get_origin(arm) is Literal for v in get_args(arm)
        ]
        if choices:
            self.domain.append(z3.Or([x == v for v in choices]))
        elif is_flag(path):
            self.domain.append(z3.Or(x == 0, x == 1))
        self.domain += self._limits(path)
        return x

    def is_given(self, path: str) -> z3.BoolRef:
        """Return the variable that says whether a field that may be empty is given."""
        return self.given.setdefault(path, z3.Bool(f"given {path}"))

    def value(self, address: str) -> z3.ExprRef:
        """Return the number at *address*; an option such as a time zone has one."""
        if "@" not in address:
            x = self.var(address)
            if address in self.options:
                *codes, last = map(real, self.options[address])
                number = last
                for i, code in enumerate(codes):
                    number = z3.If(x == i, code, number)
                return number
            return x
        field = start_of(self.graph, address)
        if self.graph.uses[address].declared.select != "continued":
            return self.var(field)
        if address not in self.saved:
            s = self.saved[address] = z3.Real(address.replace("@start", "@saved"))
            big = real(sys.float_info.max)
            self.domain += [s >= -big, s <= big]
        return z3.If(self.continued, self.saved[address], self.var(field))

    def _is_refused(self, address: str) -> z3.BoolRef:
        own = self.refused.get(address, z3.BoolVal(False))
        if "@" not in address:
            return own
        field = self.refused.get(start_of(self.graph, address), z3.BoolVal(False))
        if self.graph.uses[address].declared.select == "continued":
            field = z3.And(z3.Not(self.continued), field)
        return z3.Or(own, field)

    # --- conditions

    def atom(self, atom: Atom) -> z3.BoolRef:
        if atom.op in {"in", "not_in"}:
            (path,) = atom.paths
            x = self.var(path)
            if atom.domain is not None:
                codes = [
                    i for i, v in enumerate(self.options[path]) if v in atom.operand
                ]
            else:
                codes = [real(v) for v in atom.operand]
            inside = z3.Or([x == c for c in codes])
            return inside if atom.op == "in" else z3.Not(inside)
        first, *others = (
            z3.ToReal(v) if z3.is_int(v) else v for v in map(self.var, atom.paths)
        )
        total = sum(others, first)
        bound = real(atom.operand)
        return total > bound if atom.op == "gt" else total < bound

    def condition(
        self, condition: Condition, *, known: bool = False
    ) -> tuple[z3.BoolRef, z3.BoolRef]:
        """Return when *condition* surely holds and when it surely does not.

        With *known* every value it reads can be used.
        """
        sure, ruled_out = [], []
        for way in condition:
            tests = []
            for atom in way:
                usable = z3.And(
                    [z3.BoolVal(True)]
                    if known
                    else [z3.Not(self._is_refused(p)) for p in atom.paths]
                )
                tests.append((usable, self.atom(atom)))
            sure.append(z3.And([z3.And(k, t) for k, t in tests]))
            ruled_out.append(z3.Or([z3.And(k, z3.Not(t)) for k, t in tests]))
        return z3.Or(sure), z3.And(ruled_out)

    def when(self, condition: Condition) -> z3.BoolRef:
        """Return *condition* over values that can all be used."""
        return self.condition(condition, known=True)[0]

    # --- relations

    def _relation(self, node: BoundExpectation) -> z3.BoolRef:
        op, tolerance = node.declared.op, real(node.declared.tolerance)
        v = self.value(node.judged)
        limits = [self.value(a) if isinstance(a, str) else real(a) for a in node.limits]
        if op == "within":
            return z3.And(limits[0] <= v, v <= limits[1])
        (b,) = limits
        if op == "multiple of":
            if not (z3.is_int(v) and z3.is_int(b)):
                raise NotImplementedError(node.address)
            return z3.And(b != 0, v % b == 0)
        near = z3.And(v - b <= tolerance, b - v <= tolerance)
        if node.declared.tolerance == 0:
            near = z3.BoolVal(False)
        exact = {
            "<": v < b, "<=": v <= b, ">": v > b, ">=": v >= b, "=": v == b,
            "!=": v != b,
        }[op]  # fmt: skip
        return z3.Or(exact, near)

    def _encode(self, node: BoundExpectation) -> Encoded:
        sure, ruled_out = self.condition(node.condition)
        op = node.declared.op
        off, unknown = ruled_out, z3.And(z3.Not(sure), z3.Not(ruled_out))
        if op in {"given", "given with"}:
            there = [self.is_given(a) for a in node.reads]
            met = there[0] if op == "given" else there[0] == there[1]
        elif node.met_by is not None:
            met, unmet = self.condition(node.met_by)
            unknown = z3.Or(unknown, z3.And(z3.Not(met), z3.Not(unmet)))
            block = self.graph.nodes[node.judged].parent
            if any(block in other.reads for other in self.plain):
                off = z3.Or(off, z3.Not(self.is_given(block)))
        else:
            met = self._relation(node)
            unknown = z3.Or(unknown, *(self._is_refused(a) for a in node.reads))
            if f"{node.judged}@start" in self.graph.uses:
                off = z3.Or(off, self.continued)
        held = z3.And(z3.Not(off), unknown)
        applies = z3.And(z3.Not(off), z3.Not(unknown))
        fails = z3.And(applies, z3.Not(met))
        if node.refuses:
            for address in node.refused:
                before = self.refused.get(address, z3.BoolVal(False))
                self.refused[address] = z3.Or(before, fails)
        return Encoded(node, applies, fails, held, met)

    def _area(self) -> z3.BoolRef:
        """Return that the area fractions add up as the graph wants it.

        The one calculation taken along: without it no land cover is a real one.
        """
        for node in self.graph.expectations.values():
            if node.judged == AREA and not node.declared.warns:
                total = z3.Sum([
                    self.var(r.address) for r in self.graph.uses[AREA].reads
                ])
                low, high = map(real, node.limits)
                return z3.And(low <= total, total <= high)
        raise LookupError(AREA)

    def premises(self) -> list[z3.BoolRef]:
        """Return what every configuration looked at satisfies."""
        return [*self.domain, self.area]
