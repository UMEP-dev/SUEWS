"""Hold the examples of the solver against the judge that a configuration meets.

Each example is written into the packaged sample as a document and judged by
``expectations.judge``. That shows that the formulas say what the code does, and that
an example is one in double precision too.
"""

from __future__ import annotations

from collections import Counter
from collections.abc import Mapping
import copy
from functools import lru_cache
from importlib.resources import files
from multiprocessing import get_context
from typing import Any
import warnings

from encode import start_of
import yaml
import z3

from supy.data_model.core.physics_families import flatten_physics_in_config
from supy.data_model.validation.expectations import _UsableValues, judge
from supy.data_model.validation.field_verdicts import judge_fields

#: A layer of an envelope, for a facet that an example wants to be there.
LAYER = {
    "thickness": 0.1,
    "conductivity": 1.0,
    "density": 1000.0,
    "specific_heat_capacity": 1000.0,
}
SURFACES = ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water")


@lru_cache(maxsize=1)
def sample_document() -> Any:
    path = files("supy") / "sample_data" / "sample_config.yml"
    return flatten_physics_in_config(yaml.safe_load(path.read_text(encoding="utf-8")))


def _put(document: Any, path: str, value: Any) -> bool:
    """Write *value* at *path*, in every entry of each list; None leaves it empty."""
    *way, name = path.split(".")
    here = document
    for i, (step, after) in enumerate(zip(way, [*way, name][1:], strict=True)):
        if step == "*":
            if not here:
                return False
            rest = ".".join([*way[i + 1 :], name])
            return all([_put(entry, rest, value) for entry in here])
        else:
            if here.get(step) is None:
                here[step] = [{}] if after == "*" else {}
            here = here[step]
    here[name] = copy.deepcopy(value)
    return True


def _number(value: z3.ExprRef) -> float | int:
    if z3.is_int_value(value):
        return value.as_long()
    if z3.is_algebraic_value(value):
        value = value.approx(30)
    return float(value.as_fraction())


def written(prover: Any, model: Any) -> tuple[Any, Any]:
    """Return the document of an example, and the saved state it continues from."""
    e, document = prover.e, copy.deepcopy(sample_document())
    empty = {path for path, given in e.given.items() if z3.is_false(model.eval(given))}
    for path in empty:
        _put(document, path, None)
    for path, given in e.given.items():
        if z3.is_true(model.eval(given)) and ".envelope." in path:
            _put(document, path, [dict(LAYER)])
    for path, x in e.vars.items():
        if model[x] is None and not path.endswith(".sfr"):
            continue
        if any(path == p or path.startswith(f"{p}.") for p in empty):
            continue
        value = _number(model.eval(x, model_completion=True))
        if path in e.options:
            value = e.options[path][value]
        _put(document, path, value)
    if not z3.is_true(model.eval(e.continued, model_completion=True)):
        return document, None
    site = document["sites"][0]
    state = site["initial_states"]
    grid = site.get("gridiv", 1)
    grid = grid.get("value", 1) if isinstance(grid, Mapping) else grid
    saved: dict[str, Any] = {"snowalb": 0.5}
    for surface in SURFACES:
        saved[surface] = {
            name: entry.get("value") if isinstance(entry, Mapping) else entry
            for name, entry in state[surface].items()
            if name in {"soilstore", "snowfrac", "snowpack", "snowwater", "snowdens",
                        "icefrac", "lai_id", "alb_id", "porosity_id"}
        }  # fmt: skip
    for address, x in e.saved.items():
        *_, surface, name = start_of(e.graph, address).split(".")
        saved[surface][name] = _number(model.eval(x, model_completion=True))
    return document, {int(grid): saved}


def _expected(rule: Any, model: Any) -> str:
    for state in ("fails", "held", "applies"):
        if z3.is_true(model.eval(getattr(rule, state), model_completion=True)):
            return "holds" if state == "applies" else state
    return "off"


_graph: Any = None


def _judged(
    case: tuple[Any, Any, str, str],
) -> tuple[dict[str, tuple[str, str, Any]], list[str]]:
    """Return the state of each relation at the first entry, and what is missing."""
    document, saved, address, goal = case
    warnings.simplefilter("ignore")
    if goal == "gap":
        _put(document, address, None)
    states = {}
    for v in judge(document, saved, graph=_graph).verdicts:
        if "[1]" not in v.path and "[2]" not in v.path:
            states.setdefault(v.expected.address, (v.state, v.path, v.held_by))
    missing: list[str] = []
    if goal == "gap":
        for v in judge_fields(_UsableValues(document, saved, graph=_graph)):
            missing += (v.path, *v.fields)
    return states, missing


def replay(prover: Any, report: Any) -> Counter:
    """Judge every example; print those where the judge disagrees with the solver."""
    global _graph  # ruff: ignore[global-statement]
    _graph = prover.graph
    cases = [
        (*written(prover, model), address, goal)
        for address, goal, model in report.examples
    ]
    with get_context("fork").Pool() as pool:
        judged = pool.map(_judged, cases, chunksize=4)
    counts: Counter = Counter()
    for (address, goal, model), (states, missing) in zip(
        report.examples, judged, strict=True
    ):
        if goal == "gap":
            path = address.replace(".*", "[0]")
            named = path in missing or any(
                state == "fails" and at == path for state, at, _ in states.values()
            )
            counts["gap", "reported" if named else "silent"] += 1
            print("  left empty:", path, "reported" if named else "silent")
            continue
        rules = prover.rules if goal == "clean" else {address: prover.rules[address]}
        for name, rule in rules.items():
            wanted = _expected(rule, model)
            got, _, by = states.get(name, ("no place", "", ()))
            counts[goal, wanted, got] += 1
            if got != wanted:
                print(f"  {goal} {name}: solver {wanted}, judge {got} {by}")
    print("replayed:", dict(counts))
    return counts
