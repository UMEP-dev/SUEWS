#!/usr/bin/env python3
"""Check where each test file runs, and that parametrised tests stay cheap.

CI picks tests by axis marker (``tooling``, ``unit``, ``native``, ``physics``),
so a test without one runs in no lane and nobody is told. The collection hook in
``test/conftest.py`` refuses such a tree whenever pytest collects all of it. This
lint reads the sources instead: a pull request hears about it within seconds,
before anything is built.

1. Each test file names one axis in its module-level ``pytestmark`` and lies in
   ``test/<axis>/``, or in ``test/e2e/`` if it is marked ``e2e`` as well. Files
   in ``test/native/umep/`` get their markers from the conftest there.
2. A parametrised test does not start a simulation itself, because every case may
   run one; it takes the output from a shared fixture.
   ``parametrised_simulation_baseline.json`` names the tests that do so anyway, no
   others, and should only grow for a stated reason.

Usage: ``python scripts/lint/check_test_markers.py [REPO_ROOT]``. Exits 1 when a
file breaks either rule.
"""

from __future__ import annotations

import ast
from collections.abc import Iterator
import json
from pathlib import Path
import sys

AXIS_MARKERS: frozenset[str] = frozenset({"tooling", "unit", "native", "physics"})
RETIRED_AXIS_MARKERS: frozenset[str] = frozenset({"api"})
AUTO_APPLIED_DIRS: tuple[str, ...] = ("test/native/umep/",)
BASELINE = "scripts/lint/parametrised_simulation_baseline.json"

_FUNCTIONS = (ast.FunctionDef, ast.AsyncFunctionDef)


def markers(node: ast.AST) -> set[str]:
    """Return every ``X`` written as ``pytest.mark.X`` or ``mark.X`` in ``node``."""
    return {
        child.attr
        for child in ast.walk(node)
        if isinstance(child, ast.Attribute)
        and getattr(child.value, "attr", getattr(child.value, "id", None)) == "mark"
    }


def axis_error(path: str, tree: ast.Module) -> str | None:
    """Say what is wrong with the axis marker of the test file ``path``, if anything."""
    if path.startswith(AUTO_APPLIED_DIRS):
        return None
    declared: set[str] = set()
    for statement in tree.body:
        if isinstance(statement, (ast.Assign, ast.AnnAssign)):
            targets = getattr(statement, "targets", None) or [statement.target]
            if any(getattr(target, "id", None) == "pytestmark" for target in targets):
                declared |= markers(statement)
    axes = sorted(declared & AXIS_MARKERS)
    if len(axes) != 1:
        return (
            f"names {' and '.join(axes) or 'no axis'} in its module-level pytestmark; "
            f"it needs exactly one of {', '.join(sorted(AXIS_MARKERS))}"
        )
    others = sorted((markers(tree) & (AXIS_MARKERS | RETIRED_AXIS_MARKERS)) - set(axes))
    if others:
        return f"is marked {axes[0]} but also uses {', '.join(others)}"
    marker = "e2e" if "e2e" in declared else axes[0]
    if not path.startswith(f"test/{marker}/"):
        return f"is marked {marker}, so it belongs in test/{marker}/"
    return None


def _starts_simulation(call: ast.Call) -> bool:
    """Whether ``call`` is ``from_sample_data()`` or ``.run()`` on a simulation."""
    if not isinstance(call.func, ast.Attribute):
        return False
    if call.func.attr != "run":
        return call.func.attr == "from_sample_data"
    receiver = ast.walk(call.func.value)
    return any(
        "sim" in str(getattr(n, "id", getattr(n, "attr", ""))).lower() for n in receiver
    )


def _calls(node: ast.AST) -> Iterator[ast.Call]:
    return (child for child in ast.walk(node) if isinstance(child, ast.Call))


def parametrised_simulations(path: str, tree: ast.Module) -> Iterator[str]:
    """Yield the parametrised tests that start a simulation themselves.

    A module-level function that the test calls counts as the test itself, also
    when a fixture hands it over, or when it keeps its output for the next call:
    the cases may ask for different runs. A fixture that hands over the output
    does not count, because pytest can share the output between cases.
    """
    helpers = {
        node.name
        for node in tree.body
        if isinstance(node, _FUNCTIONS) and any(map(_starts_simulation, _calls(node)))
    }

    def visit(body: list[ast.stmt], prefix: str, parametrised: bool) -> Iterator[str]:
        for node in body:
            if not isinstance(node, (*_FUNCTIONS, ast.ClassDef)):
                continue
            marked = parametrised or any(
                "parametrize" in markers(decorator) for decorator in node.decorator_list
            )
            if isinstance(node, ast.ClassDef):
                yield from visit(node.body, f"{prefix}{node.name}.", marked)
            elif (
                marked
                and node.name.startswith("test")
                and any(
                    _starts_simulation(call)
                    or getattr(call.func, "id", None) in helpers
                    for call in _calls(node)
                )
            ):
                yield f"{prefix}{node.name}"

    return visit(tree.body, f"{path}::", False)


def main(argv: list[str]) -> int:
    """Check every test file below ``test/`` and print what to change."""
    repo_root = Path(argv[1]) if len(argv) > 1 else Path(__file__).resolve().parents[2]
    test_root = repo_root / "test"
    known = set(json.loads((repo_root / BASELINE).read_text(encoding="utf-8")))
    found: set[str] = set()
    files = sorted({*test_root.rglob("test_*.py"), *test_root.rglob("*_test.py")})
    problems = [] if files else [f"there are no test files below {test_root}"]
    for file in files:
        path = file.relative_to(repo_root).as_posix()
        tree = ast.parse(file.read_text(encoding="utf-8"), filename=path)
        if error := axis_error(path, tree):
            problems.append(f"{path} {error}")
        found.update(parametrised_simulations(path, tree))
    problems += [
        f"{name} starts a simulation itself, so every case may run one; take the "
        f"output from a shared fixture, or add the test to {BASELINE} and say why "
        "in the PR"
        for name in sorted(found - known)
    ]
    problems += [
        f"{name} starts no simulation itself; remove it from {BASELINE}"
        for name in sorted(known - found)
    ]
    for problem in problems:
        print(f"[X] {problem}")
    if not problems:
        print(f"[OK] {len(files)} test files name one axis and lie in its directory")
    return 1 if problems else 0


if __name__ == "__main__":
    sys.exit(main(sys.argv))
