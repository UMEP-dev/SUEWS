"""Ratchet the reviewed model-validator and engine-call inventory.

Contract
--------
This guard is a ledger, not a sandbox. It makes three claims and no others.

Scope is by file location: the Python files directly in
src/supy/data_model/core/. A Python file in a subdirectory is an input error.

1. Registered validators. The set of model validators registered on
   pydantic.BaseModel subclasses whose module is one of those files, read at
   runtime from __pydantic_decorators__.model_validators after importing
   them, equals the non-engine keys of the baseline
   (test/unit/test_model_validator_runtime_inventory.py).
2. Canonical spelling. The set of methods carrying a decorator named
   model_validator in classes at module or class level of those files, read
   from the AST without importing supy, equals the same keys (this script).
   Claims 1 and 2 share one baseline, so a validator registered by any other
   spelling fails one of them and cannot be classified.
3. Engine boundaries, lexically. The direct call targets (other than PLUMBING)
   and the raise statements written in the bodies of
   SUEWSConfig.validate_for_engine and SUEWSConfig._validate_engine_contracts
   equal the engine:* keys of the baseline (this script).

Also checked: every key carries a status from the fixed vocabulary, and
pending_ceiling equals the number of pending entries.

A finding against this guard is in scope if it shows an ordinary edit under
core/ that adds or removes a registered model validator, or a direct call or
raise in the two boundaries, and passes both checks with no baseline diff; or
a false failure on a legitimate edit.

Procedure, not checked here
---------------------------
A code pull request may only remove keys, move a status away from pending,
and lower the ceiling. Adding a key or raising the ceiling is a separate pull
request approved by a maintainer. Until CI passes a base ref, this is
enforced by reading the baseline diff.

Non-goals
---------
- What a boundary does: conditions, order, arguments, the bodies of the
  helpers it calls, and what its names resolve to. Behavioural tests of
  validate_for_engine own that.
- Whether a "delegates:<rule>" entry is semantically equivalent to its
  catalogue rule.
- Assignment-validation bypasses (_assign_trusted, model_construct,
  model_copy(update=...), object.__setattr__).
- Models created after import, monkeypatching, reflection and any deliberate
  evasion. Those are for code review.

Everyday Makefile checks compare the current inventory with the baseline.
Explicit --base-ref also checks the historical baseline, rejecting a higher
ceiling and any new or returning pending entry.
"""

from __future__ import annotations

import argparse
import ast
import json
import os
from pathlib import Path
import re
import subprocess
import sys

ROOT = Path(__file__).resolve().parents[2]
SOURCE = Path("src/supy/data_model/core")
BASELINE = Path("scripts/lint/model_validator_delegation_baseline.json")
BOUNDARIES = ("validate_for_engine", "_validate_engine_contracts")
# Exact plumbing observed in the two boundary bodies, not a name-prefix filter.
PLUMBING = {
    "isinstance",
    "getattr",
    "hasattr",
    "all",
    "int",
    "set",
    "enumerate",
    "ValueError",
    "_unwrap_value",
    "self._needs_storage_validation",
    "all_critical_issues.extend",
    "'; '.join",
    "'\\n'.join",
}
STATUS = re.compile(
    r"(?:pending|out_of_scope:(?:setter|single_field|orchestration)|delegates:[a-z][a-z0-9_]*)\Z"
)


def _is_validator(decorator: ast.expr) -> bool:
    target = decorator.func if isinstance(decorator, ast.Call) else decorator
    if isinstance(target, ast.Attribute):
        return target.attr == "model_validator"
    return isinstance(target, ast.Name) and target.id == "model_validator"


def _definitions(scope):
    """Follow statement blocks, stopping at each class or function definition."""
    for node in ast.iter_child_nodes(scope):
        if isinstance(node, (ast.ClassDef, ast.FunctionDef, ast.AsyncFunctionDef)):
            yield node
        elif not isinstance(node, ast.expr):
            yield from _definitions(node)


def _validators(scope, prefix="", class_name=""):
    for node in _definitions(scope):
        if isinstance(node, ast.ClassDef):
            yield from _validators(node, f"{prefix}{node.name}.", node.name.lstrip("_"))
        elif prefix and any(map(_is_validator, node.decorator_list)):
            name = node.name
            # Pydantic registers the key Python stores in the class namespace.
            if class_name and name.startswith("__") and not name.endswith("__"):
                name = f"_{class_name}{name}"
            yield prefix + name, node.lineno


def _one(scope, name, kinds):
    matches = [
        node
        for node in _definitions(scope)
        if isinstance(node, kinds) and node.name == name
    ]
    if len(matches) != 1:
        line = matches[1].lineno if matches else getattr(scope, "lineno", 1)
        raise ValueError(
            f"config.py:{line}: expected exactly one {name}, found {len(matches)}"
        )
    if matches[0] not in scope.body:
        raise ValueError(
            f"config.py:{matches[0].lineno}: expected a direct definition of {name}"
        )
    return matches[0]


def _engine_entries(tree: ast.Module):
    owner = _one(tree, "SUEWSConfig", ast.ClassDef)
    for name in BOUNDARIES:
        method = _one(owner, name, (ast.FunctionDef, ast.AsyncFunctionDef))
        if not isinstance(method, ast.FunctionDef) or method.decorator_list:
            raise ValueError(
                f"config.py:{method.lineno}: expected plain synchronous {name}"
            )
        for statement in method.body:
            for node in ast.walk(statement):
                if isinstance(node, ast.Raise):
                    yield f"engine:inline:{name}:{ast.unparse(node)}", node.lineno
                elif isinstance(node, ast.Call):
                    target = ast.unparse(node.func)
                    if target not in PLUMBING:
                        yield f"engine:{target}", node.lineno


def discover(root: Path) -> set[str]:
    """Return the flat source inventory, rejecting ambiguous keys."""
    source = root / SOURCE
    if not source.is_dir():
        raise ValueError(f"missing source directory: {source}")
    if not (source / "config.py").is_file():
        raise ValueError("config.py:1: missing boundary source")
    found = {}

    def record(key, location):
        if key in found:
            raise ValueError(f"{location}: duplicate {key}, first at {found[key]}")
        found[key] = location

    for path in sorted(source.rglob("*.py")):
        if path.parent != source:
            raise ValueError(f"{path}:1: nested core Python file")
        tree = ast.parse(path.read_text(encoding="utf-8"), filename=str(path))
        if path.name == "config.py":
            for key, line in _engine_entries(tree):
                record(key, f"{path.name}:{line}")
        for name, line in _validators(tree):
            record(f"{path.name}:{name}", f"{path.name}:{line}")
    return set(found)


def _unique_object(pairs: list[tuple[str, object]]) -> dict:
    result = {}
    for key, value in pairs:
        if key in result:
            raise ValueError(f"duplicate JSON key: {key}")
        result[key] = value
    return result


def parse_baseline(text: str) -> dict:
    """Load and validate classifications and the exact pending ceiling."""
    data = json.loads(text, object_pairs_hook=_unique_object)
    if not isinstance(data, dict) or not isinstance(data.get("entries"), dict):
        raise ValueError("baseline requires an entries mapping")
    ceiling = data.get("pending_ceiling")
    if type(ceiling) is not int or ceiling < 0:
        raise ValueError("pending_ceiling must be a non-negative integer")
    for key, entry in data["entries"].items():
        status = entry.get("status") if isinstance(entry, dict) else None
        if not isinstance(status, str) or not STATUS.fullmatch(status):
            raise ValueError(f"{key}: invalid status {status!r}")
    return data


def compare(actual: set[str], data: dict, previous: dict | None = None) -> list[str]:
    """Report inventory drift, stale ceilings and historical regressions."""
    entries = data["entries"]
    errors = [
        f"unclassified: {key}; add a reviewed baseline classification"
        for key in sorted(actual - entries.keys())
    ]
    errors += [
        f"stale baseline: {key}; remove the retired entry"
        for key in sorted(entries.keys() - actual)
    ]
    pending = sum(e["status"] == "pending" for e in entries.values())
    ceiling = data["pending_ceiling"]
    if pending > ceiling:
        errors.append(
            f"pending count {pending} exceeds ceiling {ceiling}; delegate the new debt"
        )
    elif pending < ceiling:
        errors.append(
            f"lower pending_ceiling from {ceiling} to {pending} in the baseline"
        )
    if previous is not None:
        if ceiling > previous["pending_ceiling"]:
            errors.append(
                f"pending_ceiling increased from {previous['pending_ceiling']} to {ceiling}"
            )
        for key, entry in entries.items():
            old = previous["entries"].get(key)
            if entry["status"] == "pending" and (
                old is None or old["status"] != "pending"
            ):
                errors.append(
                    f"{key}: new or regressed pending entry; delegate it instead"
                )
    return errors


def _git(root: Path, *args: str) -> str:
    """Read Git metadata without importing the inspected package."""
    return subprocess.run(
        ["git", "-C", str(root), *args],
        env={k: v for k, v in os.environ.items() if not k.startswith("GIT_")},
        check=True,
        capture_output=True,
        text=True,
        encoding="utf-8",
    ).stdout


def _base_baseline(root: Path, ref: str) -> dict | None:
    if not ref.strip():
        raise ValueError("--base-ref must not be blank")
    try:
        top = _git(root, "rev-parse", "--show-toplevel").removesuffix("\n")
    except subprocess.CalledProcessError as exc:
        raise ValueError(f"cannot determine Git repository root for {root}") from exc
    if not top or Path(top).resolve() != root.resolve():
        raise ValueError(f"expected Git repository root {root}, found {top}")
    # Resolve first: a bad/shallow ref must not masquerade as initial rollout.
    try:
        commit = _git(
            root, "rev-parse", "--verify", "--end-of-options", f"{ref}^{{commit}}"
        ).strip()
    except subprocess.CalledProcessError as exc:
        raise ValueError(f"invalid --base-ref {ref!r}") from exc
    if not _git(root, "ls-tree", commit, "--", BASELINE.as_posix()).strip():
        return None
    return parse_baseline(_git(root, "show", f"{commit}:{BASELINE.as_posix()}", "--"))


def main(argv: list[str] | None = None) -> int:
    """Check the inventory; return 1 for drift and 2 for malformed inputs."""
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--repo-root", type=Path, default=ROOT)
    parser.add_argument(
        "--base-ref", help="Git revision whose baseline may only improve (CI base SHA)"
    )
    args = parser.parse_args(argv)
    try:
        data = parse_baseline((args.repo_root / BASELINE).read_text(encoding="utf-8"))
        previous = (
            _base_baseline(args.repo_root, args.base_ref)
            if args.base_ref is not None
            else None
        )
        actual = discover(args.repo_root)
        errors = compare(actual, data, previous)
    except (
        OSError,
        UnicodeError,
        ValueError,
        SyntaxError,
        subprocess.CalledProcessError,
    ) as exc:
        print(f"[X] delegation guard input error: {exc}", file=sys.stderr)
        return 2
    if errors:
        print(
            "[X] model validator delegation drift:\n  " + "\n  ".join(errors),
            file=sys.stderr,
        )
        return 1
    delegated = sum(
        e["status"].startswith("delegates:") for e in data["entries"].values()
    )
    pending = data["pending_ceiling"]
    print(
        f"[OK] {len(actual)} delegation entries; {pending} pending; {delegated} delegated; {len(actual) - pending - delegated} out of scope"
    )
    return 0


if __name__ == "__main__":
    sys.exit(main())
