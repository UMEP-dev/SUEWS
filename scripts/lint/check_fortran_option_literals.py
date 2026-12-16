#!/usr/bin/env python3
"""Static ratchet: option selectors in Fortran are not compared with bare integers.

Physics options reach the kernel as integer fields of ``SUEWS_CONFIG``
(``StabilityMethod``, ``NetRadiationMethod``, ...). Their codes have names in
``module_ctrl_const_options`` (``suews_ctrl_const.f95``), mirrored in the Rust
bridge and checked against the Python data model by
``test/tooling/test_option_constants_parity.py`` (gh#2325). A comparison such
as ``IF (StabilityMethod == 3)`` bypasses all of that: the reader has to know
what 3 means, and nothing ties it to the other layers. This lint stops new
ones arriving.

The selectors are every ``INTEGER`` field of ``TYPE SUEWS_CONFIG`` in
``suews_ctrl_type.f95``, read from the source, so a new field is covered as
soon as it is added. In every ``*.f95`` and ``*.f90`` under ``src/suews/src``
(free-form continuations joined, comments and quoted strings stripped) it
counts, per file and per selector:

- a relational comparison (``==``, ``/=``, ``<``, ``<=``, ``>``, ``>=`` or the
  dotted forms) between a selector and an integer literal, on either side; the
  selector may be reached through components (``config%StabilityMethod``);
- each integer literal in a ``CASE`` selector of a ``SELECT CASE`` on a
  selector, ranges included (``CASE (1:3)`` counts two).

Selectors are matched by name, case-insensitively, so a local or dummy
argument with the same name counts and one under another name does not (for
example ``LAICalcYes`` for ``LAImethod``); a literal inside a function call
such as ``MOD(NetRadiationMethod, 10) == 1`` is not counted either.

The counts are compared with the committed baseline
``scripts/lint/fortran_option_literals_baseline.json``:

- a count above its baseline fails: compare with the named constant instead;
- a count below its baseline also fails, so the baseline cannot drift above
  the tree: lower it in the same diff with ``--write-baseline``.

Exits 0 when every count equals its baseline, 1 otherwise.
"""

from __future__ import annotations

import argparse
import json
from pathlib import Path
import re
import sys

# Fortran lexing (continuations, comments, character data) is shared with the
# physical-constant ratchet next to this file.
sys.path.insert(0, str(Path(__file__).resolve().parent))
from check_fortran_literals import code_lines

BASELINE_PATH = Path("scripts") / "lint" / "fortran_option_literals_baseline.json"
TYPE_PATH = Path("src") / "suews" / "src" / "suews_ctrl_type.f95"

REMEDIATION = """\
Option codes have names in module_ctrl_const_options (suews_ctrl_const.f95),
mirrored in src/suews_bridge/src/option_codes.rs and checked against the
Python data model by test/tooling/test_option_constants_parity.py.

  - count went up    ->  compare with the named constant (for example
                         StabilityMethod == STABILITY_CAMPBELL_NORMAN); if the
                         family has none yet, add it in all three layers.
  - count went down  ->  thank you; lower the baseline in this diff:
                         python scripts/lint/check_fortran_option_literals.py --write-baseline\
"""

_DOTTED_RELATIONS = {
    "eq": "==",
    "ne": "/=",
    "lt": "<",
    "le": "<=",
    "gt": ">",
    "ge": ">=",
}
_REL_OP = r"(?:==|/=|<=|>=|<|>)"
# A selector, possibly reached through derived-type components.
_DESIGNATOR = r"(?<![\w%])(?:\w+\s*%\s*)*(?P<name>\w+)(?![\w%])"
# An optionally signed integer literal, possibly with a kind suffix.
_INT = r"(?<![\w.])[+-]?\d+(?:_\w+)?(?![\w.])"
_SELECTOR_THEN_INT = re.compile(rf"{_DESIGNATOR}\s*{_REL_OP}\s*{_INT}")
_INT_THEN_SELECTOR = re.compile(rf"{_INT}\s*{_REL_OP}\s*{_DESIGNATOR}")
_SELECT_CASE = re.compile(
    rf"^\s*(?:\w+\s*:\s*)?SELECT\s+CASE\s*\(\s*{_DESIGNATOR}\s*\)\s*$", re.I
)
_OTHER_SELECT = re.compile(r"^\s*(?:\w+\s*:\s*)?SELECT\s+(?:CASE|TYPE|RANK)\b", re.I)
_END_SELECT = re.compile(r"^\s*END\s*SELECT\b", re.I)
_CASE = re.compile(r"^\s*CASE\s*\((?P<items>.*)\)", re.I)


def selectors_from_type(type_source: str) -> frozenset[str]:
    """Return the lower-cased INTEGER field names of TYPE SUEWS_CONFIG."""
    block = re.search(
        r"TYPE\s*,\s*PUBLIC\s*::\s*SUEWS_CONFIG\b(.*?)END\s+TYPE\s+SUEWS_CONFIG",
        type_source,
        re.I | re.S,
    )
    if block is None:
        raise ValueError("TYPE SUEWS_CONFIG not found")
    names = set()
    # Any INTEGER declaration: with or without a kind, one or several names,
    # each optionally initialised.
    for entities in re.findall(
        r"^\s*INTEGER\b[^:!\n]*::\s*([^!\n]*)", block[1], re.I | re.M
    ):
        for entity in entities.split(","):
            name = re.match(r"\s*([A-Za-z]\w*)\s*(?:=|$)", entity)
            if name:
                names.add(name[1].lower())
    return frozenset(names)


def _normalise_operators(line: str) -> str:
    """Spell dotted relations symbolically and blank other dotted operators."""

    def replace(match: re.Match[str]) -> str:
        return f" {_DOTTED_RELATIONS.get(match[1].lower(), '')} "

    return re.sub(r"\.([a-zA-Z]+)\.", replace, line)


def count_option_literals(source: str, selectors: frozenset[str]) -> dict[str, int]:
    """Count bare-integer comparisons per selector in one Fortran source."""
    counts: dict[str, int] = {}

    def add(name: str, n: int = 1) -> None:
        key = name.lower()
        if key in selectors and n:
            counts[key] = counts.get(key, 0) + n

    # One entry per open SELECT block: the selector name, or None for a
    # SELECT on anything else, so nested blocks resolve to their own subject.
    open_selects: list[str | None] = []
    for raw in code_lines(source):
        line = _normalise_operators(raw)
        for match in _SELECTOR_THEN_INT.finditer(line):
            add(match["name"])
        for match in _INT_THEN_SELECTOR.finditer(line):
            add(match["name"])
        if select := _SELECT_CASE.match(line):
            open_selects.append(select["name"].lower())
        elif _OTHER_SELECT.match(line):
            open_selects.append(None)
        elif _END_SELECT.match(line):
            if open_selects:
                open_selects.pop()
        elif (case := _CASE.match(line)) and open_selects and open_selects[-1]:
            add(open_selects[-1], len(re.findall(_INT, case["items"])))
    return dict(sorted(counts.items()))


def scan_tree(repo_root: Path) -> dict[str, dict[str, int]]:
    """Return non-zero counts keyed by repo-relative file, then selector."""
    selectors = selectors_from_type(
        (repo_root / TYPE_PATH).read_text(encoding="utf-8", errors="replace")
    )
    src_root = repo_root / "src" / "suews" / "src"
    result: dict[str, dict[str, int]] = {}
    for path in sorted([*src_root.rglob("*.f95"), *src_root.rglob("*.f90")]):
        source = path.read_text(encoding="utf-8", errors="replace")
        counts = count_option_literals(source, selectors)
        if counts:
            result[path.relative_to(repo_root).as_posix()] = counts
    return result


def compare(
    actual: dict[str, dict[str, int]], baseline: dict[str, dict[str, int]]
) -> tuple[list[str], list[str]]:
    """Return (increases, decreases) as readable lines."""
    increases, decreases = [], []
    for file in sorted(set(actual) | set(baseline)):
        found, allowed = actual.get(file, {}), baseline.get(file, {})
        for name in sorted(set(found) | set(allowed)):
            now, then = found.get(name, 0), allowed.get(name, 0)
            if now > then:
                increases.append(f"{file}: {name} {then} -> {now}")
            elif now < then:
                decreases.append(f"{file}: {name} {then} -> {now}")
    return increases, decreases


def _totals(counts: dict[str, dict[str, int]]) -> dict[str, int]:
    totals: dict[str, int] = {}
    for per_file in counts.values():
        for name, n in per_file.items():
            totals[name] = totals.get(name, 0) + n
    return dict(sorted(totals.items()))


def _write_baseline(path: Path, counts: dict[str, dict[str, int]]) -> None:
    payload = {
        "description": (
            "Per-file counts of SUEWS_CONFIG option selectors compared with "
            "bare integer literals; see "
            "scripts/lint/check_fortran_option_literals.py. Counts may only go down."
        ),
        "totals": _totals(counts),
        "files": counts,
    }
    path.write_text(json.dumps(payload, indent=2) + "\n", encoding="utf-8")


def main(argv: list[str]) -> int:
    """Compare the tree against the baseline, or rewrite it."""
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("repo_root", nargs="?", default=".")
    parser.add_argument(
        "--write-baseline",
        action="store_true",
        help="rewrite the baseline from the current tree",
    )
    args = parser.parse_args(argv[1:])

    repo_root = Path(args.repo_root).resolve()
    if not (repo_root / TYPE_PATH).is_file():
        print(
            f"[X] {TYPE_PATH.as_posix()} not found under {repo_root}", file=sys.stderr
        )
        return 1

    actual = scan_tree(repo_root)
    baseline_path = repo_root / BASELINE_PATH
    if args.write_baseline:
        _write_baseline(baseline_path, actual)
        print(f"[OK] wrote {BASELINE_PATH.as_posix()}: {_totals(actual)}")
        return 0
    if not baseline_path.is_file():
        print(f"[X] baseline {BASELINE_PATH.as_posix()} not found", file=sys.stderr)
        return 1

    baseline = json.loads(baseline_path.read_text(encoding="utf-8"))["files"]
    increases, decreases = compare(actual, baseline)
    if increases or decreases:
        if increases:
            print("[X] new bare-integer option comparisons:", file=sys.stderr)
            for line in increases:
                print(f"  - {line}", file=sys.stderr)
        if decreases:
            print("[X] baseline is above the tree (lower it):", file=sys.stderr)
            for line in decreases:
                print(f"  - {line}", file=sys.stderr)
        print("", file=sys.stderr)
        print(REMEDIATION, file=sys.stderr)
        return 1

    total = sum(_totals(actual).values())
    print(
        f"[OK] Fortran option comparisons match the baseline "
        f"({total} bare-integer comparisons in {len(actual)} files)."
    )
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv))
