#!/usr/bin/env python3
"""Check that every core test passed on Linux before a merge.

The merge rule (22 Nov 2026) is that every test marked ``core`` runs, and
passes, on Linux before a pull request merges. A green job only shows that the
tests it selected did not fail, so this guard compares node ids instead:

* the inventory (``scripts/suews/pytest_inventory.py``) lists every test with
  its markers, independently of any tier expression and of any shard split;
* each required Linux lane must have run exactly the tests its tier selects
  from that inventory, with every shard present and each test in the shard its
  node id hashes to;
* every core test of a lane's axis must have passed, and so must every test of
  the ``abi3_smoke`` lane;
* ``test_sample_run_reproduces_reference_exactly`` must have passed in the
  physics lane at every tier: outside its reference environment it skips
  instead of failing.

A test that cannot pass in a Linux lane needs an entry in
``scripts/suews/core_guard_allowlist.json`` with its exact node id, its outcome
and the reason: ``skipped``, or ``not run`` for a core test marked ``qgis``,
which needs the QGIS runtime on Windows. A module that skips while it is
collected (``pytest.importorskip``) contributes no node ids at all and is
listed by path. An entry that no longer applies fails, so the list cannot go
stale.

The guard judges the ready tiers only, because the smaller ones, which a manual
run can ask for, leave core tests out on purpose. A pull request whose paths need
no build runs only the ``tooling`` tests, and the guard job is skipped there.
"""

from __future__ import annotations

import argparse
from collections import defaultdict
import json
from pathlib import Path
import re
import sys

if __package__:
    from .ci_tiers import LANE_TIERS, READY_TIERS, matches, tier_expression
    from .pytest_shard import shard_of
else:
    sys.path.insert(0, str(Path(__file__).resolve().parent))
    from ci_tiers import LANE_TIERS, READY_TIERS, matches, tier_expression
    from pytest_shard import shard_of

EXACT_REFERENCE_TEST = (
    "test/physics/test_sample_output_exact.py::"
    "test_sample_run_reproduces_reference_exactly"
)
DEFAULT_ALLOWLIST = Path(__file__).resolve().parent / "core_guard_allowlist.json"
MAX_LISTED = 25

# LANE-PYTHON-manylinux-x86_64[-shard-K-of-N][-pytest].json. The physics lane
# writes its test records as -pytest.json, beside files on the build itself.
LANE_FILE = re.compile(
    rf"(?P<lane>{'|'.join(LANE_TIERS)})-(?P<python>cp3\d+)-manylinux-x86_64"
    r"(?:-shard-(?P<index>\d+)-of-(?P<total>\d+))?(?P<pytest>-pytest)?\.json"
)

Lane = tuple[str, str]


class Report:
    """The errors and the passing observations of one guard run."""

    def __init__(self) -> None:
        self.errors: list[str] = []
        self.notes: list[str] = []

    def error(self, message: str, items: list[str] | None = None) -> None:
        """Record a failure and the items it is about."""
        self.errors.append(_with_items(message, items or []))

    def note(self, message: str, items: list[str] | None = None) -> None:
        """Record a passing observation and the items it is about."""
        self.notes.append(_with_items(message, items or []))


def _with_items(message: str, items: list[str]) -> str:
    lines = [message, *(f"    {item}" for item in sorted(items)[:MAX_LISTED])]
    if len(items) > MAX_LISTED:
        lines.append(f"    ... and {len(items) - MAX_LISTED} more")
    return "\n".join(lines)


def _read(path: Path) -> dict[str, list[dict[str, object]]]:
    return json.loads(path.read_text(encoding="utf-8"))


def load_lanes(
    metrics_dir: Path, report: Report
) -> dict[Lane, dict[tuple[int, int], dict[str, str]]]:
    """Return the outcome of each test by lane and by shard ``(K, N)``."""
    lanes: dict[Lane, dict[tuple[int, int], dict[str, str]]] = defaultdict(dict)
    for path in sorted(metrics_dir.rglob("*.json")):
        found = LANE_FILE.fullmatch(path.name)
        if found is None or (found["lane"] == "physics") != bool(found["pytest"]):
            continue
        shard = (int(found["index"] or 1), int(found["total"] or 1))
        shards = lanes[found["lane"], found["python"]]
        if shard in shards:
            report.error(f"more than one file is named {path.name}")
        shards[shard] = {
            record["node_id"]: record.get("outcome") or "missing"
            for record in _read(path).get("tests", [])
        }
    return lanes


def merge_shards(
    name: str, shards: dict[tuple[int, int], dict[str, str]], report: Report
) -> dict[str, str]:
    """Return a lane's outcomes after checking that its shards are complete."""
    total = max(total for _, total in shards)
    if sorted(shards) != [(k, total) for k in range(1, total + 1)]:
        found = ", ".join(f"{k}-of-{n}" for k, n in sorted(shards))
        report.error(f"{name}: expected shards 1..{total} of {total}, found {found}")
    misplaced = [
        f"{node} (in {k}-of-{n})"
        for (k, n), outcomes in shards.items()
        for node in outcomes
        if shard_of(node, n) != k
    ]
    if misplaced:
        report.error(f"{name}: tests ran in a shard they do not hash to", misplaced)
    return {node: out for outcomes in shards.values() for node, out in outcomes.items()}


def check_lane(
    lane: str,
    name: str,
    tier: str,
    outcomes: dict[str, str],
    inventory: dict[str, set[str]],
    allowlist: list[dict[str, str]],
    report: Report,
) -> None:
    """Check which tests one lane ran, and that those it must pass did."""
    expression = tier_expression(lane, tier)
    selected = {n for n, markers in inventory.items() if matches(expression, markers)}
    if lane == "physics" and tier == "physics-core":
        selected.add(EXACT_REFERENCE_TEST)
    missing = selected - outcomes.keys()
    if missing or not selected:
        report.error(
            f"{name}: {len(missing)} of {len(selected)} tests selected by"
            f" -m '{expression}' did not run",
            list(missing),
        )
    unexpected = outcomes.keys() - selected
    if unexpected:
        report.error(
            f"{name}: {len(unexpected)} tests ran that -m '{expression}' does not select",
            list(unexpected),
        )

    core = {n for n, markers in inventory.items() if {lane, "core"} <= markers}
    required = selected if lane == "abi3_smoke" else core
    # A tier may leave core tests out of the physics lane on purpose.
    judged = required & selected if lane == "physics" else required
    allowed = {e["node_id"]: e for e in allowlist if e["lane"] == lane}
    failed, excused = [], []
    for node in judged:
        outcome = outcomes.get(node, "not run")
        if outcome == "passed":
            continue
        entry = allowed.get(node)
        if entry is not None and entry["outcome"] == outcome:
            excused.append(f"{node} ({outcome}: {entry['reason']})")
        else:
            failed.append(f"{node}: {outcome}")
    if failed:
        report.error(f"{name}: {len(failed)} required tests did not pass", failed)
    if excused:
        report.note(f"{name}: {len(excused)} tests excused by the allowlist", excused)
    report.note(
        f"{name}: {len(judged) - len(failed) - len(excused)} of {len(judged)} required"
        f" tests passed ({len(outcomes)} tests ran)"
    )
    stale = [
        node
        for node, entry in allowed.items()
        if node not in required
        or outcomes.get(node) == "passed"
        or (entry["outcome"] == "not run" and "qgis" not in inventory[node])
    ]
    if stale:
        report.error(f"{name}: allowlist entries that do not apply; remove them", stale)
    if lane == "physics" and (
        EXACT_REFERENCE_TEST not in core
        or outcomes.get(EXACT_REFERENCE_TEST) != "passed"
    ):
        report.error(
            f"{name}: {EXACT_REFERENCE_TEST} must be a physics core test and pass:"
            f" {outcomes.get(EXACT_REFERENCE_TEST, 'not run')}"
        )


def run_guard(
    metrics_dir: Path,
    tier: str,
    required: list[Lane],
    allowlist_path: Path = DEFAULT_ALLOWLIST,
) -> Report:
    """Run every check over the metrics under ``metrics_dir``."""
    report = Report()
    inventories = sorted(metrics_dir.rglob("inventory-*.json"))
    if len(inventories) != 1:
        report.error(
            f"expected one test inventory, found {len(inventories)}",
            [str(path) for path in inventories],
        )
        return report
    document = _read(inventories[0])
    inventory = {test["node_id"]: set(test["markers"]) for test in document["nodes"]}
    report.note(f"inventory: {len(inventory)} tests from {inventories[0].name}")

    allowlist = _read(allowlist_path)
    skipped = {s["node_id"]: s["reason"] for s in document["collection_skips"]}
    listed = {entry["node_id"] for entry in allowlist["collection_skips"]}
    unlisted = [f"{node}: {why}" for node, why in skipped.items() if node not in listed]
    if unlisted:
        report.error(
            "test modules skipped at collection, so none of their tests are in the"
            " inventory; fix the dependency or allowlist the module",
            unlisted,
        )
    if listed - skipped.keys():
        report.error(
            "allowlisted modules no longer skip at collection; remove them",
            list(listed - skipped.keys()),
        )

    lanes = load_lanes(metrics_dir, report)
    for lane, python in required:
        name = f"{lane} | {python} | manylinux x86_64"
        if (lane, python) not in lanes:
            report.error(f"{name}: no metrics file (lane missing or not uploaded)")
            continue
        outcomes = merge_shards(name, lanes[lane, python], report)
        check_lane(lane, name, tier, outcomes, inventory, allowlist["allowed"], report)
    return report


def _markdown(report: Report) -> str:
    lines = [f"## Core-test guard: {'failed' if report.errors else 'passed'}", ""]
    for heading, entries in (("Errors", report.errors), ("Notes", report.notes)):
        if entries:
            lines += [f"### {heading}", "", "```", *entries, "```", ""]
    return "\n".join(lines) + "\n"


def main(argv: list[str] | None = None) -> int:
    """Command-line entry point; returns the exit code."""
    parser = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    parser.add_argument("metrics_dir", type=Path)
    parser.add_argument("--tier", required=True, choices=READY_TIERS)
    parser.add_argument("--physics-python", required=True, help="The build Python")
    parser.add_argument(
        "--source-python",
        required=True,
        help="The Python of the tooling and unit lanes",
    )
    parser.add_argument(
        "--abi3-smoke-python",
        required=True,
        type=json.loads,
        help='JSON array of the Pythons of the abi3_smoke lane, e.g. ["cp315"]',
    )
    parser.add_argument(
        "--require-os-compat",
        action="store_true",
        help="The run has a Linux os_compat lane",
    )
    parser.add_argument("--allowlist", type=Path, default=DEFAULT_ALLOWLIST)
    parser.add_argument("--summary", type=Path, help="Append a Markdown summary here")
    args = parser.parse_args(argv)

    required = [
        ("tooling", args.source_python),
        ("unit", args.source_python),
        ("native", args.physics_python),
        ("physics", args.physics_python),
        *(
            ("abi3_smoke", python)
            for python in args.abi3_smoke_python
            if python != args.physics_python
        ),
    ]
    if args.require_os_compat:
        required.append(("os_compat", args.physics_python))
    report = run_guard(args.metrics_dir, args.tier, required, args.allowlist)

    for note in report.notes:
        print(f"[OK] {note}")
    for error in report.errors:
        print(f"[X] {error}")
    if args.summary:
        with args.summary.open("a", encoding="utf-8") as stream:
            stream.write(_markdown(report))
    print(f"Core-test guard {'failed' if report.errors else 'passed'}")
    return 1 if report.errors else 0


if __name__ == "__main__":
    raise SystemExit(main())
