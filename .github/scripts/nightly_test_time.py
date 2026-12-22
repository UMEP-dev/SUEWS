#!/usr/bin/env python3
"""Compare tonight's test CPU time with a nightly run from about a week ago.

Reads the per-test records that the Linux cp312 lanes upload on a nightly run
(``ci-metrics-<lane>-cp312-manylinux-x86_64*``, written by
``scripts/suews/pytest_ci_metrics.py``) and writes three Markdown tables: the
CPU time of each lane, the test files that grew most, and the tests whose cost
marker no longer fits their CPU time. It is a report to read, not a check: no
pull request waits for it, and nothing in it makes a run fail.

Hosted runners differ in speed: the same tests have taken from 0.6 to 2 times
the CPU time from one night to the next. Raw totals therefore say little. Each
record file comes from one runner, so the median ratio of its tests, tonight to
earlier, is that runner's speed, and the earlier times are converted with it
before they are compared. A change that slows every test alike looks the same
as a slow runner, so it shows in the speed column and not in the growth.

Usage::

    python .github/scripts/nightly_test_time.py tonight/ --earlier earlier/

Each directory holds one folder per artefact, as ``actions/download-artifact``
and ``gh run download`` leave them.
"""

from __future__ import annotations

import argparse
from collections import defaultdict
from dataclasses import dataclass, field
import json
from pathlib import Path
import re
import statistics
import sys
from typing import Any

LANES = ("tooling", "unit", "native", "physics")
ARTEFACT_NAME = re.compile(rf"ci-metrics-({'|'.join(LANES)})-cp312-manylinux-x86_64")
# A lane that grew by more than this in a week is worth a look.
GROWTH_TO_CHECK = 0.10
FILES_LISTED = 10
# Shorter tests are too close to the resolution of the CPU clock for a ratio.
SHORTEST_FOR_SPEED = 0.1
# Cost markers, in CPU seconds of the test body: see "Cost thresholds" in
# .claude/rules/tests/patterns.md. Readings vary between runners, so a marker
# is only questioned when the reading is out by more than MARGIN times.
MEDIUM_SECONDS = 10.0
SLOW_SECONDS = 30.0
MARGIN = 2.0

Records = dict[str, dict[str, Any]]


@dataclass
class Lane:
    """CPU seconds of one lane's tests, all at the speed of tonight's runners."""

    tonight: dict[str, float] = field(default_factory=dict)
    earlier: dict[str, float] = field(default_factory=dict)
    speeds: list[float] = field(default_factory=list)


def read_night(directory: Path) -> tuple[dict[str, list[Records]], str]:
    """Return each lane's records, one mapping per runner, and the night's date."""
    lanes: dict[str, list[Records]] = defaultdict(list)
    dates = set()
    for path in sorted(directory.glob("*/*.json")):
        name = ARTEFACT_NAME.match(path.parent.name)
        document = json.loads(path.read_text(encoding="utf-8"))
        # The other files of an artefact (test inventory, phases) have no records.
        if name and "tests" in document:
            lanes[name[1]].append({test["node_id"]: test for test in document["tests"]})
            dates.add(document["generated_at"][:10])
    return lanes, min(dates, default="")


def seconds(test: dict[str, Any], phase: str) -> float:
    """Return the CPU seconds of one phase (``call``) or of the whole test."""
    return test["cpu_seconds"][phase]


def compare_lane(tonight: list[Records], earlier: list[Records]) -> Lane:
    """Convert a lane's earlier CPU times to the speed of tonight's runners."""
    before = {node: test for runner in earlier for node, test in runner.items()}
    lane = Lane()
    for runner in tonight:
        ratios = [
            seconds(test, "call") / seconds(before[node], "call")
            for node, test in runner.items()
            if node in before
            and min(seconds(test, "call"), seconds(before[node], "call"))
            >= SHORTEST_FOR_SPEED
        ]
        speed = statistics.median(ratios) if ratios else 1.0
        lane.speeds.append(speed)
        for node, test in runner.items():
            lane.tonight[node] = seconds(test, "total")
            if node in before:
                lane.earlier[node] = seconds(before[node], "total") * speed
    # A removed test ran on none of tonight's runners; take the middle speed.
    middle = statistics.median(lane.speeds)
    for node in before.keys() - lane.tonight.keys():
        lane.earlier[node] = seconds(before[node], "total") * middle
    return lane


def marker_advice(test: dict[str, Any]) -> str | None:
    """Return what to change about a test's cost marker, or None if it fits."""
    cpu = seconds(test, "call")
    advice = None
    if "slow" in test["markers"]:
        # A reason says why the test is kept out of pull requests despite its cost.
        if cpu < SLOW_SECONDS / MARGIN and "slow" not in test["marker_reasons"]:
            advice = "remove `slow`, or give it a reason"
    elif "medium" in test["markers"]:
        if cpu >= SLOW_SECONDS * MARGIN:
            advice = "`medium` -> `slow`"
        elif cpu < MEDIUM_SECONDS / MARGIN:
            advice = "remove `medium`"
    elif cpu >= SLOW_SECONDS * MARGIN:
        advice = "add `slow`"
    elif cpu >= MEDIUM_SECONDS * MARGIN:
        advice = "add `medium`"
    return advice


def lane_rows(lanes: dict[str, Lane]) -> list[str]:
    """Return one table row per lane."""
    rows = []
    for name, lane in lanes.items():
        now, before = sum(lane.tonight.values()), sum(lane.earlier.values())
        if not before:
            rows.append(f"| {name} | {len(lane.tonight):,} | {now:,.0f} | | | | | | |")
            continue
        new = sum(lane.tonight[n] for n in lane.tonight.keys() - lane.earlier.keys())
        gone = sum(lane.earlier[n] for n in lane.earlier.keys() - lane.tonight.keys())
        growth = now / before - 1
        shown = f"{growth:+.0%}"
        if growth > GROWTH_TO_CHECK:
            shown = f"**{shown}, look into it**"
        speeds = " / ".join(f"{speed:.2f}" for speed in lane.speeds)
        rows.append(
            f"| {name} | {len(lane.earlier):,} -> {len(lane.tonight):,} "
            f"| {now:,.0f} | {before:,.0f} | {shown} | {new:+,.0f} | {-gone:+,.0f} "
            f"| {now - before - new + gone:+,.0f} | {speeds} |"
        )
    return rows


def file_rows(lanes: dict[str, Lane]) -> list[str]:
    """Return one table row for each of the test files that grew most."""
    files: dict[tuple[str, str], list[float]] = defaultdict(lambda: [0, 0, 0.0, 0.0])
    for name, lane in lanes.items():
        for side, tests in enumerate((lane.earlier, lane.tonight)):
            for node, cpu in tests.items():
                entry = files[node.split("::")[0], name]
                entry[side] += 1
                entry[2 + side] += cpu
    grown = sorted(files.items(), key=lambda item: item[1][2] - item[1][3])
    return [
        f"| `{path}` | {name} | {count_before} -> {count_now} "
        f"| {before:,.0f} -> {now:,.0f} | {now - before:+,.0f} |"
        for (path, name), (count_before, count_now, before, now) in grown[:FILES_LISTED]
        if now - before >= 1
    ]


def marker_rows(tonight: dict[str, list[Records]]) -> list[str]:
    """Return one table row per test whose cost marker does not fit, dearest first."""
    found = [
        (seconds(test, "call"), node, advice)
        for runners in tonight.values()
        for runner in runners
        for node, test in runner.items()
        # A test that did not run its body has no cost to judge.
        if test["outcome"] not in {"skipped", "xfailed"}
        and (advice := marker_advice(test))
    ]
    return [
        f"| `{node}` | {cpu:.0f} | {advice} |"
        for cpu, node, advice in sorted(found, reverse=True)
    ]


def report(tonight_dir: Path, earlier_dir: Path) -> str:
    """Return the Markdown report for one night."""
    tonight, date = read_night(tonight_dir)
    missing = [name for name in LANES if name not in tonight]
    if missing:
        raise SystemExit(f"No test records for: {', '.join(missing)}")
    earlier, earlier_date = read_night(earlier_dir)
    lanes = {name: compare_lane(tonight[name], earlier[name]) for name in LANES}

    lines = [f"## Test CPU time on Linux, {date}", ""]
    if earlier_date:
        lines.append(
            f"Compared with the nightly run of {earlier_date}. The earlier times are "
            "converted to the speed of tonight's runners; the speed column gives the "
            "factor for each runner. A change that slows every test alike shows there "
            "and not in the growth."
        )
    else:
        lines.append("No earlier nightly run to compare with.")
    lines += [
        "",
        "| Lane | Tests | CPU s | Earlier | Growth | New tests | Removed tests "
        "| Other tests | Speed |",
        "|---|---:|---:|---:|---:|---:|---:|---:|---|",
        *lane_rows(lanes),
        "",
    ]
    if earlier_date:
        lines += ["### Test files that grew most", ""]
        if rows := file_rows(lanes):
            lines += [
                "| File | Lane | Tests | CPU s | Growth |",
                "|---|---|---:|---:|---:|",
                *rows,
            ]
        else:
            lines.append("None grew by a second or more.")
        lines.append("")
    lines += ["### Cost markers that no longer fit", ""]
    if rows := marker_rows(tonight):
        lines += ["| Test | CPU s | Change |", "|---|---:|---|", *rows]
    else:
        lines.append("None.")
    return "\n".join(lines) + "\n"


def main(argv: list[str] | None = None) -> int:
    """Print the report for the given nights."""
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("tonight", type=Path, help="tonight's downloaded artefacts")
    parser.add_argument(
        "--earlier", type=Path, required=True, help="the earlier run's artefacts"
    )
    args = parser.parse_args(argv)
    sys.stdout.write(report(args.tonight, args.earlier))
    return 0


if __name__ == "__main__":
    sys.exit(main())
