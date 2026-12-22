#!/usr/bin/env python3
"""Compare tonight's test CPU time with a nightly run from about a week ago.

Reads the per-test records that the Linux cp312 lanes upload on a nightly run
(``ci-metrics-<lane>-cp312-manylinux-x86_64[-shard-K-of-N]``, written by
``scripts/suews/pytest_ci_metrics.py``) and writes three Markdown tables: the
CPU time of each lane, the test files that grew most, and the tests whose cost
marker does not fit their CPU time. It is a report to read, not a check: no
pull request waits for it, and nothing it finds makes the job fail.

Hosted runners differ: the same tests have taken from 0.6 to 2 times the CPU
time from one night to the next. Raw totals therefore say little. Each record
file comes from one runner, so the median ratio of its tests, tonight to
earlier, tells how much slower that runner is, and the earlier times are
multiplied by this factor before they are compared. Two limits follow. A change
that slows every test alike looks the same as a slow runner, so it shows in the
factor and not in the growth. And a slow runner does not slow every test
equally, so a lane can seem to grow or shrink by up to about 10% when nothing
has changed.

A lane is compared only when both nights have complete records of all its shards.
One whose session broke off on a runner, or left no records there, is named
instead, because the tests that are missing would read as removed or as new.

Usage::

    python .github/scripts/nightly_test_time.py tonight/ --earlier earlier/

Each directory holds the artefacts as ``actions/download-artifact`` or
``gh run download`` leaves them.
"""

from __future__ import annotations

import argparse
from collections import defaultdict
from collections.abc import Collection
from dataclasses import dataclass, field
import json
from pathlib import Path
import re
import statistics
import sys
from typing import Any

LANES = ("tooling", "unit", "native", "physics")
# The records of one runner; an artefact also holds files of other kinds.
RECORDS_NAME = re.compile(
    rf"({'|'.join(LANES)})-cp312-manylinux-x86_64"
    r"(?:-shard-(\d+)-of-(\d+))?(?:-pytest)?\.json"
)
INCOMPLETE = "no complete records"
# A lane that grew by more than this in a week is worth a look.
GROWTH_TO_CHECK = 0.10
FILES_LISTED = 10
# Shorter tests are too close to the resolution of the CPU clock for a ratio.
SHORTEST_FOR_FACTOR = 0.1
# Cost markers, in CPU seconds of the test body: see "Cost thresholds" in
# .claude/rules/tests/patterns.md. Readings vary between runners, so a marker
# is only questioned when the reading is out by more than MARGIN times.
MEDIUM_SECONDS = 10.0
SLOW_SECONDS = 30.0
MARGIN = 2.0

Records = dict[str, dict[str, Any]]


@dataclass
class Lane:
    """CPU seconds of one lane's tests, all as on tonight's runners."""

    tonight: dict[str, float] = field(default_factory=dict)
    earlier: dict[str, float] = field(default_factory=dict)
    factors: list[float] = field(default_factory=list)


def read_night(directory: Path) -> tuple[dict[str, list[Records]], str]:
    """Return the records of each complete lane, one mapping per runner, and the date."""
    lanes: dict[str, dict[str, Records]] = defaultdict(dict)
    shards: dict[str, int] = {}
    dates = set()
    for path in sorted(directory.rglob("*.json")):
        name = RECORDS_NAME.fullmatch(path.name)
        if name is None:
            continue
        document = json.loads(path.read_text(encoding="utf-8"))
        # The recorder says whether the session ran to its end.
        if document["certification"]["complete"]:
            lane, shard, count = name.groups(default="1")
            lanes[lane][shard] = {test["node_id"]: test for test in document["tests"]}
            shards[lane] = int(count)
            dates.add(document["generated_at"][:10])
    complete = {
        lane: list(runners.values())
        for lane, runners in lanes.items()
        if len(runners) == shards[lane]
    }
    return complete, min(dates, default="")


def seconds(test: dict[str, Any], phase: str) -> float:
    """Return the CPU seconds of one phase (``call``) or of the whole test."""
    return test["cpu_seconds"][phase]


def compare_lane(tonight: list[Records], earlier: list[Records]) -> Lane:
    """Convert a lane's earlier CPU times to what tonight's runners would take."""
    before = {node: test for runner in earlier for node, test in runner.items()}
    lane = Lane()
    for runner in tonight:
        ratios = [
            seconds(test, "call") / seconds(before[node], "call")
            for node, test in runner.items()
            if node in before
            and min(seconds(test, "call"), seconds(before[node], "call"))
            >= SHORTEST_FOR_FACTOR
        ]
        factor = statistics.median(ratios) if ratios else 1.0
        lane.factors.append(factor)
        for node, test in runner.items():
            lane.tonight[node] = seconds(test, "total")
            if node in before:
                lane.earlier[node] = seconds(before[node], "total") * factor
    # A removed test ran on none of tonight's runners; take the middle factor.
    middle = statistics.median(lane.factors)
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
            change = "`slow` -> `medium`" if cpu >= MEDIUM_SECONDS else "remove `slow`"
            advice = f"{change}, or give it a reason"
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
    """Return one table row per lane, also for a lane without records tonight."""
    rows = []
    for name in LANES:
        if name not in lanes:
            rows.append(f"| {name} | **{INCOMPLETE}** | | | | | | | |")
            continue
        lane = lanes[name]
        now, before = sum(lane.tonight.values()), sum(lane.earlier.values())
        if not before:
            rows.append(
                f"| {name} | {len(lane.tonight):,} | {now:,.0f} | {INCOMPLETE} "
                "| | | | | |"
            )
            continue
        new = sum(lane.tonight[n] for n in lane.tonight.keys() - lane.earlier.keys())
        gone = sum(lane.earlier[n] for n in lane.earlier.keys() - lane.tonight.keys())
        growth = now / before - 1
        shown = f"{growth:+.0%}"
        if growth > GROWTH_TO_CHECK:
            shown = f"**{shown}, look into it**"
        factors = " / ".join(f"{factor:.2f}" for factor in lane.factors)
        rows.append(
            f"| {name} | {len(lane.earlier):,} -> {len(lane.tonight):,} "
            f"| {now:,.0f} | {before:,.0f} | {shown} | {new:+,.0f} | {0 - gone:+,.0f} "
            f"| {now - before - new + gone:+,.0f} | {factors} |"
        )
    return rows


def file_rows(lanes: dict[str, Lane]) -> list[str]:
    """Return one table row for each of the test files that grew most."""
    files: dict[tuple[str, str], list[float]] = defaultdict(lambda: [0, 0, 0.0, 0.0])
    for name, lane in lanes.items():
        if not lane.earlier:
            continue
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
        # A test that failed or did not run may have stopped early: no cost to judge.
        if test["outcome"] in {"passed", "xpassed"} and (advice := marker_advice(test))
    ]
    return [
        f"| `{node}` | {cpu:.0f} | {advice} |"
        for cpu, node, advice in sorted(found, reverse=True)
    ]


def left_out(lanes: Collection[str]) -> list[str]:
    """Return a line that names the lanes a table does not cover, if there are any."""
    missing = [name for name in LANES if name not in lanes]
    return ["", f"Left out ({INCOMPLETE}): {', '.join(missing)}."] if missing else []


def report(tonight_dir: Path, earlier_dir: Path) -> str:
    """Return the Markdown report for one night."""
    tonight, date = read_night(tonight_dir)
    earlier, earlier_date = read_night(earlier_dir)
    if not tonight:
        return f"## Test CPU time on Linux\n\nAll four lanes: {INCOMPLETE} tonight.\n"
    lanes = {
        name: compare_lane(runners, earlier.get(name, []))
        for name, runners in tonight.items()
    }

    lines = [f"## Test CPU time on Linux, {date}", ""]
    if earlier:
        lines.append(
            f"Compared with the nightly run of {earlier_date}. The earlier times are "
            "converted to what tonight's runners would take: the last column gives "
            "the factor for each runner, above 1 where tonight's is slower. A change "
            "that slows every test alike shows there and not in the growth. Growth of "
            "up to about 10% can come from the runners alone: in December 2026, lanes "
            "whose tests had hardly changed moved by up to 8% from one night to the next."
        )
    else:
        lines.append("No earlier nightly run to compare with.")
    lines += [
        "",
        "| Lane | Tests | CPU s | Earlier | Growth | New tests | Removed tests "
        "| Other tests | Runner factor |",
        "|---|---:|---:|---:|---:|---:|---:|---:|---|",
        *lane_rows(lanes),
        "",
    ]
    if earlier:
        lines += ["### Test files that grew most", ""]
        if rows := file_rows(lanes):
            lines += [
                "| File | Lane | Tests | CPU s | Growth |",
                "|---|---|---:|---:|---:|",
                *rows,
            ]
        else:
            lines.append("None grew by a second or more.")
        lines += [*left_out([name for name in lanes if lanes[name].earlier]), ""]
    lines += ["### Cost markers that do not fit", ""]
    if rows := marker_rows(tonight):
        lines += ["| Test | CPU s | Change |", "|---|---:|---|", *rows]
    else:
        lines.append("None.")
    lines += left_out(lanes)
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
