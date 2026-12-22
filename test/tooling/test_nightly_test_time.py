"""Tests for the nightly table of test CPU time (.github/scripts/nightly_test_time.py)."""

from __future__ import annotations

from datetime import UTC, datetime, timedelta
from fnmatch import fnmatchcase
import importlib.util
import itertools
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys

import pytest
import yaml

from scripts.suews.nightly_streak import NON_GATING_JOB_PATTERNS

pytestmark = [pytest.mark.tooling, pytest.mark.contract("C-TOOLING")]

REPO_ROOT = Path(__file__).resolve().parents[2]
SCRIPT = REPO_ROOT / ".github/scripts/nightly_test_time.py"
WORKFLOW = REPO_ROOT / ".github/workflows/build-publish_to_pypi.yml"
LANES = ("tooling", "unit", "native", "physics")

_spec = importlib.util.spec_from_file_location("nightly_test_time", SCRIPT)
nightly = importlib.util.module_from_spec(_spec)
sys.modules[_spec.name] = nightly  # dataclasses look their module up there
_spec.loader.exec_module(nightly)


def _record(node: str, cpu: float, *markers: str, setup: float = 0.0, **fields) -> dict:
    """Return one per-test record as scripts/suews/pytest_ci_metrics.py writes it."""
    return {
        "node_id": node,
        "outcome": "passed",
        "markers": list(markers),
        "marker_reasons": {},
        "cpu_seconds": {
            "setup": setup,
            "call": cpu,
            "teardown": 0.0,
            "total": setup + cpu,
        },
        **fields,
    }


class BrokenOff(list):
    """Per-test records of a session that did not run to its end."""


def _write_night(root: Path, date: str, **artefacts: list[dict]) -> Path:
    """Write one night's artefacts; ``unit_shard_1_of_2=[...]`` is one unit shard."""
    for name, records in artefacts.items():
        lane, _, shard = name.partition("_")
        runner = f"{lane}-cp312-manylinux-x86_64"
        runner += f"-{shard.replace('_', '-')}" if shard else ""
        folder = root / f"ci-metrics-{runner}"
        folder.mkdir(parents=True)
        document = {
            "generated_at": f"{date}T02:30:00Z",
            "certification": {"complete": not isinstance(records, BrokenOff)},
            "tests": records,
        }
        # The wheel job adds a suffix and leaves other files beside the records.
        suffix = "-pytest" if lane == "physics" else ""
        records_file = folder / f"{runner}{suffix}.json"
        records_file.write_text(json.dumps(document), encoding="utf-8")
        (folder / f"{runner}-phases.json").write_text("{}", encoding="utf-8")
    return root


def _suite(scale: float = 1.0, *extra: dict, file: str = "test/a.py") -> list[dict]:
    """Return three ordinary tests of one file on a runner ``scale`` times as slow."""
    return [_record(f"{file}::test_{i}", i * scale) for i in (1, 2, 3)] + list(extra)


def _rows(report: str, heading: str) -> list[dict[str, str]]:
    """Return the table below ``heading``, each row as its cells by column title."""
    lines = report.split(heading, 1)[1].splitlines()
    first = next(i for i, line in enumerate(lines) if line.startswith("|"))
    table = itertools.takewhile(lambda line: line.startswith("|"), lines[first:])
    titles, _, *rows = (
        [cell.strip() for cell in re.split(r"(?<!\\)\|", line)[1:-1]] for line in table
    )
    return [dict(zip(titles, row, strict=True)) for row in rows]


@pytest.fixture
def report(tmp_path: Path):
    """Return a function that writes two nights and reports on them."""

    def run(tonight: dict[str, list[dict]], earlier: dict[str, list[dict]]) -> str:
        quiet = {
            lane: _suite(file=f"test/{lane}.py")
            for lane in LANES
            if not any(k.startswith(lane) for k in tonight)
        }
        _write_night(tmp_path / "tonight", "2026-12-21", **tonight, **quiet)
        _write_night(
            tmp_path / "earlier", "2026-12-14", **earlier, **(quiet if earlier else {})
        )
        return nightly.report(tmp_path / "tonight", tmp_path / "earlier")

    return run


def test_a_slower_runner_is_not_growth(report) -> None:
    """The same tests on slower and faster runners show as factors, with no growth."""
    # The clock reads very short tests as nothing or as a full tick: no ratio.
    quick = "test/a.py::test_quick"
    text = report(
        {
            "unit_shard_1_of_2": _suite(20.0, _record(quick, 0.1)),
            "unit_shard_2_of_2": _suite(5.0, file="test/b.py"),
            "native": _suite(0.4),
        },
        {
            "unit_shard_1_of_2": _suite(10.0, file="test/b.py"),
            "unit_shard_2_of_2": _suite(10.0, _record(quick, 0.0)),
            "native": _suite(0.2),
        },
    )

    lanes = _rows(text, "Test CPU time")
    assert [row["Lane"] for row in lanes] == list(LANES)
    assert [row["Growth"] for row in lanes] == ["+0%"] * 4
    factors = [row["Runner factor"] for row in lanes]
    assert factors == ["1.00", "2.00 / 0.50", "2.00", "1.00"]
    assert "None grew by a second or more." in text
    assert "Left out" not in text


def test_a_change_in_the_number_of_shards_is_not_growth(report) -> None:
    """Tests that come to one runner from two are converted by the runner they left."""
    a, b, c, d = (f"test/{name}.py" for name in "abcd")
    text = report(
        {
            "unit_shard_1_of_2": _suite(4.0, *_suite(4.0, file=c), file=a),
            "unit_shard_2_of_2": _suite(1.0, *_suite(1.0, file=d), file=b),
        },
        {
            "unit_shard_1_of_3": _suite(1.0, *_suite(1.0, file=b), file=a),
            "unit_shard_2_of_3": _suite(2.0, file=c),
            # Too short to tell this runner's speed: takes the mean of the factors.
            "unit_shard_3_of_3": [_record(f"{d}::test_1", 0.0, setup=3.0)],
        },
    )

    unit = _rows(text, "Test CPU time")[1]
    assert unit["Runner factor"] == "4.00 / 2.00 / 1.00"
    # a and b, 6 s each, at 4 and 1; c, 12 s, at 2; d, 3 s, at their mean of 7 / 3
    assert unit["Earlier"] == f"{6 * 4 + 6 * 1 + 12 * 2 + 7}"
    assert "None grew by a second or more." in text


def test_a_removed_test_is_converted_by_the_runner_it_left(report) -> None:
    a, b, c, d = (f"test/{name}.py" for name in "abcd")
    gone = _record("test/old.py::test_gone", 10.0)
    text = report(
        {
            "unit_shard_1_of_4": _suite(1.0, file=a),
            "unit_shard_2_of_4": _suite(1.0, file=b),
            "unit_shard_3_of_4": _suite(4.0, file=c),
            "unit_shard_4_of_4": _suite(1.0, file=d),
        },
        {
            "unit_shard_1_of_2": _suite(1.0, file=a),
            "unit_shard_2_of_2": [
                *_suite(1.0, gone, file=b),
                *_suite(1.0, file=c),
                *_suite(1.0, file=d),
            ],
        },
    )

    # 10 s at the mean of 1, 4 and 1, the factors of the runner it left
    assert _rows(text, "Test CPU time")[1]["Removed tests"] == "-20"


@pytest.mark.parametrize(
    ("now", "then"),
    [
        (_suite(file="test/new.py"), _suite(file="test/old.py")),
        # Too short to tell a slower runner from the ticks of the CPU clock.
        (_suite(0.03), _suite(0.01)),
    ],
    ids=["renamed", "short"],
)
def test_a_lane_without_a_factor_is_not_compared(report, now, then) -> None:
    text = report({"unit": now}, {"unit": then})

    unit = _rows(text, "Test CPU time")[1]
    assert unit["Earlier"] == "no test to take a factor from"
    assert not unit["Growth"]
    assert not unit["Runner factor"]
    files, markers = text.split("### Cost markers that do not fit")
    assert "test/new.py" not in files
    assert "Left out: unit (no test to take a factor from)." in files
    assert "Left out" not in markers


def test_growth_is_split_into_new_removed_and_other_tests(report) -> None:
    """New tests, removed tests and slower old tests add up to the growth of a lane."""
    earlier = _suite(
        1.0,
        _record("test/old.py::test_gone", 1.0, setup=3.0),
        _record("test/s.py::test_s", 0.5, setup=0.5),
    )
    # The runner is twice as slow tonight; only test_s became slower by itself.
    tonight = _suite(
        2.0,
        _record("test/new.py::test_new", 4.0, setup=2.0),
        _record("test/new.py::test_newer", 6.0),
        _record("test/s.py::test_s", 7.0),
    )
    text = report({"unit": tonight}, {"unit": earlier})

    # tonight 12 + 6 + 6 + 7 = 31; earlier (6 + 4 + 1) x 2 = 22
    assert _rows(text, "Test CPU time")[1] == {
        "Lane": "unit",
        "Tests": "5 -> 6",
        "CPU s": "31",
        "Earlier": "22",
        "Growth": "**+41%, look into it**",
        "New tests": "+12",
        "Removed tests": "-8",
        "Other tests": "+5",
        "Runner factor": "2.00",
    }
    titles = ("File", "Lane", "Tests", "CPU s", "Growth")
    assert _rows(text, "Test files that grew most") == [
        dict(zip(titles, row, strict=True))
        for row in (
            ("`test/new.py`", "unit", "0 -> 2", "0 -> 12", "+12"),
            ("`test/s.py`", "unit", "1 -> 1", "2 -> 7", "+5"),
        )
    ]


@pytest.mark.parametrize(
    ("new", "gone", "growth"),
    [
        (9.0, 0.0, "+9%"),
        (11.0, 0.0, "**+11%, look into it**"),
        (0.0, 20.0, "-17%"),
    ],
)
def test_a_lane_is_pointed_out_above_ten_per_cent(report, new, gone, growth) -> None:
    same = _suite(1.0, _record("test/b.py::test_b", 94.0))
    text = report(
        {"unit": [*same, _record("test/new.py::test_new", new)]},
        {"unit": [*same, _record("test/old.py::test_gone", gone)]},
    )

    assert _rows(text, "Test CPU time")[1]["Growth"] == growth


def test_only_the_ten_files_that_grew_most_are_listed(report) -> None:
    """Growth counts in seconds, whatever the size of the file."""

    def files(grown: int) -> dict[str, list[dict]]:
        tests = [
            _record(
                f"test/f{i:02}.py::test_x", 100.0 * (i % 5 + 1), setup=float(i * grown)
            )
            for i in range(1, 13)
        ]
        return {"unit": _suite(1.0, *tests[::2]), "native": _suite(1.0, *tests[1::2])}

    text = report(files(grown=1), files(grown=0))

    rows = _rows(text, "Test files that grew most")
    assert [(row["File"], row["Lane"]) for row in rows] == [
        (f"`test/f{i:02}.py`", "unit" if i % 2 else "native") for i in range(12, 2, -1)
    ]


@pytest.mark.parametrize(
    ("cpu", "markers", "fields", "advice"),
    [
        (19.9, (), {}, None),
        (20.0, (), {}, "add `medium`"),
        (60.0, (), {}, "add `slow`"),
        (4.9, ("medium",), {}, "remove `medium`"),
        (5.0, ("medium",), {}, None),
        (59.9, ("medium",), {}, None),
        (60.0, ("medium",), {}, "`medium` -> `slow`"),
        (9.9, ("slow",), {}, "remove `slow`, or give it a reason"),
        (10.0, ("slow",), {}, "`slow` -> `medium`, or give it a reason"),
        (15.0, ("slow",), {}, None),
        (1.0, ("slow",), {"marker_reasons": {"slow": "needs the network"}}, None),
        # The marker describes the test body; a shared fixture is not its cost.
        (1.0, (), {"setup": 60.0}, None),
        # The body did not run, or not to its end.
        (0.0, ("slow",), {"outcome": "skipped"}, None),
        (0.0, ("slow",), {"outcome": "xfailed"}, None),
        (0.0, ("medium",), {"outcome": "failed"}, None),
        (60.0, (), {"outcome": "xpassed"}, "add `slow`"),
    ],
)
def test_cost_markers_are_questioned_beyond_a_factor_of_two(
    report, cpu, markers, fields, advice
) -> None:
    text = report({"unit": [_record("test/m.py::test_m", cpu, *markers, **fields)]}, {})

    if advice is None:
        assert text.endswith("None.\n")
    else:
        assert _rows(text, "Cost markers that do not fit") == [
            {"Test": "`test/m.py::test_m`", "CPU s": f"{cpu:.0f}", "Change": advice}
        ]


def test_wrong_cost_markers_are_listed_most_expensive_first(report) -> None:
    text = report(
        {
            "tooling": [_record("test/a.py::test_a", 25.0)],
            "unit_shard_1_of_2": [_record("test/b.py::test_b", 70.0)],
            "unit_shard_2_of_2": [_record("test/c.py::test_c[1|2]", 90.0)],
        },
        {},
    )

    rows = _rows(text, "Cost markers that do not fit")
    assert [row["Test"] for row in rows] == [
        r"`test/c.py::test_c[1\|2]`",
        "`test/b.py::test_b`",
        "`test/a.py::test_a`",
    ]


def test_without_an_earlier_night_the_report_still_lists_tonight(report) -> None:
    text = report({"unit": _suite()}, {})

    assert "No records of an earlier nightly run to compare with." in text
    unit = _rows(text, "Test CPU time")[1]
    assert list(unit.values()) == ["unit", "3", "6", "no complete records", *[""] * 5]
    assert "Test files that grew most" not in text


WHOLE = {
    "unit_shard_1_of_2": _suite(),
    "unit_shard_2_of_2": _suite(file="test/b.py"),
}
LOST = {"unit_shard_1_of_2": _suite()}
BROKE_OFF = {**LOST, "unit_shard_2_of_2": BrokenOff(_suite(file="test/b.py")[:1])}


@pytest.mark.parametrize("part", [LOST, BROKE_OFF], ids=["lost", "broke-off"])
def test_a_lane_without_all_its_records_is_named_and_not_compared(report, part) -> None:
    """The tests that are missing must not read as removed, or a week later as new."""
    text = report(part, WHOLE)

    unit = _rows(text, "Test CPU time")[1]
    assert list(unit.values()) == ["unit", "**no complete records**", *[""] * 7]
    # Neither of the other tables may read as if the lane had been looked at.
    assert text.count("Left out: unit (no complete records).") == 2


def test_a_lane_that_had_lost_a_shard_is_not_compared(report) -> None:
    text = report(WHOLE, LOST)

    lanes = _rows(text, "Test CPU time")
    unit = list(lanes[1].values())
    assert unit == ["unit", "6", "12", "no complete records", *[""] * 5]
    assert lanes[2]["Growth"] == "+0%"
    files, markers = text.split("### Cost markers that do not fit")
    assert "None grew by a second or more." in files
    assert "Left out: unit (no complete records)." in files
    assert "Left out" not in markers


def test_a_night_without_records_says_so(report) -> None:
    text = report(dict.fromkeys(LANES, BrokenOff(_suite())), {"unit": _suite()})

    assert text.endswith("\n\nAll four lanes: no complete records tonight.\n")


# How GitHub runs a step with `shell: bash`.
BASH = ("bash", "--noprofile", "--norc", "-eo", "pipefail", "-c")
# Stands in for the GitHub CLI: lists the runs in runs.json with the asked event
# and conclusion, and copies a run's artefacts. It fails on any other request.
GH = """
import json, os, shutil, subprocess, sys
from pathlib import Path

root = Path(os.environ["FAKE_GITHUB"])
command, arguments = sys.argv[1:3], sys.argv[3:]
if command == ["run", "list"]:
    option = dict(zip(arguments[::2], arguments[1::2]))
    assert option["--workflow"] == "build-publish_to_pypi.yml"
    wanted = (option["--event"], option["--status"])
    runs = json.loads((root / "runs.json").read_text())
    runs = [run for run in runs if (run["event"], run["conclusion"]) == wanted]
    # gh prints an empty line where jq prints null.
    jq = ["jq", "-r", "(" + option["--jq"] + ") // empty"]
    subprocess.run(jq, input=json.dumps(runs), text=True, check=True)
elif command == ["run", "download"]:
    run_id, option = arguments[0], dict(zip(arguments[1::2], arguments[2::2]))
    assert run_id, "no run id"
    for artefact in (root / run_id).glob(option["--pattern"]):
        shutil.copytree(artefact, Path(option["--dir"]) / artefact.name)
else:
    sys.exit("unexpected request")
"""


@pytest.mark.skipif(
    sys.platform == "win32"
    or shutil.which("bash") is None
    or shutil.which("jq") is None,
    reason="Workflow shell steps run under bash + jq on Linux CI",
)
@pytest.mark.parametrize(
    ("ages", "chosen"),
    [
        ((1, 2, 4, 5, 8, 12), 8),
        ((2.5, 3.5), 3.5),
        ((12.5, 13.5), 12.5),
        ((1, 2.5, 13.5, 20), None),
    ],
)
def test_the_job_compares_with_the_green_night_closest_to_a_week_old(
    tmp_path: Path, ages: tuple[float, ...], chosen: float | None
) -> None:
    """Follow the job's own steps on runs of different ages, events and results."""
    now = datetime.now(UTC)
    lanes = {lane: _suite(file=f"test/{lane}.py") for lane in LANES if lane != "unit"}
    lanes |= WHOLE
    _write_night(tmp_path / "this-run", f"{now:%Y-%m-%d}", **lanes)
    runs = [("schedule", "success", age) for age in ages]
    runs += [("schedule", "failure", 7), ("pull_request", "success", 7)]
    listing = []
    for run_id, (event, conclusion, age) in enumerate(runs, start=1):
        start = now - timedelta(days=age)
        _write_night(tmp_path / "github" / str(run_id), f"{start:%Y-%m-%d}", **lanes)
        listing.append({
            "databaseId": run_id,
            "event": event,
            "conclusion": conclusion,
            "createdAt": f"{start:%Y-%m-%dT%H:%M:%SZ}",
        })
    (tmp_path / "github/runs.json").write_text(json.dumps(listing), encoding="utf-8")
    tools = tmp_path / "bin"
    tools.mkdir()
    (tools / "python").symlink_to(sys.executable)
    (tools / "gh").write_text(f"#!{sys.executable}\n{GH}", encoding="utf-8")
    (tools / "gh").chmod(0o755)
    summary = tmp_path / "summary.md"
    env = {
        **os.environ,
        "PATH": f"{tools}{os.pathsep}{os.environ['PATH']}",
        "FAKE_GITHUB": str(tmp_path / "github"),
        "GITHUB_STEP_SUMMARY": str(summary),
    }
    work = tmp_path / "work"

    job = yaml.safe_load(WORKFLOW.read_text(encoding="utf-8"))["jobs"]["cost_markers"]
    for step in job["steps"]:
        action, given = step.get("uses", "").split("@")[0], step.get("with", {})
        if action == "actions/checkout":
            script = Path(given["sparse-checkout"])
            (work / script).parent.mkdir(parents=True)
            (work / script).symlink_to(REPO_ROOT / script)
        elif action == "actions/download-artifact":
            assert set(given) == {"pattern", "path"}
            for artefact in (tmp_path / "this-run").glob(given["pattern"]):
                shutil.copytree(artefact, work / given["path"] / artefact.name)
        elif "run" in step:
            assert step["shell"] == "bash"
            text = subprocess.check_output(
                [*BASH, step["run"]], cwd=work, env=env, encoding="utf-8"
            )

    # The last step writes the report to the log and to the summary.
    assert summary.read_text(encoding="utf-8") == text
    assert f"## Test CPU time on Linux, {now:%Y-%m-%d}\n" in text
    if chosen is None:
        assert "No records of an earlier nightly run to compare with." in text
    else:
        date = now - timedelta(days=chosen)
        assert f"Compared with the nightly run of {date:%Y-%m-%d}." in text
        lanes = _rows(text, "Test CPU time")
        assert [row["Growth"] for row in lanes] == ["+0%"] * 4


def test_nothing_waits_for_the_nightly_table() -> None:
    """The job runs at night and on request, and a failure in it stops nothing."""
    jobs = yaml.safe_load(WORKFLOW.read_text(encoding="utf-8"))["jobs"]
    job = jobs["cost_markers"]

    # After the jobs that leave the records, also when one of them failed.
    assert job["needs"] == ["tooling", "unit", "build_wheels"]
    assert "".join(job["if"].split()) == (
        "!cancelled()&&(github.event_name=='schedule'||(github.event_name=="
        "'workflow_dispatch'&&inputs.cost_markers==true))"
    )
    assert job["continue-on-error"] is True
    # The nightly tracker knows by the name that the job only records.
    assert any(fnmatchcase(job["name"], name) for name in NON_GATING_JOB_PATTERNS)
    assert [
        name for name, other in jobs.items() if "cost_markers" in other.get("needs", [])
    ] == []
    # Reading another run's records needs this permission, and may fail or hang.
    assert job["permissions"] == {"contents": "read", "actions": "read"}
    [fetch] = [step for step in job["steps"] if "GH_TOKEN" in step.get("env", {})]
    assert fetch["continue-on-error"] is True
    assert fetch["timeout-minutes"] < job["timeout-minutes"]
