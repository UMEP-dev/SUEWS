"""Tests for the nightly table of test CPU time (.github/scripts/nightly_test_time.py)."""

from __future__ import annotations

from datetime import UTC, datetime, timedelta
import importlib.util
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys

import pytest
import yaml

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


def _write_night(root: Path, date: str, **artefacts: list[dict]) -> Path:
    """Write one night's artefacts; ``unit_shard_1_of_2=[...]`` is one unit shard."""
    for name, records in artefacts.items():
        lane, _, shard = name.partition("_")
        suffix = f"-{shard.replace('_', '-')}" if shard else ""
        folder = root / f"ci-metrics-{lane}-cp312-manylinux-x86_64{suffix}"
        folder.mkdir(parents=True)
        document = {"generated_at": f"{date}T02:30:00Z", "tests": records}
        (folder / "lane.json").write_text(json.dumps(document), encoding="utf-8")
        (folder / "inventory.json").write_text('{"nodes": []}', encoding="utf-8")
    return root


def _suite(scale: float = 1.0, *extra: dict, file: str = "test/a.py") -> list[dict]:
    """Return three ordinary tests of one file on a runner ``scale`` times as slow."""
    return [_record(f"{file}::test_{i}", i * scale) for i in (1, 2, 3)] + list(extra)


def _rows(report: str, heading: str) -> list[list[str]]:
    """Return the cells of the table below ``heading``, without its two header rows."""
    lines = report.split(heading, 1)[1].splitlines()
    first = next(i for i, line in enumerate(lines) if line.startswith("|"))
    rows = []
    for line in lines[first + 2 :]:
        if not line.startswith("|"):
            break
        rows.append([cell.strip() for cell in line.strip("|").split("|")])
    return rows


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
        },
        {
            "unit_shard_1_of_2": _suite(10.0, file="test/b.py"),
            "unit_shard_2_of_2": _suite(10.0, _record(quick, 0.0)),
        },
    )

    lanes = _rows(text, "Test CPU time")
    assert [row[0] for row in lanes] == list(LANES)
    assert [row[4] for row in lanes] == ["+0%"] * 4
    assert [row[-1] for row in lanes] == ["1.00", "2.00 / 0.50", "1.00", "1.00"]
    assert "None grew by a second or more." in text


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
        _record("test/new.py::test_new", 10.0, setup=2.0),
        _record("test/s.py::test_s", 7.0),
    )
    text = report({"unit": tonight}, {"unit": earlier})

    unit = _rows(text, "Test CPU time")[1]
    # tonight 12 + 12 + 7 = 31; earlier (6 + 4 + 1) x 2 = 22
    assert unit[1:] == [
        "5 -> 5",
        "31",
        "22",
        "**+41%, look into it**",
        "+12",
        "-8",
        "+5",
        "2.00",
    ]
    assert _rows(text, "Test files that grew most") == [
        ["`test/new.py`", "unit", "0 -> 1", "0 -> 12", "+12"],
        ["`test/s.py`", "unit", "1 -> 1", "2 -> 7", "+5"],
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

    assert _rows(text, "Test CPU time")[1][4] == growth


def test_only_the_ten_files_that_grew_most_are_listed(report) -> None:
    grown = [_record(f"test/f{i:02}.py::test_x", float(i)) for i in range(1, 13)]
    text = report(
        {"unit": _suite(1.0, *grown[::2]), "native": _suite(1.0, *grown[1::2])},
        {"unit": _suite(), "native": _suite()},
    )

    files = [row[:2] for row in _rows(text, "Test files that grew most")]
    assert files == [
        [f"`test/f{i:02}.py`", "unit" if i % 2 else "native"] for i in range(12, 2, -1)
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
        # The body did not run.
        (0.0, ("slow",), {"outcome": "skipped"}, None),
        (0.0, ("slow",), {"outcome": "xfailed"}, None),
    ],
)
def test_cost_markers_are_questioned_beyond_a_factor_of_two(
    report, cpu, markers, fields, advice
) -> None:
    text = report({"unit": [_record("test/m.py::test_m", cpu, *markers, **fields)]}, {})

    listed = _rows(text, "Cost markers that do not fit") if advice else []
    assert listed == ([["`test/m.py::test_m`", f"{cpu:.0f}", advice]] if advice else [])
    assert text.endswith("None.\n") == (advice is None)


def test_wrong_cost_markers_are_listed_most_expensive_first(report) -> None:
    text = report(
        {
            "tooling": [_record("test/a.py::test_a", 25.0)],
            "unit_shard_1_of_2": [_record("test/b.py::test_b", 70.0)],
            "unit_shard_2_of_2": [_record("test/c.py::test_c", 90.0)],
        },
        {},
    )

    rows = _rows(text, "Cost markers that do not fit")
    assert [row[0] for row in rows] == [
        f"`test/{name}.py::test_{name}`" for name in "cba"
    ]


def test_without_an_earlier_night_the_report_still_lists_tonight(report) -> None:
    text = report({"unit": _suite()}, {})

    assert "No earlier nightly run to compare with." in text
    unit = ["unit", "3", "6", "no complete records", "", "", "", "", ""]
    assert _rows(text, "Test CPU time")[1] == unit
    assert "Test files that grew most" not in text


def test_a_lane_that_lost_a_shard_is_named_and_not_compared(report) -> None:
    """The tests of a lost shard must not read as removed, or a week later as new."""
    whole = {
        "unit_shard_1_of_2": _suite(),
        "unit_shard_2_of_2": _suite(file="test/b.py"),
    }
    part = {"unit_shard_1_of_2": _suite()}

    unit = _rows(report(part, whole), "Test CPU time")[1]
    assert unit == ["unit", "**no complete records**", *[""] * 7]


def test_a_lane_that_had_lost_a_shard_is_not_compared(report) -> None:
    whole = {
        "unit_shard_1_of_2": _suite(),
        "unit_shard_2_of_2": _suite(file="test/b.py"),
    }
    part = {"unit_shard_1_of_2": _suite()}

    text = report(whole, part)
    lanes = _rows(text, "Test CPU time")
    assert lanes[1] == ["unit", "6", "12", "no complete records", *[""] * 5]
    assert lanes[2][4] == "+0%"
    assert "None grew by a second or more." in text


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
    ("ages", "chosen"), [((1, 2, 4, 6, 9, 12), 6), ((1, 2, 14, 20), None)]
)
def test_the_job_compares_with_the_green_night_closest_to_a_week_old(
    tmp_path: Path, ages: tuple[int, ...], chosen: int | None
) -> None:
    """Run the job's own shell steps on runs of different ages, events and results."""
    now = datetime.now(UTC)
    lanes = {lane: _suite(file=f"test/{lane}.py") for lane in LANES}
    _write_night(tmp_path / "tonight", f"{now:%Y-%m-%d}", **lanes)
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
    (tmp_path / ".github").symlink_to(REPO_ROOT / ".github")
    summary = tmp_path / "summary.md"

    job = yaml.safe_load(WORKFLOW.read_text(encoding="utf-8"))["jobs"]["cost_markers"]
    for script in [step["run"] for step in job["steps"] if "run" in step]:
        subprocess.run(
            ["bash", "--noprofile", "--norc", "-eo", "pipefail", "-c", script],
            cwd=tmp_path,
            env={
                **os.environ,
                "PATH": f"{tools}{os.pathsep}{os.environ['PATH']}",
                "FAKE_GITHUB": str(tmp_path / "github"),
                "GITHUB_STEP_SUMMARY": str(summary),
            },
            check=True,
        )

    text = summary.read_text(encoding="utf-8")
    assert f"## Test CPU time on Linux, {now:%Y-%m-%d}\n" in text
    if chosen is None:
        assert "No earlier nightly run to compare with." in text
    else:
        date = now - timedelta(days=chosen)
        assert f"Compared with the nightly run of {date:%Y-%m-%d}." in text
        assert [row[4] for row in _rows(text, "Test CPU time")] == ["+0%"] * 4


def test_nothing_waits_for_the_nightly_table() -> None:
    """The job runs on nightly runs and on request, and cannot fail a run or a merge."""
    jobs = yaml.safe_load(WORKFLOW.read_text(encoding="utf-8"))["jobs"]
    job = jobs["cost_markers"]

    assert job["continue-on-error"] is True
    assert "github.event_name == 'schedule'" in job["if"]
    assert "pull_request" not in job["if"]
    assert [
        name for name, other in jobs.items() if "cost_markers" in other.get("needs", [])
    ] == []
    # Reading another run's records needs this permission, and may fail or hang.
    assert job["permissions"] == {"contents": "read", "actions": "read"}
    [fetch] = [step for step in job["steps"] if "GH_TOKEN" in step.get("env", {})]
    assert fetch["continue-on-error"] is True
    assert fetch["timeout-minutes"] < job["timeout-minutes"]
