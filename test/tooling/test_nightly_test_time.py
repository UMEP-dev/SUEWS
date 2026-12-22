"""Tests for the nightly table of test CPU time (.github/scripts/nightly_test_time.py)."""

from __future__ import annotations

import importlib.util
import json
from pathlib import Path
import sys

import pytest
import yaml

pytestmark = [pytest.mark.tooling, pytest.mark.contract("C-TOOLING")]

REPO_ROOT = Path(__file__).resolve().parents[2]
SCRIPT = REPO_ROOT / ".github/scripts/nightly_test_time.py"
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


def _suite(scale: float = 1.0, *extra: dict) -> list[dict]:
    """Return three ordinary tests of one file on a runner ``scale`` times as slow."""
    return [_record(f"test/a.py::test_{i}", i * scale) for i in (1, 2, 3)] + list(extra)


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
            lane: _suite()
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
    """The same tests on slower and faster runners show as speed, with no growth."""
    first, slow = _suite(10.0), _suite(20.0)
    second = [_record(f"test/b.py::test_{i}", i * 10.0) for i in (1, 2, 3)]
    fast = [_record(f"test/b.py::test_{i}", i * 5.0) for i in (1, 2, 3)]
    # The clock reads very short tests as nothing or as a full tick; that is no speed.
    quick = "test/a.py::test_quick"
    text = report(
        {"unit_shard_1_of_2": [*slow, _record(quick, 0.1)], "unit_shard_2_of_2": fast},
        {"unit": [*first, *second, _record(quick, 0.0)]},
    )

    unit = _rows(text, "Test CPU time")[1]
    assert unit[0] == "unit"
    assert unit[4] == "+0%"
    assert unit[-1] == "2.00 / 0.50"
    assert "None grew by a second or more." in text


def test_growth_is_split_into_new_removed_and_other_tests(report) -> None:
    """New tests, removed tests and slower old tests add up to the growth of a lane."""
    earlier = _suite(
        1.0, _record("test/old.py::test_gone", 4.0), _record("test/s.py::test_s", 1.0)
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


def test_only_the_ten_files_that_grew_most_are_listed(report) -> None:
    grown = [_record(f"test/f{i:02}.py::test_x", float(i)) for i in range(1, 13)]
    text = report({"unit": _suite(1.0, *grown)}, {"unit": _suite()})

    files = [row[0] for row in _rows(text, "Test files that grew most")]
    assert files == [f"`test/f{i:02}.py`" for i in range(12, 2, -1)]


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
        (14.9, ("slow",), {}, "remove `slow`, or give it a reason"),
        (15.0, ("slow",), {}, None),
        (1.0, ("slow",), {"marker_reasons": {"slow": "needs the network"}}, None),
        (0.0, ("slow",), {"outcome": "skipped"}, None),
    ],
)
def test_cost_markers_are_questioned_beyond_a_factor_of_two(
    report, cpu, markers, fields, advice
) -> None:
    text = report({"unit": [_record("test/m.py::test_m", cpu, *markers, **fields)]}, {})

    listed = _rows(text, "Cost markers that no longer fit") if advice else []
    assert listed == ([["`test/m.py::test_m`", f"{cpu:.0f}", advice]] if advice else [])
    assert text.endswith("None.\n") == (advice is None)


def test_wrong_cost_markers_are_listed_most_expensive_first(report) -> None:
    text = report(
        {
            "tooling": [_record("test/a.py::test_a", 25.0)],
            "unit": [_record("test/b.py::test_b", 90.0)],
        },
        {},
    )

    rows = _rows(text, "Cost markers that no longer fit")
    assert [row[0] for row in rows] == ["`test/b.py::test_b`", "`test/a.py::test_a`"]


def test_without_an_earlier_night_the_report_still_lists_tonight(report) -> None:
    text = report({"unit": _suite()}, {})

    assert "No earlier nightly run to compare with." in text
    assert _rows(text, "Test CPU time")[1] == ["unit", "3", "6", "", "", "", "", "", ""]
    assert "Test files that grew most" not in text


def test_a_lane_without_records_tonight_is_an_error(tmp_path: Path) -> None:
    """A lane that lost its records must not read as a lane that did not grow."""
    _write_night(
        tmp_path, "2026-12-21", tooling=_suite(), unit=_suite(), physics=_suite()
    )

    with pytest.raises(SystemExit, match="No test records for: native"):
        nightly.report(tmp_path, tmp_path / "none")


def test_nothing_waits_for_the_nightly_table() -> None:
    """The job runs on nightly runs and on request, and cannot fail a run or a merge."""
    workflow = REPO_ROOT / ".github/workflows/build-publish_to_pypi.yml"
    jobs = yaml.safe_load(workflow.read_text(encoding="utf-8"))["jobs"]
    job = jobs["cost_markers"]

    assert any(SCRIPT.name in str(step.get("run", "")) for step in job["steps"])
    assert job["continue-on-error"] is True
    assert "github.event_name == 'schedule'" in job["if"]
    assert "pull_request" not in job["if"]
    assert [
        name for name, other in jobs.items() if "cost_markers" in other.get("needs", [])
    ] == []
