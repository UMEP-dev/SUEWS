"""The pytest CI metrics: what a run records, when that is complete, and the merge.

The plugin writes one JSON document per pytest run.  The nightly report, the
core-test guard and the coverage shards read it, so a run that stopped early
must not look complete.  A lane that runs its ``serial`` tests in a second pass
merges the two documents into one (gh#2705).
"""

from __future__ import annotations

from collections.abc import Callable, Iterable
import copy
import hashlib
import json
import os
from pathlib import Path
import runpy
import subprocess
import sys
from typing import Any

import pytest

from scripts.suews import check_core_guard, pytest_ci_metrics, pytest_ci_metrics_merge
from scripts.suews.pytest_ci_metrics import (
    ProcfsSampler,
    runner_hardware,
    summary_lines,
    validate_lane_document,
)

pytestmark = [
    pytest.mark.tooling,
    pytest.mark.os_compat,
    pytest.mark.contract("C-TOOLING"),
]

ROOT = Path(__file__).resolve().parents[2]
COMPLETE = {"complete": True, "reasons": []}
MIB = 1024 * 1024


def result(exit_code: int = 0, **counts: int) -> dict[str, Any]:
    """The ``result`` of a finished run; outcomes not named are zero."""
    names = ("failed", "passed", "skipped", "xfailed", "xpassed")
    return {
        "collection_errors": [],
        "exit_code": exit_code,
        "interrupted": False,
        "outcomes": dict.fromkeys(names, 0) | counts,
        "repeated_nodes": [],
        "workers_lost": [],
    }


def inventory(nodes: Iterable[str]) -> dict[str, Any]:
    """The number of tests and the hash of their sorted names."""
    names = sorted(nodes)
    return {
        "node_count": len(names),
        "node_id_sha256": hashlib.sha256("\n".join(names).encode()).hexdigest(),
    }


def seconds_of(document: dict[str, Any]) -> dict[str, float]:
    """The duration of each phase of the session."""
    return {
        name: phase["duration_seconds"] for name, phase in document["phases"].items()
    }


# --- what a run records -----------------------------------------------------


def run_pytest(
    directory: Path, *arguments: str, name: str = "metrics"
) -> tuple[subprocess.CompletedProcess[str], dict[str, Any]]:
    """Run pytest in ``directory`` under the plugin; return the run and its document.

    Installed plugins are not loaded: most of the time these tests take is the
    start-up of the inner interpreters.  Only a run in one process has a step
    summary to write to, as on a runner; the others run as on a desk.
    """
    environment = os.environ | {
        "PYTHONPATH": str(ROOT),
        "PYTEST_DISABLE_PLUGIN_AUTOLOAD": "1",
        "SUEWS_CI_METRICS": str(directory / f"{name}.json"),
        "GITHUB_STEP_SUMMARY": str(directory / f"{name}.md"),
    }
    plugins = ["no:cacheprovider", "scripts.suews.pytest_ci_metrics"]
    if "-n" in arguments:
        plugins.append("xdist.plugin")
        del environment["GITHUB_STEP_SUMMARY"]
    run = subprocess.run(
        [
            *(sys.executable, "-m", "pytest", "--confcutdir", str(directory)),
            *(part for plugin in plugins for part in ("-p", plugin)),
            *("-o", "markers=slow\nserial", *arguments),
        ],
        cwd=directory,
        env=environment,
        check=False,
        capture_output=True,
        text=True,
    )
    document = json.loads((directory / f"{name}.json").read_text(encoding="utf-8"))
    assert run.returncode == document["result"]["exit_code"], run.stdout + run.stderr
    return run, document


def assert_peak(measurement: dict[str, Any]) -> None:
    """A process knows its own peak memory on every platform, in bytes."""
    windows = sys.platform == "win32"
    assert measurement == {
        "available": True,
        "method": "win32-peak-working-set" if windows else "getrusage-ru-maxrss",
        "reason": None,
        "status": "sampled",
        "unit": "bytes",
        "value": measurement["value"],
    }
    assert 4 * MIB <= measurement["value"] <= 4096 * MIB


def assert_resources(resources: dict[str, Any]) -> None:
    """The process tree is measured on Linux; elsewhere the document says why not."""
    linux = sys.platform.startswith("linux")
    assert resources["sample_interval_seconds"] > 0
    assert (resources["sample_count"] > 0) is linux
    assert_peak(resources["controller_peak_rss_bytes"])
    for name, unit in (
        ("process_tree_cpu_seconds", "seconds"),
        ("process_tree_peak_rss_bytes", "bytes"),
    ):
        measurement = resources[name]
        assert (measurement["unit"], measurement["available"]) == (unit, linux)
        if linux:
            assert measurement["value"] > 0
            assert measurement["method"] == "linux-procfs-sampling"
            assert (measurement["status"], measurement["reason"]) == ("sampled", None)
        else:
            assert (measurement["value"], measurement["method"]) == (None, None)
            assert measurement["status"] == "unavailable" and measurement["reason"]


SAMPLE = """\
import tempfile
import warnings

import pytest


@pytest.mark.slow(reason="probe the recorded reason")
def test_burn():
    # Enough arithmetic to register on the 10 ms clock of os.times().
    assert sum(range(10_000_000)) > 0


def test_pass():
    pass


def test_skip():
    pytest.skip("probe")


def test_warn():
    for name, address, last in (("tmp-a", "0x123abc", 0), ("tmp-b", "0x987def", 9)):
        warnings.warn(
            f"missing {tempfile.gettempdir()}/{name}/forcing.csv at {address} "
            f"for 123e4567-e89b-12d3-a456-42661417400{last}"
        )
"""


@pytest.mark.smoke
@pytest.mark.e2e
def test_a_run_records_its_tests_times_and_warnings(tmp_path: Path) -> None:
    """The document describes the run, and the step summary shows it as a table."""
    (tmp_path / "test_sample.py").write_text(SAMPLE, encoding="utf-8")

    _, document = run_pytest(tmp_path)

    nodes = [
        f"test_sample.py::test_{name}" for name in ("burn", "pass", "skip", "warn")
    ]
    assert document["schema_version"] == 2
    assert document["certification"] == COMPLETE
    assert document["result"] == result(passed=3, skipped=1)
    assert document["inventory"] == inventory(nodes)
    assert document["environment"]["hardware"] == runner_hardware()
    assert document["execution"] == {
        "effective_worker_count": 1,
        "worker_finish_skew_seconds": 0.0,
        "worker_tail_over_median_seconds": 0.0,
        "workers": [],
        "xdist": False,
    }
    assert_resources(document["resources"])

    records = {record["node_id"]: record for record in document["tests"]}
    assert list(records) == nodes
    for record in records.values():
        assert (record["cpu_method"], record["teardown_finished"]) == ("os.times", True)
        for name in ("cpu_seconds", "wall_seconds"):
            phases = [record[name][phase] for phase in ("setup", "call", "teardown")]
            assert min(phases) >= 0
            assert record[name]["total"] == pytest.approx(sum(phases), abs=1e-5)
    burn, plain, skipped, _ = records.values()
    assert burn["markers"] == ["slow"]
    assert burn["marker_reasons"] == {"slow": "probe the recorded reason"}
    assert (plain["markers"], plain["marker_reasons"]) == ([], {})
    assert (plain["outcome"], skipped["outcome"]) == ("passed", "skipped")
    # The arithmetic runs in the test itself, not while it is set up.
    assert burn["cpu_seconds"]["call"] > burn["cpu_seconds"]["setup"]

    seconds = seconds_of(document)
    assert set(seconds) == {"collection", "session", "tests"}
    in_tests = sum(record["wall_seconds"]["total"] for record in records.values())
    assert 0 < in_tests <= seconds["tests"] + 1e-4
    assert 0 < seconds["collection"] <= seconds["session"] - seconds["tests"] + 1e-4

    # Paths, addresses and identifiers that differ between runs do not split a group.
    (warning,) = document["warnings"]
    message = "missing <temp>/forcing.csv at 0x<address> for <uuid>"
    fingerprint = hashlib.sha256(f"UserWarning\n{message}".encode()).hexdigest()
    assert "/tmp-a/forcing.csv at 0x123abc" in warning["message"]
    assert warning == {
        "category": "UserWarning",
        "count": 2,
        "fingerprint": fingerprint,
        "message": warning["message"],
        "normalised_message": message,
    }

    summary = (tmp_path / "metrics.md").read_text(encoding="utf-8").splitlines()
    assert summary == summary_lines(document)[:-1]
    assert "| Effective workers | 1 |" in summary
    assert "| Max worker peak RSS | none |" in summary
    assert f"- 2 x UserWarning: {warning['message']} (`{fingerprint[:12]}`)" in summary


@pytest.mark.e2e
def test_each_xdist_worker_records_its_share(tmp_path: Path) -> None:
    """Which tests a worker ran, until when, and how far apart the workers finished."""
    (tmp_path / "test_sample.py").write_text(
        """\
import time

import pytest


@pytest.mark.parametrize("case", range(8))
def test_wait(case):
    time.sleep(0.05)
""",
        encoding="utf-8",
    )

    _, document = run_pytest(tmp_path, "-n", "2", "--dist", "worksteal")

    nodes = [f"test_sample.py::test_wait[{case}]" for case in range(8)]
    assert document["certification"] == COMPLETE
    assert document["inventory"] == inventory(nodes)
    assert_resources(document["resources"])
    execution = document["execution"]
    assert (execution["xdist"], execution["effective_worker_count"]) == (True, 2)
    workers = execution["workers"]
    assert [worker["worker_id"] for worker in workers] == ["gw0", "gw1"]
    assert sorted(node for worker in workers for node in worker["node_ids"]) == nodes
    for worker in workers:
        assert worker.items() >= inventory(worker["node_ids"]).items()
        assert worker["busy_duration_seconds"] >= 0.05 * worker["node_count"] > 0
        assert_peak(worker["peak_rss_bytes"])
    first, last = sorted(worker["finished_at_seconds"] for worker in workers)
    assert 0 < first <= last <= seconds_of(document)["tests"] + 1e-4
    assert execution["worker_finish_skew_seconds"] == round(last - first, 6)
    tail = round(last - (first + last) / 2, 6)
    assert execution["worker_tail_over_median_seconds"] == tail

    assert [record["node_id"] for record in document["tests"]] == nodes
    for record in document["tests"]:
        assert (record["outcome"], record["markers"]) == ("passed", ["parametrize"])
        # Waiting takes wall time but no CPU time.  The CPU clock of Windows moves
        # in steps of 1/64 s, so a test may be charged one step it did not use.
        wall, cpu = record["wall_seconds"]["call"], record["cpu_seconds"]["call"]
        assert wall >= 0.05
        assert cpu <= wall + 1 / 64


def test_the_sampler_adds_up_the_process_tree(tmp_path: Path) -> None:
    """The peak is the whole tree at one moment; CPU time outlives its process."""

    def process(
        pid: int, *children: int, started: int = 1, ticks: tuple[int, int], pages: int
    ) -> None:
        """Write the two files the sampler reads for one process."""
        fields = ["0"] * 22
        fields[11:13] = map(str, ticks)
        fields[19], fields[21] = str(started), str(pages)
        tasks = tmp_path / f"{pid}/task/{pid}"
        tasks.mkdir(parents=True, exist_ok=True)
        (tasks / "children").write_text(" ".join(map(str, children)), encoding="utf-8")
        (tmp_path / f"{pid}/stat").write_text(
            f"{pid} (worker (with) spaces) {' '.join(fields)}\n", encoding="utf-8"
        )

    process(100, 101, 102, ticks=(60, 40), pages=10)
    process(101, 103, ticks=(50, 0), pages=20)
    process(102, ticks=(0, 25), pages=30)
    process(103, ticks=(75, 0), pages=40)
    sampler = ProcfsSampler(0.25, proc_root=tmp_path)
    sampler.supported, sampler.root_pid = True, 100
    sampler.clock_ticks, sampler.page_size = 100.0, 4096

    sampler._sample()
    measured = sampler.measurements()
    assert measured["process_tree_cpu_seconds"]["value"] == pytest.approx(2.5)
    # The child of 101 has gone, and 102 is now another process.
    process(100, 101, 102, ticks=(160, 40), pages=10)
    process(101, ticks=(50, 0), pages=20)
    process(102, started=2, ticks=(10, 0), pages=30)
    sampler._sample()

    measured = sampler.measurements()
    assert measured["sample_count"] == 2
    assert measured["process_tree_cpu_seconds"]["value"] == pytest.approx(3.6)
    assert measured["process_tree_peak_rss_bytes"]["value"] == 100 * 4096


@pytest.mark.parametrize(
    ("files", "cpu_model", "vendor", "product"),
    [
        (
            {
                "cpuinfo": "processor\t: 0\nmodel name\t: AMD EPYC 7763\n\n"
                "processor\t: 1\nmodel name\t: Another\n",
                "sys_vendor": "Microsoft Corporation\n",
                "product_name": "Virtual Machine\n",
            },
            *("AMD EPYC 7763", "Microsoft Corporation", "Virtual Machine"),
        ),
        # Many ARM kernels name no model.
        ({"cpuinfo": "processor\t: 0\nCPU part\t: 0xd0c\n"}, None, None, None),
        ({}, None, None, None),
    ],
    ids=["x86", "arm", "nothing readable"],
)
def test_a_linux_runner_is_described_from_its_files(
    tmp_path: Path,
    files: dict[str, str],
    cpu_model: str | None,
    vendor: str | None,
    product: str | None,
) -> None:
    """What the machine does not say is ``None``."""
    for name, text in files.items():
        (tmp_path / name).write_text(text, encoding="utf-8")

    assert runner_hardware(
        platform_name="linux", proc_root=tmp_path, dmi_root=tmp_path
    ) == {
        "cpu_model": cpu_model,
        "logical_cpus": os.cpu_count(),
        "machine_product": product,
        "machine_vendor": vendor,
    }


def test_a_windows_runner_is_described_in_plain_text(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """The name is single-spaced ASCII of at most 120 characters."""
    monkeypatch.setenv(
        "PROCESSOR_IDENTIFIER", "Intel64  Family 6\tModel 106 \u00ae" + "x" * 300
    )

    model = runner_hardware(platform_name="win32")["cpu_model"]

    assert model == "Intel64 Family 6 Model 106 ?".ljust(120, "x")


@pytest.mark.parametrize(
    ("answer", "expected"),
    [
        (subprocess.CompletedProcess([], 0, b"Odd \xff chip\n"), "Odd ? chip"),
        (subprocess.CompletedProcess([], 1, b"Apple M2 Pro\n"), None),
        (FileNotFoundError("sysctl"), None),
        (subprocess.TimeoutExpired("sysctl", 5), None),
    ],
    ids=["odd byte", "refused", "no sysctl", "no answer"],
)
def test_a_macos_runner_is_described_or_not_but_never_fails(
    monkeypatch: pytest.MonkeyPatch, answer: Any, expected: str | None
) -> None:
    """The probe runs as the session ends; an error there would lose the document."""

    def run(
        command: list[str], *, capture_output: bool, timeout: float, **_: Any
    ) -> Any:
        assert command == ["sysctl", "-n", "machdep.cpu.brand_string"]
        assert capture_output and 0 < timeout <= 10
        if isinstance(answer, Exception):
            raise answer
        return answer

    monkeypatch.setattr(subprocess, "run", run)

    assert runner_hardware(platform_name="darwin")["cpu_model"] == expected


@pytest.mark.parametrize(
    ("environment", "expected"),
    [
        (
            {"hardware": {"cpu_model": "Xeon(R) [x] <br> a|b", "logical_cpus": 4}},
            r"Xeon\(R\) \[x\] \<br\> a\|b (4 logical)",
        ),
        ({"hardware": {}}, "unknown (logical CPU count unknown)"),
        # Documents written before #2677 say nothing about the hardware.
        ({}, "unknown (logical CPU count unknown)"),
    ],
    ids=["markup", "nothing known", "no hardware"],
)
def test_the_summary_shows_the_processor_as_plain_text(
    environment: dict[str, Any], expected: str
) -> None:
    """A processor name cannot add markup to the table."""
    assert pytest_ci_metrics._hardware_summary(environment) == expected


# --- when a document is complete --------------------------------------------

FINE = """\
import pytest


@pytest.mark.parametrize("case", range(2))
def test_fine(case):
    pass
"""

TWICE = "collected 2 times; 2 setup reports; 2 call reports; 2 teardown reports"


@pytest.mark.e2e
@pytest.mark.parametrize(
    ("source", "arguments", "status", "reasons"),
    [
        (
            "import not_a_module\n",
            ("-n", "2"),
            1,
            [
                "collection errors (1): test_sample.py: ModuleNotFoundError: "
                "No module named 'not_a_module'"
            ],
        ),
        (
            """\
import pytest


@pytest.fixture
def interrupts():
    yield
    raise KeyboardInterrupt


def test_last(interrupts):
    pass
""",
            ("-n", "0"),
            2,
            [
                "result.exit_code is 2",
                "the session was interrupted",
                "tests whose teardown report was never logged (1): "
                "test_sample.py::test_last",
            ],
        ),
        (
            "import os\n\n\ndef test_crash():\n    os._exit(1)\n",
            ("-n", "2"),
            1,
            [
                "exit status 1 with no failed test and no collection error recorded",
                "workers lost (1): gw",
                "tests without a terminal outcome (1): test_sample.py::test_crash",
                "tests whose teardown report was never logged (1): "
                "test_sample.py::test_crash",
            ],
        ),
        (
            "",
            ("-n", "2", "--keep-duplicates", "test_fine.py", "test_fine.py"),
            0,
            [
                "nodes collected or reported more than once (2): "
                f"test_fine.py::test_fine[0]: {TWICE}; "
                f"test_fine.py::test_fine[1]: {TWICE}"
            ],
        ),
    ],
    ids=["import error", "interruption", "crashed worker", "file named twice"],
)
def test_a_run_that_did_not_finish_is_never_certified(
    tmp_path: Path,
    source: str,
    arguments: tuple[str, ...],
    status: int,
    reasons: list[str],
) -> None:
    """Beside tests that pass, what went wrong shows only in the document's reasons."""
    (tmp_path / "test_fine.py").write_text(FINE, encoding="utf-8")
    (tmp_path / "test_sample.py").write_text(source, encoding="utf-8")

    run, document = run_pytest(tmp_path, *arguments)

    assert run.returncode == status, run.stdout + run.stderr
    assert document["certification"]["complete"] is False
    found = document["certification"]["reasons"]
    assert len(found) == len(reasons), found
    assert all(map(str.startswith, found, reasons)), found


ENDINGS = """\
import unittest

import pytest


@pytest.fixture
def broken():
    raise RuntimeError


@pytest.fixture
def broken_afterwards():
    yield
    raise RuntimeError


def test_setup_fails(broken):
    pass


def test_teardown_fails(broken_afterwards):
    pass


@pytest.mark.skip
def test_skipped():
    pass


@pytest.mark.xfail
def test_known_failure():
    assert False


@pytest.mark.xfail
def test_known_failure_passes():
    pass


class TestParts(unittest.TestCase):
    def test_one_part_fails(self):
        for case in range(2):
            with self.subTest(case=case):
                self.assertEqual(case, 0)

    def test_all_parts_pass(self):
        for case in range(2):
            with self.subTest(case=case):
                pass


def test_fixture_part_fails(subtests):
    for case in range(2):
        with subtests.test(case=case):
            assert case == 0
"""


@pytest.mark.e2e
@pytest.mark.skipif(
    not hasattr(pytest, "SubtestReport"), reason="pytest 9 reports subtests"
)
@pytest.mark.parametrize("workers", ["0", "2"])
def test_a_finished_run_is_certified_however_its_tests_ended(
    tmp_path: Path, workers: str
) -> None:
    """Each test ends once, as pytest counts it; a part of a test is not a repeat."""
    (tmp_path / "test_sample.py").write_text(ENDINGS, encoding="utf-8")

    _, document = run_pytest(tmp_path, "-n", workers)

    outcomes = {
        record["node_id"].rpartition("::")[2]: record["outcome"]
        for record in document["tests"]
    }
    assert outcomes == {
        "test_all_parts_pass": "passed",
        "test_fixture_part_fails": "failed",
        "test_known_failure": "xfailed",
        "test_known_failure_passes": "xpassed",
        "test_one_part_fails": "failed",
        "test_setup_fails": "failed",
        "test_skipped": "skipped",
        "test_teardown_fails": "failed",
    }
    assert document["result"] == result(
        1, failed=4, passed=1, skipped=1, xfailed=1, xpassed=1
    )
    assert document["certification"] == COMPLETE


def lane_document(*nodes: str, exit_code: int = 0) -> dict[str, Any]:
    """The document of a finished pass; with exit status 1 its first test failed."""
    failed = int(exit_code == 1)
    seconds = {"setup": 0.01, "call": 0.1, "teardown": 0.01, "total": 0.12}
    measured = pytest_ci_metrics._available
    document = {
        "schema_version": 2,
        "generated_at": "2026-12-07T00:00:00Z",
        "environment": {"hardware": {"cpu_model": "Fixture CPU", "logical_cpus": 4}},
        "result": result(exit_code, failed=failed, passed=len(nodes) - failed),
        "phases": {
            "collection": {"duration_seconds": 0.5},
            "session": {"duration_seconds": 2.0},
            "tests": {"duration_seconds": 1.25},
        },
        "inventory": inventory(nodes),
        "execution": {
            "effective_worker_count": 1,
            "worker_finish_skew_seconds": 0.0,
            "worker_tail_over_median_seconds": 0.0,
            "workers": [],
            "xdist": False,
        },
        "resources": {
            "sample_count": 3,
            "sample_interval_seconds": 0.25,
            "process_tree_cpu_seconds": measured("seconds", 1.5),
            "process_tree_peak_rss_bytes": measured("bytes", 300 * MIB),
            "controller_peak_rss_bytes": measured("bytes", 100 * MIB),
        },
        "tests": [
            {
                "cpu_method": "os.times",
                "cpu_seconds": dict(seconds),
                "marker_reasons": {},
                "markers": [],
                "node_id": node,
                "outcome": "failed" if index < failed else "passed",
                "teardown_finished": True,
                "wall_seconds": dict(seconds),
            }
            for index, node in enumerate(nodes)
        ],
        "warnings": [],
    }
    document["certification"] = pytest_ci_metrics.certification(document)
    return document


DROP = object()
PARALLEL = lane_document("a.py::t1")
SERIAL = lane_document("b.py::t2")
EMPTY = lane_document(exit_code=5)
WARNING = {
    "category": "UserWarning",
    "count": 1,
    "fingerprint": "f",
    "message": "m",
    "normalised_message": "m",
}


def edited(document: dict[str, Any], path: str, value: Any) -> dict[str, Any]:
    """A copy of ``document`` with the field at the dotted ``path`` set or dropped."""
    document = copy.deepcopy(document)
    *parents, name = path.split(".")
    place: Any = document
    for parent in parents:
        place = place[int(parent) if isinstance(place, list) else parent]
    if value is DROP:
        del place[name]
    else:
        place[name] = value
    return document


@pytest.mark.parametrize(
    ("path", "value", "reason"),
    [
        ("kind", "wheel-job-ci-metrics", "a top-level kind ('wheel-job-ci-metrics')"),
        ("schema_version", 3, "schema_version is 3"),
        ("generated_at", DROP, "missing generated_at"),
        ("generated_at", None, "generated_at is None"),
        ("result", DROP, "missing result"),
        ("result.exit_code", False, "result.exit_code is False"),
        ("result.exit_code", 2, "result.exit_code is 2"),
        ("result.exit_code", 5, "exit status 5 (no tests) beside 1 collected tests"),
        ("result.exit_code", 1, "exit status 1 with no failed test and no collection"),
        ("result.outcomes", DROP, "missing result.outcomes"),
        ("result.outcomes.passed", True, "result.outcomes is"),
        ("result.outcomes.passed", 1.0, "result.outcomes is"),
        ("result.outcomes.skipped", -1, "result.outcomes is"),
        ("result.outcomes.error", 1, "result.outcomes is"),
        ("result.outcomes.passed", 2, "the per-test outcomes"),
        ("result.interrupted", DROP, "missing result.interrupted"),
        ("result.interrupted", True, "the session was interrupted"),
        ("result.collection_errors", [{}], "result.collection_errors is [{}]"),
        (
            "result.collection_errors",
            [{"node_id": "b.py", "reason": "ImportError"}],
            "collection errors (1): b.py: ImportError",
        ),
        ("result.workers_lost", DROP, "missing result.workers_lost"),
        ("result.workers_lost", [{}], "result.workers_lost is [{}]"),
        (
            "result.workers_lost",
            [{"worker_id": "gw1", "error": "Not properly terminated"}],
            "workers lost (1): gw1: Not properly terminated",
        ),
        ("result.repeated_nodes", DROP, "missing result.repeated_nodes"),
        (
            "result.repeated_nodes",
            [{"node_id": "a.py::t1"}],
            "result.repeated_nodes is",
        ),
        (
            "result.repeated_nodes",
            [{"node_id": "a.py::t1", "detail": "2 call reports"}],
            "nodes collected or reported more than once (1): a.py::t1: 2 call reports",
        ),
        ("phases.tests", DROP, "missing phases.tests"),
        ("phases.setup", {"duration_seconds": 0.5}, "phases has keys ['collection',"),
        (
            "phases.session.duration_seconds",
            -1,
            "phases.session.duration_seconds is -1",
        ),
        # An integer too large for a float.
        ("phases.session.duration_seconds", 10**400, "phases.session.duration_seconds"),
        ("inventory.node_count", True, "inventory.node_count is True"),
        ("inventory.node_count", 1.0, "inventory.node_count is 1.0"),
        ("inventory.node_count", 2, "the per-test records (1 tests) do not reproduce"),
        ("inventory.node_id_sha256", "0", "the per-test records (1 tests) do not rep"),
        ("execution.effective_worker_count", True, "execution.effective_worker_count"),
        ("execution.worker_finish_skew_seconds", "0", "execution.worker_finish_skew_s"),
        ("execution.xdist", 0, "execution.xdist is 0"),
        ("execution.workers", [{}], "execution.workers is [{}]"),
        ("execution.serial_pass", {}, "missing execution.serial_pass.node_count"),
        ("execution.serial_pass", {}, "missing execution.serial_pass.session_seconds"),
        ("resources.sample_count", 3.0, "resources.sample_count is 3.0"),
        (
            "resources.process_tree_cpu_seconds",
            None,
            "resources.process_tree_cpu_seconds",
        ),
        (
            "resources.process_tree_peak_rss_bytes",
            {},
            "resources.process_tree_peak_rss",
        ),
        (
            "resources.controller_peak_rss_bytes.value",
            None,
            "resources.controller_peak",
        ),
        ("environment", DROP, "missing environment"),
        ("environment.hardware.cpu_model", 7, "environment.hardware.cpu_model is 7"),
        ("environment.hardware.logical_cpus", "4", "environment.hardware.logical_cpus"),
        ("warnings", [{"count": 1}], "warnings is [{'count': 1}]"),
        ("warnings", [WARNING | {"count": True}], "warnings is"),
        ("tests", {}, "tests is {}"),
        ("tests", [7], "per-test records that are not JSON objects (1): tests[0]"),
        ("tests", PARALLEL["tests"] * 2, "node ids repeated in the per-test records"),
        ("tests.0.node_id", "", "tests without a valid node_id (1): tests[0]"),
        ("tests.0.outcome", DROP, "tests without a terminal outcome (1): a.py::t1"),
        ("tests.0.teardown_finished", False, "tests whose teardown report was never"),
        ("tests.0.cpu_seconds.setup", DROP, "tests without a valid cpu_seconds (1): a"),
        ("tests.0.cpu_seconds.teardown", DROP, "tests without a valid cpu_seconds (1)"),
        ("tests.0.cpu_seconds.total", DROP, "tests without a valid cpu_seconds (1): a"),
        ("tests.0.wall_seconds", DROP, "tests without a valid wall_seconds (1): a"),
        ("tests.0.wall_seconds.call", "0.1", "tests without a valid wall_seconds (1)"),
        ("tests.0.markers", "slow", "tests without a valid markers (1): a.py::t1"),
        ("tests.0.marker_reasons", [], "tests without a valid marker_reasons (1): a"),
    ],
)
def test_a_document_with_one_wrong_field_is_not_complete(
    path: str, value: Any, reason: str
) -> None:
    """Each field a reader needs has its type, and the counts agree with the tests."""
    assert validate_lane_document(PARALLEL) == []

    reasons = validate_lane_document(edited(PARALLEL, path, value))

    assert any(text.startswith(reason) for text in reasons), reasons


# --- merging a lane's two passes (gh#2705) ----------------------------------

MERGE_SCRIPT = ROOT / "scripts/suews/pytest_ci_metrics_merge.py"


def merge_paths(directory: Path) -> list[Path]:
    """The merge's two outputs, then the parallel and the serial pass."""
    names = ("merged.json", "merged.md", "parallel.json", "serial.json")
    return [directory / name for name in names]


def write(path: Path, payload: Any) -> None:
    """Write ``payload`` as JSON, text as it is, and nothing for ``None``."""
    if payload is not None:
        text = payload if isinstance(payload, str) else json.dumps(payload)
        path.write_text(text, encoding="utf-8")


def merge_arguments(paths: list[Path], statuses: tuple[Any, Any] = (0, 0)) -> list[str]:
    """The command line of a merge, with the exit statuses pytest was seen to return."""
    output, summary, parallel, serial = map(str, paths)
    return [
        *("merge", "--output", output, "--summary-output", summary),
        *("--parallel-status", str(statuses[0]), "--serial-status", str(statuses[1])),
        *(parallel, serial),
    ]


@pytest.fixture(scope="module")
def split(tmp_path_factory: pytest.TempPathFactory) -> dict[str, Any]:
    """One selection as a single pass, and as the two passes a lane runs and merges."""
    root = tmp_path_factory.mktemp("split")
    (root / "test_split.py").write_text(
        """\
import warnings

import pytest


@pytest.mark.parametrize("case", range(4))
def test_light(case):
    warnings.warn("shared warning")


def test_light_fails():
    assert False


@pytest.mark.serial
def test_heavy():
    warnings.warn("shared warning")


@pytest.mark.serial
def test_heavy_skipped():
    pytest.skip("probe")
""",
        encoding="utf-8",
    )
    runs: dict[str, Any] = {"root": root}
    for name, *arguments in (
        ("single", "-n", "2"),
        ("parallel", "-m", "not serial", "-n", "2", "--dist", "worksteal"),
        ("serial", "-m", "serial", "-n", "0"),
        ("empty", "-m", "serial and not serial", "-n", "0"),
    ):
        _, runs[name] = run_pytest(root, *arguments, name=name)

    # Named as a source lane names it, so the lane's readers find it.
    lane = root / "lanes/ci-metrics-unit-cp312-manylinux-x86_64"
    lane.mkdir(parents=True)
    paths = merge_paths(root)
    paths[0] = lane / "unit-cp312-manylinux-x86_64.json"
    run = subprocess.run(
        [sys.executable, str(MERGE_SCRIPT), *merge_arguments(paths, (1, 0))],
        env=os.environ | {"GITHUB_STEP_SUMMARY": str(root / "step-summary.md")},
        check=False,
        capture_output=True,
        text=True,
    )
    assert run.returncode == 0, run.stdout + run.stderr
    runs["merged"] = json.loads(paths[0].read_text(encoding="utf-8"))
    return runs


@pytest.mark.e2e
def test_two_merged_passes_report_what_one_pass_would(split: dict[str, Any]) -> None:
    """The tests, results and warnings of both; the workers are the parallel pass's."""
    merged, serial = split["merged"], split["serial"]

    assert merged["certification"] == COMPLETE
    for name in ("schema_version", "inventory", "result", "warnings"):
        assert merged[name] == split["single"][name], name
    assert merged["result"] == result(1, failed=1, passed=5, skipped=1)
    assert merged["warnings"][0]["count"] == 5
    both = split["parallel"]["tests"] + serial["tests"]
    assert merged["tests"] == sorted(both, key=lambda record: record["node_id"])
    assert merged["execution"] == split["parallel"]["execution"] | {
        "serial_pass": {
            "effective_worker_count": 1,
            "exit_code": 0,
            "node_count": 2,
            "session_seconds": seconds_of(serial)["session"],
            "tests_seconds": seconds_of(serial)["tests"],
            "xdist": False,
        }
    }
    assert_resources(merged["resources"])
    # The caller publishes the table; the command only writes it beside the document.
    summary = (split["root"] / "merged.md").read_text(encoding="utf-8")
    assert summary == "\n".join(summary_lines(merged))
    assert not (split["root"] / "step-summary.md").exists()


@pytest.mark.e2e
def test_the_readers_of_a_lane_take_every_test_of_a_merged_document(
    split: dict[str, Any],
) -> None:
    """The core-test guard and the nightly report see the seven tests of both passes."""
    tests = split["merged"]["tests"]
    outcomes = {record["node_id"]: record["outcome"] for record in tests}
    assert len(outcomes) == 7

    (lane,) = (split["root"] / "lanes").iterdir()
    lanes = check_core_guard.load_lanes(lane, check_core_guard.Report())
    assert lanes == {("unit", "cp312"): {(1, 1): outcomes}}

    nightly = runpy.run_path(str(ROOT / ".github/scripts/nightly_test_time.py"))
    night, _ = nightly["read_night"](lane.parent)
    (records,) = night["unit"]
    assert {node: test["outcome"] for node, test in records.items()} == outcomes
    assert set(nightly["compare_lane"]([records], [records]).tonight) == set(outcomes)
    assert nightly["marker_rows"](night) == []


@pytest.mark.e2e
def test_a_serial_pass_without_tests_adds_only_its_time(split: dict[str, Any]) -> None:
    """A lane without serial tests keeps the result of its parallel pass."""
    parallel, empty = split["parallel"], split["empty"]
    assert empty["result"] == result(5)

    merged = pytest_ci_metrics_merge.merge_serial_pass(parallel, empty)

    for name in ("tests", "inventory", "result", "warnings"):
        assert merged[name] == parallel[name], name
    before, extra = seconds_of(parallel), seconds_of(empty)
    for name, seconds in seconds_of(merged).items():
        assert seconds == pytest.approx(before[name] + extra[name], abs=1e-5)


def test_a_merged_document_adds_up_its_passes(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    """Times and counts add, a peak is the larger one, unknown fields stay behind."""
    measured = pytest_ci_metrics._available
    workers = {
        "effective_worker_count": 2,
        "worker_finish_skew_seconds": 0.25,
        "worker_tail_over_median_seconds": 0.125,
        "workers": [
            {"worker_id": "gw0", "peak_rss_bytes": measured("bytes", 150 * MIB)},
            {"worker_id": "gw1", "peak_rss_bytes": measured("bytes", 250 * MIB)},
        ],
        "xdist": True,
    }
    parallel = lane_document("a.py::t1", "c.py::t3")
    parallel["execution"] = workers | {"unknown": 1}
    parallel["warnings"] = [WARNING | {"count": 2}]
    parallel["unknown"] = parallel["tests"][0]["unknown"] = 1
    serial = lane_document("b.py::t2")
    serial["resources"]["process_tree_peak_rss_bytes"]["value"] = 200 * MIB
    serial["resources"]["controller_peak_rss_bytes"]["value"] = 180 * MIB
    other = WARNING | {"message": "n", "normalised_message": "n", "fingerprint": "e"}
    serial["warnings"] = [other, WARNING]
    paths = merge_paths(tmp_path)
    write(paths[2], parallel)
    write(paths[3], serial)

    status = pytest_ci_metrics_merge.main(merge_arguments(paths))

    assert status == 0
    assert capsys.readouterr().out == (
        "merged the serial pass (1 tests, exit status 0) with the parallel pass into "
        f"{paths[0]} (3 tests in all)\n"
    )
    merged = json.loads(paths[0].read_text(encoding="utf-8"))
    expected = lane_document("a.py::t1", "b.py::t2", "c.py::t3")
    expected["generated_at"] = merged["generated_at"]
    for name, seconds in (("collection", 1.0), ("session", 4.0), ("tests", 2.5)):
        expected["phases"][name]["duration_seconds"] = seconds
    expected["execution"] = workers | {
        "serial_pass": {
            "effective_worker_count": 1,
            "exit_code": 0,
            "node_count": 1,
            "session_seconds": 2.0,
            "tests_seconds": 1.25,
            "xdist": False,
        }
    }
    expected["resources"]["sample_count"] = 6
    expected["resources"]["process_tree_cpu_seconds"]["value"] = 3.0
    expected["resources"]["controller_peak_rss_bytes"]["value"] = 180 * MIB
    expected["warnings"] = [WARNING | {"count": 3}, other]
    assert merged == expected
    assert paths[1].read_text(encoding="utf-8").splitlines() == [
        "## Pytest CI metrics",
        "",
        "| Measurement | Value |",
        "|---|---:|",
        "| Runner CPU | Fixture CPU (4 logical) |",
        "| Collected tests | 3 |",
        "| Effective workers (parallel pass) | 2 |",
        "| Collection | 1.000 s |",
        "| Tests | 2.500 s |",
        "| Session | 4.000 s |",
        "| Worker finish skew (parallel pass) | 0.250 s |",
        "| Serial pass tests | 1 |",
        "| Serial pass session | 2.000 s |",
        "| Process-tree CPU | 3.000 s |",
        "| Process-tree peak RSS | 300.0 MiB |",
        "| Controller peak RSS | 180.0 MiB |",
        "| Max worker peak RSS (parallel pass) | 250.0 MiB |",
        "",
        f"Coverage fingerprint: `{expected['inventory']['node_id_sha256']}`",
        "",
        "### Grouped warnings",
        "",
        "- 3 x UserWarning: m (`f`)",
        "- 1 x UserWarning: n (`e`)",
    ]


@pytest.mark.parametrize(
    ("parallel", "serial", "merged"),
    [(0, 0, 0), (1, 0, 1), (0, 1, 1), (0, 5, 0), (5, 0, 0), (5, 5, 5)],
)
def test_a_merge_ends_as_the_worse_pass_that_ran_tests(
    parallel: int, serial: int, merged: int
) -> None:
    """Exit status 5, no tests, counts only when neither pass had any."""
    passes = [
        lane_document(*([] if status == 5 else [node]), exit_code=status)
        for node, status in (("a.py::t1", parallel), ("b.py::t2", serial))
    ]

    document = pytest_ci_metrics_merge.merge_serial_pass(*passes)

    assert document["result"]["exit_code"] == merged
    assert document["result"]["outcomes"]["failed"] == [parallel, serial].count(1)


def test_a_total_is_unknown_when_one_pass_did_not_measure_it() -> None:
    """The time of one pass alone would pass for the time of both."""
    missing = pytest_ci_metrics._unavailable("seconds", "no procfs")
    path = "resources.process_tree_cpu_seconds"

    for passes in (
        (PARALLEL, edited(SERIAL, path, missing)),
        (edited(PARALLEL, path, missing), SERIAL),
    ):
        merged = pytest_ci_metrics_merge.merge_serial_pass(*passes)
        assert merged["resources"]["process_tree_cpu_seconds"] == missing


@pytest.fixture
def refusal(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
) -> Callable[..., str]:
    """Run a merge that must fail and leave every file as it was; return its reason."""
    monkeypatch.setenv("GITHUB_STEP_SUMMARY", str(tmp_path / "step-summary.md"))

    def files() -> dict[str, bytes | None]:
        return {
            path.name: path.read_bytes() if path.exists() else None
            for path in tmp_path.iterdir()
        }

    def run(paths: list[Path], statuses: tuple[int, int] = (0, 0)) -> str:
        before = files()
        assert pytest_ci_metrics_merge.main(merge_arguments(paths, statuses)) == 1
        assert files() == before
        (line,) = capsys.readouterr().err.splitlines()
        assert line.startswith("metrics not merged: ")
        return line.removeprefix("metrics not merged: ")

    return run


@pytest.mark.parametrize(
    ("parallel", "serial", "statuses", "reason"),
    [
        (None, SERIAL, (0, 0), "parallel.json was not written"),
        (PARALLEL, None, (0, 0), "serial.json was not written"),
        ("{not json", SERIAL, (0, 0), "parallel.json is not valid JSON"),
        (PARALLEL, "[1, 2]", (0, 0), "serial.json does not hold a JSON object"),
        (
            edited(PARALLEL, "certification", DROP),
            SERIAL,
            (0, 0),
            "parallel pass: not certified complete (it carries no certification)",
        ),
        (
            PARALLEL,
            lane_document("b.py::t2", exit_code=2),
            (0, 2),
            "serial pass: not certified complete (result.exit_code is 2",
        ),
        # Stamped complete, but no longer so.
        (
            edited(lane_document("a.py::t1", exit_code=1), "result.exit_code", 0),
            SERIAL,
            (0, 0),
            "parallel pass: certified complete, but fails revalidation (exit status 0 "
            "beside 1 failed tests)",
        ),
        (
            edited(PARALLEL, "inventory.node_count", 2),
            EMPTY,
            (0, 5),
            "(1 tests) do not reproduce the inventory (2 collected)",
        ),
        (
            PARALLEL,
            PARALLEL,
            (0, 0),
            "1 tests ran in both passes, for example a.py::t1",
        ),
        (
            PARALLEL,
            SERIAL,
            (1, 0),
            "parallel pass: pytest exited 1, but its document records exit status 0",
        ),
        (
            PARALLEL,
            EMPTY,
            (0, 0),
            "serial pass: pytest exited 0, but its document records exit status 5",
        ),
        (
            PARALLEL,
            edited(SERIAL, "execution.xdist", True),
            (0, 0),
            "but the serial pass runs without workers; are the two inputs swapped?",
        ),
    ],
)
def test_a_merge_that_cannot_be_exact_is_refused(
    tmp_path: Path,
    refusal: Callable[..., str],
    parallel: Any,
    serial: Any,
    statuses: tuple[int, int],
    reason: str,
) -> None:
    """One plain line says why, and nothing is written."""
    paths = merge_paths(tmp_path)
    write(paths[2], parallel)
    write(paths[3], serial)

    assert reason in refusal(paths, statuses)


def test_a_merge_writes_only_new_files(
    tmp_path: Path, refusal: Callable[..., str]
) -> None:
    """A file at an output, or one file under two names, stays as it is."""
    paths = output, summary, parallel, serial = merge_paths(tmp_path)
    write(parallel, PARALLEL)
    write(serial, SERIAL)
    for existing in (output, summary):
        existing.write_text("left by someone else\n", encoding="utf-8")
        assert "exists already" in refusal(paths)
        existing.unlink()
    if sys.platform != "win32":  # A symlink needs privileges there.
        output.symlink_to(tmp_path / "nowhere.json")
        assert "exists already" in refusal(paths)
        output.unlink()

    assert "name the same file" in refusal([output, output, parallel, serial])
    assert "name the same file" in refusal([output, summary, parallel, parallel])
    serial.unlink()
    os.link(parallel, serial)
    assert "name the same file" in refusal(paths)


def test_a_merge_that_fails_late_removes_what_it_wrote(
    tmp_path: Path,
    refusal: Callable[..., str],
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
) -> None:
    """The summary comes second; a file that cannot be removed again is named."""
    paths = merge_paths(tmp_path)
    write(paths[2], PARALLEL)
    write(paths[3], SERIAL)
    paths[1] = tmp_path / "no-such-directory" / "merged.md"
    assert refusal(paths).startswith("FileNotFoundError: ")

    def refuse(self: Path, missing_ok: bool = False) -> None:
        raise PermissionError(self.name)

    with monkeypatch.context() as patch:
        patch.setattr(Path, "unlink", refuse)
        assert pytest_ci_metrics_merge.main(merge_arguments(paths)) == 1
    assert f"; also: {paths[0]} could not be removed (" in capsys.readouterr().err


@pytest.mark.e2e
@pytest.mark.skipif(not Path("/dev/full").exists(), reason="needs /dev/full")
def test_a_merge_that_cannot_report_success_fails(tmp_path: Path) -> None:
    """The caller publishes on exit status 0, so its last line is part of success."""
    paths = merge_paths(tmp_path)
    write(paths[2], PARALLEL)
    write(paths[3], SERIAL)

    with open("/dev/full", "w", encoding="utf-8") as full:
        run = subprocess.run(
            [sys.executable, str(MERGE_SCRIPT), *merge_arguments(paths)],
            check=False,
            stdout=full,
            stderr=subprocess.PIPE,
            text=True,
        )

    assert run.returncode == 1
    (line,) = run.stderr.splitlines()
    assert line.startswith("metrics not merged: OSError: [Errno 28] ")
    assert not any(path.exists() for path in paths[:2])


@pytest.mark.parametrize("status", ["x", "256"])
def test_a_usage_error_is_one_line_and_exits_2(
    tmp_path: Path, capsys: pytest.CaptureFixture[str], status: str
) -> None:
    """The workflow tells a wrong call from a refused merge by the exit status."""
    with pytest.raises(SystemExit) as stopped:
        pytest_ci_metrics_merge.main(
            merge_arguments(merge_paths(tmp_path), (status, 0))
        )

    assert stopped.value.code == 2
    (line,) = capsys.readouterr().err.splitlines()
    assert line.endswith(f"argument --parallel-status: not an exit status: '{status}'")
