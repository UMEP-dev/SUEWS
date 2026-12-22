"""Contract tests for the standalone pytest CI metrics plugin."""

from __future__ import annotations

import copy
import hashlib
import json
import os
from pathlib import Path
import runpy
import shutil
import subprocess
import sys
import tempfile
from types import SimpleNamespace
from typing import Any

import pytest

from scripts.lint import check_cost_markers, check_test_duration
from scripts.suews import (
    check_core_guard,
    pytest_ci_metrics,
    pytest_ci_metrics_merge,
)
from scripts.suews.pytest_ci_metrics import (
    HARDWARE_TEXT_LIMIT,
    ProcfsSampler,
    process_peak_rss_bytes,
    read_proc_process,
    runner_hardware,
    validate_lane_document,
)

pytestmark = [
    pytest.mark.tooling,
    pytest.mark.os_compat,
    pytest.mark.contract("C-TOOLING"),
]

PROJECT_ROOT = Path(__file__).resolve().parents[2]
SCHEMA_V2_FIXTURE = PROJECT_ROOT / "test/fixtures/ci_metrics/schema-v2-xdist.json"


# One Windows scheduler quantum: the granularity of the process CPU clock
# that os.times() reads (GetProcessTimes); see the xdist per-test assertions.
CPU_CLOCK_TICK_SECONDS = 0.015625


@pytest.mark.smoke
@pytest.mark.e2e
def test_plugin_writes_parseable_metrics_and_step_summary(tmp_path: Path) -> None:
    """A pytest run records its stable inventory, timings, workers and warnings."""
    test_file = tmp_path / "test_sample.py"
    test_file.write_text(
        """\
import warnings

import pytest


def test_pass():
    assert True


def test_warn():
    warnings.warn("group me", UserWarning)


@pytest.mark.slow(reason="probe the recorded reason")
def test_burn():
    # Enough arithmetic to register on the 10 ms os.times() clock.
    assert sum(range(10_000_000)) > 0


def test_skipped():
    pytest.skip("probe a skipped node's record")
""",
        encoding="utf-8",
    )
    metrics_path = tmp_path / "ci-metrics.json"
    summary_path = tmp_path / "step-summary.md"
    result = _run_plugin(
        tmp_path,
        metrics_path,
        str(test_file),
        # The temporary tree has no ini file, so register the marker the
        # sample uses; an unknown mark would add a warning record.
        "-o",
        "markers=slow",
        summary=summary_path,
    )

    assert result.returncode == 0, result.stdout + result.stderr
    metrics = json.loads(metrics_path.read_text(encoding="utf-8"))
    node_ids = [
        "test_sample.py::test_burn",
        "test_sample.py::test_pass",
        "test_sample.py::test_skipped",
        "test_sample.py::test_warn",
    ]
    expected_hash = hashlib.sha256("\n".join(node_ids).encode()).hexdigest()

    assert metrics["schema_version"] == 2
    assert metrics["result"] == {
        "collection_errors": [],
        "exit_code": 0,
        "interrupted": False,
        "outcomes": {
            "failed": 0,
            "passed": 3,
            "skipped": 1,
            "xfailed": 0,
            "xpassed": 0,
        },
        "repeated_nodes": [],
        "workers_lost": [],
    }
    assert metrics["inventory"] == {
        "node_count": 4,
        "node_id_sha256": expected_hash,
    }
    assert metrics["certification"] == {"complete": True, "reasons": []}
    _assert_per_test_records(metrics["tests"], node_ids)
    assert metrics["execution"] == {
        "effective_worker_count": 1,
        "worker_finish_skew_seconds": 0.0,
        "worker_tail_over_median_seconds": 0.0,
        "workers": [],
        "xdist": False,
    }
    assert set(metrics["phases"]) == {"collection", "session", "tests"}
    assert all(phase["duration_seconds"] >= 0 for phase in metrics["phases"].values())
    _assert_resource_contract(metrics["resources"])
    hardware = metrics["environment"]["hardware"]
    assert set(hardware) == {
        "cpu_model",
        "logical_cpus",
        "machine_product",
        "machine_vendor",
    }
    logical_cpus = hardware["logical_cpus"]
    assert logical_cpus is None or (isinstance(logical_cpus, int) and logical_cpus >= 1)
    assert metrics["warnings"] == [
        {
            "category": "UserWarning",
            "count": 1,
            "fingerprint": hashlib.sha256(b"UserWarning\ngroup me").hexdigest(),
            "message": "group me",
            "normalised_message": "group me",
        }
    ]

    summary = summary_path.read_text(encoding="utf-8")
    assert "Pytest CI metrics" in summary
    assert expected_hash in summary
    assert "UserWarning: group me" in summary
    assert "| Controller peak RSS |" in summary
    assert "| Max worker peak RSS | none |" in summary
    runner_row = (
        "| Runner CPU | "
        f"{pytest_ci_metrics._hardware_summary(metrics['environment'])} |"
    )
    assert runner_row in summary


@pytest.mark.smoke
def test_process_peak_rss_reports_this_process_on_every_platform() -> None:
    """The per-process peak works without procfs and is at least a few MiB."""
    measurement = process_peak_rss_bytes()

    _assert_per_process_peak(measurement)
    assert measurement["value"] >= 4 * 1024 * 1024
    if sys.platform.startswith("win"):
        assert measurement["method"] == "win32-peak-working-set"
    else:
        assert measurement["method"] == "getrusage-ru-maxrss"


PER_PROCESS_PEAK_METHODS = {"getrusage-ru-maxrss", "win32-peak-working-set"}


def _assert_per_process_peak(measurement: dict[str, Any]) -> None:
    """Per-process peak RSS is available on Linux, macOS and Windows alike."""
    assert measurement["unit"] == "bytes"
    assert measurement["available"] is True, measurement
    assert measurement["status"] == "sampled", measurement
    assert measurement["reason"] is None, measurement
    assert measurement["method"] in PER_PROCESS_PEAK_METHODS
    assert isinstance(measurement["value"], int)
    assert measurement["value"] > 0


def _assert_per_test_records(records: list[dict[str, Any]], node_ids: list[str]) -> None:
    """Check the additive per-test records: one per node, phases, markers, CPU."""
    assert [record["node_id"] for record in records] == node_ids
    by_node = {record["node_id"]: record for record in records}
    phase_keys = {"setup", "call", "teardown", "total"}
    for record in records:
        assert record["cpu_method"] == "os.times"
        assert record["teardown_finished"] is True
        assert set(record["cpu_seconds"]) == phase_keys
        assert set(record["wall_seconds"]) == phase_keys
        for measurement in (record["cpu_seconds"], record["wall_seconds"]):
            assert all(value >= 0 for value in measurement.values())
            assert measurement["total"] == pytest.approx(
                measurement["setup"] + measurement["call"] + measurement["teardown"],
                abs=1e-5,
            )

    burn = by_node["test_sample.py::test_burn"]
    assert burn["markers"] == ["slow"]
    assert burn["marker_reasons"] == {"slow": "probe the recorded reason"}
    assert burn["outcome"] == "passed"
    # The busy loop runs in the test body, so the call phase carries the CPU
    # and dominates the setup and teardown of a fixture-free test.
    assert burn["cpu_seconds"]["call"] > 0
    assert burn["cpu_seconds"]["call"] > burn["cpu_seconds"]["setup"]
    assert burn["wall_seconds"]["call"] > 0

    assert by_node["test_sample.py::test_pass"]["markers"] == []
    assert by_node["test_sample.py::test_pass"]["marker_reasons"] == {}
    assert by_node["test_sample.py::test_pass"]["outcome"] == "passed"

    skipped = by_node["test_sample.py::test_skipped"]
    assert skipped["outcome"] == "skipped"
    # pytest.skip() inside the body ends the call phase; the record still
    # carries all three phases, with the missing ones at zero rather than
    # absent, so a consumer never has to special-case skipped nodes.
    assert skipped["cpu_seconds"]["total"] >= 0


def _assert_resource_contract(resources: dict[str, Any]) -> None:
    """Check stable availability metadata for process-tree measurements."""
    assert resources["sample_interval_seconds"] > 0
    assert resources["sample_count"] >= 0
    _assert_per_process_peak(resources["controller_peak_rss_bytes"])
    for name, unit in (
        ("process_tree_cpu_seconds", "seconds"),
        ("process_tree_peak_rss_bytes", "bytes"),
    ):
        measurement = resources[name]
        assert measurement["unit"] == unit
        assert isinstance(measurement["available"], bool)
        if sys.platform.startswith("linux"):
            assert resources["sample_count"] > 0
            assert measurement["available"] is True
            assert measurement["method"] == "linux-procfs-sampling"
            assert measurement["reason"] is None
            assert measurement["status"] == "sampled"
            assert measurement["value"] >= 0
        else:
            assert measurement["available"] is False
            assert measurement["value"] is None
            assert measurement["method"] is None
            assert measurement["reason"]
            assert measurement["status"] == "unavailable"


def _write_proc_process(
    proc_root: Path,
    pid: int,
    *,
    children: tuple[int, ...] = (),
    cpu_ticks: tuple[int, int] = (0, 0),
    rss_pages: int = 0,
    start_time: int = 1,
) -> None:
    """Write the minimal stat and children files consumed by the sampler."""
    process_root = proc_root / str(pid)
    task_root = process_root / "task" / str(pid)
    task_root.mkdir(parents=True, exist_ok=True)
    fields = ["S", *("0" for _ in range(21))]
    fields[11], fields[12] = map(str, cpu_ticks)
    fields[19] = str(start_time)
    fields[21] = str(rss_pages)
    (process_root / "stat").write_text(
        f"{pid} (worker with spaces) {' '.join(fields)}\n",
        encoding="utf-8",
    )
    (task_root / "children").write_text(" ".join(map(str, children)), encoding="utf-8")


def test_procfs_stat_parser_handles_process_names_with_spaces(tmp_path: Path) -> None:
    """The stat parser indexes fields after the parenthesised process name."""
    _write_proc_process(
        tmp_path,
        100,
        cpu_ticks=(125, 75),
        rss_pages=64,
        start_time=999,
    )

    assert read_proc_process(100, 100.0, 4096, proc_root=tmp_path) == (
        999,
        2.0,
        262144,
    )


def test_procfs_sampler_aggregates_tree_and_retains_exited_child_cpu(
    tmp_path: Path,
) -> None:
    """One sample aggregates descendants and keeps final cumulative child CPU."""
    _write_proc_process(
        tmp_path,
        100,
        children=(101, 102),
        cpu_ticks=(100, 0),
        rss_pages=10,
        start_time=1000,
    )
    _write_proc_process(
        tmp_path,
        101,
        children=(103,),
        cpu_ticks=(50, 0),
        rss_pages=20,
        start_time=1001,
    )
    _write_proc_process(
        tmp_path,
        102,
        cpu_ticks=(25, 0),
        rss_pages=30,
        start_time=1002,
    )
    _write_proc_process(
        tmp_path,
        103,
        cpu_ticks=(75, 0),
        rss_pages=40,
        start_time=1003,
    )
    sampler = ProcfsSampler(0.25, proc_root=tmp_path)
    sampler.supported = True
    sampler.root_pid = 100
    sampler.clock_ticks = 100.0
    sampler.page_size = 4096

    sampler._sample()

    first = sampler.measurements()
    assert first["sample_count"] == 1
    assert first["process_tree_cpu_seconds"]["value"] == pytest.approx(2.5)
    assert first["process_tree_peak_rss_bytes"]["value"] == 100 * 4096

    (tmp_path / "101/task/101/children").write_text("", encoding="utf-8")
    _write_proc_process(
        tmp_path,
        100,
        children=(101, 102),
        cpu_ticks=(200, 0),
        rss_pages=10,
        start_time=1000,
    )
    sampler._sample()

    second = sampler.measurements()
    assert second["sample_count"] == 2
    assert second["process_tree_cpu_seconds"]["value"] == pytest.approx(3.5)
    assert second["process_tree_peak_rss_bytes"]["value"] == 100 * 4096


@pytest.mark.e2e
def test_xdist_records_assignments_busy_duration_and_finish_skew(
    tmp_path: Path,
) -> None:
    """The controller records every xdist node on its assigned worker."""
    test_file = tmp_path / "test_parallel.py"
    test_file.write_text(
        """\
import time

import pytest


@pytest.mark.parametrize("case", range(8))
def test_parallel(case):
    time.sleep(0.05)
    assert case >= 0
""",
        encoding="utf-8",
    )
    metrics_path = tmp_path / "ci-metrics-xdist.json"

    result = _run_plugin(
        tmp_path, metrics_path, str(test_file), "-n", "2", "--dist", "worksteal"
    )

    assert result.returncode == 0, result.stdout + result.stderr
    metrics = json.loads(metrics_path.read_text(encoding="utf-8"))
    workers = metrics["execution"]["workers"]
    assigned_node_ids = {
        node_id for worker in workers for node_id in worker["node_ids"]
    }

    assert metrics["schema_version"] == 2
    assert metrics["execution"]["xdist"] is True
    assert metrics["execution"]["effective_worker_count"] == 2
    assert {worker["worker_id"] for worker in workers} == {"gw0", "gw1"}
    assert len(assigned_node_ids) == 8
    assert all(worker["node_count"] == len(worker["node_ids"]) for worker in workers)
    assert all(
        worker["node_id_sha256"]
        == hashlib.sha256("\n".join(sorted(worker["node_ids"])).encode()).hexdigest()
        for worker in workers
    )
    assert all(worker["busy_duration_seconds"] > 0 for worker in workers)
    assert all(worker["finished_at_seconds"] >= 0 for worker in workers)
    for worker in workers:
        _assert_per_process_peak(worker["peak_rss_bytes"])
    _assert_per_process_peak(metrics["resources"]["controller_peak_rss_bytes"])
    finish_times = sorted(worker["finished_at_seconds"] for worker in workers)
    assert metrics["execution"]["worker_finish_skew_seconds"] == round(
        finish_times[-1] - finish_times[0], 6
    )
    assert metrics["execution"]["worker_tail_over_median_seconds"] == round(
        finish_times[-1]
        - (
            finish_times[len(finish_times) // 2 - 1]
            + finish_times[len(finish_times) // 2]
        )
        / 2,
        6,
    )
    assert metrics["result"]["outcomes"]["passed"] == 8
    # Per-test records cross the worker boundary as report attributes.
    records = metrics["tests"]
    assert {record["node_id"] for record in records} == assigned_node_ids
    assert all(record["outcome"] == "passed" for record in records)
    assert all("parametrize" in record["markers"] for record in records)
    assert all(record["cpu_seconds"]["total"] >= 0 for record in records)
    # time.sleep holds wall time without burning CPU: the wall column records
    # it and the CPU column does not. The CPU clock behind os.times() is
    # quantised: on Windows GetProcessTimes advances by one scheduler quantum
    # (15.625 ms) at a time, so a phase can be charged a whole tick that the
    # perf_counter wall clock did not see. Sleep for several ticks and allow
    # one tick of slack rather than asserting sub-tick agreement.
    assert all(record["wall_seconds"]["call"] >= 0.05 for record in records)
    assert all(
        record["cpu_seconds"]["call"]
        <= record["wall_seconds"]["call"] + CPU_CLOCK_TICK_SECONDS
        for record in records
    )


def _warning_test_source(temp_root: str) -> str:
    """Build importable warning tests for paths containing Python escapes."""
    warning_a = (
        f"missing {temp_root}/tmp-alpha/forcing.csv at "
        "0x123abc for 123e4567-e89b-12d3-a456-426614174000"
    )
    warning_b = (
        f"missing {temp_root}/tmp-beta/forcing.csv at "
        "0x987def for 123e4567-e89b-12d3-a456-426614174999"
    )
    return f"""\
import warnings


def test_warning_a():
    warnings.warn(
        {warning_a!r},
        UserWarning,
    )


def test_warning_b():
    warnings.warn(
        {warning_b!r},
        UserWarning,
    )
"""


@pytest.mark.e2e
def test_warning_fingerprint_normalises_only_volatile_components(
    tmp_path: Path,
) -> None:
    """Temporary roots, UUIDs and addresses do not fragment warning groups."""
    test_file = tmp_path / "test_warnings.py"
    test_file.write_text(_warning_test_source(tempfile.gettempdir()), encoding="utf-8")
    metrics_path = tmp_path / "warning-metrics.json"

    result = _run_plugin(tmp_path, metrics_path, str(test_file))

    assert result.returncode == 0, result.stdout + result.stderr
    warnings = json.loads(metrics_path.read_text(encoding="utf-8"))["warnings"]
    assert len(warnings) == 1
    assert warnings[0]["count"] == 2
    assert warnings[0]["normalised_message"] == (
        "missing <temp>/forcing.csv at 0x<address> for <uuid>"
    )
    assert "tmp-alpha" in warnings[0]["message"]


def test_schema_v2_xdist_fixture_is_a_deterministic_consumer_contract() -> None:
    """Schedulers can consume the checked-in provider fixture without live pytest."""
    metrics = json.loads(SCHEMA_V2_FIXTURE.read_text(encoding="utf-8"))
    workers = metrics["execution"]["workers"]

    assert metrics["schema_version"] == 2
    assert metrics["inventory"]["node_count"] == sum(
        worker["node_count"] for worker in workers
    )
    assert all(
        worker["node_id_sha256"]
        == hashlib.sha256("\n".join(worker["node_ids"]).encode()).hexdigest()
        for worker in workers
    )
    assert metrics["resources"]["sample_count"] > 0


def test_runner_hardware_reads_linux_cpuinfo_and_dmi(tmp_path: Path) -> None:
    """Linux runners report the first processor's model and the DMI vendor/product."""
    proc_root = tmp_path / "proc"
    dmi_root = tmp_path / "dmi"
    proc_root.mkdir()
    dmi_root.mkdir()
    (proc_root / "cpuinfo").write_text(
        "processor\t: 0\nvendor_id\t: AuthenticAMD\n"
        "model name\t: AMD EPYC 7763 64-Core Processor\n\n"
        "processor\t: 1\nmodel name\t: Second Processor Model\n",
        encoding="utf-8",
    )
    (dmi_root / "sys_vendor").write_text("Microsoft Corporation\n", encoding="utf-8")
    (dmi_root / "product_name").write_text("Virtual Machine\n", encoding="utf-8")

    hardware = runner_hardware(
        platform_name="linux", proc_root=proc_root, dmi_root=dmi_root
    )

    assert hardware == {
        "cpu_model": "AMD EPYC 7763 64-Core Processor",
        "logical_cpus": os.cpu_count(),
        "machine_product": "Virtual Machine",
        "machine_vendor": "Microsoft Corporation",
    }


def test_runner_hardware_reports_none_for_what_the_platform_hides(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """Missing files give ``None``; text is ASCII-only, single-spaced and capped."""
    assert runner_hardware(
        platform_name="linux", proc_root=tmp_path / "no-proc", dmi_root=tmp_path
    ) == {
        "cpu_model": None,
        "logical_cpus": os.cpu_count(),
        "machine_product": None,
        "machine_vendor": None,
    }

    monkeypatch.setenv(
        "PROCESSOR_IDENTIFIER", "Intel64  Family 6\tModel 106 \u00ae" + "x" * 300
    )
    hardware = runner_hardware(platform_name="win32")
    assert hardware["cpu_model"].startswith("Intel64 Family 6 Model 106 ?x")
    assert len(hardware["cpu_model"]) == HARDWARE_TEXT_LIMIT == 120
    assert hardware["machine_vendor"] is None
    assert hardware["machine_product"] is None


def test_runner_hardware_is_none_when_cpuinfo_has_no_model_name(tmp_path: Path) -> None:
    """A readable cpuinfo without ``model name`` (many ARM kernels) gives ``None``."""
    proc_root = tmp_path / "proc"
    proc_root.mkdir()
    (proc_root / "cpuinfo").write_text(
        "processor\t: 0\nBogoMIPS\t: 50.00\nCPU part\t: 0xd0c\n", encoding="utf-8"
    )

    hardware = runner_hardware(
        platform_name="linux", proc_root=proc_root, dmi_root=tmp_path
    )

    assert hardware["cpu_model"] is None


@pytest.mark.parametrize(
    ("outcome", "expected"),
    [
        (subprocess.CompletedProcess([], 0, b"Apple M2 Pro\n", b""), "Apple M2 Pro"),
        (subprocess.CompletedProcess([], 0, b"Odd \xff chip\n", b"\xfe"), "Odd ? chip"),
        (subprocess.CompletedProcess([], 1, b"Apple M2 Pro\n", b"\xff"), None),
        (FileNotFoundError("sysctl"), None),
        (subprocess.TimeoutExpired("sysctl", 5), None),
    ],
    ids=["success", "invalid-bytes", "non-zero-exit", "missing-sysctl", "timeout"],
)
def test_runner_hardware_macos_probe_never_raises(
    monkeypatch: pytest.MonkeyPatch, outcome: object, expected: str | None
) -> None:
    """The macOS ``sysctl`` probe degrades to ``None`` instead of raising."""

    def fake_run(command: list[str], **kwargs: object) -> object:
        assert command == ["sysctl", "-n", "machdep.cpu.brand_string"]
        assert kwargs["capture_output"] is True
        assert not kwargs.get("text") and "encoding" not in kwargs
        timeout = kwargs["timeout"]
        assert isinstance(timeout, (int, float)) and 0 < timeout <= 10
        if isinstance(outcome, BaseException):
            raise outcome
        return outcome

    monkeypatch.setattr(pytest_ci_metrics.subprocess, "run", fake_run)

    assert runner_hardware(platform_name="darwin")["cpu_model"] == expected


@pytest.mark.parametrize(
    ("environment", "expected"),
    [
        (
            {
                "hardware": {
                    "cpu_model": "Intel(R) Xeon(R) [x](https://e.org) <br> a|b",
                    "logical_cpus": 4,
                }
            },
            "Intel\\(R\\) Xeon\\(R\\) \\[x\\]\\(https\\:\\/\\/e\\.org\\) "
            "\\<br\\> a\\|b (4 logical)",
        ),
        (
            {"hardware": {"cpu_model": None, "logical_cpus": None}},
            "unknown (logical CPU count unknown)",
        ),
        ({"hardware": {}}, "unknown (logical CPU count unknown)"),
        # A document written before #2677 has no ``hardware`` key at all.
        ({"python": "3.12.16"}, "unknown (logical CPU count unknown)"),
    ],
    ids=["markup-escaped", "nothing-known", "no-hardware-block", "no-hardware-key"],
)
def test_hardware_summary_renders_literal_text(
    environment: dict[str, Any], expected: str
) -> None:
    """The step-summary cell shows the recorded text literally, never as markup."""
    assert pytest_ci_metrics._hardware_summary(environment) == expected


@pytest.mark.parametrize("count", [2, None])
def test_runner_hardware_reports_the_interpreter_cpu_count(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch, count: int | None
) -> None:
    """``logical_cpus`` is ``os.cpu_count()`` as the recording process sees it."""
    monkeypatch.setattr(pytest_ci_metrics.os, "cpu_count", lambda: count)

    hardware = runner_hardware(
        platform_name="linux", proc_root=tmp_path, dmi_root=tmp_path
    )

    assert hardware["logical_cpus"] == count


# --- certifying a document --------------------------------------------------

_HEALTHY_SOURCE = """\
import pytest


@pytest.mark.parametrize("case", range(3))
def test_fine(case):
    assert case >= 0
"""

_BROKEN_SOURCE = """\
import not_a_module_for_the_metrics_probe


def test_never_collected():
    pass
"""

_TEARDOWN_INTERRUPT_SOURCE = """\
import pytest


@pytest.fixture
def interrupts_on_teardown():
    yield
    raise KeyboardInterrupt


def test_first():
    pass


def test_last(interrupts_on_teardown):
    pass
"""


@pytest.mark.e2e
@pytest.mark.parametrize("workers", ["0", "2"])
def test_a_collection_error_is_recorded_and_never_certified(
    tmp_path: Path, workers: str
) -> None:
    """One module that fails to import leaves the document uncertified.

    Without workers pytest stops at the error (status 2). With xdist the
    workers run the other modules and the session exits 1, so only the
    recorded error tells the run from one with an ordinary failure.
    """
    (tmp_path / "test_fine.py").write_text(_HEALTHY_SOURCE, encoding="utf-8")
    (tmp_path / "test_broken.py").write_text(_BROKEN_SOURCE, encoding="utf-8")
    metrics_path = tmp_path / "metrics.json"

    run = _run_plugin(tmp_path, metrics_path, "-n", workers)

    _assert_status(run, 2 if workers == "0" else 1)
    document = json.loads(metrics_path.read_text(encoding="utf-8"))
    assert document["result"]["collection_errors"] == [
        {
            "node_id": "test_broken.py",
            "reason": "ModuleNotFoundError: No module named "
            "'not_a_module_for_the_metrics_probe'",
        }
    ]
    assert document["result"]["interrupted"] is (workers == "0")
    certification = document["certification"]
    assert certification["complete"] is False
    assert any(
        reason.startswith("collection errors (1): test_broken.py: ")
        for reason in certification["reasons"]
    )
    assert certification["reasons"] == validate_lane_document(document)

    serial_path = _write(tmp_path / "serial.json", _pass_document(["z.py::t9"]))
    staged = tmp_path / "staged.json"
    merge = _run_merge(
        staged, metrics_path, serial_path, tmp_path / "summary.md", (run.returncode, 0)
    )
    line = _assert_one_error_line(merge)
    assert "parallel pass: not certified complete (" in line
    assert "collection errors (1): test_broken.py: " in line
    assert not staged.exists()


@pytest.mark.e2e
def test_an_interruption_in_the_last_teardown_is_never_certified(
    tmp_path: Path,
) -> None:
    """A test whose outcome was logged but whose teardown never was is unfinished."""
    (tmp_path / "test_td.py").write_text(_TEARDOWN_INTERRUPT_SOURCE, encoding="utf-8")
    metrics_path = tmp_path / "metrics.json"

    run = _run_plugin(tmp_path, metrics_path, "-n", "0")

    _assert_status(run, 2)
    document = json.loads(metrics_path.read_text(encoding="utf-8"))
    by_node = {record["node_id"]: record for record in document["tests"]}
    assert by_node["test_td.py::test_first"]["teardown_finished"] is True
    last = by_node["test_td.py::test_last"]
    assert last["outcome"] == "passed"
    assert last["teardown_finished"] is False
    assert document["result"]["interrupted"] is True
    reasons = document["certification"]["reasons"]
    assert document["certification"]["complete"] is False
    assert "the session was interrupted" in reasons
    assert (
        "tests whose teardown report was never logged (1): test_td.py::test_last"
        in reasons
    )


_SETUP_OUTCOMES_SOURCE = """\
import pytest


@pytest.fixture
def broken():
    raise RuntimeError("setup fails")


def test_setup_fails(broken):
    pass


@pytest.mark.skip(reason="skipped at setup")
def test_skipped_at_setup():
    pass


def test_fine():
    pass
"""


@pytest.mark.e2e
@pytest.mark.parametrize("workers", ["0", "2"])
def test_a_failed_or_skipped_setup_still_finishes_its_test(
    tmp_path: Path, workers: str
) -> None:
    """Pytest logs a teardown after a setup that failed or was skipped.

    Both tests therefore count as finished, and a run whose only problems are
    such tests is certified complete.
    """
    (tmp_path / "test_setup.py").write_text(_SETUP_OUTCOMES_SOURCE, encoding="utf-8")
    metrics_path = tmp_path / "metrics.json"

    run = _run_plugin(tmp_path, metrics_path, "-n", workers)

    _assert_status(run, 1)
    document = json.loads(metrics_path.read_text(encoding="utf-8"))
    records = {
        record["node_id"]: (record["outcome"], record["teardown_finished"])
        for record in document["tests"]
    }
    assert records == {
        "test_setup.py::test_fine": ("passed", True),
        "test_setup.py::test_setup_fails": ("failed", True),
        "test_setup.py::test_skipped_at_setup": ("skipped", True),
    }
    assert document["result"]["outcomes"] == {
        "failed": 1,
        "passed": 1,
        "skipped": 1,
        "xfailed": 0,
        "xpassed": 0,
    }
    assert document["certification"] == {"complete": True, "reasons": []}


def test_a_worker_lost_to_an_error_is_recorded(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """``pytest_testnodedown`` with an error records the worker; without, it does not."""
    monkeypatch.setattr(pytest_ci_metrics, "_STATE", pytest_ci_metrics._MetricsState())

    def node(worker_id: str) -> SimpleNamespace:
        return SimpleNamespace(gateway=SimpleNamespace(id=worker_id), workeroutput=None)

    pytest_ci_metrics.pytest_testnodedown(node("gw1"), "Not properly\nterminated")
    pytest_ci_metrics.pytest_testnodedown(node("gw0"), None)

    assert pytest_ci_metrics._worker_lost_records() == [
        {"error": "Not properly terminated", "worker_id": "gw1"}
    ]
    pytest_ci_metrics._STATE.reset(collect_resources=False)
    assert pytest_ci_metrics._worker_lost_records() == []


_CRASH_SOURCE = """\
import os

import pytest


@pytest.mark.parametrize("case", range(4))
def test_fine(case):
    assert case >= 0


def test_crash():
    os._exit(1)
"""


@pytest.mark.e2e
def test_a_crashed_worker_is_recorded_and_never_certified(tmp_path: Path) -> None:
    """A worker process that dies mid-run leaves the document uncertified."""
    (tmp_path / "test_crash.py").write_text(_CRASH_SOURCE, encoding="utf-8")
    metrics_path = tmp_path / "metrics.json"

    run = _run_plugin(tmp_path, metrics_path, "-n", "2")

    _assert_status(run, 1)
    document = json.loads(metrics_path.read_text(encoding="utf-8"))
    lost = document["result"]["workers_lost"]
    assert len(lost) == 1, lost
    assert lost[0]["worker_id"].startswith("gw")
    assert lost[0]["error"]
    certification = document["certification"]
    assert certification["complete"] is False
    assert any(
        reason.startswith(f"workers lost (1): {lost[0]['worker_id']}: ")
        for reason in certification["reasons"]
    )


_TWICE_SOURCE = """\
import pytest


@pytest.mark.parametrize("case", range(2))
def test_twice(case):
    assert case >= 0
"""


@pytest.mark.e2e
@pytest.mark.parametrize("workers", ["0", "2"])
def test_a_test_file_named_twice_is_never_certified(
    tmp_path: Path, workers: str
) -> None:
    """A node collected twice runs twice, yet would read as one finished test.

    pytest drops a path named twice on the command line unless
    ``--keep-duplicates`` is given, so the run names the file twice with that
    option. The inventory and the per-test records are keyed by node id and
    still show two tests; only ``result.repeated_nodes`` shows the repeat.
    """
    (tmp_path / "test_twice.py").write_text(_TWICE_SOURCE, encoding="utf-8")
    metrics_path = tmp_path / "metrics.json"

    run = _run_plugin(
        tmp_path,
        metrics_path,
        "--keep-duplicates",
        "test_twice.py",
        "test_twice.py",
        "-n",
        workers,
    )

    _assert_status(run, 0)
    assert "4 passed" in run.stdout, run.stdout
    document = _json(metrics_path)
    assert document["inventory"]["node_count"] == 2
    assert document["result"]["outcomes"]["passed"] == 2
    detail = "collected 2 times; 2 setup reports; 2 call reports; 2 teardown reports"
    nodes = [f"test_twice.py::test_twice[{case}]" for case in range(2)]
    assert document["result"]["repeated_nodes"] == [
        {"detail": detail, "node_id": node} for node in nodes
    ]
    assert document["certification"] == {
        "complete": False,
        "reasons": [
            "nodes collected or reported more than once (2): "
            f"{nodes[0]}: {detail}; {nodes[1]}: {detail}"
        ],
    }

    serial_path = _write(tmp_path / "serial.json", _pass_document(["z.py::t9"]))
    staged = tmp_path / "staged.json"
    merge = _run_merge(
        staged, metrics_path, serial_path, tmp_path / "summary.md", (0, 0)
    )
    line = _assert_one_error_line(merge)
    assert line.startswith(
        "metrics not merged: parallel pass: not certified complete (nodes "
        "collected or reported more than once (2): "
    ), line
    assert not staged.exists()


_SUBTESTS_SOURCE = """\
import unittest


class TestCases(unittest.TestCase):
    def test_cases(self):
        for case in range(3):
            with self.subTest(case=case):
                self.assertGreaterEqual(case, 0)


def test_fixture_subtests(subtests):
    for case in range(2):
        with subtests.test(case=case):
            assert case >= 0
"""


@pytest.mark.e2e
@pytest.mark.skipif(
    not hasattr(pytest, "SubtestReport"), reason="pytest 9 reports subtests"
)
@pytest.mark.parametrize("workers", ["0", "2"])
def test_subtest_reports_are_not_repeated_phases(tmp_path: Path, workers: str) -> None:
    """pytest 9 logs each subtest as an extra call report; that is no repeat."""
    (tmp_path / "test_subtests.py").write_text(_SUBTESTS_SOURCE, encoding="utf-8")
    metrics_path = tmp_path / "metrics.json"

    run = _run_plugin(tmp_path, metrics_path, "test_subtests.py", "-n", workers)

    _assert_status(run, 0)
    assert "5 subtests passed" in run.stdout, run.stdout
    document = _json(metrics_path)
    assert document["result"]["repeated_nodes"] == []
    assert document["certification"] == {"complete": True, "reasons": []}


_FAILING_SUBTEST_SOURCES = {
    "unittest-subtest": """\
import unittest


class TestCases(unittest.TestCase):
    def test_cases(self):
        for case in range(2):
            with self.subTest(case=case):
                self.assertEqual(case, 0)


def test_fine():
    pass
""",
    "subtests-fixture": """\
def test_cases(subtests):
    for case in range(2):
        with subtests.test(case=case):
            assert case == 0


def test_fine():
    pass
""",
}


@pytest.mark.e2e
@pytest.mark.skipif(
    not hasattr(pytest, "SubtestReport"), reason="pytest 9 reports subtests"
)
@pytest.mark.parametrize("workers", ["0", "2"])
@pytest.mark.parametrize("kind", sorted(_FAILING_SUBTEST_SOURCES))
def test_a_failing_subtest_fails_its_test(
    tmp_path: Path, kind: str, workers: str
) -> None:
    """A test with a failing subtest is recorded as failed, and the run certifies.

    A unittest ``subTest`` that fails leaves the test's own call report
    passed; the ``subtests`` fixture fails the call as well. Either way the
    document counts one failed test beside the session's exit status 1.
    """
    (tmp_path / "test_subtests.py").write_text(
        _FAILING_SUBTEST_SOURCES[kind], encoding="utf-8"
    )
    metrics_path = tmp_path / "metrics.json"

    run = _run_plugin(tmp_path, metrics_path, "test_subtests.py", "-n", workers)

    _assert_status(run, 1)
    document = _json(metrics_path)
    outcomes = {record["node_id"]: record["outcome"] for record in document["tests"]}
    failing = (
        "test_subtests.py::TestCases::test_cases"
        if kind == "unittest-subtest"
        else "test_subtests.py::test_cases"
    )
    assert outcomes == {failing: "failed", "test_subtests.py::test_fine": "passed"}
    assert document["result"]["exit_code"] == 1
    assert document["result"]["outcomes"] == {
        "failed": 1,
        "passed": 1,
        "skipped": 0,
        "xfailed": 0,
        "xpassed": 0,
    }
    assert document["result"]["repeated_nodes"] == []
    assert document["certification"] == {"complete": True, "reasons": []}


def test_a_complete_document_has_no_reasons() -> None:
    """The fixture builder makes what the plugin certifies, so it validates clean."""
    document = _pass_document(["a.py::t1", "b.py::t2"])

    assert validate_lane_document(document) == []
    assert document["certification"] == {"complete": True, "reasons": []}


def _edited(edit: Any) -> dict[str, Any]:
    """Return a copy of a complete one-test document after ``edit`` changed it."""
    document = copy.deepcopy(_pass_document(["a.py::t1"]))
    edit(document)
    return document


def _drop(mapping: dict[str, Any], key: str) -> None:
    del mapping[key]


def _make_failed_beside_exit_zero(document: dict[str, Any]) -> None:
    """Fail the document's first test while leaving its exit status at 0.

    The per-test outcomes still add up to ``result.outcomes``, so only the
    exit status contradicts them.
    """
    document["tests"][0]["outcome"] = "failed"
    document["result"]["outcomes"]["passed"] -= 1
    document["result"]["outcomes"]["failed"] += 1


@pytest.mark.parametrize(
    ("edit", "reason"),
    [
        (lambda d: d["result"]["outcomes"].update(passed=True), "result.outcomes is"),
        (lambda d: d["result"]["outcomes"].update(passed=1.0), "result.outcomes is"),
        (lambda d: d["result"]["outcomes"].update(skipped=-1), "result.outcomes is"),
        (lambda d: d["result"].update(exit_code=False), "result.exit_code is"),
        (lambda d: d["inventory"].update(node_count=True), "inventory.node_count is"),
        (lambda d: d["inventory"].update(node_count=1.0), "inventory.node_count is"),
        (
            lambda d: d["resources"].update(sample_count=3.0),
            "resources.sample_count is",
        ),
        (
            lambda d: d["execution"].update(effective_worker_count=True),
            "execution.effective_worker_count is",
        ),
        (
            lambda d: d["warnings"].append({
                "category": "UserWarning",
                "count": True,
                "fingerprint": "f",
                "message": "m",
                "normalised_message": "m",
            }),
            "warnings is",
        ),
    ],
    ids=[
        "outcome-bool",
        "outcome-float",
        "outcome-negative",
        "exit-code-bool",
        "node-count-bool",
        "node-count-float",
        "sample-count-float",
        "worker-count-bool",
        "warning-count-bool",
    ],
)
def test_counts_must_be_non_negative_ints(edit: Any, reason: str) -> None:
    """A bool or a float is refused wherever a count is read, even if it equals one."""
    reasons = validate_lane_document(_edited(edit))

    assert any(text.startswith(reason) for text in reasons), reasons


@pytest.mark.parametrize(
    ("edit", "reason"),
    [
        (
            lambda d: d["tests"][0].update(teardown_finished=False),
            "tests whose teardown report was never logged (1): a.py::t1",
        ),
        (
            lambda d: d["tests"][0].update(outcome=None),
            "tests without a terminal outcome (1): a.py::t1",
        ),
        (
            lambda d: _drop(d["tests"][0], "markers"),
            "tests without a valid markers (1): a.py::t1",
        ),
        (
            lambda d: d["tests"][0].update(marker_reasons=[]),
            "tests without a valid marker_reasons (1): a.py::t1",
        ),
        (
            lambda d: _drop(d["tests"][0]["cpu_seconds"], "total"),
            "tests without a valid cpu_seconds (1): a.py::t1",
        ),
        (
            lambda d: d["tests"][0]["wall_seconds"].update(call="0.1"),
            "tests without a valid wall_seconds (1): a.py::t1",
        ),
        (
            lambda d: d["tests"][0].update(node_id=""),
            "tests without a valid node_id (1): tests[0]",
        ),
        (lambda d: _drop(d, "environment"), "missing environment"),
        (lambda d: d["warnings"].append({"count": 1}), "warnings is"),
        (
            lambda d: d["result"]["collection_errors"].append({
                "node_id": "b.py",
                "reason": "ImportError",
            }),
            "collection errors (1): b.py: ImportError",
        ),
        (
            lambda d: d["result"].update(interrupted=True),
            "the session was interrupted",
        ),
        (lambda d: _drop(d["result"], "interrupted"), "missing result.interrupted"),
        (lambda d: d["result"].update(exit_code=2), "result.exit_code is 2"),
        (
            lambda d: d["result"].update(exit_code=5),
            "exit status 5 (no tests) beside 1 collected tests",
        ),
        (
            lambda d: d["tests"].append(copy.deepcopy(d["tests"][0])),
            "node ids repeated in the per-test records (1): a.py::t1",
        ),
        (
            lambda d: d["result"]["outcomes"].update(passed=2),
            "the per-test outcomes",
        ),
        (
            lambda d: d["inventory"].update(node_count=2),
            "the per-test records (1 tests) do not reproduce the inventory",
        ),
        (lambda d: d.update(schema_version=3), "schema_version is 3"),
        (
            lambda d: d["resources"]["controller_peak_rss_bytes"].update(value=None),
            "resources.controller_peak_rss_bytes is",
        ),
        (
            lambda d: d["result"]["workers_lost"].append({
                "error": "Not properly terminated",
                "worker_id": "gw1",
            }),
            "workers lost (1): gw1: Not properly terminated",
        ),
        (lambda d: _drop(d["result"], "workers_lost"), "missing result.workers_lost"),
        (
            lambda d: d["result"]["repeated_nodes"].append({
                "detail": "collected 2 times; 2 call reports",
                "node_id": "a.py::t1",
            }),
            "nodes collected or reported more than once (1): a.py::t1: collected 2 "
            "times; 2 call reports",
        ),
        (
            lambda d: _drop(d["result"], "repeated_nodes"),
            "missing result.repeated_nodes",
        ),
        (
            lambda d: d["result"]["repeated_nodes"].append({"node_id": "a.py::t1"}),
            "result.repeated_nodes is",
        ),
        (_make_failed_beside_exit_zero, "exit status 0 beside 1 failed tests"),
        (
            lambda d: d["result"].update(exit_code=1),
            "exit status 1 with no failed test and no collection error recorded",
        ),
        (
            lambda d: d["phases"].update(setup={"duration_seconds": 0.5}),
            "phases has keys ['collection', 'session', 'setup', 'tests']",
        ),
        (lambda d: _drop(d["phases"], "tests"), "phases has keys"),
        (
            lambda d: d.update(kind="wheel-job-ci-metrics"),
            "a top-level kind ('wheel-job-ci-metrics')",
        ),
        (
            lambda d: d["phases"]["session"].update(duration_seconds=10**400),
            "phases.session.duration_seconds is 1000",
        ),
    ],
    ids=[
        "teardown-not-logged",
        "no-outcome",
        "no-markers",
        "marker-reasons-not-a-mapping",
        "cpu-phase-missing",
        "wall-phase-as-text",
        "empty-node-id",
        "no-environment",
        "warning-the-summary-cannot-render",
        "collection-error",
        "interrupted",
        "interruption-not-recorded",
        "interrupted-exit-status",
        "status-five-beside-tests",
        "repeated-node",
        "outcome-count-mismatch",
        "inventory-mismatch",
        "schema-mismatch",
        "measurement-without-value",
        "worker-lost",
        "workers-lost-not-recorded",
        "repeated-node-recorded",
        "repeated-nodes-not-recorded",
        "repeated-node-without-detail",
        "exit-zero-with-a-failure",
        "exit-one-with-nothing-failed",
        "extra-phase",
        "missing-phase",
        "sidecar-kind",
        "integer-duration-too-large-for-a-float",
    ],
)
def test_the_validator_names_each_defect(edit: Any, reason: str) -> None:
    """Each field a consumer reads, and each sign of an unfinished run, is checked."""
    reasons = validate_lane_document(_edited(edit))

    assert any(text.startswith(reason) for text in reasons), reasons


def test_the_validator_reads_what_the_consumers_read() -> None:
    """The phases, outcomes, statuses and version match the lane readers' own."""
    assert pytest_ci_metrics.RECORD_PHASES == check_cost_markers.PHASES
    assert set(pytest_ci_metrics.OUTCOME_NAMES) == check_cost_markers.KNOWN_OUTCOMES
    assert pytest_ci_metrics.SCHEMA_VERSION == check_cost_markers.METRICS_SCHEMA_VERSION
    assert (
        set(pytest_ci_metrics.COMPLETE_EXIT_CODES)
        - {pytest_ci_metrics.NO_TESTS_COLLECTED}
        == check_test_duration._COMPLETE_EXIT_CODES
    )


# --- merging a serial pass (gh#2705) ----------------------------------------

_SPLIT_SOURCE = """\
import warnings

import pytest


@pytest.fixture(scope="module")
def heavy():
    return 41


@pytest.mark.parametrize("case", range(4))
def test_light(case):
    warnings.warn("shared warning", UserWarning)
    assert case >= 0


def test_light_fails():
    assert 1 == 2


@pytest.mark.serial
def test_heavy(heavy):
    warnings.warn("shared warning", UserWarning)
    assert heavy + 1 == 42


@pytest.mark.serial
def test_heavy_skipped(heavy):
    pytest.skip("probe a skipped serial node")
"""


def _run_metrics_pass(
    tmp_path: Path, metrics_path: Path, *pytest_args: str, summary: Path | None = None
) -> subprocess.CompletedProcess[str]:
    """Run the sample tree once under the metrics plugin, as the source lane does."""
    return _run_plugin(
        tmp_path,
        metrics_path,
        "test_split.py",
        "-o",
        "markers=serial",
        *pytest_args,
        summary=summary,
    )


def _run_plugin(
    tmp_path: Path, metrics_path: Path, *pytest_args: str, summary: Path | None = None
) -> subprocess.CompletedProcess[str]:
    """Run pytest in ``tmp_path`` under the metrics plugin with ``pytest_args``.

    The inner session loads only what it needs: plugin autoload is off
    (``PYTEST_DISABLE_PLUGIN_AUTOLOAD``), so installed plugins such as
    hypothesis or pytest-timeout are not imported; the cache provider is off;
    and xdist is loaded explicitly (``-p xdist.plugin``) only when the run
    names ``-n``. Most of these tests' CPU is the inner interpreters' start-up,
    which the outer per-test CPU clock counts.
    """
    env = os.environ.copy()
    env.update({
        "PYTHONPATH": os.pathsep.join(
            part for part in (str(PROJECT_ROOT), env.get("PYTHONPATH", "")) if part
        ),
        "PYTEST_DISABLE_PLUGIN_AUTOLOAD": "1",
        "SUEWS_CI_METRICS": str(metrics_path),
        "GITHUB_STEP_SUMMARY": str(summary) if summary else "",
    })
    plugins = ["-p", "no:cacheprovider", "-p", "scripts.suews.pytest_ci_metrics"]
    if "-n" in pytest_args:
        plugins += ["-p", "xdist.plugin"]
    return subprocess.run(
        [
            sys.executable,
            "-m",
            "pytest",
            "--confcutdir",
            str(tmp_path),
            *plugins,
            "-q",
            *pytest_args,
        ],
        cwd=tmp_path,
        env=env,
        check=False,
        capture_output=True,
        text=True,
    )


def _run_merge(
    output: Path,
    parallel: Path,
    serial: Path,
    summary: Path,
    statuses: tuple[int, int],
    **kwargs: Any,
) -> subprocess.CompletedProcess[str]:
    """Run the merge command by its script path, as the workflow does.

    ``GITHUB_STEP_SUMMARY`` names a file beside ``summary`` that the merge
    must never write (`_github_summary`). Both streams are captured, unless
    ``stdout`` is passed through ``kwargs``; then only stderr is.
    """
    env = os.environ.copy()
    env["GITHUB_STEP_SUMMARY"] = str(_github_summary(summary))
    return subprocess.run(
        [
            sys.executable,
            str(PROJECT_ROOT / "scripts/suews/pytest_ci_metrics_merge.py"),
            "merge",
            "--output",
            str(output),
            "--summary-output",
            str(summary),
            "--parallel-status",
            str(statuses[0]),
            "--serial-status",
            str(statuses[1]),
            str(parallel),
            str(serial),
        ],
        env=env,
        check=False,
        text=True,
        **(
            {"stderr": subprocess.PIPE}
            if "stdout" in kwargs
            else {"capture_output": True}
        ),
        **kwargs,
    )


def _github_summary(summary: Path) -> Path:
    """Return the ``GITHUB_STEP_SUMMARY`` path `_run_merge` sets for ``summary``."""
    return summary.with_name(summary.name + ".github-step-summary")


def _assert_one_error_line(run: subprocess.CompletedProcess[str]) -> str:
    """Check a refused merge: status 1 and one plain line on stderr; return it."""
    assert run.returncode == 1, (run.stdout or "") + run.stderr
    lines = run.stderr.splitlines()
    assert len(lines) == 1, run.stderr
    assert lines[0].startswith("metrics not merged: "), lines[0]
    return lines[0]


_LANE_NAME = "unit-cp312-manylinux-x86_64.json"


@pytest.fixture(scope="module")
def split_runs(
    tmp_path_factory: pytest.TempPathFactory,
) -> dict[str, Any]:
    """Run the split sample once per module, as the source lane would, and merge.

    Every inner pytest configuration the merge tests read runs here once: one
    pass over the whole selection (``single``), the parallel pass
    (``-m "not serial" -n 2 --dist worksteal``), the serial pass
    (``-m serial -n 0``) and a serial pass that selects nothing (``empty``).
    The parallel and serial passes are merged into a lane-named document in
    ``ci-metrics/`` (``merge``), and the parallel and empty passes into
    ``empty-lane.json`` (``empty_merge``), each given the raw exit statuses.
    The tests only read what this returns.
    """
    root = tmp_path_factory.mktemp("split")
    (root / "test_split.py").write_text(_SPLIT_SOURCE, encoding="utf-8")
    lane_dir = root / "ci-metrics"
    lane_dir.mkdir()
    paths = {
        "single": root / "single.json",
        "parallel": root / "parallel.json",
        "serial": root / "serial.json",
        "empty": root / "empty-serial.json",
        "lane": lane_dir / _LANE_NAME,
        "summary": root / "summary.md",
        "empty_lane": root / "empty-lane.json",
        "empty_summary": root / "empty-summary.md",
    }
    runs: dict[str, Any] = {"root": root, "lane_dir": lane_dir, "paths": paths}
    for name, arguments in (
        ("single", ("-n", "2")),
        ("parallel", ("-m", "not serial", "-n", "2", "--dist", "worksteal")),
        ("serial", ("-m", "serial", "-n", "0")),
        ("empty", ("-m", "serial and not serial", "-n", "0")),
    ):
        runs[name] = _run_metrics_pass(root, paths[name], *arguments)
    for name, serial, output, summary in (
        ("merge", "serial", "lane", "summary"),
        ("empty_merge", "empty", "empty_lane", "empty_summary"),
    ):
        runs[name] = _run_merge(
            paths[output],
            paths["parallel"],
            paths[serial],
            paths[summary],
            (runs["parallel"].returncode, runs[serial].returncode),
        )
    return runs


def _json(path: Path) -> Any:
    return json.loads(path.read_text(encoding="utf-8"))


def _assert_status(run: subprocess.CompletedProcess[str], expected: int) -> None:
    """Check a subprocess's exit status, showing its output if it differs."""
    assert run.returncode == expected, run.stdout + run.stderr


def _session_and_tests_seconds(path: Path) -> dict[str, float]:
    """Return a pass's session and test-phase durations as ``serial_pass`` keys."""
    phases = json.loads(path.read_text(encoding="utf-8"))["phases"]
    return {
        "session_seconds": phases["session"]["duration_seconds"],
        "tests_seconds": phases["tests"]["duration_seconds"],
    }


@pytest.mark.e2e
def test_merged_serial_pass_matches_one_pass_over_the_same_selection(
    split_runs: dict[str, Any],
) -> None:
    """Parallel pass plus merged serial pass report what one pass would."""
    paths = split_runs["paths"]
    serial_path = paths["serial"]
    summary_path = paths["summary"]
    _assert_status(split_runs["single"], 1)
    _assert_status(split_runs["parallel"], 1)
    _assert_status(split_runs["serial"], 0)
    _assert_status(split_runs["merge"], 0)
    one_pass = _json(paths["single"])
    merged = _json(paths["lane"])

    assert merged["schema_version"] == 2
    assert merged["inventory"] == one_pass["inventory"]
    assert merged["inventory"]["node_count"] == 7
    assert (
        merged["result"]
        == one_pass["result"]
        == {
            "collection_errors": [],
            "exit_code": 1,
            "interrupted": False,
            "outcomes": {
                "failed": 1,
                "passed": 5,
                "skipped": 1,
                "xfailed": 0,
                "xpassed": 0,
            },
            "repeated_nodes": [],
            "workers_lost": [],
        }
    )
    assert merged["certification"] == {"complete": True, "reasons": []}
    node_ids = [record["node_id"] for record in merged["tests"]]
    assert node_ids == sorted(record["node_id"] for record in one_pass["tests"])
    by_node = {record["node_id"]: record for record in merged["tests"]}
    assert by_node["test_split.py::test_heavy"]["markers"] == ["serial"]
    assert by_node["test_split.py::test_heavy_skipped"]["outcome"] == "skipped"
    assert merged["warnings"] == one_pass["warnings"]
    assert merged["warnings"][0]["count"] == 5

    execution = merged["execution"]
    assert execution["xdist"] is True
    assert execution["effective_worker_count"] == 2
    worker_nodes = {
        node for worker in execution["workers"] for node in worker["node_ids"]
    }
    assert worker_nodes == set(node_ids) - {
        "test_split.py::test_heavy",
        "test_split.py::test_heavy_skipped",
    }
    assert execution["serial_pass"] == {
        "effective_worker_count": 1,
        "exit_code": 0,
        "node_count": 2,
        **_session_and_tests_seconds(serial_path),
        "xdist": False,
    }
    _assert_resource_contract(merged["resources"])

    # Both passes ran with the summary off; the merge writes one table, to its
    # own summary file and never to GITHUB_STEP_SUMMARY.
    assert not _github_summary(summary_path).exists()
    summary = summary_path.read_text(encoding="utf-8")
    assert summary.count("## Pytest CI metrics") == 1
    assert merged["inventory"]["node_id_sha256"] in summary
    assert "| Collected tests | 7 |" in summary
    assert "| Effective workers (parallel pass) | 2 |" in summary
    assert "| Worker finish skew (parallel pass) |" in summary
    assert "| Serial pass tests | 2 |" in summary
    assert "| Serial pass session |" in summary


@pytest.mark.e2e
def test_a_merged_lane_document_reads_cleanly_in_its_consumers(
    split_runs: dict[str, Any], tmp_path: Path
) -> None:
    """The lane's real readers take every record of a certified merged document.

    The document is named as a source lane names it, so each reader infers its
    lane and none skips it; each reader then accounts for every collected test
    without an invalid measurement.
    """
    lane_dir = split_runs["lane_dir"]
    lane_path = split_runs["paths"]["lane"]
    _assert_status(split_runs["merge"], 0)
    merged = _json(lane_path)
    assert merged["certification"] == {"complete": True, "reasons": []}
    outcomes = {record["node_id"]: record["outcome"] for record in merged["tests"]}
    assert len(outcomes) == merged["inventory"]["node_count"] == 7

    for phase in check_cost_markers.PHASES:
        skipped: list[str] = []
        costs, sources = check_cost_markers.load_tests(
            [lane_dir], phase=phase, skipped=skipped
        )
        assert (skipped, sources) == ([], [lane_path.name])
        assert {cost.node_id: cost.outcome for cost in costs} == outcomes
        assert {cost.axis for cost in costs} == {"unit"}

    skipped = []
    (artefact,) = check_test_duration.load_artefacts([lane_dir], skipped=skipped)
    assert skipped == []
    assert artefact.lane == "unit"
    assert artefact.invalid_measurement_count == 0
    assert artefact.session_metadata_invalid is False
    assert artefact.collected_count == artefact.recorded_outcome_count == 7
    assert {cost.node_id for cost in artefact.tests} == set(outcomes)
    assert check_test_duration._check_session_completeness([artefact]) is None

    lanes, _ = check_core_guard.load_lanes(lane_dir, schema=2)
    ((key, (shard,)),) = lanes.items()
    assert key == ("unit", "cp312", "manylinux", "x86_64")
    assert shard.outcomes == outcomes

    nightly = runpy.run_path(str(PROJECT_ROOT / ".github/scripts/nightly_test_time.py"))
    shutil.copytree(lane_dir, tmp_path / "ci-metrics-unit-cp312-manylinux-x86_64")
    night, _ = nightly["read_night"](tmp_path)
    (records,) = night["unit"]
    assert {node: test["outcome"] for node, test in records.items()} == outcomes
    assert set(nightly["compare_lane"]([records], [records]).tonight) == set(outcomes)
    assert nightly["marker_rows"](night) == []


@pytest.mark.e2e
def test_a_serial_pass_that_selects_nothing_adds_only_its_overhead(
    split_runs: dict[str, Any],
) -> None:
    """Exit status 5 from the serial pass adds no tests but still counts its run."""
    paths = split_runs["paths"]
    lane_path = paths["empty_lane"]
    summary_path = paths["empty_summary"]
    parallel = split_runs["parallel"]
    serial = split_runs["empty"]
    before = _json(paths["parallel"])
    serial_doc = _json(paths["empty"])
    merged_run = split_runs["empty_merge"]

    assert parallel.returncode == 1, parallel.stdout + parallel.stderr
    assert serial.returncode == 5, serial.stdout + serial.stderr
    assert merged_run.returncode == 0, merged_run.stdout + merged_run.stderr
    merged = json.loads(lane_path.read_text(encoding="utf-8"))
    assert merged["tests"] == before["tests"]
    assert merged["inventory"] == before["inventory"]
    assert merged["result"] == before["result"]
    assert merged["result"]["exit_code"] == 1
    assert merged["execution"]["workers"] == before["execution"]["workers"]
    assert merged["execution"]["serial_pass"]["exit_code"] == 5
    assert merged["execution"]["serial_pass"]["node_count"] == 0
    for name in ("collection", "session", "tests"):
        assert merged["phases"][name]["duration_seconds"] == pytest.approx(
            before["phases"][name]["duration_seconds"]
            + serial_doc["phases"][name]["duration_seconds"],
            abs=1e-5,
        )
    assert merged["resources"]["sample_count"] == (
        before["resources"]["sample_count"] + serial_doc["resources"]["sample_count"]
    )
    summary = summary_path.read_text(encoding="utf-8")
    assert "| Collected tests | 5 |" in summary
    assert "| Serial pass tests | 0 |" in summary


def _pass_document(
    node_ids: list[str],
    *,
    exit_code: int = 0,
    inventory_ids: list[str] | None = None,
    cpu: dict[str, Any] | None = None,
    tree_rss: int = 100,
    controller_rss: int = 100,
) -> dict[str, Any]:
    """Build a schema-2 document certified as the plugin would.

    Its tests all passed, except that with exit status 1 the first one failed,
    as a session that exits 1 has a failure to show for it. Each per-test
    record carries every field the lane's consumers read, so the document is
    complete unless an argument makes it otherwise (an exit status of 2 to 4,
    or an inventory the records do not reproduce).
    """
    failed = int(exit_code == 1 and bool(node_ids))
    inventory_ids = node_ids if inventory_ids is None else inventory_ids
    document = {
        "schema_version": 2,
        "generated_at": "2026-12-07T00:00:00Z",
        "environment": {
            "github_job": "source_lane",
            "hardware": {
                "cpu_model": "Fixture CPU",
                "logical_cpus": 4,
                "machine_product": None,
                "machine_vendor": None,
            },
        },
        "result": {
            "collection_errors": [],
            "exit_code": exit_code,
            "interrupted": False,
            "outcomes": {
                "failed": failed,
                "passed": len(node_ids) - failed,
                "skipped": 0,
                "xfailed": 0,
                "xpassed": 0,
            },
            "repeated_nodes": [],
            "workers_lost": [],
        },
        "phases": {
            name: {"duration_seconds": 1.5}
            for name in ("collection", "session", "tests")
        },
        "inventory": {
            "node_count": len(inventory_ids),
            "node_id_sha256": hashlib.sha256(
                "\n".join(sorted(inventory_ids)).encode()
            ).hexdigest(),
        },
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
            "process_tree_cpu_seconds": cpu
            or pytest_ci_metrics._available("seconds", 2.0),
            "process_tree_peak_rss_bytes": pytest_ci_metrics._available(
                "bytes", tree_rss
            ),
            "controller_peak_rss_bytes": pytest_ci_metrics._available(
                "bytes", controller_rss
            ),
        },
        "tests": [
            _test_record(node, "failed" if index < failed else "passed")
            for index, node in enumerate(sorted(node_ids))
        ],
        "warnings": [],
    }
    document["certification"] = pytest_ci_metrics.certification(document)
    return document


def _test_record(node_id: str, outcome: str = "passed") -> dict[str, Any]:
    """Build one finished test's record with every field the plugin writes."""
    seconds = {"setup": 0.01, "call": 0.1, "teardown": 0.01, "total": 0.12}
    return {
        "cpu_method": "os.times",
        "cpu_seconds": dict(seconds),
        "marker_reasons": {},
        "markers": [],
        "node_id": node_id,
        "outcome": outcome,
        "teardown_finished": True,
        "wall_seconds": dict(seconds),
    }


def _interrupted_document() -> dict[str, Any]:
    """Return a pass whose last test was interrupted after setup.

    Every collected node has a record (one is made at setup), so the records
    reproduce the inventory, but the last test has no outcome and the
    outcome counts cover only the first.
    """
    document = _pass_document(["a.py::t1", "a.py::t2"])
    document["tests"][-1]["outcome"] = None
    document["tests"][-1]["teardown_finished"] = False
    document["result"]["outcomes"]["passed"] = 1
    document["result"]["exit_code"] = 2
    document["result"]["interrupted"] = True
    document["certification"] = pytest_ci_metrics.certification(document)
    return document


def _with_outcome_counts(document: dict[str, Any], **counts: Any) -> dict[str, Any]:
    """Return ``document`` with some ``result.outcomes`` counts replaced.

    The certification is left as it was, so only revalidation can refuse it.
    """
    outcomes = {**document["result"]["outcomes"], **counts}
    return {**document, "result": {**document["result"], "outcomes": outcomes}}


def _with_unlogged_teardown(document: dict[str, Any]) -> dict[str, Any]:
    """Return ``document`` with its last teardown unlogged but still stamped complete."""
    edited = copy.deepcopy(document)
    edited["tests"][-1]["teardown_finished"] = False
    return edited


def _with_collection_error(document: dict[str, Any]) -> dict[str, Any]:
    """Return ``document`` as the plugin certifies it after a collection error."""
    edited = copy.deepcopy(document)
    edited["result"]["collection_errors"] = [
        {"node_id": "c.py", "reason": "ImportError: broken"}
    ]
    edited["certification"] = pytest_ci_metrics.certification(edited)
    return edited


def _without(document: dict[str, Any], key: str) -> dict[str, Any]:
    return {name: value for name, value in document.items() if name != key}


def _with_extra_phase(document: dict[str, Any]) -> dict[str, Any]:
    """Return ``document`` with a fourth session phase, still stamped complete."""
    edited = copy.deepcopy(document)
    edited["phases"]["setup"] = {"duration_seconds": 0.5}
    return edited


def _without_phase(document: dict[str, Any], phase: str) -> dict[str, Any]:
    edited = copy.deepcopy(document)
    del edited["phases"][phase]
    return edited


def _with_worker_lost(document: dict[str, Any]) -> dict[str, Any]:
    """Return ``document`` as the plugin certifies it after losing a worker."""
    edited = copy.deepcopy(document)
    edited["result"]["workers_lost"] = [
        {"error": "Not properly terminated", "worker_id": "gw1"}
    ]
    edited["certification"] = pytest_ci_metrics.certification(edited)
    return edited


def test_the_phases_are_exactly_the_named_ones() -> None:
    """Validator and merge share one rule: exactly the SESSION_PHASES."""
    document = _pass_document(["a.py::t1"])
    assert set(document["phases"]) == set(pytest_ci_metrics.SESSION_PHASES)
    for edited in (_with_extra_phase(document), _without_phase(document, "tests")):
        reasons = validate_lane_document(edited)
        assert any(reason.startswith("phases has keys ") for reason in reasons)
    merged = pytest_ci_metrics_merge.merge_serial_pass(
        document, _pass_document(["b.py::t2"])
    )
    assert set(merged["phases"]) == set(pytest_ci_metrics.SESSION_PHASES)


@pytest.mark.parametrize(
    ("parallel_exit", "serial_exit", "expected"),
    [(0, 0, 0), (1, 0, 1), (0, 1, 1), (1, 1, 1)],
)
def test_merged_exit_status_keeps_the_worse_pass(
    parallel_exit: int, serial_exit: int, expected: int
) -> None:
    """A failure in either pass survives the merge."""
    merged = pytest_ci_metrics_merge.merge_serial_pass(
        _pass_document(["a.py::t1"], exit_code=parallel_exit),
        _pass_document(["b.py::t2"], exit_code=serial_exit),
    )

    assert merged["result"]["exit_code"] == expected
    failed = parallel_exit + serial_exit
    assert merged["result"]["outcomes"]["failed"] == failed
    assert merged["result"]["outcomes"]["passed"] == 2 - failed
    assert merged["phases"]["session"] == {"duration_seconds": 3.0}
    cpu = merged["resources"]["process_tree_cpu_seconds"]
    assert cpu["value"] == pytest.approx(4.0)
    assert merged["resources"]["sample_count"] == 6


@pytest.mark.parametrize("status", [2, 3, 4])
@pytest.mark.parametrize("interrupted_pass", ["parallel", "serial"])
def test_a_pass_that_did_not_run_its_selection_is_refused(
    status: int, interrupted_pass: str
) -> None:
    """Exit status 2 to 4 (interrupted, internal or usage error) never certifies."""
    passes = {
        name: _pass_document(
            [node_id], exit_code=status if name == interrupted_pass else 0
        )
        for name, node_id in (("parallel", "a.py::t1"), ("serial", "b.py::t2"))
    }

    with pytest.raises(
        pytest_ci_metrics_merge.MetricsMergeError,
        match=rf"{interrupted_pass} pass: not certified complete "
        rf"\(result\.exit_code is {status}",
    ):
        pytest_ci_metrics_merge.merge_serial_pass(passes["parallel"], passes["serial"])


def test_a_parallel_pass_that_selected_nothing_defers_to_the_serial_pass() -> None:
    """A shard whose selection is all serial reports the serial pass's status."""
    merged = pytest_ci_metrics_merge.merge_serial_pass(
        _pass_document([], exit_code=5),
        _pass_document(["b.py::t2"], exit_code=0),
    )

    assert merged["result"]["exit_code"] == 0
    assert merged["inventory"]["node_count"] == 1


def test_an_empty_serial_pass_keeps_the_parallel_status_and_adds_its_overhead() -> None:
    """Status 5 from a serial pass with no tests neither fails nor hides the run."""
    merged = pytest_ci_metrics_merge.merge_serial_pass(
        _pass_document(["a.py::t1"], exit_code=0),
        _pass_document([], exit_code=5),
    )

    assert merged["result"]["exit_code"] == 0
    assert merged["result"]["outcomes"]["passed"] == 1
    assert merged["inventory"]["node_count"] == 1
    assert [record["node_id"] for record in merged["tests"]] == ["a.py::t1"]
    assert merged["phases"]["collection"] == {"duration_seconds": 3.0}
    cpu = merged["resources"]["process_tree_cpu_seconds"]
    assert cpu["value"] == pytest.approx(4.0)
    assert merged["execution"]["serial_pass"]["exit_code"] == 5
    assert merged["execution"]["serial_pass"]["node_count"] == 0


def test_two_passes_that_selected_nothing_report_status_five() -> None:
    """An empty selection in both halves fails as one empty pass would."""
    merged = pytest_ci_metrics_merge.merge_serial_pass(
        _pass_document([], exit_code=5), _pass_document([], exit_code=5)
    )

    assert merged["result"]["exit_code"] == 5
    assert merged["inventory"]["node_count"] == 0


def test_an_inconsistent_document_is_refused_beside_an_empty_serial_pass() -> None:
    """Validation runs before the empty-serial case, so it cannot be bypassed."""
    with pytest.raises(
        pytest_ci_metrics_merge.MetricsMergeError,
        match="do not reproduce the inventory",
    ):
        pytest_ci_metrics_merge.merge_serial_pass(
            _pass_document(["a.py::t1"], inventory_ids=["a.py::t1", "a.py::t9"]),
            _pass_document([], exit_code=5),
        )


def test_merged_peaks_take_the_larger_value_of_each_field() -> None:
    """Each RSS peak comes from whichever pass reached it, field by field."""
    merged = pytest_ci_metrics_merge.merge_serial_pass(
        _pass_document(["a.py::t1"], tree_rss=900, controller_rss=200),
        _pass_document(["b.py::t2"], tree_rss=300, controller_rss=700),
    )

    resources = merged["resources"]
    assert resources["process_tree_peak_rss_bytes"]["value"] == 900
    assert resources["controller_peak_rss_bytes"]["value"] == 700


def test_an_unavailable_measurement_makes_the_merged_total_unknown() -> None:
    """CPU seconds are summed only when both passes measured them."""
    missing = pytest_ci_metrics._unavailable("seconds", "no procfs")

    merged = pytest_ci_metrics_merge.merge_serial_pass(
        _pass_document(["a.py::t1"]),
        _pass_document(["b.py::t2"], cpu=missing),
    )

    assert merged["resources"]["process_tree_cpu_seconds"] == missing


@pytest.mark.parametrize(
    ("parallel", "serial", "message"),
    [
        (
            _pass_document(["a.py::t1"]),
            _pass_document(["a.py::t1"]),
            "ran in both passes",
        ),
        (
            _pass_document(["a.py::t1"], inventory_ids=["a.py::t1", "a.py::t9"]),
            _pass_document(["b.py::t2"]),
            "do not reproduce the inventory",
        ),
        (
            _pass_document(["a.py::t1"]),
            {**_pass_document(["b.py::t2"]), "schema_version": 3},
            "serial pass: certified complete, but fails revalidation "
            r"\(schema_version is 3",
        ),
        (
            _interrupted_document(),
            _pass_document(["b.py::t2"]),
            "parallel pass: not certified complete",
        ),
        (
            _interrupted_document(),
            _pass_document([], exit_code=5),
            "tests without a terminal outcome",
        ),
        (
            _pass_document(["a.py::t1"]),
            _with_outcome_counts(_pass_document(["b.py::t2"]), passed=2),
            "do not add up to result.outcomes",
        ),
        (
            _pass_document(["a.py::t1"]),
            _with_outcome_counts(_pass_document(["b.py::t2"]), error=1),
            "result.outcomes is",
        ),
        (
            _pass_document(["a.py::t1"]),
            {**_pass_document(["b.py::t2"]), "tests": [{"node_id": "b.py::t2"}]},
            "tests without a terminal outcome",
        ),
        (
            _pass_document(["a.py::t1"]),
            _with_unlogged_teardown(_pass_document(["b.py::t2"])),
            "serial pass: certified complete, but fails revalidation "
            r"\(tests whose teardown report was never logged",
        ),
        (
            _without(_pass_document(["a.py::t1"]), "certification"),
            _pass_document(["b.py::t2"]),
            r"parallel pass: not certified complete \(it carries no certification\)",
        ),
        (
            _pass_document(["a.py::t1"]),
            _with_collection_error(_pass_document(["b.py::t2"])),
            r"serial pass: not certified complete \(collection errors \(1\)",
        ),
        (
            _pass_document(["a.py::t1"]),
            _with_extra_phase(_pass_document(["b.py::t2"])),
            r"serial pass: certified complete, but fails revalidation "
            r"\(phases has keys",
        ),
        (
            {**_pass_document(["a.py::t1"]), "kind": "wheel-job-ci-metrics"},
            _pass_document(["b.py::t2"]),
            r"parallel pass: certified complete, but fails revalidation "
            r"\(a top-level kind \('wheel-job-ci-metrics'\)",
        ),
        (
            _pass_document(["a.py::t1"]),
            _with_worker_lost(_pass_document(["b.py::t2"])),
            r"serial pass: not certified complete \(workers lost \(1\): gw1: ",
        ),
    ],
    ids=[
        "duplicate-node",
        "incomplete-session",
        "schema-mismatch",
        "interrupted-last-test",
        "interrupted-beside-empty-serial",
        "outcome-count-mismatch",
        "unknown-outcome-count",
        "record-without-outcome",
        "teardown-unlogged-beside-a-complete-stamp",
        "uncertified",
        "collection-error",
        "extra-phase",
        "sidecar-kind",
        "worker-lost",
    ],
)
def test_a_merge_that_cannot_be_exact_is_refused(
    parallel: dict[str, Any], serial: dict[str, Any], message: str
) -> None:
    """The merge never writes an inventory or record set it cannot reproduce."""
    with pytest.raises(pytest_ci_metrics_merge.MetricsMergeError, match=message):
        pytest_ci_metrics_merge.merge_serial_pass(parallel, serial)


def _with_node_count(document: dict[str, Any], value: Any) -> dict[str, Any]:
    return {**document, "inventory": {**document["inventory"], "node_count": value}}


def _with_bare_warning(document: dict[str, Any]) -> dict[str, Any]:
    """Add a warning record with only the fields the merge itself reads."""
    warning = {"category": "UserWarning", "normalised_message": "w", "count": 1}
    return {**document, "warnings": [warning]}


_PARALLEL = _pass_document(["a.py::t1"])
_SERIAL = _pass_document(["b.py::t2"])


def _write(path: Path, payload: Any) -> Path:
    """Write ``payload`` as JSON, or as raw text when it is a string."""
    text = payload if isinstance(payload, str) else json.dumps(payload)
    path.write_text(text, encoding="utf-8")
    return path


def _merge_paths(tmp_path: Path) -> dict[str, Path]:
    """Name the merge's four paths in ``tmp_path``, as the workflow stages them."""
    return {
        "parallel": tmp_path / "parallel.json",
        "serial": tmp_path / "serial.json",
        "output": tmp_path / "staged-metrics.json",
        "summary": tmp_path / "staged-summary.md",
    }


def _merge_in_process(
    paths: dict[str, Path], statuses: tuple[int, int] = (0, 0)
) -> int:
    """Run ``main(["merge", ...])`` over ``paths`` with the observed ``statuses``."""
    return pytest_ci_metrics_merge.main([
        "merge",
        "--output",
        str(paths["output"]),
        "--summary-output",
        str(paths["summary"]),
        "--parallel-status",
        str(statuses[0]),
        "--serial-status",
        str(statuses[1]),
        str(paths["parallel"]),
        str(paths["serial"]),
    ])


def _one_error_line(capsys: pytest.CaptureFixture[str]) -> str:
    """Return the one plain stderr line a refused in-process merge printed."""
    lines = capsys.readouterr().err.splitlines()
    assert len(lines) == 1, lines
    assert lines[0].startswith("metrics not merged: "), lines[0]
    return lines[0]


@pytest.mark.e2e
def test_merge_command_writes_nothing_when_the_serial_pass_wrote_nothing(
    tmp_path: Path,
) -> None:
    """A serial pass that crashed before writing metrics leaves no staged files."""
    paths = _merge_paths(tmp_path)
    _write(paths["parallel"], _PARALLEL)

    result = _run_merge(
        paths["output"], paths["parallel"], paths["serial"], paths["summary"], (0, 0)
    )

    line = _assert_one_error_line(result)
    assert "serial pass" in line
    assert "was not written" in line
    assert not paths["output"].exists()
    assert not paths["summary"].exists()
    assert not _github_summary(paths["summary"]).exists()


@pytest.mark.e2e
def test_an_observed_status_that_differs_from_its_document_is_refused(
    tmp_path: Path,
) -> None:
    """The merge refuses a document whose pass was seen to exit otherwise."""
    paths = _merge_paths(tmp_path)
    _write(paths["parallel"], _PARALLEL)
    _write(paths["serial"], _SERIAL)

    result = _run_merge(
        paths["output"], paths["parallel"], paths["serial"], paths["summary"], (1, 0)
    )

    line = _assert_one_error_line(result)
    assert (
        "parallel pass: pytest exited 1, but its document records exit status 0" in line
    )
    assert not paths["output"].exists()
    assert not paths["summary"].exists()


@pytest.mark.parametrize(
    ("serial", "statuses", "accepted"),
    [
        (_pass_document([], exit_code=5), (0, 5), True),
        (_pass_document([], exit_code=5), (0, 0), False),
        (_SERIAL, (0, 5), False),
        (_pass_document(["b.py::t2"], exit_code=1), (0, 1), True),
        (_pass_document(["b.py::t2"], exit_code=1), (0, 0), False),
    ],
    ids=[
        "five-observed-and-recorded",
        "five-recorded-zero-observed",
        "zero-recorded-five-observed",
        "one-observed-and-recorded",
        "one-recorded-zero-observed",
    ],
)
def test_each_observed_status_must_equal_the_recorded_one(
    tmp_path: Path,
    capsys: pytest.CaptureFixture[str],
    serial: dict[str, Any],
    statuses: tuple[int, int],
    accepted: bool,
) -> None:
    """Raw statuses are compared exactly, 5 (nothing selected) included."""
    paths = _merge_paths(tmp_path)
    _write(paths["parallel"], _PARALLEL)
    _write(paths["serial"], serial)

    status = _merge_in_process(paths, statuses)

    assert (status == 0) is accepted
    assert paths["output"].exists() is accepted
    if not accepted:
        assert "serial pass: pytest exited" in _one_error_line(capsys)


_HEALTHY_SPLIT_SOURCE = """\
import pytest


@pytest.mark.parametrize("case", range(3))
def test_light(case):
    assert case >= 0


@pytest.mark.serial
def test_heavy():
    assert True
"""


@pytest.mark.e2e
def test_swapped_inputs_are_refused(tmp_path: Path) -> None:
    """Two genuine passes that both exited 0, given the wrong way round, are refused.

    Each document records the status its pass exited with either way round,
    so only the serial position's xdist record tells the order. Given the
    right way round, the same two documents merge.
    """
    (tmp_path / "test_split.py").write_text(_HEALTHY_SPLIT_SOURCE, encoding="utf-8")
    parallel = tmp_path / "parallel.json"
    serial = tmp_path / "serial.json"
    _assert_status(
        _run_metrics_pass(
            tmp_path, parallel, "-m", "not serial", "-n", "2", "--dist", "worksteal"
        ),
        0,
    )
    _assert_status(_run_metrics_pass(tmp_path, serial, "-m", "serial", "-n", "0"), 0)
    for path in (parallel, serial):
        assert _json(path)["certification"] == {"complete": True, "reasons": []}

    swapped = _run_merge(
        tmp_path / "swapped.json", serial, parallel, tmp_path / "swapped.md", (0, 0)
    )

    assert _assert_one_error_line(swapped) == (
        "metrics not merged: serial pass: its document records a session with "
        "xdist workers (2 workers), but the serial pass runs without workers; "
        "are the two inputs swapped?"
    )
    assert not (tmp_path / "swapped.json").exists()
    assert not (tmp_path / "swapped.md").exists()

    merged = _run_merge(
        tmp_path / "lane.json", parallel, serial, tmp_path / "lane.md", (0, 0)
    )

    _assert_status(merged, 0)
    assert _json(tmp_path / "lane.json")["inventory"]["node_count"] == 4


@pytest.mark.e2e
def test_exit_zero_beside_a_failed_test_is_refused_by_the_merge_command(
    tmp_path: Path,
) -> None:
    """A document stamped complete whose exit status hides a failure is refused."""
    paths = _merge_paths(tmp_path)
    parallel = copy.deepcopy(_PARALLEL)
    _make_failed_beside_exit_zero(parallel)
    assert parallel["certification"] == {"complete": True, "reasons": []}
    _write(paths["parallel"], parallel)
    _write(paths["serial"], _SERIAL)

    result = _run_merge(
        paths["output"], paths["parallel"], paths["serial"], paths["summary"], (0, 0)
    )

    assert _assert_one_error_line(result) == (
        "metrics not merged: parallel pass: certified complete, but fails "
        "revalidation (exit status 0 beside 1 failed tests)"
    )
    assert not paths["output"].exists()
    assert not paths["summary"].exists()


@pytest.mark.e2e
@pytest.mark.skipif(not Path("/dev/full").exists(), reason="needs /dev/full")
def test_a_success_line_that_cannot_be_written_fails_the_merge(
    tmp_path: Path,
) -> None:
    """stdout that refuses the success line fails the run and removes its files.

    Writing to ``/dev/full`` fails with ENOSPC. The run exits 1 with one line
    on stderr, and nothing is left buffered for the interpreter to fail on
    again at exit (which would print a second line and exit 120).
    """
    paths = _merge_paths(tmp_path)
    _write(paths["parallel"], _PARALLEL)
    _write(paths["serial"], _SERIAL)

    with open("/dev/full", "w", encoding="utf-8") as full:
        result = _run_merge(
            paths["output"],
            paths["parallel"],
            paths["serial"],
            paths["summary"],
            (0, 0),
            stdout=full,
        )

    line = _assert_one_error_line(result)
    assert line.startswith("metrics not merged: OSError: [Errno 28] "), line
    assert not paths["output"].exists()
    assert not paths["summary"].exists()


class _UnflushableStream:
    """A stdout that takes the line into its buffer and fails to flush it."""

    @staticmethod
    def write(text: str) -> int:
        return len(text)

    @staticmethod
    def flush() -> None:
        raise OSError(28, "No space left on device")


@pytest.mark.parametrize(
    ("stream", "reason"),
    [
        (None, "there is no stdout for the success line"),
        (_UnflushableStream(), "OSError: [Errno 28] No space left on device"),
    ],
    ids=["no-stdout", "flush-fails"],
)
def test_a_success_line_that_is_not_written_counts_as_a_failure(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    stream: Any,
    reason: str,
) -> None:
    """The success line is part of success: without it the merge exits 1."""
    paths = _merge_paths(tmp_path)
    _write(paths["parallel"], _PARALLEL)
    _write(paths["serial"], _SERIAL)

    monkeypatch.setattr(sys, "stdout", stream)
    status = _merge_in_process(paths)
    monkeypatch.undo()

    assert status == 1
    assert _one_error_line(capsys) == f"metrics not merged: {reason}"
    assert not paths["output"].exists()
    assert not paths["summary"].exists()


@pytest.mark.parametrize(
    ("parallel", "serial", "reason"),
    [
        (None, _SERIAL, "parallel pass: "),
        ("{not json", _SERIAL, "is not valid JSON"),
        (_PARALLEL, None, "was not written"),
        (_PARALLEL, "{not json", "is not valid JSON"),
        (_PARALLEL, "[1, 2]", "does not hold a JSON object"),
        (_PARALLEL, _without(_SERIAL, "result"), "missing result"),
        (_PARALLEL, _without(_SERIAL, "resources"), "missing resources"),
        (_PARALLEL, _with_node_count(_SERIAL, "1"), "inventory.node_count is '1'"),
        (_PARALLEL, {**_SERIAL, "tests": {}}, "tests is {}"),
        (_PARALLEL, _PARALLEL, "ran in both passes"),
        (_interrupted_document(), _SERIAL, "not certified complete"),
        (_PARALLEL, _interrupted_document(), "not certified complete"),
        (_PARALLEL, _with_bare_warning(_SERIAL), "warnings is ["),
        (_without(_PARALLEL, "environment"), _SERIAL, "missing environment"),
        (_PARALLEL, _with_outcome_counts(_SERIAL, passed=True), "result.outcomes is"),
        (_PARALLEL, _with_node_count(_SERIAL, 1.0), "inventory.node_count is 1.0"),
    ],
    ids=[
        "parallel-missing",
        "parallel-not-json",
        "serial-missing",
        "serial-not-json",
        "serial-not-an-object",
        "serial-missing-result",
        "serial-missing-resources",
        "serial-node-count-as-text",
        "serial-tests-not-a-list",
        "refused-merge",
        "parallel-interrupted",
        "serial-interrupted",
        "serial-warning-the-summary-cannot-render",
        "parallel-without-environment",
        "serial-outcome-count-as-bool",
        "serial-node-count-as-float",
    ],
)
def test_a_failed_merge_writes_nothing_and_says_why_in_one_line(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    parallel: Any,
    serial: Any,
    reason: str,
) -> None:
    """Any input or merge failure exits 1, stages nothing and prints one line."""
    github_summary = tmp_path / "github-step-summary.md"
    monkeypatch.setenv("GITHUB_STEP_SUMMARY", str(github_summary))
    paths = _merge_paths(tmp_path)
    for name, payload in (("parallel", parallel), ("serial", serial)):
        if payload is not None:
            _write(paths[name], payload)

    status = _merge_in_process(paths)

    assert status == 1
    assert reason in _one_error_line(capsys)
    assert not paths["output"].exists()
    assert not paths["summary"].exists()
    assert not github_summary.exists()


@pytest.mark.parametrize("existing", ["output", "summary"])
def test_an_output_that_exists_already_is_refused_and_kept(
    tmp_path: Path, capsys: pytest.CaptureFixture[str], existing: str
) -> None:
    """The merge writes only new files, and never touches one it did not create."""
    paths = _merge_paths(tmp_path)
    _write(paths["parallel"], _PARALLEL)
    _write(paths["serial"], _SERIAL)
    paths[existing].write_text("left by someone else\n", encoding="utf-8")

    status = _merge_in_process(paths)

    assert status == 1
    assert "exists already" in _one_error_line(capsys)
    assert paths[existing].read_text(encoding="utf-8") == "left by someone else\n"
    other = "summary" if existing == "output" else "output"
    assert not paths[other].exists()


@pytest.mark.skipif(
    not hasattr(os, "symlink") or sys.platform == "win32",
    reason="creating a symlink needs privileges on Windows",
)
def test_a_dangling_symlink_at_an_output_is_refused_and_kept(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    """A symlink to nowhere still names a file the merge did not create."""
    paths = _merge_paths(tmp_path)
    _write(paths["parallel"], _PARALLEL)
    _write(paths["serial"], _SERIAL)
    paths["output"].symlink_to(tmp_path / "nowhere.json")

    status = _merge_in_process(paths)

    assert status == 1
    assert "exists already" in _one_error_line(capsys)
    assert paths["output"].is_symlink()
    assert not (tmp_path / "nowhere.json").exists()


def _alias_output_to_summary(paths: dict[str, Path]) -> None:
    paths["summary"] = paths["output"].parent / "." / paths["output"].name


def _alias_serial_to_parallel(paths: dict[str, Path]) -> None:
    paths["serial"] = paths["parallel"]


def _hard_link_serial_to_parallel(paths: dict[str, Path]) -> None:
    paths["serial"].unlink()
    os.link(paths["parallel"], paths["serial"])


def _output_names_an_input(paths: dict[str, Path]) -> None:
    paths["output"] = paths["parallel"]


@pytest.mark.parametrize(
    ("alias", "reason"),
    [
        (_alias_output_to_summary, "--output"),
        (_alias_serial_to_parallel, "parallel"),
        (_hard_link_serial_to_parallel, "parallel"),
        (_output_names_an_input, "exists already"),
    ],
    ids=[
        "output-is-summary",
        "serial-is-parallel",
        "serial-hard-links-parallel",
        "output-is-an-input",
    ],
)
def test_two_paths_naming_one_file_are_refused(
    tmp_path: Path,
    capsys: pytest.CaptureFixture[str],
    alias: Any,
    reason: str,
) -> None:
    """Paths alias by resolved path, or as one existing file (os.path.samefile)."""
    paths = _merge_paths(tmp_path)
    _write(paths["parallel"], _PARALLEL)
    _write(paths["serial"], _SERIAL)
    alias(paths)
    before = {path: path.read_bytes() for path in tmp_path.iterdir()}

    status = _merge_in_process(paths)

    assert status == 1
    line = _one_error_line(capsys)
    assert reason in line
    if reason != "exists already":
        assert "name the same file" in line
    assert {path: path.read_bytes() for path in tmp_path.iterdir()} == before


def test_a_failure_after_staging_removes_only_what_the_merge_created(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    """The document staged before a failed summary write is removed; the rest stay."""
    paths = _merge_paths(tmp_path)
    _write(paths["parallel"], _PARALLEL)
    _write(paths["serial"], _SERIAL)
    unrelated = _write(tmp_path / "unrelated.json", {"keep": True})
    paths["summary"] = tmp_path / "no-such-directory" / "summary.md"
    before = {path: path.read_bytes() for path in tmp_path.iterdir()}

    status = _merge_in_process(paths)

    assert status == 1
    assert "FileNotFoundError" in _one_error_line(capsys)
    assert not paths["output"].exists()
    assert {path: path.read_bytes() for path in tmp_path.iterdir()} == before
    assert json.loads(unrelated.read_text(encoding="utf-8")) == {"keep": True}


def test_a_cleanup_failure_is_reported_beside_the_reason(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
) -> None:
    """A staged file that cannot be removed is named on the same one line."""
    paths = _merge_paths(tmp_path)
    _write(paths["parallel"], _PARALLEL)
    _write(paths["serial"], _SERIAL)
    paths["summary"] = tmp_path / "no-such-directory" / "summary.md"

    def refuse_unlink(self: Path, missing_ok: bool = False) -> None:
        raise PermissionError(f"cannot remove {self.name}")

    monkeypatch.setattr(pytest_ci_metrics_merge.Path, "unlink", refuse_unlink)
    status = _merge_in_process(paths)
    monkeypatch.undo()

    assert status == 1
    line = _one_error_line(capsys)
    assert "FileNotFoundError" in line
    assert f"; also: {paths['output']} could not be removed" in line


def test_any_exception_at_the_command_boundary_is_one_line(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
) -> None:
    """An unexpected error inside the merge is caught, reported and exits 1."""
    paths = _merge_paths(tmp_path)
    _write(paths["parallel"], _PARALLEL)
    _write(paths["serial"], _SERIAL)

    def explode(*args: Any, **kwargs: Any) -> None:
        raise RuntimeError("unexpected\nsecond line")

    monkeypatch.setattr(pytest_ci_metrics_merge, "merge_serial_pass", explode)
    status = _merge_in_process(paths)

    assert status == 1
    assert _one_error_line(capsys) == (
        "metrics not merged: RuntimeError: unexpected second line"
    )
    assert not paths["output"].exists()


def _huge_duration_document() -> str:
    """Return a stamped-complete document whose session took 10**400 seconds."""
    document = copy.deepcopy(_PARALLEL)
    document["phases"]["session"]["duration_seconds"] = 10**400
    return json.dumps(document)


def _deeply_nested_document() -> str:
    """Return JSON nested far deeper than the decoder's recursion limit."""
    depth = 200_000
    return '{"tests": ' + "[" * depth + "]" * depth + "}"


@pytest.mark.e2e
@pytest.mark.parametrize(
    ("serial", "reason"),
    [
        (_huge_duration_document(), "phases.session.duration_seconds is 1000"),
        (_deeply_nested_document(), "RecursionError: "),
    ],
    ids=["integer-duration-10-to-the-400", "deep-nesting"],
)
def test_a_pathological_document_fails_cleanly_through_the_cli(
    tmp_path: Path, serial: str, reason: str
) -> None:
    """Overflow and recursion end as one line, and an unrelated file is untouched."""
    paths = _merge_paths(tmp_path)
    _write(paths["parallel"], _PARALLEL)
    _write(paths["serial"], serial)
    unrelated = _write(tmp_path / "unrelated.json", {"keep": True})
    before = unrelated.read_bytes()

    result = _run_merge(
        paths["output"], paths["parallel"], paths["serial"], paths["summary"], (0, 0)
    )

    assert reason in _assert_one_error_line(result)
    assert unrelated.read_bytes() == before
    assert not paths["output"].exists()
    assert not paths["summary"].exists()


@pytest.mark.parametrize(
    ("status", "message"),
    [
        (None, "the following arguments are required"),
        ("x", "argument --parallel-status: not an exit status: 'x'"),
        ("256", "argument --parallel-status: not an exit status: '256'"),
    ],
    ids=["missing-arguments", "status-not-a-number", "status-out-of-range"],
)
def test_a_usage_error_is_one_line_and_exits_2(
    tmp_path: Path,
    capsys: pytest.CaptureFixture[str],
    status: str | None,
    message: str,
) -> None:
    """argparse's usage text is replaced by one plain line; status 2, nothing written."""
    paths = _merge_paths(tmp_path)
    _write(paths["parallel"], _PARALLEL)
    _write(paths["serial"], _SERIAL)
    argv = ["merge", "--output", str(paths["output"])]
    if status is not None:
        argv += [
            "--summary-output",
            str(paths["summary"]),
            "--parallel-status",
            status,
            "--serial-status",
            "0",
            str(paths["parallel"]),
            str(paths["serial"]),
        ]

    with pytest.raises(SystemExit) as stopped:
        pytest_ci_metrics_merge.main(argv)

    assert stopped.value.code == 2
    lines = capsys.readouterr().err.splitlines()
    assert len(lines) == 1, lines
    assert message in lines[0], lines[0]
    assert not paths["output"].exists()
    assert not paths["summary"].exists()


@pytest.mark.e2e
@pytest.mark.skipif(sys.platform == "win32", reason="POSIX file modes and umask")
@pytest.mark.parametrize(("umask", "mode"), [(0o077, 0o600), (0o022, 0o644)])
def test_staged_files_honour_the_process_umask(
    tmp_path: Path, umask: int, mode: int
) -> None:
    """Both staged files get 0o666 less the umask, and nothing chmods them."""
    paths = _merge_paths(tmp_path)
    _write(paths["parallel"], _PARALLEL)
    _write(paths["serial"], _SERIAL)

    result = _run_merge(
        paths["output"],
        paths["parallel"],
        paths["serial"],
        paths["summary"],
        (0, 0),
        umask=umask,
    )

    _assert_status(result, 0)
    for name in ("output", "summary"):
        assert paths[name].stat().st_mode & 0o777 == mode, name


def test_a_successful_merge_stages_the_document_and_its_summary(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """The staged files describe both passes; inputs stay, GITHUB_STEP_SUMMARY too."""
    github_summary = tmp_path / "github-step-summary.md"
    monkeypatch.setenv("GITHUB_STEP_SUMMARY", str(github_summary))
    paths = _merge_paths(tmp_path)
    _write(paths["parallel"], _PARALLEL)
    _write(paths["serial"], _SERIAL)
    before = {name: paths[name].read_bytes() for name in ("parallel", "serial")}

    status = _merge_in_process(paths)

    assert status == 0
    merged = json.loads(paths["output"].read_text(encoding="utf-8"))
    assert merged["inventory"]["node_count"] == 2
    assert merged["certification"] == {"complete": True, "reasons": []}
    assert {name: paths[name].read_bytes() for name in ("parallel", "serial")} == before
    assert not github_summary.exists()
    summary = paths["summary"].read_text(encoding="utf-8")
    assert summary.count("## Pytest CI metrics") == 1
    assert "| Effective workers (parallel pass) | 1 |" in summary
    assert "| Serial pass tests | 1 |" in summary
    assert "| Serial pass session | 1.500 s |" in summary


def test_the_merged_document_carries_only_fields_a_lane_document_owns(
    tmp_path: Path,
) -> None:
    """Unknown keys stay behind, and both lint readers take the merged tests.

    Unknown keys at the top level, in a section or in a record are dropped; a
    key nested deeper (inside ``environment.hardware`` here) is copied.

    The staged document is moved to a name a source lane uses, as the workflow
    moves it, so each reader infers the lane and none skips the file.
    """
    parallel = copy.deepcopy(_PARALLEL)
    parallel["unknown_top_level"] = {"kept": False}
    parallel["execution"]["unknown_execution"] = 1
    parallel["tests"][0]["unknown_record"] = 1
    parallel["environment"]["hardware"]["unknown_nested"] = 1
    parallel["certification"] = pytest_ci_metrics.certification(parallel)
    assert parallel["certification"]["complete"] is True

    merged = pytest_ci_metrics_merge.merge_serial_pass(parallel, _SERIAL)

    assert set(merged) == {
        "certification",
        "environment",
        "execution",
        "generated_at",
        "inventory",
        "phases",
        "resources",
        "result",
        "schema_version",
        "tests",
        "warnings",
    }
    assert "unknown_execution" not in merged["execution"]
    assert all("unknown_record" not in record for record in merged["tests"])
    # Values nested below a record are copied as they are, not projected.
    assert merged["environment"]["hardware"]["unknown_nested"] == 1

    lane_dir = tmp_path / "ci-metrics"
    lane_dir.mkdir()
    lane_path = _write(lane_dir / "unit-cp312-manylinux-x86_64.json", merged)
    node_ids = {"a.py::t1", "b.py::t2"}
    for phase in check_cost_markers.PHASES:
        skipped: list[str] = []
        costs, sources = check_cost_markers.load_tests(
            [lane_dir], phase=phase, skipped=skipped
        )
        assert (skipped, sources) == ([], [lane_path.name])
        assert {cost.node_id for cost in costs} == node_ids
    skipped = []
    (artefact,) = check_test_duration.load_artefacts([lane_dir], skipped=skipped)
    assert skipped == []
    assert {cost.node_id for cost in artefact.tests} == node_ids


def test_a_top_level_kind_is_never_certified() -> None:
    """The lint readers skip a document with a sidecar kind, so it never validates."""
    document = {**_PARALLEL, "kind": "wheel-job-ci-metrics"}

    reasons = validate_lane_document(document)

    assert any(reason.startswith("a top-level kind ") for reason in reasons)


def test_a_document_from_one_pass_keeps_the_plain_labels() -> None:
    """Without a serial pass the worker rows need no scope."""
    lines = "\n".join(pytest_ci_metrics.summary_lines(_PARALLEL))

    assert "| Effective workers | 1 |" in lines
    assert "parallel pass" not in lines
    assert "Serial pass" not in lines
