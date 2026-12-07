"""Low-overhead, machine-readable metrics for SUEWS pytest jobs.

Load this module as a pytest plugin and set ``SUEWS_CI_METRICS`` to the output
path. The plugin performs no additional collection or test execution: it only
records timestamps and data already exposed by pytest hooks. On Linux, a small
background sampler reads procfs for process-tree CPU time and peak RSS. On
every platform each xdist worker also reports its own peak resident set size
(``getrusage`` on POSIX, ``GetProcessMemoryInfo`` on Windows) so per-worker
memory can be compared where procfs is unavailable.

Per-test records (the ``tests`` key) are additive to schema version 2: every
consumer written against v2 reads only the keys it knows, so the version is
unchanged. Each record carries the node id, its marker names, the outcome, and
wall and CPU seconds per phase (setup, call, teardown). CPU is the delta of
``os.times()`` (user + system for the process and its reaped children) taken
around each phase in the process that runs the test, so an xdist worker
measures its own tests and a CLI test that spawns a subprocess is charged for
it. The values travel to the controller as attributes on the phase
``TestReport``; xdist serialises the report's ``__dict__`` verbatim.

``environment.hardware`` is also additive to schema version 2. It names the
processor model, the logical CPU count and, on Linux, the machine vendor and
product the firmware reports, so a duration consumer can compare a run with
earlier runs on the same kind of hardware: hosted runners of one label differ in
how much each kind of test slows down, not only in overall speed. Each value is
``None`` when the platform does not expose it.

A lane that runs its ``serial`` modules in a second pytest invocation, without
xdist workers, can still publish one document: ``merge --output`` combines
the two passes' documents (``merge_serial_pass``) into the lane's document,
so the per-test records, outcomes and inventory cover both passes while
``execution`` keeps describing the parallel pass and gains an additive
``serial_pass`` summary. The lane's document is written only when both
passes finished and the merge is exact.
"""

from __future__ import annotations

import argparse
from collections import Counter
import ctypes
from ctypes import wintypes
from dataclasses import dataclass, field
from datetime import UTC, datetime
import hashlib
import json
import os
from pathlib import Path
import platform
import re
from statistics import median
import string
import subprocess
import sys
import tempfile
from threading import Event, Thread
import time
from typing import Any
import warnings

import pytest

try:
    import resource
except ImportError:  # Windows has no resource module.
    resource = None

SCHEMA_VERSION = 2
# Longest hardware description kept; firmware strings are short in practice.
HARDWARE_TEXT_LIMIT = 120
SUMMARY_WARNING_LIMIT = 10
OUTCOME_NAMES = ("passed", "failed", "skipped", "xfailed", "xpassed")
TEST_PHASES = ("setup", "call", "teardown")
CPU_METHOD = "os.times"
# Attribute names on the phase TestReport that carry per-test measurements
# from the executing process to the controller.
REPORT_CPU_ATTR = "suews_cpu_seconds"
REPORT_MARKERS_ATTR = "suews_markers"
REPORT_MARKER_REASONS_ATTR = "suews_marker_reasons"
# Cost markers whose `reason=` keyword is recorded beside the marker name.
COST_MARKERS = ("medium", "slow")
DEFAULT_SAMPLE_INTERVAL_SECONDS = 0.25
_ADDRESS_RE = re.compile(r"0x[0-9a-fA-F]+")
_UUID_RE = re.compile(
    r"\b[0-9a-fA-F]{8}-[0-9a-fA-F]{4}-[1-5][0-9a-fA-F]{3}-"
    r"[89abAB][0-9a-fA-F]{3}-[0-9a-fA-F]{12}\b"
)


@dataclass
class _WorkerMetrics:
    """Measurements attributed to one xdist worker."""

    node_ids: set[str] = field(default_factory=set)
    busy_duration_seconds: float = 0.0
    finished_at_seconds: float | None = None
    peak_rss: dict[str, Any] | None = None


@dataclass
class _TestMetrics:
    """Per-phase measurements for one collected test, gathered from its reports."""

    markers: list[str] = field(default_factory=list)
    marker_reasons: dict[str, str] = field(default_factory=dict)
    wall_seconds: dict[str, float] = field(default_factory=dict)
    cpu_seconds: dict[str, float] = field(default_factory=dict)


@dataclass
class _MetricsState:
    """Mutable measurements for one pytest controller process."""

    session_started: float = 0.0
    test_phase_started: float = 0.0
    collection_seconds: float = 0.0
    tests_seconds: float = 0.0
    node_ids: list[str] = field(default_factory=list)
    warning_counts: Counter[tuple[str, str]] = field(default_factory=Counter)
    warning_samples: dict[tuple[str, str], str] = field(default_factory=dict)
    node_outcomes: dict[str, str] = field(default_factory=dict)
    tests: dict[str, _TestMetrics] = field(default_factory=dict)
    workers: dict[str, _WorkerMetrics] = field(default_factory=dict)
    effective_worker_count: int = 1
    uses_xdist: bool = False
    resource_sampler: ProcfsSampler | None = None

    def reset(self, *, collect_resources: bool) -> None:
        """Clear measurements when pytest is invoked again in one process."""
        if self.resource_sampler is not None:
            self.resource_sampler.stop()
        self.session_started = time.perf_counter()
        self.test_phase_started = 0.0
        self.collection_seconds = 0.0
        self.tests_seconds = 0.0
        self.node_ids.clear()
        self.warning_counts.clear()
        self.warning_samples.clear()
        self.node_outcomes.clear()
        self.tests.clear()
        self.workers.clear()
        self.effective_worker_count = 1
        self.uses_xdist = False
        self.resource_sampler = ProcfsSampler.from_environment()
        if collect_resources:
            self.resource_sampler.start()


class ProcfsSampler:
    """Sample the current process tree through Linux procfs."""

    def __init__(
        self,
        interval_seconds: float,
        *,
        proc_root: Path = Path("/proc"),
    ) -> None:
        self.interval_seconds = interval_seconds
        self.proc_root = proc_root
        self.root_pid = os.getpid()
        self.stop_event = Event()
        self.thread: Thread | None = None
        self.sample_count = 0
        self.peak_rss_bytes = 0
        self.cpu_seconds_by_process: dict[tuple[int, int], float] = {}
        self.error_reason: str | None = None
        self.supported = sys.platform.startswith("linux") and proc_root.is_dir()
        self.clock_ticks = float(os.sysconf("SC_CLK_TCK")) if self.supported else 1.0
        self.page_size = int(os.sysconf("SC_PAGE_SIZE")) if self.supported else 1

    @classmethod
    def from_environment(cls) -> ProcfsSampler:
        """Build a sampler with a bounded user-selectable interval."""
        raw_interval = os.environ.get("SUEWS_CI_RESOURCE_SAMPLE_INTERVAL", "")
        try:
            interval = (
                float(raw_interval) if raw_interval else DEFAULT_SAMPLE_INTERVAL_SECONDS
            )
        except ValueError:
            interval = DEFAULT_SAMPLE_INTERVAL_SECONDS
        return cls(min(5.0, max(0.05, interval)))

    def start(self) -> None:
        """Start sampling when procfs is supported."""
        if not self.supported:
            return
        self.thread = Thread(target=self._run, name="suews-ci-resources", daemon=True)
        self.thread.start()

    def stop(self) -> None:
        """Stop sampling and retain the last CPU value for exited children."""
        if self.thread is None:
            return
        self.stop_event.set()
        self.thread.join(timeout=max(1.0, self.interval_seconds * 2))
        self.thread = None

    def measurements(self) -> dict[str, Any]:
        """Return resource values with explicit support metadata."""
        base = {
            "sample_count": self.sample_count,
            "sample_interval_seconds": round(self.interval_seconds, 6),
        }
        if not self.supported:
            reason = "Process-tree sampling requires Linux procfs."
            return {
                **base,
                "process_tree_cpu_seconds": _unavailable("seconds", reason),
                "process_tree_peak_rss_bytes": _unavailable("bytes", reason),
            }
        if self.sample_count == 0:
            reason = self.error_reason or "No readable procfs samples were captured."
            return {
                **base,
                "process_tree_cpu_seconds": _unavailable(
                    "seconds", reason, status="error"
                ),
                "process_tree_peak_rss_bytes": _unavailable(
                    "bytes", reason, status="error"
                ),
            }
        return {
            **base,
            "process_tree_cpu_seconds": _available(
                "seconds",
                round(sum(self.cpu_seconds_by_process.values()), 6),
            ),
            "process_tree_peak_rss_bytes": _available("bytes", self.peak_rss_bytes),
        }

    def _run(self) -> None:
        """Sample immediately, then at the configured interval."""
        while not self.stop_event.is_set():
            try:
                self._sample()
            except (OSError, ValueError) as error:
                self.error_reason = f"procfs sample failed: {type(error).__name__}"
            self.stop_event.wait(self.interval_seconds)
        try:
            self._sample()
        except (OSError, ValueError) as error:
            self.error_reason = f"final procfs sample failed: {type(error).__name__}"

    def _sample(self) -> None:
        """Read current descendants while tolerating child exit races."""
        pending = [self.root_pid]
        seen: set[int] = set()
        total_rss_bytes = 0
        root_read = False
        while pending:
            pid = pending.pop()
            if pid in seen:
                continue
            seen.add(pid)
            pending.extend(_proc_children(pid, proc_root=self.proc_root))
            process = read_proc_process(
                pid,
                self.clock_ticks,
                self.page_size,
                proc_root=self.proc_root,
            )
            if process is None:
                continue
            start_time, cpu_seconds, rss_bytes = process
            root_read = root_read or pid == self.root_pid
            key = (pid, start_time)
            self.cpu_seconds_by_process[key] = max(
                cpu_seconds,
                self.cpu_seconds_by_process.get(key, 0.0),
            )
            total_rss_bytes += rss_bytes
        if root_read:
            self.sample_count += 1
            self.peak_rss_bytes = max(self.peak_rss_bytes, total_rss_bytes)


def _proc_children(pid: int, *, proc_root: Path = Path("/proc")) -> list[int]:
    """Return direct children for a live Linux process."""
    path = proc_root / str(pid) / "task" / str(pid) / "children"
    try:
        content = path.read_text(encoding="utf-8").strip()
    except (FileNotFoundError, PermissionError, ProcessLookupError, OSError):
        return []
    return [int(child) for child in content.split()] if content else []


def read_proc_process(
    pid: int,
    clock_ticks: float,
    page_size: int,
    *,
    proc_root: Path = Path("/proc"),
) -> tuple[int, float, int] | None:
    """Read start time, cumulative CPU and resident pages from procfs stat."""
    path = proc_root / str(pid) / "stat"
    try:
        stat = path.read_text(encoding="utf-8")
        fields = stat[stat.rfind(")") + 2 :].split()
        cpu_seconds = (float(fields[11]) + float(fields[12])) / clock_ticks
        start_time = int(fields[19])
        rss_bytes = max(0, int(fields[21])) * page_size
    except (
        FileNotFoundError,
        PermissionError,
        ProcessLookupError,
        OSError,
        ValueError,
        IndexError,
    ):
        return None
    return start_time, cpu_seconds, rss_bytes


def _available(
    unit: str,
    value: Any,
    *,
    method: str = "linux-procfs-sampling",
) -> dict[str, Any]:
    """Build a populated resource measurement."""
    return {
        "available": True,
        "method": method,
        "reason": None,
        "status": "sampled",
        "unit": unit,
        "value": value,
    }


def _unavailable(
    unit: str,
    reason: str,
    *,
    status: str = "unavailable",
) -> dict[str, Any]:
    """Build an explicit unavailable resource measurement."""
    return {
        "available": False,
        "method": None,
        "reason": reason,
        "status": status,
        "unit": unit,
        "value": None,
    }


WORKER_OUTPUT_PEAK_RSS_KEY = "suews_ci_metrics_peak_rss_bytes"
WORKER_PEAK_RSS_MISSING_REASON = "Worker exited without reporting its peak RSS."


def process_peak_rss_bytes() -> dict[str, Any]:
    """Return the calling process's own peak resident set size in bytes.

    Unlike the procfs sampler this covers one process, not its children, and
    works on Linux, macOS and Windows. Each xdist worker reports this value to
    the controller; in a serial run the controller's own value is the test
    process's peak.
    """
    if sys.platform.startswith("win"):
        return _windows_peak_working_set_bytes()
    if resource is None:  # pragma: no cover - POSIX always ships resource
        return _unavailable("bytes", "The resource module is unavailable.")
    max_rss = resource.getrusage(resource.RUSAGE_SELF).ru_maxrss
    # ru_maxrss is bytes on macOS and kibibytes on Linux and the BSDs.
    scale = 1 if sys.platform == "darwin" else 1024
    return _available("bytes", int(max_rss) * scale, method="getrusage-ru-maxrss")


class _ProcessMemoryCounters(ctypes.Structure):
    """PROCESS_MEMORY_COUNTERS from psapi.h (SIZE_T fields are pointer-sized)."""

    _fields_ = [
        ("cb", wintypes.DWORD),
        ("PageFaultCount", wintypes.DWORD),
        ("PeakWorkingSetSize", ctypes.c_size_t),
        ("WorkingSetSize", ctypes.c_size_t),
        ("QuotaPeakPagedPoolUsage", ctypes.c_size_t),
        ("QuotaPagedPoolUsage", ctypes.c_size_t),
        ("QuotaPeakNonPagedPoolUsage", ctypes.c_size_t),
        ("QuotaNonPagedPoolUsage", ctypes.c_size_t),
        ("PagefileUsage", ctypes.c_size_t),
        ("PeakPagefileUsage", ctypes.c_size_t),
    ]


def _windows_memory_info_prototype() -> tuple[Any, Any]:
    """Bind GetCurrentProcess and GetProcessMemoryInfo with declared prototypes.

    The prototypes must be declared: without ``restype`` and ``argtypes``
    ctypes passes the pseudo-handle from ``GetCurrentProcess`` (``(HANDLE)-1``)
    as a 32-bit int, and on 64-bit Windows ``GetProcessMemoryInfo`` rejects the
    truncated handle with ERROR_INVALID_HANDLE (6).
    """
    psapi = ctypes.WinDLL("psapi", use_last_error=True)
    kernel32 = ctypes.WinDLL("kernel32", use_last_error=True)
    get_current_process = kernel32.GetCurrentProcess
    get_current_process.argtypes = []
    get_current_process.restype = wintypes.HANDLE
    get_process_memory_info = psapi.GetProcessMemoryInfo
    get_process_memory_info.argtypes = [
        wintypes.HANDLE,
        ctypes.POINTER(_ProcessMemoryCounters),
        wintypes.DWORD,
    ]
    get_process_memory_info.restype = wintypes.BOOL
    return get_current_process, get_process_memory_info


def _windows_peak_working_set_bytes() -> dict[str, Any]:
    """Read PeakWorkingSetSize for the current process through psapi.

    Any failure is reported as an explicit ``error`` measurement, never raised.
    """
    counters = _ProcessMemoryCounters()
    counters.cb = ctypes.sizeof(counters)
    try:
        get_current_process, get_process_memory_info = _windows_memory_info_prototype()
        succeeded = get_process_memory_info(
            get_current_process(), ctypes.byref(counters), counters.cb
        )
    except (OSError, AttributeError) as error:
        return _unavailable(
            "bytes", f"GetProcessMemoryInfo unavailable: {error}", status="error"
        )
    if not succeeded:
        code = ctypes.get_last_error()
        return _unavailable(
            "bytes",
            f"GetProcessMemoryInfo failed with error {code}: "
            f"{ctypes.FormatError(code).strip()}",
            status="error",
        )
    return _available(
        "bytes", int(counters.PeakWorkingSetSize), method="win32-peak-working-set"
    )


_STATE = _MetricsState()


def _hardware_text(raw: str | None) -> str | None:
    """Collapse whitespace, keep printable ASCII and cap the length."""
    if raw is None:
        return None
    text = " ".join(raw.split())
    text = "".join(char if " " <= char <= "~" else "?" for char in text)
    return text[:HARDWARE_TEXT_LIMIT] or None


def _read_text(path: Path) -> str | None:
    """Return a small file's text, or ``None`` if it cannot be read."""
    try:
        return path.read_text(encoding="utf-8", errors="replace")
    except OSError:
        return None


def _linux_cpu_model(proc_root: Path) -> str | None:
    """Return the first ``model name`` in ``/proc/cpuinfo`` (x86) or ``None``."""
    cpuinfo = _read_text(proc_root / "cpuinfo")
    if cpuinfo is None:
        return None
    for line in cpuinfo.splitlines():
        key, separator, value = line.partition(":")
        if separator and key.strip() == "model name":
            return value
    return None


def _macos_cpu_model() -> str | None:
    """Return the macOS processor brand string, or ``None``.

    Output is read as bytes and decoded leniently, so an odd byte cannot raise
    while the session is finishing and stop the artefact being written.
    """
    try:
        result = subprocess.run(
            ["sysctl", "-n", "machdep.cpu.brand_string"],
            capture_output=True,
            check=False,
            timeout=5,
        )
    except (OSError, subprocess.SubprocessError):
        return None
    if result.returncode != 0:
        return None
    return result.stdout.decode("utf-8", errors="replace")


def runner_hardware(
    *,
    platform_name: str | None = None,
    proc_root: Path = Path("/proc"),
    dmi_root: Path = Path("/sys/class/dmi/id"),
) -> dict[str, Any]:
    """Describe the machine the tests ran on.

    Parameters
    ----------
    platform_name : str, optional
        ``sys.platform`` value to describe; defaults to the running platform.
    proc_root, dmi_root : Path
        Linux procfs root and the world-readable DMI directory, injectable so
        tests can describe a fixture machine.

    Returns
    -------
    dict[str, Any]
        ``cpu_model``, ``logical_cpus``, ``machine_vendor`` and
        ``machine_product``; any value the platform does not expose is ``None``.

    Notes
    -----
    ``cpu_model`` is what each platform reports, not a normalised name. On
    Linux it is the first ``model name`` line of ``/proc/cpuinfo``, which x86
    kernels write and many ARM kernels do not, so it can be ``None`` on a
    readable file. On Windows it is ``PROCESSOR_IDENTIFIER``, a family, model
    and stepping string that several marketed processors can share. A consumer
    grouping runs by hardware should treat ``None`` as unknown, not as one
    group.
    """
    platform_name = sys.platform if platform_name is None else platform_name
    cpu_model: str | None = None
    vendor: str | None = None
    product: str | None = None
    if platform_name.startswith("linux"):
        cpu_model = _linux_cpu_model(proc_root)
        vendor = _read_text(dmi_root / "sys_vendor")
        product = _read_text(dmi_root / "product_name")
    elif platform_name == "darwin":
        cpu_model = _macos_cpu_model()
    elif platform_name.startswith("win"):
        cpu_model = os.environ.get("PROCESSOR_IDENTIFIER")
    return {
        "cpu_model": _hardware_text(cpu_model),
        "logical_cpus": os.cpu_count(),
        "machine_product": _hardware_text(product),
        "machine_vendor": _hardware_text(vendor),
    }


def _normalise_node_ids(node_ids: list[str]) -> list[str]:
    """Return stable, sorted node IDs without duplicates."""
    return sorted(set(node_ids))


def _inventory(node_ids: list[str]) -> dict[str, Any]:
    """Build the stable test-coverage fingerprint."""
    normalised = _normalise_node_ids(node_ids)
    digest = hashlib.sha256("\n".join(normalised).encode()).hexdigest()
    return {
        "node_count": len(normalised),
        "node_id_sha256": digest,
    }


def _normalise_warning_message(message: str) -> str:
    """Replace volatile path, address and UUID components before hashing."""
    normalised = message
    workspace = os.environ.get("GITHUB_WORKSPACE")
    if workspace:
        normalised = normalised.replace(workspace, "<workspace>")
        normalised = normalised.replace(workspace.replace("/", "\\"), "<workspace>")

    temp_root = tempfile.gettempdir().rstrip("/\\")
    roots = {temp_root}
    if temp_root.startswith("/var/"):
        roots.add("/private" + temp_root)
    for root in sorted(roots, key=len, reverse=True):
        pattern = re.compile(re.escape(root) + r"[/\\](?:tmp|pytest-of-)[^/\\\s:]+")
        normalised = pattern.sub("<temp>", normalised)
    normalised = re.sub(
        r"(?:/tmp|/var/tmp)[/\\](?:tmp|pytest-of-)[^/\\\s:]+",
        "<temp>",
        normalised,
    )
    normalised = re.sub(
        r"[A-Za-z]:\\[^\s:]*\\Temp\\(?:tmp|pytest-of-)[^\\\s:]+",
        "<temp>",
        normalised,
        flags=re.IGNORECASE,
    )
    normalised = _ADDRESS_RE.sub("0x<address>", normalised)
    return _UUID_RE.sub("<uuid>", normalised)


def _warning_records() -> list[dict[str, Any]]:
    """Group warnings by category and normalised message fingerprint."""
    records = []
    for (category, normalised_message), count in sorted(_STATE.warning_counts.items()):
        fingerprint = hashlib.sha256(
            f"{category}\n{normalised_message}".encode()
        ).hexdigest()
        key = (category, normalised_message)
        records.append({
            "category": category,
            "count": count,
            "fingerprint": fingerprint,
            "message": _STATE.warning_samples[key],
            "normalised_message": normalised_message,
        })
    return records


def _outcomes() -> dict[str, int]:
    """Return stable outcome keys, including zero-count outcomes."""
    counts = Counter(_STATE.node_outcomes.values())
    return {name: counts[name] for name in OUTCOME_NAMES}


def _worker_records() -> tuple[list[dict[str, Any]], float, float]:
    """Serialise assignments and final-test completion spread."""
    records = []
    finishes = []
    for worker_id, worker in sorted(_STATE.workers.items()):
        node_ids = sorted(worker.node_ids)
        inventory = _inventory(node_ids)
        finish = (
            None
            if worker.finished_at_seconds is None
            else round(worker.finished_at_seconds, 6)
        )
        if finish is not None:
            finishes.append(finish)
        records.append({
            "busy_duration_seconds": round(worker.busy_duration_seconds, 6),
            "finished_at_seconds": finish,
            **inventory,
            "node_ids": node_ids,
            "peak_rss_bytes": worker.peak_rss
            or _unavailable("bytes", WORKER_PEAK_RSS_MISSING_REASON),
            "worker_id": worker_id,
        })
    if len(finishes) < 2:
        return records, 0.0, 0.0
    latest = max(finishes)
    return (
        records,
        round(latest - min(finishes), 6),
        round(latest - median(finishes), 6),
    )


def _phase_seconds(values: dict[str, float]) -> dict[str, float]:
    """Serialise per-phase seconds with an explicit total; a missing phase is 0."""
    phases = {phase: round(values.get(phase, 0.0), 6) for phase in TEST_PHASES}
    phases["total"] = round(sum(values.get(phase, 0.0) for phase in TEST_PHASES), 6)
    return phases


def _test_records() -> list[dict[str, Any]]:
    """Serialise one record per collected test, sorted by node id."""
    records = []
    for node_id in sorted(set(_STATE.tests) | set(_STATE.node_outcomes)):
        test = _STATE.tests.get(node_id, _TestMetrics())
        records.append({
            "cpu_method": CPU_METHOD,
            "cpu_seconds": _phase_seconds(test.cpu_seconds),
            "marker_reasons": dict(sorted(test.marker_reasons.items())),
            "markers": sorted(test.markers),
            "node_id": node_id,
            "outcome": _STATE.node_outcomes.get(node_id),
            "wall_seconds": _phase_seconds(test.wall_seconds),
        })
    return records


def _metrics(exit_code: int, session_seconds: float) -> dict[str, Any]:
    """Serialise the current controller measurements."""

    def duration(seconds: float) -> dict[str, float]:
        return {"duration_seconds": round(seconds, 6)}

    workers, finish_skew, tail_over_median = _worker_records()
    sampler = _STATE.resource_sampler or ProcfsSampler.from_environment()
    return {
        "schema_version": SCHEMA_VERSION,
        "generated_at": datetime.now(UTC).isoformat().replace("+00:00", "Z"),
        "environment": {
            "github_job": os.environ.get("GITHUB_JOB"),
            "hardware": runner_hardware(),
            "python": platform.python_version(),
            "runner_arch": os.environ.get("RUNNER_ARCH"),
            "runner_os": os.environ.get("RUNNER_OS"),
        },
        "result": {"exit_code": exit_code, "outcomes": _outcomes()},
        "phases": {
            "collection": duration(_STATE.collection_seconds),
            "session": duration(session_seconds),
            "tests": duration(_STATE.tests_seconds),
        },
        "inventory": _inventory(_STATE.node_ids),
        "execution": {
            "effective_worker_count": _STATE.effective_worker_count,
            "worker_finish_skew_seconds": finish_skew,
            "worker_tail_over_median_seconds": tail_over_median,
            "workers": workers,
            "xdist": _STATE.uses_xdist,
        },
        "resources": {
            **sampler.measurements(),
            "controller_peak_rss_bytes": process_peak_rss_bytes(),
        },
        "tests": _test_records(),
        "warnings": _warning_records(),
    }


def _write_json(path: Path, metrics: dict[str, Any]) -> None:
    """Write the artefact atomically so failed writes cannot leave partial JSON."""
    path.parent.mkdir(parents=True, exist_ok=True)
    temporary_path = path.with_suffix(path.suffix + ".tmp")
    temporary_path.write_text(
        json.dumps(metrics, indent=2, sort_keys=True) + "\n",
        encoding="utf-8",
    )
    temporary_path.replace(path)


def _format_bytes(measurement: dict[str, Any]) -> str:
    """Render a byte measurement as MiB, or its status when unavailable."""
    if not measurement["available"]:
        return measurement["status"]
    return f"{measurement['value'] / (1024 * 1024):.1f} MiB"


def _markdown_cell_text(text: str) -> str:
    """Backslash-escape ASCII punctuation so text renders literally in a table cell."""
    return "".join(f"\\{char}" if char in string.punctuation else char for char in text)


def _hardware_summary(environment: dict[str, Any]) -> str:
    """Render the processor model and logical CPU count for the step summary."""
    hardware = environment.get("hardware") or {}
    cpu_model = hardware.get("cpu_model")
    model_text = _markdown_cell_text(cpu_model) if cpu_model else "unknown"
    logical_cpus = hardware.get("logical_cpus")
    if logical_cpus is None:
        return f"{model_text} (logical CPU count unknown)"
    return f"{model_text} ({logical_cpus} logical)"


def _max_worker_peak(execution: dict[str, Any]) -> str:
    """Render the largest worker peak RSS, or ``none`` without measured workers."""
    worker_peaks = [
        worker["peak_rss_bytes"]["value"]
        for worker in execution["workers"]
        if worker["peak_rss_bytes"]["available"]
    ]
    if not worker_peaks:
        return "none"
    return f"{max(worker_peaks) / (1024 * 1024):.1f} MiB"


def _serial_pass_rows(execution: dict[str, Any]) -> tuple[str, list[str]]:
    """Return the worker rows' scope label and the serial pass's own rows.

    After a merge the worker rows describe the parallel pass only, while the
    counts and phases cover both passes; the label says so, and two rows show
    the second pass.
    """
    serial_pass = execution.get("serial_pass")
    if not serial_pass:
        return "", []
    return " (parallel pass)", [
        f"| Serial pass tests | {serial_pass['node_count']} |",
        f"| Serial pass session | {serial_pass['session_seconds']:.3f} s |",
    ]


def _summary_lines(
    metrics: dict[str, Any], heading: str = "## Pytest CI metrics"
) -> list[str]:
    """Render a document as the step summary's table and grouped warnings."""
    phases = metrics["phases"]
    inventory = metrics["inventory"]
    execution = metrics["execution"]
    resources = metrics["resources"]
    warning_records = metrics["warnings"]
    cpu = resources["process_tree_cpu_seconds"]
    rss = resources["process_tree_peak_rss_bytes"]
    cpu_value = f"{cpu['value']:.3f} s" if cpu["available"] else cpu["status"]
    scope, serial_rows = _serial_pass_rows(execution)
    lines = [
        heading,
        "",
        "| Measurement | Value |",
        "|---|---:|",
        f"| Runner CPU | {_hardware_summary(metrics['environment'])} |",
        f"| Collected tests | {inventory['node_count']} |",
        f"| Effective workers{scope} | {execution['effective_worker_count']} |",
        f"| Collection | {phases['collection']['duration_seconds']:.3f} s |",
        f"| Tests | {phases['tests']['duration_seconds']:.3f} s |",
        f"| Session | {phases['session']['duration_seconds']:.3f} s |",
        f"| Worker finish skew{scope} | "
        f"{execution['worker_finish_skew_seconds']:.3f} s |",
        *serial_rows,
        f"| Process-tree CPU | {cpu_value} |",
        f"| Process-tree peak RSS | {_format_bytes(rss)} |",
        "| Controller peak RSS | "
        f"{_format_bytes(resources['controller_peak_rss_bytes'])} |",
        f"| Max worker peak RSS{scope} | {_max_worker_peak(execution)} |",
        "",
        f"Coverage fingerprint: `{inventory['node_id_sha256']}`",
        "",
        "### Grouped warnings",
        "",
    ]
    if warning_records:
        ordered_warnings = sorted(
            warning_records,
            key=lambda record: (-record["count"], record["fingerprint"]),
        )
        lines.extend(
            f"- {record['count']} x {record['category']}: {record['message']} "
            f"(`{record['fingerprint'][:12]}`)"
            for record in ordered_warnings[:SUMMARY_WARNING_LIMIT]
        )
        hidden_count = len(ordered_warnings) - SUMMARY_WARNING_LIMIT
        if hidden_count > 0:
            lines.append(
                f"- {hidden_count} additional warning fingerprints are in the JSON artefact."
            )
    else:
        lines.append("No warnings recorded.")
    lines.append("")
    return lines


def _write_step_summary(path: Path, lines: list[str]) -> None:
    """Append lines to the GitHub Actions step summary."""
    path.parent.mkdir(parents=True, exist_ok=True)
    with path.open("a", encoding="utf-8") as summary:
        summary.write("\n".join(lines))


def _append_step_summary(path: Path, metrics: dict[str, Any]) -> None:
    """Append a compact human view to the GitHub Actions step summary."""
    _write_step_summary(path, _summary_lines(metrics))


def pytest_sessionstart(session: pytest.Session) -> None:
    """Reset state and start whole-session and resource measurements."""
    output_requested = bool(os.environ.get("SUEWS_CI_METRICS"))
    is_worker = hasattr(session.config, "workerinput")
    _STATE.reset(collect_resources=output_requested and not is_worker)


@pytest.hookimpl(hookwrapper=True)
def pytest_collection(session: pytest.Session):
    """Measure collection without issuing an additional collection pass."""
    started = time.perf_counter()
    yield
    _STATE.collection_seconds += time.perf_counter() - started


def pytest_collection_finish(session: pytest.Session) -> None:
    """Capture node IDs for serial pytest runs."""
    if session.items:
        _STATE.node_ids = [item.nodeid for item in session.items]


@pytest.hookimpl(optionalhook=True)
def pytest_xdist_setupnodes(config: pytest.Config, specs: list[Any]) -> None:
    """Capture the resolved worker count, including ``-n auto`` runs."""
    _STATE.uses_xdist = True
    _STATE.effective_worker_count = len(specs)
    for spec in specs:
        _STATE.workers.setdefault(str(spec.id), _WorkerMetrics())


@pytest.hookimpl(optionalhook=True)
def pytest_testnodedown(node: Any, error: object | None) -> None:
    """Keep the peak RSS each worker reported in its final output."""
    worker = _STATE.workers.setdefault(str(node.gateway.id), _WorkerMetrics())
    output = getattr(node, "workeroutput", None)
    reported = (
        output.get(WORKER_OUTPUT_PEAK_RSS_KEY) if isinstance(output, dict) else None
    )
    if isinstance(reported, dict):
        worker.peak_rss = reported
    elif error is not None:
        worker.peak_rss = _unavailable(
            "bytes", f"Worker went down with an error: {error}", status="error"
        )


@pytest.hookimpl(optionalhook=True)
def pytest_xdist_node_collection_finished(node: Any, ids: list[str]) -> None:
    """Capture the common xdist inventory reported by the first worker."""
    if not _STATE.node_ids:
        _STATE.node_ids = list(ids)


@pytest.hookimpl(hookwrapper=True)
def pytest_runtestloop(session: pytest.Session):
    """Measure the test phase around pytest's existing run loop."""
    started = time.perf_counter()
    _STATE.test_phase_started = started
    yield
    _STATE.tests_seconds += time.perf_counter() - started


def _cpu_clock() -> float:
    """CPU seconds consumed so far by this process and its reaped children."""
    times = os.times()
    return times.user + times.system + times.children_user + times.children_system


_CPU_STASH = pytest.StashKey[dict[str, float]]()


def _measure_phase(item: pytest.Item, phase: str):
    """Wrap one runtest phase and stash its CPU delta on the item."""
    started = _cpu_clock()
    yield
    item.stash.setdefault(_CPU_STASH, {})[phase] = max(0.0, _cpu_clock() - started)


@pytest.hookimpl(hookwrapper=True)
def pytest_runtest_setup(item: pytest.Item):
    """Measure the CPU cost of fixture setup in the executing process."""
    yield from _measure_phase(item, "setup")


@pytest.hookimpl(hookwrapper=True)
def pytest_runtest_call(item: pytest.Item):
    """Measure the CPU cost of the test body in the executing process."""
    yield from _measure_phase(item, "call")


@pytest.hookimpl(hookwrapper=True)
def pytest_runtest_teardown(item: pytest.Item, nextitem: pytest.Item | None):
    """Measure the CPU cost of fixture teardown in the executing process."""
    del nextitem
    yield from _measure_phase(item, "teardown")


@pytest.hookimpl(hookwrapper=True)
def pytest_runtest_makereport(item: pytest.Item, call: pytest.CallInfo):
    """Attach the phase's CPU delta and the item's marker names to its report.

    The phase hookwrapper above has already run to completion when pytest
    builds the report, so the stash holds this phase's value. Plain attributes
    survive xdist because it serialises the report's ``__dict__`` and rebuilds
    it through ``TestReport(**kwargs)``.
    """
    outcome = yield
    report = outcome.get_result()
    cpu_by_phase = item.stash.get(_CPU_STASH, {})
    if call.when in cpu_by_phase:
        setattr(report, REPORT_CPU_ATTR, round(cpu_by_phase[call.when], 6))
    if call.when == "setup":
        setattr(
            report,
            REPORT_MARKERS_ATTR,
            sorted({marker.name for marker in item.iter_markers()}),
        )
        setattr(report, REPORT_MARKER_REASONS_ATTR, _marker_reasons(item))


def _marker_reasons(item: pytest.Item) -> dict[str, str]:
    """Collect ``reason=`` keyword arguments from the cost markers on an item.

    ``pytest.mark.slow(reason="...")`` is how a test states that it stays out
    of routine PR runs for a cause other than CPU cost; the cost-marker check
    reads the reason from the artefact instead of the source.
    """
    reasons: dict[str, str] = {}
    for marker in item.iter_markers():
        if marker.name in COST_MARKERS and "reason" in marker.kwargs:
            reasons.setdefault(marker.name, str(marker.kwargs["reason"]))
    return reasons


def _record_test(report: pytest.TestReport) -> None:
    """Fold one phase report into the per-test record."""
    test = _STATE.tests.setdefault(report.nodeid, _TestMetrics())
    test.wall_seconds[report.when] = max(0.0, float(report.duration))
    cpu_seconds = getattr(report, REPORT_CPU_ATTR, None)
    if cpu_seconds is not None:
        test.cpu_seconds[report.when] = float(cpu_seconds)
    markers = getattr(report, REPORT_MARKERS_ATTR, None)
    if markers:
        test.markers = [str(marker) for marker in markers]
    reasons = getattr(report, REPORT_MARKER_REASONS_ATTR, None)
    if reasons:
        test.marker_reasons = {str(name): str(text) for name, text in dict(reasons).items()}


def pytest_runtest_logreport(report: pytest.TestReport) -> None:
    """Record outcomes, per-test measurements and xdist assignments."""
    _record_outcome(report)
    _record_test(report)
    worker_id = getattr(report, "worker_id", None)
    if worker_id is None:
        return
    worker = _STATE.workers.setdefault(str(worker_id), _WorkerMetrics())
    worker.node_ids.add(report.nodeid)
    worker.busy_duration_seconds += max(0.0, float(report.duration))
    if _STATE.test_phase_started:
        worker.finished_at_seconds = max(
            0.0,
            time.perf_counter() - _STATE.test_phase_started,
        )


def _record_outcome(report: pytest.TestReport) -> None:
    """Store one terminal outcome per node, allowing teardown failures to win."""
    if report.when == "setup":
        if report.failed:
            _STATE.node_outcomes[report.nodeid] = "failed"
        elif report.skipped:
            _STATE.node_outcomes[report.nodeid] = "skipped"
        return
    if report.when == "call":
        was_xfail = hasattr(report, "wasxfail")
        if report.skipped and was_xfail:
            outcome = "xfailed"
        elif report.passed and was_xfail:
            outcome = "xpassed"
        else:
            outcome = report.outcome
        _STATE.node_outcomes[report.nodeid] = outcome
    elif report.when == "teardown" and report.failed:
        _STATE.node_outcomes[report.nodeid] = "failed"


def pytest_warning_recorded(
    warning_message: warnings.WarningMessage,
    when: str,
    nodeid: str,
    location: tuple[str, int, str] | None,
) -> None:
    """Group warnings by stable category and normalised message."""
    del when, nodeid, location
    category = warning_message.category.__name__
    message = str(warning_message.message)
    normalised = _normalise_warning_message(message)
    key = (category, normalised)
    _STATE.warning_counts[key] += 1
    _STATE.warning_samples.setdefault(key, message)


def pytest_sessionfinish(session: pytest.Session, exitstatus: int) -> None:
    """Write the requested artefact once, from the controller process only."""
    sampler = _STATE.resource_sampler
    if sampler is not None:
        sampler.stop()
    if hasattr(session.config, "workerinput"):
        # xdist sends config.workeroutput to the controller after this hook.
        output = getattr(session.config, "workeroutput", None)
        if isinstance(output, dict):
            output[WORKER_OUTPUT_PEAK_RSS_KEY] = process_peak_rss_bytes()
        return
    output = os.environ.get("SUEWS_CI_METRICS")
    if not output:
        return

    session_seconds = max(0.0, time.perf_counter() - _STATE.session_started)
    metrics = _metrics(int(exitstatus), session_seconds)
    _write_json(Path(output), metrics)

    summary = os.environ.get("GITHUB_STEP_SUMMARY")
    if summary:
        _append_step_summary(Path(summary), metrics)


# --- merging a serial pass -------------------------------------------------
#
# A lane may run its `serial` modules in a second pytest invocation without
# xdist workers (gh#2705), so that a heavy module fixture does not compete with
# the other workers for the runner's CPUs. The consumers of a lane's metrics
# (the core-test guard, the cost-marker and duration checks, the step summary)
# expect one document per lane and shard, so the two passes' documents are
# merged into it rather than published side by side. The merge writes that
# document only on success, so a lane whose metrics cannot be merged exactly
# publishes none and its consumers see it as missing, not as a partial run.

# Pytest's exit status when a run selected no tests.
NO_TESTS_COLLECTED = int(pytest.ExitCode.NO_TESTS_COLLECTED)


class MetricsMergeError(ValueError):
    """Raised when two metrics documents cannot be merged exactly."""


def _field(document: dict[str, Any], label: str, *keys: str, kind: Any) -> Any:
    """Return ``document[keys[0]][keys[1]]...``, refusing a missing key or wrong type."""
    value: Any = document
    for depth, key in enumerate(keys):
        if not isinstance(value, dict) or key not in value:
            raise MetricsMergeError(f"{label}: missing {'.'.join(keys[: depth + 1])}")
        value = value[key]
    if (isinstance(value, bool) and kind is not bool) or not isinstance(value, kind):
        raise MetricsMergeError(
            f"{label}: {'.'.join(keys)} is {type(value).__name__}, "
            f"expected {getattr(kind, '__name__', kind)}"
        )
    return value


def _check_structure(document: Any, label: str) -> None:
    """Refuse a document that lacks a field the merge reads, or has it mistyped."""
    if not isinstance(document, dict):
        raise MetricsMergeError(f"{label}: not a JSON object")
    number = (int, float)
    _field(document, label, "result", "exit_code", kind=int)
    _field(document, label, "result", "outcomes", kind=dict)
    for phase in ("collection", "session", "tests"):
        _field(document, label, "phases", phase, "duration_seconds", kind=number)
    _field(document, label, "inventory", "node_count", kind=int)
    _field(document, label, "inventory", "node_id_sha256", kind=str)
    _field(document, label, "execution", "effective_worker_count", kind=int)
    _field(document, label, "execution", "xdist", kind=bool)
    _field(document, label, "execution", "workers", kind=list)
    _field(document, label, "execution", "worker_finish_skew_seconds", kind=number)
    _field(document, label, "resources", "sample_count", kind=int)
    for name in (
        "process_tree_cpu_seconds",
        "process_tree_peak_rss_bytes",
        "controller_peak_rss_bytes",
    ):
        if _field(document, label, "resources", name, "available", kind=bool):
            _field(document, label, "resources", name, "value", kind=number)
    _field(document, label, "tests", kind=list)
    for record in _field(document, label, "warnings", kind=list):
        if not (
            isinstance(record, dict)
            and isinstance(record.get("category"), str)
            and isinstance(record.get("normalised_message"), str)
            and isinstance(record.get("count"), int)
        ):
            raise MetricsMergeError(f"{label}: malformed warning record {record!r}")


def _complete_node_ids(document: dict[str, Any], label: str) -> list[str]:
    """Return a document's node ids once it is shown to describe a finished session.

    The document stores the inventory only as a count and a hash, so the node
    ids come from the per-test records. A finished session has one record per
    collected test, each with a terminal outcome, and those outcomes add up
    to ``result.outcomes``. A session that stopped part-way can still list
    every collected node (a record is created at setup) while the last test
    has no outcome, so all three conditions are checked, and a document that
    fails any of them is refused rather than merged.
    """
    node_ids: list[str] = []
    recorded: Counter[str] = Counter()
    for record in document["tests"]:
        node_id = record.get("node_id") if isinstance(record, dict) else None
        if not isinstance(node_id, str):
            raise MetricsMergeError(f"{label}: malformed per-test record {record!r}")
        outcome = record.get("outcome")
        if outcome not in OUTCOME_NAMES:
            raise MetricsMergeError(
                f"{label}: {node_id} has no terminal outcome ({outcome!r}); "
                "the session did not finish every collected test"
            )
        node_ids.append(node_id)
        recorded[outcome] += 1
    if len(set(node_ids)) != len(node_ids):
        raise MetricsMergeError(f"{label}: per-test records repeat a node id")
    reported = document["result"]["outcomes"]
    counted = {name: recorded[name] for name in OUTCOME_NAMES}
    if counted != {name: reported.get(name, 0) for name in OUTCOME_NAMES} or any(
        name not in OUTCOME_NAMES and count for name, count in reported.items()
    ):
        raise MetricsMergeError(
            f"{label}: the per-test outcomes {counted} do not add up to "
            f"result.outcomes {reported}"
        )
    if _inventory(node_ids) != document["inventory"]:
        raise MetricsMergeError(
            f"{label}: the per-test records ({len(node_ids)}) do not reproduce the "
            f"inventory ({document['inventory']['node_count']} collected); "
            "the session did not report every collected test"
        )
    return node_ids


def _selected_nothing(document: dict[str, Any]) -> bool:
    """Return whether a pass selected no tests (pytest exit status 5)."""
    return (
        document["result"]["exit_code"] == NO_TESTS_COLLECTED
        and document["inventory"]["node_count"] == 0
    )


def _combined_exit_code(document: dict[str, Any], serial: dict[str, Any]) -> int:
    """Return the larger exit status of the passes that selected tests, else 5."""
    codes = [
        int(payload["result"]["exit_code"])
        for payload in (document, serial)
        if not _selected_nothing(payload)
    ]
    return max(codes) if codes else int(document["result"]["exit_code"])


def _combined_measurement(
    first: dict[str, Any], second: dict[str, Any], combine: Any
) -> dict[str, Any]:
    """Combine two resource measurements; an unavailable one makes the total unknown."""
    if first["available"] and second["available"]:
        return {**first, "value": combine(first["value"], second["value"])}
    return first if not first["available"] else second


def _merged_warnings(
    first: list[dict[str, Any]], second: list[dict[str, Any]]
) -> list[dict[str, Any]]:
    """Add the counts of warnings with the same category and normalised message."""
    merged: dict[tuple[str, str], dict[str, Any]] = {}
    for record in [*first, *second]:
        key = (record["category"], record["normalised_message"])
        if key in merged:
            merged[key]["count"] += record["count"]
        else:
            merged[key] = dict(record)
    return [merged[key] for key in sorted(merged)]


def merge_serial_pass(
    document: dict[str, Any], serial: dict[str, Any]
) -> dict[str, Any]:
    """Fold the document of a lane's serial pass into its parallel pass's document.

    Parameters
    ----------
    document : dict
        Metrics of the parallel (xdist) pass; it names the lane's artefact.
    serial : dict
        Metrics of the pass that ran the ``serial`` modules without workers,
        over the same shard.

    Returns
    -------
    dict
        One schema-2 document. ``tests`` and ``inventory`` cover the node ids of
        both passes; ``result`` adds the outcomes and keeps the larger exit
        status of the passes that selected tests (so 1 over 0, and any of 2
        to 4 over both), or status 5 when neither did; ``phases`` add, since
        the passes run one after the other; process-tree CPU seconds and
        sample counts add, peak RSS values take the larger, and warnings with
        the same category and normalised message add their counts.
        ``execution`` still describes the parallel pass (its xdist workers and
        their finish spread) and gains ``serial_pass``, a summary of the
        second invocation. A serial pass that selected nothing (exit status 5,
        no tests) adds no tests or outcomes and leaves the exit status to the
        parallel pass, but its collection time and resource use are still
        counted: it was a real pytest invocation on the runner.

    Raises
    ------
    MetricsMergeError
        If either document has another schema version, lacks a field the
        merge reads or has it mistyped, or does not describe a finished
        session (a per-test record without a terminal outcome, outcomes that
        do not add up to ``result.outcomes``, or records that do not
        reproduce the inventory); or if a node id ran in both passes. Both
        documents are checked whatever their exit status, so a pass that
        selected nothing cannot carry an inconsistent partner through.
    """
    for label, payload in (("parallel pass", document), ("serial pass", serial)):
        if not isinstance(payload, dict):
            raise MetricsMergeError(f"{label}: not a JSON object")
        if payload.get("schema_version") != SCHEMA_VERSION:
            raise MetricsMergeError(
                f"{label}: schema version {payload.get('schema_version')!r}, "
                f"expected {SCHEMA_VERSION}"
            )
        _check_structure(payload, label)
    serial_exit = serial["result"]["exit_code"]
    parallel_ids = _complete_node_ids(document, "parallel pass")
    serial_ids = _complete_node_ids(serial, "serial pass")
    shared = sorted(set(parallel_ids) & set(serial_ids))
    if shared:
        raise MetricsMergeError(
            f"{len(shared)} tests ran in both passes, for example {shared[0]}"
        )

    def phase_sum(name: str) -> dict[str, float]:
        return {
            "duration_seconds": round(
                document["phases"][name]["duration_seconds"]
                + serial["phases"][name]["duration_seconds"],
                6,
            )
        }

    resources = document["resources"]
    serial_resources = serial["resources"]
    outcomes = {
        name: document["result"]["outcomes"].get(name, 0)
        + serial["result"]["outcomes"].get(name, 0)
        for name in OUTCOME_NAMES
    }
    return {
        **document,
        "generated_at": datetime.now(UTC).isoformat().replace("+00:00", "Z"),
        "result": {
            "exit_code": _combined_exit_code(document, serial),
            "outcomes": outcomes,
        },
        "phases": {name: phase_sum(name) for name in document["phases"]},
        "inventory": _inventory(parallel_ids + serial_ids),
        "execution": {
            **document["execution"],
            "serial_pass": {
                "effective_worker_count": serial["execution"]["effective_worker_count"],
                "exit_code": serial_exit,
                "node_count": serial["inventory"]["node_count"],
                "session_seconds": serial["phases"]["session"]["duration_seconds"],
                "tests_seconds": serial["phases"]["tests"]["duration_seconds"],
                "xdist": serial["execution"]["xdist"],
            },
        },
        "resources": {
            **resources,
            "sample_count": resources["sample_count"]
            + serial_resources["sample_count"],
            "process_tree_cpu_seconds": _combined_measurement(
                resources["process_tree_cpu_seconds"],
                serial_resources["process_tree_cpu_seconds"],
                lambda first, second: round(first + second, 6),
            ),
            "process_tree_peak_rss_bytes": _combined_measurement(
                resources["process_tree_peak_rss_bytes"],
                serial_resources["process_tree_peak_rss_bytes"],
                max,
            ),
            "controller_peak_rss_bytes": _combined_measurement(
                resources["controller_peak_rss_bytes"],
                serial_resources["controller_peak_rss_bytes"],
                max,
            ),
        },
        "tests": sorted(
            [*document["tests"], *serial["tests"]],
            key=lambda record: record["node_id"],
        ),
        "warnings": _merged_warnings(document["warnings"], serial["warnings"]),
    }


def _load_document(path: Path, label: str) -> dict[str, Any]:
    """Read one pass's metrics, turning every input failure into a refusal."""
    if not path.is_file():
        raise MetricsMergeError(f"{label}: {path} was not written")
    try:
        document = json.loads(path.read_text(encoding="utf-8"))
    except (OSError, UnicodeDecodeError) as error:
        raise MetricsMergeError(
            f"{label}: {path} could not be read ({error})"
        ) from error
    except ValueError as error:
        raise MetricsMergeError(
            f"{label}: {path} is not valid JSON ({error})"
        ) from error
    if not isinstance(document, dict):
        raise MetricsMergeError(f"{label}: {path} does not hold a JSON object")
    return document


def _failure_summary(
    output: Path, reason: str, parallel: dict[str, Any] | None
) -> list[str]:
    """Explain a refused merge, then show the parallel pass alone if it renders."""
    lines = [
        "## Pytest CI metrics: not merged",
        "",
        f"[X] The two passes' metrics were not merged, so `{output}` was not "
        f"written: {reason}",
        "",
    ]
    if parallel is None:
        return lines
    try:
        table = _summary_lines(parallel, heading="### Parallel pass only")
    except (KeyError, TypeError, ValueError, AttributeError):
        return [*lines, "The parallel pass's document could not be rendered.", ""]
    return [
        *lines,
        "The parallel pass's own measurements follow; they leave out the serial pass.",
        "",
        *table,
    ]


def _merge_into(
    output: Path, parallel: dict[str, Any], serial_path: Path
) -> tuple[dict[str, Any], list[str]]:
    """Merge the serial pass's document into ``parallel`` and write ``output``.

    The summary is rendered before ``output`` is written, so a document the
    summary cannot render is refused like any other, not published first.
    """
    merged = merge_serial_pass(parallel, _load_document(serial_path, "serial pass"))
    lines = _summary_lines(merged)
    _write_json(output, merged)
    return merged, lines


def _merge_command(output: Path, parallel_path: Path, serial_path: Path) -> int:
    """Merge two passes' documents into ``output`` and write the step summary.

    Both pytest passes run with the step summary switched off, so the lane
    gets one summary block from here. ``output`` is written only when the
    merge succeeds. Any failure (an input missing, unreadable, not JSON, or
    lacking or mistyping a field, including one only the summary reads; a
    refused merge; a failed write) returns 1,
    leaves no file at ``output`` (one left there earlier is removed), and
    writes a summary block that says why.
    """
    parallel: dict[str, Any] | None = None
    reason = ""
    merged: dict[str, Any] = {}
    lines: list[str] = []
    overwrites_input = output.resolve() in {
        parallel_path.resolve(),
        serial_path.resolve(),
    }
    if overwrites_input:
        reason = f"the output {output} must differ from both input documents"
    else:
        try:
            parallel = _load_document(parallel_path, "parallel pass")
            merged, lines = _merge_into(output, parallel, serial_path)
        except MetricsMergeError as error:
            reason = str(error)
        except (KeyError, TypeError, ValueError, AttributeError) as error:
            reason = f"malformed metrics document ({type(error).__name__}: {error})"
        except OSError as error:
            reason = f"{output} could not be written ({error})"
    summary = os.environ.get("GITHUB_STEP_SUMMARY")
    if reason:
        if not overwrites_input:
            output.unlink(missing_ok=True)
        print(f"[X] metrics not merged: {reason}", file=sys.stderr)
        if summary:
            _write_step_summary(
                Path(summary), _failure_summary(output, reason, parallel)
            )
        return 1
    serial_pass = merged["execution"]["serial_pass"]
    print(
        f"[OK] merged the serial pass ({serial_pass['node_count']} tests, exit "
        f"status {serial_pass['exit_code']}) with the parallel pass into {output} "
        f"({merged['inventory']['node_count']} tests in all)"
    )
    if summary:
        _write_step_summary(Path(summary), lines)
    return 0


def main(argv: list[str] | None = None) -> int:
    """Command-line entry point: ``merge --output CANONICAL PARALLEL SERIAL``."""
    parser = argparse.ArgumentParser(
        description="Tools for the pytest CI metrics documents this plugin writes."
    )
    commands = parser.add_subparsers(dest="command", required=True)
    merge = commands.add_parser(
        "merge",
        help="Merge a lane's parallel and serial passes into one document.",
    )
    merge.add_argument(
        "--output",
        type=Path,
        required=True,
        help="the lane's document, written only if the merge succeeds",
    )
    merge.add_argument("parallel", type=Path, help="metrics of the parallel pass")
    merge.add_argument("serial", type=Path, help="metrics of the serial pass")
    args = parser.parse_args(argv)
    return _merge_command(args.output, args.parallel, args.serial)


if __name__ == "__main__":
    raise SystemExit(main())
