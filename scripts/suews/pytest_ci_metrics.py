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

The plugin also certifies what it wrote, additively to schema version 2. It
records collection errors (``result.collection_errors``), xdist workers that
went down with an error (``result.workers_lost``), node ids that were
collected more than once or got more than one report for one phase
(``result.repeated_nodes``), whether the session was interrupted
(``result.interrupted``) and, per test, whether pytest logged its teardown
report (``teardown_finished``): a test counts as finished only then, since a
session interrupted in a teardown has already logged the test's outcome.
``certification`` states ``complete`` and the ``reasons`` it is not, from
``validate_lane_document``, the one statement of what a complete lane document
carries, field by field, for the consumers that read it.

Certification guards against accidental incompleteness of the pytest passes
the source-lane step runs in a fresh runner: a pass that fails, crashes, loses
an xdist worker, repeats a test, or is interrupted, or a test it collected
that did not finish. The inventory comes only from what the pass collected, so
a test its selection left out is not detected; that a lane's marker
expressions together select every test is the workflow's job. It does not
defend against documents made or edited by hand, hostile documents, or another
process changing a document after the plugin wrote it.

A lane that runs its ``serial`` modules in a second pytest invocation, without
xdist workers, combines the two passes' documents with the separate command in
``pytest_ci_metrics_merge.py``, which imports ``validate_lane_document`` from
here and revalidates both documents for structure and consistency at merge
time.
"""

from __future__ import annotations

from collections import Counter
import ctypes
from ctypes import wintypes
from dataclasses import dataclass, field
from datetime import UTC, datetime
import hashlib
import json
import math
import os
from pathlib import Path
import platform
import re
import secrets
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
# Longest collection-error reason kept; the traceback stays in the pytest log.
COLLECTION_ERROR_REASON_LIMIT = 200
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
    teardown_logged: set[str] = field(default_factory=set)
    subtest_failures: set[str] = field(default_factory=set)
    phase_reports: Counter[tuple[str, str]] = field(default_factory=Counter)
    collection_errors: dict[str, str] = field(default_factory=dict)
    workers_lost: dict[str, str] = field(default_factory=dict)
    interrupted: bool = False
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
        self.teardown_logged.clear()
        self.subtest_failures.clear()
        self.phase_reports.clear()
        self.collection_errors.clear()
        self.workers_lost.clear()
        self.interrupted = False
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


def inventory_of(node_ids: list[str]) -> dict[str, Any]:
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
        inventory = inventory_of(node_ids)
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
            "teardown_finished": node_id in _STATE.teardown_logged,
            "wall_seconds": _phase_seconds(test.wall_seconds),
        })
    return records


def _collection_error_records() -> list[dict[str, str]]:
    """Serialise the failed collection reports, sorted by node id."""
    return [
        {"node_id": node_id, "reason": reason}
        for node_id, reason in sorted(_STATE.collection_errors.items())
    ]


def _worker_lost_records() -> list[dict[str, str]]:
    """Serialise the xdist workers that went down with an error, by worker id."""
    return [
        {"error": error, "worker_id": worker_id}
        for worker_id, error in sorted(_STATE.workers_lost.items())
    ]


def _repeated_node_records() -> list[dict[str, str]]:
    """Return the node ids collected more than once or reported twice in a phase.

    ``inventory_of`` and the per-test records are keyed by node id, so a node
    collected twice (``--keep-duplicates`` with a path named twice, say) or
    run twice would otherwise read as one finished test.
    """
    collected = Counter(_STATE.node_ids)
    nodes = set(collected) | {node_id for node_id, _ in _STATE.phase_reports}
    records = []
    for node_id in sorted(nodes):
        details = []
        if collected[node_id] > 1:
            details.append(f"collected {collected[node_id]} times")
        for phase in TEST_PHASES:
            count = _STATE.phase_reports[node_id, phase]
            if count > 1:
                details.append(f"{count} {phase} reports")
        if details:
            records.append({"detail": "; ".join(details), "node_id": node_id})
    return records


def _metrics(exit_code: int, session_seconds: float) -> dict[str, Any]:
    """Serialise the current controller measurements and certify them."""

    def duration(seconds: float) -> dict[str, float]:
        return {"duration_seconds": round(seconds, 6)}

    workers, finish_skew, tail_over_median = _worker_records()
    sampler = _STATE.resource_sampler or ProcfsSampler.from_environment()
    document = {
        "schema_version": SCHEMA_VERSION,
        "generated_at": datetime.now(UTC).isoformat().replace("+00:00", "Z"),
        "environment": {
            "github_job": os.environ.get("GITHUB_JOB"),
            "hardware": runner_hardware(),
            "python": platform.python_version(),
            "runner_arch": os.environ.get("RUNNER_ARCH"),
            "runner_os": os.environ.get("RUNNER_OS"),
        },
        "result": {
            "collection_errors": _collection_error_records(),
            "exit_code": exit_code,
            "interrupted": _STATE.interrupted
            or exit_code == int(pytest.ExitCode.INTERRUPTED),
            "outcomes": _outcomes(),
            "repeated_nodes": _repeated_node_records(),
            "workers_lost": _worker_lost_records(),
        },
        "phases": {
            "collection": duration(_STATE.collection_seconds),
            "session": duration(session_seconds),
            "tests": duration(_STATE.tests_seconds),
        },
        "inventory": inventory_of(_STATE.node_ids),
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
    document["certification"] = certification(document)
    return document


def create_new_file(path: Path) -> int:
    """Create ``path`` for writing, failing if anything exists there already.

    ``O_EXCL`` refuses an existing file, directory or symlink (a dangling one
    included), so the caller knows it created a file at ``path`` and may
    remove that path later (it cannot tell whether another process replaced
    the file meanwhile).
    The file is created with mode 0o666 less the process umask, as a plain
    ``open(path, "w")`` would create it; nothing changes its mode afterwards.
    Returns the open descriptor.
    """
    flags = os.O_WRONLY | os.O_CREAT | os.O_EXCL | getattr(os, "O_BINARY", 0)
    return os.open(path, flags, 0o666)


def _stage_json(path: Path, metrics: dict[str, Any]) -> Path:
    """Write ``metrics`` to a new temporary file beside ``path`` and return it.

    The temporary file gets a random name in the destination directory and is
    created exclusively (`create_new_file`), so it never replaces another file
    there and the later ``os.replace`` stays on one file system. A failed
    write removes the temporary file; if that fails too, both errors are
    reported.
    """
    path.parent.mkdir(parents=True, exist_ok=True)
    while True:
        temporary = path.parent / f".{path.name}.{secrets.token_hex(8)}.tmp"
        try:
            descriptor = create_new_file(temporary)
        except FileExistsError:
            continue
        break
    try:
        with os.fdopen(descriptor, "wb") as handle:
            handle.write(
                (json.dumps(metrics, indent=2, sort_keys=True) + "\n").encode("utf-8")
            )
    except OSError as error:
        try:
            temporary.unlink(missing_ok=True)
        except OSError as cleanup:
            raise OSError(
                f"{error}; the temporary file {temporary} could not be "
                f"removed either ({cleanup})"
            ) from error
        raise
    return temporary


def _publish(temporary: Path, path: Path) -> None:
    """Move a staged file into place, removing it if the move fails."""
    try:
        os.replace(temporary, path)
    except OSError as error:
        try:
            temporary.unlink(missing_ok=True)
        except OSError as cleanup:
            raise OSError(
                f"{error}; the temporary file {temporary} could not be "
                f"removed either ({cleanup})"
            ) from error
        raise


def _write_json(path: Path, metrics: dict[str, Any]) -> None:
    """Write the artefact atomically so failed writes cannot leave partial JSON."""
    _publish(_stage_json(path, metrics), path)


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


def summary_lines(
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
    _write_step_summary(path, summary_lines(metrics))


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


def one_line(text: str, limit: int = COLLECTION_ERROR_REASON_LIMIT) -> str:
    """Collapse whitespace, keep printable ASCII and cap the length."""
    text = " ".join(text.split())
    text = "".join(char if " " <= char <= "~" else "?" for char in text)
    return text[:limit] or "no detail"


def _collection_error_reason(report: pytest.CollectReport) -> str:
    """Return the last line of a failed collection report, short and ASCII."""
    lines = [line.strip() for line in report.longreprtext.splitlines()]
    reason = next((line for line in reversed(lines) if line), "collection failed")
    if reason.startswith("E "):
        reason = reason[2:].strip()
    reason = "".join(char if " " <= char <= "~" else "?" for char in reason)
    return reason[:COLLECTION_ERROR_REASON_LIMIT]


def pytest_collectreport(report: pytest.CollectReport) -> None:
    """Record a collector that failed, once per node id.

    Without xdist pytest calls this for every collector; with xdist each
    worker collects, and the controller receives the failed reports only
    (``DSession.worker_collectreport``), one per distinct traceback.
    """
    if report.failed:
        node_id = report.nodeid or "<session>"
        _STATE.collection_errors.setdefault(node_id, _collection_error_reason(report))


def pytest_keyboard_interrupt(excinfo: pytest.ExceptionInfo[BaseException]) -> None:
    """Note an interrupted session (``KeyboardInterrupt`` or ``pytest.exit``)."""
    del excinfo
    _STATE.interrupted = True


@pytest.hookimpl(optionalhook=True)
def pytest_xdist_setupnodes(config: pytest.Config, specs: list[Any]) -> None:
    """Capture the resolved worker count, including ``-n auto`` runs."""
    _STATE.uses_xdist = True
    _STATE.effective_worker_count = len(specs)
    for spec in specs:
        _STATE.workers.setdefault(str(spec.id), _WorkerMetrics())


@pytest.hookimpl(optionalhook=True)
def pytest_testnodedown(node: Any, error: object | None) -> None:
    """Keep each worker's reported peak RSS, and note a worker lost to an error.

    xdist calls this with ``error`` set when a worker goes down without
    finishing (``DSession.worker_errordown``, for example a crashed worker
    process). Such a session never certifies: the tests the worker held may
    be reported as failed by xdist, or not at all.
    """
    worker_id = str(node.gateway.id)
    worker = _STATE.workers.setdefault(worker_id, _WorkerMetrics())
    if error is not None:
        _STATE.workers_lost.setdefault(worker_id, one_line(str(error)))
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
        test.marker_reasons = {
            str(name): str(text) for name, text in dict(reasons).items()
        }


# pytest 9 logs each subtest (`subtests` fixture, unittest `subTest`) as an
# extra call report for its test; earlier versions have no such class.
_SUBTEST_REPORT = getattr(pytest, "SubtestReport", None)


def pytest_runtest_logreport(report: pytest.TestReport) -> None:
    """Record outcomes, per-test measurements and xdist assignments.

    A subtest's report (``pytest.SubtestReport``, pytest 9) is one of several
    call reports a test may log. It is not counted as a repeated phase, and
    its timing is part of its test's call, so only a failure is taken from
    it: the test is then recorded as failed (`_record_outcome`), as pytest
    counts it and as its exit status says, even when the test's own call
    passed (a unittest ``subTest`` that fails leaves the test's call passed).
    """
    if _SUBTEST_REPORT is not None and isinstance(report, _SUBTEST_REPORT):
        if report.failed:
            _STATE.subtest_failures.add(report.nodeid)
            if report.nodeid in _STATE.node_outcomes:
                _STATE.node_outcomes[report.nodeid] = "failed"
        return
    _STATE.phase_reports[report.nodeid, report.when] += 1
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
    """Store one terminal outcome per node, allowing teardown failures to win.

    A node counts as finished only once its teardown report is logged; pytest
    logs one after a failed or skipped setup as well. An outcome alone does
    not finish a node: a session interrupted in a test's teardown has already
    logged that test's call outcome.
    """
    if report.when == "teardown":
        _STATE.teardown_logged.add(report.nodeid)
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
        if report.nodeid in _STATE.subtest_failures:
            outcome = "failed"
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


# --- certifying a lane document ---------------------------------------------
#
# `validate_lane_document` is the one statement of what a complete lane
# document carries. The plugin calls it to fill `certification` when it writes
# a document, and the merge (pytest_ci_metrics_merge.py) calls it again on each
# input and on the merged document, revalidating structure and consistency at
# merge time. Every field is listed with the consumer that reads it, so a
# certified document does not send those consumers, for the fields listed
# here, to a missing key or a value of the wrong type. The consumers do not call it themselves; their own readers stay
# as they are.

# Exit statuses of a session that ran its whole selection: tests passed (0),
# some failed (1), or none were selected (5, with nothing collected). 2 to 4
# (interrupted, internal error, usage error) never certify.
# The 0 and 1 mirror scripts/lint/check_test_duration.py `_COMPLETE_EXIT_CODES`
# (read by `_check_session_completeness`).
# Pytest's exit status when a run selected no tests.
NO_TESTS_COLLECTED = int(pytest.ExitCode.NO_TESTS_COLLECTED)
COMPLETE_EXIT_CODES = (0, 1, NO_TESTS_COLLECTED)
# Per-test timing keys: scripts/lint/check_cost_markers.py `PHASES`, any of
# which `--phase` selects (read by `load_tests` and `_parse_strict_baseline_record`,
# and by scripts/lint/check_test_duration.py `load_artefacts`).
RECORD_PHASES = (*TEST_PHASES, "total")
# Session phases: `summary_lines` reads each, and the merge adds each. A lane
# document carries exactly these, so the validator and the merge share one rule
# and no phase is dropped or invented by a merge.
SESSION_PHASES = ("collection", "session", "tests")
# Examples named per kind of defect, so a reason stays one short line.
REASON_EXAMPLE_LIMIT = 3


def _is_count(value: Any) -> bool:
    """Return whether ``value`` is a non-negative int; bool and float are refused."""
    return isinstance(value, int) and not isinstance(value, bool) and value >= 0


def _is_seconds(value: Any) -> bool:
    """Return whether ``value`` is a finite, non-negative number other than bool.

    An int too large for a float (``10**400``) is refused, not raised on.
    """
    if not isinstance(value, (int, float)) or isinstance(value, bool):
        return False
    try:
        return math.isfinite(value) and value >= 0
    except OverflowError:
        return False


def _is_text(value: Any) -> bool:
    return isinstance(value, str)


def _is_optional_text(value: Any) -> bool:
    return value is None or isinstance(value, str)


def _is_measurement(value: Any) -> bool:
    """Return whether ``value`` is a resource measurement the summary can render.

    `_format_bytes` and `summary_lines` read ``value`` when ``available`` and
    ``status`` otherwise; the merge's `_combined_measurement` reads the same.
    """
    if not isinstance(value, dict) or not isinstance(value.get("available"), bool):
        return False
    if value["available"]:
        return _is_seconds(value.get("value"))
    return isinstance(value.get("status"), str)


def _member(document: dict[str, Any], section: str, key: str) -> Any:
    """Return ``document[section][key]``, or ``None`` if either is absent."""
    value = document.get(section)
    return value.get(key) if isinstance(value, dict) else None


class _Reasons(list):
    """Reasons a document is not a complete lane document."""

    def field(self, document: Any, path: str, check: Any, expected: str) -> Any:
        """Check the field at dotted ``path``; record a reason if it fails ``check``."""
        value = document
        keys = path.split(".")
        for depth, key in enumerate(keys):
            if not isinstance(value, dict) or key not in value:
                self.append(f"missing {'.'.join(keys[: depth + 1])}")
                return None
            value = value[key]
        if not check(value):
            self.append(f"{path} is {value!r:.60}, expected {expected}")
            return None
        return value

    def examples(self, description: str, node_ids: list[str]) -> None:
        """Record one reason naming how many tests share a defect, with examples."""
        if node_ids:
            shown = ", ".join(node_ids[:REASON_EXAMPLE_LIMIT])
            more = len(node_ids) - REASON_EXAMPLE_LIMIT
            suffix = f" and {more} more" if more > 0 else ""
            self.append(f"{description} ({len(node_ids)}): {shown}{suffix}")


def _record_reasons(record: Any) -> list[str]:
    """Return what one per-test record lacks, as short labels."""
    if not isinstance(record, dict):
        return ["not-object"]
    labels = []
    # node_id: scripts/suews/check_core_guard.py `load_lanes`,
    # scripts/lint/check_cost_markers.py `load_tests`,
    # scripts/lint/check_test_duration.py `load_artefacts`.
    if not isinstance(record.get("node_id"), str) or not record["node_id"]:
        labels.append("node_id")
    # outcome: check_core_guard.py `load_lanes` (absent reads as "missing"),
    # check_cost_markers.py `load_tests`, check_test_duration.py
    # `_session_metadata` (counts outcomes it knows).
    if record.get("outcome") not in OUTCOME_NAMES:
        labels.append("outcome")
    # cpu_seconds, wall_seconds: check_cost_markers.py `load_tests` (float of the
    # `--phase` key), check_test_duration.py `load_artefacts` (`_parse_nonneg_finite`).
    for name in ("cpu_seconds", "wall_seconds"):
        phases = record.get(name)
        if not isinstance(phases, dict) or not all(
            _is_seconds(phases.get(phase)) for phase in RECORD_PHASES
        ):
            labels.append(name)
    # markers: check_cost_markers.py `load_tests`, check_test_duration.py
    # `load_artefacts` (a list of names).
    markers = record.get("markers")
    if not isinstance(markers, list) or not all(_is_text(m) for m in markers):
        labels.append("markers")
    # marker_reasons: check_cost_markers.py `load_tests`, check_test_duration.py
    # `load_artefacts` (a mapping of marker name to reason).
    reasons = record.get("marker_reasons")
    if not isinstance(reasons, dict) or not all(
        _is_text(key) and _is_text(text) for key, text in reasons.items()
    ):
        labels.append("marker_reasons")
    return labels


def _result_reasons(document: dict[str, Any], reasons: _Reasons) -> None:
    """Check ``result``: how the session ended and its outcome counts."""
    # exit_code: check_test_duration.py `_session_metadata` and
    # `_check_session_completeness`; the merge's `_combined_exit_code`.
    exit_code = reasons.field(
        document,
        "result.exit_code",
        lambda v: _is_count(v) and v in COMPLETE_EXIT_CODES,
        f"one of {COMPLETE_EXIT_CODES} (a session that ran its whole selection)",
    )
    node_count = _member(document, "inventory", "node_count")
    if exit_code == NO_TESTS_COLLECTED and node_count:
        reasons.append(
            f"exit status 5 (no tests) beside {node_count!r} collected tests"
        )
    # outcomes: check_test_duration.py `_session_metadata` (non-negative ints);
    # the merge adds them; the exact key set is what
    # scripts/suews/compare_scheduler_runs.py `_validate_result` expects too.
    outcomes = reasons.field(
        document,
        "result.outcomes",
        lambda v: (
            isinstance(v, dict)
            and set(v) == set(OUTCOME_NAMES)
            and all(_is_count(count) for count in v.values())
        ),
        f"a non-negative int for each of {', '.join(OUTCOME_NAMES)}",
    )
    # A session that exited 0 failed nothing: pytest exits 1 when a test fails
    # (scripts/suews/compare_scheduler_runs.py `_validate_result` reads the two
    # together the same way). Conversely a session that exited 1 failed a test
    # or a collector; an error in setup or teardown counts as failed here
    # (`_record_outcome`), so with neither recorded the document has missed
    # what failed, and it is refused rather than published as passing.
    failed = outcomes.get("failed") if isinstance(outcomes, dict) else None
    if exit_code == 0 and _is_count(failed) and failed > 0:
        reasons.append(f"exit status 0 beside {failed} failed tests")
    errors = _member(document, "result", "collection_errors")
    if exit_code == 1 and failed == 0 and errors == []:
        reasons.append(
            "exit status 1 with no failed test and no collection error recorded"
        )
    # collection_errors, interrupted: the plugin's own record of how the
    # session ended (`pytest_collectreport`, `pytest_keyboard_interrupt`).
    collection_errors = reasons.field(
        document,
        "result.collection_errors",
        lambda v: (
            isinstance(v, list)
            and all(
                isinstance(entry, dict)
                and _is_text(entry.get("node_id"))
                and _is_text(entry.get("reason"))
                for entry in v
            )
        ),
        "a list of {node_id, reason}",
    )
    if collection_errors:
        shown = "; ".join(
            f"{entry['node_id']}: {entry['reason']}"
            for entry in collection_errors[:REASON_EXAMPLE_LIMIT]
        )
        reasons.append(f"collection errors ({len(collection_errors)}): {shown}")
    # workers_lost: the plugin's own record of xdist workers that went down
    # with an error (`pytest_testnodedown`).
    workers_lost = reasons.field(
        document,
        "result.workers_lost",
        lambda v: (
            isinstance(v, list)
            and all(
                isinstance(entry, dict)
                and _is_text(entry.get("worker_id"))
                and _is_text(entry.get("error"))
                for entry in v
            )
        ),
        "a list of {worker_id, error}",
    )
    if workers_lost:
        shown = "; ".join(
            f"{entry['worker_id']}: {entry['error']}"
            for entry in workers_lost[:REASON_EXAMPLE_LIMIT]
        )
        reasons.append(f"workers lost ({len(workers_lost)}): {shown}")
    # repeated_nodes: the plugin's own record of node ids collected more than
    # once or reported more than once for one phase (`_repeated_node_records`);
    # the inventory and the per-test records are keyed by node id, so only
    # this record shows a test that was collected or run twice.
    repeated = reasons.field(
        document,
        "result.repeated_nodes",
        lambda v: (
            isinstance(v, list)
            and all(
                isinstance(entry, dict)
                and _is_text(entry.get("node_id"))
                and _is_text(entry.get("detail"))
                for entry in v
            )
        ),
        "a list of {node_id, detail}",
    )
    if repeated:
        shown = "; ".join(
            f"{entry['node_id']}: {entry['detail']}"
            for entry in repeated[:REASON_EXAMPLE_LIMIT]
        )
        reasons.append(
            f"nodes collected or reported more than once ({len(repeated)}): {shown}"
        )
    if reasons.field(
        document, "result.interrupted", lambda v: isinstance(v, bool), "bool"
    ):
        reasons.append("the session was interrupted")


def _summary_reasons(document: dict[str, Any], reasons: _Reasons) -> None:
    """Check the session-level fields the step summary and the merge read."""
    # phases: `summary_lines` (the step-summary renderer); the merge adds them.
    # Exactly the SESSION_PHASES, so a merge neither drops nor invents one.
    phases = reasons.field(
        document, "phases", lambda v: isinstance(v, dict), "an object"
    )
    if isinstance(phases, dict) and set(phases) != set(SESSION_PHASES):
        reasons.append(
            f"phases has keys {sorted(phases)!r:.120}, expected exactly "
            f"{', '.join(SESSION_PHASES)}"
        )
    for phase in SESSION_PHASES:
        reasons.field(
            document, f"phases.{phase}.duration_seconds", _is_seconds, "seconds"
        )
    # node_count: check_test_duration.py `_session_metadata`; `summary_lines`.
    reasons.field(document, "inventory.node_count", _is_count, "a non-negative int")
    # node_id_sha256: `summary_lines` (coverage fingerprint); the merge.
    reasons.field(document, "inventory.node_id_sha256", _is_text, "str")
    # effective_worker_count, worker_finish_skew_seconds, workers[].peak_rss_bytes:
    # `summary_lines` and `_max_worker_peak`; xdist and the worker count: the
    # merge's `serial_pass` summary.
    reasons.field(
        document, "execution.effective_worker_count", _is_count, "a non-negative int"
    )
    reasons.field(
        document, "execution.worker_finish_skew_seconds", _is_seconds, "seconds"
    )
    reasons.field(document, "execution.xdist", lambda v: isinstance(v, bool), "bool")
    reasons.field(
        document,
        "execution.workers",
        lambda v: (
            isinstance(v, list)
            and all(
                isinstance(worker, dict)
                and _is_measurement(worker.get("peak_rss_bytes"))
                for worker in v
            )
        ),
        "a list of workers, each with a peak_rss_bytes measurement",
    )
    # serial_pass (a merged document only): `_serial_pass_rows`.
    execution = document.get("execution")
    if isinstance(execution, dict) and "serial_pass" in execution:
        reasons.field(
            document,
            "execution.serial_pass.node_count",
            _is_count,
            "a non-negative int",
        )
        reasons.field(
            document, "execution.serial_pass.session_seconds", _is_seconds, "seconds"
        )
    # sample_count: the merge adds it. The three measurements: `summary_lines`
    # and `_format_bytes`; the merge's `_combined_measurement`.
    reasons.field(document, "resources.sample_count", _is_count, "a non-negative int")
    for name in (
        "process_tree_cpu_seconds",
        "process_tree_peak_rss_bytes",
        "controller_peak_rss_bytes",
    ):
        reasons.field(
            document,
            f"resources.{name}",
            _is_measurement,
            "a measurement (available with a value, or a status)",
        )
    # environment.hardware: `_hardware_summary` (an absent hardware block reads
    # as unknown, so only its present values are typed).
    environment = reasons.field(
        document, "environment", lambda v: isinstance(v, dict), "an object"
    )
    if isinstance(environment, dict) and environment.get("hardware") is not None:
        reasons.field(
            document, "environment.hardware.cpu_model", _is_optional_text, "str or null"
        )
        reasons.field(
            document,
            "environment.hardware.logical_cpus",
            lambda v: v is None or _is_count(v),
            "a non-negative int or null",
        )
    # warnings: `summary_lines` (count, category, message, fingerprint);
    # the merge's `_merged_warnings` (category, normalised_message, count).
    reasons.field(
        document,
        "warnings",
        lambda v: isinstance(v, list) and all(_is_warning(record) for record in v),
        "a list of warning records (count, category, fingerprint, message, "
        "normalised_message)",
    )


def _is_warning(record: Any) -> bool:
    """Return whether ``record`` is a grouped warning the summary can render."""
    return (
        isinstance(record, dict)
        and _is_count(record.get("count"))
        and all(
            _is_text(record.get(key))
            for key in ("category", "fingerprint", "message", "normalised_message")
        )
    )


_DEFECT_TEXT = {
    "not-object": "per-test records that are not JSON objects",
    "outcome": "tests without a terminal outcome",
    "teardown": "tests whose teardown report was never logged",
}


def _tests_reasons(document: dict[str, Any], reasons: _Reasons) -> None:
    """Check the per-test records against each other, the outcomes and inventory."""
    records = reasons.field(
        document, "tests", lambda v: isinstance(v, list), "a list of per-test records"
    )
    if records is None:
        return
    defects: dict[str, list[str]] = {}
    node_ids: list[str] = []
    counted: Counter[str] = Counter()
    for index, record in enumerate(records):
        labels = _record_reasons(record)
        if isinstance(record, dict):
            # teardown_finished: the plugin's own record that pytest logged the
            # test's teardown report (`_record_outcome`).
            if record.get("teardown_finished") is not True:
                labels.append("teardown")
            if record.get("outcome") in OUTCOME_NAMES:
                counted[record["outcome"]] += 1
        valid_id = isinstance(record, dict) and "node_id" not in labels
        node_id = record["node_id"] if valid_id else f"tests[{index}]"
        node_ids.append(node_id)
        for label in labels:
            defects.setdefault(label, []).append(node_id)
    for label, nodes in defects.items():
        reasons.examples(
            _DEFECT_TEXT.get(label, f"tests without a valid {label}"), nodes
        )
    repeated = sorted(node for node, count in Counter(node_ids).items() if count > 1)
    reasons.examples("node ids repeated in the per-test records", repeated)
    outcomes = _member(document, "result", "outcomes")
    if isinstance(outcomes, dict):
        recorded = {name: counted[name] for name in OUTCOME_NAMES}
        if recorded != {name: outcomes.get(name) for name in OUTCOME_NAMES}:
            reasons.append(
                f"the per-test outcomes {recorded} do not add up to "
                f"result.outcomes {outcomes}"
            )
    inventory = document.get("inventory")
    if isinstance(inventory, dict) and inventory_of(node_ids) != {
        key: inventory.get(key) for key in ("node_count", "node_id_sha256")
    }:
        reasons.append(
            f"the per-test records ({len(set(node_ids))} tests) do not reproduce "
            f"the inventory ({inventory.get('node_count')!r} collected)"
        )


def validate_lane_document(document: Any) -> list[str]:
    """Return why ``document`` is not a complete lane document, or ``[]``.

    Parameters
    ----------
    document : Any
        A parsed metrics document, as the plugin or the merge writes it.

    Returns
    -------
    list[str]
        One short reason per defect; empty when the document is complete. A
        complete document comes from a session with no collection errors, no
        lost xdist workers and no node collected or reported more than once,
        that was not interrupted and exited 0 (with no failed tests) or 1
        (with a failed test or a collection error recorded) or 5 (having
        collected nothing); has one per-test record per inventory
        node, each with a terminal outcome and a logged teardown; has outcome
        counts equal to ``result.outcomes``; has exactly the
        ``SESSION_PHASES``; carries no top-level ``kind``; and carries every
        field the lane's consumers read with the type they expect (each check
        names its readers). ``certification`` itself is not read.
    """
    if not isinstance(document, dict):
        return ["not a JSON object"]
    reasons = _Reasons()
    # A top-level `kind` marks a sidecar, not a pytest document: the lane's
    # readers skip it (check_cost_markers.py `_pytest_payload` and
    # `_is_known_ci_sidecar`, the latter also through check_test_duration.py
    # `load_artefacts`), so a lane document must not carry one.
    if "kind" in document:
        reasons.append(
            f"a top-level kind ({document['kind']!r:.60}) marks a sidecar the "
            "lane's readers skip"
        )
    # schema_version: check_cost_markers.py `_pytest_payload` (raises on any
    # other version), also through check_test_duration.py `load_artefacts`.
    reasons.field(
        document, "schema_version", lambda v: v == SCHEMA_VERSION, str(SCHEMA_VERSION)
    )
    _result_reasons(document, reasons)
    _summary_reasons(document, reasons)
    _tests_reasons(document, reasons)
    return list(reasons)


def certification(document: dict[str, Any]) -> dict[str, Any]:
    """Return the ``certification`` block for ``document``.

    ``complete`` is true exactly when `validate_lane_document` finds nothing.
    """
    reasons = validate_lane_document(document)
    return {"complete": not reasons, "reasons": reasons}
