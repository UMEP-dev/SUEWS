"""Exit-status and publication contract of the source lane's two-pass step (gh#2705).

The wheel-free source lane runs its selection in two pytest invocations, a
parallel pass and a ``serial`` pass, then merges the two passes' metrics into
staged files and publishes them only if the merge succeeds. These tests run
the step's actual ``run`` block from ``test-source-lane-reusable.yml`` under
bash, with stub ``python`` and ``uv`` commands on ``PATH`` that return
controlled exit statuses, and check the status the step exits with against
the rule the merged document records: the larger pytest status of the passes
that selected tests, 5 when neither did, and otherwise the merge's status.
They also check what each call is given (the worker count of each pass, the
shared shard, the metrics path of each pass under ``$RUNNER_TEMP``, the raw
pass statuses and the staged outputs given to the merge) and what the step
publishes: the lane document, the summary table and ``published=true`` in
``GITHUB_OUTPUT`` after a merge that exits 0, and otherwise no lane document,
no ``published`` output, and one refusal line, always on stderr and in the
step summary when it can be written. A file left at the lane document's path
before the step never survives a refusal, a directory there (empty or not)
makes the publication fail, and the upload step uploads exactly that path,
only when the step's ``published`` output is ``true``.
Some tests hand the merge call to the real merge command, over documents the
stub passes write, so a status mismatch is refused by the merge itself.
"""

from __future__ import annotations

import json
import os
from pathlib import Path
import re
import shutil
import stat
import subprocess
import sys
from typing import Any

import pytest
import yaml

from scripts.suews import pytest_ci_metrics

pytestmark = [pytest.mark.tooling, pytest.mark.contract("C-TOOLING")]

REPO_ROOT = Path(__file__).resolve().parents[2]
WORKFLOW_PATH = REPO_ROOT / ".github/workflows/test-source-lane-reusable.yml"
STEP_NAME = "Install pure-Python dependencies and run wheel-free source lane"

_BASH = shutil.which("bash")
_BASH_SKIP = pytest.mark.skipif(
    not sys.platform.startswith("linux") or _BASH is None,
    reason="the workflow step is a bash script using GNU mv -T; it runs on Linux "
    "CI runners",
)

# Each call is logged as the metrics path it was given in SUEWS_CI_METRICS
# and its arguments, separated by the ASCII unit separator, so the test reads
# back the exact argument vectors. Each pytest pass is told apart by its
# marker expression; the merge and the dependency export by their script
# paths. Anything else is a call the step should not make, and fails loudly.
# A pass copies STUB_PARALLEL_DOC or STUB_SERIAL_DOC, when set, to the path it
# was given. The merge runs the real command when STUB_REAL_MERGE is set;
# otherwise it creates the two staged files, whatever status it then returns,
# so a test can show that the step publishes nothing after a failed merge
# even when staged files exist.
_PYTHON_STUB = """#!/usr/bin/env bash
{
  printf '%s' "${SUEWS_CI_METRICS:-}"
  for argument in "$@"; do printf '\\037%s' "$argument"; done
  printf '\\n'
} >> "$STUB_LOG"
case "$*" in
  *"-m pytest"*"and not serial"*)
    if [[ -n "${STUB_PARALLEL_DOC:-}" ]]; then cp "$STUB_PARALLEL_DOC" "$SUEWS_CI_METRICS"; fi
    exit "$STUB_PARALLEL" ;;
  *"-m pytest"*"and serial"*)
    if [[ -n "${STUB_SERIAL_DOC:-}" ]]; then cp "$STUB_SERIAL_DOC" "$SUEWS_CI_METRICS"; fi
    exit "$STUB_SERIAL" ;;
  *"pytest_ci_metrics_merge.py merge"*)
    if [[ -n "${STUB_REAL_MERGE:-}" ]]; then
      exec "$STUB_REAL_PYTHON" "$STUB_REPO_ROOT/$1" "${@:2}"
    fi
    while (( $# )); do
      case "$1" in
        --output) echo '{"stub": "merged document"}' > "$2" ;;
        --summary-output) printf '## stub merged table\\n' > "$2" ;;
      esac
      shift
    done
    exit "$STUB_MERGE" ;;
  *"export_pyproject_requirements.py"*) echo "stub-requirement" ; exit 0 ;;
  "-c "*) echo "python" ; exit 0 ;;
esac
echo "unexpected python call: $*" >&2
exit 99
"""

_UV_STUB = """#!/usr/bin/env bash
if [[ -n "${STUB_UV_LOG:-}" ]]; then
  {
    printf '%s' "uv"
    for argument in "$@"; do printf '\\037%s' "$argument"; done
    printf '\\n'
  } >> "$STUB_UV_LOG"
fi
exit 0
"""

Call = tuple[str, list[str]]


def _step_script() -> str:
    """Return the ``run`` block of the source lane's pytest step."""
    workflow = yaml.safe_load(WORKFLOW_PATH.read_text(encoding="utf-8"))
    for job in workflow["jobs"].values():
        for step in job.get("steps", []):
            if step.get("name") == STEP_NAME:
                return step["run"]
    raise AssertionError(f"no step named {STEP_NAME!r} in {WORKFLOW_PATH}")


def _write_stub(directory: Path, name: str, body: str) -> None:
    path = directory / name
    path.write_text(body, encoding="utf-8")
    path.chmod(path.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)


def _run_step(
    tmp_path: Path,
    parallel: int,
    serial: int,
    merge: int = 0,
    *,
    documents: tuple[Path, Path] | None = None,
    occupy_lane_directory: bool = False,
    lane_file: str | None = None,
    lane_path_is_directory: bool = False,
    lane_directory_entry: str | None = None,
    summary_is_directory: bool = False,
    lane: str = "unit",
) -> tuple[subprocess.CompletedProcess[str], list[Call]]:
    """Run the step with stubbed statuses; return the result and the calls.

    Each call is the ``SUEWS_CI_METRICS`` value it saw and its arguments.
    With ``documents``, the passes write those metrics and the real merge
    command runs over them. ``occupy_lane_directory`` puts a regular file
    where the step must create ``ci-metrics/``, so publishing fails.
    ``lane_file`` is written at the lane document's path before the step
    runs, as if left by an earlier step; ``lane_path_is_directory`` makes
    that path an empty directory instead, and ``lane_directory_entry`` names a
    file written inside it. ``GITHUB_OUTPUT`` is a fresh file under
    ``tmp_path``. ``summary_is_directory`` makes
    ``GITHUB_STEP_SUMMARY`` a directory, so the step summary cannot be
    written.
    """
    if occupy_lane_directory:
        (tmp_path / "ci-metrics").write_text("not a directory\n", encoding="utf-8")
    if lane_file is not None or lane_path_is_directory:
        lane_doc = _lane_document(tmp_path, lane=lane)
        lane_doc.parent.mkdir()
        if lane_path_is_directory:
            lane_doc.mkdir()
            if lane_directory_entry is not None:
                (lane_doc / lane_directory_entry).write_text(
                    "left by an earlier step\n", encoding="utf-8"
                )
        else:
            lane_doc.write_text(lane_file, encoding="utf-8")
    if summary_is_directory:
        (tmp_path / "step-summary.md").mkdir()
    stubs = tmp_path / "bin"
    stubs.mkdir()
    _write_stub(stubs, "python", _PYTHON_STUB)
    _write_stub(stubs, "uv", _UV_STUB)
    script = tmp_path / "step.sh"
    script.write_text(_step_script(), encoding="utf-8")
    runner_temp = tmp_path / "runner"
    runner_temp.mkdir()
    log = tmp_path / "calls.log"
    env = {
        "PATH": f"{stubs}{os.pathsep}{os.environ.get('PATH', '')}",
        "HOME": str(tmp_path),
        "RUNNER_TEMP": str(runner_temp),
        "LANE": lane,
        "MARKER_EXPR": lane,
        "SHARD": "1-of-2",
        "SUEWS_SOURCE_LANE_ONLY": "1",
        "SUEWS_CI_METRICS": f"ci-metrics/{lane}.json",
        "STUB_LOG": str(log),
        "STUB_UV_LOG": str(tmp_path / "uv.log"),
        "STUB_PARALLEL": str(parallel),
        "STUB_SERIAL": str(serial),
        "STUB_MERGE": str(merge),
        "GITHUB_STEP_SUMMARY": str(tmp_path / "step-summary.md"),
        "GITHUB_OUTPUT": str(_step_output_path(tmp_path)),
    }
    if documents is not None:
        env.update({
            "STUB_PARALLEL_DOC": str(documents[0]),
            "STUB_SERIAL_DOC": str(documents[1]),
            "STUB_REAL_MERGE": "1",
            "STUB_REAL_PYTHON": sys.executable,
            "STUB_REPO_ROOT": str(REPO_ROOT),
        })
    # GitHub runs `shell: bash` steps as `bash --noprofile --norc -eo pipefail`.
    result = subprocess.run(
        [_BASH, "--noprofile", "--norc", "-eo", "pipefail", str(script)],
        cwd=tmp_path,
        env=env,
        capture_output=True,
        text=True,
        check=False,
        timeout=60,
    )
    calls = []
    for line in log.read_text(encoding="utf-8").splitlines():
        metrics, *argv = line.split("\x1f")
        calls.append((metrics, argv))
    return result, calls


def _pytest_calls(calls: list[Call]) -> list[Call]:
    return [call for call in calls if call[1][:2] == ["-m", "pytest"]]


def _merge_calls(calls: list[Call]) -> list[Call]:
    return [call for call in calls if call[1][1:2] == ["merge"]]


def _lane_document(tmp_path: Path, lane: str = "unit") -> Path:
    """Return where the step publishes the lane's document (``SUEWS_CI_METRICS``)."""
    return tmp_path / "ci-metrics" / f"{lane}.json"


def _step_summary(tmp_path: Path) -> str:
    path = tmp_path / "step-summary.md"
    return path.read_text(encoding="utf-8") if path.exists() else ""


def _step_output_path(tmp_path: Path) -> Path:
    return tmp_path / "github-output"


def _step_output(tmp_path: Path) -> str:
    """Return what the step wrote to ``GITHUB_OUTPUT`` (empty if nothing)."""
    path = _step_output_path(tmp_path)
    return path.read_text(encoding="utf-8") if path.exists() else ""


def _refusal_lines(tmp_path: Path) -> list[str]:
    return [
        line
        for line in _step_summary(tmp_path).splitlines()
        if line.startswith("Pytest CI metrics not published")
    ]


def _document(tmp_path: Path, name: str, node_id: str, exit_code: int) -> Path:
    """Write a one-test metrics document certified as the plugin would."""
    seconds = {"setup": 0.01, "call": 0.1, "teardown": 0.01, "total": 0.12}
    measurement = {
        "available": True,
        "method": "linux-procfs-sampling",
        "reason": None,
        "status": "sampled",
        "unit": "bytes",
        "value": 100,
    }
    document: dict[str, Any] = {
        "schema_version": pytest_ci_metrics.SCHEMA_VERSION,
        "generated_at": "2026-12-08T00:00:00Z",
        "environment": {"hardware": None},
        "result": {
            "collection_errors": [],
            "exit_code": exit_code,
            "interrupted": False,
            "outcomes": {
                "failed": int(exit_code == 1),
                "passed": int(exit_code == 0),
                "skipped": 0,
                "xfailed": 0,
                "xpassed": 0,
            },
            "repeated_nodes": [],
            "workers_lost": [],
        },
        "phases": {
            phase: {"duration_seconds": 1.0}
            for phase in pytest_ci_metrics.SESSION_PHASES
        },
        "inventory": pytest_ci_metrics.inventory_of([node_id]),
        "execution": {
            "effective_worker_count": 1,
            "worker_finish_skew_seconds": 0.0,
            "worker_tail_over_median_seconds": 0.0,
            "workers": [],
            "xdist": False,
        },
        "resources": {
            "sample_count": 1,
            "sample_interval_seconds": 0.25,
            "process_tree_cpu_seconds": {**measurement, "unit": "seconds"},
            "process_tree_peak_rss_bytes": measurement,
            "controller_peak_rss_bytes": measurement,
        },
        "tests": [
            {
                "cpu_method": "os.times",
                "cpu_seconds": dict(seconds),
                "marker_reasons": {},
                "markers": [],
                "node_id": node_id,
                "outcome": "failed" if exit_code == 1 else "passed",
                "teardown_finished": True,
                "wall_seconds": dict(seconds),
            }
        ],
        "warnings": [],
    }
    document["certification"] = pytest_ci_metrics.certification(document)
    assert document["certification"]["complete"], document["certification"]
    path = tmp_path / name
    path.write_text(json.dumps(document), encoding="utf-8")
    return path


def _after(argv: list[str], flag: str, count: int = 1) -> list[str]:
    """Return the ``count`` arguments that follow ``flag``."""
    assert flag in argv, argv
    start = argv.index(flag) + 1
    return argv[start : start + count]


@pytest.mark.e2e
@_BASH_SKIP
@pytest.mark.parametrize(
    ("parallel", "serial", "expected"),
    [
        (0, 0, 0),
        (5, 5, 5),
        (5, 0, 0),
        (0, 5, 0),
        (1, 0, 1),
        (0, 2, 2),
        (1, 2, 2),
        (2, 1, 2),
    ],
)
def test_step_exits_with_the_larger_pytest_status(
    tmp_path: Path, parallel: int, serial: int, expected: int
) -> None:
    """Both passes and the merge run; the step keeps the worse pytest status."""
    result, calls = _run_step(tmp_path, parallel, serial)

    assert result.returncode == expected, result.stdout + result.stderr
    assert len(_pytest_calls(calls)) == 2
    assert _merge_calls(calls) == [calls[-1]]
    # The raw statuses are reported before 5 is read as "selected nothing",
    # and are what the merge is given.
    assert f"parallel pass {parallel}, serial pass {serial}" in result.stdout
    ((_, merge_argv),) = _merge_calls(calls)
    assert _after(merge_argv, "--parallel-status") == [str(parallel)]
    assert _after(merge_argv, "--serial-status") == [str(serial)]
    # The merge exited 0, so the staged document and table are published.
    assert json.loads(_lane_document(tmp_path).read_text(encoding="utf-8")) == {
        "stub": "merged document"
    }
    assert _step_summary(tmp_path) == "## stub merged table\n"
    assert _step_output(tmp_path) == "published=true\n"
    assert "Pytest CI metrics not published" not in result.stderr


@pytest.mark.e2e
@_BASH_SKIP
def test_step_fails_when_only_the_merge_fails(tmp_path: Path) -> None:
    """With both passes green, a refused merge fails the step."""
    result, calls = _run_step(tmp_path, 0, 0, merge=1)

    assert result.returncode == 1, result.stdout + result.stderr
    assert len(_merge_calls(calls)) == 1


@pytest.mark.e2e
@_BASH_SKIP
@pytest.mark.parametrize("merge", [1, 2])
def test_a_failed_merge_publishes_no_lane_document_and_one_refusal_line(
    tmp_path: Path, merge: int
) -> None:
    """Whatever the merge staged, a non-zero status publishes nothing."""
    result, _ = _run_step(tmp_path, 1, 0, merge=merge)
    refusal = (
        f"Pytest CI metrics not published (merge status {merge}, publication "
        "status 0); this lane uploads no metrics document."
    )

    assert result.returncode == 1, result.stdout + result.stderr
    assert not _lane_document(tmp_path).exists()
    assert not (tmp_path / "ci-metrics").exists()
    assert _step_summary(tmp_path).splitlines() == [refusal]
    # The refusal goes to stderr every time, not only when the step summary
    # cannot be written, and the upload step is not told to run.
    assert result.stderr.splitlines().count(refusal) == 1
    assert "published" not in _step_output(tmp_path)


@pytest.mark.e2e
@_BASH_SKIP
@pytest.mark.parametrize(("parallel", "expected"), [(0, 1), (2, 2)])
def test_a_failed_publication_publishes_nothing_and_fails_the_step(
    tmp_path: Path, parallel: int, expected: int
) -> None:
    """A lane directory that cannot be created leaves no document and one refusal.

    The table was appended before the move failed, so it is followed by the
    refusal line. A pytest failure still outranks the publication's status.
    """
    result, _ = _run_step(tmp_path, parallel, 0, occupy_lane_directory=True)

    assert result.returncode == expected, result.stdout + result.stderr
    assert (tmp_path / "ci-metrics").read_text(encoding="utf-8") == (
        "not a directory\n"
    )
    (refusal,) = _refusal_lines(tmp_path)
    assert refusal.startswith(
        "Pytest CI metrics not published (merge status 0, publication status "
    )
    assert not refusal.startswith(
        "Pytest CI metrics not published (merge status 0, publication status 0)"
    )
    assert refusal in result.stderr.splitlines()
    assert "published" not in _step_output(tmp_path)


@pytest.mark.e2e
@_BASH_SKIP
def test_a_status_mismatch_publishes_no_lane_document(tmp_path: Path) -> None:
    """The real merge refuses a document whose pass was seen to exit otherwise.

    The parallel pass exits 1 but its document records 0, as if the document
    had come from another run.
    """
    documents = (
        _document(tmp_path, "parallel-doc.json", "a.py::t1", 0),
        _document(tmp_path, "serial-doc.json", "b.py::t2", 0),
    )

    result, calls = _run_step(tmp_path, 1, 0, documents=documents)

    assert result.returncode == 1, result.stdout + result.stderr
    assert "parallel pass: pytest exited 1, but its document records exit status 0" in (
        result.stderr
    )
    assert len(_merge_calls(calls)) == 1
    assert not _lane_document(tmp_path).exists()
    assert _refusal_lines(tmp_path) == [
        "Pytest CI metrics not published (merge status 1, publication status 0); "
        "this lane uploads no metrics document."
    ]
    assert _step_summary(tmp_path).count("\n") == 1
    assert "published" not in _step_output(tmp_path)
    runner_temp = tmp_path / "runner"
    assert not (runner_temp / "ci-metrics-merged.json").exists()
    assert not (runner_temp / "ci-metrics-merged-summary.md").exists()


@pytest.mark.e2e
@_BASH_SKIP
def test_a_real_merge_publishes_the_lane_document_and_its_table(
    tmp_path: Path,
) -> None:
    """With matching statuses the real merge's staged files are published."""
    documents = (
        _document(tmp_path, "parallel-doc.json", "a.py::t1", 1),
        _document(tmp_path, "serial-doc.json", "b.py::t2", 0),
    )

    result, _ = _run_step(tmp_path, 1, 0, documents=documents)

    assert result.returncode == 1, result.stdout + result.stderr
    merged = json.loads(_lane_document(tmp_path).read_text(encoding="utf-8"))
    assert merged["certification"] == {"complete": True, "reasons": []}
    assert merged["inventory"]["node_count"] == 2
    assert merged["result"]["exit_code"] == 1
    summary = _step_summary(tmp_path)
    assert summary.count("## Pytest CI metrics") == 1
    assert "| Serial pass tests | 1 |" in summary
    assert _refusal_lines(tmp_path) == []
    assert not (tmp_path / "runner" / "ci-metrics-merged.json").exists()
    assert _step_output(tmp_path) == "published=true\n"


@pytest.mark.e2e
@_BASH_SKIP
def test_a_failing_pass_outranks_a_failing_merge(tmp_path: Path) -> None:
    """A pytest failure is what the step reports, even if the merge also fails."""
    result, _ = _run_step(tmp_path, 0, 2, merge=1)

    assert result.returncode == 2, result.stdout + result.stderr


@pytest.mark.e2e
@_BASH_SKIP
def test_step_runs_the_passes_and_the_merge_with_the_right_arguments(
    tmp_path: Path,
) -> None:
    """Worker counts, shard, metrics paths and merge paths, call by call."""
    _, calls = _run_step(tmp_path, 0, 0)
    runner_temp = tmp_path / "runner"
    parallel_metrics = str(runner_temp / "ci-metrics-parallel-pass.json")
    serial_metrics = str(runner_temp / "ci-metrics-serial-pass.json")

    (parallel_env, parallel_argv), (serial_env, serial_argv) = _pytest_calls(calls)
    # The parallel pass runs on four xdist workers, the serial pass on none.
    assert parallel_argv[parallel_argv.index("-m", 2) + 1] == "(unit) and not serial"
    assert _after(parallel_argv, "-n") == ["4"]
    assert _after(parallel_argv, "--dist") == ["worksteal"]
    assert serial_argv[serial_argv.index("-m", 2) + 1] == "(unit) and serial"
    assert _after(serial_argv, "-n") == ["0"]
    assert "--dist" not in serial_argv
    # Both passes take their tests from the same shard.
    shard = ["scripts.suews.pytest_shard", "--suews-shard", "1/2"]
    assert parallel_argv[parallel_argv.index("scripts.suews.pytest_shard") :] == shard
    assert serial_argv[serial_argv.index("scripts.suews.pytest_shard") :] == shard
    # Each pass writes its metrics under RUNNER_TEMP, outside ci-metrics/.
    assert parallel_env == parallel_metrics
    assert serial_env == serial_metrics
    # The merge reads both, is given the raw statuses, and stages its two
    # outputs under RUNNER_TEMP; the step then publishes them.
    ((_, merge_argv),) = _merge_calls(calls)
    assert merge_argv == [
        "scripts/suews/pytest_ci_metrics_merge.py",
        "merge",
        "--output",
        str(runner_temp / "ci-metrics-merged.json"),
        "--summary-output",
        str(runner_temp / "ci-metrics-merged-summary.md"),
        "--parallel-status",
        "0",
        "--serial-status",
        "0",
        parallel_metrics,
        serial_metrics,
    ]
    assert _lane_document(tmp_path).is_file()


_STALE_LANE_DOCUMENT = '{"stale": "document from before this step"}\n'


@pytest.mark.e2e
@_BASH_SKIP
@pytest.mark.parametrize("merge", [0, 1])
def test_a_lane_file_from_before_the_step_is_never_uploaded(
    tmp_path: Path, merge: int
) -> None:
    """A file already at the lane's path goes before the passes run.

    After a refused merge no lane document remains for the upload step; after
    a merge that exits 0 the staged document stands there instead.
    """
    result, _ = _run_step(tmp_path, 0, 0, merge=merge, lane_file=_STALE_LANE_DOCUMENT)

    assert result.returncode == merge, result.stdout + result.stderr
    if merge:
        assert not _lane_document(tmp_path).exists()
        assert len(_refusal_lines(tmp_path)) == 1
        assert "published" not in _step_output(tmp_path)
    else:
        assert json.loads(_lane_document(tmp_path).read_text(encoding="utf-8")) == {
            "stub": "merged document"
        }
        assert _refusal_lines(tmp_path) == []
        assert _step_output(tmp_path) == "published=true\n"


@pytest.mark.e2e
@_BASH_SKIP
@pytest.mark.parametrize("entry", [None, "stale.json"])
def test_a_directory_at_the_lane_path_fails_the_publication(
    tmp_path: Path, entry: str | None
) -> None:
    """``mv -T`` refuses to put the staged document inside a directory there.

    The directory is left as it was, empty or holding its one file, the
    staged document stays under RUNNER_TEMP, the step fails with the
    publication's status, and the upload step is not told to run, so the
    directory's contents are not uploaded.
    """
    result, _ = _run_step(
        tmp_path, 0, 0, lane_path_is_directory=True, lane_directory_entry=entry
    )

    assert result.returncode != 0, result.stdout + result.stderr
    assert _lane_document(tmp_path).is_dir()
    assert sorted(path.name for path in _lane_document(tmp_path).iterdir()) == (
        [] if entry is None else [entry]
    )
    assert (tmp_path / "runner" / "ci-metrics-merged.json").is_file()
    (refusal,) = _refusal_lines(tmp_path)
    assert refusal.startswith(
        "Pytest CI metrics not published (merge status 0, publication status "
    )
    assert f"publication status {result.returncode})" in refusal
    assert refusal in result.stderr.splitlines()
    assert "published" not in _step_output(tmp_path)


@pytest.mark.e2e
@_BASH_SKIP
@pytest.mark.parametrize(("merge", "publication"), [(0, 1), (1, 0)])
def test_an_unwritable_step_summary_still_prints_the_refusal_on_stderr(
    tmp_path: Path, merge: int, publication: int
) -> None:
    """With nowhere to append the refusal line, it still goes to stderr.

    After a merge that exits 0, appending the table fails first, so the
    publication fails and no lane document is published; after a refused
    merge nothing is published either.
    """
    result, _ = _run_step(tmp_path, 0, 0, merge=merge, summary_is_directory=True)

    assert result.returncode == 1, result.stdout + result.stderr
    assert not _lane_document(tmp_path).exists()
    assert (
        f"Pytest CI metrics not published (merge status {merge}, publication "
        f"status {publication}); this lane uploads no metrics document."
    ) in result.stderr.splitlines()
    assert "published" not in _step_output(tmp_path)


def test_the_upload_step_uploads_exactly_the_published_lane_document() -> None:
    """The upload's path is the step's SUEWS_CI_METRICS, uploaded only once published.

    The upload runs after a test failure too (``always()``), but only when the
    step's ``published`` output is ``true``, so a stale file or a directory at
    that path is never uploaded in place of a publication.
    """
    workflow = yaml.safe_load(WORKFLOW_PATH.read_text(encoding="utf-8"))
    (steps,) = [
        job["steps"]
        for job in workflow["jobs"].values()
        if any(step.get("name") == STEP_NAME for step in job.get("steps", []))
    ]
    (run_step,) = [step for step in steps if step.get("name") == STEP_NAME]
    (upload,) = [
        step
        for step in steps
        if str(step.get("uses", "")).startswith("actions/upload-artifact@")
    ]

    assert upload["with"]["path"] == run_step["env"]["SUEWS_CI_METRICS"]
    assert run_step["id"]
    assert upload["if"] == (
        f"always() && steps.{run_step['id']}.outputs.published == 'true'"
    )
    assert "printf 'published=true\\n' >> \"$GITHUB_OUTPUT\"" in run_step["run"]
    assert upload["with"]["if-no-files-found"] == "error"


def _uv_calls(tmp_path: Path) -> list[list[str]]:
    """Return recorded ``uv`` argument vectors from ``STUB_UV_LOG``."""
    return [
        line.split("\x1f")[1:]
        for line in (tmp_path / "uv.log").read_text(encoding="utf-8").splitlines()
        if line
    ]


@pytest.mark.core
@pytest.mark.e2e
@_BASH_SKIP
def test_tooling_lane_installs_pinned_coverage_tools_and_unit_does_not(
    tmp_path: Path,
) -> None:
    """The source-lane step installs exact python_coverage pins for tooling only."""
    source_wf = yaml.safe_load(WORKFLOW_PATH.read_text(encoding="utf-8"))
    run_step = next(
        step
        for job in source_wf["jobs"].values()
        for step in job.get("steps", [])
        if step.get("name") == STEP_NAME
    )
    assert run_step["env"]["LANE"] == "${{ inputs.lane }}"

    cov_install = next(
        step["run"]
        for step in yaml.safe_load(
            (REPO_ROOT / ".github/workflows/build-wheels-reusable.yml").read_text(
                encoding="utf-8"
            )
        )["jobs"]["python_coverage"]["steps"]
        if "pytest-cov==" in str(step.get("run", ""))
    )
    cov_active_lines = "\n".join(
        line
        for line in cov_install.splitlines()
        if not line.lstrip().startswith("#")
    )
    expected_pins = {
        pin
        for pin in re.findall(r"\b[\w.-]+==[\w.]+", cov_active_lines)
        if pin.startswith(("pytest-cov==", "coverage=="))
    }
    assert {pin.split("==")[0] for pin in expected_pins} == {"pytest-cov", "coverage"}

    tooling_dir = tmp_path / "tooling"
    tooling_dir.mkdir()
    tooling_res, _ = _run_step(tooling_dir, 0, 0, lane="tooling")
    assert tooling_res.returncode == 0, tooling_res.stdout + tooling_res.stderr
    (tooling_uv,) = _uv_calls(tooling_dir)

    unit_dir = tmp_path / "unit"
    unit_dir.mkdir()
    unit_res, _ = _run_step(unit_dir, 0, 0, lane="unit")
    assert unit_res.returncode == 0, unit_res.stdout + unit_res.stderr
    (unit_uv,) = _uv_calls(unit_dir)

    def _normalise(argv: list[str], root: Path) -> list[str]:
        return [arg.replace(str(root), "<ROOT>") for arg in argv]

    tooling_norm = _normalise(tooling_uv, tooling_dir)
    unit_norm = _normalise(unit_uv, unit_dir)
    assert tooling_norm[:2] == ["pip", "install"]
    assert unit_norm[:2] == ["pip", "install"]
    assert "" not in tooling_norm
    assert "" not in unit_norm
    assert not any(
        "pytest-cov" in arg or "coverage" in arg for arg in unit_norm
    )
    assert tooling_norm[: len(unit_norm)] == unit_norm
    extra = tooling_norm[len(unit_norm) :]
    assert len(extra) == len(expected_pins)
    assert set(extra) == expected_pins
