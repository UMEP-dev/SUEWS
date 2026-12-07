"""Exit-status contract of the source lane's two-pass pytest step (gh#2705).

The wheel-free source lane runs its selection in two pytest invocations, a
parallel pass and a ``serial`` pass, then merges the serial pass's metrics
into the lane's document. These tests run the step's actual ``run`` block
from ``test-source-lane-reusable.yml`` under bash, with stub ``python`` and
``uv`` commands on ``PATH`` that return controlled exit statuses, and check
the status the step exits with against the rule the merged document records:
the larger pytest status of the passes that selected tests, 5 when neither
did, and otherwise the merge's status. They also check what each call is
given: the worker count of each pass, the shared shard, the metrics path of
each pass under ``$RUNNER_TEMP``, and the merge's inputs and ``--output``.
"""

from __future__ import annotations

import os
from pathlib import Path
import shutil
import stat
import subprocess
import sys

import pytest
import yaml

pytestmark = [pytest.mark.tooling, pytest.mark.contract("C-TOOLING")]

REPO_ROOT = Path(__file__).resolve().parents[2]
WORKFLOW_PATH = REPO_ROOT / ".github/workflows/test-source-lane-reusable.yml"
STEP_NAME = "Install pure-Python dependencies and run wheel-free source lane"

_BASH = shutil.which("bash")
_BASH_SKIP = pytest.mark.skipif(
    sys.platform == "win32" or _BASH is None,
    reason="the workflow step is a bash script; it runs on Linux CI runners",
)

# Each call is logged as the metrics path it was given in SUEWS_CI_METRICS
# and its arguments, separated by the ASCII unit separator, so the test reads
# back the exact argument vectors. Each pytest pass is told apart by its
# marker expression; the merge and the dependency export by their script
# paths. Anything else is a call the step should not make, and fails loudly.
_PYTHON_STUB = """#!/usr/bin/env bash
{
  printf '%s' "${SUEWS_CI_METRICS:-}"
  for argument in "$@"; do printf '\\037%s' "$argument"; done
  printf '\\n'
} >> "$STUB_LOG"
case "$*" in
  *"-m pytest"*"and not serial"*) exit "$STUB_PARALLEL" ;;
  *"-m pytest"*"and serial"*) exit "$STUB_SERIAL" ;;
  *"pytest_ci_metrics.py merge"*) exit "$STUB_MERGE" ;;
  *"export_pyproject_requirements.py"*) echo "stub-requirement" ; exit 0 ;;
  "-c "*) echo "python" ; exit 0 ;;
esac
echo "unexpected python call: $*" >&2
exit 99
"""

_UV_STUB = """#!/usr/bin/env bash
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
    tmp_path: Path, parallel: int, serial: int, merge: int = 0
) -> tuple[subprocess.CompletedProcess[str], list[Call]]:
    """Run the step with stubbed statuses; return the result and the calls.

    Each call is the ``SUEWS_CI_METRICS`` value it saw and its arguments.
    """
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
        "LANE": "unit",
        "MARKER_EXPR": "unit",
        "SHARD": "1-of-2",
        "SUEWS_SOURCE_LANE_ONLY": "1",
        "SUEWS_CI_METRICS": "ci-metrics/unit.json",
        "STUB_LOG": str(log),
        "STUB_PARALLEL": str(parallel),
        "STUB_SERIAL": str(serial),
        "STUB_MERGE": str(merge),
    }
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


def _after(argv: list[str], flag: str, count: int = 1) -> list[str]:
    """Return the ``count`` arguments that follow ``flag``."""
    assert flag in argv, argv
    start = argv.index(flag) + 1
    return argv[start : start + count]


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
    # The raw statuses are reported before 5 is read as "selected nothing".
    assert f"parallel pass {parallel}, serial pass {serial}" in result.stdout


@_BASH_SKIP
def test_step_fails_when_only_the_merge_fails(tmp_path: Path) -> None:
    """With both passes green, a refused merge fails the step."""
    result, calls = _run_step(tmp_path, 0, 0, merge=1)

    assert result.returncode == 1, result.stdout + result.stderr
    assert len(_merge_calls(calls)) == 1


@_BASH_SKIP
def test_a_failing_pass_outranks_a_failing_merge(tmp_path: Path) -> None:
    """A pytest failure is what the step reports, even if the merge also fails."""
    result, _ = _run_step(tmp_path, 0, 2, merge=1)

    assert result.returncode == 2, result.stdout + result.stderr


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
    # The merge reads both and writes the lane's document under ci-metrics/.
    ((_, merge_argv),) = _merge_calls(calls)
    assert merge_argv == [
        "scripts/suews/pytest_ci_metrics.py",
        "merge",
        "--output",
        "ci-metrics/unit.json",
        parallel_metrics,
        serial_metrics,
    ]
