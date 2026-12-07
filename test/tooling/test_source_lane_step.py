"""Exit-status contract of the source lane's two-pass pytest step (gh#2705).

The wheel-free source lane runs its selection in two pytest invocations, a
parallel pass and a ``serial`` pass, then merges the serial pass's metrics
into the lane's document. These tests run the step's actual ``run`` block
from ``test-source-lane-reusable.yml`` under bash, with stub ``python`` and
``uv`` commands on ``PATH`` that return controlled exit statuses, and check
the status the step exits with against the rule the merged document records:
the larger pytest status of the passes that selected tests, 5 when neither
did, and otherwise the merge's status.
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

# Each pytest pass is told apart by its marker expression; the merge and the
# dependency export by their script paths. Anything else is a call the step
# should not make, and fails loudly.
_PYTHON_STUB = """#!/usr/bin/env bash
printf '%s\\n' "$*" >> "$STUB_LOG"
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
printf 'uv %s\\n' "$*" >> "$STUB_LOG"
exit 0
"""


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
) -> tuple[subprocess.CompletedProcess[str], list[str]]:
    """Run the step with stubbed statuses; return the result and the call log."""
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
    return result, log.read_text(encoding="utf-8").splitlines()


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
    pytest_calls = [call for call in calls if "-m pytest" in call]
    assert len(pytest_calls) == 2
    assert "(unit) and not serial" in pytest_calls[0]
    assert "(unit) and serial" in pytest_calls[1]
    assert "pytest_ci_metrics.py merge" in calls[-1]
    # The raw statuses are reported before 5 is read as "selected nothing".
    assert f"parallel pass {parallel}, serial pass {serial}" in result.stdout


@_BASH_SKIP
def test_step_fails_when_only_the_merge_fails(tmp_path: Path) -> None:
    """With both passes green, a refused merge fails the step."""
    result, calls = _run_step(tmp_path, 0, 0, merge=1)

    assert result.returncode == 1, result.stdout + result.stderr
    assert sum("pytest_ci_metrics.py merge" in call for call in calls) == 1


@_BASH_SKIP
def test_a_failing_pass_outranks_a_failing_merge(tmp_path: Path) -> None:
    """A pytest failure is what the step reports, even if the merge also fails."""
    result, _ = _run_step(tmp_path, 0, 2, merge=1)

    assert result.returncode == 2, result.stdout + result.stderr
