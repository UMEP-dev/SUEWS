"""Contract tests for workflow timing analysis and overhead calculations."""

from __future__ import annotations

import ast
from datetime import UTC, datetime
from fnmatch import fnmatchcase
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
from typing import Any

import pytest
import yaml

from scripts.suews import analyse_ci_run, tolerance_spread
from scripts.suews.analyse_ci_run import TargetNotCompletedError, analyse_run

pytestmark = [pytest.mark.tooling, pytest.mark.contract("C-TOOLING")]

REPO_ROOT = Path(__file__).resolve().parents[2]


def _workflow(name: str) -> dict[str, Any]:
    """Return a workflow as YAML."""
    path = REPO_ROOT / ".github/workflows" / name
    return yaml.safe_load(path.read_text(encoding="utf-8"))


@pytest.mark.core
def test_analysis_separates_dependency_queue_and_execution_time() -> None:
    """Workflow jobs retain distinct readiness, queue and execution durations."""
    run = {
        "id": 42,
        "created_at": "2026-07-15T00:00:00Z",
        "updated_at": "2026-07-15T00:01:54Z",
        "event": "pull_request",
        "head_sha": "abc123",
    }
    jobs = {
        "jobs": [
            _job("Detect", 0, 2, 10),
            _job("Build", 10, 15, 75, steps=[("Checkout", 15, 20), ("Build", 20, 75)]),
            _job("API", 75, 78, 108),
            _job("Gate", 108, 109, 114),
        ]
    }

    metrics = analyse_run(
        run,
        jobs,
        declared_needs={
            "Build": ["Detect"],
            "API": ["Build"],
            "Gate": ["API"],
        },
        target_job_pattern="Gate",
    )

    assert metrics["schema_version"] == 1
    assert metrics["workflow"]["elapsed_seconds"] == pytest.approx(114.0)
    assert metrics["observed_critical_path"]["job_names"] == [
        "Detect",
        "Build",
        "API",
        "Gate",
    ]
    assert metrics["observed_critical_path"][
        "orchestration_delay_seconds"
    ] == pytest.approx(0.0)
    assert metrics["observed_critical_path"]["runner_queue_seconds"] == pytest.approx(
        11.0
    )
    assert metrics["observed_critical_path"]["execution_seconds"] == pytest.approx(
        103.0
    )
    by_name = {job["name"]: job for job in metrics["jobs"]}
    assert by_name["Build"]["orchestration_delay_seconds"] == pytest.approx(0.0)
    assert by_name["Build"]["ready_offset_seconds"] == pytest.approx(10.0)
    assert by_name["Build"]["fan_in_spread_seconds"] == pytest.approx(0.0)
    assert by_name["Build"]["runner_queue_seconds"] == pytest.approx(5.0)
    assert by_name["Build"]["execution_seconds"] == pytest.approx(60.0)
    assert by_name["Build"]["steps"] == [
        {"duration_seconds": 5.0, "name": "Checkout"},
        {"duration_seconds": 55.0, "name": "Build"},
    ]


@pytest.mark.core
def test_target_not_yet_completed_is_a_distinct_error() -> None:
    """A target the Jobs API still reports in progress is not config drift."""
    run = {"id": 42, "created_at": "2026-07-15T00:00:00Z"}
    gate = _job("Gate", 108, 109, 114)
    gate.update(status="in_progress", conclusion=None, completed_at=None)
    jobs = {"jobs": [_job("Build", 0, 2, 100), gate]}

    with pytest.raises(TargetNotCompletedError, match="'Gate' is 'in_progress'"):
        analyse_run(
            run, jobs, declared_needs={"Gate": ["Build"]}, target_job_pattern="Gate"
        )

    # Marked completed but without a completion time yet: also still settling.
    gate.update(status="completed", conclusion="success")
    with pytest.raises(TargetNotCompletedError, match="'Gate' is 'completed'"):
        analyse_run(
            run, jobs, declared_needs={"Gate": ["Build"]}, target_job_pattern="Gate"
        )

    # A missing target still fails: the workflow and the pattern have drifted.
    with pytest.raises(ValueError, match="found 0") as missing:
        analyse_run(
            run,
            {"jobs": [_job("Build", 0, 2, 100)]},
            declared_needs={},
            target_job_pattern="Gate",
        )
    assert not isinstance(missing.value, TargetNotCompletedError)


@pytest.mark.core
def test_cli_skips_cleanly_when_target_not_yet_completed(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """The summary job reports a skip, not a failure, for a lagging Jobs API."""
    gate = _job("PR build validation", 108, 109, 114)
    gate.update(status="in_progress", conclusion=None, completed_at=None)
    payloads = {
        "run.json": {"id": 42, "created_at": "2026-07-15T00:00:00Z"},
        "jobs.json": {"jobs": [_job("Build", 0, 2, 100), gate]},
        "needs.json": {"PR build validation": ["Build"]},
    }
    for name, payload in payloads.items():
        (tmp_path / name).write_text(json.dumps(payload), encoding="utf-8")
    output = tmp_path / "metrics.json"
    summary = tmp_path / "summary.md"
    monkeypatch.setattr(
        "sys.argv",
        [
            "analyse_ci_run.py",
            "--run-json",
            str(tmp_path / "run.json"),
            "--jobs-json",
            str(tmp_path / "jobs.json"),
            "--needs-json",
            str(tmp_path / "needs.json"),
            "--output",
            str(output),
            "--summary",
            str(summary),
        ],
    )

    assert analyse_ci_run.main() == 0
    assert not output.exists()
    assert (
        "Skipped: Target 'PR build validation' is 'in_progress'"
        in summary.read_text(encoding="utf-8")
    )


@pytest.mark.core
def test_analysis_follows_dependency_fan_in_and_ignores_later_non_gate_job() -> None:
    """The latest declared predecessor, not a later summary, sets the gate path."""
    run = {
        "id": 43,
        "created_at": "2026-07-15T00:00:00Z",
        "updated_at": "2026-07-15T00:01:20Z",
        "event": "pull_request",
        "head_sha": "def456",
    }
    jobs = {
        "jobs": [
            _job("Build / linux", 0, 0, 20),
            _job("Build / windows", 0, 1, 40),
            _job("Gate", 42, 45, 55),
            _job("Later diagnostics", 55, 56, 80),
        ]
    }

    metrics = analyse_run(
        run,
        jobs,
        declared_needs={"Gate": ["Build / *"]},
        target_job_pattern="Gate",
    )

    gate = {job["name"]: job for job in metrics["jobs"]}["Gate"]
    assert gate["ready_offset_seconds"] == pytest.approx(40.0)
    assert gate["orchestration_delay_seconds"] == pytest.approx(2.0)
    assert gate["fan_in_spread_seconds"] == pytest.approx(20.0)
    assert gate["critical_predecessor"] == "Build / windows"
    assert metrics["workflow"]["gate_completed_at"] == "2026-07-15T00:00:55Z"
    assert metrics["observed_critical_path"]["job_names"] == [
        "Build / windows",
        "Gate",
    ]


@pytest.mark.core
def test_new_ci_observability_surfaces_trigger_normal_ci() -> None:
    """Metrics workflow/config-only changes remain inside the positive CI filter."""
    root = Path(__file__).resolve().parents[2]
    path_filters = (root / ".github/path-filters.yml").read_text(encoding="utf-8")

    assert "- '.github/workflows/ci-metrics-overhead.yml'" in path_filters
    assert "- '.github/workflows/build-wheels-reusable.yml'" in path_filters
    assert "- '.github/workflows/test-source-lane-reusable.yml'" in path_filters
    assert "- '.github/workflows/test-wheel-lane-reusable.yml'" in path_filters
    assert "- '.github/workflows/tolerance-spread-reusable.yml'" in path_filters
    assert "- '.github/ci-metrics-needs.json'" in path_filters


@pytest.mark.core
def test_api_lane_runs_measured_xdist_workers_with_a_serial_escape_hatch() -> None:
    """Wheel lanes run -n 4/4/2 worksteal per platform (1 for abi3_smoke) unless serialised."""
    root = Path(__file__).resolve().parents[2]
    workflow = (root / ".github/workflows/test-wheel-lane-reusable.yml").read_text(
        encoding="utf-8"
    )

    assert "pytest==9.1.1 pytest-xdist==3.8.0" in workflow
    main_invocation = re.search(
        r"^[ \t]*python -m pytest -p scripts\.suews\.pytest_ci_metrics test \\\n"
        r'[ \t]+-m "\$MARKER_EXPR" -v --tb=short --durations=25 \$XDIST_ARGS '
        r'\$\{SHARD_ARGS\[@\]\+"\$\{SHARD_ARGS\[@\]\}"\}[ \t]*$',
        workflow,
        flags=re.MULTILINE,
    )
    assert main_invocation is not None
    # macOS runners run this step with Bash 3.2, where a bare "${ARR[@]}" of an
    # empty array under `set -u` aborts the step ("unbound variable"); every
    # array expansion must use the guarded ${ARR[@]+"${ARR[@]}"} form.
    bare_array_expansions = re.findall(r'(?<!\+)"\$\{\w+\[@\]\}"', workflow)
    assert bare_array_expansions == []

    # Measured in #1786: the worker counts are per platform, never -n auto.
    workers = dict(
        re.findall(
            r"^\s+(manylinux|win|macosx)\)\s+WORKERS=(\d+)", workflow, re.MULTILINE
        )
    )
    assert workers == {"manylinux": "4", "win": "4", "macosx": "2"}
    assert "-n auto" not in workflow
    assert 'echo "xdist_args=-n ${WORKERS} --dist worksteal"' in workflow

    # The escape hatch is a workflow_call input, matched per platform name.
    parsed = yaml.safe_load(workflow)
    call_inputs = parsed[True]["workflow_call"]["inputs"]
    assert "default" in call_inputs["serial_platforms"]
    assert not call_inputs["serial_platforms"]["default"]
    assert 'if [[ "$SERIAL_LIST" == *",${PLATFORM},"* ]]; then' in workflow

    caller = yaml.safe_load(
        (root / ".github/workflows/build-publish_to_pypi.yml").read_text(
            encoding="utf-8"
        )
    )
    dispatch_inputs = caller[True]["workflow_dispatch"]["inputs"]
    assert "default" in dispatch_inputs["api_serial_platforms"]
    assert not dispatch_inputs["api_serial_platforms"]["default"]
    # The wheel-backed lanes are chained inside each platform's build-wheels call,
    # so the caller hands the escape hatch to that call and the reusable workflow
    # forwards it to every wheel-backed lane.
    chain_with = caller["jobs"]["build_wheels"]["with"]
    assert chain_with["serial_platforms"] == (
        "${{ inputs.api_serial_platforms || vars.SUEWS_API_SERIAL_PLATFORMS || '' }}"
    )
    wheels_workflow = yaml.safe_load(
        (root / ".github/workflows/build-wheels-reusable.yml").read_text(
            encoding="utf-8"
        )
    )
    wheels_inputs = wheels_workflow[True]["workflow_call"]["inputs"]
    assert "default" in wheels_inputs["serial_platforms"]
    assert not wheels_inputs["serial_platforms"]["default"]
    for lane_job_id in ("native_tests", "os_compat_tests", "abi3_smoke_tests"):
        assert (
            wheels_workflow["jobs"][lane_job_id]["with"]["serial_platforms"]
            == "${{ inputs.serial_platforms }}"
        )


@pytest.mark.parametrize("lane", ["native", "os_compat", "abi3_smoke"])
def test_a_wheel_lane_finds_its_platforms_by_the_quoted_runner_label(lane: str) -> None:
    """Without the quotes, ``macos-15`` is also found in ``macos-15-intel``."""
    call = _workflow("build-publish_to_pypi.yml")["jobs"]["build_wheels"]["with"]
    gate = call["run_native_tests" if lane == "native" else f"run_{lane}"]
    assert f"contains(needs.determine_matrix.outputs.{lane}_buildplat" in gate
    assert "format('\"{0}\"', matrix.buildplat[0]))" in gate


@pytest.mark.smoke
def test_api_lane_consumes_mcp_artifact_after_build() -> None:
    """Wheel lanes consuming suews-mcp-dist wait on both wheel and MCP builds."""
    root = Path(__file__).resolve().parents[2]
    caller = yaml.safe_load(
        (root / ".github/workflows/build-publish_to_pypi.yml").read_text(
            encoding="utf-8"
        )
    )
    chain_job = caller["jobs"]["build_wheels"]
    assert {"determine_matrix", "build_mcp"} <= set(chain_job["needs"])
    assert chain_job["with"]["run_native_tests"].startswith(
        "${{ needs.build_mcp.result == 'success' && "
    )
    assert chain_job["with"]["run_os_compat"].startswith(
        "${{ needs.build_mcp.result == 'success' && "
    )
    assert chain_job["with"]["run_abi3_smoke"].startswith(
        "${{ needs.build_mcp.result == 'success' && "
    )

    wheels_workflow = yaml.safe_load(
        (root / ".github/workflows/build-wheels-reusable.yml").read_text(
            encoding="utf-8"
        )
    )
    for lane_job_id, expects_mcp in (
        ("native_tests", True),
        ("os_compat_tests", True),
        ("abi3_smoke_tests", True),
    ):
        lane_job = wheels_workflow["jobs"][lane_job_id]
        assert lane_job["needs"] == ["layout", "build"]
        assert lane_job["uses"].endswith("/test-wheel-lane-reusable.yml")
        assert lane_job["with"]["install_mcp"] is expects_mcp

    wheel_lane_workflow = (
        root / ".github/workflows/test-wheel-lane-reusable.yml"
    ).read_text(encoding="utf-8")
    assert "name: suews-mcp-dist" in wheel_lane_workflow
    assert "path: mcp-dist/" in wheel_lane_workflow
    assert "mcp-dist/*.whl" in wheel_lane_workflow

    declared_needs = json.loads(
        (root / ".github/ci-metrics-needs.json").read_text(encoding="utf-8")
    )
    for group in ("Native tests", "OS compat tests", "ABI3 smoke tests"):
        patterns = [pattern for pattern in declared_needs if f"/ {group} / " in pattern]
        assert patterns, group
        for pattern in patterns:
            assert "Build MCP package" in declared_needs[pattern]


@pytest.mark.smoke
def test_api_lane_waits_for_its_own_platform_wheel_only() -> None:
    """Each platform's wheel-backed lanes are chained behind that platform's wheel build.

    The caller runs one reusable-workflow call per platform, so the wheel lanes
    inside it depend on one wheel, and the declared-needs graph read by
    analyse_ci_run.py says the same per platform.
    """
    root = Path(__file__).resolve().parents[2]
    caller = yaml.safe_load(
        (root / ".github/workflows/build-publish_to_pypi.yml").read_text(
            encoding="utf-8"
        )
    )
    chain_job = caller["jobs"]["build_wheels"]
    assert chain_job["strategy"]["matrix"]["buildplat"] == (
        "${{ fromJson(needs.determine_matrix.outputs.buildplat) }}"
    )
    assert chain_job["strategy"]["fail-fast"] is False
    assert "matrix.buildplat[1]" in chain_job["name"]
    assert chain_job["with"]["buildplat_json"].startswith("${{ format('[[")

    declared_needs = json.loads(
        (root / ".github/ci-metrics-needs.json").read_text(encoding="utf-8")
    )
    wheel_jobs = [
        f"Build and test ({platform}) / wheel | cp312 | {platform}"
        for platform in (
            "manylinux x86_64",
            "macosx arm64",
            "macosx x86_64",
            "win AMD64",
        )
    ]
    for platform in ("manylinux x86_64", "macosx arm64", "macosx x86_64", "win AMD64"):
        for lane_group, leaf in (
            ("Native tests", "native | cp312 | x"),
            ("OS compat tests", "os_compat | cp312 | x"),
            ("ABI3 smoke tests", "abi3_smoke | cp315 | x"),
        ):
            lane_job = f"Build and test ({platform}) / {lane_group} / {leaf}"
            patterns = [k for k in declared_needs if fnmatchcase(lane_job, k)]
            dependencies = {d for k in patterns for d in declared_needs[k]}
            wheels_waited_for = [
                wheel
                for wheel in wheel_jobs
                if any(fnmatchcase(wheel, d) for d in dependencies)
            ]
            assert wheels_waited_for == [
                f"Build and test ({platform}) / wheel | cp312 | {platform}"
            ], (platform, lane_group)
    gate = declared_needs["PR build validation"]
    assert any(fnmatchcase(wheel_jobs[0], d) for d in gate)
    assert any(
        fnmatchcase(
            "Build and test (win AMD64) / Native tests / native | cp312 | win AMD64",
            d,
        )
        for d in gate
    )
    assert any(
        fnmatchcase(
            "Source tests (tooling) / tooling | cp312 | manylinux x86_64",
            d,
        )
        for d in gate
    )
    assert any(
        fnmatchcase(
            "Source tests (unit) / unit | cp312 | manylinux x86_64",
            d,
        )
        for d in gate
    )


@pytest.mark.smoke
def test_api_lane_requires_nonempty_mcp_protocol_collection() -> None:
    """Missing SDK, executable or protocol nodes cannot silently pass CI."""
    root = Path(__file__).resolve().parents[2]
    wheel_lane_workflow = (
        root / ".github/workflows/test-wheel-lane-reusable.yml"
    ).read_text(encoding="utf-8")
    for required in (
        "from mcp.client.session import ClientSession",
        "from mcp.client.stdio import StdioServerParameters, stdio_client",
        "import sysconfig",
        'active_bin_dir = Path(sysconfig.get_path("scripts"))',
        'shutil.which("suews-mcp", path=str(active_bin_dir))',
        'protocol_witness="test/e2e/test_protocol_handshake.py"',
        'python -m pytest --collect-only "$protocol_witness"',
        '-m "$MARKER_EXPR" -q',
    ):
        assert required in wheel_lane_workflow

    protocol_test = (root / "test/e2e/test_protocol_handshake.py").read_text(
        encoding="utf-8"
    )
    # The protocol test must declare smoke plus a non-physics primary axis
    # so the wheel lanes collect it.
    tree = ast.parse(protocol_test)
    mod_marks: set[str] = set()
    for node in tree.body:
        if isinstance(node, ast.Assign) and any(
            isinstance(t, ast.Name) and t.id == "pytestmark" for t in node.targets
        ):
            for sub in ast.walk(node.value):
                if (
                    isinstance(sub, ast.Attribute)
                    and isinstance(sub.value, ast.Attribute)
                    and sub.value.attr == "mark"
                ):
                    mod_marks.add(sub.attr)
    assert "smoke" in mod_marks, mod_marks
    assert mod_marks & {"tooling", "unit", "native"}, mod_marks
    assert "physics" not in mod_marks, mod_marks
    assert '_ACTIVE_BIN_DIR = Path(sysconfig.get_path("scripts"))' in protocol_test


@pytest.mark.smoke
def test_caller_matrix_jobs_are_reusable_workflow_calls() -> None:
    """A matrix of test or report jobs is one reusable call, never N top-level jobs.

    GitHub nests the jobs of a called workflow under the caller's name, so a
    matrix inside a reusable workflow renders as one group in the checks list
    while a bare ``strategy.matrix`` job in the caller scatters its cells
    across the top level (``.claude/rules/ci/conventions.md``, "Matrix jobs
    render as one group"). Every job in the build workflow that carries a
    matrix must therefore be a ``uses:`` call, and a call whose name does not
    fan out over the matrix must be static.
    """
    root = Path(__file__).resolve().parents[2]
    caller = yaml.safe_load(
        (root / ".github/workflows/build-publish_to_pypi.yml").read_text(
            encoding="utf-8"
        )
    )

    bare_matrix_jobs = [
        job_id
        for job_id, job in caller["jobs"].items()
        if "matrix" in (job.get("strategy") or {}) and "uses" not in job
    ]
    assert bare_matrix_jobs == []

    for job_id, job in caller["jobs"].items():
        if "uses" not in job:
            continue
        assert "runs-on" not in job, job_id
        assert "steps" not in job, job_id
        # GitHub rejects these keys on a caller job; they belong on the inner job.
        assert "continue-on-error" not in job, job_id
        assert "timeout-minutes" not in job, job_id
        if "matrix" not in (job.get("strategy") or {}):
            assert "matrix." not in job.get("name", ""), job_id


@pytest.mark.smoke
def test_tolerance_spread_group_is_one_reusable_call() -> None:
    """The spread matrix lives in its reusable workflow behind one static name."""
    root = Path(__file__).resolve().parents[2]
    caller = yaml.safe_load(
        (root / ".github/workflows/build-publish_to_pypi.yml").read_text(
            encoding="utf-8"
        )
    )
    group = caller["jobs"]["tolerance_spread"]
    assert group["name"] == "Tolerance spread"
    assert group["uses"].endswith("/tolerance-spread-reusable.yml")
    assert "strategy" not in group
    assert {"determine_matrix", "build_wheels"} <= set(group["needs"])
    # The trigger decision stays on the caller: `inputs.*` inside the reusable
    # workflow is the workflow_call input, not the dispatch input.
    assert "github.event_name == 'schedule'" in group["if"]
    assert "inputs.tolerance_spread == true" in group["if"]
    assert group["with"]["buildplat_json"] == (
        "${{ needs.determine_matrix.outputs.buildplat }}"
    )
    assert group["with"]["python_json"] == (
        "${{ needs.determine_matrix.outputs.bookend_python }}"
    )
    # Recording only: the group does not feed the gate.
    assert "tolerance_spread" not in caller["jobs"]["pr-gate"]["needs"]

    reusable = yaml.safe_load(
        (root / ".github/workflows/tolerance-spread-reusable.yml").read_text(
            encoding="utf-8"
        )
    )
    triggers = reusable[True] if True in reusable else reusable["on"]
    assert set(triggers) == {"workflow_call"}
    assert set(triggers["workflow_call"]["inputs"]) == {
        "buildplat_json",
        "python_json",
        "build_profile",
    }
    (cell,) = reusable["jobs"].values()
    assert cell["name"] == (
        "${{ matrix.python_version }}-${{ matrix.buildplat[1] }} "
        "${{ matrix.buildplat[2] }}"
    )
    assert cell["continue-on-error"] is True
    assert cell["timeout-minutes"] == 45
    assert cell["strategy"]["fail-fast"] is False
    assert cell["strategy"]["matrix"] == {
        "buildplat": "${{ fromJson(inputs.buildplat_json) }}",
        "python_version": "${{ fromJson(inputs.python_json) }}",
    }

    download = next(
        step
        for step in cell["steps"]
        if str(step.get("uses", "")).startswith("actions/download-artifact@")
    )
    assert download["with"]["name"] == (
        "cp312-${{ matrix.buildplat[1] }}-${{ matrix.buildplat[2] }}"
    )
    upload = cell["steps"][-1]
    assert upload["if"] == "always()"
    assert upload["with"]["name"] == (
        "tolerance-spread-${{ matrix.buildplat[1] }}-${{ matrix.buildplat[2] }}"
        "-${{ matrix.python_version }}"
    )
    assert upload["with"]["if-no-files-found"] == "error"
    measure = next(
        step
        for step in cell["steps"]
        if "tolerance_spread.py" in str(step.get("run", ""))
    )
    assert measure["env"]["SUEWS_BUILD_PROFILE"] == "${{ inputs.build_profile }}"

    declared_needs = json.loads(
        (root / ".github/ci-metrics-needs.json").read_text(encoding="utf-8")
    )
    child = "Tolerance spread / cp312-win AMD64"
    patterns = [k for k in declared_needs if fnmatchcase(child, k)]
    assert patterns == ["Tolerance spread / *"]
    dependencies = declared_needs[patterns[0]]
    assert "Determine build matrix" in dependencies
    assert any(
        fnmatchcase("Build and test (win AMD64) / wheel | cp312 | win AMD64", d)
        for d in dependencies
    )


@pytest.mark.core
def test_publish_jobs_download_only_cpython_wheel_artifacts() -> None:
    """PyPI publishers must not merge metrics or MCP files into ``dist``."""
    workflow_path = (
        Path(__file__).resolve().parents[2]
        / ".github/workflows/build-publish_to_pypi.yml"
    )
    workflow = yaml.safe_load(workflow_path.read_text(encoding="utf-8"))
    wheel_pattern = "cp[0-9][0-9][0-9]-*"

    for job_name in ("deploy_testpypi", "deploy_pypi"):
        steps = workflow["jobs"][job_name]["steps"]
        download = next(
            step
            for step in steps
            if str(step.get("uses", "")).startswith("actions/download-artifact@")
        )
        assert download["with"]["pattern"] == wheel_pattern
        assert download["with"]["merge-multiple"] is True

    assert fnmatchcase("cp312-manylinux-x86_64", wheel_pattern)
    assert fnmatchcase("cp314-macosx-arm64", wheel_pattern)
    assert not fnmatchcase("ci-metrics-native-cp312-manylinux-x86_64", wheel_pattern)
    assert not fnmatchcase("ci-metrics-physics-cp312-macosx-arm64", wheel_pattern)
    assert not fnmatchcase("suews-mcp-dist", wheel_pattern)


def _job(
    name: str,
    created: int,
    started: int,
    completed: int,
    *,
    steps: list[tuple[str, int, int]] | None = None,
) -> dict[str, object]:
    """Build a minimal GitHub Actions job payload relative to midnight."""
    return {
        "name": name,
        "created_at": _timestamp(created),
        "started_at": _timestamp(started),
        "completed_at": _timestamp(completed),
        "status": "completed",
        "conclusion": "success",
        "steps": [
            {
                "name": step_name,
                "started_at": _timestamp(step_started),
                "completed_at": _timestamp(step_completed),
            }
            for step_name, step_started, step_completed in (steps or [])
        ],
    }


def _timestamp(offset_seconds: int) -> str:
    """Return an ISO timestamp at the requested midnight offset."""
    timestamp = datetime(2026, 7, 15, tzinfo=UTC).timestamp() + offset_seconds
    return datetime.fromtimestamp(timestamp, tz=UTC).isoformat().replace("+00:00", "Z")


@pytest.mark.smoke
def test_checkout_abba_workflow_is_manual_sequential_and_non_production() -> None:
    """The blob-filter experiment stays on one Windows runner and out of CI."""
    root = Path(__file__).resolve().parents[2]
    workflow = (root / ".github/workflows/benchmark-checkout-provenance.yml").read_text(
        encoding="utf-8"
    )
    path_filters = (root / ".github/path-filters.yml").read_text(encoding="utf-8")

    assert "workflow_dispatch:" in workflow
    assert "pull_request:" not in workflow
    assert "push:" not in workflow
    assert workflow.count("runs-on: windows-2025") == 1
    assert "A1 - full checkout" in workflow
    assert "B1 - blob:none checkout" in workflow
    assert "B2 - blob:none checkout" in workflow
    assert "A2 - full checkout" in workflow
    assert (
        workflow.index("A1 - full checkout")
        < workflow.index("B1 - blob:none checkout")
        < workflow.index("B2 - blob:none checkout")
        < workflow.index("A2 - full checkout")
    )
    assert workflow.count("filter: blob:none") == 3  # B1, B2, final build source
    assert "fetch-depth: 0" in workflow
    assert "expected_sha must equal the dispatched default-branch SHA" in workflow
    assert "test_tier: smoke" in workflow
    assert "uses: ./.github/actions/build-suews" in workflow
    assert "- '.github/workflows/benchmark-checkout-provenance.yml'" in path_filters


def test_python_coverage_job_records_with_the_api_lane_pins() -> None:
    """The sharded nightly coverage jobs never gate, preserve pins, and fail closed.

    The six shard jobs and the downstream combine job must stay out of the
    nightly alert and the PR gate like the other recording jobs, carry
    continue-on-error and bounded timeouts, install the wheel lane's exact test
    requirements plus pinned pytest-cov and coverage, and only publish the
    canonical `python-coverage` artefact after all six shards pass fail-closed
    validation.
    """
    root = Path(__file__).resolve().parents[2]
    caller = yaml.safe_load(
        (root / ".github/workflows/build-publish_to_pypi.yml").read_text(
            encoding="utf-8"
        )
    )
    wheels = yaml.safe_load(
        (root / ".github/workflows/build-wheels-reusable.yml").read_text(
            encoding="utf-8"
        )
    )
    # Both jobs are chained behind the Linux wheel build inside the per-platform
    # reusable call, so coverage starts as soon as the Linux wheel exists.
    assert "python_coverage" not in caller["jobs"]
    assert "python_coverage_combine" not in caller["jobs"]
    job = wheels["jobs"]["python_coverage"]
    trigger = caller["jobs"]["build_wheels"]["with"]["run_python_coverage"]

    assert job["name"] == "Python coverage (Linux cp312 shard ${{ matrix.shard }}-of-6)"
    assert job["needs"] == "build"
    assert job["if"] == "inputs.run_python_coverage"
    assert job["continue-on-error"] is True
    assert job["strategy"] == {
        "fail-fast": False,
        "matrix": {"shard": [1, 2, 3, 4, 5, 6]},
    }
    # Budgets agreed with the maintainer on 21 December 2026 (six shards).
    assert job["timeout-minutes"] == 70
    run_step = next(s for s in job["steps"] if "--cov" in str(s.get("run", "")))
    # The step times out before the job does so timed-out shards never stage data.
    assert run_step["timeout-minutes"] == 60
    stage_step = next(s for s in job["steps"] if s.get("id") == "stage_coverage")
    assert stage_step["timeout-minutes"] == 5
    assert "matrix.buildplat[1] == 'manylinux'" in trigger
    assert "needs.build_mcp.result == 'success'" in trigger
    assert "github.event_name == 'schedule'" in trigger
    assert "inputs.python_coverage == true" in trigger
    for job_id in ("python_coverage", "python_coverage_combine"):
        assert job_id not in caller["jobs"]["pr-gate"]["needs"]

    def pins(text: str) -> set[str]:
        return set(re.findall(r"\b[\w.-]+==[\w.]+", text))

    install = next(
        step["run"]
        for step in job["steps"]
        if "pytest-cov==" in str(step.get("run", ""))
    )
    wheel_lane_workflow = (
        root / ".github/workflows/test-wheel-lane-reusable.yml"
    ).read_text(encoding="utf-8")
    lane_install = next(
        line for line in wheel_lane_workflow.splitlines() if "pytest==" in line
    )
    assert pins(lane_install) <= pins(install)
    assert {p.split("==")[0] for p in pins(install) - pins(lane_install)} == {
        "pytest-cov",
        "coverage",
    }

    run = run_step["run"]
    assert '-m "not qgis"' in run
    # The exhaustive mutation sweep times out under coverage; the unit lane runs it.
    assert (
        "--deselect test/unit/test_adversarial_mutations.py"
        "::test_exhaustive_all_leaf_mutation_matrix" in run
    )
    assert "-p scripts.suews.pytest_ci_metrics" in run
    assert "-p scripts.suews.pytest_coverage_guard" in run
    assert "-p scripts.suews.pytest_shard" in run
    assert '--suews-shard "${SHARD_INDEX}/${SHARD_TOTAL}"' in run
    assert 'SUEWS_CI_METRICS="$SHARD_METRICS"' in run
    assert 'SUEWS_COVERAGE_GUARD_JSON="$SHARD_GUARD"' in run
    assert "-n 4" in run
    assert re.search(r"--cov-report=(?:\s|$)", run)
    # The wiring between the run and staging steps: ids the later `if:`s
    # read, the bare --cov that turns measurement on, and the shard env.
    assert run_step["id"] == "run_coverage"
    assert re.search(r"(?m)^\s*--cov\s*\\?$", run)
    assert run_step["env"]["SHARD_INDEX"] == "${{ matrix.shard }}"
    assert run_step["env"]["SHARD_TOTAL"] == "6"

    stage_step = next(
        s for s in job["steps"] if "coverage_shards.py stage" in str(s.get("run", ""))
    )
    assert stage_step["id"] == "stage_coverage"
    # Run and stage must name the same metrics and guard files, and the
    # stage and upload conditions are pinned whole, not by substring.
    for var in ("SHARD_METRICS", "SHARD_GUARD"):
        assert stage_step["env"][var] == run_step["env"][var], var
    assert stage_step["if"] == (
        "${{ !cancelled() && steps.run_coverage.outputs.shard_completed == 'true' }}"
    )
    assert stage_step["env"]["SHARD_TOTAL"] == "6"
    assert stage_step["env"]["SHARD_INDEX"] == "${{ matrix.shard }}"
    assert stage_step["env"]["PYTEST_EXIT_CODE"] == (
        "${{ steps.run_coverage.outputs.pytest_exit_code }}"
    )
    assert '--metrics-json "$SHARD_METRICS"' in stage_step["run"]
    assert '--pytest-exit-code "$PYTEST_EXIT_CODE"' in stage_step["run"]
    assert '--total "$SHARD_TOTAL"' in stage_step["run"]
    assert '--shard "$SHARD_INDEX"' in stage_step["run"]
    assert re.search(r"--source-db \.coverage(\s|$)", stage_step["run"])
    assert '--guard-json "$SHARD_GUARD"' in stage_step["run"]
    shard_upload = job["steps"][-1]
    assert shard_upload["if"] == (
        "${{ !cancelled() && steps.stage_coverage.outcome == 'success' }}"
    )
    assert (
        shard_upload["with"]["name"] == "python-coverage-shard-${{ matrix.shard }}-of-6"
    )
    # Staging writes where the upload reads.
    stage_out = re.search(r"--out-dir (\S+)", stage_step["run"])
    assert stage_out is not None
    assert shard_upload["with"]["path"].rstrip("/") == stage_out.group(1)


def test_python_coverage_combine_job_fails_closed_and_avoids_self_dependency() -> None:
    """python_coverage_combine validates all six shards before publishing and has no DAG cycle."""
    root = Path(__file__).resolve().parents[2]
    wheels = yaml.safe_load(
        (root / ".github/workflows/build-wheels-reusable.yml").read_text(
            encoding="utf-8"
        )
    )
    job = wheels["jobs"]["python_coverage"]
    combine = wheels["jobs"]["python_coverage_combine"]

    assert combine["name"] == "Python coverage combine (Linux cp312)"
    assert combine["needs"] == ["build", "python_coverage"]
    assert combine["continue-on-error"] is True
    assert combine["timeout-minutes"] == 15
    assert combine["if"] == (
        "${{ !cancelled() && inputs.run_python_coverage"
        " && needs.build.result == 'success'"
        " && needs.python_coverage.result != 'skipped' }}"
    )

    shard_install = next(
        s["run"] for s in job["steps"] if "pytest-cov==" in str(s.get("run", ""))
    )
    combine_install = next(
        s["run"] for s in combine["steps"] if "coverage==" in str(s.get("run", ""))
    )
    assert re.findall(r"\bcoverage==[\w.]+", combine_install) == re.findall(
        r"\bcoverage==[\w.]+", shard_install
    )

    download_step = next(
        s
        for s in combine["steps"]
        if str(s.get("uses", "")).startswith("actions/download-artifact@")
    )
    assert download_step["with"]["pattern"] == "python-coverage-shard-*-of-6"
    assert download_step["with"]["merge-multiple"] is False

    combine_step = next(
        s
        for s in combine["steps"]
        if "coverage_shards.py combine" in str(s.get("run", ""))
    )
    assert "--expected-shards 6" in combine_step["run"]
    # The combine reads the directory the download wrote.
    shards_dir = re.search(r"--shards-dir (\S+)", combine_step["run"])
    assert shards_dir is not None
    assert download_step["with"]["path"].rstrip("/") == shards_dir.group(1)
    assert "--json-out coverage/coverage.json" in combine_step["run"]
    assert "--xml-out coverage/coverage.xml" in combine_step["run"]

    assert "if" not in next(
        s
        for s in combine["steps"]
        if "coverage_summary.py coverage/coverage.json" in str(s.get("run", ""))
    )

    # The upload runs only when the combine step itself succeeded (never on
    # always()), but does not depend on the summary step after it.
    upload = combine["steps"][-1]
    assert combine_step["id"] == "combine"
    assert combine_step["timeout-minutes"] == 10
    assert upload["if"] == "${{ !cancelled() && steps.combine.outcome == 'success' }}"
    assert upload["with"]["name"] == "python-coverage"
    assert "coverage/coverage.json" in upload["with"]["path"]
    assert "coverage/coverage.xml" in upload["with"]["path"]
    assert upload["with"]["if-no-files-found"] == "error"
    assert upload["with"]["retention-days"] == 30

    declared_needs = json.loads(
        (root / ".github/ci-metrics-needs.json").read_text(encoding="utf-8")
    )
    assert "Build and test (manylinux x86_64) / Python coverage *" not in declared_needs
    shard_name = (
        "Build and test (manylinux x86_64) / Python coverage (Linux cp312 shard 1-of-6)"
    )
    combine_name = (
        "Build and test (manylinux x86_64) / Python coverage combine (Linux cp312)"
    )
    assert [k for k in declared_needs if fnmatchcase(shard_name, k)] == [
        "Build and test (manylinux x86_64) / Python coverage (Linux cp312 shard *)"
    ]
    assert [k for k in declared_needs if fnmatchcase(combine_name, k)] == [combine_name]
    legacy_name = "Build and test (manylinux x86_64) / Python coverage (Linux cp312)"
    assert [k for k in declared_needs if fnmatchcase(legacy_name, k)] == [legacy_name]
    combine_deps = declared_needs[combine_name]
    assert any(fnmatchcase(shard_name, d) for d in combine_deps)
    assert not any(fnmatchcase(combine_name, d) for d in combine_deps)
    assert not any(fnmatchcase(legacy_name, d) for d in combine_deps)

    cov_jobs = {
        "jobs": [
            _job("Determine build matrix", 0, 1, 5),
            _job("Build MCP package", 5, 6, 15),
            _job(
                "Build and test (manylinux x86_64) / wheel | cp312 | manylinux x86_64",
                15,
                16,
                40,
            ),
            *[
                _job(
                    f"Build and test (manylinux x86_64) / Python coverage (Linux cp312 shard {k}-of-6)",
                    40,
                    41,
                    100 + k,
                )
                for k in range(1, 7)
            ],
            _job(combine_name, 106, 107, 120),
        ]
    }
    report = analyse_run(
        {
            "id": 2987,
            "created_at": _timestamp(0),
            "event": "schedule",
            "head_sha": "abc123",
        },
        cov_jobs,
        declared_needs=declared_needs,
        target_job_pattern=combine_name,
    )
    assert report["workflow"]["elapsed_seconds"] == pytest.approx(120.0)
    assert report["observed_critical_path"]["job_names"][-2:] == [
        "Build and test (manylinux x86_64) / Python coverage (Linux cp312 shard 6-of-6)",
        combine_name,
    ]


def test_ci_metrics_needs_preserves_legacy_unsharded_python_coverage_runs() -> None:
    """Historical unsharded Python coverage jobs keep their wheel/MCP dependencies."""
    root = Path(__file__).resolve().parents[2]
    declared_needs = json.loads(
        (root / ".github/ci-metrics-needs.json").read_text(encoding="utf-8")
    )
    legacy_name = "Build and test (manylinux x86_64) / Python coverage (Linux cp312)"
    wheel_name = "Build and test (manylinux x86_64) / wheel | cp312 | manylinux x86_64"
    report = analyse_run(
        {
            "id": 48695142332,
            "created_at": _timestamp(0),
            "event": "schedule",
            "head_sha": "legacy123",
        },
        {
            "jobs": [
                _job("Determine build matrix", 0, 1, 5),
                _job("Build MCP package", 5, 6, 15),
                _job(wheel_name, 15, 16, 40),
                _job(legacy_name, 40, 41, 100),
            ]
        },
        declared_needs=declared_needs,
        target_job_pattern=legacy_name,
    )
    assert report["workflow"]["elapsed_seconds"] == pytest.approx(100.0)
    assert report["observed_critical_path"]["job_names"][-2:] == [
        wheel_name,
        legacy_name,
    ]


def _write_gh_stub(bin_dir: Path) -> None:
    """Write a minimal executable ``gh`` stub into ``bin_dir`` for workflow step tests."""
    stub = bin_dir / "gh"
    stub.write_text(
        "#!/usr/bin/env python3\n"
        "import json\n"
        "import os\n"
        "import re\n"
        "import sys\n"
        "argv = sys.argv[1:]\n"
        "args = ' '.join(argv)\n"
        "paginate = '--paginate' in argv\n"
        "m_lbl = re.search(r'/issues/(\\d+)/labels', args)\n"
        "m_pr_files = re.search(r'/pulls/(\\d+)/files', args)\n"
        "if m_lbl:\n"
        "    by_pr = json.loads(os.environ.get('FAKE_GH_LABELS_BY_PR', '{}'))\n"
        "    pr = m_lbl.group(1)\n"
        "    raw = (\n"
        "        by_pr[pr]\n"
        "        if pr in by_pr\n"
        "        else json.loads(os.environ.get('FAKE_GH_LABELS_JSON', '[]'))\n"
        "    )\n"
        "    pages = raw if (raw and isinstance(raw[0], list)) else [raw]\n"
        "    shown = pages if paginate else pages[:1]\n"
        "    for page in shown:\n"
        "        sys.stdout.write(json.dumps(page) + '\\n')\n"
        "elif m_pr_files or '/compare/' in args:\n"
        "    sys.stdout.write(os.environ.get('FAKE_GH_FILES', '') + '\\n')\n"
        "else:\n"
        "    sys.exit(f'unexpected gh call: {args}')\n",
        encoding="utf-8",
    )
    stub.chmod(0o755)


@pytest.mark.smoke
@pytest.mark.skipif(
    sys.platform == "win32"
    or shutil.which("bash") is None
    or shutil.which("jq") is None,
    reason="Workflow shell steps run under bash + jq on Linux CI",
)
@pytest.mark.parametrize(
    ("event_name", "api_labels", "head_ref", "base_sha", "expected"),
    [
        ("pull_request", ["0-physics:change"], "", "", "true"),
        ("pull_request", ["1-maintenance", "0-numerics:change"], "", "", "true"),
        (
            "pull_request",
            [["1-maintenance"], ["0-numerics:change"]],
            "",
            "",
            "true",
        ),
        (
            "pull_request",
            [["0-physics:change"], ["0-numerics:change"]],
            "",
            "",
            "true",
        ),
        ("pull_request", ["1-maintenance", "2-meta:governance"], "", "", "false"),
        (
            "merge_group",
            ["0-numerics:change"],
            "refs/heads/gh-readonly-queue/master/pr-42-ba5e000",
            "ba5e000",
            "true",
        ),
        (
            "merge_group",
            [["1-maintenance"], ["0-numerics:change"]],
            "refs/heads/gh-readonly-queue/master/pr-42-ba5e000",
            "ba5e000",
            "true",
        ),
        (
            "merge_group",
            ["1-maintenance"],
            "refs/heads/gh-readonly-queue/master/pr-42-ba5e000",
            "ba5e000",
            "false",
        ),
        (
            "merge_group",
            ["1-maintenance"],
            "refs/heads/gh-readonly-queue/master/pr-42-a11ce41",
            "ba5e000",
            "true",
        ),
        (
            "merge_group",
            [],
            "refs/heads/gh-readonly-queue/master/batch-deadbeef",
            "ba5e000",
            "true",
        ),
    ],
)
def test_determine_matrix_label_step_reads_live_api_labels(
    tmp_path: Path,
    event_name: str,
    api_labels: list[str] | list[list[str]],
    head_ref: str,
    base_sha: str,
    expected: str,
) -> None:
    """Live API labels drive physics-full selection across PR and merge_group contexts."""
    # ARRANGE
    root = Path(__file__).resolve().parents[2]
    workflow = yaml.safe_load(
        (root / ".github/workflows/build-publish_to_pypi.yml").read_text(
            encoding="utf-8"
        )
    )
    job = workflow["jobs"]["determine_matrix"]
    step = next(s for s in job["steps"] if s.get("id") == "physics-label")
    # The matrix script and, through the job's output, every later job read it.
    found = "${{ steps.physics-label.outputs.found || 'false' }}"
    (matrix,) = (s for s in job["steps"] if s.get("id") == "set-matrix")
    assert matrix["env"]["PHYSICS_CHANGE"] == job["outputs"]["physics_change"] == found
    assert json.loads(step["env"]["LABELS_JSON"]) == [
        "0-physics:change",
        "0-numerics:change",
    ]

    bin_dir = tmp_path / "bin"
    bin_dir.mkdir()
    _write_gh_stub(bin_dir)
    gh_out = tmp_path / "github_output"
    gh_out.write_text("", encoding="utf-8")

    env = {
        **os.environ,
        "PATH": f"{bin_dir}:{os.environ.get('PATH', '')}",
        "GITHUB_OUTPUT": str(gh_out),
        "EVENT_NAME": event_name,
        "PR_NUMBER": "42",
        "FAKE_GH_LABELS_JSON": json.dumps(api_labels),
        "MERGE_HEAD_REF": head_ref,
        "MERGE_BASE_SHA": base_sha,
        "REPO": "UMEP-dev/SUEWS",
        "LABELS_JSON": step["env"]["LABELS_JSON"],
    }

    # ACT
    result = subprocess.run(
        ["bash", "-c", step["run"]],
        env=env,
        check=True,
        capture_output=True,
        text=True,
    )

    # ASSERT
    outputs = dict(
        line.split("=", 1)
        for line in gh_out.read_text(encoding="utf-8").splitlines()
        if "=" in line
    )
    assert outputs["found"] == expected
    if api_labels == [["0-physics:change"], ["0-numerics:change"]]:
        assert "(0-physics:change, 0-numerics:change)" in result.stdout


@pytest.mark.smoke
@pytest.mark.skipif(
    sys.platform == "win32"
    or shutil.which("bash") is None
    or shutil.which("jq") is None,
    reason="Workflow shell steps run under bash + jq on Linux CI",
)
@pytest.mark.parametrize(
    "case",
    [
        pytest.param(
            {
                "event_name": "pull_request",
                "is_draft": "false",
                "test_tier": "smoke",
                "head_ref": "",
                "base_sha": "",
                "files": "test/fixtures/data_test/sample_output_2012-01.csv",
                "labels": ["1-maintenance"],
                "expected_rc": 1,
                "expected_substring": "without 0-physics:change or 0-numerics:change",
            },
            id="pr-unlabelled-ref-fails",
        ),
        pytest.param(
            {
                "event_name": "pull_request",
                "is_draft": "false",
                "test_tier": "physics-full",
                "head_ref": "",
                "base_sha": "",
                "files": (
                    "test/fixtures/data_test/sample_output_2012-01.csv\n"
                    "test/fixtures/data_test/provenance.json"
                ),
                "labels": ["1-maintenance", "0-numerics:change"],
                "expected_rc": 0,
                "expected_substring": (
                    "[OK] Reference and physics changes carry #42: 0-numerics:change"
                ),
            },
            id="pr-numerics-physics-full-passes",
        ),
        pytest.param(
            {
                "event_name": "pull_request",
                "is_draft": "false",
                "test_tier": "physics-full",
                "head_ref": "",
                "base_sha": "",
                "files": "test/fixtures/w16_most.csv",
                "labels": ["1-bug", "0-physics:change"],
                "expected_rc": 0,
                "expected_substring": (
                    "[OK] Reference and physics changes carry #42: 0-physics:change"
                ),
            },
            id="pr-physics-physics-full-passes",
        ),
        pytest.param(
            {
                "event_name": "pull_request",
                "is_draft": "false",
                "test_tier": "smoke",
                "head_ref": "",
                "base_sha": "",
                "files": "test/fixtures/data_test/sample_output_2012-01.csv",
                "labels": ["1-maintenance", "0-numerics:change"],
                "expected_rc": 1,
                "expected_substring": (
                    "requires test_tier=physics-full, but this workflow run used test_tier=smoke"
                ),
            },
            id="pr-late-label-without-physics-full-fails",
        ),
        pytest.param(
            {
                "event_name": "pull_request",
                "is_draft": "true",
                "test_tier": "smoke",
                "head_ref": "",
                "base_sha": "",
                "files": "test/fixtures/data_test/sample_output_2012-01.csv",
                "labels": ["1-maintenance", "0-numerics:change"],
                "expected_rc": 0,
                "expected_substring": (
                    "[OK] Reference and physics changes carry #42: 0-numerics:change"
                ),
            },
            id="draft-pr-numerics-smoke-passes",
        ),
        pytest.param(
            {
                "event_name": "pull_request",
                "is_draft": "false",
                "test_tier": "physics-full",
                "head_ref": "",
                "base_sha": "",
                "files": "test/fixtures/w16_most.csv",
                "labels": ["0-physics:change", "0-numerics:change"],
                "expected_rc": 1,
                "expected_substring": "mutually exclusive",
            },
            id="pr-both-labels-fails",
        ),
        pytest.param(
            {
                "event_name": "pull_request",
                "is_draft": "false",
                "test_tier": "physics-full",
                "head_ref": "",
                "base_sha": "",
                "files": "test/fixtures/w16_most.csv",
                "labels": [
                    ["1-maintenance", "0-physics:change"],
                    ["2-infra:ci", "0-numerics:change"],
                ],
                "expected_rc": 1,
                "expected_substring": "mutually exclusive",
            },
            id="pr-split-pages-both-labels-fails",
        ),
        pytest.param(
            {
                "event_name": "pull_request",
                "is_draft": "false",
                "test_tier": "physics-full",
                "head_ref": "",
                "base_sha": "",
                "files": "test/fixtures/w16_most.csv",
                "labels": [["1-maintenance"], ["0-numerics:change"]],
                "expected_rc": 0,
                "expected_substring": (
                    "[OK] Reference and physics changes carry #42: 0-numerics:change"
                ),
            },
            id="pr-split-pages-second-page-label-passes",
        ),
        pytest.param(
            {
                "event_name": "pull_request",
                "is_draft": "false",
                "test_tier": "standard",
                "head_ref": "",
                "base_sha": "",
                "files": "src/suews/src/suews_phys_ohm.f95",
                "labels": ["1-maintenance"],
                "expected_rc": 0,
                "expected_substring": (
                    "::warning::PR #42 touches physics source without 0-physics:change or 0-numerics:change"
                ),
            },
            id="pr-unlabelled-physics-warns",
        ),
        pytest.param(
            {
                "event_name": "merge_group",
                "is_draft": "false",
                "test_tier": "physics-full",
                "head_ref": "refs/heads/gh-readonly-queue/master/pr-42-ba5e000",
                "base_sha": "ba5e000",
                "files": "test/fixtures/w16_most.csv",
                "labels": ["0-numerics:change"],
                "expected_rc": 0,
                "expected_substring": (
                    "[OK] Reference and physics changes carry #42: 0-numerics:change"
                ),
            },
            id="mq-single-pr-labelled-passes",
        ),
        pytest.param(
            {
                "event_name": "merge_group",
                "is_draft": "false",
                "test_tier": "physics-full",
                "head_ref": "refs/heads/gh-readonly-queue/master/pr-42-ba5e000",
                "base_sha": "ba5e000",
                "files": "test/fixtures/w16_most.csv",
                "labels": ["1-maintenance"],
                "expected_rc": 1,
                "expected_substring": (
                    "PR #42 changes stored reference outputs without 0-physics:change or 0-numerics:change"
                ),
            },
            id="mq-single-pr-unlabelled-ref-fails",
        ),
        pytest.param(
            {
                "event_name": "merge_group",
                "is_draft": "false",
                "test_tier": "physics-full",
                "head_ref": "refs/heads/gh-readonly-queue/master/pr-42-ba5e000",
                "base_sha": "ba5e000",
                "files": "test/fixtures/w16_most.csv",
                "labels": ["0-physics:change", "0-numerics:change"],
                "expected_rc": 1,
                "expected_substring": "mutually exclusive",
            },
            id="mq-single-pr-both-labels-fails",
        ),
        pytest.param(
            {
                "event_name": "merge_group",
                "is_draft": "false",
                "test_tier": "physics-full",
                "head_ref": "refs/heads/gh-readonly-queue/master/pr-42-a11ce41",
                "base_sha": "ba5e000",
                "files": "README.md\ntest/fixtures/w16_most.csv",
                "labels": ["1-maintenance"],
                "expected_rc": 0,
                "expected_substring": (
                    "[OK] Multi-PR or unparsed merge_group ref gated by physics-full"
                ),
            },
            id="mq-multi-pr-ref-does-not-misattribute-to-tail-pr",
        ),
        pytest.param(
            {
                "event_name": "merge_group",
                "is_draft": "false",
                "test_tier": "standard",
                "head_ref": "refs/heads/gh-readonly-queue/master/pr-42-a11ce41",
                "base_sha": "ba5e000",
                "files": "README.md\ntest/fixtures/w16_most.csv",
                "labels": ["1-maintenance"],
                "expected_rc": 1,
                "expected_substring": "requires test_tier=physics-full",
            },
            id="mq-multi-pr-ref-without-physics-full-fails",
        ),
        pytest.param(
            {
                "event_name": "pull_request",
                "is_draft": "false",
                "test_tier": "standard",
                "head_ref": "",
                "base_sha": "",
                "files": "test/fixtures/data_test/stebbs_test/sample_output_stebbs.csv",
                "labels": ["1-maintenance"],
                "expected_rc": 1,
                "expected_substring": (
                    "PR #42 changes stored reference outputs without 0-physics:change or 0-numerics:change"
                ),
            },
            id="pr-unlabelled-stebbs-output-fails",
        ),
        pytest.param(
            {
                "event_name": "pull_request",
                "is_draft": "false",
                "test_tier": "standard",
                "head_ref": "",
                "base_sha": "",
                "files": (
                    "test/fixtures/data_test/stebbs_test/sample_config.yml\n"
                    "test/fixtures/data_test/stebbs_test/test_2017_data_15_mp.txt"
                ),
                "labels": ["1-maintenance"],
                "expected_rc": 0,
                "expected_substring": (
                    "[OK] No reference outputs or physics source changed"
                ),
            },
            id="pr-unlabelled-stebbs-inputs-pass",
        ),
        pytest.param(
            {
                "event_name": "pull_request",
                "is_draft": "false",
                "test_tier": "standard",
                "head_ref": "",
                "base_sha": "",
                "files": (
                    "test/fixtures/benchmark1/forcing/Kc1_2011_data_5.txt\n"
                    "test/fixtures/benchmark1/benchmark1b.yml\n"
                    "test/fixtures/benchmark1/benchmark1b.pkl"
                ),
                "labels": ["1-maintenance"],
                "expected_rc": 0,
                "expected_substring": (
                    "[OK] No reference outputs or physics source changed"
                ),
            },
            id="pr-unlabelled-benchmark1-fixtures-pass",
        ),
        pytest.param(
            {
                "event_name": "merge_group",
                "is_draft": "false",
                "test_tier": "physics-full",
                "head_ref": "refs/heads/gh-readonly-queue/master/batch-deadbeef",
                "base_sha": "ba5e000",
                "files": "README.md",
                "labels": [],
                "expected_rc": 0,
                "expected_substring": (
                    "[OK] Multi-PR or unparsed merge_group ref gated by physics-full"
                ),
            },
            id="mq-unparsed-batch-ref-gated-by-physics-full",
        ),
    ],
)
def test_check_physics_label_gate_enforces_exclusivity_tier_and_queue_refs(
    tmp_path: Path,
    case: dict[str, object],
) -> None:
    """Fixture refreshes require exactly one classification label and a physics-full run."""
    # ARRANGE
    root = Path(__file__).resolve().parents[2]
    workflow = yaml.safe_load(
        (root / ".github/workflows/build-publish_to_pypi.yml").read_text(
            encoding="utf-8"
        )
    )
    job = workflow["jobs"]["check_physics_label"]
    assert job["needs"] == ["determine_matrix"]
    step = job["steps"][0]
    assert json.loads(step["env"]["LABELS_JSON"]) == [
        "0-physics:change",
        "0-numerics:change",
    ]

    bin_dir = tmp_path / "bin"
    bin_dir.mkdir()
    _write_gh_stub(bin_dir)

    event_name = str(case["event_name"])
    env = {
        **os.environ,
        "PATH": f"{bin_dir}:{os.environ.get('PATH', '')}",
        "EVENT_NAME": event_name,
        "REPO": "UMEP-dev/SUEWS",
        "PR_NUMBER": "42",
        "IS_DRAFT": str(case["is_draft"]),
        "DETERMINE_MATRIX_RESULT": "success",
        "TEST_TIER": str(case["test_tier"]),
        "MERGE_HEAD_REF": str(case["head_ref"]),
        "MERGE_BASE_SHA": str(case["base_sha"]),
        "MERGE_HEAD_SHA": "head111" if event_name == "merge_group" else "",
        "LABELS_JSON": step["env"]["LABELS_JSON"],
        "FAKE_GH_FILES": str(case["files"]),
        "FAKE_GH_LABELS_BY_PR": json.dumps({"42": case["labels"]}),
    }

    # ACT
    result = subprocess.run(
        ["bash", "-c", step["run"]],
        env=env,
        check=False,
        capture_output=True,
        text=True,
    )

    # ASSERT
    assert result.returncode == case["expected_rc"], result.stdout + result.stderr
    assert str(case["expected_substring"]) in result.stdout


@pytest.mark.smoke
def test_check_physics_label_ref_regex_governs_only_live_reference_outputs() -> None:
    """check_physics_label ref_regex matches only live reference outputs, not inputs or dead fixtures."""
    # ARRANGE
    root = Path(__file__).resolve().parents[2]
    workflow = yaml.safe_load(
        (root / ".github/workflows/build-publish_to_pypi.yml").read_text(
            encoding="utf-8"
        )
    )
    run_script = workflow["jobs"]["check_physics_label"]["steps"][0]["run"]
    match = re.search(r"ref_regex='([^']+)'", run_script)
    assert match is not None, "ref_regex definition missing from check_physics_label"
    ref_pattern = re.compile(match.group(1))

    # ACT
    fixtures_root = root / "test/fixtures"
    matched_files = sorted(
        path.relative_to(root).as_posix()
        for path in fixtures_root.rglob("*")
        if path.is_file() and ref_pattern.search(path.relative_to(root).as_posix())
    )
    expected_files = sorted([
        *(
            f"test/fixtures/data_test/sample_output_2012-{month:02d}.csv"
            for month in range(1, 13)
        ),
        "test/fixtures/data_test/provenance.json",
        "test/fixtures/data_test/stebbs_test/sample_output_stebbs.csv",
        "test/fixtures/ehc_reference/ehc_facets.csv",
        "test/fixtures/ehc_reference/ehc_slab.csv",
        "test/fixtures/ehc_reference/provenance.json",
        "test/fixtures/w16_most.csv",
    ])

    # ASSERT
    assert matched_files == expected_files
    test_sources = "\n".join(
        path.read_text(encoding="utf-8", errors="ignore")
        for path in (root / "test").rglob("*.py")
        if path != Path(__file__).resolve()
    )
    for token in (
        "sample_output_2012-",
        "provenance.json",
        "sample_output_stebbs.csv",
        "ehc_reference",
        "ehc_facets",
        "ehc_slab",
        "w16_most.csv",
    ):
        assert token in test_sources, (
            f"Governed reference fixture {token!r} is not read by any test"
        )


@pytest.mark.parametrize("publisher", ["deploy_testpypi", "deploy_pypi"])
def test_nothing_is_published_unless_every_test_job_succeeded(publisher: str) -> None:
    job = _workflow("build-publish_to_pypi.yml")["jobs"][publisher]
    for needed in ("tooling", "unit", "build_wheels", "build_mcp"):
        assert needed in job["needs"]
        assert f"needs.{needed}.result == 'success' &&" in job["if"]


def test_the_workflow_passes_every_value_the_build_plan_comment_reads() -> None:
    """A value that is not passed stops the script or leaves a gap in the comment."""
    script = (REPO_ROOT / ".github/scripts/post-ci-summary.js").read_text(
        encoding="utf-8"
    )
    (step,) = (
        step
        for step in _workflow("build-publish_to_pypi.yml")["jobs"]["post-ci-summary"][
            "steps"
        ]
        if "post-ci-summary.js" in step.get("with", {}).get("script", "")
    )
    read = set(re.findall(r"\benv\.([A-Z0-9_]+)", script))
    assert "BUILDPLAT_JSON" in read
    assert read <= set(step["env"])


@pytest.mark.core
def test_every_job_of_a_pull_request_has_its_declared_needs() -> None:
    """``analyse_run`` refuses a job that ``ci-metrics-needs.json`` does not name."""
    declared_needs = json.loads(
        (REPO_ROOT / ".github/ci-metrics-needs.json").read_text(encoding="utf-8")
    )
    run = {
        "id": 2366,
        "created_at": "2026-11-28T00:00:00Z",
        "event": "pull_request",
        "head_sha": "abc123",
    }
    pull_request = {
        "jobs": [
            _job("Detect code changes", 0, 1, 8),
            _job("Determine build matrix", 8, 9, 14),
            _job("Build MCP package", 14, 15, 35),
            _job("Check pytest marker axis", 0, 1, 15),
            _job("Physics-change label", 14, 15, 19),
            _job("Schema version audit / Require schema version bump", 0, 1, 12),
            _job(
                "Data-interface version audit / Validate data-interface version histories",
                0,
                1,
                16,
            ),
            _job("Source tests (tooling) / layout", 14, 15, 20),
            _job(
                "Source tests (tooling) / tooling | cp312 | manylinux x86_64",
                20,
                22,
                80,
            ),
            _job("Source tests (unit) / layout", 14, 15, 20),
            _job(
                "Source tests (unit) / unit | cp312 | manylinux x86_64",
                20,
                22,
                110,
            ),
            _job(
                "Source tests (unit) / unit | cp315 | manylinux x86_64",
                20,
                22,
                105,
            ),
            _job("Build and test (manylinux x86_64) / test layout", 35, 36, 40),
            _job(
                "Build and test (manylinux x86_64) / wheel | cp312 | manylinux x86_64",
                35,
                38,
                280,
            ),
            _job(
                "Build and test (manylinux x86_64) / Native tests / native | cp312 | manylinux x86_64 shard 1-of-2",
                280,
                282,
                360,
            ),
            _job(
                "Build and test (manylinux x86_64) / OS compat tests / os_compat | cp312 | manylinux x86_64",
                280,
                282,
                330,
            ),
            _job(
                "Build and test (manylinux x86_64) / ABI3 smoke tests / abi3_smoke | cp315 | manylinux x86_64",
                280,
                282,
                310,
            ),
            _job("Core-test guard (Linux)", 360, 362, 375),
            _job("PR build validation", 375, 376, 382),
        ]
    }
    metrics = analyse_run(run, pull_request, declared_needs=declared_needs)
    assert metrics["observed_critical_path"]["target_job"] == "PR build validation"
    by_name = {j["name"]: j for j in metrics["jobs"]}
    assert (
        "Source tests (tooling) / tooling | cp312 | manylinux x86_64"
        in by_name["Core-test guard (Linux)"]["declared_dependencies"]
    )
    assert (
        "Source tests (unit) / unit | cp312 | manylinux x86_64"
        in by_name["Core-test guard (Linux)"]["declared_dependencies"]
    )
    assert (
        "Build and test (manylinux x86_64) / wheel | cp312 | manylinux x86_64"
        in by_name[
            "Build and test (manylinux x86_64) / Native tests / native | cp312 | manylinux x86_64 shard 1-of-2"
        ]["declared_dependencies"]
    )


@pytest.mark.core
def test_tolerance_spread_resolves_physics_sample_test_dir(tmp_path: Path) -> None:
    """tolerance_spread locates test/physics/test_sample_output.py safely and fails closed."""
    repo_root = Path(__file__).resolve().parents[2]
    live_dir = tolerance_spread._resolve_sample_test_dir(repo_root / "test")
    assert live_dir == repo_root / "test" / "physics"
    assert (live_dir / "test_sample_output.py").is_file()

    w3_test = tmp_path / "w3" / "test"
    (w3_test / "physics").mkdir(parents=True)
    (w3_test / "physics" / "test_sample_output.py").write_text(
        "# sample\n", encoding="utf-8"
    )
    assert tolerance_spread._resolve_sample_test_dir(w3_test) == w3_test / "physics"

    # Missing -> FileNotFoundError.
    empty_test = tmp_path / "empty" / "test"
    empty_test.mkdir(parents=True)
    with pytest.raises(FileNotFoundError, match=r"test_sample_output\.py not found"):
        tolerance_spread._resolve_sample_test_dir(empty_test)

    # Symlinked sample test file -> rejected fail-closed.
    sym_test = tmp_path / "sym" / "test"
    (sym_test / "physics").mkdir(parents=True)
    outside = tmp_path / "outside_sample.py"
    outside.write_text("# ext\n", encoding="utf-8")
    try:
        os.symlink(outside, sym_test / "physics" / "test_sample_output.py")
    except OSError:
        pytest.skip(reason="OS does not permit creating symlinks in temp directory")
    with pytest.raises(ValueError, match="Symlink or junction"):
        tolerance_spread._resolve_sample_test_dir(sym_test)
