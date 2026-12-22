"""Which runs the merge gate lets through (``.github/scripts/pr-gate.sh``)."""

from __future__ import annotations

import json
import os
from pathlib import Path
import re
import subprocess
from typing import Any

import pytest
import yaml

from scripts.suews import ci_tiers

pytestmark = [
    pytest.mark.tooling,
    pytest.mark.skipif(os.name == "nt", reason="pr-gate.sh runs on Linux only"),
    pytest.mark.contract("C-TOOLING"),
]

REPO_ROOT = Path(__file__).resolve().parents[2]

LINUX = ["ubuntu-latest", "manylinux", "x86_64"]
MACOS = ["macos-15", "macosx", "arm64"]
WINDOWS = ["windows-2025", "win", "AMD64"]

# The gate's name for each job, and the variable that holds the job's result.
EVERY_TIME = {
    "check_test_markers": "CHECK_MARKERS_RESULT",
    "check_physics_label": "PHYSICS_LABEL_RESULT",
    "schema_version_audit": "SCHEMA_AUDIT_RESULT",
    "data_interface_audit": "DATA_INTERFACE_AUDIT_RESULT",
}
FOR_THE_WHEEL = {
    "build_wheels": "BUILD_WHEELS_RESULT",
    "native": "NATIVE_RESULT",
    "physics": "PHYSICS_RESULT",
    "os_compat": "OS_COMPAT_RESULT",
    "abi3_smoke": "ABI3_SMOKE_RESULT",
    "core_guard": "CORE_GUARD_RESULT",
}
FOR_CODE = {
    "build_mcp": "BUILD_MCP_RESULT",
    "tooling": "TOOLING_RESULT",
    "unit": "UNIT_RESULT",
}
WATCHED_PATHS = (
    "rust_test",
    "rust_clippy",
    "encoding_audit",
    "workflow_security",
    "dependency_audit",
    "fortran_uninit",
    "rust_capi_observer",
)
JOBS = {
    **EVERY_TIME,
    **FOR_THE_WHEEL,
    **FOR_CODE,
    "lowest_direct_deps": "LOWEST_DIRECT_DEPS_RESULT",
    **{name: f"{name.upper()}_RESULT" for name in WATCHED_PATHS},
}

# The answers that say whether a job was needed, by job.
ANSWERS = {
    "lowest_direct_deps": "LOWEST_DIRECT_DEPS_REQUIRED",
    **{name: f"{name.upper()}_CHANGED" for name in WATCHED_PATHS},
}

# What the workflow passes for a green pull request that changed code and every
# watched path. Without the 0-ci:full-matrix label it builds on Linux only.
PULL_REQUEST = {
    "EVENT_NAME": "pull_request",
    "DETECT_CHANGES_RESULT": "success",
    "NEEDS_BUILD": "true",
    "PHYSICS_CHANGE": "false",
    "TEST_TIER": "physics-core",
    "BUILT_PLATFORMS": json.dumps([LINUX]),
    "OS_COMPAT_BUILDPLAT": "[]",
    "ABI3_SMOKE_PYTHON": '["cp315"]',
    **dict.fromkeys(ANSWERS.values(), "true"),
    **dict.fromkeys(JOBS.values(), "success"),
}
MERGE_QUEUE = {
    "EVENT_NAME": "merge_group",
    "TEST_TIER": "physics-full",
    "ABI3_SMOKE_PYTHON": "[]",
}
DOCS_ONLY = {"NEEDS_BUILD": "false", **dict.fromkeys(ANSWERS.values(), "false")}
# determine_matrix failed, so it said nothing about what to build and test.
NOT_PLANNED = {
    "TEST_TIER": "",
    "BUILT_PLATFORMS": "",
    "OS_COMPAT_BUILDPLAT": "",
    "ABI3_SMOKE_PYTHON": "[]",
}
# A physics or numerics label asks for the wheel even when no code changed.
LABEL_ONLY = {**DOCS_ONLY, "PHYSICS_CHANGE": "true", "TEST_TIER": "physics-full"}


def platforms(*built: list[str], os_compat: list[list[str]]) -> dict[str, str]:
    """Return the two platform lists of a run."""
    return {
        "BUILT_PLATFORMS": json.dumps(built),
        "OS_COMPAT_BUILDPLAT": json.dumps(os_compat),
    }


def gate(changes: dict[str, str], *, without: str = "") -> tuple[bool, set[str], str]:
    """Run the gate on the green pull request with ``changes`` applied.

    Returns whether the run may merge, what the gate refused (the first word of
    each line) and the whole output.
    """
    env = {"PATH": os.environ["PATH"], **PULL_REQUEST, **changes}
    env.pop(without, None)
    proc = subprocess.run(
        ["bash", str(REPO_ROOT / ".github/scripts/pr-gate.sh")],
        env=env,
        capture_output=True,
        text=True,
        check=False,
    )
    refused = {
        line.split()[1].rstrip(":")
        for line in proc.stdout.splitlines()
        if line.startswith("[X]") and "may not merge" not in line
    }
    return proc.returncode == 0, refused, proc.stdout + proc.stderr


def results(result: str, names: object = JOBS) -> dict[str, str]:
    """Return ``result`` for each of the jobs in ``names``."""
    return {JOBS[name]: result for name in names}


def workflow_job(name: str) -> dict[str, Any]:
    """Return a job of the build workflow."""
    workflow = yaml.safe_load(
        (REPO_ROOT / ".github/workflows/build-publish_to_pypi.yml").read_text(
            encoding="utf-8"
        )
    )
    return workflow["jobs"][name]


def gate_job() -> dict[str, Any]:
    """Return the job of the build workflow that runs the gate."""
    return workflow_job("pr-gate")


def workflow_step(command: str) -> dict[str, Any]:
    """Return the step of the gate job that runs ``command``."""
    (step,) = (s for s in gate_job()["steps"] if command in s.get("run", ""))
    return step


def test_the_workflow_passes_every_value_the_gate_reads() -> None:
    """A value that is not passed stops the gate, whatever the jobs did."""
    assert set(workflow_step("pr-gate.sh")["env"]) == set(PULL_REQUEST)
    assert not gate({}, without="BUILT_PLATFORMS")[0]


def test_the_workflow_passes_what_was_decided() -> None:
    """``needs-build`` says what runs and what the gate asks for."""
    answers = workflow_job("detect-changes")["outputs"]
    assert answers["needs-build"] == "${{ steps.decide.outputs.needs-build }}"

    step = workflow_step("pr-gate.sh")
    assert step.keys() == {"name", "env", "run"}
    assert step["run"] == "bash .github/scripts/pr-gate.sh"
    for variable, source in {
        "DETECT_CHANGES_RESULT": "detect-changes.result",
        "NEEDS_BUILD": "detect-changes.outputs.needs-build",
        "PHYSICS_CHANGE": "determine_matrix.outputs.physics_change || 'false'",
        "TEST_TIER": "determine_matrix.outputs.test_tier",
        "BUILT_PLATFORMS": "determine_matrix.outputs.buildplat",
        "OS_COMPAT_BUILDPLAT": "determine_matrix.outputs.os_compat_buildplat",
        "ABI3_SMOKE_PYTHON": "determine_matrix.outputs.abi3_smoke_python || '[]'",
        "ABI3_SMOKE_RESULT": "determine_matrix.outputs.abi3_smoke_buildplat != '[]'"
        " && needs.build_wheels.result || 'skipped'",
    }.items():
        assert step["env"][variable] == f"${{{{ needs.{source} }}}}"
    guard = workflow_step("Core-test guard required")["env"]
    assert guard == {name: step["env"][name] for name in guard}


def test_a_failed_job_does_not_skip_the_gate() -> None:
    """GitHub counts a required check that was skipped as passed."""
    condition = gate_job()["if"]
    assert condition.startswith("always() && (")
    events = re.findall(r"github\.event_name == '(\w+)'", condition)
    assert set(events) == {"pull_request", "merge_group"}


def test_the_gate_reads_each_job_under_its_own_name() -> None:
    """Of two swapped jobs the one that was not needed would hide the other."""
    job = gate_job()
    assert job["name"] == "PR build validation"  # the check that a merge waits for

    inside_the_wheel_job = {"native", "physics", "os_compat"}
    judged_elsewhere = {"abi3_smoke", "lowest_direct_deps"}
    passed = workflow_step("pr-gate.sh")["env"]
    for name in JOBS.keys() - judged_elsewhere:
        source = "build_wheels" if name in inside_the_wheel_job else name
        assert source in job["needs"]
        assert passed[JOBS[name]] == f"${{{{ needs.{source}.result }}}}"
    for name in WATCHED_PATHS:
        output = f"{name.replace('_', '-')}-changed"
        assert passed[ANSWERS[name]] == (
            f"${{{{ needs.detect-changes.outputs.{output} }}}}"
        )


@pytest.mark.parametrize(
    ("run", "needed"),
    [
        pytest.param({}, set(JOBS), id="pull-request"),
        pytest.param(
            platforms(LINUX, MACOS, WINDOWS, os_compat=[MACOS, WINDOWS]),
            set(JOBS),
            id="pull-request-on-every-platform",
        ),
        pytest.param(MERGE_QUEUE, set(JOBS) - {"abi3_smoke"}, id="merge-queue"),
        pytest.param(
            {**MERGE_QUEUE, **platforms(LINUX, WINDOWS, os_compat=[WINDOWS])},
            set(JOBS) - {"abi3_smoke"},
            id="merge-queue-with-windows",
        ),
        pytest.param(LABEL_ONLY, {*EVERY_TIME, *FOR_THE_WHEEL}, id="label-only"),
        pytest.param(DOCS_ONLY, set(EVERY_TIME), id="documentation-only"),
        pytest.param(
            {**DOCS_ONLY, **NOT_PLANNED}, set(EVERY_TIME), id="determine-matrix-failed"
        ),
        *(
            pytest.param({**DOCS_ONLY, answer: "true"}, {*EVERY_TIME, job}, id=job)
            for job, answer in ANSWERS.items()
        ),
    ],
)
def test_the_jobs_a_run_needs(run: dict[str, str], needed: set[str]) -> None:
    """It may merge once those succeeded, and each one that was skipped blocks."""
    may_merge, _, output = gate({
        **run,
        **results("skipped"),
        **results("success", needed),
    })
    assert may_merge, output

    may_merge, refused, output = gate({**run, **results("skipped")})
    assert not may_merge
    # Every core test has to have run once there is a wheel, not before.
    assert refused == needed - {"core_guard"}, output


@pytest.mark.parametrize("run", [{}, DOCS_ONLY], ids=["needed", "not-needed"])
@pytest.mark.parametrize("result", ["failure", "cancelled", ""])
def test_any_job_that_did_not_succeed_blocks(run: dict[str, str], result: str) -> None:
    """Only a skip is excused, and only for a job that was not needed."""
    assert gate({**run, **results(result)})[1] == set(JOBS)


def test_one_refusal_is_enough() -> None:
    """A run with one failure, a missing core-test guard or no plan is stopped."""
    assert not gate({"UNIT_RESULT": "failure"})[0]
    assert not gate({"CORE_GUARD_RESULT": "skipped"})[0]
    for result in ("failure", "cancelled", "skipped", ""):
        assert not gate({"DETECT_CHANGES_RESULT": result})[0], result


def test_an_unknown_answer_excuses_nothing() -> None:
    """Not knowing whether a job was needed blocks, even when it succeeded."""
    unknown = {"NEEDS_BUILD": "", **dict.fromkeys(ANSWERS.values(), "")}
    assert gate(unknown)[1] == {*FOR_CODE, *ANSWERS}
    skipped = results("skipped", {*FOR_CODE, *ANSWERS})
    assert gate({**unknown, **skipped})[1] == {*FOR_CODE, *ANSWERS}

    everything_ran = {"TEST_TIER": "physics-full"}
    assert gate({**everything_ran, "PHYSICS_CHANGE": ""})[1] == {"label"}
    assert gate({**everything_ran, "EVENT_NAME": "push"})[1] == {"event"}


@pytest.mark.parametrize(
    "lists",
    [
        pytest.param(platforms(LINUX, MACOS, WINDOWS, os_compat=[WINDOWS]), id="lost"),
        pytest.param(platforms(LINUX, os_compat=[WINDOWS]), id="never-built"),
        pytest.param(platforms(LINUX, WINDOWS, os_compat=[MACOS]), id="another"),
        pytest.param({"OS_COMPAT_BUILDPLAT": "lost"}, id="unreadable"),
    ],
)
def test_os_compat_covers_every_platform_built(lists: dict[str, str]) -> None:
    """It runs inside the wheel job, whose result hides a lost platform (#2728)."""
    assert gate(lists)[1] == {"os_compat"}


@pytest.mark.parametrize(
    ("run", "allowed"),
    [
        pytest.param({}, {"physics-core", "physics-full"}, id="pull-request"),
        pytest.param({"PHYSICS_CHANGE": "true"}, {"physics-full"}, id="labelled"),
        pytest.param(MERGE_QUEUE, {"physics-full"}, id="merge-queue"),
    ],
)
def test_the_tiers_that_may_merge(run: dict[str, str], allowed: set[str]) -> None:
    """A smaller tier never merges, whatever the core-test guard says."""
    tiers = (*ci_tiers.PHYSICS_TIERS, "")
    assert {t for t in tiers if gate({**run, "TEST_TIER": t})[0]} == allowed


@pytest.mark.parametrize(
    ("tier", "wheels", "guard", "passes"),
    [
        ("physics-core", "success", "success", True),
        ("physics-core", "success", "skipped", False),
        ("standard", "success", "skipped", False),
        ("physics-full", "success", "skipped", False),
        ("physics-core", "failure", "skipped", True),
        ("physics-core", "failure", "failure", False),
        ("", "skipped", "cancelled", False),
        ("", "skipped", "skipped", True),
    ],
)
def test_the_workflow_asks_for_the_core_test_guard_itself(
    tier: str, wheels: str, guard: str, passes: bool
) -> None:
    """A pull request runs the gate script of its base, which may be older."""
    step = workflow_step("Core-test guard required")
    values = {
        "TEST_TIER": tier,
        "BUILD_WHEELS_RESULT": wheels,
        "CORE_GUARD_RESULT": guard,
    }
    assert set(step["env"]) == set(values)
    proc = subprocess.run(
        ["bash", "-c", step["run"]],
        env={"PATH": os.environ["PATH"], **values},
        capture_output=True,
        check=False,
    )
    assert (proc.returncode == 0) == passes, proc.stdout


@pytest.mark.parametrize("os_compat", ["true", "false"])
def test_the_workflow_tells_the_core_test_guard_what_was_planned(
    tmp_path: Path, os_compat: str
) -> None:
    """A guard that heard of a smaller tier or of fewer lanes would pass."""
    job = workflow_job("core_guard")
    # It reads what these jobs uploaded.
    assert set(job["needs"]) == {"determine_matrix", "tooling", "unit", "build_wheels"}
    (step,) = (s for s in job["steps"] if "check_core_guard.py" in s.get("run", ""))
    assert step.keys() == {"name", "shell", "env", "run"}
    planned = {
        name: expression.replace("needs.determine_matrix.outputs.", "")
        for name, expression in step["env"].items()
    }
    assert planned == {
        "TEST_TIER": "${{ test_tier }}",
        "PHYSICS_PYTHON": "${{ fromJson(python)[0] }}",
        "SOURCE_PYTHON": "${{ fromJson(source_python || python)[0] }}",
        "ABI3_SMOKE_PYTHON": "${{ abi3_smoke_python || '[]' }}",
        "REQUIRE_OS_COMPAT": "${{ contains(os_compat_buildplat || buildplat,"
        " '\"ubuntu-latest\"') }}",
    }

    # Stands in for a guard that finds a test missing.
    python = tmp_path / "python"
    python.write_text('#!/bin/sh\necho "$@"\n[ "$1" = -m ]\n', encoding="utf-8")
    python.chmod(0o755)
    values = {
        "TEST_TIER": "physics-full",
        "PHYSICS_PYTHON": "cp312",
        "SOURCE_PYTHON": "cp313",
        "ABI3_SMOKE_PYTHON": '["cp315"]',
        "REQUIRE_OS_COMPAT": os_compat,
        "GITHUB_STEP_SUMMARY": "summary.md",
    }
    proc = subprocess.run(
        ["bash", "-e", "-o", "pipefail", "-c", step["run"]],
        env={"PATH": f"{tmp_path}:{os.environ['PATH']}", **values},
        capture_output=True,
        text=True,
        check=False,
    )
    assert proc.returncode == 1
    assert proc.stdout.splitlines()[-1] == (
        "scripts/suews/check_core_guard.py ci-metrics --tier physics-full"
        " --physics-python cp312 --source-python cp313"
        ' --abi3-smoke-python ["cp315"] --summary summary.md'
        + (" --require-os-compat" if os_compat == "true" else "")
    )
