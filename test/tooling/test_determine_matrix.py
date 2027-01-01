"""What each run builds and tests (``.github/scripts/determine-matrix.sh``)."""

from __future__ import annotations

import json
import os
from pathlib import Path
import subprocess
from typing import Any

import pytest
import yaml

from scripts.suews import ci_tiers

pytestmark = [
    pytest.mark.tooling,
    pytest.mark.skipif(
        os.name == "nt", reason="determine-matrix.sh runs on Linux only"
    ),
    pytest.mark.contract("C-TOOLING"),
]

REPO_ROOT = Path(__file__).resolve().parents[2]

LINUX = ["ubuntu-latest", "manylinux", "x86_64"]
MACOS_ARM = ["macos-15", "macosx", "arm64"]
WINDOWS = ["windows-2025", "win", "AMD64"]
EVERY_PLATFORM = [LINUX, MACOS_ARM, WINDOWS]

NEWEST = ["cp315"]
EVERY_LATER = ["cp313", "cp314", "cp315"]

MERGE_QUEUE = {"EVENT_NAME": "merge_group"}
DISPATCH = {"EVENT_NAME": "workflow_dispatch", "INPUT_TEST_TIER": "standard"}
CUSTOM = {**DISPATCH, "INPUT_MATRIX_CONFIG": "custom"}


@pytest.fixture(scope="module")
def job() -> dict[str, Any]:
    """Return the workflow job that runs the script."""
    workflow = yaml.safe_load(
        (REPO_ROOT / ".github/workflows/build-publish_to_pypi.yml").read_text(
            encoding="utf-8"
        )
    )
    return workflow["jobs"]["determine_matrix"]


def matrix_step(job: dict[str, Any]) -> dict[str, Any]:
    """Return the step that runs the script."""
    (step,) = (s for s in job["steps"] if "determine-matrix.sh" in s.get("run", ""))
    return step


@pytest.fixture
def run(job: dict[str, Any], tmp_path: Path) -> Any:
    """Run the script as the job does, for a pull request that changed only tests.

    The returned function takes what is different in this run, and gives back the
    exit code, the outputs and the log.
    """
    step = matrix_step(job)
    pyproject = tmp_path / "pyproject.toml"
    output = tmp_path / "output"

    def run_script(
        changes: dict[str, str], requires_python: str = ">=3.12"
    ) -> tuple[int, dict[str, Any], str]:
        # GitHub passes "" for an input that this kind of run does not have.
        env = {**dict.fromkeys(step["env"], ""), "EVENT_NAME": "pull_request"}
        assert changes.keys() <= env.keys(), "the workflow does not pass this value"
        pyproject.write_text(
            f'[project]\nrequires-python = "{requires_python}"\n', encoding="utf-8"
        )
        output.write_text("", encoding="utf-8")
        proc = subprocess.run(
            ["bash", str(REPO_ROOT / ".github/scripts/determine-matrix.sh")],
            env={
                "PATH": os.environ["PATH"],
                **env,
                "PR_PYPROJECT": str(pyproject),
                "GITHUB_OUTPUT": str(output),
                **changes,
            },
            capture_output=True,
            text=True,
            check=False,
        )
        lines = output.read_text(encoding="utf-8").splitlines()
        outputs = {
            name: json.loads(value) if value.startswith("[") else value
            for name, value in (line.split("=", 1) for line in lines)
        }
        return proc.returncode, outputs, proc.stdout + proc.stderr

    return run_script


def plan(
    built: list[list[str]],
    tier: str,
    full_physics_because: str,
    later: list[str],
    *,
    floor: str = "cp312",
) -> dict[str, Any]:
    """Return every output of a run.

    ``later`` are the Pythons other than the wheel's own on which the installed
    wheel is tried, on all platforms that were built.
    """
    return {
        "buildplat": built,
        "native_buildplat": built,
        "os_compat_buildplat": [platform for platform in built if platform != LINUX],
        "abi3_smoke_buildplat": built if later else [],
        "abi3_smoke_python": later,
        "source_lanes": ["tooling", "unit"],
        "python": [floor],
        "source_python": [floor],
        "native_python": [floor],
        "bookend_python": [floor, "cp315"] if floor != "cp315" else ["cp315"],
        "test_tier": tier,
        "physics_full_trigger": full_physics_because,
    }


@pytest.mark.parametrize(
    ("changes", "expected"),
    [
        # Pull requests: Linux only, and the full physics suite when the compiled
        # code may have changed or a label says that results do.
        pytest.param(
            {}, plan([LINUX], "physics-core", "none", NEWEST), id="pr-other-paths"
        ),
        pytest.param(
            {"PYTHON_CHANGED": "true", "UTIL_CHANGED": "true", "CI_CHANGED": "true"},
            plan([LINUX], "physics-core", "none", NEWEST),
            id="pr-python",
        ),
        *(
            pytest.param(
                {flag: "true"},
                plan([LINUX], "physics-full", "compiled_or_build_change", NEWEST),
                id=f"pr-{flag.removesuffix('_CHANGED').lower()}",
            )
            for flag in ("FORTRAN_CHANGED", "RUST_CHANGED", "BUILD_CHANGED")
        ),
        pytest.param(
            {"PHYSICS_CHANGE": "true"},
            plan([LINUX], "physics-full", "classification_label", NEWEST),
            id="pr-label",
        ),
        pytest.param(
            {"FULL_MATRIX": "true"},
            plan(EVERY_PLATFORM, "physics-core", "none", NEWEST),
            id="pr-every-platform",
        ),
        # The merge queue: full physics always, Windows when the wheel may differ,
        # and no other Python, because the pull request has tried it.
        pytest.param(
            MERGE_QUEUE,
            plan([LINUX], "physics-full", "merge_group", []),
            id="queue-other-paths",
        ),
        *(
            pytest.param(
                {**MERGE_QUEUE, flag: "true"},
                plan([LINUX, WINDOWS], "physics-full", "merge_group", []),
                id=f"queue-{flag.removesuffix('_CHANGED').lower()}",
            )
            for flag in (
                "FORTRAN_CHANGED",
                "RUST_CHANGED",
                "BUILD_CHANGED",
                "PYTHON_CHANGED",
                "UTIL_CHANGED",
                "CI_CHANGED",
            )
        ),
        pytest.param(
            {**MERGE_QUEUE, "PHYSICS_CHANGE": "true"},
            plan([LINUX, WINDOWS], "physics-full", "classification_label", []),
            id="queue-label",
        ),
        # The nightly and a release: everything.
        pytest.param(
            {"EVENT_NAME": "schedule"},
            plan(EVERY_PLATFORM, "all", "schedule", EVERY_LATER),
            id="nightly",
        ),
        pytest.param(
            {"EVENT_NAME": "push"},
            plan(EVERY_PLATFORM, "all", "tag_release", EVERY_LATER),
            id="release-tag",
        ),
        # A manual run: what was asked for.
        pytest.param(
            {**DISPATCH, "INPUT_MATRIX_CONFIG": "full"},
            plan(EVERY_PLATFORM, "standard", "none", EVERY_LATER),
            id="manual-full",
        ),
        pytest.param(
            {**DISPATCH, "INPUT_MATRIX_CONFIG": "pr"},
            plan(EVERY_PLATFORM, "standard", "none", NEWEST),
            id="manual-pr",
        ),
        pytest.param(
            {**DISPATCH, "INPUT_MATRIX_CONFIG": "minimal"},
            plan([LINUX], "standard", "none", NEWEST),
            id="manual-minimal",
        ),
        *(
            pytest.param(
                {**CUSTOM, f"INPUT_PLAT_{name}": "true", "INPUT_PY312": "true"},
                plan([platform], "standard", "none", []),
                id=f"manual-custom-{name.lower()}",
            )
            for name, platform in (
                ("LINUX", LINUX),
                ("MACOS_ARM", MACOS_ARM),
                ("WINDOWS", WINDOWS),
            )
        ),
        pytest.param(
            {
                **CUSTOM,
                "INPUT_PLAT_LINUX": "true",
                "INPUT_PLAT_WINDOWS": "true",
                "INPUT_PY313": "true",
                "INPUT_PY314": "true",
                "INPUT_PY315": "true",
                "INPUT_LOWEST_DIRECT_DEPS": "true",
            },
            plan([LINUX, WINDOWS], "standard", "none", EVERY_LATER),
            id="manual-custom-pythons",
        ),
    ],
)
def test_what_a_run_builds_and_tests(
    run: Any, changes: dict[str, str], expected: dict[str, Any]
) -> None:
    status, outputs, log = run(changes)

    assert status == 0, log
    assert outputs == expected


@pytest.mark.parametrize(
    "changes",
    [
        {},
        {"PYTHON_CHANGED": "true"},
        {"FORTRAN_CHANGED": "true"},
        {"PHYSICS_CHANGE": "true"},
        {"FULL_MATRIX": "true"},
    ],
    ids=lambda changes: "-".join(changes).lower() or "other-paths",
)
def test_a_draft_is_given_the_tests_of_a_ready_pull_request(
    run: Any, changes: dict[str, str]
) -> None:
    """Leaving draft starts no run, so nothing would make up for a smaller one."""
    _, draft, _ = run({**changes, "IS_DRAFT": "true"})
    status, ready, log = run({**changes, "IS_DRAFT": "false"})

    assert status == 0, log
    assert draft == ready


@pytest.mark.parametrize("tier", ci_tiers.PHYSICS_TIERS)
def test_a_manual_run_keeps_the_tier_it_was_given(run: Any, tier: str) -> None:
    changes = {**DISPATCH, "INPUT_MATRIX_CONFIG": "minimal", "INPUT_TEST_TIER": tier}
    _, outputs, _ = run(changes)

    assert outputs["test_tier"] == tier
    # The label has to agree with the marker expression the tier stands for.
    runs_slow = ci_tiers.matches(
        ci_tiers.tier_expression("physics", tier), ("physics", "slow")
    )
    assert outputs["physics_full_trigger"] == (
        "workflow_dispatch" if runs_slow else "none"
    )


@pytest.mark.parametrize(
    ("changes", "message"),
    [
        ({**DISPATCH, "INPUT_TEST_TIER": "physics_core"}, "invalid INPUT_TEST_TIER"),
        ({**DISPATCH, "INPUT_MATRIX_CONFIG": "all"}, "invalid INPUT_MATRIX_CONFIG"),
        ({**CUSTOM, "INPUT_PY312": "true"}, "at least one platform"),
        ({**CUSTOM, "INPUT_PLAT_LINUX": "true"}, "at least one Python version"),
        (
            {
                **CUSTOM,
                "INPUT_PLAT_WINDOWS": "true",
                "INPUT_PY312": "true",
                "INPUT_LOWEST_DIRECT_DEPS": "true",
            },
            "requires plat_linux=true",
        ),
    ],
)
def test_a_manual_run_that_makes_no_sense_is_refused(
    run: Any, changes: dict[str, str], message: str
) -> None:
    status, _, log = run(changes)

    assert status == 1
    assert message in log


def test_the_wheel_is_built_on_the_oldest_supported_python(run: Any) -> None:
    """``requires-python`` moves the floor, and at the newest Python no other is left."""
    _, outputs, _ = run({}, requires_python=">=3.14")
    assert outputs == plan([LINUX], "physics-core", "none", NEWEST, floor="cp314")

    _, outputs, _ = run({}, requires_python=">=3.15")
    assert outputs == plan([LINUX], "physics-core", "none", [], floor="cp315")


def test_the_job_passes_each_answer_under_its_own_name(job: dict[str, Any]) -> None:
    """A value taken from another output or input would plan another run."""
    env = {
        name: value.removeprefix("${{ ").removesuffix(" }}")
        for name, value in matrix_step(job)["env"].items()
    }
    (data_only,) = (
        s["with"]["path"]
        for s in job["steps"]
        if s.get("with", {}).get("sparse-checkout") == "pyproject.toml"
    )
    assert env == {
        "EVENT_NAME": "github.event_name",
        "PHYSICS_CHANGE": "steps.physics-label.outputs.found || 'false'",
        "FULL_MATRIX": "steps.full-matrix-label.outputs.found || 'false'",
        "IS_DRAFT": "github.event.pull_request.draft",
        "PR_PYPROJECT": f"{data_only}/pyproject.toml",
        **{
            name: f"needs.detect-changes.outputs.{name.lower().replace('_', '-')}"
            " || 'false'"
            for name in env
            if name.endswith("_CHANGED")
        },
        **{
            name: f"inputs.{name.removeprefix('INPUT_').lower()}"
            for name in env
            if name.startswith("INPUT_")
        },
    }


def test_the_job_passes_on_everything_the_script_says(
    job: dict[str, Any], run: Any
) -> None:
    """An output that is not passed on reads as empty in every job that needs it."""
    _, outputs, _ = run({})
    passed_on = {
        name for name, value in job["outputs"].items() if "steps.set-matrix." in value
    }
    assert passed_on == outputs.keys()
    for name in passed_on:
        assert job["outputs"][name] == f"${{{{ steps.set-matrix.outputs.{name} }}}}"
