"""The test jobs of one platform's wheel (``scripts/suews/ci_test_layout.py``)."""

from __future__ import annotations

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

from scripts.suews.check_os_compat_cells import (
    check as check_os_compat,
    main as check_os_compat_main,
    missing_os_compat_platforms,
)
from scripts.suews.ci_test_layout import WHEEL_JOB_PHYSICS_TIERS, main

pytestmark = [pytest.mark.tooling, pytest.mark.contract("C-TOOLING")]

REPO_ROOT = Path(__file__).resolve().parents[2]
WHEELS_WORKFLOW_PATH = REPO_ROOT / ".github/workflows/build-wheels-reusable.yml"
WINDOWS = ["windows-2025", "win", "AMD64"]
LINUX = ["ubuntu-latest", "manylinux", "x86_64"]


def cells(lane: str, tier: str, *pythons: str, shards: int = 1) -> list[dict[str, str]]:
    """Return the cells of ``lane`` for ``pythons``, each in ``shards`` parts."""
    parts = [f"{k}-of-{shards}" for k in range(1, shards + 1)] if shards > 1 else [""]
    return [
        {"python_version": python, "shard": part, "tier": tier, "lane": lane}
        for python in pythons
        for part in parts
    ]


@pytest.mark.parametrize(
    ("tier", "options", "native_shards", "physics_shards"),
    [
        # 50 s of physics are not worth jobs of their own; the native tests are.
        pytest.param("physics-core", ["--split-tests"], 2, [""], id="pull-request"),
        pytest.param(
            "physics-full",
            ["--split-tests"],
            2,
            ["1-of-3", "2-of-3", "3-of-3"],
            id="full-physics",
        ),
        pytest.param("all", [], 2, [""], id="nightly-does-not-split"),
        # A part of so small a tier could be empty, which pytest calls a failure.
        *(
            pytest.param(tier, ["--split-tests"], 1, [""], id=tier)
            for tier in ("smoke", "core", "cfg")
        ),
    ],
)
def test_the_jobs_of_a_tier(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    tier: str,
    options: list[str],
    native_shards: int,
    physics_shards: list[str],
) -> None:
    """The lanes keep the tier they are given, and only large ones are split."""
    output = tmp_path / "output"
    monkeypatch.setenv("GITHUB_OUTPUT", str(output))
    assert (
        main([
            *("--tier", tier, "--full-python", "cp312"),
            *("--native-shards", "2", "--physics-shards", "3"),
            *("--abi3-smoke-python", '["cp312", "cp314", "cp315", "cp315"]'),
            "--include-os-compat",
            *options,
        ])
        == 0
    )
    lines = output.read_text(encoding="utf-8").splitlines()
    layout = {
        name: json.loads(value)
        for name, value in (line.split("=", 1) for line in lines)
    }
    assert layout == {
        "native_cells": cells("native", tier, "cp312", shards=native_shards),
        "abi3_smoke_cells": cells("abi3_smoke", tier, "cp314", "cp315"),
        "os_compat_cells": cells("os_compat", tier, "cp312"),
        "physics_shards": physics_shards,
        "effective_split_tests": physics_shards != [""],
    }


def test_a_call_that_asks_for_little_gets_little(
    capsys: pytest.CaptureFixture[str],
) -> None:
    """The lanes that were not asked for are empty, and physics never has one job.

    A single physics job would upload its metrics under the name that the wheel
    job uses (#2284).
    """
    assert main(["--tier", "standard", "--full-python", "cp312", "--split-tests"]) == 0
    layout = dict(line.split("=", 1) for line in capsys.readouterr().out.splitlines())
    assert layout["abi3_smoke_cells"] == layout["os_compat_cells"] == "[]"
    assert json.loads(layout["physics_shards"]) == ["1-of-2", "2-of-2"]


@pytest.mark.parametrize(
    "arguments",
    [["--tier", "physics_core"], ["--tier", "all", "--abi3-smoke-python", "{}"]],
)
def test_an_unknown_tier_or_python_list_is_refused(arguments: list[str]) -> None:
    with pytest.raises(SystemExit) as stop:
        main(["--full-python", "cp312", *arguments])
    assert stop.value.code == 2


# ---- What the jobs of the platform's workflow take from elsewhere ----


@pytest.fixture(scope="module")
def wheels() -> dict[str, Any]:
    """Return the workflow that builds and tests one platform's wheel."""
    return yaml.safe_load(WHEELS_WORKFLOW_PATH.read_text(encoding="utf-8"))


@pytest.fixture(scope="module")
def build_action() -> dict[str, Any]:
    """Return the action that builds the wheel."""
    path = REPO_ROOT / ".github/actions/build-suews/action.yml"
    return yaml.safe_load(path.read_text(encoding="utf-8"))


def test_the_physics_tests_run_either_in_the_wheel_job_or_in_shards(
    wheels: dict[str, Any],
) -> None:
    """The wheel job skips them for exactly the tiers that the layout splits off."""
    (build,) = (
        step
        for step in wheels["jobs"]["build"]["steps"]
        if "skip_tests" in step.get("with", {})
    )
    for condition in (
        build["with"]["skip_tests"],
        wheels["jobs"]["fortran_probes"]["if"],
    ):
        assert "inputs.split_tests && " in condition
        assert "||" not in condition
        kept = re.findall(r"inputs\.test_tier != '([a-z-]+)'", condition)
        assert set(kept) == set(WHEEL_JOB_PHYSICS_TIERS)


def test_the_wheel_is_tested_in_the_image_it_was_built_in(
    wheels: dict[str, Any], build_action: dict[str, Any]
) -> None:
    """The physics shards start it themselves; every caller of the action builds in it."""
    assert (
        build_action["inputs"]["manylinux_x86_64_image"]["default"]
        == wheels["env"]["MANYLINUX_IMAGE"]
    )


def test_a_regenerated_reference_has_the_name_people_are_told(
    wheels: dict[str, Any], build_action: dict[str, Any]
) -> None:
    """The failing test names the artefact to download, in whichever job it ran."""
    told = "reference-regenerated-cp312-manylinux-x86_64"
    exact_test = REPO_ROOT / "test/physics/test_sample_output_exact.py"
    assert f"'{told}'" in exact_test.read_text(encoding="utf-8")

    values = {
        "inputs.artifact_prefix": "",
        "inputs.python": "cp312",
        "inputs.buildplat_name": "manylinux",
        "inputs.buildplat_arch": "x86_64",
        "matrix.python": "cp312",
        "matrix.buildplat[1]": "manylinux",
        "matrix.buildplat[2]": "x86_64",
    }
    for steps in (wheels["jobs"]["physics"]["steps"], build_action["runs"]["steps"]):
        (upload,) = (
            step
            for step in steps
            if "reference-regenerated/" in step.get("with", {}).get("path", "")
        )
        name = upload["with"]["name"]
        assert re.sub(r"\$\{\{ (\S+) \}\}", lambda m: values[m[1]], name) == told


# ---- A planned os_compat cell must reach the os_compat_tests job (#2728) ----


def test_os_compat_check_names_planned_platforms_without_a_cell() -> None:
    """A Windows plan is covered by an os_compat cell and by nothing else."""
    windows_cells = cells("os_compat", "physics-full", "cp312")
    plan = json.dumps([WINDOWS])

    assert missing_os_compat_platforms([WINDOWS], windows_cells) == []
    assert missing_os_compat_platforms([WINDOWS], []) == [WINDOWS]
    # A cell of another lane would run that lane's tests, not os_compat's.
    assert missing_os_compat_platforms(
        [WINDOWS], cells("native", "physics-full", "cp312")
    ) == [WINDOWS]

    assert check_os_compat("true", plan, json.dumps(windows_cells)) == []
    assert check_os_compat("true", plan, "[]") == ["win AMD64 (windows-2025)"]
    # An absent step output arrives as an empty string and covers nothing.
    assert check_os_compat("true", plan, "") == ["win AMD64 (windows-2025)"]
    # Every call that plans no os_compat cell (Linux, the checked nightly
    # build, ci-metrics-overhead) passes whatever its layout emitted.
    assert check_os_compat("false", json.dumps([LINUX]), "[]") == []


def test_os_compat_check_cli_fails_closed(capsys) -> None:
    """Exit 1 names the uncovered platform; input that cannot be judged exits 2."""
    plan = json.dumps([WINDOWS])
    args = ["--run-os-compat", "true", "--buildplat", plan, "--cells"]

    assert check_os_compat_main([*args, "[]"]) == 1
    out = capsys.readouterr().out
    assert out.startswith("::error::[X] ")
    assert "win AMD64 (windows-2025)" in out
    assert out.isascii()

    windows_cells = json.dumps(cells("os_compat", "physics-full", "cp312"))
    assert check_os_compat_main([*args, windows_cells]) == 0
    assert "[OK] os_compat: a cell is laid out for win AMD64" in capsys.readouterr().out

    linux_args = ["--buildplat", json.dumps([LINUX]), "--cells", "[]"]
    assert check_os_compat_main(["--run-os-compat", "false", *linux_args]) == 0
    assert "[OK] os_compat: not planned" in capsys.readouterr().out

    for bad in (
        ["--run-os-compat", "", *linux_args],
        ["--run-os-compat", "True", *linux_args],
        [*args, "{}"],
        [*args, "not json"],
        ["--run-os-compat", "true", "--buildplat", "[]", "--cells", "[]"],
    ):
        assert check_os_compat_main(bad) == 2, bad
        assert capsys.readouterr().out.startswith("::error::[X] ")


def _write_layout_stub(path: Path, *, os_compat_line: str | None) -> None:
    """Write a layout script that has lost the os_compat cell for every call."""
    lines = [
        'native_cells=[{"python_version":"cp312","shard":"","tier":"physics-full","lane":"native"}]',
        "abi3_smoke_cells=[]",
        'physics_shards=[""]',
        "effective_split_tests=false",
    ]
    if os_compat_line is not None:
        lines.append(os_compat_line)
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(
        "import os\n"
        "with open(os.environ['GITHUB_OUTPUT'], 'a', encoding='utf-8') as out:\n"
        f"    out.write({chr(10).join(lines)!r} + '\\n')\n",
        encoding="utf-8",
    )


@pytest.mark.skipif(
    sys.platform == "win32" or shutil.which("bash") is None,
    reason="the layout job's steps run under bash on Linux CI",
)
@pytest.mark.parametrize(
    "dropped_as",
    [
        pytest.param("os_compat_cells=[]", id="layout-emits-empty-list"),
        pytest.param(None, id="layout-emits-no-os-compat-output"),
    ],
)
def test_layout_job_fails_when_a_planned_os_compat_cell_is_dropped(
    tmp_path: Path, dropped_as: str | None
) -> None:
    """The layout job runs its real steps in order and fails, naming Windows, when the cell is lost.

    Without this check the os_compat_tests job is skipped, the reusable
    workflow succeeds, and the build gate reports os_compat as passed.
    """
    wheels = yaml.safe_load(WHEELS_WORKFLOW_PATH.read_text(encoding="utf-8"))
    layout_job = wheels["jobs"]["layout"]
    steps = layout_job["steps"]
    layout_index = next(i for i, s in enumerate(steps) if s.get("id") == "layout")
    checks = [
        (i, s)
        for i, s in enumerate(steps)
        if "scripts/suews/check_os_compat_cells.py" in s.get("run", "")
    ]
    assert len(checks) == 1, (
        "the layout job must check its os_compat cells against run_os_compat (#2728)"
    )
    check_index, check_step = checks[0]
    assert check_index > layout_index
    assert "if" not in check_step
    assert "scripts/suews" in steps[0]["with"]["sparse-checkout"]

    # The check reads the value os_compat_tests reads: the job output, which is
    # the layout step's output with '[]' when the step emitted none.
    cells_expr = layout_job["outputs"]["os_compat_cells"]
    assert cells_expr == "${{ steps.layout.outputs.os_compat_cells || '[]' }}"
    assert check_step["env"] == {
        "RUN_OS_COMPAT": "${{ inputs.run_os_compat }}",
        "BUILDPLAT_JSON": "${{ inputs.buildplat_json }}",
        "OS_COMPAT_CELLS": cells_expr,
    }
    assert wheels["jobs"]["os_compat_tests"]["if"] == (
        "inputs.run_os_compat && needs.layout.outputs.os_compat_cells != '[]'"
    )

    def run_layout_job(workdir: Path, plan: list, run_os_compat: str, run_name: str):
        # GITHUB_OUTPUT goes under this case's tmp_path, never under workdir:
        # the real-layout runs share REPO_ROOT as their working directory, and
        # the tooling lane runs these cases on parallel workers.
        gh_out = tmp_path / f"{run_name}_github_output.txt"
        gh_out.write_text("", encoding="utf-8")
        # The Windows merge_group call: smoke physics in the wheel job, the
        # ready tier for the wheel-backed lanes.
        layout = subprocess.run(
            ["bash", "-euo", "pipefail", "-c", steps[layout_index]["run"]],
            cwd=workdir,
            env={
                **os.environ,
                "GITHUB_OUTPUT": str(gh_out),
                "TIER": "smoke",
                "LANE_TIER": "physics-full",
                "FULL_PYTHON": "cp312",
                "SPLIT_TESTS": "false",
                "PHYSICS_SHARDS": "2",
                "NATIVE_SHARDS": "1",
                "ABI3_SMOKE_PYTHON": "[]",
                "RUN_OS_COMPAT": run_os_compat,
            },
            capture_output=True,
            text=True,
            check=False,
        )
        assert layout.returncode == 0, layout.stdout + layout.stderr
        outputs = dict(
            line.split("=", 1)
            for line in gh_out.read_text(encoding="utf-8").splitlines()
            if "=" in line
        )
        return subprocess.run(
            ["bash", "-euo", "pipefail", "-c", check_step["run"]],
            cwd=workdir,
            env={
                **os.environ,
                "RUN_OS_COMPAT": run_os_compat,
                "BUILDPLAT_JSON": json.dumps(plan),
                "OS_COMPAT_CELLS": outputs.get("os_compat_cells") or "[]",
            },
            capture_output=True,
            text=True,
            check=False,
        )

    # The real layout gives the planned Windows call its cell, and a Linux
    # call, which plans none, passes with none.
    real = run_layout_job(REPO_ROOT, [WINDOWS], "true", "real")
    assert real.returncode == 0, real.stdout + real.stderr
    linux = run_layout_job(REPO_ROOT, [LINUX], "false", "linux")
    assert linux.returncode == 0, linux.stdout + linux.stderr

    # A layout that loses the cell is caught by the job that emitted it.
    broken = tmp_path / "broken"
    _write_layout_stub(
        broken / "scripts/suews/ci_test_layout.py", os_compat_line=dropped_as
    )
    shutil.copy(
        REPO_ROOT / "scripts/suews/check_os_compat_cells.py",
        broken / "scripts/suews/check_os_compat_cells.py",
    )
    dropped = run_layout_job(broken, [WINDOWS], "true", "dropped")
    assert dropped.returncode == 1, dropped.stdout + dropped.stderr
    assert "win AMD64 (windows-2025)" in dropped.stdout
    assert "no os_compat cell" in dropped.stdout
