"""Contract tests for the per-platform test layout (scripts/suews/ci_test_layout.py)."""

from __future__ import annotations

import json
import os
from pathlib import Path
import shutil
import subprocess
import sys

import pytest
import yaml

from scripts.suews.check_os_compat_cells import (
    check as check_os_compat,
    main as check_os_compat_main,
    missing_os_compat_platforms,
)
from scripts.suews.ci_test_layout import (
    SCHEMA_V2_UNSHARDED_TIERS,
    UNSHARDED_TIERS,
    abi3_smoke_cells,
    api_cells,
    effective_split_tests,
    main,
    native_cells,
    os_compat_cells,
    physics_shards,
)

pytestmark = [pytest.mark.tooling, pytest.mark.contract("C-TOOLING")]

REPO_ROOT = Path(__file__).resolve().parents[2]
WHEELS_WORKFLOW_PATH = REPO_ROOT / ".github/workflows/build-wheels-reusable.yml"
WINDOWS = ["windows-2025", "win", "AMD64"]
LINUX = ["ubuntu-latest", "manylinux", "x86_64"]


@pytest.fixture(autouse=True)
def _isolate_axis_schema_env(monkeypatch: pytest.MonkeyPatch) -> None:
    """Keep tests isolated from an ambient GATE_AXIS_SCHEMA=2 CI environment."""
    monkeypatch.delenv("GATE_AXIS_SCHEMA", raising=False)


def test_ready_linux_pull_request_layout() -> None:
    """cp312 in four shards at the full tier, cp315 whole at core-bookend."""
    cells = api_cells(["cp312", "cp315"], "standard", "cp312", 4, True, "cp312")
    assert cells == [
        *(
            {"python_version": "cp312", "shard": f"{k}-of-4", "tier": "standard"}
            for k in range(1, 5)
        ),
        {"python_version": "cp315", "shard": "", "tier": "core-bookend"},
    ]
    assert physics_shards(True, "standard", 2) == ["1-of-2", "2-of-2"]
    assert physics_shards(True, "physics-full", 3) == ["1-of-3", "2-of-3", "3-of-3"]


def test_merge_queue_and_nightly_layouts() -> None:
    queue = api_cells(["cp312"], "standard", "cp312", 4, False, "cp312")
    assert [c["shard"] for c in queue] == ["1-of-4", "2-of-4", "3-of-4", "4-of-4"]
    assert {c["tier"] for c in queue} == {"standard"}
    nightly = api_cells(
        ["cp312", "cp313", "cp314", "cp315"], "all", "", 2, False, "cp312"
    )
    assert nightly == [
        {"python_version": p, "shard": "", "tier": "all"}
        for p in ("cp312", "cp313", "cp314", "cp315")
    ]
    assert physics_shards(False, "all", 2) == [""]


@pytest.mark.parametrize("tier", ["smoke", "core", "cfg"])
def test_draft_tiers_are_never_sharded(tier: str) -> None:
    """An empty shard would exit pytest with code 5 and must stay inside the wheel job (#2284)."""
    for shard_python in ("cp312", "all"):
        cells = api_cells(["cp312", "cp315"], tier, shard_python, 4, False, "cp312")
        assert all(not c["shard"] for c in cells)
    assert physics_shards(True, tier, 2) == [""]
    assert effective_split_tests(True, tier) is False


def test_effective_split_tests_and_cli_output(tmp_path, monkeypatch, capsys) -> None:
    assert effective_split_tests(True, "standard") is True
    assert effective_split_tests(True, "physics-full") is True
    assert effective_split_tests(False, "standard") is False

    output = tmp_path / "smoke_out"
    monkeypatch.setenv("GITHUB_OUTPUT", str(output))
    assert (
        main([
            "--api-python",
            '["cp312"]',
            "--tier",
            "smoke",
            "--split-tests",
            "--physics-shards",
            "2",
        ])
        == 0
    )
    lines = dict(
        line.split("=", 1) for line in output.read_text(encoding="utf-8").splitlines()
    )
    assert lines["effective_split_tests"] == "false"
    assert json.loads(lines["physics_shards"]) == [""]


def test_split_layout_has_at_least_two_physics_shards() -> None:
    """One unsharded physics job would reuse the wheel job's metrics artefact name."""
    assert physics_shards(True, "standard", 1) == ["1-of-2", "2-of-2"]


def test_windows_full_matrix_layout_shards_all_cells() -> None:
    """Windows pull-request full-matrix layout splits both cp312 and cp315 into two shards (#2240)."""
    cells = api_cells(["cp312", "cp315"], "standard", "all", 2, False, "cp312")
    assert [(c["python_version"], c["shard"]) for c in cells] == [
        ("cp312", "1-of-2"),
        ("cp312", "2-of-2"),
        ("cp315", "1-of-2"),
        ("cp315", "2-of-2"),
    ]
    single = api_cells(["cp312", "cp315"], "standard", "cp312", 2, False, "cp312")
    assert [(c["python_version"], c["shard"]) for c in single] == [
        ("cp312", "1-of-2"),
        ("cp312", "2-of-2"),
        ("cp315", ""),
    ]


def test_cli_writes_github_outputs(tmp_path, monkeypatch, capsys) -> None:
    output = tmp_path / "out"
    monkeypatch.setenv("GITHUB_OUTPUT", str(output))
    assert (
        main([
            "--api-python",
            '["cp312","cp315"]',
            "--tier",
            "standard",
            "--shard-python",
            "cp312",
            "--shard-count",
            "4",
            "--bookend-core",
            "--split-tests",
            "--physics-shards",
            "2",
        ])
        == 0
    )
    lines = dict(
        line.split("=", 1) for line in output.read_text(encoding="utf-8").splitlines()
    )
    assert len(json.loads(lines["api_cells"])) == 5
    assert json.loads(lines["physics_shards"]) == ["1-of-2", "2-of-2"]
    assert lines["effective_split_tests"] == "true"


def test_schema2_python_pr_layout_keeps_physics_core_unsharded_and_shards_native() -> (
    None
):
    """In schema 2, physics-core stays in the wheel job while native shards normally."""
    assert UNSHARDED_TIERS == ("smoke", "core", "cfg")
    assert SCHEMA_V2_UNSHARDED_TIERS == ("smoke", "core", "cfg", "physics-core")
    assert effective_split_tests(True, "physics-core", schema=2) is False
    assert physics_shards(True, "physics-core", 2, schema=2) == [""]
    assert native_cells("cp312", "physics-core", shard_count=2) == [
        {
            "python_version": "cp312",
            "shard": "1-of-2",
            "tier": "physics-core",
            "lane": "native",
        },
        {
            "python_version": "cp312",
            "shard": "2-of-2",
            "tier": "physics-core",
            "lane": "native",
        },
    ]
    assert abi3_smoke_cells(["cp312", "cp315"], "physics-core", "cp312") == [
        {
            "python_version": "cp315",
            "shard": "",
            "tier": "physics-core",
            "lane": "abi3_smoke",
        },
    ]
    assert os_compat_cells("cp312", "physics-core", include=True) == [
        {
            "python_version": "cp312",
            "shard": "",
            "tier": "physics-core",
            "lane": "os_compat",
        },
    ]
    assert os_compat_cells("cp312", "physics-core", include=False) == []


def test_schema2_full_physics_merge_queue_nightly_and_draft_layouts() -> None:
    """Schema 2 splits full physics, drops abi3_smoke on merge queue, and keeps drafts unsharded."""
    assert effective_split_tests(True, "standard", schema=2) is True
    assert physics_shards(True, "standard", 2, schema=2) == ["1-of-2", "2-of-2"]
    assert physics_shards(True, "physics-full", 3, schema=2) == [
        "1-of-3",
        "2-of-3",
        "3-of-3",
    ]
    assert abi3_smoke_cells(["cp312"], "standard", "cp312") == []
    assert abi3_smoke_cells(
        ["cp312", "cp313", "cp314", "cp315", "cp315"], "all", "cp312"
    ) == [
        {"python_version": p, "shard": "", "tier": "all", "lane": "abi3_smoke"}
        for p in ("cp313", "cp314", "cp315")
    ]
    for draft_tier in ("smoke", "core", "cfg"):
        assert native_cells("cp312", draft_tier, shard_count=4) == [
            {
                "python_version": "cp312",
                "shard": "",
                "tier": draft_tier,
                "lane": "native",
            }
        ]
        assert effective_split_tests(True, draft_tier, schema=2) is False
        assert physics_shards(True, draft_tier, 2, schema=2) == [""]


def test_schema2_cli_outputs_via_flag_and_env(tmp_path, monkeypatch) -> None:
    """CLI supports --schema 2 and GATE_AXIS_SCHEMA=2 without altering schema 1 defaults."""
    out_flag = tmp_path / "schema2_flag"
    monkeypatch.setenv("GITHUB_OUTPUT", str(out_flag))
    monkeypatch.delenv("GATE_AXIS_SCHEMA", raising=False)
    assert (
        main([
            "--schema",
            "2",
            "--tier",
            "physics-core",
            "--api-python",
            '["cp312","cp315"]',
            "--full-python",
            "cp312",
            "--native-shards",
            "2",
            "--include-os-compat",
            "--split-tests",
            "--physics-shards",
            "2",
        ])
        == 0
    )
    lines = dict(
        line.split("=", 1) for line in out_flag.read_text(encoding="utf-8").splitlines()
    )
    assert json.loads(lines["api_cells"]) == []
    assert len(json.loads(lines["native_cells"])) == 2
    assert json.loads(lines["abi3_smoke_cells"]) == [
        {
            "python_version": "cp315",
            "shard": "",
            "tier": "physics-core",
            "lane": "abi3_smoke",
        }
    ]
    assert json.loads(lines["os_compat_cells"]) == [
        {
            "python_version": "cp312",
            "shard": "",
            "tier": "physics-core",
            "lane": "os_compat",
        }
    ]
    assert json.loads(lines["physics_shards"]) == [""]
    assert lines["effective_split_tests"] == "false"

    out_env = tmp_path / "schema2_env"
    monkeypatch.setenv("GITHUB_OUTPUT", str(out_env))
    monkeypatch.setenv("GATE_AXIS_SCHEMA", "2")
    assert (
        main([
            "--tier",
            "standard",
            "--abi3-smoke-python",
            '["cp313","cp315"]',
            "--split-tests",
            "--physics-shards",
            "2",
        ])
        == 0
    )
    env_lines = dict(
        line.split("=", 1) for line in out_env.read_text(encoding="utf-8").splitlines()
    )
    assert [c["python_version"] for c in json.loads(env_lines["abi3_smoke_cells"])] == [
        "cp313",
        "cp315",
    ]
    assert json.loads(env_lines["os_compat_cells"]) == []
    assert json.loads(env_lines["physics_shards"]) == ["1-of-2", "2-of-2"]
    assert env_lines["effective_split_tests"] == "true"


def test_schema_validation_and_cross_schema_cli_flags_fail_closed(
    monkeypatch, capsys
) -> None:
    """Invalid schemas, mismatched flags, and unknown schema 2 tiers fail closed."""
    monkeypatch.delenv("GATE_AXIS_SCHEMA", raising=False)
    with pytest.raises(ValueError, match="unsupported axis schema"):
        effective_split_tests(True, "standard", schema=True)  # type: ignore[arg-type]
    with pytest.raises(ValueError, match="unknown schema 2 tier"):
        effective_split_tests(True, "physics_core", schema=2)

    assert main(["--tier", "standard"]) == 2
    assert (
        main(["--api-python", '["cp312"]', "--tier", "standard", "--include-os-compat"])
        == 2
    )
    assert main(["--schema", "2", "--tier", "standard", "--bookend-core"]) == 2
    assert main(["--schema", "2", "--tier", "physics_core"]) == 2
    assert (
        main(["--schema", "2", "--tier", "standard", "--abi3-smoke-python", "{}"]) == 2
    )

    monkeypatch.setenv("GATE_AXIS_SCHEMA", "3")
    assert main(["--api-python", '["cp312"]', "--tier", "standard"]) == 2

    # Explicit --schema 1 overrides ambient GATE_AXIS_SCHEMA=2.
    monkeypatch.setenv("GATE_AXIS_SCHEMA", "2")
    assert (
        main([
            "--schema",
            "1",
            "--api-python",
            '["cp312","cp315"]',
            "--tier",
            "standard",
            "--bookend-core",
        ])
        == 0
    )


# ---- A planned os_compat cell must reach the os_compat_tests job (#2728) ----


def test_os_compat_check_names_planned_platforms_without_a_cell() -> None:
    """A Windows plan is covered by an os_compat cell and by nothing else."""
    windows_cells = os_compat_cells("cp312", "physics-full")
    plan = json.dumps([WINDOWS])

    assert missing_os_compat_platforms([WINDOWS], windows_cells) == []
    assert missing_os_compat_platforms([WINDOWS], []) == [WINDOWS]
    # A cell of another lane would run that lane's tests, not os_compat's.
    assert missing_os_compat_platforms(
        [WINDOWS], native_cells("cp312", "physics-full")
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

    windows_cells = json.dumps(os_compat_cells("cp312", "physics-full"))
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
        "api_cells=[]",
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
