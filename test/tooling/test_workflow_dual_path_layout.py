"""Contract tests for Wave 3 test-layout paths across GitHub Actions workflows.

Verifies that every workflow, composite action, and path filter under
``.github/`` targets the Wave 3 axis-bijection layout
(``test/{tooling,unit,native,physics,e2e}/``) directly, fails closed when
required Wave 3 witness files or directories are missing, and contains no
leftover legacy ``test/{core,data_model,io_tests,cmd,docs,mcp,umep,knowledge}/``
references.
"""

from __future__ import annotations

from fnmatch import fnmatchcase
import json
import os
from pathlib import Path, PurePosixPath
import re
import shlex
import shutil
import stat
import subprocess
import sys

import pytest
import yaml

pytestmark = [pytest.mark.tooling, pytest.mark.contract("C-TOOLING")]

REPO_ROOT = Path(__file__).resolve().parents[2]
ACTION_PATH = REPO_ROOT / ".github/actions/build-suews/action.yml"
WHEELS_WORKFLOW_PATH = REPO_ROOT / ".github/workflows/build-wheels-reusable.yml"
WHEEL_LANE_WORKFLOW_PATH = REPO_ROOT / ".github/workflows/test-wheel-lane-reusable.yml"
OPTIONAL_EXTRAS_WORKFLOW_PATH = (
    REPO_ROOT / ".github/workflows/optional-extras-tests.yml"
)
PATH_FILTERS_PATH = REPO_ROOT / ".github/path-filters.yml"
MAIN_WORKFLOW_PATH = REPO_ROOT / ".github/workflows/build-publish_to_pypi.yml"

_BASH_SKIP = pytest.mark.skipif(
    sys.platform == "win32" or shutil.which("bash") is None,
    reason="Workflow shell steps execute under bash on Linux/macOS CI",
)

_WAVE3_LOWEST_DIRS = (
    "test/tooling",
    "test/unit",
    "test/native",
    "test/e2e",
    "test/physics",
)

_WAVE3_WITNESS_FILES = (
    "test/e2e/test_tool_readiness.py",
    "test/e2e/test_tool_schema_search.py",
    "test/e2e/test_canonical_questions_cli.py",
    "test/e2e/test_tool_validate_cli.py",
    "test/e2e/test_real_cli_smoke.py",
    "test/e2e/test_boundary_paths_cli.py",
    "test/e2e/test_protocol_handshake.py",
    "test/native/test_cli_validation.py",
)

_LEGACY_ANY_RE = re.compile(
    r"\btest/(?:core|data_model|io_tests|cmd|docs|mcp|umep|knowledge)(?:/[^\s'\"`)]*)?"
)


def _touch(path: Path, content: str = "") -> Path:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(content, encoding="utf-8")
    return path


def _make_recording_python(path: Path, log_path: Path) -> Path:
    """Create an executable stub script that records every invocation's argv."""
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(
        f"#!/usr/bin/env bash\nprintf '%s\\n' \"$*\" >> {shlex.quote(str(log_path))}\n",
        encoding="utf-8",
    )
    path.chmod(path.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
    return path


def _match_path_filter(path: str, pattern: str) -> bool:
    assert not pattern.startswith("!"), f"negation pattern forbidden: {pattern!r}"
    if pattern.endswith("/**"):
        prefix = pattern[:-3]
        return path.startswith(prefix + "/")
    if "**" in pattern:
        return PurePosixPath(path).match(pattern)
    return fnmatchcase(path, pattern)


def _wheel_lane_run_script() -> str:
    wf = yaml.safe_load(WHEEL_LANE_WORKFLOW_PATH.read_text(encoding="utf-8"))
    run_step = next(
        s
        for s in wf["jobs"]["wheel_lane"]["steps"]
        if s.get("name") == "Install wheel and run Schema 2 lane tests"
    )
    return run_step["run"]


def _extract_witness_collection_snippet() -> str:
    full_script = _wheel_lane_run_script()
    col_start = full_script.index('if [[ "$LANE" == "os_compat"')
    col_end = full_script.index("# macOS runners execute this step")
    col_body = full_script[col_start:col_end].rstrip()
    assert col_body.endswith("fi")
    return "set -euo pipefail\n" + col_body.rsplit("fi", 1)[0]


def _extract_witness_skip_guard() -> str:
    full_script = _wheel_lane_run_script()
    blocks = re.findall(r"python - <<'PY'\n(.*?)\n\s*PY\b", full_script, flags=re.S)
    assert len(blocks) >= 2, "Expected executable check and post-run skip guard blocks"
    raw_lines = blocks[-1].splitlines()
    min_indent = min(
        (len(line) - len(line.lstrip()) for line in raw_lines if line.strip()),
        default=0,
    )
    return "\n".join(line[min_indent:] for line in raw_lines)


def _strip_hash_comments(text: str) -> str:
    return "\n".join(
        line for line in text.splitlines() if not line.lstrip().startswith("#")
    )


@pytest.mark.core
def test_build_suews_action_targets_wave3_exact_reference() -> None:
    """build-suews wires physics-core directly to test/physics/test_sample_output_exact.py."""
    action = yaml.safe_load(ACTION_PATH.read_text(encoding="utf-8"))
    assert not any(
        s.get("id") == "exact-reference-node" for s in action["runs"]["steps"]
    )
    cibw_step = next(
        s
        for s in action["runs"]["steps"]
        if str(s.get("uses", "")).startswith("pypa/cibuildwheel@")
    )
    cibw_cmd = cibw_step["env"]["CIBW_TEST_COMMAND"]
    assert (
        "--suews-include-node test/physics/test_sample_output_exact.py"
        "::test_sample_run_reproduces_reference_exactly" in cibw_cmd
    )
    assert "test/core/test_sample_output_exact.py" not in cibw_cmd


@_BASH_SKIP
@pytest.mark.core
def test_lowest_direct_deps_uses_wave3_directories_and_fails_closed(
    tmp_path: Path,
) -> None:
    """lowest_direct_deps runs Wave 3 directories directly and fails when any dir is missing."""
    wf = yaml.safe_load(WHEELS_WORKFLOW_PATH.read_text(encoding="utf-8"))
    step = next(
        s
        for s in wf["jobs"]["lowest_direct_deps"]["steps"]
        if "WAVE3_DIRS" in str(s.get("run", ""))
    )
    full_script = step["run"]
    start = full_script.index("WAVE3_DIRS=")
    end = full_script.index('printf \'{"result": "success"}\\n\'')
    snippet = "set -euo pipefail\n" + full_script[start:end]

    def _run_case(workdir: Path) -> tuple[int, list[str], str]:
        log_path = workdir / "invocations.log"
        _make_recording_python(workdir / ".lowest-venv/bin/python", log_path)
        proc = subprocess.run(
            ["bash", "-c", snippet],
            cwd=workdir,
            capture_output=True,
            text=True,
            check=False,
        )
        lines = (
            log_path.read_text(encoding="utf-8").splitlines()
            if log_path.is_file()
            else []
        )
        return proc.returncode, lines, proc.stderr

    wave3_dir = tmp_path / "wave3"
    for d in _WAVE3_LOWEST_DIRS:
        (wave3_dir / d).mkdir(parents=True)
    rc, calls, err = _run_case(wave3_dir)
    assert rc == 0, err
    assert len(calls) == 1
    assert calls[0].endswith("test/tooling test/unit test/native test/e2e test/physics")

    for omitted in _WAVE3_LOWEST_DIRS:
        case_dir = tmp_path / f"missing_{omitted.replace('/', '_')}"
        for d in _WAVE3_LOWEST_DIRS:
            if d != omitted:
                (case_dir / d).mkdir(parents=True)
        rc, calls, err = _run_case(case_dir)
        assert rc != 0, omitted
        assert calls == []
        assert "Missing Wave 3 test directories" in err


@_BASH_SKIP
@pytest.mark.core
def test_python_coverage_deselects_wave3_mutation_test_and_fails_closed(
    tmp_path: Path,
) -> None:
    """python_coverage deselects the mutation sweep, shards by K/4, and records completion only on exit 0/1."""
    wf = yaml.safe_load(WHEELS_WORKFLOW_PATH.read_text(encoding="utf-8"))
    step = next(
        s
        for s in wf["jobs"]["python_coverage"]["steps"]
        if s.get("name") == "Run the suite under coverage"
    )
    script = step["run"]

    def _run_case(
        workdir: Path, *, fake_exit_code: int = 0
    ) -> tuple[int, list[str], str, dict[str, str]]:
        stub_bin = workdir / "bin"
        log_path = workdir / "invocations.log"
        gh_output = workdir / "github_output.txt"
        gh_output.write_text("", encoding="utf-8")
        stub_bin.mkdir(parents=True, exist_ok=True)
        stub = stub_bin / "python"
        stub.write_text(
            "#!/usr/bin/env bash\n"
            f'printf "%s|%s|%s\\n" "${{SUEWS_CI_METRICS:-}}" "${{SUEWS_COVERAGE_GUARD_JSON:-}}" "$*" >> "{log_path}"\n'
            f"exit {fake_exit_code}\n",
            encoding="utf-8",
        )
        stub.chmod(0o755)
        env = {
            **os.environ,
            "PATH": f"{stub_bin}{os.pathsep}{os.environ.get('PATH', '')}",
            "SHARD_INDEX": "2",
            "SHARD_TOTAL": "4",
            "SHARD_METRICS": "coverage-shard-metrics/shard-2-metrics.json",
            "SHARD_GUARD": "coverage-shard-metrics/shard-2-guard.json",
            "GITHUB_OUTPUT": str(gh_output),
        }
        proc = subprocess.run(
            ["bash", "-c", script],
            cwd=workdir,
            env=env,
            capture_output=True,
            text=True,
            check=False,
        )
        lines = (
            log_path.read_text(encoding="utf-8").splitlines()
            if log_path.is_file()
            else []
        )
        outputs = dict(
            line.split("=", 1)
            for line in gh_output.read_text(encoding="utf-8").splitlines()
            if "=" in line
        )
        return proc.returncode, lines, proc.stderr, outputs

    wave3_dir = tmp_path / "wave3_pass"
    _touch(wave3_dir / "test/unit/test_adversarial_mutations.py")
    rc, calls, err, outputs = _run_case(wave3_dir, fake_exit_code=0)
    assert rc == 0, err
    assert len(calls) == 1
    assert calls[0].startswith(
        "coverage-shard-metrics/shard-2-metrics.json|"
        "coverage-shard-metrics/shard-2-guard.json|"
    )
    assert (
        "--deselect test/unit/test_adversarial_mutations.py"
        "::test_exhaustive_all_leaf_mutation_matrix" in calls[0]
    )
    assert "-p scripts.suews.pytest_ci_metrics" in calls[0]
    assert "-p scripts.suews.pytest_coverage_guard" in calls[0]
    assert "-p scripts.suews.pytest_shard --suews-shard 2/4" in calls[0]
    assert outputs == {"pytest_exit_code": "0", "shard_completed": "true"}

    # Test assertion failure (exit 1) still marks the shard completed so coverage combines.
    fail_dir = tmp_path / "wave3_test_failure"
    _touch(fail_dir / "test/unit/test_adversarial_mutations.py")
    rc, calls, _, outputs = _run_case(fail_dir, fake_exit_code=1)
    assert rc == 1
    assert len(calls) == 1
    assert outputs == {"pytest_exit_code": "1", "shard_completed": "true"}

    # Interrupted/timed-out pytest (exit 2) must NOT mark shard_completed.
    interrupted_dir = tmp_path / "wave3_interrupted"
    _touch(interrupted_dir / "test/unit/test_adversarial_mutations.py")
    rc, calls, _, outputs = _run_case(interrupted_dir, fake_exit_code=2)
    assert rc == 2
    assert len(calls) == 1
    assert outputs == {}

    missing_dir = tmp_path / "missing"
    missing_dir.mkdir()
    rc, calls, err, outputs = _run_case(missing_dir)
    assert rc != 0
    assert calls == []
    assert "not found" in err
    assert outputs == {}


@_BASH_SKIP
@pytest.mark.core
def test_wheel_lane_witness_collection_targets_wave3_and_fails_closed(
    tmp_path: Path,
) -> None:
    """test-wheel-lane-reusable collects exact Wave 3 witnesses and fails closed when missing."""
    col_snippet = _extract_witness_collection_snippet()

    def _run_collection(
        workdir: Path, *, lane: str, tier: str
    ) -> tuple[int, list[str], str]:
        stub_bin = workdir / "bin"
        log_path = workdir / f"collect_{lane}.log"
        _make_recording_python(stub_bin / "python", log_path)
        env = {
            **os.environ,
            "PATH": f"{stub_bin}{os.pathsep}{os.environ.get('PATH', '')}",
            "LANE": lane,
            "TIER": tier,
            "MARKER_EXPR": "native",
        }
        proc = subprocess.run(
            ["bash", "-c", col_snippet],
            cwd=workdir,
            env=env,
            capture_output=True,
            text=True,
            check=False,
        )
        lines = (
            log_path.read_text(encoding="utf-8").splitlines()
            if log_path.is_file()
            else []
        )
        return proc.returncode, lines, proc.stderr

    workdir = tmp_path / "wave3"
    for rel in _WAVE3_WITNESS_FILES:
        _touch(workdir / rel)

    rc, calls, err = _run_collection(workdir, lane="os_compat", tier="physics-core")
    assert rc == 0, err
    assert len(calls) == 1
    assert _WAVE3_WITNESS_FILES[6] in calls[0]

    # The native lane collects every witness, the protocol handshake included:
    # Linux has no os_compat cell, so native is where the handshake must be
    # shown to collect on Linux. The handshake is collected once, on every tier.
    rc, calls, err = _run_collection(workdir, lane="native", tier="physics-core")
    assert rc == 0, err
    assert len(calls) == 8
    for expected in _WAVE3_WITNESS_FILES:
        assert any(expected in call for call in calls), (expected, calls)
    assert sum(_WAVE3_WITNESS_FILES[6] in call for call in calls) == 1
    for narrow_tier in ("smoke", "core", "cfg"):
        (workdir / "collect_native.log").unlink(missing_ok=True)
        rc, calls, err = _run_collection(workdir, lane="native", tier=narrow_tier)
        assert rc == 0, err
        assert len(calls) == 1, (narrow_tier, calls)
        assert _WAVE3_WITNESS_FILES[6] in calls[0]

    missing_dir = tmp_path / "missing"
    missing_dir.mkdir()
    rc, _, err = _run_collection(missing_dir, lane="os_compat", tier="physics-core")
    assert rc != 0
    assert "not found" in err


@pytest.mark.core
def test_wheel_lane_skip_guard_watches_wave3_witnesses_and_fails_closed(
    tmp_path: Path,
) -> None:
    """test-wheel-lane-reusable skip guard watches exact Wave 3 witnesses and fails closed."""
    py_guard = _extract_witness_skip_guard()

    def _run_skip_guard(
        workdir: Path, tests_payload: list[dict[str, str]]
    ) -> subprocess.CompletedProcess[str]:
        metrics = workdir / "metrics.json"
        metrics.write_text(json.dumps({"tests": tests_payload}), encoding="utf-8")
        return subprocess.run(
            [sys.executable, "-c", py_guard],
            cwd=workdir,
            env={**os.environ, "SUEWS_CI_METRICS": str(metrics)},
            capture_output=True,
            text=True,
            check=False,
        )

    workdir = tmp_path / "wave3"
    for rel in _WAVE3_WITNESS_FILES:
        _touch(workdir / rel)

    ok = _run_skip_guard(
        workdir,
        [{"node_id": f"{_WAVE3_WITNESS_FILES[0]}::test_ok", "outcome": "passed"}],
    )
    assert ok.returncode == 0, ok.stderr

    skipped = _run_skip_guard(
        workdir,
        [{"node_id": f"{_WAVE3_WITNESS_FILES[7]}::test_cli", "outcome": "skipped"}],
    )
    assert skipped.returncode != 0
    assert "unexpectedly skipped in wheel lane" in skipped.stderr
    assert f"{_WAVE3_WITNESS_FILES[7]}::test_cli" in skipped.stderr

    missing_dir = tmp_path / "missing"
    missing_dir.mkdir()
    missing_guard = _run_skip_guard(missing_dir, [])
    assert missing_guard.returncode != 0
    assert "Missing installed-CLI witness file(s)" in missing_guard.stderr


@pytest.mark.core
def test_path_filters_and_optional_extras_match_wave3_paths() -> None:
    """Path filters and optional-extras triggers match Wave 3 paths without legacy globs."""
    filters = yaml.safe_load(PATH_FILTERS_PATH.read_text(encoding="utf-8"))
    for pat in filters["tests"]:
        assert not str(pat).startswith("!")
    for sample in (
        "test/tooling/test_workflow_dual_path_layout.py",
        "test/unit/test_units.py",
        "test/native/test_gen_epw_resample.py",
        "test/physics/test_sample_output_exact.py",
        "test/e2e/test_protocol_handshake.py",
    ):
        assert any(_match_path_filter(sample, p) for p in filters["tests"]), sample

    opt_wf = yaml.safe_load(OPTIONAL_EXTRAS_WORKFLOW_PATH.read_text(encoding="utf-8"))
    triggers = opt_wf[True] if True in opt_wf else opt_wf["on"]
    pr_paths = triggers["pull_request"]["paths"]
    for wave3 in (
        "test/unit/test_units.py",
        "test/unit/test_unit_metadata.py",
        "test/unit/test_release_compat.py",
        "test/native/test_gen_epw_resample.py",
        "test/physics/test_standalone_spartacus_errors.py",
    ):
        assert any(_match_path_filter(wave3, p) for p in pr_paths), wave3
    for legacy in (
        "test/core/test_units.py",
        "test/data_model/test_unit_metadata.py",
        "test/data_model/test_release_compat.py",
        "test/io_tests/test_gen_epw_resample.py",
    ):
        assert not any(_match_path_filter(legacy, p) for p in pr_paths), legacy

    main_text = MAIN_WORKFLOW_PATH.read_text(encoding="utf-8")
    assert main_text.count('select(test("^test/.+\\\\.py$"))') >= 2


@pytest.mark.core
def test_no_legacy_test_subdir_remains_in_github_surface() -> None:
    """Zero legacy test/<subdir>/ references remain across .github/ workflows, actions, filters, and scripts."""
    violations: list[str] = []

    yaml_files = sorted([
        *(REPO_ROOT / ".github/workflows").glob("*.yml"),
        *(REPO_ROOT / ".github/workflows").glob("*.yaml"),
        *(REPO_ROOT / ".github/actions").rglob("*.yml"),
        *(REPO_ROOT / ".github/actions").rglob("*.yaml"),
    ])
    for yaml_path in yaml_files:
        rel = yaml_path.relative_to(REPO_ROOT).as_posix()
        body = _strip_hash_comments(yaml_path.read_text(encoding="utf-8"))
        for match in _LEGACY_ANY_RE.findall(body):
            violations.append(f"{rel}: {match}")

    filters_body = _strip_hash_comments(PATH_FILTERS_PATH.read_text(encoding="utf-8"))
    for match in _LEGACY_ANY_RE.findall(filters_body):
        violations.append(f".github/path-filters.yml: {match}")

    for script_path in sorted((REPO_ROOT / ".github/scripts").iterdir()):
        if not script_path.is_file() or script_path.name.endswith(".test.js"):
            continue
        if script_path.suffix in {".sh", ".py", ".js"}:
            rel = script_path.relative_to(REPO_ROOT).as_posix()
            body = _strip_hash_comments(script_path.read_text(encoding="utf-8"))
            for match in _LEGACY_ANY_RE.findall(body):
                violations.append(f"{rel}: {match}")

    assert violations == [], "\n".join(violations)
