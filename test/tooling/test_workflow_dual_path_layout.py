"""Contract tests for Wave 3 dual-path support across GitHub Actions workflows.

Verifies that every workflow, composite action, and path filter under
``.github/`` transparently recognises both the legacy ``test/`` layout
(``test/{core,data_model,io_tests,cmd,docs,mcp,umep,physics}/``) and the
Wave 3 axis-bijection layout (``test/{tooling,unit,native,physics,e2e}/``),
and fails closed when neither layout (or an ambiguous duplicate) is present.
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

_LEGACY_LOWEST_DIRS = ("test/core", "test/data_model", "test/io_tests", "test/cmd")
_WAVE3_LOWEST_DIRS = (
    "test/tooling",
    "test/unit",
    "test/native",
    "test/e2e",
    "test/physics",
)

_LEGACY_WITNESS_FILES = (
    "test/mcp/test_tool_readiness.py",
    "test/mcp/test_tool_schema_search.py",
    "test/mcp/test_canonical_questions_cli.py",
    "test/mcp/test_tool_validate_cli.py",
    "test/mcp/test_real_cli_smoke.py",
    "test/mcp/test_boundary_paths_cli.py",
    "test/mcp/test_protocol_handshake.py",
    "test/core/test_cli_validation.py",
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
_WAVE3_ALT_WITNESS_FILES = (
    "test/native/test_tool_readiness.py",
    "test/native/test_tool_schema_search.py",
    "test/native/test_canonical_questions_cli.py",
    "test/native/test_tool_validate_cli.py",
    "test/native/test_real_cli_smoke.py",
    "test/native/test_boundary_paths_cli.py",
    "test/native/test_protocol_handshake.py",
    "test/e2e/test_cli_validation.py",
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
    col_start = full_script.index("resolve_witness_path()")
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


@_BASH_SKIP
@pytest.mark.core
def test_build_suews_action_resolves_exact_reference_layout_and_fails_closed(
    tmp_path: Path,
) -> None:
    """build-suews resolves legacy and Wave 3 exact-reference layouts and fails closed otherwise."""
    action = yaml.safe_load(ACTION_PATH.read_text(encoding="utf-8"))
    resolve_step = next(
        s for s in action["runs"]["steps"] if s.get("id") == "exact-reference-node"
    )
    assert (
        resolve_step["if"]
        == "inputs.test_tier == 'physics-core' && inputs.skip_tests != 'true'"
    )
    script = resolve_step["run"]

    def _run_case(workdir: Path) -> tuple[int, str, str]:
        gh_out = workdir / "gh_output.txt"
        gh_out.write_text("", encoding="utf-8")
        proc = subprocess.run(
            ["bash", "-c", script],
            cwd=workdir,
            env={**os.environ, "GITHUB_OUTPUT": str(gh_out)},
            capture_output=True,
            text=True,
            check=False,
        )
        return proc.returncode, gh_out.read_text(encoding="utf-8"), proc.stderr

    # 1. Legacy layout -> layout=legacy
    legacy_dir = tmp_path / "legacy"
    _touch(legacy_dir / "test/core/test_sample_output_exact.py")
    rc, out, err = _run_case(legacy_dir)
    assert rc == 0, err
    assert "layout=legacy" in out.splitlines()

    # 2. Wave 3 layout -> layout=wave3
    wave3_dir = tmp_path / "wave3"
    _touch(wave3_dir / "test/physics/test_sample_output_exact.py")
    rc, out, err = _run_case(wave3_dir)
    assert rc == 0, err
    assert "layout=wave3" in out.splitlines()

    # 3. Missing in both -> fails loudly
    missing_dir = tmp_path / "missing"
    missing_dir.mkdir()
    rc, _, err = _run_case(missing_dir)
    assert rc != 0
    assert "not found" in err

    # 4. Present in both -> fails loudly as ambiguous
    both_dir = tmp_path / "both"
    _touch(both_dir / "test/core/test_sample_output_exact.py")
    _touch(both_dir / "test/physics/test_sample_output_exact.py")
    rc, _, err = _run_case(both_dir)
    assert rc != 0
    assert "Ambiguous" in err

    # Verify CIBW_TEST_COMMAND wires both exact-reference node IDs cleanly.
    cibw_step = next(
        s
        for s in action["runs"]["steps"]
        if str(s.get("uses", "")).startswith("pypa/cibuildwheel@")
    )
    cibw_cmd = cibw_step["env"]["CIBW_TEST_COMMAND"]
    assert "steps.exact-reference-node.outputs.layout == 'wave3'" in cibw_cmd
    assert (
        "--suews-include-node test/physics/test_sample_output_exact.py"
        "::test_sample_run_reproduces_reference_exactly" in cibw_cmd
    )
    assert (
        "--suews-include-node test/core/test_sample_output_exact.py"
        "::test_sample_run_reproduces_reference_exactly" in cibw_cmd
    )


@_BASH_SKIP
@pytest.mark.core
def test_lowest_direct_deps_resolves_legacy_and_wave3_directories(
    tmp_path: Path,
) -> None:
    """lowest_direct_deps pytest target resolver handles legacy, Wave 3, and fails closed when empty."""
    wf = yaml.safe_load(WHEELS_WORKFLOW_PATH.read_text(encoding="utf-8"))
    step = next(
        s
        for s in wf["jobs"]["lowest_direct_deps"]["steps"]
        if "LOWEST_TEST_PATHS" in str(s.get("run", ""))
    )
    full_script = step["run"]
    start = full_script.index("LEGACY_REQUIRED_DIRS=")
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

    # 1. Complete legacy layout (including test/physics present as on master)
    legacy_dir = tmp_path / "legacy"
    for d in (*_LEGACY_LOWEST_DIRS, "test/physics"):
        (legacy_dir / d).mkdir(parents=True)
    rc, calls, err = _run_case(legacy_dir)
    assert rc == 0, err
    assert len(calls) == 1
    assert calls[0].endswith("test/core test/data_model test/io_tests test/cmd")
    assert "test/physics" not in calls[0]

    # 2. Complete Wave 3 layout
    wave3_dir = tmp_path / "wave3"
    for d in _WAVE3_LOWEST_DIRS:
        (wave3_dir / d).mkdir(parents=True)
    rc, calls, err = _run_case(wave3_dir)
    assert rc == 0, err
    assert len(calls) == 1
    assert calls[0].endswith("test/tooling test/unit test/native test/e2e test/physics")

    # 3. Every incomplete legacy layout (missing any single required dir) fails closed
    for omitted in _LEGACY_LOWEST_DIRS:
        case_dir = tmp_path / f"missing_legacy_{omitted.replace('/', '_')}"
        for d in (*_LEGACY_LOWEST_DIRS, "test/physics"):
            if d != omitted:
                (case_dir / d).mkdir(parents=True)
        rc, calls, err = _run_case(case_dir)
        assert rc != 0, omitted
        assert calls == []
        assert "Incomplete or ambiguous test layout" in err

    # 4. Every incomplete Wave 3 layout (missing any dir, including test/physics) fails closed
    for omitted in _WAVE3_LOWEST_DIRS:
        case_dir = tmp_path / f"missing_wave3_{omitted.replace('/', '_')}"
        for d in _WAVE3_LOWEST_DIRS:
            if d != omitted:
                (case_dir / d).mkdir(parents=True)
        rc, calls, err = _run_case(case_dir)
        assert rc != 0, omitted
        assert calls == []
        assert "Incomplete or ambiguous test layout" in err

    # 5. Ambiguous mixed layout (both legacy and Wave 3 dirs present) fails closed
    mixed_dir = tmp_path / "mixed"
    for d in (*_LEGACY_LOWEST_DIRS, "test/unit", "test/physics"):
        (mixed_dir / d).mkdir(parents=True)
    rc, calls, err = _run_case(mixed_dir)
    assert rc != 0
    assert calls == []
    assert "Incomplete or ambiguous test layout" in err


@_BASH_SKIP
@pytest.mark.core
def test_python_coverage_deselect_resolves_legacy_and_wave3_and_fails_closed(
    tmp_path: Path,
) -> None:
    """python_coverage resolves the adversarial mutation test in legacy/Wave 3 and fails closed otherwise."""
    wf = yaml.safe_load(WHEELS_WORKFLOW_PATH.read_text(encoding="utf-8"))
    step = next(
        s
        for s in wf["jobs"]["python_coverage"]["steps"]
        if s.get("name") == "Run the suite under coverage"
    )
    script = step["run"]

    def _run_case(workdir: Path) -> tuple[int, list[str], str]:
        stub_bin = workdir / "bin"
        log_path = workdir / "invocations.log"
        _make_recording_python(stub_bin / "python", log_path)
        env = {
            **os.environ,
            "PATH": f"{stub_bin}{os.pathsep}{os.environ.get('PATH', '')}",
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
        return proc.returncode, lines, proc.stderr

    # 1. Legacy layout
    legacy_dir = tmp_path / "legacy"
    _touch(legacy_dir / "test/data_model/test_adversarial_mutations.py")
    rc, calls, err = _run_case(legacy_dir)
    assert rc == 0, err
    assert len(calls) == 1
    assert (
        "--deselect test/data_model/test_adversarial_mutations.py"
        "::test_exhaustive_all_leaf_mutation_matrix" in calls[0]
    )

    # 2. Wave 3 layout
    wave3_dir = tmp_path / "wave3"
    _touch(wave3_dir / "test/unit/test_adversarial_mutations.py")
    rc, calls, err = _run_case(wave3_dir)
    assert rc == 0, err
    assert len(calls) == 1
    assert (
        "--deselect test/unit/test_adversarial_mutations.py"
        "::test_exhaustive_all_leaf_mutation_matrix" in calls[0]
    )

    # 3. Missing -> fails loudly before invoking pytest
    missing_dir = tmp_path / "missing"
    missing_dir.mkdir()
    rc, calls, err = _run_case(missing_dir)
    assert rc != 0
    assert calls == []
    assert "not found" in err

    # 4. Ambiguous (both present) -> fails loudly before invoking pytest
    both_dir = tmp_path / "both"
    _touch(both_dir / "test/data_model/test_adversarial_mutations.py")
    _touch(both_dir / "test/unit/test_adversarial_mutations.py")
    rc, calls, err = _run_case(both_dir)
    assert rc != 0
    assert calls == []
    assert "Ambiguous" in err


@_BASH_SKIP
@pytest.mark.core
def test_wheel_lane_witness_collection_supports_legacy_and_wave3(
    tmp_path: Path,
) -> None:
    """test-wheel-lane-reusable witness collection resolves legacy and Wave 3 layouts and fails closed."""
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

    for label, files in (
        ("legacy", _LEGACY_WITNESS_FILES),
        ("wave3", _WAVE3_WITNESS_FILES),
        ("wave3_alt", _WAVE3_ALT_WITNESS_FILES),
    ):
        workdir = tmp_path / label
        for rel in files:
            _touch(workdir / rel)

        rc, calls, err = _run_collection(workdir, lane="os_compat", tier="physics-core")
        assert rc == 0, err
        assert len(calls) == 1
        assert files[6] in calls[0]

        rc, calls, err = _run_collection(workdir, lane="native", tier="physics-core")
        assert rc == 0, err
        assert len(calls) == 7
        for expected in (*files[:6], files[7]):
            assert any(expected in call for call in calls), (expected, calls)

    # Missing witness fails closed.
    missing_dir = tmp_path / "missing"
    missing_dir.mkdir()
    rc, _, err = _run_collection(missing_dir, lane="os_compat", tier="physics-core")
    assert rc != 0
    assert "not found" in err

    # Ambiguous duplicate witness fails closed.
    dup_dir = tmp_path / "dup"
    for rel in _LEGACY_WITNESS_FILES:
        _touch(dup_dir / rel)
    _touch(dup_dir / "test/e2e/test_protocol_handshake.py")
    rc, _, err = _run_collection(dup_dir, lane="os_compat", tier="physics-core")
    assert rc != 0
    assert "Ambiguous" in err


@pytest.mark.core
def test_wheel_lane_skip_guard_supports_legacy_and_wave3(tmp_path: Path) -> None:
    """test-wheel-lane-reusable skip guard watches resolved legacy/Wave 3 witnesses and fails closed."""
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

    for label, files in (
        ("legacy", _LEGACY_WITNESS_FILES),
        ("wave3", _WAVE3_WITNESS_FILES),
        ("wave3_alt", _WAVE3_ALT_WITNESS_FILES),
    ):
        workdir = tmp_path / label
        for rel in files:
            _touch(workdir / rel)

        ok = _run_skip_guard(
            workdir, [{"node_id": f"{files[0]}::test_ok", "outcome": "passed"}]
        )
        assert ok.returncode == 0, ok.stderr

        skipped = _run_skip_guard(
            workdir, [{"node_id": f"{files[7]}::test_cli", "outcome": "skipped"}]
        )
        assert skipped.returncode != 0
        assert "unexpectedly skipped in wheel lane" in skipped.stderr
        assert f"{files[7]}::test_cli" in skipped.stderr

    # Missing witness fails closed.
    missing_dir = tmp_path / "missing"
    missing_dir.mkdir()
    missing_guard = _run_skip_guard(missing_dir, [])
    assert missing_guard.returncode != 0
    assert "Expected exactly one existing witness" in missing_guard.stderr

    # Ambiguous duplicate witness fails closed.
    dup_dir = tmp_path / "dup"
    for rel in _LEGACY_WITNESS_FILES:
        _touch(dup_dir / rel)
    _touch(dup_dir / "test/e2e/test_protocol_handshake.py")
    dup_guard = _run_skip_guard(dup_dir, [])
    assert dup_guard.returncode != 0
    assert "Expected exactly one existing witness" in dup_guard.stderr


@pytest.mark.core
def test_path_filters_and_optional_extras_match_both_layouts() -> None:
    """Path filters and optional-extras triggers recognise legacy and Wave 3 paths identically."""
    filters = yaml.safe_load(PATH_FILTERS_PATH.read_text(encoding="utf-8"))
    for pat in filters["tests"]:
        assert not str(pat).startswith("!")
    for sample in (
        "test/core/test_units.py",
        "test/data_model/test_unit_metadata.py",
        "test/io_tests/test_gen_epw_resample.py",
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
    for legacy, wave3 in (
        ("test/core/test_units.py", "test/unit/test_units.py"),
        ("test/data_model/test_unit_metadata.py", "test/unit/test_unit_metadata.py"),
        ("test/data_model/test_release_compat.py", "test/unit/test_release_compat.py"),
        (
            "test/io_tests/test_gen_epw_resample.py",
            "test/native/test_gen_epw_resample.py",
        ),
        (
            "test/physics/test_standalone_spartacus_errors.py",
            "test/physics/test_standalone_spartacus_errors.py",
        ),
    ):
        assert any(_match_path_filter(legacy, p) for p in pr_paths), legacy
        assert any(_match_path_filter(wave3, p) for p in pr_paths), wave3

    # Verify build-publish_to_pypi.yml jq test-file filters remain layout-agnostic.
    main_text = MAIN_WORKFLOW_PATH.read_text(encoding="utf-8")
    assert main_text.count('select(test("^test/.+\\\\.py$"))') >= 2


_LEGACY_ANY_RE = re.compile(
    r"\btest/(?:core|data_model|io_tests|cmd|docs|mcp|umep|knowledge)(?:/[^\s'\"`)]*)?"
)
_LEGACY_TEST_FILE_RE = re.compile(
    r"^test/(?:core|data_model|io_tests|cmd|docs|mcp|umep|knowledge)/(test_[A-Za-z0-9_]+\.py)(?:$|::)"
)
_WAVE3_ALL_DIRS = (
    "test/tooling",
    "test/unit",
    "test/native",
    "test/e2e",
    "test/physics",
)


def _strip_hash_comments(text: str) -> str:
    return "\n".join(
        line for line in text.splitlines() if not line.lstrip().startswith("#")
    )


def _check_block_dual_path(label: str, text: str) -> list[str]:
    """Return violations for any unguarded legacy test path in one executable unit."""
    body = _strip_hash_comments(text)
    errors: list[str] = []
    legacy_files: set[str] = set()
    has_non_file_legacy_ref = False
    for match in _LEGACY_ANY_RE.findall(body):
        file_match = _LEGACY_TEST_FILE_RE.match(match)
        if file_match:
            legacy_files.add(file_match.group(1))
        else:
            has_non_file_legacy_ref = True

    for filename in sorted(legacy_files):
        wave3_file_re = re.compile(
            rf"test/(?:tooling|unit|native|physics|e2e)/{re.escape(filename)}"
        )
        if not wave3_file_re.search(body):
            errors.append(
                f"{label}: legacy file {filename} lacks a Wave 3 counterpart in the same unit"
            )
    if has_non_file_legacy_ref:
        missing_dirs = [d for d in _WAVE3_ALL_DIRS if d not in body]
        if missing_dirs:
            errors.append(
                f"{label}: legacy test directories/globs lack Wave 3 counterparts {missing_dirs} in the same unit"
            )
    return errors


def _audit_yaml_dual_path(yaml_label: str, text: str) -> list[str]:
    """Audit each trigger path list and step/env block independently inside one YAML file."""
    data = yaml.safe_load(text) or {}
    errors: list[str] = []
    triggers = data.get(True) if True in data else data.get("on")
    if isinstance(triggers, dict):
        for event_name, cfg in triggers.items():
            if isinstance(cfg, dict) and isinstance(cfg.get("paths"), list):
                errors.extend(
                    _check_block_dual_path(
                        f"{yaml_label}::on.{event_name}.paths",
                        "\n".join(str(p) for p in cfg["paths"]),
                    )
                )

    step_groups: list[tuple[str, list[dict[str, object]]]] = []
    if isinstance(data.get("jobs"), dict):
        for job_id, job in data["jobs"].items():
            if isinstance(job, dict) and isinstance(job.get("steps"), list):
                step_groups.append((f"{yaml_label}::jobs.{job_id}", job["steps"]))
    if isinstance(data.get("runs"), dict) and isinstance(
        data["runs"].get("steps"), list
    ):
        step_groups.append((f"{yaml_label}::runs", data["runs"]["steps"]))

    for prefix, steps in step_groups:
        for idx, step in enumerate(steps):
            if not isinstance(step, dict):
                continue
            step_label = f"{prefix}.steps[{step.get('id') or step.get('name') or idx}]"
            if isinstance(step.get("run"), str):
                errors.extend(_check_block_dual_path(f"{step_label}.run", step["run"]))
            if isinstance(step.get("env"), dict):
                for env_key, env_val in step["env"].items():
                    if isinstance(env_val, str):
                        errors.extend(
                            _check_block_dual_path(
                                f"{step_label}.env.{env_key}", env_val
                            )
                        )
    return errors


@pytest.mark.core
def test_no_unguarded_legacy_test_subdir_remains_in_github_surface() -> None:
    """Every active legacy test/<subdir>/ unit across .github/ workflows, actions, filters, and scripts has a Wave 3 counterpart."""
    violations: list[str] = []

    yaml_files = sorted([
        *(REPO_ROOT / ".github/workflows").glob("*.yml"),
        *(REPO_ROOT / ".github/workflows").glob("*.yaml"),
        *(REPO_ROOT / ".github/actions").rglob("*.yml"),
        *(REPO_ROOT / ".github/actions").rglob("*.yaml"),
    ])
    for yaml_path in yaml_files:
        rel = yaml_path.relative_to(REPO_ROOT).as_posix()
        violations.extend(
            _audit_yaml_dual_path(rel, yaml_path.read_text(encoding="utf-8"))
        )

    filters = yaml.safe_load(PATH_FILTERS_PATH.read_text(encoding="utf-8")) or {}
    for category, patterns in filters.items():
        if isinstance(patterns, list):
            violations.extend(
                _check_block_dual_path(
                    f".github/path-filters.yml::{category}",
                    "\n".join(str(p) for p in patterns),
                )
            )

    for script_path in sorted((REPO_ROOT / ".github/scripts").iterdir()):
        if not script_path.is_file() or script_path.name.endswith(".test.js"):
            continue
        if script_path.suffix in {".sh", ".py", ".js"}:
            rel = script_path.relative_to(REPO_ROOT).as_posix()
            violations.extend(
                _check_block_dual_path(rel, script_path.read_text(encoding="utf-8"))
            )

    assert violations == [], "\n".join(violations)

    # Negative controls: an unrelated step mentioning the Wave 3 filename must NOT
    # mask an unguarded legacy invocation, and partial Wave 3 dir sets must fail.
    bad_split_steps = yaml.safe_dump({
        "jobs": {
            "demo": {
                "steps": [
                    {"name": "legacy-only", "run": "pytest test/core/test_units.py"},
                    {"name": "other-step", "run": "echo test/unit/test_units.py"},
                ]
            }
        }
    })
    split_errors = _audit_yaml_dual_path("synthetic-split.yml", bad_split_steps)
    assert any("legacy-only" in e and "test_units.py" in e for e in split_errors), (
        split_errors
    )

    bad_partial_dirs = yaml.safe_dump({
        "jobs": {
            "demo": {
                "steps": [
                    {
                        "name": "partial-dirs",
                        "run": "pytest test/core test/data_model test/unit",
                    },
                    {
                        "name": "trailing-slash",
                        "run": "pytest test/core/",
                    },
                ]
            }
        },
        "on": {"pull_request": {"paths": ["test/core/**"]}},
    })
    dir_errors = _audit_yaml_dual_path("synthetic-dirs.yml", bad_partial_dirs)
    assert any("partial-dirs" in e and "test/physics" in e for e in dir_errors), (
        dir_errors
    )
    assert any("trailing-slash" in e for e in dir_errors), dir_errors
    assert any("on.pull_request.paths" in e for e in dir_errors), dir_errors
