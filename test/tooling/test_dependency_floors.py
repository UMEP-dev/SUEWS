"""Contract tests for declared runtime dependency floors and lowest-direct CI."""

from __future__ import annotations

import ast
import importlib.util
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tomllib

from packaging.requirements import Requirement
import pytest
import yaml

pytestmark = [
    pytest.mark.tooling,
    pytest.mark.os_compat,
    pytest.mark.contract("C-TOOLING"),
]

REPO_ROOT = Path(__file__).resolve().parents[2]
SCRIPT_PATH = REPO_ROOT / "scripts/security/check_lowest_direct_resolution.py"


def _load_checker_module():
    """Load scripts/security/check_lowest_direct_resolution.py as a module."""
    spec = importlib.util.spec_from_file_location(
        "check_lowest_direct_resolution", SCRIPT_PATH
    )
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


@pytest.mark.smoke
@pytest.mark.core
def test_every_core_runtime_dependency_declares_a_lower_bound() -> None:
    """Every entry in [project].dependencies must declare an explicit lower bound."""
    checker = _load_checker_module()
    deps = checker.read_core_dependencies(REPO_ROOT / "pyproject.toml")
    assert deps, "[project].dependencies must not be empty"

    missing = checker.find_missing_lower_bounds(deps)
    assert missing == [], (
        "Core runtime dependencies missing explicit lower bounds: " + ", ".join(missing)
    )

    # Cross-check with packaging.requirements.Requirement so PEP 508 syntax stays valid.
    for raw in deps:
        req = Requirement(raw)
        ops = {spec.operator for spec in req.specifier}
        assert ops & {">=", ">", "==", "~="}, (
            f"Dependency {raw!r} has no lower-bound operator in {req.specifier!s}"
        )


#: Import names that differ from the name of the package.
IMPORTED_AS = {"pyyaml": "yaml"}
#: Declared, but only read by a module of Python: zoneinfo takes its data from it.
NOT_IMPORTED = {"tzdata"}
#: Imports that arrive with a declared package: import name -> that package.
COMES_WITH = {
    "mpl_toolkits": "matplotlib",
    "pydantic_core": "pydantic",
    "referencing": "jsonschema",
}


def _third_party_imports() -> set[str]:
    """Return the top-level names that SuPy imports from other packages."""
    names = set()
    for path in (REPO_ROOT / "src/supy").rglob("*.py"):
        for node in ast.walk(ast.parse(path.read_text(encoding="utf-8"))):
            if isinstance(node, ast.Import):
                names.update(alias.name.split(".")[0] for alias in node.names)
            elif isinstance(node, ast.ImportFrom) and not node.level:
                names.add(node.module.split(".")[0])
    return names - sys.stdlib_module_names - {"supy"}


@pytest.mark.core
def test_the_declared_packages_are_those_that_supy_imports() -> None:
    """A package nobody imports is a burden; an undeclared one fails for users."""
    project = tomllib.loads((REPO_ROOT / "pyproject.toml").read_text(encoding="utf-8"))[
        "project"
    ]

    def imported_as(requirements: list[str]) -> set[str]:
        names = {Requirement(raw).name.lower() for raw in requirements}
        return {IMPORTED_AS.get(name, name) for name in names}

    core = imported_as(project["dependencies"])
    optional = {
        name
        for extra in ("calibration", "era5", "tmy")
        for name in imported_as(project["optional-dependencies"][extra])
    }
    assert set(COMES_WITH.values()) <= core
    assert _third_party_imports() - set(COMES_WITH) == (core - NOT_IMPORTED) | optional


@pytest.mark.smoke
@pytest.mark.core
def test_pandas_and_scipy_preserve_caps_and_declare_floors_on_every_marker() -> None:
    """pandas and scipy keep manylinux2014 caps while declaring lower bounds everywhere."""
    pyproject = tomllib.loads(
        (REPO_ROOT / "pyproject.toml").read_text(encoding="utf-8")
    )
    deps = [Requirement(raw) for raw in pyproject["project"]["dependencies"]]

    pandas_reqs = [req for req in deps if req.name.lower() == "pandas"]
    scipy_reqs = [req for req in deps if req.name.lower() == "scipy"]
    assert len(pandas_reqs) == 2
    assert len(scipy_reqs) == 2

    for req in pandas_reqs:
        ops = {spec.operator for spec in req.specifier}
        assert ">=" in ops, f"pandas entry missing lower bound: {req}"
    assert any(
        any(spec.operator == "<" and spec.version == "3" for spec in req.specifier)
        and "Linux" in str(req.marker)
        for req in pandas_reqs
    ), "Linux cp312 manylinux2014 pandas<3 cap must remain intact"

    for req in scipy_reqs:
        ops = {spec.operator for spec in req.specifier}
        assert ">=" in ops, f"scipy entry missing lower bound: {req}"
    assert any(
        any(spec.operator == "<" and spec.version == "1.15" for spec in req.specifier)
        and "Linux" in str(req.marker)
        for req in scipy_reqs
    ), "Linux cp312 manylinux2014 scipy<1.15 cap must remain intact"


@pytest.mark.core
def test_checker_helpers_flag_unpinned_dependencies_and_uv_warnings(
    tmp_path: Path,
) -> None:
    """Static floor checker and uv output parser catch missing bounds and warnings."""
    checker = _load_checker_module()

    sample_reqs = [
        "pandas<3; python_version < '3.13' and platform_system == 'Linux'",
        "scipy",
        "numpy>=1.22",
        "pydantic[email]>=2.12",
        "click~=8.1",
        "packaging!=22.0",
    ]
    assert checker.find_missing_lower_bounds(sample_reqs) == [
        "pandas<3; python_version < '3.13' and platform_system == 'Linux'",
        "scipy",
        "packaging!=22.0",
    ]

    resolved, errors = checker.parse_uv_compile_result(
        0,
        "pandas==2.2.2\nscipy==1.13.0\n",
        "Resolved 2 packages in 10ms\n",
    )
    assert errors == []
    assert resolved == {"pandas": "2.2.2", "scipy": "1.13.0"}

    _, warn_errors = checker.parse_uv_compile_result(
        0,
        "pandas==2.2.2\n",
        "warning: The direct dependency `scipy` is unpinned.\nResolved 1 package\n",
    )
    assert any("unpinned" in err for err in warn_errors)

    _, fail_errors = checker.parse_uv_compile_result(1, "", "No solution found")
    assert any("exited with status 1" in err for err in fail_errors)

    bad_pyproject = tmp_path / "pyproject.toml"
    bad_pyproject.write_text(
        '[project]\nname = "demo"\ndependencies = ["pandas<3", "scipy>=1.13"]\n',
        encoding="utf-8",
    )
    assert checker.main(["--pyproject", str(bad_pyproject), "--check-floors-only"]) == 1
    assert (
        checker.main([
            "--pyproject",
            str(REPO_ROOT / "pyproject.toml"),
            "--check-floors-only",
        ])
        == 0
    )


@pytest.mark.core
def test_ci_workflows_wire_lowest_direct_resolution_and_smoke_tests() -> None:
    """CI audits lowest-direct resolution and gates built-wheel floor smoke tests."""
    dep_audit = yaml.safe_load(
        (REPO_ROOT / ".github/workflows/dependency-audit.yml").read_text(
            encoding="utf-8"
        )
    )
    assert dep_audit["permissions"] == {"contents": "read"}
    dep_triggers = dep_audit[True] if True in dep_audit else dep_audit["on"]
    assert "pull_request" in dep_triggers
    assert "schedule" in dep_triggers
    crons = [entry["cron"] for entry in dep_triggers["schedule"]]
    assert any(cron.strip().endswith("* * *") for cron in crons), (
        f"dependency-audit.yml schedule must run nightly, got: {crons}"
    )

    lowest_job = dep_audit["jobs"]["lowest-direct-resolution"]
    assert "if" not in lowest_job, (
        "lowest-direct-resolution must run unconditionally on schedule and PR triggers"
    )
    dep_runs = "\n".join(str(step.get("run", "")) for step in lowest_job["steps"])
    assert "scripts/security/check_lowest_direct_resolution.py" in dep_runs
    for pyver in ("3.12", "3.13", "3.14", "3.15"):
        assert f"--python-version {pyver}" in dep_runs
    assert "--only-binary-all" in dep_runs
    assert "--resolution=lowest-direct" in dep_runs
    assert "--only-binary :all:" in dep_runs
    assert "scripts/security/audit_python_startup.py" in dep_runs

    build_wf = yaml.safe_load(
        (REPO_ROOT / ".github/workflows/build-publish_to_pypi.yml").read_text(
            encoding="utf-8"
        )
    )
    # The floor job is chained inside the Linux build_wheels call, behind that
    # wheel only, so it starts when the wheel exists; its result rolls into
    # build_wheels, which pr-gate reads.
    wheels_wf = yaml.safe_load(
        (REPO_ROOT / ".github/workflows/build-wheels-reusable.yml").read_text(
            encoding="utf-8"
        )
    )
    wheel_job = wheels_wf["jobs"]["lowest_direct_deps"]
    assert wheel_job["name"] == "Lowest-direct dependency smoke tests (Linux cp312)"
    assert wheel_job["needs"] == "build"
    assert wheel_job["if"] == "inputs.run_lowest_direct_deps"
    assert "continue-on-error" not in wheel_job
    upload_marker = next(
        step
        for step in wheel_job["steps"]
        if str(step.get("uses", "")).startswith("actions/upload-artifact@")
    )
    assert upload_marker["with"]["name"] == "lowest-direct-deps-result"
    assert upload_marker["with"]["path"] == "lowest-direct-deps-result.json"
    assert upload_marker["with"]["if-no-files-found"] == "error"

    guard_job = wheels_wf["jobs"]["lowest_direct_deps_guard"]
    assert guard_job["name"] == "Require lowest-direct dependency smoke tests"
    assert guard_job["needs"] == ["build", "lowest_direct_deps"]
    assert guard_job["if"] == (
        "${{ !cancelled() && inputs.run_lowest_direct_deps "
        "&& needs.build.result == 'success' }}"
    )
    assert "continue-on-error" not in guard_job

    trigger = build_wf["jobs"]["build_wheels"]["with"]["run_lowest_direct_deps"]
    assert "matrix.buildplat[1] == 'manylinux'" in trigger
    assert "dependency-audit-changed == 'true'" in trigger
    assert "github.event_name == 'schedule'" in trigger
    assert "inputs.lowest_direct_deps == true" in trigger
    assert "lowest_direct_deps" not in build_wf["jobs"]
    assert "build_wheels" in build_wf["jobs"]["pr-gate"]["needs"]

    set_matrix_step = next(
        step
        for step in build_wf["jobs"]["determine_matrix"]["steps"]
        if step.get("id") == "set-matrix"
    )
    assert (
        set_matrix_step["env"]["INPUT_LOWEST_DIRECT_DEPS"]
        == "${{ inputs.lowest_direct_deps }}"
    )

    pr_gate = build_wf["jobs"]["pr-gate"]
    assert "build_wheels" in pr_gate["needs"]
    pr_gate_checkout = next(
        step
        for step in pr_gate["steps"]
        if str(step.get("uses", "")).startswith("actions/checkout@")
    )
    assert (
        pr_gate_checkout["with"]["ref"]
        == "${{ github.event.pull_request.base.sha || github.sha }}"
    )
    marker_download = next(
        step
        for step in pr_gate["steps"]
        if str(step.get("uses", "")).startswith("actions/download-artifact@")
        and step.get("with", {}).get("name") == "lowest-direct-deps-result"
    )
    assert marker_download["continue-on-error"] is True
    assert (
        marker_download["if"]
        == "needs.build_wheels.result == 'success' && needs.detect-changes.outputs.dependency-audit-changed == 'true'"
    )
    resolve_step = next(
        step for step in pr_gate["steps"] if step.get("id") == "lowest-direct-result"
    )
    assert "lowest-direct-deps-result.json" in resolve_step["run"]
    pr_gate_step = next(
        step for step in pr_gate["steps"] if step.get("name") == "Check build results"
    )
    assert (
        pr_gate_step["env"]["LOWEST_DIRECT_DEPS_RESULT"]
        == "${{ steps.lowest-direct-result.outputs.result }}"
    )
    assert (
        pr_gate_step["env"]["LOWEST_DIRECT_DEPS_REQUIRED"]
        == "${{ needs.build_wheels.result == 'success' && needs.detect-changes.outputs.dependency-audit-changed == 'true' }}"
    )

    filters = yaml.safe_load(
        (REPO_ROOT / ".github/path-filters.yml").read_text(encoding="utf-8")
    )
    assert ".github/scripts/pr-gate.sh" in filters["dependency_audit"]
    assert all(
        not str(pat).startswith("!") for pats in filters.values() for pat in pats
    )

    wheel_runs = "\n".join(str(step.get("run", "")) for step in wheel_job["steps"])
    assert "--resolution=lowest-direct" in wheel_runs
    assert "lowest-constraints.txt" in wheel_runs
    assert "uv pip check" in wheel_runs
    assert 'export PATH="$PWD/.lowest-venv/bin:$PATH"' in wheel_runs
    assert "command -v suews-validate" in wheel_runs
    assert "$PWD/.lowest-venv/bin/suews-validate" in wheel_runs
    assert (
        '-m "(smoke or native or (core and not physics)) and not slow and not qgis"'
        in wheel_runs
    )

    declared_needs = json.loads(
        (REPO_ROOT / ".github/ci-metrics-needs.json").read_text(encoding="utf-8")
    )
    leaf = f"Build and test (manylinux x86_64) / {wheel_job['name']}"
    assert leaf in declared_needs
    assert "Build and test (manylinux x86_64) / wheel | *" in declared_needs[leaf]
    guard_leaf = f"Build and test (manylinux x86_64) / {guard_job['name']}"
    assert guard_leaf in declared_needs
    assert leaf in declared_needs[guard_leaf]
    # The gate reaches it through the build_wheels group.
    assert "Build and test (*) / *" in declared_needs["PR build validation"]


@pytest.mark.core
@pytest.mark.skipif(
    sys.platform == "win32" or shutil.which("bash") is None,
    reason="The step runs under bash on Linux CI",
)
@pytest.mark.parametrize(
    ("wheels", "changed", "marker", "result"),
    [
        ("success", "true", '{"result": "success"}', "success"),
        # The floor job was skipped although the wheel was built (#2284).
        ("success", "true", None, "skipped"),
        ("success", "true", '{"result": "skipped"}', "skipped"),
        ("failure", "true", None, "failure"),
        ("success", "false", None, "skipped"),
    ],
    ids=["passed", "no-marker", "bad-marker", "no-wheel", "not-needed"],
)
def test_the_gate_reads_the_result_of_the_floor_job_from_its_marker(
    tmp_path: Path, wheels: str, changed: str, marker: str | None, result: str
) -> None:
    """The floor job runs inside the wheel job, whose own result hides a skip."""
    workflow = yaml.safe_load(
        (REPO_ROOT / ".github/workflows/build-publish_to_pypi.yml").read_text(
            encoding="utf-8"
        )
    )
    (step,) = (
        step
        for step in workflow["jobs"]["pr-gate"]["steps"]
        if step.get("id") == "lowest-direct-result"
    )
    if marker is not None:
        folder = tmp_path / "_lowest_direct_deps"
        folder.mkdir()
        (folder / "lowest-direct-deps-result.json").write_text(marker, encoding="utf-8")
    output = tmp_path / "output.txt"
    subprocess.run(
        ["bash", "-euo", "pipefail", "-c", step["run"]],
        cwd=tmp_path,
        env={
            "PATH": os.environ["PATH"],
            "GITHUB_OUTPUT": str(output),
            "BUILD_WHEELS_RESULT": wheels,
            "DEPENDENCY_AUDIT_CHANGED": changed,
        },
        check=True,
    )
    assert output.read_text(encoding="utf-8") == f"result={result}\n"


@pytest.mark.core
def test_checker_cli_supports_multiple_python_versions_and_binary_only(
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
) -> None:
    """CLI iterates over every --python-version and propagates --only-binary-all."""
    checker = _load_checker_module()
    calls: list[tuple[str, str, bool]] = []

    def _fake_check(
        requirements, *, python_version: str, platform: str, only_binary_all: bool
    ):
        assert requirements
        calls.append((python_version, platform, only_binary_all))
        return {
            "pandas": "2.2.2",
            "scipy": "1.13.0",
            "numpy": "1.26.0",
            "pydantic": "2.12.0",
            "pyarrow": "20.0.0",
        }, []

    monkeypatch.setattr(checker, "check_platform_resolution", _fake_check)
    rc = checker.main([
        "--pyproject",
        str(REPO_ROOT / "pyproject.toml"),
        "--python-version",
        "3.12",
        "--python-version",
        "3.14",
        "--platform",
        "x86_64-unknown-linux-gnu",
        "--only-binary-all",
    ])
    assert rc == 0
    assert calls == [
        ("3.12", "x86_64-unknown-linux-gnu", True),
        ("3.14", "x86_64-unknown-linux-gnu", True),
    ]
    out = capsys.readouterr().out
    assert "Python 3.12 (x86_64-unknown-linux-gnu, binary-only)" in out
    assert "Python 3.14 (x86_64-unknown-linux-gnu, binary-only)" in out
