"""Unit and collection tests for the gh#1300 / gh#2349 marker-enforcement hook in test/conftest.py."""

from __future__ import annotations

import json
from pathlib import Path
import shutil
import subprocess
import sys

from _pytest.config import get_config  # noqa: PLC2701
import pytest

TEST_DIR = Path(__file__).resolve().parents[1]
REPO_ROOT = TEST_DIR.parent
if str(TEST_DIR) not in sys.path:
    sys.path.insert(0, str(TEST_DIR))

import conftest as root_conftest  # noqa: E402

pytestmark = [pytest.mark.tooling, pytest.mark.contract("C-TOOLING")]

_SYNTHETIC_PYPROJECT = """\
[tool.pytest.ini_options]
markers = [
    "tooling: tooling test",
    "unit: unit test",
    "native: native test",
    "physics: physics test",
    "os_compat: os compat slice",
    "e2e: subprocess e2e slice",
    "qgis: UMEP/QGIS test",
    "contract(*ids): test-contract ids",
]
"""


def _setup_synthetic_repo(tmp_path: Path, *, include_lint_script: bool = False) -> Path:
    """Copy root conftest (and optionally check_test_markers.py) into a temp repo."""
    test_root = tmp_path / "test"
    test_root.mkdir(parents=True, exist_ok=True)
    (tmp_path / "pyproject.toml").write_text(_SYNTHETIC_PYPROJECT, encoding="utf-8")
    shutil.copy2(TEST_DIR / "conftest.py", test_root / "conftest.py")
    if include_lint_script:
        lint_dir = tmp_path / "scripts" / "lint"
        lint_dir.mkdir(parents=True, exist_ok=True)
        shutil.copy2(
            REPO_ROOT / "scripts" / "lint" / "check_test_markers.py",
            lint_dir / "check_test_markers.py",
        )
    return test_root


@pytest.mark.parametrize(
    ("argv", "expected"),
    [
        ([], True),
        (["-m", "physics"], True),
        (["-m", "physics", "test/"], True),
        (["-m", "unit and not slow", "test"], True),
        (["-k", "foo", "--timeout", "60", "test/"], True),
        (["test/tooling/test_conftest_marker_hook.py"], False),
        (["test/tooling/test_conftest_marker_hook.py::test_x"], False),
        (["-m", "native", "test/native/"], False),
        (["test/", "test/tooling/"], False),
    ],
)
def test_invocation_targets_full_test_tree_handles_option_values(
    argv: list[str], expected: bool
) -> None:
    # ARRANGE
    cfg = get_config(argv)
    cfg.parse(argv, addopts=False)

    # ACT
    actual = root_conftest._invocation_targets_full_test_tree(cfg)

    # ASSERT
    assert actual is expected, f"argv={argv!r}: expected {expected}, got {actual}"


@pytest.mark.parametrize(
    "extra_args",
    [
        ["test/"],
        ["-m", "physics", "test/"],
        ["-m", "unit", "test/"],
        ["-m", "native", "test/"],
        ["-k", "test_marked", "test/"],
    ],
)
def test_marker_hook_catches_unmarked_file_even_when_filtered(
    tmp_path: Path, extra_args: list[str]
) -> None:
    """Real root conftest rejects an unmarked test file under filtered full-tree runs."""
    # ARRANGE
    test_root = _setup_synthetic_repo(tmp_path)
    (test_root / "test_marked.py").write_text(
        "import pytest\n\npytestmark = pytest.mark.physics\n\ndef test_marked():\n    assert True\n",
        encoding="utf-8",
    )
    (test_root / "test_unmarked.py").write_text(
        "def test_unmarked():\n    assert True\n",
        encoding="utf-8",
    )

    # ACT
    proc = subprocess.run(
        [
            sys.executable,
            "-m",
            "pytest",
            "--collect-only",
            "-q",
            *extra_args,
        ],
        cwd=tmp_path,
        capture_output=True,
        text=True,
        check=False,
    )

    # ASSERT
    combined = proc.stdout + proc.stderr
    assert proc.returncode == pytest.ExitCode.USAGE_ERROR, combined
    assert "test_unmarked.py" in combined, combined


def test_marker_hook_rejects_dual_primary_axis_item(tmp_path: Path) -> None:
    """Full-tree collection rejects any item carrying two primary dependency axes."""
    test_root = _setup_synthetic_repo(tmp_path)
    (test_root / "test_dual.py").write_text(
        "import pytest\n\n"
        "pytestmark = pytest.mark.unit\n\n"
        "@pytest.mark.physics\n"
        "def test_dual_axis():\n"
        "    assert True\n",
        encoding="utf-8",
    )

    proc = subprocess.run(
        [
            sys.executable,
            "-m",
            "pytest",
            "--collect-only",
            "-q",
            "-m",
            "physics",
            "test/",
        ],
        cwd=tmp_path,
        capture_output=True,
        text=True,
        check=False,
    )

    combined = proc.stdout + proc.stderr
    assert proc.returncode == pytest.ExitCode.USAGE_ERROR, combined
    assert "test_dual_axis" in combined, combined
    assert "physics, unit" in combined, combined


def test_four_plus_one_axes_collect_without_retired_api_shim(tmp_path: Path) -> None:
    """Primary axes and UMEP auto-applied markers collect cleanly with no api shim attached."""
    assert not hasattr(root_conftest, "LOCKED_PR_FILE_AXES")
    assert not hasattr(root_conftest, "LOCKED_PR_FILE_EXTRA_MARKERS")
    assert not hasattr(root_conftest, "NON_PHYSICS_AXIS_MARKERS")

    test_root = _setup_synthetic_repo(tmp_path, include_lint_script=True)
    (test_root / "test_tooling.py").write_text(
        "import pytest\npytestmark = pytest.mark.tooling\ndef test_t():\n    assert True\n",
        encoding="utf-8",
    )
    (test_root / "test_unit.py").write_text(
        "import pytest\npytestmark = pytest.mark.unit\ndef test_u():\n    assert True\n",
        encoding="utf-8",
    )
    (test_root / "test_native.py").write_text(
        "import pytest\npytestmark = pytest.mark.native\ndef test_n():\n    assert True\n",
        encoding="utf-8",
    )
    (test_root / "test_physics.py").write_text(
        "import pytest\npytestmark = pytest.mark.physics\ndef test_p():\n    assert True\n",
        encoding="utf-8",
    )
    umep_dir = test_root / "native" / "umep"
    umep_dir.mkdir(parents=True, exist_ok=True)
    shutil.copy2(
        TEST_DIR / "native" / "umep" / "conftest.py", umep_dir / "conftest.py"
    )
    (umep_dir / "test_umep_sample.py").write_text(
        "def test_umep():\n    assert True\n",
        encoding="utf-8",
    )

    # Run all marker-expression probes inside one Python subprocess so pytest
    # and conftest dependencies are imported once (keeps call CPU well below 10 s).
    probe_script = (
        "import io, json, sys, contextlib, pytest\n"
        "exprs = json.loads(sys.argv[1])\n"
        "results = {}\n"
        "for expr in exprs:\n"
        "    buf = io.StringIO()\n"
        "    with contextlib.redirect_stdout(buf), contextlib.redirect_stderr(buf):\n"
        "        rc = int(pytest.main(['--collect-only', '-q', '-m', expr, 'test/']))\n"
        "    out = buf.getvalue()\n"
        "    nodes = sorted(line.strip() for line in out.splitlines() if '::' in line)\n"
        "    results[expr] = {'rc': rc, 'nodes': nodes, 'out': out}\n"
        "print(json.dumps(results))\n"
    )
    exprs = [
        "tooling",
        "unit",
        "native",
        "physics",
        "os_compat",
        "qgis and native",
        "api",
    ]
    proc = subprocess.run(
        [sys.executable, "-c", probe_script, json.dumps(exprs)],
        cwd=tmp_path,
        capture_output=True,
        text=True,
        check=False,
    )
    assert proc.returncode == 0, proc.stdout + proc.stderr
    results = json.loads(proc.stdout)

    for expr, expected in (
        ("tooling", ["test/test_tooling.py::test_t"]),
        ("unit", ["test/test_unit.py::test_u"]),
        (
            "native",
            [
                "test/native/umep/test_umep_sample.py::test_umep",
                "test/test_native.py::test_n",
            ],
        ),
        ("physics", ["test/test_physics.py::test_p"]),
        ("os_compat", ["test/native/umep/test_umep_sample.py::test_umep"]),
        ("qgis and native", ["test/native/umep/test_umep_sample.py::test_umep"]),
    ):
        entry = results[expr]
        assert entry["rc"] == 0, f"-m {expr!r} failed:\n{entry['out']}"
        assert entry["nodes"] == expected

    # Retired `api` shim is no longer auto-attached to any item.
    api_entry = results["api"]
    assert api_entry["rc"] == int(pytest.ExitCode.NO_TESTS_COLLECTED), api_entry["out"]
    assert api_entry["nodes"] == []


@pytest.mark.parametrize(
    ("rel_path", "source"),
    [
        (
            "io_tests/test_dailystate_output.py",
            "import pytest\npytestmark = pytest.mark.api\ndef test_retired():\n    assert True\n",
        ),
        (
            "test_unit_with_api.py",
            "import pytest\npytestmark = [pytest.mark.unit, pytest.mark.api]\ndef test_retired():\n    assert True\n",
        ),
    ],
)
def test_marker_hook_rejects_retired_api_marker_on_full_tree(
    tmp_path: Path, rel_path: str, source: str
) -> None:
    """Full-tree collection rejects retired `api` markers even on formerly locked files."""
    test_root = _setup_synthetic_repo(tmp_path, include_lint_script=True)
    target = test_root / rel_path
    target.parent.mkdir(parents=True, exist_ok=True)
    target.write_text(source, encoding="utf-8")

    proc = subprocess.run(
        [sys.executable, "-m", "pytest", "--collect-only", "-q", "test/"],
        cwd=tmp_path,
        capture_output=True,
        text=True,
        check=False,
    )

    combined = proc.stdout + proc.stderr
    assert proc.returncode == pytest.ExitCode.USAGE_ERROR, combined
    assert "retired axis marker" in combined, combined
    assert "test_retired" in combined, combined


def test_marker_hook_stays_out_of_way_for_single_file_run(tmp_path: Path) -> None:
    """Narrow single-file invocations do not trigger full-tree marker lint."""
    # ARRANGE
    test_root = _setup_synthetic_repo(tmp_path)
    (test_root / "test_unmarked.py").write_text(
        "def test_unmarked():\n    assert True\n",
        encoding="utf-8",
    )

    # ACT
    proc = subprocess.run(
        [
            sys.executable,
            "-m",
            "pytest",
            "--collect-only",
            "-q",
            "test/test_unmarked.py",
        ],
        cwd=tmp_path,
        capture_output=True,
        text=True,
        check=False,
    )

    # ASSERT
    assert proc.returncode == 0, proc.stdout + proc.stderr
