"""Tests for scripts/lint/check_test_markers.py (gh#1300, gh#2349)."""

from __future__ import annotations

import errno
import importlib.util
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys

import pytest

pytestmark = [
    pytest.mark.tooling,
    pytest.mark.os_compat,
    pytest.mark.contract("C-TOOLING"),
]

REPO_ROOT = Path(__file__).resolve().parents[2]
SCRIPT_PATH = REPO_ROOT / "scripts" / "lint" / "check_test_markers.py"
SCRIPT_SPEC = importlib.util.spec_from_file_location("check_test_markers", SCRIPT_PATH)
assert SCRIPT_SPEC is not None
assert SCRIPT_SPEC.loader is not None
check_test_markers = importlib.util.module_from_spec(SCRIPT_SPEC)
sys.modules[SCRIPT_SPEC.name] = check_test_markers
SCRIPT_SPEC.loader.exec_module(check_test_markers)

LEGACY_API_TEST_SOURCE = (
    "import pytest\n\npytestmark = pytest.mark.api\n\ndef test_ok():\n    assert True\n"
)

TOOLING_TEST_SOURCE = (
    "import pytest\n\n"
    "pytestmark = pytest.mark.tooling\n\n"
    "def test_ok():\n"
    "    assert True\n"
)

UNIT_TEST_SOURCE = (
    "import pytest\n\n"
    "pytestmark = pytest.mark.unit\n\n"
    "def test_ok():\n"
    "    assert True\n"
)

NATIVE_TEST_SOURCE = (
    "import pytest\n\n"
    "pytestmark = [pytest.mark.native, pytest.mark.e2e]\n\n"
    "def test_ok():\n"
    "    assert True\n"
)

PHYSICS_TEST_SOURCE = (
    "import pytest\n\n"
    "pytestmark = [pytest.mark.physics]\n\n"
    "def test_ok():\n"
    "    assert True\n"
)

# Backward-compatible local fixture alias for lane-coverage tests below.
API_TEST_SOURCE = UNIT_TEST_SOURCE

UNMARKED_TEST_SOURCE = "def test_unmarked():\n    assert True\n"

DEFAULT_MAKEFILE = (
    "TEST_DEFAULT_PATHS := test/tooling test/unit test/native test/physics test/e2e\n"
)


def _make_repo(
    tmp_path: Path,
    files: dict[str, str],
    *,
    makefile: str | None = DEFAULT_MAKEFILE,
) -> Path:
    """Create a synthetic repository layout under ``tmp_path``."""
    tmp_path.mkdir(parents=True, exist_ok=True)
    if makefile is not None:
        (tmp_path / "Makefile").write_text(makefile, encoding="utf-8")
        if makefile is DEFAULT_MAKEFILE:
            for rel_dir in (
                "test/tooling",
                "test/unit",
                "test/native",
                "test/physics",
                "test/e2e",
            ):
                (tmp_path / rel_dir).mkdir(parents=True, exist_ok=True)
    for rel, source in files.items():
        path = tmp_path / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(source, encoding="utf-8")
    return tmp_path


_SYMLINK_UNSUPPORTED_ERRNOS = frozenset({
    errno.EPERM,
    errno.EACCES,
    errno.EOPNOTSUPP,
    getattr(errno, "ENOTSUP", errno.EOPNOTSUPP),
})
_WINERROR_PRIVILEGE_NOT_HELD = 1314


def _create_symlink(
    link: Path,
    target: Path,
    *,
    target_is_directory: bool = False,
) -> None:
    """Create a symlink, skipping only on platform privilege or support limits."""
    try:
        link.symlink_to(target, target_is_directory=target_is_directory)
    except NotImplementedError as exc:
        pytest.skip(f"Symlink creation unsupported on this platform: {exc}")
    except PermissionError as exc:
        pytest.skip(f"Symlink creation requires elevated privileges: {exc}")
    except OSError as exc:
        if (
            exc.errno in _SYMLINK_UNSUPPORTED_ERRNOS
            or getattr(exc, "winerror", None) == _WINERROR_PRIVILEGE_NOT_HELD
        ):
            pytest.skip(f"Symlink creation unavailable on this runner: {exc}")
        raise


def _run(repo_root: Path) -> int:
    return check_test_markers.main(["check_test_markers.py", str(repo_root)])


@pytest.mark.medium
def test_live_repository_passes(capsys) -> None:
    """Live repository tree satisfies marker-axis and lane-coverage checks."""
    rc = _run(REPO_ROOT)
    captured = capsys.readouterr()

    assert rc == 0, captured.err
    assert "[OK]" in captured.out
    assert captured.out.isascii()


@pytest.mark.medium
def test_live_repository_cli_subprocess_passes() -> None:
    """Running the script directly as a subprocess exits 0 on the live repo."""
    proc = subprocess.run(
        [sys.executable, str(SCRIPT_PATH), str(REPO_ROOT)],
        capture_output=True,
        text=True,
        check=False,
    )

    assert proc.returncode == 0, proc.stdout + proc.stderr
    assert "[OK]" in proc.stdout
    assert proc.stdout.isascii()


def test_parse_live_makefile_default_paths_exist() -> None:
    """Every entry parsed from the live Makefile exists under test/."""
    entries = check_test_markers.parse_makefile_test_default_paths(
        REPO_ROOT / "Makefile"
    )

    assert entries
    for entry in entries:
        assert (REPO_ROOT / entry).exists(), f"Missing path from Makefile: {entry}"


@pytest.mark.core
@pytest.mark.skipif(
    shutil.which("make") is None,
    reason="Requires make executable on PATH",
)
def test_makefile_wave3_recipes_use_axis_directories(tmp_path: Path) -> None:
    """Live Makefile test, test-qgis, and test-rss-growth-contract target Wave 3 paths directly."""
    makefile_text = (REPO_ROOT / "Makefile").read_text(encoding="utf-8")
    assert "TEST_WAVE3_DEFAULT_PATHS" not in makefile_text
    assert "test/tooling test/unit test/native test/physics test/e2e" in makefile_text
    assert "test/native/umep" in makefile_text
    assert "test/tooling/test_rss_growth.py" in makefile_text

    repo = tmp_path / "wave3"
    repo.mkdir()
    (repo / "Makefile").write_text(makefile_text, encoding="utf-8")

    test_proc = subprocess.run(
        ["make", "test", "PYTHON=echo"],
        cwd=repo,
        capture_output=True,
        text=True,
        check=False,
    )
    assert test_proc.returncode == 0, test_proc.stderr
    assert (
        "-m pytest test/tooling test/unit test/native test/physics test/e2e "
        "-m not slow and not qgis"
    ) in test_proc.stdout

    qgis_proc = subprocess.run(
        ["make", "test-qgis", "PYTHON=echo"],
        cwd=repo,
        capture_output=True,
        text=True,
        check=False,
    )
    assert qgis_proc.returncode == 0, qgis_proc.stderr
    assert "-m pytest test/native/umep -m qgis and native" in qgis_proc.stdout

    rss_proc = subprocess.run(
        ["make", "test-rss-growth-contract", "PYTHON=echo"],
        cwd=repo,
        capture_output=True,
        text=True,
        check=False,
    )
    assert rss_proc.returncode == 0, rss_proc.stderr
    assert "-m pytest test/tooling/test_rss_growth.py -q" in rss_proc.stdout


def test_default_paths_and_all_peripheral_dirs_pass(tmp_path: Path, capsys) -> None:
    """Files in TEST_DEFAULT_PATHS and PERIPHERAL_TEST_DIRS pass under Wave 3."""
    files: dict[str, str] = {
        "test/tooling/test_tooling_check.py": TOOLING_TEST_SOURCE,
        "test/unit/test_core_unit.py": API_TEST_SOURCE,
        "test/physics/nested/test_deep.py": PHYSICS_TEST_SOURCE,
        "test/native/test_native_only.py": (
            "import pytest\n\npytestmark = [pytest.mark.native]\n\n"
            "def test_ok():\n    assert True\n"
        ),
        "test/e2e/test_cli_e2e.py": NATIVE_TEST_SOURCE,
        # test/native/umep/ picks up `native` automatically via AUTO_APPLIED_DIRS.
        "test/native/umep/test_plugin.py": UNMARKED_TEST_SOURCE,
    }
    repo = _make_repo(tmp_path, files)

    rc = _run(repo)
    captured = capsys.readouterr()

    assert rc == 0, captured.err
    assert "[OK]" in captured.out
    assert "1 files pick up a marker via conftest auto-apply" in captured.out


@pytest.mark.parametrize(
    "orphan_rel",
    [
        "test/orphan_dir/test_stray.py",
        "test/test_stray.py",
        "test/orphan_dir/stray_test.py",
        "test/orphan_dir/Test_example.py",
        "test/orphan_dir/example_TEST.py",
        "test/unit_extra/test_prefix_collision.py",
        "test/fixtures/test_stray_in_fixtures.py",
    ],
)
def test_orphan_test_file_fails_with_diagnostic(
    tmp_path: Path, capsys, orphan_rel: str
) -> None:
    """Any pytest-discoverable file outside covered lanes fails with [X]."""
    repo = _make_repo(
        tmp_path,
        {
            "test/e2e/test_surface.py": NATIVE_TEST_SOURCE,
            "test/unit/test_ok.py": API_TEST_SOURCE,
            orphan_rel: API_TEST_SOURCE,
        },
    )

    rc = _run(repo)
    captured = capsys.readouterr()

    assert rc == 1
    assert "[X]" in captured.err
    assert orphan_rel in captured.err
    assert captured.err.isascii()


def test_non_test_helpers_and_pycache_are_ignored(tmp_path: Path, capsys) -> None:
    """Fixture helpers, uppercase .PY files, and __pycache__ files are ignored."""
    repo = _make_repo(
        tmp_path,
        {
            "test/e2e/test_surface.py": NATIVE_TEST_SOURCE,
            "test/unit/test_ok.py": API_TEST_SOURCE,
            "test/fixtures/helper_module.py": "VALUE = 1\n",
            "test/orphan_dir/test_UPPER.PY": UNMARKED_TEST_SOURCE,
            "test/orphan_dir/__pycache__/test_cached.py": UNMARKED_TEST_SOURCE,
        },
    )

    rc = _run(repo)
    captured = capsys.readouterr()

    assert rc == 0, captured.err
    assert "[OK]" in captured.out


def test_makefile_continuations_comments_append_and_recipes(
    tmp_path: Path, capsys
) -> None:
    """Parser supports line continuations, comments, += and ignores recipes."""
    makefile = (
        "# Comment with TEST_DEFAULT_PATHS := test/ignored\n"
        "dummy: # explanation; avoid $(eval ...) here; FLAG := ignored\n"
        "\tTEST_DEFAULT_PATHS := test/recipe_ignored\n"
        "inline_eq: ; FOO=bar pytest\n"
        "\tTEST_DEFAULT_PATHS := test/recipe_ignored_2\n"
        "inline_prereq: dummy ; VAR := 1\n"
        "\tTEST_DEFAULT_PATHS := test/recipe_ignored_3\n"
        "export:\n"
        "\t@echo target named export\n"
        "vpath : dummy\n"
        "\t@echo target named vpath\n"
        "TEST_DEFAULT_PATHS := \\\n"
        "    test/e2e/test_surface.py \\\n"
        "    test/unit # explanation; avoid $(eval ...) here\n"
        "TEST_DEFAULT_PATHS += test/physics\n"
    )
    repo = _make_repo(
        tmp_path,
        {
            "test/e2e/test_surface.py": NATIVE_TEST_SOURCE,
            "test/unit/test_a.py": API_TEST_SOURCE,
            "test/physics/test_b.py": PHYSICS_TEST_SOURCE,
        },
        makefile=makefile,
    )

    rc = _run(repo)
    captured = capsys.readouterr()

    assert rc == 0, captured.err
    assert "[OK]" in captured.out


@pytest.mark.parametrize(
    ("makefile_content", "expected_fragment"),
    [
        (None, "Makefile not found"),
        ("OTHER_VAR := test/core\n", "TEST_DEFAULT_PATHS assignment not found"),
        ("TEST_DEFAULT_PATHS :=   # nothing listed\n", "TEST_DEFAULT_PATHS is empty"),
        (
            "TEST_DEFAULT_PATHS := $(EXTRA_TESTS)\n",
            "variable reference or expansion is unsupported",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core test/missing_dir\n",
            "test/missing_dir",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core src/supy\n",
            "outside test/",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core ../outside\n",
            "parent traversal",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core\n"
            "ifeq (0,1)\n"
            "TEST_DEFAULT_PATHS += test/stray\n"
            "endif\n",
            "Makefile conditionals are unsupported",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core\n"
            "ifeq (0,1)\n"
            "endif-extra := ignored\n"
            "TEST_DEFAULT_PATHS += test/orphan\n"
            "endif\n",
            "Makefile conditionals are unsupported",
        ),
        (
            "override TEST_DEFAULT_PATHS := test/core\n",
            "unsupported Make construct",
        ),
        (
            "define TEST_DEFAULT_PATHS\ntest/core\nendef\n",
            "Makefile define blocks are unsupported",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core\n"
            "define UNUSED\n"
            "\tendef\n"
            "TEST_DEFAULT_PATHS += test/orphan\n"
            "endef\n",
            "Makefile define blocks are unsupported",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core\nundefine TEST_DEFAULT_PATHS\n",
            "Makefile undefine directives are unsupported",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core\ntest: TEST_DEFAULT_PATHS := test/core\n",
            "Makefile target-specific variable assignments are unsupported",
        ),
        (
            "TEST_DEFAULT_PATHS != echo test/core\n",
            "unsupported Make construct",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core test/orphan\n"
            "TEST_DEFAULT_PATHS :::= test/core\n",
            "unsupported Make construct",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core test/orphan\n"
            "\tTEST_DEFAULT_PATHS := test/core\n",
            "tab-indented construct outside a recipe",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core test/orphan\n"
            "$(eval TEST_DEFAULT_PATHS := test/core)\n",
            "variable reference or expansion is unsupported",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core test/orphan\n"
            "define TRIM\n"
            "TEST_DEFAULT_PATHS := test/core\n"
            "endef\n"
            "$(eval $(TRIM))\n",
            "Makefile define blocks are unsupported",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core test/orphan\n"
            "define TRIM\n"
            "$(eval TEST_DEFAULT_PATHS := test/core)\n"
            "endef\n"
            "UNUSED := $(TRIM)\n",
            "Makefile define blocks are unsupported",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core test/orphan\n"
            "test:\n"
            "\t$(eval TEST_DEFAULT_PATHS := test/core)\n"
            "\tpytest $(TEST_DEFAULT_PATHS)\n",
            "eval/call inside recipe is unsupported",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core test/orphan\n"
            "test:\n"
            "\t$(call eval,TEST_DEFAULT_PATHS := test/core)\n"
            "\tpytest $(TEST_DEFAULT_PATHS)\n",
            "eval/call inside recipe is unsupported",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core test/orphan\n"
            "test: ; # $(eval TEST_DEFAULT_PATHS := test/core)\n"
            "\tpytest $(TEST_DEFAULT_PATHS)\n",
            "eval/call inside inline recipe is unsupported",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core test/orphan\n"
            "UNUSED := \\#$(eval TEST_DEFAULT_PATHS := test/core)\n",
            "variable reference or expansion is unsupported",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core test/orphan\n"
            "test:\n"
            "\t# $(eval TEST_DEFAULT_PATHS := test/core)\n",
            "eval/call inside recipe is unsupported",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core\n"
            " \tifeq (0,1)\n"
            "TEST_DEFAULT_PATHS += test/orphan\n"
            " \tendif\n",
            "Makefile conditionals are unsupported",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core test/orphan\n"
            "suffix := PATHS\n"
            "TEST_DEFAULT_$(suffix) := test/core\n",
            "variable reference or expansion is unsupported",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core test/orphan\n"
            "suffix := PATHS\n"
            "TEST_DEFAULT_$(suffix:X=Y) := test/core\n",
            "variable reference or expansion is unsupported",
        ),
        (
            "TEST_DEFAULT_PATHS := test/aux\n",
            "Windows-reserved path component",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core.\n",
            "Windows-reserved path component",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core test/orphan\n"
            "suffix := PATHS\n"
            "define TEST_DEFAULT_$(suffix)\n"
            "test/core\n"
            "endef\n",
            "Makefile define blocks are unsupported",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core\\extra\n",
            "unsupported path characters",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core; true\n",
            "unsupported path characters",
        ),
        (
            "TEST_DEFAULT_PATHS := test/*\n",
            "unsupported path characters",
        ),
        (
            "include extra.mk\nTEST_DEFAULT_PATHS := test/core\n",
            "Makefile include directives are unsupported",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core test/orphan\n"
            "test: FLAG := literal\n"
            "\tTEST_DEFAULT_PATHS := test/core\n",
            "Makefile target-specific variable assignments are unsupported",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core test/orphan\n"
            "test: FLAG = literal\n"
            "\tTEST_DEFAULT_PATHS := test/core\n",
            "Makefile target-specific variable assignments are unsupported",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core test/orphan\n"
            "test: FLAG += literal\n"
            "\tTEST_DEFAULT_PATHS := test/core\n",
            "Makefile target-specific variable assignments are unsupported",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core test/orphan\n"
            "test: FLAG ?= literal\n"
            "\tTEST_DEFAULT_PATHS := test/core\n",
            "Makefile target-specific variable assignments are unsupported",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core test/orphan\n"
            "test: FLAG ::= literal\n"
            "\tTEST_DEFAULT_PATHS := test/core\n",
            "Makefile target-specific variable assignments are unsupported",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core test/orphan\n"
            "test: FLAG :::= literal\n"
            "\tTEST_DEFAULT_PATHS := test/core\n",
            "Makefile target-specific variable assignments are unsupported",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core test/orphan\n"
            "test: FLAG != echo literal\n"
            "\tTEST_DEFAULT_PATHS := test/core\n",
            "Makefile target-specific variable assignments are unsupported",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core test/orphan\n"
            "test: override FLAG := literal\n"
            "\tTEST_DEFAULT_PATHS := test/core\n",
            "Makefile target-specific variable assignments are unsupported",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core test/orphan\n"
            "test: private FLAG := literal\n"
            "\tTEST_DEFAULT_PATHS := test/core\n",
            "Makefile target-specific variable assignments are unsupported",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core test/orphan\n"
            "test: export FLAG := literal\n"
            "\tTEST_DEFAULT_PATHS := test/core\n",
            "Makefile target-specific variable assignments are unsupported",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core test/orphan\n"
            "%.o: CFLAGS := -O2\n"
            "\tTEST_DEFAULT_PATHS := test/core\n",
            "Makefile target-specific variable assignments are unsupported",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core test/orphan\n"
            "test: FLAG := a ; b\n"
            "\tTEST_DEFAULT_PATHS := test/core\n",
            "Makefile target-specific variable assignments are unsupported",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core test/orphan\n"
            "dummy:\n"
            "\t@echo ok\n"
            "export\n"
            "\tTEST_DEFAULT_PATHS := test/core\n",
            "Makefile export directives are unsupported",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core test/orphan\n"
            "dummy:\n"
            "\t@echo ok\n"
            "export FLAG\n"
            "\tTEST_DEFAULT_PATHS := test/core\n",
            "Makefile export directives are unsupported",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core test/orphan\n"
            "dummy:\n"
            "\t@echo ok\n"
            "override export FLAG := literal\n"
            "\tTEST_DEFAULT_PATHS := test/core\n",
            "Makefile export directives are unsupported",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core test/orphan\n"
            "dummy:\n"
            "\t@echo ok\n"
            "unexport\n"
            "\tTEST_DEFAULT_PATHS := test/core\n",
            "Makefile unexport directives are unsupported",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core test/orphan\n"
            "dummy:\n"
            "\t@echo ok\n"
            "unexport FLAG\n"
            "\tTEST_DEFAULT_PATHS := test/core\n",
            "Makefile unexport directives are unsupported",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core test/orphan\n"
            "dummy:\n"
            "\t@echo ok\n"
            "undefine FLAG\n"
            "\tTEST_DEFAULT_PATHS := test/core\n",
            "Makefile undefine directives are unsupported",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core test/orphan\n"
            "dummy:\n"
            "\t@echo ok\n"
            "override undefine FLAG\n"
            "\tTEST_DEFAULT_PATHS := test/core\n",
            "Makefile undefine directives are unsupported",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core test/orphan\n"
            "dummy:\n"
            "\t@echo ok\n"
            "vpath\n"
            "\tTEST_DEFAULT_PATHS := test/core\n",
            "Makefile vpath directives are unsupported",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core test/orphan\n"
            "dummy:\n"
            "\t@echo ok\n"
            "vpath %.py test/core:test/orphan\n"
            "\tTEST_DEFAULT_PATHS := test/core\n",
            "Makefile vpath directives are unsupported",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core test/orphan\n"
            "dummy:\n"
            "\t@echo ok\n"
            "1FLAG := literal\n"
            "\tTEST_DEFAULT_PATHS := test/core\n",
            "tab-indented construct outside a recipe",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core test/orphan\n"
            "\tdummy:\n"
            "\tTEST_DEFAULT_PATHS := test/core\n",
            "tab-indented construct outside a recipe",
        ),
    ],
)
def test_invalid_makefile_fails_with_diagnostic(
    tmp_path: Path,
    capsys,
    makefile_content: str | None,
    expected_fragment: str,
) -> None:
    """Missing, unparseable, or broken Makefile TEST_DEFAULT_PATHS fails with [X]."""
    files = {
        "test/unit/test_ok.py": API_TEST_SOURCE,
        "src/supy/__init__.py": "",
    }
    repo = _make_repo(tmp_path, files, makefile=makefile_content)

    rc = _run(repo)
    captured = capsys.readouterr()

    assert rc == 1
    assert "[X]" in captured.err
    assert expected_fragment in captured.err
    assert captured.err.isascii()


def test_bare_carriage_return_in_comment_does_not_create_phantom_lane(
    tmp_path: Path, capsys
) -> None:
    """A bare CR inside a Makefile comment stays commented out like GNU Make."""
    repo = _make_repo(
        tmp_path,
        {
            "test/unit/test_ok.py": API_TEST_SOURCE,
            "test/orphan/test_stray.py": API_TEST_SOURCE,
        },
        makefile=None,
    )
    (repo / "Makefile").write_bytes(
        b"TEST_DEFAULT_PATHS := test/unit\n# note\rTEST_DEFAULT_PATHS += test/orphan\n"
    )

    rc = _run(repo)
    captured = capsys.readouterr()

    assert rc == 1
    assert "[X]" in captured.err
    assert "test/orphan/test_stray.py" in captured.err
    assert captured.err.isascii()


def test_bare_carriage_return_at_eof_is_rejected(tmp_path: Path, capsys) -> None:
    """A trailing bare CR without LF is not stripped as CRLF."""
    repo = _make_repo(
        tmp_path,
        {"test/unit/test_ok.py": API_TEST_SOURCE},
        makefile=None,
    )
    (repo / "Makefile").write_bytes(b"TEST_DEFAULT_PATHS := test/unit\r")

    rc = _run(repo)
    captured = capsys.readouterr()

    assert rc == 1
    assert "[X]" in captured.err
    assert "unsupported control character" in captured.err
    assert captured.err.isascii()


@pytest.mark.parametrize(
    ("makefile_content", "expected_fragment"),
    [
        (
            "TEST_DEFAULT_PATHS := test/core\u00a0test/orphan\n",
            "unsupported path characters",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core\\\n\u00a0test/orphan\n",
            "unsupported path characters",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core\x0ctest/orphan\n",
            "unsupported control character",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core\n"
            "\fifeq (0,1)\n"
            "TEST_DEFAULT_PATHS += test/orphan\n"
            "endif\n",
            "unsupported control character",
        ),
        (
            "TEST_DEFAULT_PATHS := test/core\n"
            "\vifeq (0,1)\n"
            "TEST_DEFAULT_PATHS += test/orphan\n"
            "endif\n",
            "unsupported control character",
        ),
    ],
)
def test_non_make_whitespace_and_control_chars_are_rejected(
    tmp_path: Path, capsys, makefile_content: str, expected_fragment: str
) -> None:
    """Unicode NBSP and leading/inline ASCII control chars fail closed."""
    repo = _make_repo(
        tmp_path,
        {
            "test/unit/test_ok.py": API_TEST_SOURCE,
            "test/orphan/test_stray.py": API_TEST_SOURCE,
        },
        makefile=makefile_content,
    )

    rc = _run(repo)
    captured = capsys.readouterr()

    assert rc == 1
    assert "[X]" in captured.err
    assert expected_fragment in captured.err
    assert captured.err.isascii()


def test_trailing_backslash_at_eof_without_newline_is_rejected(
    tmp_path: Path, capsys
) -> None:
    """A backslash at EOF with no following newline is preserved and rejected."""
    repo = _make_repo(
        tmp_path,
        {"test/unit/test_ok.py": API_TEST_SOURCE},
        makefile=None,
    )
    (repo / "Makefile").write_bytes(b"TEST_DEFAULT_PATHS := test/unit\\")

    rc = _run(repo)
    captured = capsys.readouterr()

    assert rc == 1
    assert "[X]" in captured.err
    assert "unsupported path characters" in captured.err
    assert captured.err.isascii()


def _subject_rel_for_source(source: str) -> str:
    """Return a Wave 3 path matching ``source``'s module-level ``pytestmark``."""
    for line in source.splitlines():
        stripped = line.strip()
        if not stripped.startswith("pytestmark"):
            continue
        if "tooling" in stripped:
            return "test/tooling/test_subject.py"
        if "physics" in stripped:
            return "test/physics/test_subject.py"
        if "native" in stripped and "e2e" in stripped:
            return "test/e2e/test_subject.py"
        if "native" in stripped:
            return "test/native/test_subject.py"
        break
    return "test/unit/test_subject.py"


@pytest.mark.parametrize(
    ("source", "should_pass"),
    [
        (TOOLING_TEST_SOURCE, True),
        (UNIT_TEST_SOURCE, True),
        (NATIVE_TEST_SOURCE, True),
        (PHYSICS_TEST_SOURCE, True),
        (
            "import pytest\n"
            'pytestmark = [pytest.mark.tooling, pytest.mark.os_compat, pytest.mark.contract("C-TOOLING")]\n',
            True,
        ),
        (
            "import pytest\npytestmark: object = pytest.mark.physics\n",
            True,
        ),
        (LEGACY_API_TEST_SOURCE, False),
        (
            "import pytest\npytestmark = [pytest.mark.unit, pytest.mark.physics]\n",
            False,
        ),
        (
            "import pytest\npytestmark = [pytest.mark.native, pytest.mark.physics]\n",
            False,
        ),
        (
            "import pytest\npytestmark = [pytest.mark.unit, pytest.mark.api]\n",
            False,
        ),
        (
            "import pytest\n"
            "pytestmark = pytest.mark.unit\n"
            "@pytest.mark.physics\n"
            "def test_conflict():\n    assert True\n",
            False,
        ),
        (
            "import pytest\n"
            "pytestmark = pytest.mark.unit\n"
            "@pytest.mark.api\n"
            "def test_legacy_decorator():\n    assert True\n",
            False,
        ),
        (
            "import pytest\n"
            "pytestmark = pytest.mark.unit\n"
            '@pytest.mark.parametrize("x", [pytest.param(1, marks=pytest.mark.api)])\n'
            "def test_param_retired_api(x):\n    assert x == 1\n",
            False,
        ),
        (
            "import pytest\n"
            "pytestmark = pytest.mark.unit\n"
            "class TestClassRetiredApi:\n"
            "    pytestmark = pytest.mark.api\n"
            "    def test_in_class(self):\n        assert True\n",
            False,
        ),
        (
            "import pytest\n"
            "pytestmark = pytest.mark.unit\n"
            '@pytest.mark.parametrize("x", [pytest.param(1, marks=pytest.mark.physics)])\n'
            "def test_param_conflict(x):\n    assert x == 1\n",
            False,
        ),
        (
            "import pytest\n"
            "pytestmark = pytest.mark.unit\n"
            '@pytest.mark.parametrize(argnames="x", argvalues=[pytest.param(1, marks=pytest.mark.physics)])\n'
            "def test_kw_argvalues_conflict(x):\n    assert x == 1\n",
            False,
        ),
        (
            "import pytest\n"
            "pytestmark = pytest.mark.unit\n"
            '@pytest.mark.parametrize(argnames="x", argvalues=[pytest.param(1, marks=pytest.mark.cfg)])\n'
            "def test_kw_argvalues_orthogonal_ok(x):\n    assert x == 1\n",
            True,
        ),
        (
            "import pytest\n"
            "pytestmark = pytest.mark.unit\n"
            "CASES = [pytest.param(1, marks=pytest.mark.physics)]\n"
            '@pytest.mark.parametrize("x", CASES)\n'
            "def test_indirect_param_conflict(x):\n    assert x == 1\n",
            False,
        ),
        (
            "import pytest\n"
            "pytestmark = pytest.mark.unit\n"
            "class TestClassConflict:\n"
            "    pytestmark = pytest.mark.physics\n"
            "    def test_in_class(self):\n        assert True\n",
            False,
        ),
        (
            "import pytest\n"
            "pytestmark = pytest.mark.unit\n"
            "class TestClassAnnotatedConflict:\n"
            "    pytestmark: object = [pytest.mark.native]\n"
            "    def test_in_class(self):\n        assert True\n",
            False,
        ),
        (
            "import pytest\n"
            "pytestmark = pytest.mark.unit\n"
            "class TestClassOrthogonalOk:\n"
            "    pytestmark = pytest.mark.cfg\n"
            "    def test_in_class(self):\n        assert True\n",
            True,
        ),
        (
            "import pytest\n"
            "pytestmark = [pytest.mark.unit]\n"
            "pytestmark += [pytest.mark.physics]\n"
            "def test_augassign_conflict():\n    assert True\n",
            False,
        ),
        (
            "import pytest\n"
            "OTHER = pytest.mark.physics\n"
            "pytestmark = [pytest.mark.unit, OTHER]\n"
            "def test_dynamic_pytestmark_rejected():\n    assert True\n",
            False,
        ),
        (
            "import pytest\n"
            "OTHER = pytest.mark.physics\n"
            "pytestmark = pytest.mark.unit\n"
            "class TestDynamicClassMark:\n"
            "    pytestmark = OTHER\n"
            "    def test_in_class(self):\n        assert True\n",
            False,
        ),
        (
            "import pytest\n"
            "pytestmark = pytest.mark.unit\n"
            '@getattr(pytest.mark, "physics")\n'
            "def test_dynamic_decorator_rejected():\n    assert True\n",
            False,
        ),
        (
            "import pytest\n"
            "pytestmark = pytest.mark.unit\n"
            'axis = "physics"\n'
            "CASES = [pytest.param(1, marks=getattr(pytest.mark, axis))]\n"
            '@pytest.mark.parametrize("x", CASES)\n'
            "def test_indirect_dynamic_param_rejected(x):\n    assert x == 1\n",
            False,
        ),
        (
            "import pytest\n"
            "pytestmark = [pytest.mark.unit]\n"
            "pytestmark = []\n"
            "def test_reassigned_pytestmark_rejected():\n    assert True\n",
            False,
        ),
        (
            "import pytest\n"
            "pytestmark = [pytest.mark.unit]\n"
            "pytestmark.append(pytest.mark.physics)\n"
            "def test_mutated_pytestmark_rejected():\n    assert True\n",
            False,
        ),
        (
            "import pytest\n"
            "pytestmark = pytest.mark.unit\n"
            "if True:\n"
            "    pytestmark = pytest.mark.physics\n"
            "def test_conditional_pytestmark_rejected():\n    assert True\n",
            False,
        ),
        (
            "import pytest\n"
            "pytestmark = pytest.mark.unit\n"
            "class TestCond:\n"
            "    if True:\n"
            "        pytestmark = pytest.mark.physics\n"
            "    def test_in_class(self):\n        assert True\n",
            False,
        ),
        (
            "import pytest\n"
            "pytestmark = pytest.mark.unit\n"
            '@pytest.mark.parametrize("mark_value", [pytest.mark.physics])\n'
            "def test_marker_object_as_data_ok(mark_value):\n    assert mark_value is not None\n",
            True,
        ),
        (
            "import pytest\n"
            "pytestmark = [pytest.mark.unit]\n"
            "pytestmark, other = [], 0\n"
            "def test_destructured_pytestmark_rejected():\n    assert True\n",
            False,
        ),
        (
            "import pytest\n"
            "pytestmark = [pytest.mark.unit]\n"
            "alias = pytestmark\n"
            "alias.clear()\n"
            "def test_aliased_pytestmark_rejected():\n    assert True\n",
            False,
        ),
        (
            "import pytest\n"
            "pytestmark = pytest.mark.unit\n"
            "MARKS = []\n"
            "MARKS.append(pytest.mark.physics)\n"
            '@pytest.mark.parametrize("x", [pytest.param(1, marks=MARKS)])\n'
            "def test_mutated_module_marks_rejected(x):\n    assert x == 1\n",
            False,
        ),
        (
            "import pytest\n"
            "pytestmark = pytest.mark.unit\n"
            '@getattr(pytest.mark, "physics")()\n'
            "def test_called_dynamic_decorator_rejected():\n    assert True\n",
            False,
        ),
        (
            "import pytest\n"
            "pytestmark = pytest.mark.unit\n"
            "@pytest.mark.physics.with_args()\n"
            "def test_with_args_decorator_conflict_rejected():\n    assert True\n",
            False,
        ),
        (
            "import pytest\n"
            "pytestmark = (pytest.mark.unit,)\n"
            "def test_tuple_pytestmark_rejected():\n    assert True\n",
            False,
        ),
        (
            "import pytest\n"
            "pytestmark = [[pytest.mark.unit]]\n"
            "def test_nested_list_pytestmark_rejected():\n    assert True\n",
            False,
        ),
        (
            "import pytest\n"
            "pytestmark = pytest.mark.unit\n"
            "def render(*, marks):\n    return marks\n"
            'def test_non_param_marks_kw_ok():\n    assert render(marks=["warning"]) == ["warning"]\n',
            True,
        ),
        (UNMARKED_TEST_SOURCE, False),
        (
            "import pytest\npytestmark = pytest.mark.smoke\n",
            False,
        ),
        (
            "import pytest\npytestmark = [pytest.mark.os_compat, pytest.mark.e2e]\n",
            False,
        ),
        ("def broken(:\n", False),
    ],
)
def test_axis_marker_detection(
    tmp_path: Path, capsys, source: str, should_pass: bool
) -> None:
    """Single-axis lint accepts one primary axis and rejects retired api, dual axes, or unmarked files."""
    subject_rel = _subject_rel_for_source(source)
    repo = _make_repo(
        tmp_path,
        {
            "test/e2e/test_surface.py": NATIVE_TEST_SOURCE,
            subject_rel: source,
        },
    )

    rc = _run(repo)
    captured = capsys.readouterr()

    if should_pass:
        assert rc == 0, captured.err
        assert "[OK]" in captured.out
    else:
        assert rc == 1
        assert "[X]" in captured.err
        assert subject_rel in captured.err
        assert captured.err.isascii()


def test_retired_api_shim_and_locked_scaffolding_removed(
    tmp_path: Path, capsys
) -> None:
    """Locked-PR maps and legacy shim constants are removed; every file requires a 4+1 axis."""
    assert not hasattr(check_test_markers, "LOCKED_PR_FILE_AXES")
    assert not hasattr(check_test_markers, "LOCKED_PR_FILE_EXTRA_MARKERS")
    assert not hasattr(check_test_markers, "LEGACY_SHIM_MARKER")
    assert set(check_test_markers.RETIRED_AXIS_MARKERS) == {"api"}

    formerly_locked = "test/physics/test_dailystate_output.py"
    dual_api_physics = (
        "import pytest\n"
        "pytestmark = [pytest.mark.api, pytest.mark.physics]\n"
        "def test_ok():\n    assert True\n"
    )
    for case_name, source, expected_fragment in (
        ("retired_api", LEGACY_API_TEST_SOURCE, "retired axis marker(s) (api)"),
        ("dual_api_physics", dual_api_physics, "retired axis marker(s) (api)"),
        (
            "dual_primary",
            "import pytest\npytestmark = [pytest.mark.unit, pytest.mark.physics]\ndef test_bad():\n    assert True\n",
            "multiple primary axis markers",
        ),
        ("unmarked", UNMARKED_TEST_SOURCE, "missing primary axis marker"),
    ):
        repo = _make_repo(
            tmp_path / case_name,
            {
                "test/e2e/test_surface.py": NATIVE_TEST_SOURCE,
                formerly_locked: source,
            },
            makefile="TEST_DEFAULT_PATHS := test/e2e test/physics\n",
        )
        rc = _run(repo)
        captured = capsys.readouterr()
        assert rc == 1, f"{case_name} unexpectedly passed: {captured.out}"
        assert formerly_locked in captured.err
        assert expected_fragment in captured.err

    valid_repo = _make_repo(
        tmp_path / "valid_physics",
        {
            "test/e2e/test_surface.py": NATIVE_TEST_SOURCE,
            formerly_locked: PHYSICS_TEST_SOURCE,
        },
        makefile="TEST_DEFAULT_PATHS := test/e2e test/physics\n",
    )
    rc = _run(valid_repo)
    captured = capsys.readouterr()
    assert rc == 0, captured.err
    assert "[OK] 2 test files satisfy the single-axis marker contract;" in captured.out
    assert "locked open-PR" not in captured.out


def test_auto_applied_dir_rejects_explicit_axis_or_retired_api(
    tmp_path: Path, capsys
) -> None:
    """Files under test/native/umep/ must not declare explicit axis or retired api markers."""
    repo = _make_repo(
        tmp_path,
        {
            "test/e2e/test_surface.py": NATIVE_TEST_SOURCE,
            "test/native/umep/test_conflict.py": LEGACY_API_TEST_SOURCE,
        },
    )

    rc = _run(repo)
    captured = capsys.readouterr()

    assert rc == 1
    assert "test/native/umep/test_conflict.py" in captured.err
    assert "auto-applied" in captured.err


def test_suffix_test_file_missing_marker_is_caught(tmp_path: Path, capsys) -> None:
    """Files named ``*_test.py`` are also checked for primary axis markers."""
    repo = _make_repo(
        tmp_path,
        {
            "test/unit/test_surface.py": API_TEST_SOURCE,
            "test/unit/sample_test.py": UNMARKED_TEST_SOURCE,
        },
    )

    rc = _run(repo)
    captured = capsys.readouterr()

    assert rc == 1
    assert "[X]" in captured.err
    assert "test/unit/sample_test.py" in captured.err


def test_mixed_case_test_file_missing_marker_is_caught(tmp_path: Path, capsys) -> None:
    """Windows-discoverable mixed-case .py test files are checked for markers."""
    repo = _make_repo(
        tmp_path,
        {
            "test/unit/test_surface.py": API_TEST_SOURCE,
            "test/unit/Test_unmarked.py": UNMARKED_TEST_SOURCE,
        },
    )

    rc = _run(repo)
    captured = capsys.readouterr()

    assert rc == 1
    assert "[X]" in captured.err
    assert "test/unit/Test_unmarked.py" in captured.err
    assert captured.err.isascii()


def test_invalid_utf8_in_auto_applied_dir_reports_read_error(
    tmp_path: Path, capsys
) -> None:
    """Invalid UTF-8 under test/native/umep/ still reports a read error."""
    repo = _make_repo(
        tmp_path,
        {
            "test/unit/test_surface.py": API_TEST_SOURCE,
            "test/unit/test_ok.py": API_TEST_SOURCE,
        },
    )
    bad_umep = repo / "test" / "native" / "umep" / "test_bad.py"
    bad_umep.parent.mkdir(parents=True, exist_ok=True)
    bad_umep.write_bytes(b"\xff\xfeinvalid utf8")

    rc = _run(repo)
    captured = capsys.readouterr()

    assert rc == 1
    assert "[X]" in captured.err
    assert "test/native/umep/test_bad.py" in captured.err
    assert captured.err.isascii()


def test_marker_and_orphan_failures_both_reported(tmp_path: Path, capsys) -> None:
    """A marker failure does not mask an orphan-file failure in the same run."""
    repo = _make_repo(
        tmp_path,
        {
            "test/unit/test_surface.py": API_TEST_SOURCE,
            "test/unit/test_unmarked.py": UNMARKED_TEST_SOURCE,
            "test/orphan_dir/test_stray.py": API_TEST_SOURCE,
        },
    )

    rc = _run(repo)
    captured = capsys.readouterr()

    assert rc == 1
    assert "test/unit/test_unmarked.py" in captured.err
    assert "test/orphan_dir/test_stray.py" in captured.err
    assert captured.err.count("[X]") >= 2


def test_covered_file_symlink_preserves_collection_identity(
    tmp_path: Path, capsys
) -> None:
    """A covered test symlink pointing inside the repo keeps its lane identity."""
    repo = _make_repo(
        tmp_path,
        {
            "test/unit/test_surface.py": API_TEST_SOURCE,
            "test/unit/test_ok.py": API_TEST_SOURCE,
            "test/fixtures/shared_case.py": API_TEST_SOURCE,
        },
    )
    alias = repo / "test" / "unit" / "test_alias.py"
    _create_symlink(alias, repo / "test" / "fixtures" / "shared_case.py")

    rc = _run(repo)
    captured = capsys.readouterr()

    assert rc == 0, captured.err
    assert "[OK]" in captured.out


def test_escaping_file_symlink_reports_structured_error_without_masking(
    tmp_path: Path, capsys
) -> None:
    """An escaping symlink (even to non-UTF-8 bytes) emits [X] without masking."""
    outside_file = tmp_path / "outside_test.py"
    outside_file.write_bytes(b"\xff\xfeinvalid utf8")
    repo = _make_repo(
        tmp_path / "repo",
        {
            "test/unit/test_surface.py": API_TEST_SOURCE,
            "test/unit/test_unmarked.py": UNMARKED_TEST_SOURCE,
        },
    )
    escape_link = repo / "test" / "unit" / "test_escape.py"
    _create_symlink(escape_link, outside_file)

    rc = _run(repo)
    captured = capsys.readouterr()

    assert rc == 1
    assert "escapes repository root" in captured.err
    assert "test/unit/test_escape.py" in captured.err
    assert "test/unit/test_unmarked.py" in captured.err
    assert captured.err.isascii()


def test_invalid_utf8_in_repo_test_file_reports_structured_error(
    tmp_path: Path, capsys
) -> None:
    """An unreadable/non-UTF-8 test file emits [X] without masking orphan errors."""
    repo = _make_repo(
        tmp_path,
        {
            "test/unit/test_surface.py": API_TEST_SOURCE,
            "test/unit/test_ok.py": API_TEST_SOURCE,
            "test/orphan_dir/test_stray.py": API_TEST_SOURCE,
        },
    )
    (repo / "test" / "unit" / "test_bad_utf8.py").write_bytes(b"\xff\xfe\x00")

    rc = _run(repo)
    captured = capsys.readouterr()

    assert rc == 1
    assert "unable to read test files as UTF-8" in captured.err
    assert "test/unit/test_bad_utf8.py" in captured.err
    assert "test/orphan_dir/test_stray.py" in captured.err
    assert captured.err.isascii()


def test_directory_symlink_under_test_is_rejected(tmp_path: Path, capsys) -> None:
    """Directory symlinks under test/ fail closed rather than escaping discovery."""
    external_dir = tmp_path / "external_suite"
    external_dir.mkdir()
    (external_dir / "test_hidden.py").write_text(API_TEST_SOURCE, encoding="utf-8")
    repo = _make_repo(
        tmp_path / "repo",
        {
            "test/unit/test_surface.py": API_TEST_SOURCE,
            "test/unit/test_ok.py": API_TEST_SOURCE,
        },
    )
    linked_dir = repo / "test" / "linked_suite"
    _create_symlink(linked_dir, external_dir, target_is_directory=True)

    rc = _run(repo)
    captured = capsys.readouterr()

    assert rc == 1
    assert "[X]" in captured.err
    assert "unsupported directory symlink" in captured.err
    assert "test/linked_suite" in captured.err
    assert captured.err.isascii()


def test_symlinked_test_root_is_rejected(tmp_path: Path, capsys) -> None:
    """A symlinked test/ root is rejected before traversal."""
    external_test = tmp_path / "external_test"
    (external_test / "unit").mkdir(parents=True)
    (external_test / "unit" / "test_ok.py").write_text(
        API_TEST_SOURCE, encoding="utf-8"
    )
    repo = tmp_path / "repo"
    repo.mkdir()
    (repo / "Makefile").write_text(
        "TEST_DEFAULT_PATHS := test/unit\n", encoding="utf-8"
    )
    _create_symlink(repo / "test", external_test, target_is_directory=True)

    rc = _run(repo)
    captured = capsys.readouterr()

    assert rc == 1
    assert "[X]" in captured.err
    assert "unsupported directory symlink" in captured.err
    assert captured.err.isascii()


def test_nested_define_blocks_are_rejected(tmp_path: Path, capsys) -> None:
    """Makefile define blocks are rejected fail-closed rather than skipped."""
    makefile = (
        "TEST_DEFAULT_PATHS := test/unit\n"
        "define OUTER\n"
        "define INNER\n"
        "unused\n"
        "endef\n"
        "TEST_DEFAULT_PATHS += test/orphan_dir\n"
        "endef\n"
    )
    repo = _make_repo(
        tmp_path,
        {
            "test/unit/test_ok.py": API_TEST_SOURCE,
            "test/orphan_dir/test_stray.py": API_TEST_SOURCE,
        },
        makefile=makefile,
    )

    rc = _run(repo)
    captured = capsys.readouterr()

    assert rc == 1
    assert "[X]" in captured.err
    assert "Makefile define blocks are unsupported" in captured.err


def test_cyclic_symlink_reports_structured_error_without_masking(
    tmp_path: Path, capsys
) -> None:
    """A self-referencing symlink emits [X] without crashing or masking markers."""
    repo = _make_repo(
        tmp_path / "repo",
        {
            "test/unit/test_surface.py": API_TEST_SOURCE,
            "test/unit/test_unmarked.py": UNMARKED_TEST_SOURCE,
        },
    )
    loop_link = repo / "test" / "unit" / "loop"
    _create_symlink(loop_link, loop_link)

    rc = _run(repo)
    captured = capsys.readouterr()

    assert rc == 1
    assert "cyclic or unresolvable symlink" in captured.err
    assert "test/unit/loop" in captured.err
    assert "test/unit/test_unmarked.py" in captured.err
    assert captured.err.isascii()


def test_broken_symlink_reports_structured_error(tmp_path: Path, capsys) -> None:
    """A broken symlink under test/ produces a structured [X] diagnostic."""
    repo = _make_repo(
        tmp_path / "repo",
        {
            "test/unit/test_surface.py": API_TEST_SOURCE,
            "test/unit/test_ok.py": API_TEST_SOURCE,
        },
    )
    broken_link = repo / "test" / "unit" / "test_broken.py"
    _create_symlink(broken_link, repo / "test" / "unit" / "does_not_exist.py")

    rc = _run(repo)
    captured = capsys.readouterr()

    assert rc == 1
    assert "broken symlink under test/" in captured.err
    assert "test/unit/test_broken.py" in captured.err
    assert captured.err.isascii()


def test_form_feed_inside_comment_does_not_split_line(tmp_path: Path, capsys) -> None:
    """Non-Make separators like form-feed stay inside comments."""
    makefile = (
        "TEST_DEFAULT_PATHS := test/unit\n"
        "# note\fTEST_DEFAULT_PATHS += test/orphan_dir\n"
    )
    repo = _make_repo(
        tmp_path,
        {
            "test/unit/test_ok.py": API_TEST_SOURCE,
            "test/orphan_dir/test_stray.py": API_TEST_SOURCE,
        },
        makefile=makefile,
    )

    rc = _run(repo)
    captured = capsys.readouterr()

    assert rc == 1
    assert "[X]" in captured.err
    assert "test/orphan_dir/test_stray.py" in captured.err


def test_standalone_backslash_continuation_preserves_reassignment(
    tmp_path: Path, capsys
) -> None:
    """A standalone backslash joins the following tab-prefixed assignment."""
    makefile = (
        "TEST_DEFAULT_PATHS := test/unit test/orphan_dir\n"
        "dummy:\n"
        "\\\n"
        "\tTEST_DEFAULT_PATHS := test/unit\n"
    )
    repo = _make_repo(
        tmp_path,
        {
            "test/unit/test_ok.py": API_TEST_SOURCE,
            "test/orphan_dir/test_stray.py": API_TEST_SOURCE,
        },
        makefile=makefile,
    )

    rc = _run(repo)
    captured = capsys.readouterr()

    assert rc == 1
    assert "[X]" in captured.err
    assert "test/orphan_dir/test_stray.py" in captured.err


def test_even_trailing_backslashes_do_not_swallow_next_assignment(
    tmp_path: Path, capsys
) -> None:
    """Two trailing backslashes in a comment do not absorb the next assignment."""
    makefile = (
        "TEST_DEFAULT_PATHS := test/unit test/orphan_dir\n"
        "# Two trailing backslashes: \\\\\n"
        "TEST_DEFAULT_PATHS := test/unit\n"
    )
    repo = _make_repo(
        tmp_path,
        {
            "test/unit/test_ok.py": API_TEST_SOURCE,
            "test/orphan_dir/test_stray.py": API_TEST_SOURCE,
        },
        makefile=makefile,
    )

    rc = _run(repo)
    captured = capsys.readouterr()

    assert rc == 1
    assert "[X]" in captured.err
    assert "test/orphan_dir/test_stray.py" in captured.err


def test_non_searchable_default_lane_entry_reports_error_without_masking(
    tmp_path: Path, capsys
) -> None:
    """An inaccessible child explicitly listed in TEST_DEFAULT_PATHS does not crash."""
    if sys.platform == "win32" or (hasattr(os, "geteuid") and os.geteuid() == 0):
        pytest.skip("POSIX non-root directory permissions required for chmod(0o400)")

    repo = _make_repo(
        tmp_path,
        {
            "test/unit/test_unmarked.py": UNMARKED_TEST_SOURCE,
            "test/non_searchable/test_hidden.py": API_TEST_SOURCE,
        },
        makefile=(
            "TEST_DEFAULT_PATHS := test/unit test/non_searchable/test_hidden.py\n"
        ),
    )
    blocked = repo / "test" / "non_searchable"
    blocked.chmod(0o400)
    try:
        rc = _run(repo)
    finally:
        blocked.chmod(0o755)
    captured = capsys.readouterr()

    assert rc == 1
    assert "[X]" in captured.err
    assert "TEST_DEFAULT_PATHS entry cannot be inspected" in captured.err
    assert "test/non_searchable/test_hidden.py" in captured.err
    assert "test/unit/test_unmarked.py" in captured.err
    assert captured.err.isascii()


def test_non_searchable_directory_reports_stat_error_without_masking(
    tmp_path: Path, capsys
) -> None:
    """A 0o400 directory (readable, non-searchable) reports stat errors without masking."""
    if sys.platform == "win32" or (hasattr(os, "geteuid") and os.geteuid() == 0):
        pytest.skip("POSIX non-root directory permissions required for chmod(0o400)")

    repo = _make_repo(
        tmp_path,
        {
            "test/unit/test_surface.py": API_TEST_SOURCE,
            "test/unit/test_unmarked.py": UNMARKED_TEST_SOURCE,
            "test/non_searchable/test_hidden.py": API_TEST_SOURCE,
        },
    )
    blocked = repo / "test" / "non_searchable"
    blocked.chmod(0o400)
    try:
        rc = _run(repo)
    finally:
        blocked.chmod(0o755)
    captured = capsys.readouterr()

    assert rc == 1
    assert "[X]" in captured.err
    assert "unable to stat test entry" in captured.err
    assert "test/non_searchable/test_hidden.py" in captured.err
    assert "test/unit/test_unmarked.py" in captured.err
    assert captured.err.isascii()


def test_unreadable_directory_reports_traversal_error(tmp_path: Path, capsys) -> None:
    """An unreadable directory under test/ fails instead of silently passing."""
    if sys.platform == "win32" or (hasattr(os, "geteuid") and os.geteuid() == 0):
        pytest.skip("POSIX non-root directory permissions required for chmod(0o000)")

    repo = _make_repo(
        tmp_path,
        {
            "test/unit/test_surface.py": API_TEST_SOURCE,
            "test/unit/test_ok.py": API_TEST_SOURCE,
            "test/unreadable_dir/test_hidden.py": UNMARKED_TEST_SOURCE,
        },
    )
    blocked = repo / "test" / "unreadable_dir"
    blocked.chmod(0o000)
    try:
        rc = _run(repo)
    finally:
        blocked.chmod(0o755)
    captured = capsys.readouterr()

    assert rc == 1
    assert "[X]" in captured.err
    assert "unable to traverse test directory" in captured.err
    assert "test/unreadable_dir" in captured.err
    assert captured.err.isascii()


@pytest.mark.skipif(
    sys.platform != "win32",
    reason="Windows directory junctions exist only on Windows",
)
def test_windows_directory_junction_under_test_is_rejected(
    tmp_path: Path, capsys
) -> None:
    """A Windows directory junction under test/ fails closed instead of escaping."""
    external_dir = tmp_path / "external_suite"
    external_dir.mkdir()
    (external_dir / "test_hidden.py").write_text(API_TEST_SOURCE, encoding="utf-8")
    repo = _make_repo(
        tmp_path / "repo",
        {
            "test/unit/test_surface.py": API_TEST_SOURCE,
            "test/unit/test_ok.py": API_TEST_SOURCE,
        },
    )
    junction_dir = repo / "test" / "unit" / "external_junction"
    proc = subprocess.run(
        ["cmd", "/c", "mklink", "/J", str(junction_dir), str(external_dir)],
        capture_output=True,
        text=True,
        check=False,
    )
    if proc.returncode != 0:
        combined = f"{proc.stdout}\n{proc.stderr}"
        lowered = combined.lower()
        if "privilege" in lowered or "access is denied" in lowered:
            pytest.skip(f"mklink /J requires elevated privileges: {combined.strip()}")
        pytest.fail(f"mklink /J failed unexpectedly (rc={proc.returncode}): {combined}")

    rc = _run(repo)
    captured = capsys.readouterr()

    assert rc == 1
    assert "[X]" in captured.err
    assert "unsupported directory symlink or junction" in captured.err
    assert "test/unit/external_junction" in captured.err
    assert captured.err.isascii()


def test_non_ascii_orphan_path_is_escaped_in_diagnostics(
    tmp_path: Path, capsys
) -> None:
    """Diagnostics stay strictly ASCII even when a filename is non-ASCII."""
    orphan_name = "test/orphan_dir/test_caf\u00e9.py"
    repo = _make_repo(
        tmp_path,
        {
            "test/unit/test_surface.py": API_TEST_SOURCE,
            "test/unit/test_ok.py": API_TEST_SOURCE,
            orphan_name: API_TEST_SOURCE,
        },
    )

    rc = _run(repo)
    captured = capsys.readouterr()

    assert rc == 1
    assert "[X]" in captured.err
    assert captured.err.isascii()
    assert "test_caf\\xe9.py" in captured.err


def test_missing_test_dir_fails(tmp_path: Path, capsys) -> None:
    """Repository root without test/ fails with [X]."""
    rc = _run(tmp_path)
    captured = capsys.readouterr()

    assert rc == 1
    assert "[X]" in captured.err


def test_find_orphan_test_files_accepts_custom_makefile_path(tmp_path: Path) -> None:
    """Helper accepts explicit makefile_path and test_root for isolated testing."""
    custom_mk = tmp_path / "alt.mk"
    custom_mk.write_text("TEST_DEFAULT_PATHS := test/unit\n", encoding="utf-8")
    _make_repo(
        tmp_path,
        {
            "test/unit/test_ok.py": API_TEST_SOURCE,
            "test/stray/test_bad.py": API_TEST_SOURCE,
        },
        makefile=None,
    )

    errors, orphans = check_test_markers.find_orphan_test_files(
        tmp_path,
        makefile_path=custom_mk,
        test_root=tmp_path / "test",
    )

    assert errors == []
    assert orphans == ["test/stray/test_bad.py"]


# ---------------------------------------------------------------------------
# Syntactic AST guards (gh#2349, gh#2366)
# ---------------------------------------------------------------------------


@pytest.mark.parametrize(
    ("source", "expected"),
    [
        (
            "import pytest\n"
            "from supy import SUEWSSimulation\n"
            "pytestmark = pytest.mark.physics\n"
            '@pytest.mark.parametrize("x", [1, 2])\n'
            "def test_sd(x):\n"
            "    SUEWSSimulation.from_sample_data()\n",
            {"test/core/test_x.py::test_sd": 1},
        ),
        (
            "import pytest\n"
            "import supy as sp\n"
            "pytestmark = pytest.mark.physics\n"
            '@pytest.mark.parametrize("x", [1, 2])\n'
            "async def test_async_chain(x):\n"
            "    sp.SUEWSSimulation.from_sample_data().run()\n",
            {"test/core/test_x.py::test_async_chain": 2},
        ),
        (
            "import pytest\n"
            "from copy import deepcopy\n"
            "from supy import SUEWSSimulation\n"
            "pytestmark = pytest.mark.physics\n"
            '@pytest.mark.parametrize("x", [1, 2])\n'
            "def test_local_and_deepcopy(x):\n"
            "    obj: SUEWSSimulation = SUEWSSimulation(None)\n"
            "    obj.run()\n"
            "    deepcopy(obj).run()\n",
            {"test/core/test_x.py::test_local_and_deepcopy": 2},
        ),
        (
            "import pytest\n"
            "from supy import SUEWSSimulation\n"
            "pytestmark = pytest.mark.physics\n"
            '@pytest.mark.parametrize("x", [1, 2])\n'
            "class TestParamClass:\n"
            "    def test_m(self, x):\n"
            "        sim = SUEWSSimulation(None)\n"
            "        sim.run()\n",
            {"test/core/test_x.py::TestParamClass.test_m": 1},
        ),
        (
            "import pytest\n"
            "from supy import SUEWSSimulation\n"
            "pytestmark = pytest.mark.physics\n"
            "def _run_helper(s):\n"
            "    s.run()\n"
            '@pytest.mark.parametrize("x", [1, 2])\n'
            "def test_helper_hop(x):\n"
            "    sim = SUEWSSimulation(None)\n"
            "    _run_helper(sim)\n"
            "    _run_helper(s=sim)\n",
            {"test/core/test_x.py::test_helper_hop": 2},
        ),
        (
            "import pytest\n"
            "pytestmark = pytest.mark.physics\n"
            '@pytest.mark.parametrize("x", [1, 2])\n'
            "def test_fixture_sim_run(sim, x):\n"
            "    sim.run()\n",
            {"test/core/test_x.py::test_fixture_sim_run": 1},
        ),
    ],
)
def test_parametrised_simulation_positive_detections(
    source: str, expected: dict[str, int]
) -> None:
    """Parametrised tests invoking from_sample_data or sim.run are flagged."""
    scan = check_test_markers.scan_file_ast_guards("test/core/test_x.py", source)
    assert scan.parametrised_simulation == expected


@pytest.mark.parametrize(
    "source",
    [
        (
            "import pytest\n"
            "from supy import SUEWSSimulation\n"
            "pytestmark = pytest.mark.physics\n"
            "def test_non_parametrised():\n"
            "    SUEWSSimulation.from_sample_data().run()\n"
        ),
        (
            "import pytest\n"
            "from supy import SUEWSSimulation\n"
            "pytestmark = pytest.mark.physics\n"
            '@pytest.fixture(scope="session")\n'
            "def shared_output():\n"
            "    return SUEWSSimulation.from_sample_data().run()\n"
            '@pytest.mark.parametrize("col", ["QH", "QE"])\n'
            "def test_fixture_injected_output(shared_output, col):\n"
            "    assert col in shared_output\n"
        ),
        (
            "import asyncio\n"
            "import asyncio as aio\n"
            "import subprocess\n"
            "from types import SimpleNamespace\n"
            "from unittest.mock import MagicMock\n"
            "from click.testing import CliRunner\n"
            "import pytest\n"
            "pytestmark = pytest.mark.unit\n"
            '@pytest.mark.parametrize("x", [1, 2])\n'
            "def test_non_sim_runs(x):\n"
            '    subprocess.run(["git", "status"], check=False)\n'
            "    asyncio.run(None)\n"
            "    aio.run(None)\n"
            "    runner = CliRunner()\n"
            "    runner.invoke(None, [])\n"
            "    runner.run()\n"
            "    sim = SimpleNamespace(run=lambda: None)\n"
            "    sim.run()\n"
            "    mock_sim = MagicMock()\n"
            "    mock_sim.run()\n"
        ),
        (
            "import pytest\n"
            "from supy import SUEWSSimulation\n"
            "pytestmark = pytest.mark.physics\n"
            '@pytest.mark.parametrize("x", [1, 2])\n'
            "class TestIgnored:\n"
            "    __test__ = False\n"
            "    def test_m(self, x):\n"
            "        SUEWSSimulation.from_sample_data().run()\n"
        ),
    ],
)
def test_parametrised_simulation_negative_non_triggers(source: str) -> None:
    """Non-parametrised tests, fixture outputs, and non-sim .run() do not trigger."""
    scan = check_test_markers.scan_file_ast_guards("test/core/test_x.py", source)
    assert scan.parametrised_simulation == {}


@pytest.mark.parametrize(
    ("source", "expected_cmds"),
    [
        (
            "import subprocess, pytest\n"
            "pytestmark = pytest.mark.native\n"
            'def test_a():\n    subprocess.run(["suews-validate", "cfg.yml"])\n',
            ["suews-validate"],
        ),
        (
            "from subprocess import Popen\nimport pytest\n"
            "pytestmark = pytest.mark.native\n"
            'def test_a():\n    Popen(("suews", "--help"))\n',
            ["suews"],
        ),
        (
            "import subprocess, pytest\n"
            "pytestmark = pytest.mark.native\n"
            'def test_a():\n    subprocess.check_output("suews-convert --help", shell=True)\n',
            ["suews-convert"],
        ),
        (
            "import subprocess, sys, pytest\n"
            "pytestmark = pytest.mark.native\n"
            'def test_a():\n    subprocess.check_call([sys.executable, "-m", "supy", "--help"])\n',
            ["suews"],
        ),
        (
            "import subprocess, pytest\n"
            "pytestmark = pytest.mark.native\n"
            'def test_a():\n    subprocess.run(["python3", "-W", "default", "-m", "suews_mcp"])\n',
            ["suews-mcp"],
        ),
        (
            "import shutil, subprocess, pytest\n"
            "pytestmark = pytest.mark.native\n"
            'CMD = ["suews-schema"]\n'
            "def test_a():\n"
            "    subprocess.run(CMD)\n"
            '    subprocess.run([shutil.which("suews-run"), "--help"])\n',
            ["suews-run", "suews-schema"],
        ),
        (
            "import subprocess, pytest\n"
            "pytestmark = pytest.mark.native\n"
            "def test_a(suews_engine_binary):\n"
            "    subprocess.run([str(suews_engine_binary)])\n"
            '    subprocess.run(resolve_suews_cli_command() + ["--help"])\n',
            ["suews", "suews-engine"],
        ),
        (
            "import subprocess, pytest\n"
            "pytestmark = pytest.mark.native\n"
            "@pytest.fixture\n"
            "def cli_cmd():\n"
            "    return _build_cmd()\n"
            "def _build_cmd():\n"
            '    return resolve_suews_cli_command(route="suews-validate")\n'
            "def _invoke(cmd):\n"
            "    subprocess.run(cmd)\n"
            "def test_a(cli_cmd):\n"
            "    _invoke(cmd=cli_cmd)\n",
            ["suews-validate"],
        ),
        (
            "import subprocess, pytest\n"
            "pytestmark = pytest.mark.native\n"
            '@pytest.mark.parametrize("cli", ["suews", "suews-validate"])\n'
            "def test_a(cli):\n"
            '    subprocess.run([cli, "--help"])\n',
            ["suews", "suews-validate"],
        ),
    ],
)
def test_subprocess_e2e_positive_detections(
    source: str, expected_cmds: list[str]
) -> None:
    """Subprocess SUEWS CLI invocations without @pytest.mark.e2e are flagged."""
    scan = check_test_markers.scan_file_ast_guards("test/core/test_x.py", source)
    assert scan.unmarked_e2e == {"test/core/test_x.py::test_a": expected_cmds}
    assert scan.e2e_command_counts == {}


@pytest.mark.parametrize(
    "source",
    [
        (
            "import subprocess, pytest\n"
            "pytestmark = pytest.mark.tooling\n"
            'def test_git():\n    subprocess.run(["git", "status"])\n'
        ),
        (
            "import subprocess, sys, pytest\n"
            "pytestmark = pytest.mark.tooling\n"
            'def test_pytest():\n    subprocess.run([sys.executable, "-m", "pytest", "--version"])\n'
        ),
        (
            "import subprocess, sys, pytest\n"
            "pytestmark = pytest.mark.tooling\n"
            'def test_dash_c():\n    subprocess.run([sys.executable, "-c", "import supy"])\n'
        ),
    ],
)
def test_subprocess_e2e_negative_non_triggers(source: str) -> None:
    """Non-SUEWS subprocess calls do not require @pytest.mark.e2e."""
    scan = check_test_markers.scan_file_ast_guards("test/core/test_x.py", source)
    assert scan.unmarked_e2e == {}
    assert scan.e2e_command_counts == {}


@pytest.mark.parametrize(
    "source",
    [
        "import subprocess, pytest\n"
        "pytestmark = [pytest.mark.native, pytest.mark.e2e]\n"
        'def test_a():\n    subprocess.run(["suews-validate"])\n',
        "import subprocess, pytest\n"
        "pytestmark = pytest.mark.native\n"
        "class TestCli:\n"
        "    pytestmark = pytest.mark.e2e\n"
        '    def test_a(self):\n        subprocess.run(["suews-validate"])\n',
        "import subprocess, pytest\n"
        "pytestmark = pytest.mark.native\n"
        "@pytest.mark.e2e\n"
        "class TestCli:\n"
        '    def test_a(self):\n        subprocess.run(["suews-validate"])\n',
        "import subprocess, pytest\n"
        "pytestmark = pytest.mark.native\n"
        "@pytest.mark.e2e\n"
        'def test_a():\n    subprocess.run(["suews-validate"])\n',
    ],
)
def test_subprocess_e2e_marker_levels_accepted(source: str) -> None:
    """Module, class, and function e2e markers satisfy the guard."""
    scan = check_test_markers.scan_file_ast_guards("test/core/test_x.py", source)
    assert scan.unmarked_e2e == {}
    assert scan.e2e_command_counts == {"suews-validate": 1}


def test_e2e_command_cap_and_parametrize_counting() -> None:
    """Per-command e2e caps count static parametrize products and dynamic iterables as 1."""
    src_stacked = (
        "import subprocess, pytest\n"
        "pytestmark = [pytest.mark.native, pytest.mark.e2e]\n"
        '@pytest.mark.parametrize("a", [1, 2, 3])\n'
        '@pytest.mark.parametrize("b", [1, 2, 3, 4])\n'
        "def test_many(a, b):\n"
        '    subprocess.run(["suews-validate"])\n'
    )
    scan = check_test_markers.scan_file_ast_guards("test/core/test_c.py", src_stacked)
    assert scan.e2e_command_counts == {"suews-validate": 12}

    empty_base = {
        "schema_version": 1,
        "parametrised_simulation": {},
        "unmarked_e2e": {},
        "e2e_command_caps": {},
    }
    errs = check_test_markers.compare_ast_guards_against_baseline(scan, empty_base)
    assert len(errs) == 1
    assert "e2e_command_cap: `suews-validate` has 12 e2e items (cap 10)" in errs[0]

    # Exact baseline override passes; lower observed or unnecessary <=10 override fails as STALE.
    assert (
        check_test_markers.compare_ast_guards_against_baseline(
            scan, {**empty_base, "e2e_command_caps": {"suews-validate": 12}}
        )
        == []
    )
    stale_errs = check_test_markers.compare_ast_guards_against_baseline(
        scan, {**empty_base, "e2e_command_caps": {"suews-validate": 15}}
    )
    assert any("STALE `suews-validate`" in e for e in stale_errs)

    # Dynamic iterable counts as 1 item under documented syntactic scope.
    src_dynamic = (
        "import subprocess, pytest\n"
        "pytestmark = [pytest.mark.native, pytest.mark.e2e]\n"
        '@pytest.mark.parametrize("i", range(20))\n'
        "def test_dyn(i):\n"
        '    subprocess.run(["suews-validate"])\n'
    )
    dyn_scan = check_test_markers.scan_file_ast_guards(
        "test/core/test_d.py", src_dynamic
    )
    assert dyn_scan.e2e_command_counts == {"suews-validate": 1}
    assert (
        check_test_markers.compare_ast_guards_against_baseline(dyn_scan, empty_base)
        == []
    )
    unnecessary = check_test_markers.compare_ast_guards_against_baseline(
        dyn_scan, {**empty_base, "e2e_command_caps": {"suews-validate": 10}}
    )
    assert any("STALE `suews-validate`" in e for e in unnecessary)


def test_ast_baseline_ratchet_and_update_workflow(tmp_path: Path, capsys) -> None:
    """Monotonic ratchet rejects new, increased, and stale AST debt and updates cleanly."""
    param_src = (
        "import pytest\n"
        "from supy import SUEWSSimulation\n"
        "pytestmark = pytest.mark.physics\n"
        '@pytest.mark.parametrize("x", [1, 2])\n'
        "def test_sim(x):\n"
        "    SUEWSSimulation.from_sample_data()\n"
    )
    e2e_src = (
        "import subprocess, pytest\n"
        "pytestmark = pytest.mark.native\n"
        'def test_cli():\n    subprocess.run(["suews-validate"])\n'
    )
    repo = _make_repo(
        tmp_path,
        {
            "test/e2e/test_surface.py": NATIVE_TEST_SOURCE,
            "test/physics/test_sim.py": param_src,
            "test/native/test_cli.py": e2e_src,
        },
    )

    # Unbaselined violations fail.
    rc = _run(repo)
    err = capsys.readouterr().err
    assert rc == 1
    assert "parametrised_simulation: NEW test/physics/test_sim.py::test_sim" in err
    assert "unmarked_e2e: NEW test/native/test_cli.py::test_cli" in err
    assert err.isascii()

    # --update-ast-baseline writes canonical ASCII baseline; subsequent run passes.
    rc = check_test_markers.main([
        "check_test_markers.py",
        "--update-ast-baseline",
        str(repo),
    ])
    out = capsys.readouterr().out
    assert rc == 0
    assert "[OK] Updated AST guards baseline" in out
    baseline_file = repo / check_test_markers.DEFAULT_AST_BASELINE_REL
    assert baseline_file.is_file()
    raw_text = baseline_file.read_text(encoding="utf-8")
    assert raw_text.isascii()
    assert json.loads(raw_text)["parametrised_simulation"] == {
        "test/physics/test_sim.py::test_sim": 1
    }

    assert _run(repo) == 0
    capsys.readouterr()

    # Increasing call count fails with INCREASED.
    (repo / "test/physics/test_sim.py").write_text(
        param_src + "    SUEWSSimulation.from_sample_data()\n", encoding="utf-8"
    )
    rc = _run(repo)
    err = capsys.readouterr().err
    assert rc == 1
    assert "INCREASED test/physics/test_sim.py::test_sim (1 -> 2)" in err

    # Removing both violations triggers STALE until baseline is refreshed.
    (repo / "test/physics/test_sim.py").write_text(
        PHYSICS_TEST_SOURCE, encoding="utf-8"
    )
    (repo / "test/native/test_cli.py").write_text(
        "import pytest\npytestmark = pytest.mark.native\n"
        "def test_cli():\n    assert True\n",
        encoding="utf-8",
    )
    rc = _run(repo)
    err = capsys.readouterr().err
    assert rc == 1
    assert "parametrised_simulation: STALE test/physics/test_sim.py::test_sim" in err
    assert "unmarked_e2e: STALE test/native/test_cli.py::test_cli" in err

    rc = check_test_markers.main([
        "check_test_markers.py",
        "--update-ast-baseline",
        str(repo),
    ])
    capsys.readouterr()
    assert rc == 0
    assert _run(repo) == 0


@pytest.mark.parametrize(
    ("content", "expected_fragment"),
    [
        ("{not json", "unable to load AST baseline"),
        ('{"schema_version": true}', "expected schema_version 1"),
        ('{"schema_version": 2}', "expected schema_version 1"),
        ('{"schema_version": 1, "bogus": {}}', "unknown baseline keys"),
        (
            '{"schema_version": 1, "parametrised_simulation": {"a": 0}}',
            "invalid parametrised_simulation",
        ),
        (
            '{"schema_version": 1, "unmarked_e2e": {"a": []}}',
            "invalid unmarked_e2e",
        ),
        (
            '{"schema_version": 1, "e2e_command_caps": {"suews": true}}',
            "invalid e2e_command_caps",
        ),
    ],
)
def test_ast_baseline_malformed_json_fails_closed(
    tmp_path: Path, capsys, content: str, expected_fragment: str
) -> None:
    """Malformed or schema-invalid baseline JSON fails closed with [X]."""
    repo = _make_repo(
        tmp_path,
        {
            "test/e2e/test_surface.py": NATIVE_TEST_SOURCE,
            "test/unit/test_ok.py": UNIT_TEST_SOURCE,
        },
    )
    bad_path = tmp_path / "bad_baseline.json"
    bad_path.write_text(content, encoding="utf-8")

    rc = check_test_markers.main([
        "check_test_markers.py",
        "--ast-baseline",
        str(bad_path),
        str(repo),
    ])
    err = capsys.readouterr().err
    assert rc == 1
    assert "[X]" in err
    assert expected_fragment in err
    assert err.isascii()


def test_ast_baseline_missing_explicit_and_update_guardrails(
    tmp_path: Path, capsys
) -> None:
    """Explicit missing baseline, broken-tree update, and escaping symlink fail closed."""
    repo = _make_repo(
        tmp_path / "repo",
        {
            "test/e2e/test_surface.py": NATIVE_TEST_SOURCE,
            "test/unit/test_ok.py": UNIT_TEST_SOURCE,
        },
    )

    # Explicit missing --ast-baseline fails closed.
    rc = check_test_markers.main([
        "check_test_markers.py",
        "--ast-baseline",
        str(tmp_path / "missing.json"),
        str(repo),
    ])
    assert rc == 1
    assert "AST baseline file not found" in capsys.readouterr().err

    # --update-ast-baseline refuses to overwrite when a test file fails lint.
    (repo / "test/unit/test_broken.py").write_text("def broken(:\n", encoding="utf-8")
    rc = check_test_markers.main([
        "check_test_markers.py",
        "--update-ast-baseline",
        str(repo),
    ])
    assert rc == 1
    capsys.readouterr()
    assert not (repo / check_test_markers.DEFAULT_AST_BASELINE_REL).exists()
    (repo / "test/unit/test_broken.py").unlink()

    # Escaping default baseline symlink is rejected on both read and write.
    outside = tmp_path / "outside.json"
    outside.write_text('{"schema_version": 1}\n', encoding="utf-8")
    default_bl = repo / check_test_markers.DEFAULT_AST_BASELINE_REL
    default_bl.parent.mkdir(parents=True, exist_ok=True)
    _create_symlink(default_bl, outside)

    rc = _run(repo)
    assert rc == 1
    assert "escapes repo root" in capsys.readouterr().err

    rc = check_test_markers.main([
        "check_test_markers.py",
        "--update-ast-baseline",
        str(repo),
    ])
    assert rc == 1
    assert "symlink or junction" in capsys.readouterr().err


def test_live_repo_ast_baseline_file_is_valid() -> None:
    """Committed test_ast_guards_baseline.json parses cleanly under schema v1."""
    baseline_path = REPO_ROOT / check_test_markers.DEFAULT_AST_BASELINE_REL
    loaded, errs = check_test_markers.load_ast_guards_baseline(
        baseline_path, repo_root=REPO_ROOT.resolve(), explicit=True
    )
    assert errs == []
    assert loaded["schema_version"] == check_test_markers.AST_BASELINE_SCHEMA_VERSION


def test_local_subprocess_imports_and_helper_bindings() -> None:
    """Local subprocess imports, helper defaults, posonly args, and local returns work."""
    src_local = (
        "import pytest\n"
        "pytestmark = pytest.mark.native\n"
        "def test_local_mod():\n"
        "    import subprocess\n"
        '    subprocess.run(["suews", "--help"])\n'
        "def test_local_from():\n"
        "    from subprocess import run\n"
        '    run(["suews-validate", "cfg.yml"])\n'
    )
    scan_local = check_test_markers.scan_file_ast_guards(
        "test/core/test_loc.py", src_local
    )
    assert scan_local.unmarked_e2e == {
        "test/core/test_loc.py::test_local_mod": ["suews"],
        "test/core/test_loc.py::test_local_from": ["suews-validate"],
    }

    src_helpers = (
        "import subprocess, pytest\n"
        "pytestmark = pytest.mark.native\n"
        'def _invoke_default(cmd=("suews", "--help")):\n'
        "    subprocess.run(cmd)\n"
        "def _invoke_posonly(cmd, /):\n"
        "    subprocess.run(cmd)\n"
        "def _build_local_cmd():\n"
        '    cmd = ["suews-convert", "--help"]\n'
        "    return cmd\n"
        "def test_default():\n"
        "    _invoke_default()\n"
        "def test_posonly():\n"
        '    _invoke_posonly(["suews-run"])\n'
        "def test_local_return():\n"
        "    subprocess.run(_build_local_cmd())\n"
    )
    scan_h = check_test_markers.scan_file_ast_guards("test/core/test_h.py", src_helpers)
    assert scan_h.unmarked_e2e == {
        "test/core/test_h.py::test_default": ["suews"],
        "test/core/test_h.py::test_posonly": ["suews-run"],
        "test/core/test_h.py::test_local_return": ["suews-convert"],
    }


def test_parametrized_cli_column_isolation_and_per_command_counts() -> None:
    """Parametrise preserves column association and counts each command accurately."""
    src_counts = (
        "import subprocess, pytest\n"
        "pytestmark = [pytest.mark.native, pytest.mark.e2e]\n"
        '@pytest.mark.parametrize("cli", ["suews", "suews-validate"])\n'
        '@pytest.mark.parametrize("n", [1, 2, 3, 4, 5, 6])\n'
        "def test_split(cli, n):\n"
        '    subprocess.run([cli, "--help"])\n'
    )
    scan = check_test_markers.scan_file_ast_guards("test/core/test_p.py", src_counts)
    assert scan.e2e_command_counts == {"suews": 6, "suews-validate": 6}

    src_cols = (
        "import subprocess, pytest\n"
        "pytestmark = pytest.mark.tooling\n"
        '@pytest.mark.parametrize("exe,label", [("git", "suews")])\n'
        "def test_col_isolated(exe, label):\n"
        '    subprocess.run([exe, "--version"])\n'
    )
    scan_cols = check_test_markers.scan_file_ast_guards("test/core/test_c.py", src_cols)
    assert scan_cols.unmarked_e2e == {}
    assert scan_cols.e2e_command_counts == {}


def test_sim_helper_posonly_and_mock_exclusion_propagation() -> None:
    """Posonly simulation helpers trigger while MagicMock exclusions propagate."""
    src = (
        "from unittest.mock import MagicMock\n"
        "import pytest\n"
        "from supy import SUEWSSimulation\n"
        "pytestmark = pytest.mark.physics\n"
        "def _exec_posonly(obj, /):\n"
        "    obj.run()\n"
        "def _exec_named(sim):\n"
        "    sim.run()\n"
        '@pytest.mark.parametrize("x", [1, 2])\n'
        "def test_real_posonly(x):\n"
        "    _exec_posonly(SUEWSSimulation(None))\n"
        '@pytest.mark.parametrize("x", [1, 2])\n'
        "def test_mock_helper(x):\n"
        "    sim = MagicMock()\n"
        "    _exec_named(sim)\n"
        "    _exec_named(MagicMock())\n"
    )
    scan = check_test_markers.scan_file_ast_guards("test/core/test_sh.py", src)
    assert scan.parametrised_simulation == {
        "test/core/test_sh.py::test_real_posonly": 1
    }


def test_explicit_ast_baseline_update_still_rejects_symlinks(
    tmp_path: Path, capsys
) -> None:
    """Explicit --ast-baseline --update-ast-baseline refuses to write through symlinks."""
    repo = _make_repo(
        tmp_path / "repo",
        {
            "test/e2e/test_surface.py": NATIVE_TEST_SOURCE,
            "test/unit/test_ok.py": UNIT_TEST_SOURCE,
        },
    )
    outside = tmp_path / "outside.json"
    outside.write_text('{"schema_version": 1}\n', encoding="utf-8")
    link = repo / check_test_markers.DEFAULT_AST_BASELINE_REL
    link.parent.mkdir(parents=True, exist_ok=True)
    _create_symlink(link, outside)

    rc = check_test_markers.main([
        "check_test_markers.py",
        "--ast-baseline",
        str(link),
        "--update-ast-baseline",
        str(repo),
    ])
    err = capsys.readouterr().err
    assert rc == 1
    assert "symlink or junction" in err
    assert outside.read_text(encoding="utf-8") == '{"schema_version": 1}\n'

    # Parent-directory symlink escape is also refused on explicit --ast-baseline writes.
    outside_dir = tmp_path / "outside_dir"
    outside_dir.mkdir()
    outside_target = outside_dir / "baseline.json"
    outside_target.write_text('{"schema_version": 1}\n', encoding="utf-8")
    linked_dir = repo / "linked_parent"
    _create_symlink(linked_dir, outside_dir, target_is_directory=True)

    rc = check_test_markers.main([
        "check_test_markers.py",
        "--ast-baseline",
        str(linked_dir / "baseline.json"),
        "--update-ast-baseline",
        str(repo),
    ])
    err = capsys.readouterr().err
    assert rc == 1
    assert "symlink or junction" in err
    assert outside_target.read_text(encoding="utf-8") == '{"schema_version": 1}\n'


def test_source_order_reassignment_preserves_earlier_violations() -> None:
    """Later local reassignments do not erase earlier SUEWS CLI or sim calls."""
    src_cli = (
        "import subprocess, pytest\n"
        "pytestmark = pytest.mark.native\n"
        "def test_reassign_cli():\n"
        '    cmd = ["suews-validate", "--help"]\n'
        "    subprocess.run(cmd)\n"
        '    cmd = ["git", "--version"]\n'
        "    subprocess.run(cmd)\n"
    )
    scan_cli = check_test_markers.scan_file_ast_guards("test/core/test_r1.py", src_cli)
    assert scan_cli.unmarked_e2e == {
        "test/core/test_r1.py::test_reassign_cli": ["suews-validate"]
    }

    src_sim = (
        "from unittest.mock import Mock\n"
        "import pytest\n"
        "pytestmark = pytest.mark.physics\n"
        '@pytest.mark.parametrize("x", [1, 2])\n'
        "def test_reassign_sim(sim, x):\n"
        "    sim.run()\n"
        "    sim = Mock()\n"
        "    sim.run()\n"
    )
    scan_sim = check_test_markers.scan_file_ast_guards("test/core/test_r2.py", src_sim)
    assert scan_sim.parametrised_simulation == {
        "test/core/test_r2.py::test_reassign_sim": 1
    }


def test_parametrized_multi_column_row_union_and_command_vectors() -> None:
    """Multi-column row union counts accurately and resolves command vectors by executable."""
    src_union = (
        "import subprocess, pytest\n"
        "pytestmark = [pytest.mark.native, pytest.mark.e2e]\n"
        '@pytest.mark.parametrize("a,b", [\n'
        '    ("suews-validate", "git"),\n'
        '    ("git", "suews-validate"),\n'
        "])\n"
        '@pytest.mark.parametrize("n", [1, 2, 3, 4, 5, 6])\n'
        "def test_union(a, b, n):\n"
        '    subprocess.run([a, "--help"])\n'
        '    subprocess.run([b, "--help"])\n'
    )
    scan_u = check_test_markers.scan_file_ast_guards("test/core/test_u.py", src_union)
    assert scan_u.e2e_command_counts == {"suews-validate": 12}

    src_vecs = (
        "import subprocess, pytest\n"
        "pytestmark = pytest.mark.native\n"
        '@pytest.mark.parametrize("cmd", [["git", "branch", "--list", "suews"]])\n'
        "def test_git_with_suews_arg(cmd):\n"
        "    subprocess.run(cmd)\n"
        '@pytest.mark.parametrize("cmd", [["python", "-m", "supy"]])\n'
        "def test_python_module_vec(cmd):\n"
        "    subprocess.run(cmd)\n"
    )
    scan_v = check_test_markers.scan_file_ast_guards("test/core/test_v.py", src_vecs)
    assert scan_v.unmarked_e2e == {
        "test/core/test_v.py::test_python_module_vec": ["suews"]
    }


def test_e2e_decorator_aliases_and_shell_command_argument_paths() -> None:
    """Single-assignment @E2E aliases satisfy e2e and shell args are not executables."""
    src_alias = (
        "import subprocess, pytest\n"
        "pytestmark = pytest.mark.native\n"
        "E2E = pytest.mark.e2e\n"
        "@E2E\n"
        "def test_fn_alias():\n"
        '    subprocess.run(["suews-validate", "--help"])\n'
        "@E2E\n"
        "class TestClsAlias:\n"
        "    def test_m(self):\n"
        '        subprocess.run(["suews-validate", "--help"])\n'
    )
    scan_a = check_test_markers.scan_file_ast_guards("test/core/test_a.py", src_alias)
    assert scan_a.unmarked_e2e == {}
    assert scan_a.e2e_command_counts == {"suews-validate": 2}

    src_shell = (
        "import subprocess, pytest\n"
        "pytestmark = pytest.mark.tooling\n"
        "def test_echo_suews_path():\n"
        '    subprocess.run("echo /tmp/suews", shell=True)\n'
    )
    scan_s = check_test_markers.scan_file_ast_guards("test/core/test_s.py", src_shell)
    assert scan_s.unmarked_e2e == {}
    assert scan_s.e2e_command_counts == {}


def test_helper_scope_isolation_and_engine_name_non_override() -> None:
    """Helpers do not leak caller/shadowed bindings and explicit non-SUEWS returns win."""
    src = (
        "import subprocess, pytest\n"
        "pytestmark = pytest.mark.native\n"
        'cmd = ["suews-validate"]\n'
        "def _invoke(cmd):\n"
        "    subprocess.run(cmd)\n"
        "def engine_build_command():\n"
        '    return ["cargo", "build"]\n'
        "def test_git_shadowed():\n"
        '    cmd = ["suews-validate"]\n'
        '    _invoke(["git", "--version"])\n'
        "def test_cargo_engine_helper():\n"
        "    subprocess.run(engine_build_command())\n"
    )
    scan = check_test_markers.scan_file_ast_guards("test/core/test_iso.py", src)
    assert scan.unmarked_e2e == {}
    assert scan.e2e_command_counts == {}


def test_resolve_cli_keyword_order_and_python_variable_bindings() -> None:
    """resolve_suews_cli_command inspects route keyword and python vars resolve -m supy."""
    src = (
        "import subprocess, sys, pytest\n"
        "pytestmark = pytest.mark.native\n"
        "def test_default_route_with_env():\n"
        '    subprocess.run(resolve_suews_cli_command(env={}) + ["--help"])\n'
        "def test_kw_order():\n"
        '    subprocess.run(resolve_suews_cli_command(env={}, route="suews-validate") + ["--help"])\n'
        "def test_sys_exe_var():\n"
        "    python = sys.executable\n"
        '    subprocess.run([python, "-m", "supy", "--help"])\n'
        "def test_py3_str_var():\n"
        '    py = "python3"\n'
        '    subprocess.run([py, "-m", "suews_mcp"])\n'
    )
    scan = check_test_markers.scan_file_ast_guards("test/core/test_kw.py", src)
    assert scan.unmarked_e2e == {
        "test/core/test_kw.py::test_default_route_with_env": ["suews"],
        "test/core/test_kw.py::test_kw_order": ["suews-validate"],
        "test/core/test_kw.py::test_sys_exe_var": ["suews"],
        "test/core/test_kw.py::test_py3_str_var": ["suews-mcp"],
    }


def test_mutually_exclusive_branches_preserve_sibling_state() -> None:
    """Reassignment in one if-branch does not erase violations in the else-branch."""
    src_cli = (
        "import subprocess, pytest\n"
        "pytestmark = pytest.mark.native\n"
        "def test_branch_cli(flag):\n"
        '    cmd = ["suews-validate"]\n'
        "    if flag:\n"
        '        cmd = ["git"]\n'
        "    else:\n"
        "        subprocess.run(cmd)\n"
    )
    scan_cli = check_test_markers.scan_file_ast_guards("test/core/test_b1.py", src_cli)
    assert scan_cli.unmarked_e2e == {
        "test/core/test_b1.py::test_branch_cli": ["suews-validate"]
    }

    src_sim = (
        "from unittest.mock import Mock\n"
        "import pytest\n"
        "pytestmark = pytest.mark.physics\n"
        '@pytest.mark.parametrize("flag", [True, False])\n'
        "def test_branch_sim(sim, flag):\n"
        "    if flag:\n"
        "        sim = Mock()\n"
        "    else:\n"
        "        sim.run()\n"
    )
    scan_sim = check_test_markers.scan_file_ast_guards("test/core/test_b2.py", src_sim)
    assert scan_sim.parametrised_simulation == {
        "test/core/test_b2.py::test_branch_sim": 1
    }


def test_post_branch_join_empty_prefixes_helper_python_and_deepcopy_mock() -> None:
    """Post-branch joins, empty prefixes, helper interpreter args, and copied mocks work."""
    src_join = (
        "import subprocess, pytest\n"
        "pytestmark = pytest.mark.native\n"
        "def test_branch_assign_then_run(flag):\n"
        '    cmd = ["git"]\n'
        "    if flag:\n"
        '        cmd = ["suews", "--help"]\n'
        "    subprocess.run(cmd)\n"
        "def test_both_branches_clear(flag):\n"
        '    cmd = ["suews", "--help"]\n'
        "    if flag:\n"
        '        cmd = ["git"]\n'
        "    else:\n"
        '        cmd = ["echo", "ok"]\n'
        "    subprocess.run(cmd)\n"
    )
    scan_j = check_test_markers.scan_file_ast_guards("test/core/test_j.py", src_join)
    assert scan_j.unmarked_e2e == {
        "test/core/test_j.py::test_branch_assign_then_run": ["suews"]
    }

    src_prefix = (
        "import subprocess, sys, pytest\n"
        "pytestmark = [pytest.mark.native, pytest.mark.e2e]\n"
        "def _invoke_py(python):\n"
        '    subprocess.run([python, "-m", "supy", "--help"])\n'
        'def _invoke_default_py(python="python3"):\n'
        '    subprocess.run([python, "-m", "suews_mcp"])\n'
        "def test_empty_concat():\n"
        '    subprocess.run([] + ["suews", "--help"])\n'
        "def test_empty_star():\n"
        '    subprocess.run([*[], "suews-validate", "--help"])\n'
        "def test_helper_py():\n"
        "    _invoke_py(sys.executable)\n"
        "def test_helper_default_py():\n"
        "    _invoke_default_py()\n"
    )
    scan_p = check_test_markers.scan_file_ast_guards("test/core/test_pf.py", src_prefix)
    assert scan_p.unmarked_e2e == {}
    assert scan_p.e2e_command_counts == {
        "suews": 2,
        "suews-mcp": 1,
        "suews-validate": 1,
    }

    src_dc_mock = (
        "from copy import deepcopy\n"
        "from types import SimpleNamespace\n"
        "from unittest.mock import Mock\n"
        "import pytest\n"
        "pytestmark = pytest.mark.unit\n"
        '@pytest.mark.parametrize("x", [1, 2])\n'
        "def test_copied_stubs(x):\n"
        "    mock_sim = Mock()\n"
        "    sim = deepcopy(mock_sim)\n"
        "    sim.run()\n"
        "    ns = SimpleNamespace(run=lambda: None)\n"
        "    sim_ns = deepcopy(ns)\n"
        "    sim_ns.run()\n"
    )
    scan_m = check_test_markers.scan_file_ast_guards(
        "test/core/test_dm.py", src_dc_mock
    )
    assert scan_m.parametrised_simulation == {}


def test_helper_module_arg_param_shadowing_and_local_alias_snapshots() -> None:
    """Helper -m args, shadowed test params, and local alias snapshots resolve accurately."""
    src_mod = (
        "import subprocess, sys, pytest\n"
        "pytestmark = pytest.mark.native\n"
        "def _invoke(module):\n"
        '    subprocess.run([sys.executable, "-m", module])\n'
        "def test_helper_mod():\n"
        '    _invoke("supy")\n'
    )
    scan_mod = check_test_markers.scan_file_ast_guards("test/core/test_hm.py", src_mod)
    assert scan_mod.unmarked_e2e == {"test/core/test_hm.py::test_helper_mod": ["suews"]}

    src_shadow_pos = (
        "import subprocess, pytest\n"
        "pytestmark = pytest.mark.native\n"
        'cmd = ["git"]\n'
        '@pytest.mark.parametrize("cmd", [["suews", "--help"]])\n'
        "def test_shadow_suews(cmd):\n"
        "    subprocess.run(cmd)\n"
    )
    scan_sp = check_test_markers.scan_file_ast_guards(
        "test/core/test_sp.py", src_shadow_pos
    )
    assert scan_sp.unmarked_e2e == {
        "test/core/test_sp.py::test_shadow_suews": ["suews"]
    }

    src_shadow_neg = (
        "import subprocess, pytest\n"
        "pytestmark = pytest.mark.native\n"
        'cmd = ["suews"]\n'
        '@pytest.mark.parametrize("cmd", [["git", "--version"]])\n'
        "def test_shadow_git(cmd):\n"
        "    subprocess.run(cmd)\n"
    )
    scan_sn = check_test_markers.scan_file_ast_guards(
        "test/core/test_sn.py", src_shadow_neg
    )
    assert scan_sn.unmarked_e2e == {}

    src_alias = (
        "import subprocess, pytest\n"
        "pytestmark = pytest.mark.native\n"
        "def test_saved_alias():\n"
        '    cmd = ["suews", "--help"]\n'
        "    saved = cmd\n"
        '    cmd = ["git", "--version"]\n'
        "    subprocess.run(saved)\n"
        "def test_saved_git_alias():\n"
        '    cmd = ["git", "--version"]\n'
        "    saved = cmd\n"
        '    cmd = ["suews", "--help"]\n'
        "    subprocess.run(saved)\n"
    )
    scan_al = check_test_markers.scan_file_ast_guards("test/core/test_al.py", src_alias)
    assert scan_al.unmarked_e2e == {"test/core/test_al.py::test_saved_alias": ["suews"]}


def test_inaccessible_ast_baseline_parent_reports_structured_error(
    tmp_path: Path, capsys
) -> None:
    """Inaccessible --ast-baseline parent emits structured [X] without masking markers."""
    if sys.platform == "win32" or (hasattr(os, "geteuid") and os.geteuid() == 0):
        pytest.skip("POSIX non-root directory permissions required for chmod(0o400)")

    repo = _make_repo(
        tmp_path / "repo",
        {
            "test/e2e/test_surface.py": NATIVE_TEST_SOURCE,
            "test/unit/test_unmarked.py": UNMARKED_TEST_SOURCE,
        },
    )
    denied = tmp_path / "denied"
    denied.mkdir()
    bl = denied / "baseline.json"
    bl.write_text('{"schema_version": 1}\n', encoding="utf-8")
    denied.chmod(0o400)
    try:
        rc = check_test_markers.main([
            "check_test_markers.py",
            "--ast-baseline",
            str(bl),
            str(repo),
        ])
    finally:
        denied.chmod(0o755)
    err = capsys.readouterr().err
    assert rc == 1
    assert "unable to load AST baseline" in err
    assert "test/unit/test_unmarked.py" in err
    assert err.isascii()


def test_parametrized_module_names_helper_arg_lists_and_fixture_shadowing() -> None:
    """Parametrised -m names, helper arg lists, and fixture-shadowing params work."""
    src_mod_unmarked = (
        "import pytest, subprocess, sys\n"
        "pytestmark = pytest.mark.native\n"
        '@pytest.mark.parametrize("module", ["supy", "suews_mcp"])\n'
        "def test_cli(module):\n"
        '    subprocess.run([sys.executable, "-m", module])\n'
    )
    scan_mu = check_test_markers.scan_file_ast_guards(
        "test/core/test_mu.py", src_mod_unmarked
    )
    assert scan_mu.unmarked_e2e == {
        "test/core/test_mu.py::test_cli": ["suews", "suews-mcp"]
    }

    src_mod_cap = (
        "import pytest, subprocess, sys\n"
        "pytestmark = [pytest.mark.native, pytest.mark.e2e]\n"
        '@pytest.mark.parametrize("module", ['
        + ", ".join('"supy"' for _ in range(11))
        + "])\n"
        "def test_cap(module):\n"
        '    subprocess.run([sys.executable, "-m", module])\n'
    )
    scan_mc = check_test_markers.scan_file_ast_guards(
        "test/core/test_mc.py", src_mod_cap
    )
    assert scan_mc.e2e_command_counts == {"suews": 11}
    cap_errs = check_test_markers.compare_ast_guards_against_baseline(
        scan_mc,
        {
            "schema_version": 1,
            "parametrised_simulation": {},
            "unmarked_e2e": {},
            "e2e_command_caps": {},
        },
    )
    assert any(
        "e2e_command_cap: `suews` has 11 e2e items (cap 10)" in e for e in cap_errs
    )

    src_helper_list = (
        "import pytest, subprocess, sys\n"
        "pytestmark = pytest.mark.native\n"
        "def _invoke(args):\n"
        "    subprocess.run([sys.executable, *args])\n"
        "def test_cli():\n"
        '    _invoke(["-m", "supy"])\n'
    )
    scan_hl = check_test_markers.scan_file_ast_guards(
        "test/core/test_hl.py", src_helper_list
    )
    assert scan_hl.unmarked_e2e == {"test/core/test_hl.py::test_cli": ["suews"]}

    src_fix_shadow = (
        "import pytest, subprocess\n"
        "pytestmark = pytest.mark.tooling\n"
        "@pytest.fixture\n"
        "def cmd():\n"
        '    return ["suews"]\n'
        '@pytest.mark.parametrize("cmd", [["git", "--version"]])\n'
        "def test_cli(cmd):\n"
        "    subprocess.run(cmd)\n"
    )
    scan_fs = check_test_markers.scan_file_ast_guards(
        "test/core/test_fs.py", src_fix_shadow
    )
    assert scan_fs.unmarked_e2e == {}
    assert scan_fs.e2e_command_counts == {}


def test_joint_param_rows_try_except_branches_and_list_element_snapshots() -> None:
    """Joint multi-column rows, try/except merges, and list-element snapshots work."""
    src_joint = (
        "import pytest, subprocess\n"
        "pytestmark = pytest.mark.native\n"
        '@pytest.mark.parametrize("exe,module", [("python3", "supy")])\n'
        "def test_joint(exe, module):\n"
        '    subprocess.run([exe, "-m", module])\n'
    )
    scan_j = check_test_markers.scan_file_ast_guards("test/core/test_jt.py", src_joint)
    assert scan_j.unmarked_e2e == {"test/core/test_jt.py::test_joint": ["suews"]}

    src_try = (
        "from pathlib import Path\n"
        "from unittest.mock import Mock\n"
        "import pytest, subprocess\n"
        "from supy import SUEWSSimulation\n"
        "pytestmark = pytest.mark.physics\n"
        "def test_try_cli():\n"
        "    try:\n"
        '        Path("optional.txt").read_text(encoding="utf-8")\n'
        '        cmd = ["suews", "--help"]\n'
        "    except OSError:\n"
        '        cmd = ["git", "--version"]\n'
        "    subprocess.run(cmd)\n"
        '@pytest.mark.parametrize("x", [1, 2])\n'
        "def test_try_sim(x):\n"
        "    try:\n"
        "        sim = SUEWSSimulation(None)\n"
        "    except OSError:\n"
        "        sim = Mock()\n"
        "    sim.run()\n"
    )
    scan_t = check_test_markers.scan_file_ast_guards("test/core/test_tr.py", src_try)
    assert scan_t.unmarked_e2e == {"test/core/test_tr.py::test_try_cli": ["suews"]}
    assert scan_t.parametrised_simulation == {"test/core/test_tr.py::test_try_sim": 1}

    src_snap = (
        "import pytest, subprocess\n"
        "pytestmark = pytest.mark.tooling\n"
        "def test_list_snapshot():\n"
        '    exe = "git"\n'
        '    cmd = [exe, "--version"]\n'
        '    exe = "suews"\n'
        "    subprocess.run(cmd)\n"
    )
    scan_s = check_test_markers.scan_file_ast_guards("test/core/test_ls.py", src_snap)
    assert scan_s.unmarked_e2e == {}
    assert scan_s.e2e_command_counts == {}


def test_stacked_parametrize_dims_module_stubs_and_ascii_cli_usage(
    capsys: pytest.CaptureFixture[str],
) -> None:
    """Stacked parametrize dims, module-level stubs, and ASCII CLI errors work."""
    src_stacked_e2e = (
        "import pytest, subprocess\n"
        "pytestmark = [pytest.mark.native, pytest.mark.e2e]\n"
        '@pytest.mark.parametrize("exe", ["python", "python3"])\n'
        '@pytest.mark.parametrize("module", ["supy"] * 1)\n'
        "def test_lit_mul_ignored(exe, module):\n"
        "    pass\n"
        '@pytest.mark.parametrize("exe", ["python", "python3"])\n'
        '@pytest.mark.parametrize("module", [\n'
        '    "supy", "supy", "supy", "supy", "supy", "supy",\n'
        "])\n"
        "def test_cli(exe, module):\n"
        '    subprocess.run([exe, "-m", module])\n'
    )
    scan_e2e = check_test_markers.scan_file_ast_guards(
        "test/core/test_stacked.py", src_stacked_e2e
    )
    assert scan_e2e.unmarked_e2e == {}
    assert scan_e2e.e2e_command_counts == {"suews": 12}

    src_stacked_unmarked = src_stacked_e2e.replace(
        "[pytest.mark.native, pytest.mark.e2e]", "pytest.mark.native"
    )
    scan_un = check_test_markers.scan_file_ast_guards(
        "test/core/test_stacked.py", src_stacked_unmarked
    )
    assert scan_un.unmarked_e2e == {"test/core/test_stacked.py::test_cli": ["suews"]}

    src_mod_stub = (
        "import pytest\n"
        "from types import SimpleNamespace\n"
        "pytestmark = pytest.mark.unit\n"
        "sim = SimpleNamespace(run=lambda: None)\n"
        '@pytest.mark.parametrize("x", [1, 2])\n'
        "def test_mod_stub(x):\n"
        "    sim.run()\n"
        '@pytest.mark.parametrize("x", [1, 2])\n'
        "def test_param_shadows_mod_stub(sim, x):\n"
        "    sim.run()\n"
        '@pytest.mark.parametrize("x", [1, 2])\n'
        "def test_local_rebind_shadows_mod_stub(x):\n"
        "    sim = make_real_sim()\n"
        "    sim.run()\n"
    )
    scan_ms = check_test_markers.scan_file_ast_guards(
        "test/core/test_mod_stub.py", src_mod_stub
    )
    assert scan_ms.parametrised_simulation == {
        "test/core/test_mod_stub.py::test_param_shadows_mod_stub": 1,
        "test/core/test_mod_stub.py::test_local_rebind_shadows_mod_stub": 1,
    }

    with pytest.raises(SystemExit) as exc_info:
        check_test_markers.main(["check_test_markers.py", "--bad-\u00e9-flag"])
    assert exc_info.value.code == 2
    err_out = capsys.readouterr().err
    assert err_out.isascii()
    assert "--bad-\\xe9-flag" in err_out


def test_stacked_parametrize_canonical_collapse_and_combo_bound(
    tmp_path: Path,
) -> None:
    """Large literal tables collapse canonically; >256 canonical combos fail closed."""
    rows_lit = ", ".join(f'("supy", "case_{i}")' for i in range(129))
    src_collapse = (
        "import pytest, subprocess\n"
        "pytestmark = [pytest.mark.native, pytest.mark.e2e]\n"
        '@pytest.mark.parametrize("exe", ["python", "python3"])\n'
        f'@pytest.mark.parametrize("module,case", [{rows_lit}])\n'
        "def test_many_cases(exe, module, case):\n"
        "    assert case\n"
        '    subprocess.run([exe, "-m", module, "--help"])\n'
    )
    scan_ok = check_test_markers.scan_file_ast_guards(
        "test/core/test_many.py", src_collapse
    )
    assert scan_ok.scan_errors == []
    assert scan_ok.e2e_command_counts == {"suews": 258}
    scan_unm = check_test_markers.scan_file_ast_guards(
        "test/core/test_many.py",
        src_collapse.replace(
            "[pytest.mark.native, pytest.mark.e2e]", "pytest.mark.native"
        ),
    )
    assert scan_unm.scan_errors == []
    assert scan_unm.unmarked_e2e == {
        "test/core/test_many.py::test_many_cases": ["suews"]
    }

    decs = "\n".join(
        f'@pytest.mark.parametrize("p{i}", ["suews", "git"])' for i in range(9)
    )
    args = ", ".join(f"p{i}" for i in range(9))
    body_refs = "\n".join(f"    subprocess.run([p{i}, '--help'])" for i in range(9))
    src_over = (
        "import pytest, subprocess\n"
        "pytestmark = [pytest.mark.native, pytest.mark.e2e]\n"
        f"{decs}\n"
        f"def test_over_bound({args}):\n"
        f"{body_refs}\n"
    )
    scan_over = check_test_markers.scan_file_ast_guards(
        "test/core/test_over.py", src_over
    )
    assert len(scan_over.scan_errors) == 1
    assert "e2e_param_limit:" in scan_over.scan_errors[0]
    assert "(512)" in scan_over.scan_errors[0]
    errs = check_test_markers.compare_ast_guards_against_baseline(
        scan_over,
        {
            "schema_version": 1,
            "parametrised_simulation": {},
            "unmarked_e2e": {},
            "e2e_command_caps": {},
        },
    )
    assert any("e2e_param_limit:" in e for e in errs)

    _make_repo(tmp_path, {"test/e2e/test_over.py": src_over})
    baseline_path = tmp_path / "scripts/lint/test_ast_guards_baseline.json"
    assert (
        check_test_markers.main([
            "check_test_markers.py",
            str(tmp_path),
            "--update-ast-baseline",
        ])
        == 1
    )
    assert not baseline_path.exists()


def test_single_column_tuple_and_trailing_comma_argnames() -> None:
    """Single-column tuple/list/trailing-comma argnames unpack row tuples per pytest."""
    src_unmarked = (
        "import pytest, subprocess, sys\n"
        "pytestmark = pytest.mark.native\n"
        '@pytest.mark.parametrize(("module",), [("supy",), ("suews_mcp",)])\n'
        "def test_tuple_argname(module):\n"
        '    subprocess.run([sys.executable, "-m", module])\n'
        '@pytest.mark.parametrize(["module"], [("supy",), pytest.param("suews_mcp")])\n'
        "def test_list_argname(module):\n"
        '    subprocess.run([sys.executable, "-m", module])\n'
        '@pytest.mark.parametrize("module,", [("supy",)])\n'
        "def test_trailing_comma(module):\n"
        '    subprocess.run([sys.executable, "-m", module])\n'
    )
    scan_u = check_test_markers.scan_file_ast_guards(
        "test/core/test_argnames.py", src_unmarked
    )
    assert scan_u.unmarked_e2e == {
        "test/core/test_argnames.py::test_tuple_argname": ["suews", "suews-mcp"],
        "test/core/test_argnames.py::test_list_argname": ["suews", "suews-mcp"],
        "test/core/test_argnames.py::test_trailing_comma": ["suews"],
    }

    src_e2e = src_unmarked.replace(
        "pytest.mark.native", "[pytest.mark.native, pytest.mark.e2e]"
    )
    scan_m = check_test_markers.scan_file_ast_guards(
        "test/core/test_argnames.py", src_e2e
    )
    assert scan_m.unmarked_e2e == {}
    assert scan_m.e2e_command_counts == {"suews": 3, "suews-mcp": 2}


def test_helper_varargs_and_non_subprocess_param_limit_exclusion() -> None:
    """1-hop *args helpers bind literals, and non-subprocess tests skip combo cap."""
    src_varargs = (
        "import pytest, subprocess, sys\n"
        "pytestmark = pytest.mark.native\n"
        "def _invoke(*args):\n"
        "    subprocess.run(args)\n"
        "def _invoke_py(*args):\n"
        "    subprocess.run([sys.executable, *args])\n"
        "def test_suews():\n"
        '    _invoke("suews", "--help")\n'
        "def test_py_mod():\n"
        '    _invoke_py("-m", "supy")\n'
        "def test_non_suews():\n"
        '    _invoke("git", "--version")\n'
    )
    scan_v = check_test_markers.scan_file_ast_guards(
        "test/core/test_varargs.py", src_varargs
    )
    assert scan_v.unmarked_e2e == {
        "test/core/test_varargs.py::test_suews": ["suews"],
        "test/core/test_varargs.py::test_py_mod": ["suews"],
    }
    scan_ve = check_test_markers.scan_file_ast_guards(
        "test/core/test_varargs.py",
        src_varargs.replace(
            "pytest.mark.native", "[pytest.mark.native, pytest.mark.e2e]"
        ),
    )
    assert scan_ve.unmarked_e2e == {}
    assert scan_ve.e2e_command_counts == {"suews": 2}

    decs = "\n".join(
        f'@pytest.mark.parametrize("p{i}", ["suews", "git"])' for i in range(9)
    )
    args = ", ".join(f"p{i}" for i in range(9))
    src_no_subproc = (
        "import pytest, subprocess\n"
        "pytestmark = pytest.mark.unit\n"
        f"{decs}\n"
        f"def test_no_subproc({args}):\n"
        f"    assert ({args})\n"
    )
    scan_ns = check_test_markers.scan_file_ast_guards(
        "test/core/test_no_sub.py", src_no_subproc
    )
    assert scan_ns.scan_errors == []
    assert scan_ns.unmarked_e2e == {}
    assert scan_ns.e2e_command_counts == {}


@pytest.mark.core
def test_main_enforces_wave3_directory_bijection_unconditionally(
    tmp_path: Path, capsys
) -> None:
    """check_test_markers.main() unconditionally enforces Wave 3 axis/e2e bijection."""
    makefile = (
        "TEST_DEFAULT_PATHS := test/tooling test/unit test/native test/physics test/e2e\n"
    )
    repo_bad = _make_repo(
        tmp_path / "bad_axis",
        {
            "test/unit/test_wrong_dir.py": (
                "import pytest\npytestmark = pytest.mark.physics\ndef test_a(): pass\n"
            ),
        },
        makefile=makefile,
    )
    assert _run(repo_bad) == 1
    assert "expects 'test/physics/'" in capsys.readouterr().err

    repo_e2e = _make_repo(
        tmp_path / "bad_e2e",
        {
            "test/native/test_cli_wrong.py": (
                "import pytest\n"
                "pytestmark = [pytest.mark.native, pytest.mark.e2e]\n"
                "def test_cli(): pass\n"
            ),
        },
        makefile=makefile,
    )
    assert _run(repo_e2e) == 1
    assert "expects 'test/e2e/'" in capsys.readouterr().err

    repo_legacy = _make_repo(
        tmp_path / "legacy_subdir",
        {
            "test/core/test_legacy.py": (
                "import pytest\npytestmark = pytest.mark.unit\ndef test_leg(): pass\n"
            ),
        },
        makefile="TEST_DEFAULT_PATHS := test/core\n",
    )
    assert _run(repo_legacy) == 1
    assert "expects 'test/unit/'" in capsys.readouterr().err

    repo_ok = _make_repo(
        tmp_path / "ok_wave3",
        {
            "test/tooling/test_t.py": "import pytest\npytestmark = pytest.mark.tooling\ndef test_t(): pass\n",
            "test/unit/test_u.py": "import pytest\npytestmark = pytest.mark.unit\ndef test_u(): pass\n",
            "test/native/test_n.py": "import pytest\npytestmark = pytest.mark.native\ndef test_n(): pass\n",
            "test/native/umep/test_q.py": "def test_q(): pass\n",
            "test/physics/test_p.py": "import pytest\npytestmark = pytest.mark.physics\ndef test_p(): pass\n",
            "test/e2e/test_e.py": "import pytest\npytestmark = [pytest.mark.unit, pytest.mark.e2e]\ndef test_e(): pass\n",
        },
        makefile=makefile,
    )
    assert _run(repo_ok) == 0, capsys.readouterr().err


@pytest.mark.parametrize(
    ("script_rel", "has_help"),
    [
        ("scripts/lint/check_cost_markers.py", True),
        ("scripts/lint/check_test_duration.py", True),
        ("scripts/lint/check_test_markers.py", True),
        ("scripts/lint/check_physics_tier_delta.py", False),
        ("scripts/lint/check_test_debt.py", True),
    ],
)
def test_lint_scripts_load_without_test_layout_paths(
    tmp_path: Path, script_rel: str, has_help: bool
) -> None:
    """Lint scripts run standalone without scripts/suews/test_layout_paths.py (#2368)."""
    isolated = tmp_path / "isolated_lint"
    target = isolated / script_rel
    target.parent.mkdir(parents=True, exist_ok=True)
    target.write_text(
        (REPO_ROOT / script_rel).read_text(encoding="utf-8"), encoding="utf-8"
    )
    if script_rel == "scripts/lint/check_test_duration.py":
        cm = isolated / "scripts/lint/check_cost_markers.py"
        cm.write_text(
            (REPO_ROOT / "scripts/lint/check_cost_markers.py").read_text(
                encoding="utf-8"
            ),
            encoding="utf-8",
        )
    env = {k: v for k, v in os.environ.items() if k != "PYTHONPATH"}
    cmd = (
        [sys.executable, str(target), "--help"]
        if has_help
        else [
            sys.executable,
            "-c",
            (
                "import importlib.util, sys; "
                f"spec = importlib.util.spec_from_file_location('mod', {str(target)!r}); "
                "mod = importlib.util.module_from_spec(spec); "
                "sys.modules['mod'] = mod; "
                "spec.loader.exec_module(mod)"
            ),
        ]
    )
    proc = subprocess.run(
        cmd,
        cwd=isolated,
        env=env,
        capture_output=True,
        text=True,
        check=False,
    )
    assert proc.returncode == 0, proc.stdout + proc.stderr


@pytest.mark.core
def test_wave3_bijection_helpers_validate_axes_and_paths() -> None:
    """Wave 3 bijection helpers validate primary axes, e2e routing, and path diagnostics."""
    assert check_test_markers.expected_wave3_dir("unit") == "test/unit"
    assert check_test_markers.expected_wave3_dir("native", is_e2e=True) == "test/e2e"
    assert (
        check_test_markers.check_wave3_directory_bijection(
            "test/unit/test_schema.py", "unit"
        )
        is None
    )
    assert (
        check_test_markers.check_wave3_directory_bijection(
            "test/native/umep/test_plugin.py", "native"
        )
        is None
    )
    assert (
        check_test_markers.check_wave3_directory_bijection(
            "test/e2e/test_cli.py", "native", is_e2e=True
        )
        is None
    )
    mismatch = check_test_markers.check_wave3_directory_bijection(
        "test/core/test_schema.py", "unit"
    )
    assert mismatch is not None
    assert "test/unit/" in mismatch

    e2e_mismatch = check_test_markers.check_wave3_directory_bijection(
        "test/native/test_cli.py", "native", is_e2e=True
    )
    assert e2e_mismatch is not None
    assert "test/e2e/" in e2e_mismatch

    with pytest.raises(ValueError, match="unknown primary axis"):
        check_test_markers.expected_wave3_dir("api")
