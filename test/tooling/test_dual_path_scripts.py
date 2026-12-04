"""Unit tests for dual-path (legacy + Wave 3) support in lint/CI scripts and Makefile."""

from __future__ import annotations

import json
import os
from pathlib import Path
import shutil
import subprocess
import sys

import pytest

REPO_ROOT = Path(__file__).resolve().parents[2]
if str(REPO_ROOT) not in sys.path:
    sys.path.insert(0, str(REPO_ROOT))

from scripts.lint import (  # ruff: ignore[module-import-not-at-top-of-file]
    check_cost_markers,
    check_physics_tier_delta,
    check_test_contracts,
    check_test_debt,
    check_test_duration,
    check_test_markers,
)
from scripts.suews import (  # ruff: ignore[module-import-not-at-top-of-file]
    check_core_guard,
    run_optional_extras_tests,
    test_layout_paths,
    tolerance_spread,
)

pytestmark = [pytest.mark.tooling, pytest.mark.contract("C-TOOLING")]


# ---------------------------------------------------------------------------
# scripts/suews/test_layout_paths.py
# ---------------------------------------------------------------------------


@pytest.mark.smoke
@pytest.mark.core
def test_layout_path_classification_and_cross_layout_pairs() -> None:
    """Legacy and Wave 3 paths classify cleanly and shared physics needs provenance."""
    assert test_layout_paths.is_legacy_test_path("test/test_api_surface.py")
    assert test_layout_paths.is_legacy_test_path("test/core/test_a.py")
    assert test_layout_paths.is_legacy_test_path("test/data_model/test_b.py")
    assert test_layout_paths.is_legacy_test_path("test/umep/test_c.py")
    assert not test_layout_paths.is_legacy_test_path("test/unit/test_a.py")
    assert not test_layout_paths.is_legacy_test_path("test/fixtures/test_a.py")
    assert not test_layout_paths.is_legacy_test_path("test/../core/test_a.py")

    assert test_layout_paths.is_wave3_test_path("test/tooling/test_a.py")
    assert test_layout_paths.is_wave3_test_path("test/unit/test_a.py")
    assert test_layout_paths.is_wave3_test_path("test/native/umep/test_c.py")
    assert test_layout_paths.is_wave3_test_path("test/physics/test_p.py")
    assert test_layout_paths.is_wave3_test_path("test/e2e/test_cli.py")
    assert not test_layout_paths.is_wave3_test_path("test/core/test_a.py")
    assert not test_layout_paths.is_wave3_test_path("test/test_api_surface.py")

    # Strictly disjoint legacy-only <-> Wave 3-only transitions always match.
    assert test_layout_paths.is_cross_layout_pair(
        "test/core/test_a.py", "test/unit/test_a.py"
    )
    assert test_layout_paths.is_cross_layout_pair(
        "test/test_api_surface.py", "test/native/test_api_surface.py"
    )
    assert test_layout_paths.is_cross_layout_pair(
        "test/umep/test_plugin.py", "test/native/umep/test_plugin.py"
    )

    # Shared `test/physics/` fails closed without opposite-layout provenance.
    assert not test_layout_paths.is_cross_layout_pair(
        "test/core/test_sample_output_exact.py",
        "test/physics/test_sample_output_exact.py",
    )
    assert not test_layout_paths.is_cross_layout_pair(
        "test/unit/test_x.py",
        "test/physics/test_x.py",
    )
    assert not test_layout_paths.is_cross_layout_pair(
        "test/core/test_x.py",
        "test/physics/test_x.py",
        source_layout="legacy",
        target_layout="legacy",
    )
    assert not test_layout_paths.is_cross_layout_pair(
        "test/unit/test_x.py",
        "test/physics/test_x.py",
        source_layout="wave3",
        target_layout="wave3",
    )

    # Explicit opposite-layout provenance authorises physics boundary transitions.
    assert test_layout_paths.is_cross_layout_pair(
        "test/core/test_sample_output_exact.py",
        "test/physics/test_sample_output_exact.py",
        source_layout="legacy",
        target_layout="wave3",
    )
    assert test_layout_paths.is_cross_layout_pair(
        "test/physics/test_sample_output_exact.py",
        "test/core/test_sample_output_exact.py",
        source_layout="wave3",
        target_layout="legacy",
    )
    assert test_layout_paths.is_cross_layout_pair(
        "test/physics/test_snow_ohm_wiring.py",
        "test/e2e/test_snow_ohm_wiring.py",
        source_layout="legacy",
        target_layout="wave3",
    )
    assert test_layout_paths.is_cross_layout_pair(
        "test/e2e/test_snow_ohm_wiring.py",
        "test/physics/test_snow_ohm_wiring.py",
        source_layout="wave3",
        target_layout="legacy",
    )
    # Contradictory provenance direction is rejected.
    assert not test_layout_paths.is_cross_layout_pair(
        "test/core/test_sample_output_exact.py",
        "test/physics/test_sample_output_exact.py",
        source_layout="wave3",
        target_layout="legacy",
    )

    # Same-layout, same-subdir, different-name, and unknown-dir pairs fail.
    assert not test_layout_paths.is_cross_layout_pair(
        "test/core/test_a.py", "test/core/test_a.py"
    )
    assert not test_layout_paths.is_cross_layout_pair(
        "test/core/test_a.py", "test/data_model/test_a.py"
    )
    assert not test_layout_paths.is_cross_layout_pair(
        "test/unit/test_a.py", "test/native/test_a.py"
    )
    assert not test_layout_paths.is_cross_layout_pair(
        "test/physics/sub1/test_a.py",
        "test/physics/sub2/test_a.py",
        source_layout="legacy",
        target_layout="wave3",
    )
    assert not test_layout_paths.is_cross_layout_pair(
        "test/core/test_a.py", "test/unit/test_b.py"
    )
    assert not test_layout_paths.is_cross_layout_pair(
        "test/core/test_a.py", "test/other/test_a.py"
    )


@pytest.mark.core
def test_cross_layout_node_map_prefers_exact_rejects_ambiguity_and_malformed_ids() -> (
    None
):
    """Exact matches win first; ambiguous, same-layout physics, and malformed IDs fail."""
    mapping = test_layout_paths.build_cross_layout_node_map(
        [
            "test/core/test_exact.py::test_one",
            "test/unit/test_moved.py::test_two[p1::p2]",
            "test/unit/test_ambig.py::test_three",
            "test/native/test_ambig.py::test_three",
        ],
        [
            "test/core/test_exact.py::test_one",
            "test/core/test_moved.py::test_two[p1::p2]",
            "test/core/test_ambig.py::test_three",
        ],
    )
    assert mapping == {
        "test/core/test_exact.py::test_one": "test/core/test_exact.py::test_one",
        "test/unit/test_moved.py::test_two[p1::p2]": (
            "test/core/test_moved.py::test_two[p1::p2]"
        ),
    }

    # Same-layout Wave 3 (`unit` + `physics`) must NOT cross-match `unit` <-> `physics`.
    same_wave3 = test_layout_paths.build_cross_layout_node_map(
        ["test/unit/test_same.py::test_a"],
        ["test/unit/test_other.py::test_b", "test/physics/test_same.py::test_a"],
    )
    assert same_wave3 == {}

    # Same-layout legacy (`core` + `physics`) must NOT cross-match `core` <-> `physics`.
    same_legacy = test_layout_paths.build_cross_layout_node_map(
        ["test/core/test_same.py::test_a"],
        ["test/core/test_other.py::test_b", "test/physics/test_same.py::test_a"],
    )
    assert same_legacy == {}

    # Malformed node IDs are rejected in both test_layout_paths and check_cost_markers.
    malformed_pairs = (
        ("test/unit/test_bad.py::", "test/core/test_bad.py::"),
        ("test/unit/test_bad.py::::test_a", "test/core/test_bad.py::::test_a"),
        ("test/unit/test_bad.py::test_a::", "test/core/test_bad.py::test_a::"),
        ("test/unit/test_bad.py::[p1]", "test/core/test_bad.py::[p1]"),
        (
            "test/unit/test_bad.py::test_a[unclosed",
            "test/core/test_bad.py::test_a[unclosed",
        ),
    )
    for src, tgt in malformed_pairs:
        assert test_layout_paths.build_cross_layout_node_map([src], [tgt]) == {}
        assert check_cost_markers.build_cross_layout_node_map([src], [tgt]) == {}

    # Self-contained check_cost_markers also rejects same-layout physics cross-matches.
    assert (
        check_cost_markers.build_cross_layout_node_map(
            ["test/unit/test_same.py::test_a"],
            ["test/unit/test_other.py::test_b", "test/physics/test_same.py::test_a"],
        )
        == {}
    )
    assert (
        check_cost_markers.build_cross_layout_node_map(
            ["test/core/test_same.py::test_a"],
            ["test/core/test_other.py::test_b", "test/physics/test_same.py::test_a"],
        )
        == {}
    )

    # Exact match consumes its target so a stray cross-layout duplicate does not steal it.
    exact_wins = test_layout_paths.build_cross_layout_node_map(
        [
            "test/unit/test_dup.py::test_x",
            "test/core/test_dup.py::test_x",
        ],
        ["test/unit/test_dup.py::test_x"],
    )
    assert exact_wins == {
        "test/unit/test_dup.py::test_x": "test/unit/test_dup.py::test_x"
    }

    # Normalised aliases never consume the same target twice regardless of source order.
    for mapper in (
        test_layout_paths.build_cross_layout_node_map,
        check_cost_markers.build_cross_layout_node_map,
    ):
        alias_first = mapper(
            ["./test/unit/test_x.py::test_a", "test/unit/test_x.py::test_a"],
            ["test/unit/test_x.py::test_a"],
        )
        literal_first = mapper(
            ["test/unit/test_x.py::test_a", "./test/unit/test_x.py::test_a"],
            ["test/unit/test_x.py::test_a"],
        )
        expected_literal = {
            "test/unit/test_x.py::test_a": "test/unit/test_x.py::test_a"
        }
        assert alias_first == expected_literal
        assert literal_first == expected_literal

        # Normalised target aliases are also reserved so a second cross-layout
        # source cannot consume `./test/unit/test_x.py::test_a` after exact match.
        target_alias = mapper(
            ["test/unit/test_x.py::test_a", "test/core/test_x.py::test_a"],
            ["test/unit/test_x.py::test_a", "./test/unit/test_x.py::test_a"],
        )
        assert target_alias == expected_literal

        # Competing non-literal aliases fail closed (order-independent).
        assert (
            mapper(
                ["./test/unit/test_x.py::test_a", "test\\unit\\test_x.py::test_a"],
                ["test/unit/test_x.py::test_a"],
            )
            == {}
        )
        # A redundant alias does not spill into cross-layout fallback when exact exists.
        assert (
            mapper(
                ["./test/unit/test_x.py::test_a", "test/unit/test_x.py::test_a"],
                ["test/unit/test_x.py::test_a", "test/core/test_x.py::test_a"],
            )
            == expected_literal
        )
        # A unique non-literal alias resolves cleanly to its canonical target.
        assert mapper(
            ["./test/unit/test_x.py::test_a"],
            ["test/unit/test_x.py::test_a"],
        ) == {"./test/unit/test_x.py::test_a": "test/unit/test_x.py::test_a"}


@pytest.mark.core
def test_filesystem_resolution_rejects_symlinks_absolute_and_traversal(
    tmp_path: Path,
) -> None:
    """Filesystem resolvers reject symlinks, directory symlinks, absolute and traversal paths."""
    repo = tmp_path / "repo"
    repo.mkdir()
    outside = tmp_path / "outside.py"
    outside.write_text("# external\n", encoding="utf-8")
    outside_dir = tmp_path / "outside_dir"
    outside_dir.mkdir()
    (outside_dir / "test_units.py").write_text("# external dir\n", encoding="utf-8")

    # resolve_existing_repo_path: missing, Wave 3, ambiguous, unsafe traversal/absolute.
    cands = ("test/data_model/a.json", "test/unit/a.json")
    assert test_layout_paths.resolve_existing_repo_path(repo, cands) == cands[0]

    w3 = repo / "test/unit/a.json"
    w3.parent.mkdir(parents=True)
    w3.write_text("{}", encoding="utf-8")
    assert test_layout_paths.resolve_existing_repo_path(repo, cands) == cands[1]

    legacy = repo / "test/data_model/a.json"
    legacy.parent.mkdir(parents=True)
    legacy.write_text("{}", encoding="utf-8")
    with pytest.raises(ValueError, match="ambiguous dual-layout paths"):
        test_layout_paths.resolve_existing_repo_path(repo, cands)
    legacy.unlink()

    with pytest.raises(ValueError, match="safe and repo-relative"):
        test_layout_paths.resolve_existing_repo_path(repo, ("../escape.json",))
    with pytest.raises(ValueError, match="safe and repo-relative"):
        test_layout_paths.resolve_existing_repo_path(repo, (str(outside),))

    # resolve_dual_layout_test_target rejects absolute, traversal, and malformed members
    # even when the literal path exists on disk.
    with pytest.raises(ValueError, match="safe and repo-relative"):
        test_layout_paths.resolve_dual_layout_test_target(str(outside), repo)
    with pytest.raises(ValueError, match="safe and repo-relative"):
        test_layout_paths.resolve_dual_layout_test_target("../outside.py", repo)
    with pytest.raises(ValueError, match="safe and repo-relative"):
        test_layout_paths.resolve_dual_layout_test_target(
            "test/unit/../../outside.py", repo
        )
    with pytest.raises(ValueError, match="invalid pytest node member"):
        test_layout_paths.resolve_dual_layout_test_target(
            "test/core/test_units.py::", repo
        )

    # File symlink inside repo -> rejected fail-closed.
    sym_file = repo / "test/unit/test_units.py"
    try:
        os.symlink(outside, sym_file)
    except OSError:
        pytest.skip(reason="OS does not permit creating symlinks in temp directory")

    with pytest.raises(ValueError, match="symlink or junction"):
        test_layout_paths.resolve_dual_layout_test_target(
            "test/core/test_units.py::test_a", repo
        )
    with pytest.raises(ValueError, match="symlink or junction"):
        test_layout_paths.resolve_existing_repo_path(
            repo, ("test/core/test_units.py", "test/unit/test_units.py")
        )
    sym_file.unlink()

    # Ancestor directory symlink inside repo -> rejected fail-closed.
    sym_dir = repo / "test/native"
    os.symlink(outside_dir, sym_dir)
    with pytest.raises(ValueError, match="symlink or junction"):
        test_layout_paths.resolve_dual_layout_test_target(
            "test/core/test_units.py::test_a", repo
        )


@pytest.mark.core
def test_resolve_dual_layout_shared_physics_requires_provenance(tmp_path: Path) -> None:
    """Shared `test/physics/` target resolution stays unresolved without provenance."""
    w3_unit = tmp_path / "test/unit/test_shared_probe.py"
    w3_unit.parent.mkdir(parents=True)
    w3_unit.write_text("# wave3\n", encoding="utf-8")

    assert (
        test_layout_paths.resolve_dual_layout_test_target(
            "test/physics/test_shared_probe.py::test_a", tmp_path
        )
        == "test/physics/test_shared_probe.py::test_a"
    )
    assert (
        test_layout_paths.resolve_dual_layout_test_target(
            "test/physics/test_shared_probe.py::test_a",
            tmp_path,
            source_layout="legacy",
        )
        == "test/unit/test_shared_probe.py::test_a"
    )


# ---------------------------------------------------------------------------
# scripts/lint/check_test_markers.py + live Makefile
# ---------------------------------------------------------------------------


@pytest.mark.smoke
@pytest.mark.core
def test_check_test_markers_and_live_makefile_support_wave3_and_ast_baseline(
    tmp_path: Path, capsys
) -> None:
    """Live Makefile + check_test_markers pass on a migrated Wave 3 tree with AST baseline."""
    live_makefile = (REPO_ROOT / "Makefile").read_text(encoding="utf-8")
    (tmp_path / "Makefile").write_text(live_makefile, encoding="utf-8")

    files = {
        "test/tooling/test_lint.py": (
            "import pytest\npytestmark = pytest.mark.tooling\ndef test_ok(): pass\n"
        ),
        "test/unit/test_cfg.py": (
            "import pytest\npytestmark = pytest.mark.unit\ndef test_ok(): pass\n"
        ),
        "test/native/test_bridge.py": (
            "import pytest\npytestmark = pytest.mark.native\ndef test_ok(): pass\n"
        ),
        "test/native/umep/test_qgis.py": "def test_auto_applied(): pass\n",
        "test/physics/test_ehc_regression.py": (
            "import pytest\n"
            "pytestmark = pytest.mark.physics\n"
            '@pytest.mark.parametrize("x", [1, 2])\n'
            "def test_ehc_case(x):\n"
            "    sim = SUEWSSimulation.from_sample_data()\n"
            "    sim.run()\n"
        ),
        "test/e2e/test_cli.py": (
            "import pytest\n"
            "pytestmark = [pytest.mark.native, pytest.mark.e2e]\n"
            "def test_ok(): pass\n"
        ),
    }
    for rel, content in files.items():
        path = tmp_path / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(content, encoding="utf-8")

    # Non-empty legacy AST baseline recording test/core/test_ehc_regression.py.
    baseline_path = tmp_path / "scripts/lint/test_ast_guards_baseline.json"
    baseline_path.parent.mkdir(parents=True, exist_ok=True)
    baseline_path.write_text(
        json.dumps(
            {
                "schema_version": 1,
                "parametrised_simulation": {
                    "test/core/test_ehc_regression.py::test_ehc_case": 2,
                },
                "unmarked_e2e": {},
                "e2e_command_caps": {},
            },
            indent=2,
        )
        + "\n",
        encoding="utf-8",
    )

    rc = check_test_markers.main(["check_test_markers.py", str(tmp_path)])
    captured = capsys.readouterr()
    assert rc == 0, captured.err
    assert "1 files pick up a marker via conftest auto-apply" in captured.out
    assert check_test_markers.is_auto_applied(Path("test/umep/test_a.py"))
    assert check_test_markers.is_auto_applied(Path("test/native/umep/test_a.py"))
    assert not check_test_markers.is_auto_applied(Path("test/native/test_a.py"))

    # Increasing debt on the relocated test STILL fails with INCREASED.
    inc_scan = check_test_markers.AstGuardScan()
    inc_scan.parametrised_simulation[
        "test/physics/test_ehc_regression.py::test_ehc_case"
    ] = 3
    inc_errs = check_test_markers.compare_ast_guards_against_baseline(
        inc_scan,
        {
            "parametrised_simulation": {
                "test/core/test_ehc_regression.py::test_ehc_case": 2
            },
            "unmarked_e2e": {},
            "e2e_command_caps": {},
        },
        scan_layout="wave3",
    )
    assert any("INCREASED" in err for err in inc_errs)

    # Removing debt on the relocated test STILL fails with STALE.
    stale_errs = check_test_markers.compare_ast_guards_against_baseline(
        check_test_markers.AstGuardScan(),
        {
            "parametrised_simulation": {
                "test/core/test_ehc_regression.py::test_ehc_case": 2
            },
            "unmarked_e2e": {},
            "e2e_command_caps": {},
        },
        scan_layout="wave3",
    )
    assert any("STALE" in err for err in stale_errs)


@pytest.mark.core
def test_check_test_markers_wave3_bijection_helper_is_opt_in_and_accurate() -> None:
    """Optional Wave 3 bijection helper validates axis/e2e placement without affecting legacy runs."""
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


@pytest.mark.core
def test_parse_makefile_test_default_paths_switches_by_tree_layout(
    tmp_path: Path,
) -> None:
    """parse_makefile_test_default_paths selects Wave 3 or legacy defaults by test/ layout."""
    live_makefile = (REPO_ROOT / "Makefile").read_text(encoding="utf-8")
    expected_legacy = [
        "test/test_api_surface.py",
        "test/core",
        "test/data_model",
        "test/physics",
        "test/io_tests",
    ]
    expected_wave3 = [
        "test/tooling",
        "test/unit",
        "test/native",
        "test/physics",
        "test/e2e",
    ]

    legacy_repo = tmp_path / "legacy"
    (legacy_repo / "test" / "core").mkdir(parents=True)
    (legacy_repo / "Makefile").write_text(live_makefile, encoding="utf-8")

    w3_repo = tmp_path / "wave3"
    for entry in expected_wave3:
        (w3_repo / entry).mkdir(parents=True, exist_ok=True)
    (w3_repo / "Makefile").write_text(live_makefile, encoding="utf-8")

    assert (
        check_test_markers.parse_makefile_test_default_paths(legacy_repo / "Makefile")
        == expected_legacy
    )
    w3_entries = check_test_markers.parse_makefile_test_default_paths(
        w3_repo / "Makefile"
    )
    assert w3_entries == expected_wave3
    for entry in w3_entries:
        assert (w3_repo / entry).exists()

    # Explicit test_root overrides take precedence over neighbouring test/ layout.
    assert (
        check_test_markers.parse_makefile_test_default_paths(
            w3_repo / "Makefile", test_root=legacy_repo / "test"
        )
        == expected_legacy
    )
    assert (
        check_test_markers.parse_makefile_test_default_paths(
            legacy_repo / "Makefile", test_root=w3_repo / "test"
        )
        == expected_wave3
    )

    # Wave 3 tree without TEST_WAVE3_DEFAULT_PATHS falls back to TEST_DEFAULT_PATHS.
    fallback_mk = w3_repo / "Makefile.legacy_only"
    fallback_mk.write_text("TEST_DEFAULT_PATHS := test/unit\n", encoding="utf-8")
    assert check_test_markers.parse_makefile_test_default_paths(fallback_mk) == [
        "test/unit"
    ]

    # Standalone Makefile with no neighbouring test/ directory returns TEST_DEFAULT_PATHS.
    standalone_dir = tmp_path / "standalone"
    standalone_dir.mkdir()
    standalone_mk = standalone_dir / "Makefile"
    standalone_mk.write_text(live_makefile, encoding="utf-8")
    assert (
        check_test_markers.parse_makefile_test_default_paths(standalone_mk)
        == expected_legacy
    )


# ---------------------------------------------------------------------------
# scripts/lint/check_test_contracts.py
# ---------------------------------------------------------------------------


@pytest.mark.core
def test_check_test_contracts_scans_all_wave3_directories(tmp_path: Path) -> None:
    """check_test_contracts discovers and tallies contract tags across all Wave 3 dirs."""
    (tmp_path / "test").mkdir()
    (tmp_path / "test/contracts.yml").write_text(
        "contracts:\n"
        "  - id: C-TOOLING\n"
        "    title: Tooling\n"
        "    definition: Repo scripts.\n"
        "    stages: [tooling]\n"
        "    implementation: [scripts/]\n",
        encoding="utf-8",
    )
    for subdir in ("tooling", "unit", "native", "physics", "e2e"):
        path = tmp_path / "test" / subdir / f"test_{subdir}_sample.py"
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(
            'import pytest\npytestmark = [pytest.mark.tooling, pytest.mark.contract("C-TOOLING")]\n',
            encoding="utf-8",
        )

    report = check_test_contracts.check_tree(tmp_path)
    assert report["errors"] == []
    assert report["untagged"] == []
    assert report["summary"]["files"] == 5
    assert report["contract_file_counts"] == {"C-TOOLING": 5}


# ---------------------------------------------------------------------------
# scripts/lint/check_test_debt.py
# ---------------------------------------------------------------------------


def _write_minimal_debt_tree(
    root: Path,
    *,
    schema_rel: str,
    mutations_rel: str,
    roundtrip_rel: str,
) -> None:
    """Create a minimal synthetic repository tree accepted by check_test_debt.check_tree."""
    files = {
        "scripts/lint/rust_optional_reads_baseline.json": json.dumps({
            "functions": {},
            "totals": {},
        }),
        "scripts/lint/fortran_literals_baseline.json": json.dumps({
            "files": {},
            "totals": {},
        }),
        "scripts/lint/fortran_uninit_baseline.json": json.dumps({
            "entry_count": 0,
            "entries": [],
        }),
        "scripts/lint/fortran_snan_expected_failures.json": json.dumps({"entries": []}),
        "scripts/lint/check_saved_fortran_locals.py": "ALLOWED = {}\n",
        check_test_debt.JACOBIAN: (
            "const KNOWN_DEAD_KEYS: &[&str] = &[];\n"
            "const KNOWN_CLOBBERED_SPARTACUS_LAYERS: &[(&str, usize)] = &[];\n"
            "const KNOWN_NON_UNIT_DELTAS: &[(&str, &str)] = &[];\n"
            "const REVIEWED_MULTI_OWNER_SLOTS: &[&str] = &[];\n"
            "const KNOWN_BASELINE_NAN_SLOTS: &[&str] = &[];\n"
        ),
        check_test_debt.OBSERVER: (
            "REVIEWED_UNBRIDGED_COMPONENTS: dict[tuple[str, str], str] = {}\n"
            "REVIEWED_DRIVER_EXCLUDED_COMPONENTS: dict[tuple[str, str], str] = {}\n"
        ),
        check_test_debt.MANIFEST: "",
        schema_rel: json.dumps({
            "groups": {"g1": {}},
            "yaml": {"optional": {"field_a": "g1"}},
            "validator_warning_swallows": {},
            "doc_required_when_pending_from_yaml": {},
        }),
        mutations_rel: json.dumps({
            "entries": [
                {
                    "id": "m1",
                    "category": "cat",
                    "owner_issue": 100,
                    "anchors": ["a"],
                    "mutations": {"k": "v"},
                }
            ]
        }),
        roundtrip_rel: (
            '_SENTINEL_CANONICALISED_COLS = {"col_a"}\n'
            '_MLM_ALLOWED = {"2020a": {"field_b"}}\n'
        ),
        check_test_debt.OPTION_SWEEP: (
            "import pytest\n"
            'OPTION_VALUES_XFAIL = {("opt", 1): "reason"}\n'
            "def _sweep_params():\n"
            "    return [pytest.param(1, marks=pytest.mark.xfail(reason='r'))]\n"
        ),
        "test/contracts.yml": (
            "contracts:\n  - id: C-SCHEMA\n  - id: C-ROUNDTRIP\n  - id: C-BALANCE\n"
        ),
        "test/known_defects.yml": (
            "version: 1\n"
            "mappings:\n"
            "  - selector:\n"
            "      ledger: S\n"
            "      group: g1\n"
            "    contract: C-SCHEMA\n"
            "    issue: 100\n"
            "    classification: defect\n"
            "  - selector:\n"
            "      ledger: M\n"
            "      id: m1\n"
            "    contract: C-SCHEMA\n"
            "    issue: 100\n"
            "    classification: defect\n"
            "  - selector:\n"
            "      ledger: T1\n"
            "    contract: C-ROUNDTRIP\n"
            "    issue: 100\n"
            "    classification: accepted_exception\n"
            "  - selector:\n"
            "      ledger: T2\n"
            "      id_prefix: 2020a/\n"
            "    contract: C-ROUNDTRIP\n"
            "    issue: 100\n"
            "    classification: accepted_exception\n"
            "  - selector:\n"
            "      ledger: X1\n"
            "      id: opt::1\n"
            "    contract: C-BALANCE\n"
            "    issue: 100\n"
            "    classification: defect\n"
        ),
    }
    for rel, content in files.items():
        path = root / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(content, encoding="utf-8")


@pytest.mark.core
def test_check_test_debt_accepts_wave3_paths_and_rejects_duplicates(
    tmp_path: Path,
) -> None:
    """check_test_debt resolves Wave 3 unit/fixture paths and fails closed on duplicates."""
    w3_root = tmp_path / "wave3"
    _write_minimal_debt_tree(
        w3_root,
        schema_rel="test/unit/schema_contract_baseline.json",
        mutations_rel="test/unit/known_mutation_gaps.json",
        roundtrip_rel="test/unit/test_legacy_table_roundtrip.py",
    )
    report = check_test_debt.check_tree(w3_root)
    assert report["errors"] == []
    assert report["summary"]["records"] == 5
    assert report["summary"]["mapped"] == 5

    # Adding a duplicate legacy copy triggers fail-closed ambiguity error.
    dup = w3_root / "test/data_model/test_legacy_table_roundtrip.py"
    dup.parent.mkdir(parents=True, exist_ok=True)
    dup.write_text(
        '_SENTINEL_CANONICALISED_COLS = {"col_a"}\n_MLM_ALLOWED = {}\n',
        encoding="utf-8",
    )
    dup_report = check_test_debt.check_tree(w3_root)
    assert any("ambiguous dual-layout paths" in err for err in dup_report["errors"])


# ---------------------------------------------------------------------------
# scripts/lint/check_cost_markers.py
# ---------------------------------------------------------------------------


@pytest.mark.core
def test_check_cost_markers_cross_layout_budget_delta_and_file_restriction() -> None:
    """check_cost_markers pairs moved Wave 3 tests against legacy baseline metrics."""
    baseline = [
        check_cost_markers.TestCost(
            node_id="test/core/test_units.py::test_scale",
            markers=("unit",),
            cpu_seconds=1.5,
            wall_seconds=1.6,
            source="unit-cp312-manylinux-x86_64.json",
            axis="unit",
        ),
        check_cost_markers.TestCost(
            node_id="test/core/test_other.py::test_keep",
            markers=("unit",),
            cpu_seconds=2.0,
            wall_seconds=2.1,
            source="unit-cp312-manylinux-x86_64.json",
            axis="unit",
        ),
    ]
    current = [
        check_cost_markers.TestCost(
            node_id="test/unit/test_units.py::test_scale",
            markers=("unit",),
            cpu_seconds=2.5,
            wall_seconds=2.6,
            source="unit-cp312-manylinux-x86_64.json",
            axis="unit",
        ),
        check_cost_markers.TestCost(
            node_id="test/unit/test_units.py::test_new_case",
            markers=("unit",),
            cpu_seconds=0.5,
            wall_seconds=0.6,
            source="unit-cp312-manylinux-x86_64.json",
            axis="unit",
        ),
    ]

    report = check_cost_markers.check_costs(
        current,
        test_files=["test/unit/test_units.py"],
        baseline_tests=baseline,
        budget_warn_seconds=10.0,
    )
    assert report.ok
    assert report.budget_delta is not None
    assert report.budget_delta.added_test_count == 1
    assert report.budget_delta.added_tests_cpu_seconds == pytest.approx(0.5)
    assert report.budget_delta.baseline_cpu_seconds == pytest.approx(1.5)
    assert report.budget_delta.delta_cpu_seconds == pytest.approx(1.5)

    # Filtering a full Wave 3 run to a relocated shared `test/physics/` file preserves
    # unfiltered current/baseline layout provenance so the legacy `test/core/` baseline matches.
    phys_baseline = [
        check_cost_markers.TestCost(
            node_id="test/core/test_sample_output.py::test_energy_balance",
            markers=("physics",),
            cpu_seconds=4.0,
            wall_seconds=4.2,
            source="physics-cp312-manylinux-x86_64.json",
            axis="physics",
        ),
        check_cost_markers.TestCost(
            node_id="test/core/test_units.py::test_scale",
            markers=("unit",),
            cpu_seconds=1.5,
            wall_seconds=1.6,
            source="unit-cp312-manylinux-x86_64.json",
            axis="unit",
        ),
    ]
    phys_current = [
        check_cost_markers.TestCost(
            node_id="test/physics/test_sample_output.py::test_energy_balance",
            markers=("physics",),
            cpu_seconds=4.5,
            wall_seconds=4.6,
            source="physics-cp312-manylinux-x86_64.json",
            axis="physics",
        ),
        check_cost_markers.TestCost(
            node_id="test/unit/test_units.py::test_scale",
            markers=("unit",),
            cpu_seconds=1.5,
            wall_seconds=1.6,
            source="unit-cp312-manylinux-x86_64.json",
            axis="unit",
        ),
    ]
    phys_report = check_cost_markers.check_costs(
        phys_current,
        test_files=["test/physics/test_sample_output.py"],
        baseline_tests=phys_baseline,
        budget_warn_seconds=10.0,
    )
    assert phys_report.ok
    assert phys_report.budget_delta is not None
    assert phys_report.budget_delta.added_test_count == 0
    assert phys_report.budget_delta.added_tests_cpu_seconds == pytest.approx(0.0)
    assert phys_report.budget_delta.baseline_cpu_seconds == pytest.approx(4.0)
    assert phys_report.budget_delta.delta_cpu_seconds == pytest.approx(0.5)


# ---------------------------------------------------------------------------
# scripts/lint/check_test_duration.py
# ---------------------------------------------------------------------------


@pytest.mark.core
def test_check_test_duration_scales_wave3_artefacts_against_legacy_baseline() -> None:
    """check_test_duration matches Wave 3 node IDs against legacy reference baseline entries."""
    ref_tests = {f"test/core/test_ref_{i}.py::test_case": 2.0 for i in range(6)}
    baseline = check_test_duration.DurationBaseline(
        schema_version=check_test_duration.MULTI_AXIS_BASELINE_SCHEMA_VERSION,
        phase="call",
        min_reference_seconds=1.0,
        max_references_per_lane=200,
        generated_from_runs=("run1",),
        lanes={
            "unit": check_test_duration.LaneBaseline(
                lane="unit",
                total_cpu_seconds=12.0,
                measured_test_count=6,
                reference_tests=ref_tests,
            )
        },
    )
    artefact = check_test_duration.ArtefactTests(
        source="unit-cp312-manylinux-x86_64.json",
        lane="unit",
        tests=tuple(
            check_cost_markers.TestCost(
                node_id=f"test/unit/test_ref_{i}.py::test_case",
                markers=("unit",),
                cpu_seconds=4.0,
                wall_seconds=4.2,
                source="unit-cp312-manylinux-x86_64.json",
                axis="unit",
            )
            for i in range(6)
        ),
        exit_code=0,
        collected_count=6,
        recorded_outcome_count=6,
    )

    lane_result, scaled = check_test_duration._evaluate_lane(
        "unit",
        [artefact],
        baseline.lanes["unit"],
        changed_files={"test/unit/test_ref_0.py"},
        max_regression=0.10,
        min_reference_matches=5,
        min_coverage_ratio=0.90,
        source_layout="wave3",
        target_layout="legacy",
    )
    assert lane_result.status == "ok"
    assert not lane_result.regressed
    assert len(scaled) == 6
    assert lane_result.artefacts[0].matched_references == 5
    assert lane_result.artefacts[0].runner_factor == pytest.approx(2.0)
    assert lane_result.scaled_total_seconds == pytest.approx(12.0)
    assert len(lane_result.top_changed_tests) == 1
    assert lane_result.top_changed_tests[0].baseline_cpu_seconds == pytest.approx(2.0)

    # Public check_durations infers cross-lane provenance so relocated shared
    # `test/physics/` tests match legacy `test/core/` references automatically.
    phys_refs = {f"test/core/test_phys_{i}.py::test_case": 2.0 for i in range(6)}
    multi_baseline = check_test_duration.DurationBaseline(
        schema_version=check_test_duration.MULTI_AXIS_BASELINE_SCHEMA_VERSION,
        phase="call",
        min_reference_seconds=1.0,
        max_references_per_lane=200,
        generated_from_runs=("run1",),
        lanes={
            "unit": baseline.lanes["unit"],
            "physics": check_test_duration.LaneBaseline(
                lane="physics",
                total_cpu_seconds=12.0,
                measured_test_count=6,
                reference_tests=phys_refs,
            ),
        },
    )
    phys_artefact = check_test_duration.ArtefactTests(
        source="physics-cp312-manylinux-x86_64.json",
        lane="physics",
        tests=tuple(
            check_cost_markers.TestCost(
                node_id=f"test/physics/test_phys_{i}.py::test_case",
                markers=("physics",),
                cpu_seconds=4.0,
                wall_seconds=4.2,
                source="physics-cp312-manylinux-x86_64.json",
                axis="physics",
            )
            for i in range(6)
        ),
        exit_code=0,
        collected_count=6,
        recorded_outcome_count=6,
    )
    duration_report = check_test_duration.check_durations(
        [artefact, phys_artefact],
        multi_baseline,
        changed_test_files=["test/physics/test_phys_0.py"],
        max_regression=0.10,
        min_reference_matches=5,
        min_coverage_ratio=0.90,
    )
    phys_lane = duration_report.lanes["physics"]
    assert duration_report.ok
    assert duration_report.status == "ok"
    assert phys_lane.status == "ok"
    assert phys_lane.scaled_total_seconds == pytest.approx(12.0)
    assert phys_lane.top_changed_tests[0].baseline_cpu_seconds == pytest.approx(2.0)


@pytest.mark.core
def test_check_test_duration_rejects_cross_shard_competing_relocations() -> None:
    """Competing cross-layout candidates spanning shards never double-claim a reference."""
    ref_tests = {
        **{f"test/core/test_s1_{i}.py::test_case": 2.0 for i in range(4)},
        **{f"test/core/test_s2_{i}.py::test_case": 2.0 for i in range(5)},
        "test/core/test_contested.py::test_x": 2.0,
    }
    lane_baseline = check_test_duration.LaneBaseline(
        lane="physics",
        total_cpu_seconds=22.0,
        measured_test_count=11,
        reference_tests=ref_tests,
    )
    shard1 = check_test_duration.ArtefactTests(
        source="physics-cp312-manylinux-x86_64-shard1.json",
        lane="physics",
        shard=(1, 2),
        tests=(
            *(
                check_cost_markers.TestCost(
                    node_id=f"test/physics/test_s1_{i}.py::test_case",
                    markers=("physics",),
                    cpu_seconds=4.0,
                    wall_seconds=4.1,
                    source="physics-cp312-manylinux-x86_64-shard1.json",
                    axis="physics",
                )
                for i in range(4)
            ),
            check_cost_markers.TestCost(
                node_id="test/physics/test_contested.py::test_x",
                markers=("physics",),
                cpu_seconds=40.0,
                wall_seconds=40.1,
                source="physics-cp312-manylinux-x86_64-shard1.json",
                axis="physics",
            ),
        ),
        exit_code=0,
        collected_count=5,
        recorded_outcome_count=5,
    )
    shard2 = check_test_duration.ArtefactTests(
        source="physics-cp312-manylinux-x86_64-shard2.json",
        lane="physics",
        shard=(2, 2),
        tests=(
            *(
                check_cost_markers.TestCost(
                    node_id=f"test/e2e/test_s2_{i}.py::test_case",
                    markers=("physics",),
                    cpu_seconds=4.0,
                    wall_seconds=4.1,
                    source="physics-cp312-manylinux-x86_64-shard2.json",
                    axis="physics",
                )
                for i in range(5)
            ),
            check_cost_markers.TestCost(
                node_id="test/e2e/test_contested.py::test_x",
                markers=("physics",),
                cpu_seconds=40.0,
                wall_seconds=40.1,
                source="physics-cp312-manylinux-x86_64-shard2.json",
                axis="physics",
            ),
        ),
        exit_code=0,
        collected_count=6,
        recorded_outcome_count=6,
    )

    # With min_reference_matches=5, shard1 only has 4 unambiguous references because
    # test_contested.py::test_x is contested by shard2's test/e2e/test_contested.py::test_x.
    fail_lane, _ = check_test_duration._evaluate_lane(
        "physics",
        [shard1, shard2],
        lane_baseline,
        changed_files=set(),
        max_regression=0.10,
        min_reference_matches=5,
        min_coverage_ratio=0.90,
        source_layout="wave3",
        target_layout="legacy",
    )
    assert fail_lane.status == "unavailable"
    assert fail_lane.reason_code == "insufficient_references"
    assert fail_lane.artefacts[0].matched_references == 4
    assert fail_lane.artefacts[0].runner_factor is None
    assert fail_lane.artefacts[1].matched_references == 5
    assert fail_lane.artefacts[1].runner_factor == pytest.approx(2.0)

    # With min_reference_matches=4, neither shard claims the contested reference and
    # neither contested test receives a baseline_cpu_seconds match in changed_deltas.
    ok_lane, scaled = check_test_duration._evaluate_lane(
        "physics",
        [shard1, shard2],
        lane_baseline,
        changed_files={
            "test/physics/test_contested.py",
            "test/e2e/test_contested.py",
        },
        max_regression=5.0,
        min_reference_matches=4,
        min_coverage_ratio=0.90,
        source_layout="wave3",
        target_layout="legacy",
    )
    assert ok_lane.status == "ok"
    assert len(scaled) == 11
    assert ok_lane.artefacts[0].matched_references == 4
    assert ok_lane.artefacts[0].runner_factor == pytest.approx(2.0)
    assert ok_lane.artefacts[1].matched_references == 5
    assert ok_lane.artefacts[1].runner_factor == pytest.approx(2.0)
    assert len(ok_lane.top_changed_tests) == 2
    assert all(
        delta.baseline_cpu_seconds is None for delta in ok_lane.top_changed_tests
    )

    # Standalone _scale_artefact remains usable without an explicit node_map.
    standalone_scale, standalone_scaled, unmeasured = (
        check_test_duration._scale_artefact(
            shard2,
            lane_baseline,
            set(),
            min_reference_matches=5,
            source_layout="wave3",
            target_layout="legacy",
        )
    )
    assert unmeasured == 0
    assert len(standalone_scaled) == 6
    assert standalone_scale.matched_references == 6
    assert standalone_scale.runner_factor == pytest.approx(2.0)


# ---------------------------------------------------------------------------
# scripts/lint/check_physics_tier_delta.py
# ---------------------------------------------------------------------------


@pytest.mark.core
def test_check_physics_tier_delta_resolves_globally_and_rejects_duplicates(
    tmp_path: Path,
) -> None:
    """check_physics_tier_delta resolves file relocations globally and rejects duplicates."""
    legacy_pattern = (
        "test/core/test_ehc_reference.py::"
        "test_default_ehc_matches_committed_reference[ehc_facets]"
    )
    wave3_node = (
        "test/physics/test_ehc_reference.py::"
        "test_default_ehc_matches_committed_reference[ehc_facets]"
    )

    # Raw node_id_matches remains strict exact wildcard matching.
    assert not check_physics_tier_delta.node_id_matches(wave3_node, legacy_pattern)

    # Without opposite-layout provenance, shared `test/physics/` fails closed.
    assert not check_physics_tier_delta.check_tier_delta(
        [wave3_node], [legacy_pattern]
    ).ok

    # With confirmed Wave 3 collected layout vs legacy recorded rule, relocation passes.
    assert check_physics_tier_delta.check_tier_delta(
        [wave3_node],
        [legacy_pattern],
        collected_layout="wave3",
        recorded_layout="legacy",
    ).ok

    # Collecting BOTH exact legacy AND relocated Wave 3 node rejects the extra node.
    dup_exact = check_physics_tier_delta.check_tier_delta(
        [legacy_pattern, wave3_node],
        [legacy_pattern],
        collected_layout="wave3",
        recorded_layout="legacy",
    )
    assert not dup_exact.ok
    assert dup_exact.unrecorded == [wave3_node]

    # Multiple relocation candidates (physics + e2e) fail closed as ambiguous.
    e2e_node = (
        "test/e2e/test_ehc_reference.py::"
        "test_default_ehc_matches_committed_reference[ehc_facets]"
    )
    ambig = check_physics_tier_delta.check_tier_delta(
        [wave3_node, e2e_node],
        [legacy_pattern],
        collected_layout="wave3",
        recorded_layout="legacy",
    )
    assert not ambig.ok
    assert ambig.unrecorded == [wave3_node, e2e_node]
    assert ambig.stale == [legacy_pattern]

    # check_against_rule infers Wave 3 layout from repo_root automatically.
    (tmp_path / "test/unit").mkdir(parents=True)
    (tmp_path / "test/physics").mkdir(parents=True)
    rule_file = tmp_path / check_physics_tier_delta.RULE_PATH
    rule_file.parent.mkdir(parents=True)
    rule_file.write_text(
        f"{check_physics_tier_delta.RULE_BEGIN}\n"
        f"{legacy_pattern}\n"
        f"{check_physics_tier_delta.RULE_END}\n",
        encoding="utf-8",
    )
    assert check_physics_tier_delta.check_against_rule([wave3_node], tmp_path).ok


# ---------------------------------------------------------------------------
# scripts/suews/check_core_guard.py
# ---------------------------------------------------------------------------


@pytest.mark.core
def test_check_core_guard_supports_wave3_exact_ref_and_allowlist() -> None:
    """check_core_guard resolves Wave 3 exact reference witness and cross-layout allowlists."""
    w3_exact = (
        "test/physics/test_sample_output_exact.py::"
        "test_sample_run_reproduces_reference_exactly"
    )
    w3_skip_node = (
        "test/e2e/test_standalone_spartacus_errors.py::"
        "test_standalone_reports_first_fatal[serial_config]"
    )
    inventory = {
        w3_exact: {"physics", "core", "slow"},
        "test/physics/test_smoke_a.py::test_fast": {"physics", "smoke", "core"},
        w3_skip_node: {"physics", "core", "e2e"},
    }
    allowlist = [
        {
            "node_id": (
                "test/physics/test_standalone_spartacus_errors.py::"
                "test_standalone_reports_first_fatal[serial_config]"
            ),
            "lane": "physics",
            "outcome": "skipped",
            "reason": "standalone binary not built",
        }
    ]
    report = check_core_guard.Report()
    check_core_guard.check_linux_lane(
        ("physics", "cp312", "manylinux", "x86_64"),
        {
            w3_exact: "passed",
            "test/physics/test_smoke_a.py::test_fast": "passed",
            w3_skip_node: "skipped",
        },
        inventory,
        "physics-full",
        allowlist,
        report,
        schema=check_core_guard.SCHEMA_V2,
        allowlist_layout="legacy",
        inventory_layout="wave3",
    )
    assert report.errors == []

    # physics-core explicitly includes the Wave 3 exact reference witness.
    pc_report = check_core_guard.Report()
    check_core_guard.check_linux_lane(
        ("physics", "cp312", "manylinux", "x86_64"),
        {
            w3_exact: "passed",
            "test/physics/test_smoke_a.py::test_fast": "passed",
        },
        {
            w3_exact: {"physics", "core", "slow"},
            "test/physics/test_smoke_a.py::test_fast": {"physics", "smoke", "core"},
        },
        "physics-core",
        [],
        pc_report,
        schema=check_core_guard.SCHEMA_V2,
    )
    assert pc_report.errors == []

    # Collection skip allowlist bridges test/docs -> test/tooling cleanly.
    skip_report = check_core_guard.Report()
    check_core_guard.check_collection_skips(
        {"test/tooling/test_code_text_checks.py": "numpydoc missing"},
        [{"node_id": "test/docs/test_code_text_checks.py", "reason": "dev extra"}],
        skip_report,
    )
    assert skip_report.errors == []

    # Allowlisting the legacy exact-reference path is still refused when inventory is Wave 3.
    bad_allow_report = check_core_guard.Report()
    check_core_guard.check_linux_lane(
        ("physics", "cp312", "manylinux", "x86_64"),
        {
            w3_exact: "skipped",
            "test/physics/test_smoke_a.py::test_fast": "passed",
        },
        {
            w3_exact: {"physics", "core", "slow"},
            "test/physics/test_smoke_a.py::test_fast": {"physics", "smoke", "core"},
        },
        "physics-core",
        [
            {
                "node_id": check_core_guard.EXACT_REFERENCE_TEST,
                "lane": "physics",
                "outcome": "skipped",
                "reason": "illegal",
            }
        ],
        bad_allow_report,
        schema=check_core_guard.SCHEMA_V2,
        allowlist_layout="legacy",
        inventory_layout="wave3",
    )
    assert any("may not be allowlisted" in err for err in bad_allow_report.errors)

    # Both legacy and Wave 3 exact reference tests in inventory fail closed.
    dup_report = check_core_guard.Report()
    check_core_guard._check_exact_reference(
        "physics",
        {
            check_core_guard.EXACT_REFERENCE_TEST: {"physics", "core"},
            w3_exact: {"physics", "core"},
        },
        {check_core_guard.EXACT_REFERENCE_TEST: "passed", w3_exact: "passed"},
        {},
        dup_report,
    )
    assert any("multiple exact reference tests" in err for err in dup_report.errors)


# ---------------------------------------------------------------------------
# scripts/suews/run_optional_extras_tests.py
# ---------------------------------------------------------------------------


@pytest.mark.core
def test_run_optional_extras_tests_resolves_legacy_and_wave3_targets(
    tmp_path: Path,
) -> None:
    """Optional-extras runner resolves legacy and Wave 3 targets without layout lock-in."""
    # Live repository OPTIONAL_TEST_SUITES resolve directly to existing files on import.
    for suite in run_optional_extras_tests.OPTIONAL_TEST_SUITES:
        for target in suite.targets:
            target_file, _ = test_layout_paths.split_node_id(target)
            assert (REPO_ROOT / target_file).is_file()
        assert (
            run_optional_extras_tests.resolve_suite_targets(suite, REPO_ROOT)
            == suite.targets
        )

    # Synthetic Wave 3 tree resolves legacy suite specs to moved Wave 3 locations.
    w3_root = tmp_path / "wave3"
    for rel in (
        "test/unit/test_units.py",
        "test/unit/test_unit_metadata.py",
        "test/native/test_gen_epw_resample.py",
        "test/physics/test_standalone_spartacus_errors.py",
        "test/unit/test_release_compat.py",
    ):
        path = w3_root / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text("# synthetic\n", encoding="utf-8")

    spec_by_name = {
        spec.name: spec for spec in run_optional_extras_tests._OPTIONAL_TEST_SUITE_SPECS
    }
    assert run_optional_extras_tests.resolve_suite_targets(
        spec_by_name["cf_units"], w3_root
    ) == (
        "test/unit/test_units.py::test_every_symbol_is_valid_udunits_with_the_same_scale",
        "test/unit/test_units.py::test_compound_units_agree_with_udunits",
        "test/unit/test_unit_metadata.py::test_unit_metadata_cf_units_when_available",
    )
    assert run_optional_extras_tests.resolve_suite_targets(
        spec_by_name["pvlib"], w3_root
    ) == ("test/native/test_gen_epw_resample.py::TestGenEpwMultiIndexInput",)
    assert run_optional_extras_tests.resolve_suite_targets(
        spec_by_name["standalone_spartacus"], w3_root
    ) == ("test/physics/test_standalone_spartacus_errors.py",)
    assert run_optional_extras_tests.resolve_suite_targets(
        spec_by_name["release_compat"], w3_root
    ) == ("test/unit/test_release_compat.py",)

    # Ambiguous cross-layout copies fail closed.
    dup = w3_root / "test/tooling/test_units.py"
    dup.parent.mkdir(parents=True, exist_ok=True)
    dup.write_text("# duplicate\n", encoding="utf-8")
    with pytest.raises(RuntimeError, match="Ambiguous dual-layout target"):
        run_optional_extras_tests.resolve_target(
            "test/core/test_units.py::test_x", w3_root
        )


@pytest.mark.core
def test_run_optional_extras_tests_builds_wave3_suites_and_overrides(
    tmp_path: Path, capsys
) -> None:
    """build_optional_test_suites resolves Wave 3 targets on import and supports overrides."""
    legacy_root = tmp_path / "legacy"
    for spec in run_optional_extras_tests._OPTIONAL_TEST_SUITE_SPECS:
        for target in spec.targets:
            rel_file, _ = test_layout_paths.split_node_id(target)
            path = legacy_root / rel_file
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_text("# legacy\n", encoding="utf-8")
    legacy_suites = run_optional_extras_tests.build_optional_test_suites(legacy_root)
    assert legacy_suites == run_optional_extras_tests._OPTIONAL_TEST_SUITE_SPECS

    w3_root = tmp_path / "wave3"
    for rel in (
        "test/unit/test_units.py",
        "test/unit/test_unit_metadata.py",
        "test/native/test_gen_epw_resample.py",
        "test/e2e/test_standalone_spartacus_errors.py",
        "test/unit/test_release_compat.py",
    ):
        path = w3_root / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text("# synthetic\n", encoding="utf-8")

    w3_suites = run_optional_extras_tests.build_optional_test_suites(w3_root)
    w3_by_name = {suite.name: suite for suite in w3_suites}
    assert w3_by_name["cf_units"].targets == (
        "test/unit/test_units.py::test_every_symbol_is_valid_udunits_with_the_same_scale",
        "test/unit/test_units.py::test_compound_units_agree_with_udunits",
        "test/unit/test_unit_metadata.py::test_unit_metadata_cf_units_when_available",
    )
    assert w3_by_name["pvlib"].targets == (
        "test/native/test_gen_epw_resample.py::TestGenEpwMultiIndexInput",
    )
    assert w3_by_name["standalone_spartacus"].targets == (
        "test/e2e/test_standalone_spartacus_errors.py",
    )
    assert w3_by_name["release_compat"].targets == ("test/unit/test_release_compat.py",)
    for suite in w3_suites:
        for target in suite.targets:
            target_file, _ = test_layout_paths.split_node_id(target)
            assert (w3_root / target_file).is_file()

    # Explicit repo_root override resolves Wave 3 suites against legacy_root and vice versa.
    legacy_by_name = {suite.name: suite for suite in legacy_suites}
    for name, w3_suite in w3_by_name.items():
        legacy_suite = legacy_by_name[name]
        assert (
            run_optional_extras_tests.resolve_suite_targets(w3_suite, legacy_root)
            == legacy_suite.targets
        )
        assert (
            run_optional_extras_tests.resolve_suite_targets(legacy_suite, w3_root)
            == w3_suite.targets
        )

    # CLI --list honours --repo-root override against a Wave 3 tree.
    rc = run_optional_extras_tests.main(["--list", "--repo-root", str(w3_root)])
    captured = capsys.readouterr()
    assert rc == 0
    assert "test/unit/test_units.py::test_compound_units_agree_with_udunits" in (
        captured.out
    )
    assert "test/e2e/test_standalone_spartacus_errors.py" in captured.out


# ---------------------------------------------------------------------------
# scripts/suews/tolerance_spread.py
# ---------------------------------------------------------------------------


@pytest.mark.core
def test_tolerance_spread_resolves_sample_test_dir_across_layouts(
    tmp_path: Path,
) -> None:
    """tolerance_spread locates test_sample_output.py safely across core and physics."""
    live_dir = tolerance_spread._resolve_sample_test_dir(REPO_ROOT / "test")
    assert live_dir in {REPO_ROOT / "test" / "core", REPO_ROOT / "test" / "physics"}
    assert (live_dir / "test_sample_output.py").is_file()

    legacy_test = tmp_path / "legacy" / "test"
    (legacy_test / "core").mkdir(parents=True)
    (legacy_test / "core" / "test_sample_output.py").write_text(
        "# sample\n", encoding="utf-8"
    )
    assert tolerance_spread._resolve_sample_test_dir(legacy_test) == (
        legacy_test / "core"
    )

    w3_test = tmp_path / "w3" / "test"
    (w3_test / "physics").mkdir(parents=True)
    (w3_test / "physics" / "test_sample_output.py").write_text(
        "# sample\n", encoding="utf-8"
    )
    assert tolerance_spread._resolve_sample_test_dir(w3_test) == w3_test / "physics"

    # Ambiguous (both core and physics) -> RuntimeError.
    (w3_test / "core").mkdir(parents=True)
    (w3_test / "core" / "test_sample_output.py").write_text(
        "# duplicate\n", encoding="utf-8"
    )
    with pytest.raises(RuntimeError, match=r"Ambiguous test_sample_output\.py"):
        tolerance_spread._resolve_sample_test_dir(w3_test)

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


# ---------------------------------------------------------------------------
# Makefile dual-path targets (test, test-qgis, test-rss-growth-contract)
# ---------------------------------------------------------------------------


@pytest.mark.core
@pytest.mark.skipif(
    shutil.which("make") is None,
    reason="Requires make executable on PATH",
)
def test_makefile_dual_path_recipes_resolve_legacy_and_wave3(tmp_path: Path) -> None:
    """Live Makefile test, test-qgis, and test-rss-growth-contract work on both layouts."""
    makefile_text = (REPO_ROOT / "Makefile").read_text(encoding="utf-8")
    assert "TEST_WAVE3_DEFAULT_PATHS" in makefile_text
    assert "test/native/umep" in makefile_text
    assert "test/tooling/test_rss_growth.py" in makefile_text

    for layout, setup_paths, expected_default, expected_qgis, expected_rss in (
        (
            "legacy",
            (
                "test/test_api_surface.py",
                "test/core/test_rss_growth.py",
                "test/data_model/test_dm.py",
                "test/physics/test_p.py",
                "test/io_tests/test_io.py",
                "test/umep/test_u.py",
            ),
            "test/test_api_surface.py test/core test/data_model test/physics test/io_tests",
            "test/umep",
            "test/core/test_rss_growth.py",
        ),
        (
            "wave3",
            (
                "test/tooling/test_rss_growth.py",
                "test/unit/test_dm.py",
                "test/native/test_api_surface.py",
                "test/native/umep/test_u.py",
                "test/physics/test_p.py",
                "test/e2e/test_cli.py",
            ),
            "test/tooling test/unit test/native test/physics test/e2e",
            "test/native/umep",
            "test/tooling/test_rss_growth.py",
        ),
    ):
        repo = tmp_path / layout
        repo.mkdir()
        (repo / "Makefile").write_text(makefile_text, encoding="utf-8")
        for rel in setup_paths:
            path = repo / rel
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_text("# synthetic\n", encoding="utf-8")

        # Exercise `make test` with PYTHON=echo (lint prereqs also echo cleanly).
        test_proc = subprocess.run(
            ["make", "test", "PYTHON=echo"],
            cwd=repo,
            capture_output=True,
            text=True,
            check=False,
        )
        assert test_proc.returncode == 0, test_proc.stderr
        assert f"-m pytest {expected_default} -m not slow and not qgis" in (
            test_proc.stdout
        )

        qgis_proc = subprocess.run(
            ["make", "test-qgis", "PYTHON=echo"],
            cwd=repo,
            capture_output=True,
            text=True,
            check=False,
        )
        assert qgis_proc.returncode == 0, qgis_proc.stderr
        assert f"-m pytest {expected_qgis} -m qgis and native" in qgis_proc.stdout

        rss_proc = subprocess.run(
            ["make", "test-rss-growth-contract", "PYTHON=echo"],
            cwd=repo,
            capture_output=True,
            text=True,
            check=False,
        )
        assert rss_proc.returncode == 0, rss_proc.stderr
        assert f"-m pytest {expected_rss} -q" in rss_proc.stdout

    # Leftover empty/__pycache__ Wave 3 dirs do not suppress legacy tests in Makefile.
    mixed_legacy = tmp_path / "legacy_with_leftover_wave3_cache"
    mixed_legacy.mkdir()
    (mixed_legacy / "Makefile").write_text(makefile_text, encoding="utf-8")
    for rel in (
        "test/test_api_surface.py",
        "test/core/test_units.py",
        "test/umep/test_u.py",
        "test/unit/__pycache__/stale.pyc",
        "test/native/umep/__pycache__/stale.pyc",
    ):
        path = mixed_legacy / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text("# cache\n", encoding="utf-8")
    mixed_test = subprocess.run(
        ["make", "test", "PYTHON=echo"],
        cwd=mixed_legacy,
        capture_output=True,
        text=True,
        check=False,
    )
    assert mixed_test.returncode == 0, mixed_test.stderr
    assert (
        "-m pytest test/test_api_surface.py test/core test/data_model "
        "test/physics test/io_tests -m not slow and not qgis"
    ) in mixed_test.stdout
    mixed_qgis = subprocess.run(
        ["make", "test-qgis", "PYTHON=echo"],
        cwd=mixed_legacy,
        capture_output=True,
        text=True,
        check=False,
    )
    assert mixed_qgis.returncode == 0, mixed_qgis.stderr
    assert "-m pytest test/umep -m qgis and native" in mixed_qgis.stdout


# ---------------------------------------------------------------------------
# Sparse-checkout isolation & layout-constant parity
# ---------------------------------------------------------------------------


@pytest.mark.smoke
@pytest.mark.core
def test_sparse_checkout_lint_scripts_are_self_contained(tmp_path: Path) -> None:
    """Lint scripts run in CI sparse checkouts without scripts/suews/ stay self-contained."""
    assert (
        check_cost_markers.LEGACY_ONLY_SUBDIRS == test_layout_paths.LEGACY_ONLY_SUBDIRS
    )
    assert check_cost_markers.WAVE3_ONLY_SUBDIRS == test_layout_paths.WAVE3_ONLY_SUBDIRS
    assert (
        check_cost_markers.LEGACY_TEST_SUBDIRS == test_layout_paths.LEGACY_TEST_SUBDIRS
    )
    assert check_cost_markers.WAVE3_TEST_SUBDIRS == test_layout_paths.WAVE3_TEST_SUBDIRS
    assert check_test_markers.WAVE3_LAYOUT_DIRS == test_layout_paths.WAVE3_LAYOUT_DIRS
    assert (
        check_test_markers._LEGACY_ONLY_SUBDIRS == test_layout_paths.LEGACY_ONLY_SUBDIRS
    )
    assert (
        check_test_markers._WAVE3_ONLY_SUBDIRS == test_layout_paths.WAVE3_ONLY_SUBDIRS
    )

    lint_dir = tmp_path / "scripts" / "lint"
    lint_dir.mkdir(parents=True)
    for name in (
        "check_cost_markers.py",
        "check_test_duration.py",
        "check_test_markers.py",
    ):
        shutil.copy2(REPO_ROOT / "scripts" / "lint" / name, lint_dir / name)

    for script_name in (
        "check_cost_markers.py",
        "check_test_duration.py",
        "check_test_markers.py",
    ):
        proc = subprocess.run(
            [sys.executable, str(lint_dir / script_name), "--help"],
            cwd=tmp_path,
            capture_output=True,
            text=True,
            check=False,
        )
        assert proc.returncode == 0, proc.stdout + proc.stderr


def test_wave3_detection_ignores_non_test_files_in_legacy_dirs(tmp_path: Path) -> None:
    """Non-test baseline JSON/YAML under test/data_model/ never misclassifies Wave 3 as legacy."""
    for rel in (
        "test/tooling/test_lint.py",
        "test/unit/test_cfg.py",
        "test/native/test_ffi.py",
        "test/physics/test_eb.py",
        "test/e2e/test_cli.py",
    ):
        p = tmp_path / rel
        p.parent.mkdir(parents=True, exist_ok=True)
        p.write_text(
            "import pytest\npytestmark = pytest.mark.unit\ndef test_ok(): pass\n",
            encoding="utf-8",
        )
    # Leave non-test baseline artefacts under test/data_model/ (as in W3-b transition).
    baseline = tmp_path / "test/data_model/known_mutation_gaps.json"
    baseline.parent.mkdir(parents=True, exist_ok=True)
    baseline.write_text("{}\n", encoding="utf-8")
    (tmp_path / "test/core").mkdir(parents=True, exist_ok=True)

    assert test_layout_paths.detect_repo_layout(tmp_path) == "wave3"
    assert check_test_markers._detect_test_tree_layout(tmp_path / "test") == "wave3"

    (tmp_path / "Makefile").write_text(
        (REPO_ROOT / "Makefile").read_text(encoding="utf-8"), encoding="utf-8"
    )
    test_proc = subprocess.run(
        ["make", "test", "PYTHON=echo"],
        cwd=tmp_path,
        capture_output=True,
        text=True,
        check=False,
    )
    assert test_proc.returncode == 0, test_proc.stderr
    assert (
        "-m pytest test/tooling test/unit test/native test/physics test/e2e"
        in test_proc.stdout
    )
