"""Unit tests for dual-path (legacy + Wave 3) support in lint/CI scripts and Makefile."""

from __future__ import annotations

import json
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
    """Legacy and Wave 3 paths classify cleanly and only valid cross-layout pairs match."""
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

    # Valid legacy <-> Wave 3 transitions.
    assert test_layout_paths.is_cross_layout_pair(
        "test/core/test_a.py", "test/unit/test_a.py"
    )
    assert test_layout_paths.is_cross_layout_pair(
        "test/test_api_surface.py", "test/native/test_api_surface.py"
    )
    assert test_layout_paths.is_cross_layout_pair(
        "test/umep/test_plugin.py", "test/native/umep/test_plugin.py"
    )
    assert test_layout_paths.is_cross_layout_pair(
        "test/core/test_sample_output_exact.py",
        "test/physics/test_sample_output_exact.py",
    )
    assert test_layout_paths.is_cross_layout_pair(
        "test/physics/test_snow_ohm_wiring.py",
        "test/e2e/test_snow_ohm_wiring.py",
    )

    # Rejected non-transitions: identical, same layout, same subdir, different name, unknown dir.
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
        "test/physics/sub1/test_a.py", "test/physics/sub2/test_a.py"
    )
    assert not test_layout_paths.is_cross_layout_pair(
        "test/core/test_a.py", "test/unit/test_b.py"
    )
    assert not test_layout_paths.is_cross_layout_pair(
        "test/core/test_a.py", "test/other/test_a.py"
    )


@pytest.mark.core
def test_cross_layout_node_map_prefers_exact_and_rejects_ambiguity() -> None:
    """Exact matches win first; 1-to-1 cross-layout matches pair; ambiguous pairs fail closed."""
    mapping = test_layout_paths.build_cross_layout_node_map(
        [
            "test/core/test_exact.py::test_one",
            "test/unit/test_moved.py::test_two[p1]",
            "test/unit/test_ambig.py::test_three",
            "test/native/test_ambig.py::test_three",
        ],
        [
            "test/core/test_exact.py::test_one",
            "test/core/test_moved.py::test_two[p1]",
            "test/core/test_ambig.py::test_three",
        ],
    )
    assert mapping == {
        "test/core/test_exact.py::test_one": "test/core/test_exact.py::test_one",
        "test/unit/test_moved.py::test_two[p1]": "test/core/test_moved.py::test_two[p1]",
    }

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


@pytest.mark.core
def test_resolve_existing_repo_path_handles_legacy_wave3_missing_and_ambiguous(
    tmp_path: Path,
) -> None:
    """resolve_existing_repo_path resolves uniquely and fails closed on ambiguity."""
    cands = ("test/data_model/a.json", "test/unit/a.json")
    # Neither exists -> returns first candidate so callers emit standard FileNotFoundError.
    assert test_layout_paths.resolve_existing_repo_path(tmp_path, cands) == cands[0]

    # Wave 3 only.
    w3 = tmp_path / "test/unit/a.json"
    w3.parent.mkdir(parents=True)
    w3.write_text("{}", encoding="utf-8")
    assert test_layout_paths.resolve_existing_repo_path(tmp_path, cands) == cands[1]

    # Both exist -> fail closed.
    legacy = tmp_path / "test/data_model/a.json"
    legacy.parent.mkdir(parents=True)
    legacy.write_text("{}", encoding="utf-8")
    with pytest.raises(ValueError, match="ambiguous dual-layout paths"):
        test_layout_paths.resolve_existing_repo_path(tmp_path, cands)

    # Unsafe traversal candidate rejected.
    with pytest.raises(ValueError, match="safe and repo-relative"):
        test_layout_paths.resolve_existing_repo_path(tmp_path, ("../escape.json",))


# ---------------------------------------------------------------------------
# scripts/lint/check_test_markers.py
# ---------------------------------------------------------------------------


@pytest.mark.smoke
@pytest.mark.core
def test_check_test_markers_accepts_wave3_layout_and_native_umep(
    tmp_path: Path, capsys
) -> None:
    """check_test_markers passes on a synthetic Wave 3 tree including test/native/umep/."""
    files = {
        "test/tooling/test_lint.py": "import pytest\npytestmark = pytest.mark.tooling\ndef test_ok(): pass\n",
        "test/unit/test_cfg.py": "import pytest\npytestmark = pytest.mark.unit\ndef test_ok(): pass\n",
        "test/native/test_bridge.py": "import pytest\npytestmark = pytest.mark.native\ndef test_ok(): pass\n",
        "test/native/umep/test_qgis.py": "def test_auto_applied(): pass\n",
        "test/physics/test_flux.py": "import pytest\npytestmark = pytest.mark.physics\ndef test_ok(): pass\n",
        "test/e2e/test_cli.py": "import pytest\npytestmark = [pytest.mark.native, pytest.mark.e2e]\ndef test_ok(): pass\n",
    }
    for rel, content in files.items():
        path = tmp_path / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(content, encoding="utf-8")
    (tmp_path / "Makefile").write_text(
        "TEST_DEFAULT_PATHS := test/tooling test/unit test/native test/physics test/e2e\n",
        encoding="utf-8",
    )

    rc = check_test_markers.main(["check_test_markers.py", str(tmp_path)])
    captured = capsys.readouterr()

    assert rc == 0, captured.err
    assert "1 files pick up a marker via conftest auto-apply" in captured.out
    assert check_test_markers.is_auto_applied(Path("test/umep/test_a.py"))
    assert check_test_markers.is_auto_applied(Path("test/native/umep/test_a.py"))
    assert not check_test_markers.is_auto_applied(Path("test/native/test_a.py"))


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
    # test_scale moved from test/core -> test/unit so only test_new_case is counted as added.
    assert report.budget_delta.added_test_count == 1
    assert report.budget_delta.added_tests_cpu_seconds == pytest.approx(0.5)
    assert report.budget_delta.baseline_cpu_seconds == pytest.approx(1.5)
    assert report.budget_delta.delta_cpu_seconds == pytest.approx(1.5)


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
    # Current run is on Wave 3 paths on a 2x slower runner; normalised total matches 12.0 s.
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
    )
    assert lane_result.status == "ok"
    assert not lane_result.regressed
    assert len(scaled) == 6
    assert lane_result.artefacts[0].matched_references == 5
    assert lane_result.artefacts[0].runner_factor == pytest.approx(2.0)
    assert lane_result.scaled_total_seconds == pytest.approx(12.0)
    assert len(lane_result.top_changed_tests) == 1
    assert lane_result.top_changed_tests[0].baseline_cpu_seconds == pytest.approx(2.0)


# ---------------------------------------------------------------------------
# scripts/lint/check_physics_tier_delta.py
# ---------------------------------------------------------------------------


@pytest.mark.core
def test_check_physics_tier_delta_matches_legacy_to_wave3_moves() -> None:
    """check_physics_tier_delta accepts legacy <-> Wave 3 moves without weakening strictness."""
    legacy_pattern = (
        "test/core/test_ehc_reference.py::"
        "test_default_ehc_matches_committed_reference[ehc_facets]"
    )
    wave3_node = (
        "test/physics/test_ehc_reference.py::"
        "test_default_ehc_matches_committed_reference[ehc_facets]"
    )
    assert check_physics_tier_delta.node_id_matches(wave3_node, legacy_pattern)
    assert check_physics_tier_delta.check_tier_delta([wave3_node], [legacy_pattern]).ok

    # Same-layout mismatch or unknown subdir must still fail.
    assert not check_physics_tier_delta.node_id_matches(
        "test/data_model/test_ehc_reference.py::"
        "test_default_ehc_matches_committed_reference[ehc_facets]",
        legacy_pattern,
    )
    assert not check_physics_tier_delta.node_id_matches(
        "test/other/test_ehc_reference.py::"
        "test_default_ehc_matches_committed_reference[ehc_facets]",
        legacy_pattern,
    )
    assert not check_physics_tier_delta.node_id_matches(
        "test/physics/test_ehc_reference.py::other_test",
        legacy_pattern,
    )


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
    """Optional-extras runner resolves legacy targets today and Wave 3 targets after move."""
    # On live repo (legacy layout), resolved targets equal configured targets exactly.
    for suite in run_optional_extras_tests.OPTIONAL_TEST_SUITES:
        assert (
            run_optional_extras_tests.resolve_suite_targets(suite, REPO_ROOT)
            == suite.targets
        )

    # On a synthetic Wave 3 tree, all four suites resolve cleanly.
    w3_files = (
        "test/unit/test_units.py",
        "test/unit/test_unit_metadata.py",
        "test/native/test_gen_epw_resample.py",
        "test/physics/test_standalone_spartacus_errors.py",
        "test/unit/test_release_compat.py",
    )
    for rel in w3_files:
        path = tmp_path / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text("# synthetic\n", encoding="utf-8")

    assert run_optional_extras_tests.resolve_suite_targets(
        run_optional_extras_tests.SUITE_BY_NAME["cf_units"], tmp_path
    ) == (
        "test/unit/test_units.py::test_every_symbol_is_valid_udunits_with_the_same_scale",
        "test/unit/test_units.py::test_compound_units_agree_with_udunits",
        "test/unit/test_unit_metadata.py::test_unit_metadata_cf_units_when_available",
    )
    assert run_optional_extras_tests.resolve_suite_targets(
        run_optional_extras_tests.SUITE_BY_NAME["pvlib"], tmp_path
    ) == ("test/native/test_gen_epw_resample.py::TestGenEpwMultiIndexInput",)
    assert run_optional_extras_tests.resolve_suite_targets(
        run_optional_extras_tests.SUITE_BY_NAME["standalone_spartacus"], tmp_path
    ) == ("test/physics/test_standalone_spartacus_errors.py",)
    assert run_optional_extras_tests.resolve_suite_targets(
        run_optional_extras_tests.SUITE_BY_NAME["release_compat"], tmp_path
    ) == ("test/unit/test_release_compat.py",)

    # Ambiguous cross-layout copies fail closed.
    dup = tmp_path / "test/tooling/test_units.py"
    dup.parent.mkdir(parents=True, exist_ok=True)
    dup.write_text("# duplicate\n", encoding="utf-8")
    with pytest.raises(RuntimeError, match="Ambiguous dual-layout target"):
        run_optional_extras_tests.resolve_target(
            "test/core/test_units.py::test_x", tmp_path
        )


# ---------------------------------------------------------------------------
# scripts/suews/tolerance_spread.py
# ---------------------------------------------------------------------------


@pytest.mark.core
def test_tolerance_spread_resolves_sample_test_dir_across_layouts(
    tmp_path: Path,
) -> None:
    """tolerance_spread locates test_sample_output.py in test/core or test/physics."""
    assert tolerance_spread._resolve_sample_test_dir(REPO_ROOT / "test") == (
        REPO_ROOT / "test" / "core"
    )

    # Wave 3 only (test/physics/test_sample_output.py).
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


# ---------------------------------------------------------------------------
# Makefile dual-path targets
# ---------------------------------------------------------------------------


@pytest.mark.core
@pytest.mark.skipif(
    shutil.which("make") is None,
    reason="Requires make executable on PATH",
)
def test_makefile_dual_path_recipes_resolve_legacy_and_wave3(tmp_path: Path) -> None:
    """Makefile test-qgis and test-rss-growth-contract resolve both legacy and Wave 3 paths."""
    makefile_text = (REPO_ROOT / "Makefile").read_text(encoding="utf-8")
    assert "test/native/umep" in makefile_text
    assert "test/tooling/test_rss_growth.py" in makefile_text

    # Run the exact Make target recipes against synthetic legacy and Wave 3 trees using echo as PYTHON.
    for layout, setup_paths, expected_qgis, expected_rss in (
        (
            "legacy",
            ("test/umep/test_u.py", "test/core/test_rss_growth.py"),
            "test/umep",
            "test/core/test_rss_growth.py",
        ),
        (
            "wave3",
            ("test/native/umep/test_u.py", "test/tooling/test_rss_growth.py"),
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


# ---------------------------------------------------------------------------
# Sparse-checkout isolation & layout-constant parity
# ---------------------------------------------------------------------------


@pytest.mark.smoke
@pytest.mark.core
def test_sparse_checkout_lint_scripts_are_self_contained(tmp_path: Path) -> None:
    """Lint scripts run in CI sparse checkouts without scripts/suews/ stay self-contained."""
    assert (
        check_cost_markers.LEGACY_TEST_SUBDIRS == test_layout_paths.LEGACY_TEST_SUBDIRS
    )
    assert check_cost_markers.WAVE3_TEST_SUBDIRS == test_layout_paths.WAVE3_TEST_SUBDIRS
    assert check_test_markers.WAVE3_LAYOUT_DIRS == test_layout_paths.WAVE3_LAYOUT_DIRS

    # Isolated copy matching CI sparse-checkout: ONLY scripts/lint/ files, no scripts/suews/.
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
