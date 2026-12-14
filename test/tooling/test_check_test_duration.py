"""Contract tests for the Gate G6 CI test-duration guard.

`scripts/lint/check_test_duration.py` normalises each Linux cp312 metrics
artefact (including multi-shard API runs) against a committed baseline
(`scripts/lint/test_duration_baseline.json`), aggregates shards per lane, and
reports (a) new or changed tests over the cost-marker thresholds without the
matching marker and (b) normalised lane totals more than 10% above baseline.
"""

from __future__ import annotations

from dataclasses import replace
from datetime import UTC, datetime
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import stat
import subprocess
import sys
from typing import Any

import pytest
import yaml

REPO_ROOT = Path(__file__).resolve().parents[2]
if str(REPO_ROOT) not in sys.path:
    sys.path.insert(0, str(REPO_ROOT))

from scripts.lint import check_cost_markers as cost_markers  # noqa: E402
from scripts.lint import check_test_duration as guard  # noqa: E402

pytestmark = [pytest.mark.tooling, pytest.mark.contract("C-TOOLING")]


def _record(
    node_id: str,
    *,
    call: float,
    setup: float = 0.0,
    markers: tuple[str, ...] = ("api",),
    outcome: str = "passed",
    reasons: dict[str, str] | None = None,
) -> dict[str, Any]:
    phases = {"setup": setup, "call": call, "teardown": 0.0, "total": setup + call}
    return {
        "cpu_method": "os.times",
        "cpu_seconds": phases,
        "marker_reasons": reasons or {},
        "markers": sorted(markers),
        "node_id": node_id,
        "outcome": outcome,
        "wall_seconds": {key: value * 1.2 for key, value in phases.items()},
    }


def _write_artefact(path: Path, records: list[dict[str, Any]]) -> Path:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(
        json.dumps({"schema_version": 2, "tests": records}), encoding="utf-8"
    )
    return path


def _shard_of(node_id: str, total: int) -> int:
    digest = hashlib.sha256(node_id.encode("utf-8")).digest()
    return int.from_bytes(digest[:8], "big") % total + 1


def _synthetic_baseline() -> guard.DurationBaseline:
    api_refs = {f"test/core/test_ref_{i:02d}.py::test_r": 2.0 for i in range(40)}
    phys_refs = {f"test/physics/test_ref_{i:02d}.py::test_p": 3.0 for i in range(10)}
    return guard.DurationBaseline(
        schema_version=guard.BASELINE_SCHEMA_VERSION,
        phase="call",
        min_reference_seconds=1.0,
        max_references_per_lane=200,
        generated_from_runs=("1001", "1002"),
        lanes={
            "api": guard.LaneBaseline("api", 80.0, 40, api_refs),
            "physics": guard.LaneBaseline("physics", 30.0, 10, phys_refs),
        },
    )


def _api_only_baseline() -> guard.DurationBaseline:
    full = _synthetic_baseline()
    return guard.DurationBaseline(
        schema_version=full.schema_version,
        phase=full.phase,
        min_reference_seconds=full.min_reference_seconds,
        max_references_per_lane=full.max_references_per_lane,
        generated_from_runs=full.generated_from_runs,
        lanes={"api": full.lanes["api"]},
    )


def _artefact_from_costs(
    source: str,
    lane: str,
    items: list[tuple[str, float, tuple[str, ...]]],
    *,
    outcome: str = "passed",
    reasons: dict[str, tuple[tuple[str, str], ...]] | None = None,
) -> guard.ArtefactTests:
    reason_map = reasons or {}
    tests = tuple(
        cost_markers.TestCost(
            node_id=node_id,
            markers=tuple(sorted(markers)),
            cpu_seconds=cpu,
            wall_seconds=cpu * 1.2,
            source=source,
            outcome=outcome,
            marker_reasons=reason_map.get(node_id, ()),
        )
        for node_id, cpu, markers in items
    )
    return guard.ArtefactTests(source=source, lane=lane, tests=tests)


@pytest.mark.smoke
@pytest.mark.core
def test_bimodal_runners_normalise_without_false_positive() -> None:
    """Fast API (0.65x) and slow physics (1.60x) in one run both pass within 10%."""
    baseline = _synthetic_baseline()
    api_items = [
        (nid, cpu * 0.65, ("api",))
        for nid, cpu in baseline.lanes["api"].reference_tests.items()
    ]
    phys_items = [
        (nid, cpu * 1.60, ("physics",))
        for nid, cpu in baseline.lanes["physics"].reference_tests.items()
    ]
    report = guard.check_durations(
        [
            _artefact_from_costs("api-cp312-manylinux-x86_64.json", "api", api_items),
            _artefact_from_costs(
                "physics-cp312-manylinux-x86_64-pytest.json", "physics", phys_items
            ),
        ],
        baseline,
        changed_test_files=[],
    )

    assert report.ok
    assert report.lanes["api"].status == "ok"
    assert report.lanes["physics"].status == "ok"
    assert report.lanes["api"].scaled_total_seconds == pytest.approx(80.0)
    assert report.lanes["physics"].scaled_total_seconds == pytest.approx(30.0)
    assert report.lanes["api"].artefacts[0].runner_factor == pytest.approx(0.65)
    assert report.lanes["physics"].artefacts[0].runner_factor == pytest.approx(1.60)
    assert report.annotations() == []


@pytest.mark.smoke
@pytest.mark.core
def test_four_way_sharded_api_aggregates_across_mixed_speed_runners() -> None:
    """Four API shards on mixed fast/slow VMs normalise per shard before summing."""
    baseline = _api_only_baseline()
    shard_factors = {1: 0.65, 2: 1.55, 3: 0.70, 4: 1.50}
    shard_artefacts: list[guard.ArtefactTests] = []
    for shard_idx in range(1, 5):
        factor = shard_factors[shard_idx]
        items = [
            (nid, cpu * factor, ("api",))
            for nid, cpu in baseline.lanes["api"].reference_tests.items()
            if _shard_of(nid, 4) == shard_idx
        ]
        shard_artefacts.append(
            _artefact_from_costs(
                f"api-cp312-manylinux-x86_64-shard-{shard_idx}-of-4.json",
                "api",
                items,
            )
        )

    # Also test a genuine +15% regression injected into shard 1 only.
    regressed_shards = list(shard_artefacts)
    extra = cost_markers.TestCost(
        node_id="test/core/test_added.py::test_extra",
        markers=("api",),
        cpu_seconds=12.0 * shard_factors[1],  # 12.0 s normalised -> +15% on 80 s lane
        wall_seconds=12.0,
        source=regressed_shards[0].source,
    )
    regressed_shards[0] = guard.ArtefactTests(
        source=regressed_shards[0].source,
        lane="api",
        tests=(*regressed_shards[0].tests, extra),
    )

    clean = guard.check_durations(shard_artefacts, baseline, changed_test_files=[])
    assert clean.ok
    assert clean.lanes["api"].measured_count == 40
    assert clean.lanes["api"].scaled_total_seconds == pytest.approx(80.0)
    assert "4 shards" in clean.lanes["api"].factor_summary()

    slowed = guard.check_durations(
        regressed_shards,
        baseline,
        changed_test_files=["test/core/test_added.py"],
    )
    assert not slowed.ok
    assert slowed.lanes["api"].regressed is True
    assert slowed.lanes["api"].delta_ratio == pytest.approx(0.15)
    assert slowed.lanes["api"].measured_count == 41
    # 12.0 s normalised is inside the medium band (10 * 2 = 20), so no marker warning.
    assert slowed.marker_warnings == []
    annotations = slowed.annotations()
    assert len(annotations) == 1
    assert "::warning title=Test duration regression::api lane" in annotations[0]


@pytest.mark.smoke
@pytest.mark.core
def test_normalised_cost_marker_check_reuses_policy_and_excludes_unchanged_files() -> None:
    """Changed tests are judged on normalised call CPU-s with medium=10, slow=30, band=2."""
    baseline = _api_only_baseline()
    # Fast runner (0.65x): a raw 15 s unmarked test normalises to 23.1 s (>= 20 s -> medium).
    # Raw check_cost_markers would miss 15 s; normalised guard catches it.
    # A raw 6 s test (9.2 s normalised) must NOT be flagged (no competing 5 s rule).
    # An unmarked 40 s test in an UNCHANGED file is ignored when changed_test_files is given.
    fast = 0.65
    api_items = [
        (nid, cpu * fast, ("api",))
        for nid, cpu in baseline.lanes["api"].reference_tests.items()
    ]
    api_items.extend([
        ("test/core/test_changed.py::test_unmarked_medium_fast_vm", 15.0, ("api",)),
        ("test/core/test_changed.py::test_medium_over_slow", 42.0, ("api", "medium")),
        ("test/core/test_changed.py::test_six_second_fast", 6.0, ("api",)),
        ("test/core/test_changed.py::test_cheap_medium_ok_for_guard", 0.5, ("api", "medium")),
        ("test/core/test_changed.py::test_slow_reason", 0.2, ("api", "slow")),
        ("test/core/test_untouched.py::test_preexisting_heavy", 40.0, ("api",)),
    ])
    artefact = _artefact_from_costs(
        "api-cp312-manylinux-x86_64.json",
        "api",
        api_items,
        reasons={
            "test/core/test_changed.py::test_slow_reason": (
                ("slow", "non-CPU reason"),
            )
        },
    )

    report = guard.check_durations(
        [artefact],
        baseline,
        changed_test_files=["./test/core/test_changed.py"],
        max_regression=5.0,  # isolate check (a) from lane-total warning
    )

    assert not report.ok
    by_node = {w.node_id: (w.kind, w.wanted) for w in report.marker_warnings}
    assert by_node == {
        "test/core/test_changed.py::test_unmarked_medium_fast_vm": (
            "unmarked-over-medium",
            "medium",
        ),
        "test/core/test_changed.py::test_medium_over_slow": (
            "medium-over-slow",
            "slow",
        ),
    }
    assert report.checked_changed_tests == 5
    # Slow runner (1.6x): a raw 24 s unmarked test normalises to 15 s (< 20 s) -> clean.
    slow_items = [
        (nid, cpu * 1.6, ("api",))
        for nid, cpu in baseline.lanes["api"].reference_tests.items()
    ]
    slow_items.append(("test/core/test_changed.py::test_ok_on_slow_vm", 24.0, ("api",)))
    slow_report = guard.check_durations(
        [_artefact_from_costs("api-cp312-manylinux-x86_64.json", "api", slow_items)],
        baseline,
        changed_test_files=["test/core/test_changed.py"],
        max_regression=5.0,
    )
    assert slow_report.ok
    assert slow_report.marker_warnings == []


def test_changed_reference_files_are_excluded_from_runner_factor() -> None:
    """Slowing down a changed reference file cannot hide itself in the runner factor."""
    baseline = _synthetic_baseline()
    # Suppose 10 reference tests live in one changed file and all slow down 5x;
    # the remaining 30 unchanged reference tests still hold the runner factor at 1.0x.
    changed_file = "test/core/test_big_ref.py"
    refs = {
        **{f"{changed_file}::test_c{i:02d}": 2.0 for i in range(10)},
        **{f"test/core/test_unchanged_{i:02d}.py::test_u": 2.0 for i in range(30)},
    }
    custom_base = guard.DurationBaseline(
        schema_version=guard.BASELINE_SCHEMA_VERSION,
        phase="call",
        min_reference_seconds=1.0,
        max_references_per_lane=200,
        generated_from_runs=("1",),
        lanes={"api": guard.LaneBaseline("api", 80.0, 40, refs)},
    )
    items = [
        (nid, 10.0 if nid.startswith(changed_file) else 2.0, ("api",))
        for nid in refs
    ]
    report = guard.check_durations(
        [_artefact_from_costs("api-cp312-manylinux-x86_64.json", "api", items)],
        custom_base,
        changed_test_files=[changed_file],
    )

    assert report.lanes["api"].artefacts[0].matched_references == 30
    assert report.lanes["api"].artefacts[0].runner_factor == pytest.approx(1.0)
    assert report.lanes["api"].regressed is True
    assert report.lanes["api"].delta_ratio == pytest.approx(1.0)  # 160 vs 80


def _banded_baseline() -> tuple[guard.DurationBaseline, dict[str, float]]:
    """Baseline with 30 light (1.5 s) and 8 heavy (8 s) reference tests in one lane."""
    refs = {
        **{f"test/core/test_light_{i:02d}.py::test_l": 1.5 for i in range(30)},
        **{f"test/core/test_heavy_{i:02d}.py::test_h": 8.0 for i in range(8)},
    }
    baseline = guard.DurationBaseline(
        schema_version=guard.BASELINE_SCHEMA_VERSION,
        phase="call",
        min_reference_seconds=1.0,
        max_references_per_lane=200,
        generated_from_runs=("1",),
        lanes={"api": guard.LaneBaseline("api", sum(refs.values()), len(refs), refs)},
    )
    return baseline, refs


def test_heavy_tests_slowing_more_on_a_slow_runner_are_not_a_regression() -> None:
    """Heavy tests running 20% further behind the light ones on a slow runner stay within threshold.

    A single median factor follows the light majority and would read this lane
    about 12% high (#2579); each band is scaled by its own median instead.
    """
    baseline, refs = _banded_baseline()
    items = [
        (
            nid,
            cpu * 1.25 * (1.2 if cpu >= guard.HEAVY_REFERENCE_SECONDS else 1.0),
            ("api",),
        )
        for nid, cpu in refs.items()
    ]
    report = guard.check_durations(
        [_artefact_from_costs("api-cp312-manylinux-x86_64.json", "api", items)],
        baseline,
        changed_test_files=[],
    )

    assert report.lanes["api"].regressed is False
    assert report.lanes["api"].delta_ratio == pytest.approx(0.0)
    assert report.lanes["api"].artefacts[0].runner_factor == pytest.approx(1.25)


def test_one_heavy_reference_slowing_down_is_still_a_regression() -> None:
    """One heavy test in an unchanged file running 4x slower cannot hide in its band's factor."""
    baseline, refs = _banded_baseline()
    slow_node = "test/core/test_heavy_00.py::test_h"
    items = [
        (nid, cpu * (4.0 if nid == slow_node else 1.0), ("api",))
        for nid, cpu in refs.items()
    ]
    report = guard.check_durations(
        [_artefact_from_costs("api-cp312-manylinux-x86_64.json", "api", items)],
        baseline,
        changed_test_files=[],
    )

    assert report.lanes["api"].regressed is True
    assert report.lanes["api"].delta_ratio == pytest.approx(24.0 / 109.0)


def test_references_keep_their_baseline_band_when_the_bands_disagree() -> None:
    """Light references just under the band edge are not scaled as heavy on a faster heavy band.

    Five 4.9 s light and six 5.1 s heavy references; heavy tests run at 0.8x and
    light ones at 1.0x, so the overall median is 0.8 and 4.9 / 0.8 crosses the
    edge. Scaling by the band of each reference's baseline cost keeps the
    unchanged suite at +0%.
    """
    refs = {
        **{f"test/core/test_edge_l_{i}.py::test_l": 4.9 for i in range(5)},
        **{f"test/core/test_edge_h_{i}.py::test_h": 5.1 for i in range(6)},
    }
    baseline = guard.DurationBaseline(
        schema_version=guard.BASELINE_SCHEMA_VERSION,
        phase="call",
        min_reference_seconds=1.0,
        max_references_per_lane=200,
        generated_from_runs=("1",),
        lanes={"api": guard.LaneBaseline("api", sum(refs.values()), len(refs), refs)},
    )
    items = [
        (nid, cpu * (0.8 if cpu >= guard.HEAVY_REFERENCE_SECONDS else 1.0), ("api",))
        for nid, cpu in refs.items()
    ]
    report = guard.check_durations(
        [_artefact_from_costs("api-cp312-manylinux-x86_64.json", "api", items)],
        baseline,
        changed_test_files=[],
    )

    assert report.lanes["api"].artefacts[0].runner_factor == pytest.approx(0.8)
    assert report.lanes["api"].delta_ratio == pytest.approx(0.0)
    assert report.lanes["api"].regressed is False


def test_non_reference_tests_near_the_band_edge_stay_in_their_band() -> None:
    """Unreferenced 4.9 s tests are not scaled as heavy when the heavy band runs faster.

    Light references at 1.0x and heavy ones at 0.8x put the overall median at
    0.8; placing the 20 unreferenced light tests by their cost over that median
    would scale them as heavy and read the unchanged suite about 16% high.
    """
    refs = {
        **{f"test/core/test_nr_l_{i}.py::test_l": 4.9 for i in range(5)},
        **{f"test/core/test_nr_h_{i}.py::test_h": 5.1 for i in range(6)},
    }
    others = [f"test/core/test_nr_o_{i:02d}.py::test_o" for i in range(20)]
    total = sum(refs.values()) + 4.9 * len(others)
    baseline = guard.DurationBaseline(
        schema_version=guard.BASELINE_SCHEMA_VERSION,
        phase="call",
        min_reference_seconds=1.0,
        max_references_per_lane=200,
        generated_from_runs=("1",),
        lanes={"api": guard.LaneBaseline("api", total, len(refs) + len(others), refs)},
    )
    items = [
        (nid, cpu * (0.8 if cpu >= guard.HEAVY_REFERENCE_SECONDS else 1.0), ("api",))
        for nid, cpu in refs.items()
    ] + [(nid, 4.9, ("api",)) for nid in others]
    report = guard.check_durations(
        [_artefact_from_costs("api-cp312-manylinux-x86_64.json", "api", items)],
        baseline,
        changed_test_files=[],
    )

    assert report.lanes["api"].artefacts[0].runner_factor == pytest.approx(0.8)
    assert report.lanes["api"].delta_ratio == pytest.approx(0.0)


def test_new_heavy_test_is_judged_for_its_marker_with_the_heavy_band_factor() -> None:
    """A new unmarked 28 CPU-s test on a runner whose heavy band runs at 1.5x is not flagged.

    Normalised with the heavy band it is 18.7 s, under the 20 s unmarked limit;
    with the overall factor (1.25x) it would read 22.4 s and draw a false warning.
    """
    baseline, refs = _banded_baseline()
    new_node = "test/core/test_new_heavy.py::test_n"
    items = [
        (nid, cpu * (1.5 if cpu >= guard.HEAVY_REFERENCE_SECONDS else 1.25), ("api",))
        for nid, cpu in refs.items()
    ]
    items.append((new_node, 28.0, ("api",)))
    report = guard.check_durations(
        [_artefact_from_costs("api-cp312-manylinux-x86_64.json", "api", items)],
        baseline,
        changed_test_files=["test/core/test_new_heavy.py"],
        max_regression=5.0,
    )

    assert report.lanes["api"].artefacts[0].runner_factor == pytest.approx(1.25)
    assert report.marker_warnings == []
    changed = report.lanes["api"].top_changed_tests
    assert [td.node_id for td in changed] == [new_node]
    assert changed[0].scaled_cpu_seconds == pytest.approx(28.0 / 1.5)


def test_shard_with_too_few_heavy_references_falls_back_and_shards_aggregate() -> None:
    """One shard estimates its own heavy band; another, with three heavy references, falls back.

    Shard 1 runs light tests at 1.25x and heavy at 1.5x; shard 2 runs every test
    at 0.8x but holds only three heavy references, so its heavy band uses the
    overall median. Both normalise exactly, so the aggregated lane is at +0%.
    """
    baseline, refs = _banded_baseline()
    light = [nid for nid, cpu in refs.items() if cpu < guard.HEAVY_REFERENCE_SECONDS]
    heavy = [nid for nid, cpu in refs.items() if cpu >= guard.HEAVY_REFERENCE_SECONDS]
    shard1 = [(nid, refs[nid] * 1.25, ("api",)) for nid in light[:15]] + [
        (nid, refs[nid] * 1.5, ("api",)) for nid in heavy[:5]
    ]
    shard2 = [(nid, refs[nid] * 0.8, ("api",)) for nid in light[15:] + heavy[5:]]
    report = guard.check_durations(
        [
            _artefact_from_costs(
                "api-cp312-manylinux-x86_64-shard-1-of-2.json", "api", shard1
            ),
            _artefact_from_costs(
                "api-cp312-manylinux-x86_64-shard-2-of-2.json", "api", shard2
            ),
        ],
        baseline,
        changed_test_files=[],
    )

    assert report.lanes["api"].scaled_total_seconds == pytest.approx(109.0)
    assert report.lanes["api"].regressed is False


def test_banded_baseline_round_trip_normalises_mixed_band_speeds(tmp_path: Path) -> None:
    """Baselines built from runs with different light and heavy speeds evaluate a third run at +0%."""
    light = [f"test/core/test_rt_l_{i:02d}.py::test_l" for i in range(30)]
    heavy = [f"test/core/test_rt_h_{i:02d}.py::test_h" for i in range(8)]
    phys = [f"test/physics/test_rt_p_{i:02d}.py::test_p" for i in range(10)]

    def write_run(run_dir: Path, light_factor: float, heavy_factor: float) -> None:
        _write_artefact(
            run_dir / "api" / "api-cp312-manylinux-x86_64.json",
            [_record(nid, call=1.5 * light_factor) for nid in light]
            + [_record(nid, call=8.0 * heavy_factor) for nid in heavy],
        )
        _write_artefact(
            run_dir / "physics" / "physics-cp312-manylinux-x86_64-pytest.json",
            [_record(nid, call=3.0, markers=("physics",)) for nid in phys],
        )

    run_dirs = [tmp_path / f"run_{i}" for i in range(3)]
    for run_dir, (lf, hf) in zip(run_dirs, [(1.0, 1.0), (1.25, 1.5), (0.8, 0.9)]):
        write_run(run_dir, lf, hf)
    baseline = guard.build_baseline(run_dirs)
    assert baseline.lanes["api"].total_cpu_seconds == pytest.approx(109.0)

    eval_dir = tmp_path / "eval"
    write_run(eval_dir, 1.1, 1.4)
    report = guard.check_durations(
        guard.load_artefacts([eval_dir]),
        baseline,
        changed_test_files=[],
    )
    assert report.lanes["api"].delta_ratio == pytest.approx(0.0, abs=1e-9)


def test_every_test_near_the_heavy_edge_is_a_reference_beyond_the_sample_cap() -> None:
    """Tests of ``PINNED_REFERENCE_SECONDS`` or more are always references; the cap limits the rest."""
    median_costs = {
        **{f"test/unit/test_p_{i:02d}.py::test_p": 4.0 + 0.1 * i for i in range(12)},
        **{f"test/unit/test_s_{i:02d}.py::test_s": 2.0 for i in range(20)},
        "test/unit/test_tiny.py::test_t": 0.5,
    }

    selected = guard._select_reference_nodes(
        median_costs, min_reference_seconds=1.0, max_references_per_lane=5
    )

    pinned = {nid for nid, cost in median_costs.items() if cost >= 4.0}
    assert guard.PINNED_REFERENCE_SECONDS == pytest.approx(4.0)
    assert pinned <= set(selected)
    assert len(selected) == len(pinned) + 5
    assert "test/unit/test_tiny.py::test_t" not in selected
    assert selected == sorted(selected)
    assert selected == guard._select_reference_nodes(
        dict(reversed(list(median_costs.items()))),
        min_reference_seconds=1.0,
        max_references_per_lane=5,
    )
    # A floor above the pin threshold limits the sample, never the pinned set.
    assert guard._select_reference_nodes(
        median_costs, min_reference_seconds=6.0, max_references_per_lane=5
    ) == sorted(pinned)


def test_baseline_from_runs_with_opposite_band_skews_reads_unchanged_runs_at_zero(
    tmp_path: Path,
) -> None:
    """Heavy tests just above the edge keep their band whichever way the runs' bands lean (#2598).

    Twenty 5.1 s tests and thirty 2 s tests (their median costs over the
    runs), with a sample cap of fifteen. Two of the three baseline runs have
    the heavy band faster than the light band and one has it slower. Sampled
    like the light tests, six 5.1 s tests would be references (enough for the
    heavy band's own median) and fourteen would not; those would be placed by
    their measured cost and, in the two runs with the faster heavy band,
    scaled as light, so the committed total would come out low and an
    unchanged run with the slower heavy band would read high.
    """
    light = [f"test/core/test_ob_l_{i:02d}.py::test_l" for i in range(30)]
    heavy = [f"test/core/test_ob_h_{i:02d}.py::test_h" for i in range(20)]
    phys = [f"test/physics/test_ob_p_{i:02d}.py::test_p" for i in range(10)]

    def write_run(run_dir: Path, light_factor: float, heavy_factor: float) -> None:
        _write_artefact(
            run_dir / "api" / "api-cp312-manylinux-x86_64.json",
            [_record(nid, call=2.0 * light_factor) for nid in light]
            + [_record(nid, call=5.1 * heavy_factor) for nid in heavy],
        )
        _write_artefact(
            run_dir / "physics" / "physics-cp312-manylinux-x86_64-pytest.json",
            [_record(nid, call=3.0, markers=("physics",)) for nid in phys],
        )

    run_dirs = [tmp_path / f"run_{i}" for i in range(3)]
    for run_dir, (lf, hf) in zip(run_dirs, [(1.0, 0.9), (1.1, 1.0), (0.8, 1.2)]):
        write_run(run_dir, lf, hf)
    baseline = guard.build_baseline(run_dirs, max_references_per_lane=15)

    for name, (lf, hf) in {"faster": (1.0, 0.9), "slower": (0.8, 1.2)}.items():
        eval_dir = tmp_path / f"eval_{name}"
        write_run(eval_dir, lf, hf)
        report = guard.check_durations(
            guard.load_artefacts([eval_dir]),
            baseline,
            changed_test_files=[],
        )
        assert report.lanes["api"].delta_ratio == pytest.approx(0.0, abs=1e-9), name

    api = baseline.lanes["api"]
    assert api.total_cpu_seconds == pytest.approx(30 * 2.0 + 20 * 5.1)
    assert set(heavy) <= set(api.reference_tests)


def test_unpinned_test_is_placed_by_measured_cost_over_the_larger_band_factor() -> None:
    """Documented bound: a 3.9 s test, not a reference, is placed by its measured cost.

    It is placed as heavy once its measured cost divided by the larger band
    factor reaches 5 s. With the heavy band slower (light 1.0x, heavy 2.0x)
    that is at 10 s, so 5.1 s and 9.9 s stay light (dividing by the light
    factor alone would place 5.1 s as heavy). With the heavy band faster
    (light 1.0x, heavy 0.8x) it is at 5 s, 28% above this test's 3.9 s
    baseline cost; the least such slowdown approaches 25% for a test just
    under ``PINNED_REFERENCE_SECONDS``.
    """
    refs = {
        **{f"test/core/test_ub_l_{i}.py::test_l": 2.0 for i in range(5)},
        **{f"test/core/test_ub_h_{i}.py::test_h": 6.0 for i in range(5)},
    }
    baseline = guard.LaneBaseline("api", sum(refs.values()) + 3.9, 11, refs)
    other = "test/core/test_ub_other.py::test_o"
    cases = {
        2.0: ((5.1, 1.0), (9.9, 1.0), (10.0, 2.0)),
        0.8: ((4.99, 1.0), (5.0, 0.8)),
    }
    for heavy_factor, checks in cases.items():
        for measured, expected_factor in checks:
            items = [
                (
                    nid,
                    cpu
                    * (heavy_factor if cpu >= guard.HEAVY_REFERENCE_SECONDS else 1.0),
                    ("api",),
                )
                for nid, cpu in refs.items()
            ] + [(other, measured, ("api",))]
            _scale, scaled, _ = guard._scale_artefact(
                _artefact_from_costs("api-cp312-manylinux-x86_64.json", "api", items),
                baseline,
                set(),
                min_reference_matches=5,
            )
            factors = {item.test.node_id: item.runner_factor for item in scaled}
            assert factors[other] == pytest.approx(expected_factor), (
                heavy_factor,
                measured,
            )


def test_shard_short_of_heavy_references_loses_the_band_correction() -> None:
    """Documented limit: a shard with too few heavy references loses the heavy-band correction.

    Light tests run at 1.25x on median and heavy ones at 1.5x. Shard 2 holds
    only three heavy references, so its heavy tests are scaled by its overall
    median as the single-median estimator did before #2580. Its light tests
    are spread (seven at 1.2x, one at 1.25x, seven at 1.3x), so the overall
    median (1.3x) differs from the light median (1.25x), which the light band
    keeps because it has enough references of its own. The lane then reads
    3 x 8 x (1.5 / 1.3 - 1) s high, about +3.4%; the unsharded lane reads
    +0%. Pooling heavy references across shards is not used because it is
    unreliable across runners whose heavy tests lag by different amounts
    (``band_factors``).
    """
    baseline, refs = _banded_baseline()
    light = [nid for nid, cpu in refs.items() if cpu < guard.HEAVY_REFERENCE_SECONDS]
    heavy = [nid for nid, cpu in refs.items() if cpu >= guard.HEAVY_REFERENCE_SECONDS]
    shard_1 = light[:15] + heavy[:5]
    shard_2 = light[15:] + heavy[5:]
    ratio = dict.fromkeys(light, 1.25) | dict.fromkeys(heavy, 1.5)
    ratio |= dict.fromkeys(light[15:22], 1.2) | dict.fromkeys(light[23:30], 1.3)

    def run(name: str, nids: list[str]) -> guard.ArtefactTests:
        return _artefact_from_costs(
            name, "api", [(nid, refs[nid] * ratio[nid], ("api",)) for nid in nids]
        )

    shard_2_artefact = run("api-cp312-manylinux-x86_64-shard-2-of-2.json", shard_2)
    sharded = guard.check_durations(
        [
            run("api-cp312-manylinux-x86_64-shard-1-of-2.json", shard_1),
            shard_2_artefact,
        ],
        baseline,
        changed_test_files=[],
    )
    unsharded = guard.check_durations(
        [run("api-cp312-manylinux-x86_64.json", list(refs))],
        baseline,
        changed_test_files=[],
    )

    assert unsharded.lanes["api"].delta_ratio == pytest.approx(0.0)
    _scale, scaled, _ = guard._scale_artefact(
        shard_2_artefact,
        baseline.lanes["api"],
        set(),
        min_reference_matches=guard.DEFAULT_MIN_REFERENCE_MATCHES,
    )
    factors = {item.test.node_id: item.runner_factor for item in scaled}
    assert [factors[nid] for nid in light[15:]] == pytest.approx([1.25] * 15)
    assert [factors[nid] for nid in heavy[5:]] == pytest.approx([1.3] * 3)
    excess = 3 * 8.0 * (1.5 / 1.3 - 1)
    lane = sharded.lanes["api"]
    assert lane.scaled_total_seconds == pytest.approx(109.0 + excess)
    assert lane.delta_ratio == pytest.approx(excess / 109.0)


def test_band_with_too_few_references_falls_back_to_the_overall_median() -> None:
    """A band holding fewer than ``min_reference_matches`` references uses the overall median."""
    ratios = [(1.2, 1.5)] * 10 + [(2.0, 8.0)] * 3

    overall, light, heavy = guard.band_factors(ratios, min_reference_matches=5)

    assert overall == pytest.approx(1.2)
    assert light == pytest.approx(1.2)
    assert heavy == pytest.approx(1.2)


def test_insufficient_reference_matches_marks_lane_unavailable_without_false_alarm() -> None:
    """Fewer than min_reference_matches unchanged references reports incomplete, not regressed."""
    baseline = _synthetic_baseline()
    # Full test count (100% coverage) so this isolates the reference-match gate.
    ref_nodes = list(baseline.lanes["api"].reference_tests)
    changed_files = [cost_markers.node_file(nid) for nid in ref_nodes[2:]]
    items = [(nid, 20.0, ("api",)) for nid in ref_nodes]
    report = guard.check_durations(
        [_artefact_from_costs("api-cp312-manylinux-x86_64.json", "api", items)],
        baseline,
        changed_test_files=changed_files,
        min_reference_matches=5,
    )

    assert not report.ok
    assert not report.complete
    assert report.status == "incomplete"
    assert report.regressed_lanes == []
    assert report.lanes["api"].status == "unavailable"
    assert "too few unchanged reference matches" in (report.lanes["api"].reason or "")
    assert report.lanes["api"].regressed is False
    assert report.lanes["physics"].status == "missing"
    assert report.lanes["physics"].regressed is False


@pytest.mark.smoke
@pytest.mark.core
def test_wholly_missing_api_lane_with_clean_physics_reports_incomplete_never_ok() -> None:
    """Wholly missing API artefacts with clean physics never print [OK] within threshold."""
    baseline = _synthetic_baseline()
    phys_items = [
        (nid, cpu, ("physics",))
        for nid, cpu in baseline.lanes["physics"].reference_tests.items()
    ]
    report = guard.check_durations(
        [
            _artefact_from_costs(
                "physics-cp312-manylinux-x86_64-pytest.json", "physics", phys_items
            )
        ],
        baseline,
        changed_test_files=[],
    )

    assert not report.ok
    assert not report.complete
    assert report.status == "incomplete"
    assert report.lanes["physics"].status == "ok"
    assert report.lanes["api"].status == "missing"
    assert [res.lane for res in report.incomplete_lanes] == ["api"]

    msg = report.message()
    assert "[OK] normalised lane totals within threshold" not in msg
    assert "[INCOMPLETE] comparison incomplete; could not compare: api (missing:" in msg

    md = report.markdown()
    assert "Status: **INCOMPLETE**" in md
    assert "`api` (missing: no metrics artefacts found for lane)" in md

    annotations = report.annotations()
    assert len(annotations) == 1
    assert "::warning title=Test duration guard incomplete::api lane comparison incomplete (missing:" in annotations[0]

    payload = report.to_dict()
    assert payload["ok"] is False
    assert payload["complete"] is False
    assert payload["status"] == "incomplete"
    assert payload["incomplete_lanes"] == ["api"]


@pytest.mark.smoke
@pytest.mark.core
def test_partial_shard_failure_concludes_incomplete_across_all_reporting_surfaces() -> None:
    """A 3-of-4 shard run with clean physics reports incomplete on text, markdown, JSON, and annotations."""
    baseline = _synthetic_baseline()
    api_refs = baseline.lanes["api"].reference_tests
    phys_items = [
        (nid, cpu, ("physics",))
        for nid, cpu in baseline.lanes["physics"].reference_tests.items()
    ]
    artefacts: list[guard.ArtefactTests] = [
        _artefact_from_costs(
            "physics-cp312-manylinux-x86_64-pytest.json", "physics", phys_items
        )
    ]
    for shard_idx in (1, 2, 3):
        items = [
            (nid, cpu * (1.15 if shard_idx == 1 else 1.0), ("api",))
            for nid, cpu in api_refs.items()
            if _shard_of(nid, 4) == shard_idx
        ]
        artefacts.append(
            _artefact_from_costs(
                f"api-cp312-manylinux-x86_64-shard-{shard_idx}-of-4.json",
                "api",
                items,
            )
        )

    report = guard.check_durations(artefacts, baseline, changed_test_files=[])

    assert not report.ok
    assert not report.complete
    assert report.status == "incomplete"
    assert report.lanes["physics"].status == "ok"
    assert report.lanes["api"].status == "unavailable"

    msg = report.message()
    assert "[OK] normalised lane totals within threshold" not in msg
    assert "[INCOMPLETE] comparison incomplete; could not compare: api (unavailable: incomplete shard set: missing shard(s) 4 of 4 (found 3/4))." in msg

    md = report.markdown()
    assert "Status: **INCOMPLETE**" in md
    assert "missing shard(s) 4 of 4" in md

    annotations = report.annotations()
    assert len(annotations) == 1
    assert "::warning title=Test duration guard incomplete::api lane comparison incomplete (unavailable:" in annotations[0]
    assert "missing shard(s) 4 of 4" in annotations[0]

    payload = report.to_dict()
    assert payload["ok"] is False
    assert payload["complete"] is False
    assert payload["status"] == "incomplete"
    assert payload["incomplete_lanes"] == ["api"]


@pytest.mark.smoke
@pytest.mark.core
def test_missing_shard_or_incomplete_session_marks_lane_unavailable_never_ok() -> None:
    """Missing shards, interrupted sessions, or low coverage never read as ok."""
    baseline = _synthetic_baseline()
    api_refs = baseline.lanes["api"].reference_tests

    # 3 of 4 shards present, with a +15% slowdown injected into shard 1:
    # raw/scaled partial total is below baseline (~75% * 1.15 < 100%), yet
    # the lane MUST be unavailable rather than ok.
    three_shards: list[guard.ArtefactTests] = []
    for shard_idx in (1, 2, 3):
        items = [
            (nid, cpu * (1.15 if shard_idx == 1 else 1.0), ("api",))
            for nid, cpu in api_refs.items()
            if _shard_of(nid, 4) == shard_idx
        ]
        three_shards.append(
            _artefact_from_costs(
                f"api-cp312-manylinux-x86_64-shard-{shard_idx}-of-4.json",
                "api",
                items,
            )
        )
    missing_shard_report = guard.check_durations(
        three_shards, baseline, changed_test_files=[]
    )
    assert missing_shard_report.lanes["api"].status == "unavailable"
    assert missing_shard_report.lanes["api"].scaled_total_seconds is None
    assert "missing shard(s) 4 of 4" in (missing_shard_report.lanes["api"].reason or "")
    assert "missing shard(s) 4 of 4" in missing_shard_report.markdown()

    # Complete 4 shards, but shard 2 exited with pytest interrupted code 2.
    all_four = list(three_shards)
    shard4_items = [
        (nid, cpu, ("api",))
        for nid, cpu in api_refs.items()
        if _shard_of(nid, 4) == 4
    ]
    all_four.append(
        _artefact_from_costs(
            "api-cp312-manylinux-x86_64-shard-4-of-4.json", "api", shard4_items
        )
    )
    all_four[1] = guard.ArtefactTests(
        source=all_four[1].source,
        lane="api",
        tests=all_four[1].tests,
        shard=(2, 4),
        exit_code=2,
    )
    interrupted = guard.check_durations(all_four, baseline, changed_test_files=[])
    assert interrupted.lanes["api"].status == "unavailable"
    assert "exit_code=2" in (interrupted.lanes["api"].reason or "")

    # Complete shard filenames, but one shard recorded fewer outcomes than collected.
    all_four[1] = guard.ArtefactTests(
        source=all_four[1].source,
        lane="api",
        tests=all_four[1].tests,
        shard=(2, 4),
        exit_code=1,
        collected_count=len(all_four[1].tests) + 3,
        recorded_outcome_count=len(all_four[1].tests),
    )
    short_session = guard.check_durations(all_four, baseline, changed_test_files=[])
    assert short_session.lanes["api"].status == "unavailable"
    assert "collected tests recorded" in (short_session.lanes["api"].reason or "")

    # Unsharded lane with < 90% of baseline measured_test_count (30 of 40 = 75%).
    partial_unsharded = [
        (nid, cpu, ("api",)) for nid, cpu in list(api_refs.items())[:30]
    ]
    low_cov = guard.check_durations(
        [_artefact_from_costs("api-cp312-manylinux-x86_64.json", "api", partial_unsharded)],
        baseline,
        changed_test_files=[],
    )
    assert low_cov.lanes["api"].status == "unavailable"
    assert "below 90% of baseline" in (low_cov.lanes["api"].reason or "")


@pytest.mark.smoke
@pytest.mark.core
def test_build_baseline_normalises_mixed_speed_rotating_shards_per_artefact(
    tmp_path: Path,
) -> None:
    """Rotating 2x slow shards across runs must not inflate the baseline total.

    Pooling raw shards before computing one lane-wide median factor leaves the
    2x shard un-normalised (baseline ~25% high), masking a genuine +20%
    regression as ~-4%. Normalising each shard with the evaluation estimator
    recovers the exact 1x baseline total and catches the +20% slowdown.
    """
    api_nodes = [f"test/core/test_rot_{i:02d}.py::test_a" for i in range(48)]
    phys_nodes = [f"test/physics/test_rot_p_{i:02d}.py::test_p" for i in range(10)]
    base_cost = 2.0  # true 1x api lane total = 48 * 2.0 = 96.0 s

    run_dirs: list[Path] = []
    for run_idx in range(1, 5):
        run_dir = tmp_path / f"run_{run_idx}"
        run_dirs.append(run_dir)
        for shard_idx in range(1, 5):
            factor = 2.0 if shard_idx == run_idx else 1.0
            recs = [
                _record(nid, call=base_cost * factor, markers=("api",))
                for nid in api_nodes
                if _shard_of(nid, 4) == shard_idx
            ]
            _write_artefact(
                run_dir
                / "api"
                / f"ci-metrics-api-cp312-manylinux-x86_64-shard-{shard_idx}-of-4"
                / f"api-cp312-manylinux-x86_64-shard-{shard_idx}-of-4.json",
                recs,
            )
        _write_artefact(
            run_dir / "physics" / "physics-cp312-manylinux-x86_64-pytest.json",
            [_record(nid, call=3.0, markers=("physics",)) for nid in phys_nodes],
        )

    baseline = guard.build_baseline(run_dirs)
    assert baseline.lanes["api"].total_cpu_seconds == pytest.approx(96.0)
    assert baseline.lanes["api"].measured_test_count == 48
    assert baseline.lanes["physics"].total_cpu_seconds == pytest.approx(30.0)

    # Now evaluate a new 4-shard run with a genuine +20% slowdown (+19.2 s in a changed file).
    eval_shards: list[guard.ArtefactTests] = []
    for shard_idx in range(1, 5):
        items = [
            (nid, base_cost, ("api",))
            for nid in api_nodes
            if _shard_of(nid, 4) == shard_idx
        ]
        if shard_idx == 1:
            items.append(("test/core/test_added.py::test_slow", 19.2, ("api", "medium")))
        eval_shards.append(
            _artefact_from_costs(
                f"api-cp312-manylinux-x86_64-shard-{shard_idx}-of-4.json",
                "api",
                items,
            )
        )

    report = guard.check_durations(
        eval_shards,
        baseline,
        changed_test_files=["test/core/test_added.py"],
    )
    assert not report.ok
    assert report.lanes["api"].regressed is True
    assert report.lanes["api"].delta_ratio == pytest.approx(0.20)


def test_dual_marked_test_is_judged_once_across_api_and_physics() -> None:
    """A test appearing in both lanes is judged once on its largest normalised cost."""
    baseline = _synthetic_baseline()
    api_items = [
        (nid, cpu, ("api",))
        for nid, cpu in baseline.lanes["api"].reference_tests.items()
    ]
    api_items.append(("test/core/test_dual.py::test_both", 5.0, ("api", "physics")))
    phys_items = [
        (nid, cpu, ("physics",))
        for nid, cpu in baseline.lanes["physics"].reference_tests.items()
    ]
    phys_items.append(("test/core/test_dual.py::test_both", 25.0, ("api", "physics")))

    report = guard.check_durations(
        [
            _artefact_from_costs("api.json", "api", api_items),
            _artefact_from_costs("physics-pytest.json", "physics", phys_items),
        ],
        baseline,
        changed_test_files=["test/core/test_dual.py"],
        max_regression=5.0,
    )

    assert len(report.marker_warnings) == 1
    assert report.marker_warnings[0].node_id == "test/core/test_dual.py::test_both"
    assert report.marker_warnings[0].lane == "physics"
    assert report.marker_warnings[0].scaled_cpu_seconds == pytest.approx(25.0)


def test_write_baseline_round_trip_with_sharded_runs_and_cli_check(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    """`--write-baseline` aggregates sharded runs, strips local paths, and checks cleanly."""
    # Build two synthetic runs: run_9001 (unsharded fast) and run_9002 (4-shard slow).
    # 48 API nodes give well over 5 references per shard under 4-way SHA-256 splitting.
    api_nodes = [f"test/core/test_m_{i:02d}.py::test_a" for i in range(48)]
    phys_nodes = [f"test/physics/test_p_{i:02d}.py::test_p" for i in range(10)]

    run1 = tmp_path / "runs" / "9001"
    _write_artefact(
        run1 / "api" / "api-cp312-manylinux-x86_64.json",
        [_record(nid, call=1.5, markers=("api",)) for nid in api_nodes],
    )
    _write_artefact(
        run1 / "physics" / "physics-cp312-manylinux-x86_64-pytest.json",
        [_record(nid, call=2.0, markers=("physics",)) for nid in phys_nodes],
    )
    # Non-pytest physics siblings must be ignored without double-counting.
    (run1 / "physics" / "physics-cp312-manylinux-x86_64-phases.json").write_text(
        json.dumps({"schema_version": 1, "phases": {}}), encoding="utf-8"
    )
    (run1 / "physics" / "physics-cp312-manylinux-x86_64-wheel-job.json").write_text(
        json.dumps({"schema_version": 1, "kind": "wheel-job-ci-metrics"}),
        encoding="utf-8",
    )

    run2 = tmp_path / "runs" / "9002"
    for shard_idx in range(1, 5):
        shard_recs = [
            _record(nid, call=3.0, markers=("api",))
            for nid in api_nodes
            if _shard_of(nid, 4) == shard_idx
        ]
        _write_artefact(
            run2
            / "api"
            / f"ci-metrics-api-cp312-manylinux-x86_64-shard-{shard_idx}-of-4"
            / f"api-cp312-manylinux-x86_64-shard-{shard_idx}-of-4.json",
            shard_recs,
        )
    _write_artefact(
        run2 / "physics" / "physics-cp312-manylinux-x86_64-pytest.json",
        [_record(nid, call=4.0, markers=("physics",)) for nid in phys_nodes],
    )

    baseline_path = tmp_path / "baseline.json"
    rc = guard.main([
        "--write-baseline",
        "--baseline",
        str(baseline_path),
        str(run1),
        str(run2),
    ])
    assert rc == 0
    raw_baseline = json.loads(baseline_path.read_text(encoding="utf-8"))
    # Only directory basenames are recorded; no local paths leak into JSON.
    assert raw_baseline["generated_from_runs"] == ["9001", "9002"]
    assert str(tmp_path) not in baseline_path.read_text(encoding="utf-8")
    assert raw_baseline["lanes"]["api"]["total_cpu_seconds"] == pytest.approx(108.0)
    assert raw_baseline["lanes"]["physics"]["total_cpu_seconds"] == pytest.approx(30.0)

    # Checking run2 against the generated baseline passes with exit 0 and writes JSON/Markdown.
    out_json = tmp_path / "report.json"
    out_md = tmp_path / "summary.md"
    capsys.readouterr()
    rc_check = guard.main([
        str(run2),
        "--baseline",
        str(baseline_path),
        "--no-changed-test-files",
        "--json",
        str(out_json),
        "--markdown",
        str(out_md),
        "--annotations",
    ])
    assert rc_check == 0
    payload = json.loads(out_json.read_text(encoding="utf-8"))
    assert payload["ok"] is True
    assert payload["lanes"]["api"]["status"] == "ok"
    assert payload["lanes"]["physics"]["status"] == "ok"
    assert payload["lanes"]["api"]["artefact_count"] == 4
    assert "## Test duration guard\n" in out_md.read_text(encoding="utf-8")


def test_unsupported_metrics_schema_exits_2(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    """An unknown per-test metrics schema stops the check rather than reporting clean."""
    baseline_path = tmp_path / "baseline.json"
    guard.write_baseline(_synthetic_baseline(), baseline_path)
    bad = tmp_path / "api-cp312-manylinux-x86_64.json"
    bad.write_text(
        json.dumps({"schema_version": 99, "tests": [_record("t.py::t", call=1.0)]}),
        encoding="utf-8",
    )

    assert guard.main([str(bad), "--baseline", str(baseline_path)]) == 2
    assert "metrics schema 99 not supported" in capsys.readouterr().out


@pytest.mark.smoke
@pytest.mark.core
def test_cli_empty_and_absent_metrics_dirs_write_incomplete_json_markdown_and_annotations(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    """Complete metrics loss (empty or absent dir) still emits an incomplete report."""
    baseline_path = tmp_path / "baseline.json"
    guard.write_baseline(_synthetic_baseline(), baseline_path)

    empty_dir = tmp_path / "empty-metrics"
    empty_dir.mkdir()
    absent_dir = tmp_path / "absent-metrics"

    for label, target in (("empty", empty_dir), ("absent", absent_dir)):
        out_json = tmp_path / f"{label}.json"
        out_md = tmp_path / f"{label}.md"
        rc = guard.main([
            str(target),
            "--baseline",
            str(baseline_path),
            "--no-changed-test-files",
            "--json",
            str(out_json),
            "--markdown",
            str(out_md),
            "--annotations",
        ])
        out = capsys.readouterr().out
        assert rc == 1, label
        assert out_json.is_file(), label
        payload = json.loads(out_json.read_text(encoding="utf-8"))
        assert payload["ok"] is False, label
        assert payload["complete"] is False, label
        assert payload["status"] == "incomplete", label
        assert sorted(payload["incomplete_lanes"]) == ["api", "physics"], label
        assert payload["lanes"]["api"]["status"] == "missing", label
        assert payload["lanes"]["physics"]["status"] == "missing", label
        assert "Status: **INCOMPLETE**" in out_md.read_text(encoding="utf-8"), label
        assert "::warning title=Test duration guard incomplete::api lane" in out, label
        assert "::warning title=Test duration guard incomplete::physics lane" in out, label


@pytest.mark.smoke
@pytest.mark.core
def test_newline_bearing_node_id_cannot_forge_workflow_commands(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    """Control chars in untrusted node IDs are sanitised and guarded by stop-commands."""
    baseline = _synthetic_baseline()
    baseline_path = tmp_path / "baseline.json"
    guard.write_baseline(baseline, baseline_path)

    forged_node = "test/core/test_evil.py::test_x[\n::error title=forged::pwned\r\n]"
    records = [
        _record(nid, call=cpu, markers=("api",))
        for nid, cpu in baseline.lanes["api"].reference_tests.items()
    ]
    records.append(_record(forged_node, call=25.0, markers=("api",)))
    metrics_dir = tmp_path / "metrics"
    _write_artefact(
        metrics_dir / "api" / "api-cp312-manylinux-x86_64.json", records
    )
    _write_artefact(
        metrics_dir / "physics" / "physics-cp312-manylinux-x86_64-pytest.json",
        [
            _record(nid, call=cpu, markers=("physics",))
            for nid, cpu in baseline.lanes["physics"].reference_tests.items()
        ],
    )

    # Without --annotations: no output line may start with `::`.
    rc_plain = guard.main([
        str(metrics_dir),
        "--baseline",
        str(baseline_path),
        "--test-file",
        "test/core/test_evil.py",
        "--max-regression",
        "5.0",
    ])
    plain_lines = capsys.readouterr().out.splitlines()
    assert rc_plain == 1
    assert not any(line.lstrip().startswith("::") for line in plain_lines), plain_lines

    # With --annotations: plain text is wrapped in ::stop-commands::<tok> ... ::<tok>::,
    # and the only other `::` lines are the intended ::warning annotations.
    rc_ann = guard.main([
        str(metrics_dir),
        "--baseline",
        str(baseline_path),
        "--test-file",
        "test/core/test_evil.py",
        "--max-regression",
        "5.0",
        "--annotations",
    ])
    ann_lines = capsys.readouterr().out.splitlines()
    assert rc_ann == 1
    stop_lines = [line for line in ann_lines if line.startswith("::stop-commands::")]
    assert len(stop_lines) == 1
    token = stop_lines[0].removeprefix("::stop-commands::")
    assert token
    resume_line = f"::{token}::"
    assert resume_line in ann_lines
    assert ann_lines.index(stop_lines[0]) < ann_lines.index(resume_line)

    command_lines = [line for line in ann_lines if line.lstrip().startswith("::")]
    for line in command_lines:
        assert (
            line == stop_lines[0]
            or line == resume_line
            or line.startswith("::warning title=Test cost marker::")
        ), f"unexpected workflow command line: {line!r}"
    assert not any(line.lstrip().startswith("::error") for line in ann_lines)


@pytest.mark.smoke
@pytest.mark.core
def test_sharded_physics_with_unsuffixed_wheel_metadata_and_missing_shard_detection(
    tmp_path: Path,
) -> None:
    """Wildcard physics download isolates wheel bookkeeping from 2 physics shards and catches any missing shard."""
    api_nodes = [f"test/core/test_a_{i:02d}.py::test_a" for i in range(40)]
    phys_nodes = [f"test/physics/test_p_{i:02d}.py::test_p" for i in range(24)]
    baseline = guard.DurationBaseline(
        schema_version=guard.BASELINE_SCHEMA_VERSION,
        phase="call",
        min_reference_seconds=1.0,
        max_references_per_lane=200,
        generated_from_runs=("1001",),
        lanes={
            "api": guard.LaneBaseline(
                "api", 80.0, len(api_nodes), dict.fromkeys(api_nodes, 2.0)
            ),
            "physics": guard.LaneBaseline(
                "physics", 72.0, len(phys_nodes), dict.fromkeys(phys_nodes, 3.0)
            ),
        },
    )

    def _build_tree(root: Path, *, include_phys_shards: tuple[int, ...]) -> None:
        # 4 API shards in separate subdirectories.
        for s in range(1, 5):
            recs = [
                _record(nid, call=2.0, markers=("api",))
                for nid in api_nodes
                if _shard_of(nid, 4) == s
            ]
            _write_artefact(
                root
                / "api"
                / f"ci-metrics-api-cp312-manylinux-x86_64-shard-{s}-of-4"
                / f"api-cp312-manylinux-x86_64-shard-{s}-of-4.json",
                recs,
            )
        # Unsuffixed wheel-job bookkeeping artefact (contains NO pytest records).
        wheel_dir = root / "physics" / "ci-metrics-physics-cp312-manylinux-x86_64"
        wheel_dir.mkdir(parents=True, exist_ok=True)
        (wheel_dir / "physics-cp312-manylinux-x86_64-wheel-job.json").write_text(
            json.dumps({"schema_version": 1, "kind": "wheel-job-ci-metrics"}),
            encoding="utf-8",
        )
        (wheel_dir / "physics-cp312-manylinux-x86_64-phases.json").write_text(
            json.dumps({"schema_version": 1, "phases": {}}), encoding="utf-8"
        )
        # Sharded physics pytest artefacts in separate subdirectories.
        for s in include_phys_shards:
            recs = [
                _record(nid, call=3.0, markers=("physics",))
                for nid in phys_nodes
                if _shard_of(nid, 2) == s
            ]
            _write_artefact(
                root
                / "physics"
                / f"ci-metrics-physics-cp312-manylinux-x86_64-shard-{s}-of-2"
                / f"physics-cp312-manylinux-x86_64-shard-{s}-of-2-pytest.json",
                recs,
            )

    full_tree = tmp_path / "full"
    _build_tree(full_tree, include_phys_shards=(1, 2))
    full_report = guard.check_durations(
        guard.load_artefacts([full_tree]), baseline, changed_test_files=[]
    )
    assert full_report.ok is True
    assert full_report.complete is True
    assert full_report.lanes["physics"].status == "ok"
    assert len(full_report.lanes["physics"].artefacts) == 2

    # Removing either physics shard marks the comparison incomplete.
    for kept, missing_idx in (((1,), 2), ((2,), 1)):
        partial_tree = tmp_path / f"missing_shard_{missing_idx}"
        _build_tree(partial_tree, include_phys_shards=kept)
        partial_report = guard.check_durations(
            guard.load_artefacts([partial_tree]), baseline, changed_test_files=[]
        )
        assert partial_report.ok is False
        assert partial_report.complete is False
        assert partial_report.lanes["physics"].status == "unavailable"
        assert partial_report.lanes["physics"].reason_code == "missing_shards"
        assert f"missing shard(s) {missing_idx} of 2" in (
            partial_report.lanes["physics"].reason or ""
        )

    # Only the unsuffixed wheel metadata present -> physics is missing, never clean.
    wheel_only_tree = tmp_path / "wheel_only"
    _build_tree(wheel_only_tree, include_phys_shards=())
    wheel_only_report = guard.check_durations(
        guard.load_artefacts([wheel_only_tree]), baseline, changed_test_files=[]
    )
    assert wheel_only_report.ok is False
    assert wheel_only_report.complete is False
    assert wheel_only_report.lanes["physics"].status == "missing"
    assert wheel_only_report.lanes["physics"].reason_code == "no_artefacts"


@pytest.mark.smoke
@pytest.mark.core
def test_baseline_builder_and_loader_require_complete_api_and_physics_lanes(
    tmp_path: Path,
) -> None:
    """Baseline refresh and loader reject runs or files missing either required lane."""
    api_nodes = [f"test/core/test_b_{i:02d}.py::test_a" for i in range(10)]
    phys_nodes = [f"test/physics/test_b_{i:02d}.py::test_p" for i in range(10)]

    run_complete = tmp_path / "run_complete"
    _write_artefact(
        run_complete / "api" / "api-cp312-manylinux-x86_64.json",
        [_record(nid, call=2.0, markers=("api",)) for nid in api_nodes],
    )
    _write_artefact(
        run_complete / "physics" / "physics-cp312-manylinux-x86_64-pytest.json",
        [_record(nid, call=3.0, markers=("physics",)) for nid in phys_nodes],
    )

    run_api_only = tmp_path / "run_api_only"
    _write_artefact(
        run_api_only / "api" / "api-cp312-manylinux-x86_64.json",
        [_record(nid, call=2.0, markers=("api",)) for nid in api_nodes],
    )
    # Only wheel bookkeeping under physics, no pytest shard JSONs.
    (run_api_only / "physics").mkdir(parents=True, exist_ok=True)
    (run_api_only / "physics" / "physics-cp312-manylinux-x86_64-wheel-job.json").write_text(
        json.dumps({"schema_version": 1, "kind": "wheel-job-ci-metrics"}),
        encoding="utf-8",
    )

    with pytest.raises(ValueError, match="missing measured artefacts for required lane"):
        guard.build_baseline([run_api_only])

    with pytest.raises(ValueError, match="missing measured artefacts for required lane"):
        guard.build_baseline([run_complete, run_api_only])

    # Loader rejects a baseline missing either api or physics.
    for drop_lane in ("physics", "api"):
        bad_base = guard.baseline_to_dict(_synthetic_baseline())
        del bad_base["lanes"][drop_lane]
        bad_path = tmp_path / f"missing_{drop_lane}.json"
        bad_path.write_text(json.dumps(bad_base), encoding="utf-8")
        with pytest.raises(ValueError, match=f"missing required lane.*{drop_lane}"):
            guard.load_baseline(bad_path)


@pytest.mark.smoke
@pytest.mark.core
def test_malformed_filename_payloads_sanitised_cross_platform(
    capsys: pytest.CaptureFixture[str],
) -> None:
    """Newline, workflow-command, and HTML-comment filename payloads are sanitised on all platforms."""
    baseline = _synthetic_baseline()
    evil_schema_name = "api\n::error title=forged::pwned.json"
    evil_comment_name = (
        "api\n<!-- duration-guard:end -->[click](https://evil.test).json"
    )

    guard._emit_cli_error(
        "",
        cost_markers.UnsupportedMetricsSchema(
            f"bad_schema/{evil_schema_name}: unsupported schema_version=99"
        ),
        emit_annotations=True,
    )
    err_lines = capsys.readouterr().out.splitlines()
    assert not any(line.lstrip().startswith("::error") for line in err_lines), err_lines
    assert any(line.startswith("::stop-commands::") for line in err_lines), err_lines

    artefact = _artefact_from_costs(
        evil_comment_name,
        "api",
        [("test/core/test_x.py::test_1", 2.0, ("api",))],
    )
    report = guard.check_durations([artefact], baseline, changed_test_files=[])
    guard._emit_cli_output(report, [], emit_annotations=True)
    out_lines = capsys.readouterr().out.splitlines()
    assert not any(line.lstrip().startswith("::error") for line in out_lines)
    md_text = report.markdown()
    assert "<!-- duration-guard:end -->" not in md_text
    assert "[click]" not in md_text
    api_lane = report.to_dict()["lanes"]["api"]
    assert api_lane["status"] == "unavailable"
    assert api_lane["reason_code"] in {"low_coverage", "insufficient_references"}
    assert "<!--" not in (api_lane["reason"] or "")


@pytest.mark.smoke
@pytest.mark.core
def test_malformed_filenames_cannot_inject_workflow_commands_or_comment_markers(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    """On-disk adversarial PR artefact filenames are sanitised on error and report paths."""
    baseline_path = tmp_path / "baseline.json"
    guard.write_baseline(_synthetic_baseline(), baseline_path)

    # 1. Unsupported-schema error path. POSIX allows newline/colon filenames;
    # Windows NTFS rejects those characters, so use NTFS-legal Markdown chars.
    bad_schema_dir = tmp_path / "bad_schema"
    bad_schema_dir.mkdir()
    schema_name = (
        "api[click](https__evil.test)~bad.json"
        if sys.platform == "win32"
        else "api\n::error title=forged::pwned.json"
    )
    (bad_schema_dir / schema_name).write_text(
        json.dumps({"schema_version": 99, "tests": [_record("t.py::t", call=1.0)]}),
        encoding="utf-8",
    )
    rc = guard.main([
        str(bad_schema_dir),
        "--baseline",
        str(baseline_path),
        "--annotations",
    ])
    out_lines = capsys.readouterr().out.splitlines()
    assert rc == 2
    assert not any(line.lstrip().startswith("::error") for line in out_lines), out_lines
    assert any(line.startswith("::stop-commands::") for line in out_lines), out_lines

    # 2. Incomplete-lane artefact filename carrying delimiter / Markdown link payload.
    evil_dir = tmp_path / "evil_incomplete" / "api"
    evil_dir.mkdir(parents=True)
    comment_name = (
        "api[click](https__evil.test)_~bad.json"
        if sys.platform == "win32"
        else "api\n<!-- duration-guard:end -->[click](https://evil.test).json"
    )
    _write_artefact(
        evil_dir / comment_name,
        [_record("test/core/test_x.py::test_1", call=2.0)],
    )
    out_json = tmp_path / "evil_report.json"
    out_md = tmp_path / "evil_report.md"
    rc2 = guard.main([
        str(tmp_path / "evil_incomplete"),
        "--baseline",
        str(baseline_path),
        "--no-changed-test-files",
        "--json",
        str(out_json),
        "--markdown",
        str(out_md),
        "--annotations",
    ])
    out2_lines = capsys.readouterr().out.splitlines()
    assert rc2 == 1
    assert not any(line.lstrip().startswith("::error") for line in out2_lines)
    md_text = out_md.read_text(encoding="utf-8")
    assert "<!-- duration-guard:end -->" not in md_text
    assert "[click]" not in md_text
    payload = json.loads(out_json.read_text(encoding="utf-8"))
    api_lane = payload["lanes"]["api"]
    assert api_lane["status"] == "unavailable"
    assert api_lane["reason_code"] in {"low_coverage", "insufficient_references"}
    assert "<!--" not in (api_lane["reason"] or "")


@pytest.mark.smoke
@pytest.mark.core
def test_malformed_shard_totals_and_duplicate_shards_are_rejected_boundedly(
    tmp_path: Path,
) -> None:
    """Huge shard totals, malformed shard labels, and duplicate shard indices fail cleanly with bounded work."""
    baseline = _synthetic_baseline()
    baseline_path = tmp_path / "baseline.json"
    guard.write_baseline(baseline, baseline_path)
    api_items = [
        (nid, cpu, ("api",))
        for nid, cpu in baseline.lanes["api"].reference_tests.items()
    ]
    phys_items = [
        (nid, cpu, ("physics",))
        for nid, cpu in baseline.lanes["physics"].reference_tests.items()
    ]
    phys = _artefact_from_costs(
        "physics-cp312-manylinux-x86_64-pytest.json", "physics", phys_items
    )

    for bad_name in (
        "api-cp312-manylinux-x86_64-shard-1-of-999999999.json",
        "api-cp312-manylinux-x86_64-shard-1-of-999999999999999999999999999999.json",
        "api-cp312-manylinux-x86_64-shard-x-of-2.json",
        "api-cp312-manylinux-x86_64-shard--1-of-2.json",
        "api-cp312-manylinux-x86_64-shard-1-of.json",
        "api-cp312-manylinux-x86_64-shard-x-of-2-shard-1-of-1.json",
        "api-cp312-manylinux-x86_64-shard-1-of-2-shard-2-of-2.json",
        "api-cp312-manylinux-x86_64-shard-shard-1-of-1.json",
        "api-cp312-manylinux-x86_64_shard_shard_1_of_1.json",
    ):
        report = guard.check_durations(
            [_artefact_from_costs(bad_name, "api", api_items), phys],
            baseline,
            changed_test_files=[],
        )
        assert report.ok is False, bad_name
        assert report.complete is False, bad_name
        assert report.lanes["api"].status == "unavailable", bad_name
        assert report.lanes["api"].reason_code == "invalid_shard_id", bad_name

    # Contradictory parent-directory vs filename shard labels are also rejected.
    mismatch_dir = tmp_path / "mismatch_parent_stem"
    _write_artefact(
        mismatch_dir
        / "api"
        / "ci-metrics-api-cp312-manylinux-x86_64-shard-2-of-2"
        / "api-cp312-manylinux-x86_64-shard-1-of-2.json",
        [_record(nid, call=cpu, markers=("api",)) for nid, cpu, _ in api_items],
    )
    _write_artefact(
        mismatch_dir / "physics" / "physics-cp312-manylinux-x86_64-pytest.json",
        [_record(nid, call=cpu, markers=("physics",)) for nid, cpu, _ in phys_items],
    )
    mismatch_json = tmp_path / "mismatch_report.json"
    assert (
        guard.main([
            str(mismatch_dir),
            "--baseline",
            str(baseline_path),
            "--no-changed-test-files",
            "--json",
            str(mismatch_json),
        ])
        == 1
    )
    mismatch_payload = json.loads(mismatch_json.read_text(encoding="utf-8"))
    assert mismatch_payload["lanes"]["api"]["status"] == "unavailable"
    assert mismatch_payload["lanes"]["api"]["reason_code"] == "invalid_shard_id"
    with pytest.raises(ValueError, match="invalid shard identifier"):
        guard.build_baseline([mismatch_dir])

    # Malformed shard labels are also rejected through CLI evaluation and baseline regeneration.
    for idx, bad_label in enumerate(("shard-x-of-2", "shard--1-of-2", "shard-1-of")):
        run_dir = tmp_path / f"bad_shard_run_{idx}"
        _write_artefact(
            run_dir / "api" / f"api-cp312-manylinux-x86_64-{bad_label}.json",
            [_record(nid, call=cpu, markers=("api",)) for nid, cpu, _ in api_items],
        )
        _write_artefact(
            run_dir / "physics" / "physics-cp312-manylinux-x86_64-pytest.json",
            [
                _record(nid, call=cpu, markers=("physics",))
                for nid, cpu, _ in phys_items
            ],
        )
        out_json = tmp_path / f"bad_shard_report_{idx}.json"
        rc = guard.main([
            str(run_dir),
            "--baseline",
            str(baseline_path),
            "--no-changed-test-files",
            "--json",
            str(out_json),
        ])
        assert rc == 1, bad_label
        payload = json.loads(out_json.read_text(encoding="utf-8"))
        assert payload["complete"] is False, bad_label
        assert payload["lanes"]["api"]["status"] == "unavailable", bad_label
        assert payload["lanes"]["api"]["reason_code"] == "invalid_shard_id", bad_label

        with pytest.raises(ValueError, match="invalid shard identifier"):
            guard.build_baseline([run_dir])

    # Duplicate shard indices (two shard-1-of-2 files, or [1, 1, 2] of 2).
    half = len(api_items) // 2
    dup_report = guard.check_durations(
        [
            _artefact_from_costs(
                "api-cp312-manylinux-x86_64-shard-1-of-2.json", "api", api_items[:half]
            ),
            _artefact_from_costs(
                "api-cp312-manylinux-x86_64-shard-1-of-2-copy.json",
                "api",
                api_items[:half],
            ),
            _artefact_from_costs(
                "api-cp312-manylinux-x86_64-shard-2-of-2.json", "api", api_items[half:]
            ),
            phys,
        ],
        baseline,
        changed_test_files=[],
    )
    assert dup_report.ok is False
    assert dup_report.complete is False
    assert dup_report.lanes["api"].status == "unavailable"
    assert dup_report.lanes["api"].reason_code == "duplicate_shard_id"


@pytest.mark.smoke
@pytest.mark.core
@pytest.mark.parametrize(
    "bad_value", ["NaN", "Infinity", "-Infinity", "-1.5", "1" + "0" * 400]
)
def test_non_finite_and_negative_cpu_measurements_mark_lane_unavailable_and_emit_strict_json(
    tmp_path: Path, bad_value: str
) -> None:
    """NaN, Inf, negative, and overflowing integer CPU timings never pass as ok and always write strict JSON."""
    baseline = _synthetic_baseline()
    baseline_path = tmp_path / "baseline.json"
    guard.write_baseline(baseline, baseline_path)

    case_slug = "overflow_int" if len(bad_value) > 20 else bad_value
    metrics_dir = tmp_path / f"case_{case_slug}"
    api_records = [
        _record(nid, call=cpu, markers=("api",))
        for nid, cpu in baseline.lanes["api"].reference_tests.items()
    ]
    api_path = metrics_dir / "api" / "api-cp312-manylinux-x86_64.json"
    api_path.parent.mkdir(parents=True, exist_ok=True)
    # Inject raw JSON numeric token (including non-standard NaN / Infinity / 10^400).
    raw_json = json.dumps({"schema_version": 2, "tests": api_records})
    raw_json = raw_json.replace('"call": 2.0', f'"call": {bad_value}', 1)
    api_path.write_text(raw_json, encoding="utf-8")

    _write_artefact(
        metrics_dir / "physics" / "physics-cp312-manylinux-x86_64-pytest.json",
        [
            _record(nid, call=cpu, markers=("physics",))
            for nid, cpu in baseline.lanes["physics"].reference_tests.items()
        ],
    )

    out_json = tmp_path / f"report_{case_slug}.json"
    rc = guard.main([
        str(metrics_dir),
        "--baseline",
        str(baseline_path),
        "--no-changed-test-files",
        "--json",
        str(out_json),
    ])
    assert rc == 1
    raw_out = out_json.read_text(encoding="utf-8")
    assert "NaN" not in raw_out
    assert "Infinity" not in raw_out
    payload = json.loads(raw_out)
    assert payload["ok"] is False
    assert payload["complete"] is False
    assert payload["lanes"]["api"]["status"] == "unavailable"
    assert payload["lanes"]["api"]["reason_code"] == "invalid_measurements"
    assert payload["lanes"]["api"]["scaled_total_seconds"] is None
    assert payload["lanes"]["physics"]["status"] == "ok"


@pytest.mark.smoke
@pytest.mark.core
def test_derived_arithmetic_overflow_in_evaluation_and_baseline_is_handled_cleanly(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    """Finite inputs whose derived percentage or aggregate overflows never crash JSON serialisation."""
    # 1. Evaluation overflow: finite baseline total (5.0), finite 1e308 measurement ->
    #    finite delta_ratio (~2e307) whose delta_percent (* 100) overflows to inf.
    api_refs = {f"test/core/test_ov_{i:02d}.py::test_r": 1.0 for i in range(5)}
    phys_refs = {f"test/physics/test_ov_{i:02d}.py::test_p": 1.0 for i in range(5)}
    small_base = guard.DurationBaseline(
        schema_version=guard.BASELINE_SCHEMA_VERSION,
        phase="call",
        min_reference_seconds=1.0,
        max_references_per_lane=200,
        generated_from_runs=("1001",),
        lanes={
            "api": guard.LaneBaseline("api", 5.0, 5, api_refs),
            "physics": guard.LaneBaseline("physics", 5.0, 5, phys_refs),
        },
    )
    baseline_path = tmp_path / "small_baseline.json"
    guard.write_baseline(small_base, baseline_path)

    eval_dir = tmp_path / "eval_overflow"
    api_recs = [_record(nid, call=1.0, markers=("api",)) for nid in api_refs]
    api_recs.append(_record("test/core/test_huge.py::test_huge", call=1e308, markers=("api",)))
    _write_artefact(eval_dir / "api" / "api-cp312-manylinux-x86_64.json", api_recs)
    _write_artefact(
        eval_dir / "physics" / "physics-cp312-manylinux-x86_64-pytest.json",
        [_record(nid, call=1.0, markers=("physics",)) for nid in phys_refs],
    )
    out_json = tmp_path / "overflow_eval.json"
    rc = guard.main([
        str(eval_dir),
        "--baseline",
        str(baseline_path),
        "--no-changed-test-files",
        "--json",
        str(out_json),
    ])
    assert rc == 1
    payload = json.loads(out_json.read_text(encoding="utf-8"))
    assert payload["ok"] is False
    assert payload["complete"] is False
    assert payload["lanes"]["api"]["status"] == "unavailable"
    assert payload["lanes"]["api"]["reason_code"] == "invalid_measurements"
    assert payload["lanes"]["physics"]["status"] == "ok"

    # 2. Baseline generation overflow: two finite 1e308 measurements sum to inf.
    gen_dir = tmp_path / "gen_overflow"
    gen_api = [_record(nid, call=1.0, markers=("api",)) for nid in api_refs]
    gen_api.extend([
        _record("test/core/test_big1.py::test_a", call=1e308, markers=("api",)),
        _record("test/core/test_big2.py::test_b", call=1e308, markers=("api",)),
    ])
    _write_artefact(gen_dir / "api" / "api-cp312-manylinux-x86_64.json", gen_api)
    _write_artefact(
        gen_dir / "physics" / "physics-cp312-manylinux-x86_64-pytest.json",
        [_record(nid, call=1.0, markers=("physics",)) for nid in phys_refs],
    )
    out_base = tmp_path / "overflow_baseline.json"
    capsys.readouterr()
    rc_gen = guard.main([
        "--write-baseline",
        "--baseline",
        str(out_base),
        str(gen_dir),
    ])
    assert rc_gen == 2
    assert not out_base.exists()
    assert "[X]" in capsys.readouterr().out

    # 3. Huge baseline measured_test_count (10^400) is rejected cleanly by load_baseline.
    huge_base = guard.baseline_to_dict(small_base)
    huge_base["lanes"]["api"]["measured_test_count"] = 10**400
    huge_base_path = tmp_path / "huge_count_baseline.json"
    huge_base_path.write_text(json.dumps(huge_base), encoding="utf-8")
    with pytest.raises(ValueError, match="measured_test_count"):
        guard.load_baseline(huge_base_path)

    # 4. Malformed supplied session metadata (string exit_code, negative node_count, negative outcome)
    #    marks the lane unavailable in evaluation and is rejected by build_baseline.
    for case_name, extra_meta in (
        ("str_exit", {"result": {"exit_code": "2"}}),
        ("neg_collected", {"inventory": {"node_count": -1}}),
        ("neg_outcome", {"result": {"exit_code": 0, "outcomes": {"passed": -3}}}),
    ):
        meta_dir = tmp_path / f"meta_{case_name}"
        api_p = meta_dir / "api" / "api-cp312-manylinux-x86_64.json"
        api_p.parent.mkdir(parents=True, exist_ok=True)
        api_p.write_text(
            json.dumps({
                "schema_version": 2,
                "tests": [_record(nid, call=1.0, markers=("api",)) for nid in api_refs],
                **extra_meta,
            }),
            encoding="utf-8",
        )
        _write_artefact(
            meta_dir / "physics" / "physics-cp312-manylinux-x86_64-pytest.json",
            [_record(nid, call=1.0, markers=("physics",)) for nid in phys_refs],
        )
        meta_json = tmp_path / f"meta_{case_name}.json"
        assert (
            guard.main([
                str(meta_dir),
                "--baseline",
                str(baseline_path),
                "--no-changed-test-files",
                "--json",
                str(meta_json),
            ])
            == 1
        ), case_name
        meta_payload = json.loads(meta_json.read_text(encoding="utf-8"))
        assert meta_payload["lanes"]["api"]["status"] == "unavailable", case_name
        assert meta_payload["lanes"]["api"]["reason_code"] == "invalid_session_metadata", (
            case_name
        )
        with pytest.raises(ValueError, match="malformed session metadata"):
            guard.build_baseline([meta_dir])

    # 5. Overflowing max_regression (1e308 * 100 = inf) is rejected; max_regression = 0.0 is accepted.
    with pytest.raises(ValueError, match="max_regression"):
        guard.check_durations([], small_base, max_regression=1e308)
    zero_thresh = guard.check_durations([], small_base, max_regression=0.0)
    assert zero_thresh.max_regression == 0.0


@pytest.mark.smoke
def test_committed_baseline_and_workflow_wiring_satisfy_guard_contracts() -> None:
    """Committed baseline is valid; PR guard jobs gate pr-gate on ready PR tiers and stay path-filtered."""
    baseline_path = REPO_ROOT / "scripts/lint/test_duration_baseline.json"
    baseline = guard.load_baseline(baseline_path)
    assert baseline.schema_version == 3
    assert set(baseline.lanes) == {"tooling", "unit", "native", "physics"}
    assert len(baseline.generated_from_runs) >= 6
    for lane, lb in baseline.lanes.items():
        assert lb.total_cpu_seconds > 0.0, lane
        assert len(lb.reference_tests) >= 50, lane
        for kind in lb.hardware_kinds.values():
            assert kind.source_run_count >= guard.DEFAULT_MIN_KIND_RUNS, lane
    assert "all" in baseline.tiers
    all_tier = baseline.tiers["all"]
    assert set(all_tier.lanes) == {"tooling", "unit", "native", "physics"}
    assert len(all_tier.generated_from_runs) >= 3
    for lane, lb in all_tier.lanes.items():
        assert lb.total_cpu_seconds > 0.0, lane
        assert len(lb.reference_tests) >= 50, lane

    # Documented baseline refresh uses wildcard for both API and physics.
    assert '-p "ci-metrics-physics-cp312-manylinux-x86_64*"' in (guard.__doc__ or "")

    workflow = yaml.safe_load(
        (REPO_ROOT / ".github/workflows/build-publish_to_pypi.yml").read_text(
            encoding="utf-8"
        )
    )
    job = workflow["jobs"]["test_duration_guard"]
    cost_job = workflow["jobs"]["cost_markers_pr"]
    # Gate G6 (#2366, #2536): PR guards block pr-gate on pull_request and never feed
    # report_scheduled_run; nightly cost_markers stays advisory.
    assert not job.get("continue-on-error") and not cost_job.get("continue-on-error")
    assert {"cost_markers_pr", "test_duration_guard"} <= set(
        workflow["jobs"]["pr-gate"]["needs"]
    )
    assert (
        "test_duration_guard"
        not in workflow["jobs"]["report_scheduled_run"]["needs"]
    )
    # Sticky-comment writers are strictly serialised: post-ci-summary -> cost_markers_pr -> test_duration_guard.
    assert "post-ci-summary" in cost_job["needs"]
    assert "post-ci-summary" in job["needs"]
    assert "cost_markers_pr" in job["needs"]
    # Ready PR tiers (standard / physics-core / physics-full), never smoke/core/cfg/merge_group/schedule.
    assert "github.event_name == 'pull_request'" in job["if"]
    assert "needs.determine_matrix.outputs.test_tier == 'standard'" in job["if"]
    assert "needs.determine_matrix.outputs.test_tier == 'physics-core'" in job["if"]
    assert "needs.determine_matrix.outputs.test_tier == 'physics-full'" in job["if"]
    assert {"tooling", "unit", "build_wheels"} <= set(job["needs"])
    assert "merge_group" not in job["if"]
    assert "schedule" not in job["if"]

    # Base-branch sparse checkout security pattern.
    checkout = job["steps"][0]
    assert checkout["with"]["ref"] == "${{ github.event.pull_request.base.sha }}"
    assert "scripts/lint/check_test_duration.py" in checkout["with"]["sparse-checkout"]
    assert (
        "scripts/lint/test_duration_baseline.json"
        in checkout["with"]["sparse-checkout"]
    )

    # Downloads both unsharded and N-sharded Linux cp312 Schema 2 artefacts into separate subdirectories.
    assert not any(
        s.get("name") == "Download the Linux cp312 api metrics" for s in job["steps"]
    )
    for lane in ("tooling", "unit", "native", "physics"):
        dl = next(
            s
            for s in job["steps"]
            if s.get("name") == f"Download the Linux cp312 {lane} metrics"
        )
        assert dl["with"]["pattern"] == f"ci-metrics-{lane}-cp312-manylinux-x86_64*"
        assert "name" not in dl["with"]
        assert not dl["with"].get("merge-multiple")

    # PR test-file list is passed via env + jq, never interpolated into the command,
    # and the check step itself is blocking (no continue-on-error).
    check_step = next(
        s
        for s in job["steps"]
        if s.get("name") == "Check runner-normalised test durations against baseline"
    )
    assert not check_step.get("continue-on-error") and "${{" not in check_step["run"]
    assert check_step["env"]["TESTS_FILES"] == (
        "${{ needs.detect-changes.outputs.tests-content-files || "
        "needs.detect-changes.outputs.tests-files || '[]' }}"
    )
    comment_step = next(
        s
        for s in job["steps"]
        if s.get("name") == "Add the duration-guard result to the CI summary comment"
    )
    assert comment_step["continue-on-error"] is True and (
        "success() || failure()" in comment_step["if"]
    )
    assert comment_step["env"]["TEST_TIER"] == (
        "${{ needs.determine_matrix.outputs.test_tier }}"
    )
    assert "testTier: process.env.TEST_TIER" in comment_step["with"]["script"]

    # New script and baseline are covered by .github/path-filters.yml.
    filters = yaml.safe_load(
        (REPO_ROOT / ".github/path-filters.yml").read_text(encoding="utf-8")
    )
    assert "scripts/lint/**" in filters["ci"]
    assert "**/*.py" in filters["encoding_audit"]


def test_duration_guard_step_passes_the_pr_tier_to_the_script() -> None:
    """The ready PR tier reaches --tier through env, never through ${{ }} in run."""
    workflow = yaml.safe_load(
        (REPO_ROOT / ".github/workflows/build-publish_to_pypi.yml").read_text(
            encoding="utf-8"
        )
    )
    check_step = next(
        s
        for s in workflow["jobs"]["test_duration_guard"]["steps"]
        if s.get("name") == "Check runner-normalised test durations against baseline"
    )
    # physics-core runs evaluate with --tier physics-core (physics skipped as
    # tier_subset rather than reported unavailable for low coverage).
    assert check_step["env"]["TEST_TIER"] == (
        "${{ needs.determine_matrix.outputs.test_tier }}"
    )
    assert 'args=(--tier "$TEST_TIER")' in check_step["run"]
    assert '"${args[@]}"' in check_step["run"]
    # The pre-Schema-2 baseline fallback is gone: master carries Schema 2.
    assert "BASELINE_SCHEMA" not in check_step["run"]
    assert "GATE_AXIS_SCHEMA" not in check_step["env"]


def test_duration_guard_bypass_label_lookup_and_skip_wiring(
    tmp_path: Path, workflow_bash_and_jq: tuple[str, str]
) -> None:
    """0-ci:duration-guard-ok is read live via gh api and skips the check steps."""
    bash_bin, _ = workflow_bash_and_jq
    workflow = yaml.safe_load(
        (REPO_ROOT / ".github/workflows/build-publish_to_pypi.yml").read_text(
            encoding="utf-8"
        )
    )
    triggers = workflow[True] if True in workflow else workflow["on"]
    assert triggers["pull_request"]["types"] == [
        "opened",
        "synchronize",
        "reopened",
        "ready_for_review",
    ]

    steps = workflow["jobs"]["test_duration_guard"]["steps"]
    assert steps[0]["with"]["ref"] == "${{ github.event.pull_request.base.sha }}"

    bypass_step = next(s for s in steps if s.get("id") == "bypass")
    assert steps.index(bypass_step) == 1
    assert not bypass_step.get("continue-on-error", False)
    assert "if" not in bypass_step
    assert bypass_step["env"] == {
        "GH_TOKEN": "${{ github.token }}",
        "REPO": "${{ github.repository }}",
        "PR_NUMBER": "${{ github.event.pull_request.number }}",
        "BYPASS_LABEL": "0-ci:duration-guard-ok",
    }
    assert "${{" not in bypass_step["run"]

    skip_cond = "steps.bypass.outputs.bypass != 'true'"
    setup_python = next(
        s for s in steps if str(s.get("uses", "")).startswith("actions/setup-python@")
    )
    assert setup_python.get("if") == skip_cond

    download_steps = [
        s
        for s in steps
        if str(s.get("uses", "")).startswith("actions/download-artifact@")
    ]
    assert len(download_steps) == 4
    for dl in download_steps:
        assert dl.get("if") == skip_cond, dl.get("name")

    check_step = next(
        s
        for s in steps
        if s.get("name") == "Check runner-normalised test durations against baseline"
    )
    assert check_step.get("if") == skip_cond
    assert not check_step.get("continue-on-error", False)
    assert "${{" not in check_step["run"]

    comment_step = next(
        s
        for s in steps
        if s.get("name") == "Add the duration-guard result to the CI summary comment"
    )
    assert comment_step["env"]["DURATION_GUARD_BYPASS"] == (
        "${{ steps.bypass.outputs.bypass || 'false' }}"
    )
    assert "const bypassed = process.env.DURATION_GUARD_BYPASS === 'true';" in (
        comment_step["with"]["script"]
    )
    assert "bypassed," in comment_step["with"]["script"]

    download_indices = [steps.index(dl) for dl in download_steps]
    assert (
        1
        < steps.index(setup_python)
        < min(download_indices)
        <= max(download_indices)
        < steps.index(check_step)
        < steps.index(comment_step)
    )

    bin_dir = tmp_path / "bin"
    bin_dir.mkdir()
    gh_stub = bin_dir / "gh"
    gh_stub.write_text(
        "#!/usr/bin/env bash\n"
        "set -euo pipefail\n"
        'expected_endpoint="repos/${EXPECTED_REPO}/issues/${EXPECTED_PR}/labels?per_page=100"\n'
        'if [ "$#" -ne 5 ] || [ "$1" != "api" ] || [ "$2" != "--paginate" ] || '
        '[ "$3" != "$expected_endpoint" ] || [ "$4" != "--jq" ] || '
        '[ "$5" != "[.[].name]" ]; then\n'
        '  echo "unexpected gh args: $*" >&2\n'
        "  exit 99\n"
        "fi\n"
        'if [ "${STUB_GH_FAIL:-0}" = "1" ]; then\n'
        '  echo "simulated API failure" >&2\n'
        "  exit 17\n"
        "fi\n"
        'printf "%s\\n" "${STUB_GH_OUTPUT}"\n',
        encoding="utf-8",
    )
    gh_stub.chmod(gh_stub.stat().st_mode | stat.S_IXUSR)

    base_env = os.environ.copy()
    base_env["PATH"] = f"{bin_dir}:{base_env.get('PATH', '')}"

    def _run_bypass(
        *,
        case_id: str,
        pr_number: str,
        gh_output: str = "[]",
        gh_fail: bool = False,
    ) -> tuple[subprocess.CompletedProcess[str], str, str]:
        gh_out = tmp_path / f"github_output_{case_id}"
        gh_out.write_text("", encoding="utf-8")
        summary = tmp_path / f"summary_{case_id}.md"
        summary.write_text("", encoding="utf-8")
        env = base_env | {
            "GH_TOKEN": "stub",
            "REPO": "UMEP-dev/SUEWS",
            "EXPECTED_REPO": "UMEP-dev/SUEWS",
            "PR_NUMBER": pr_number,
            "EXPECTED_PR": pr_number,
            "BYPASS_LABEL": "0-ci:duration-guard-ok",
            "GITHUB_OUTPUT": str(gh_out),
            "GITHUB_STEP_SUMMARY": str(summary),
            "STUB_GH_OUTPUT": gh_output,
            "STUB_GH_FAIL": "1" if gh_fail else "0",
        }
        proc = subprocess.run(
            [bash_bin, "-e", "-o", "pipefail", "-c", bypass_step["run"]],
            env=env,
            capture_output=True,
            text=True,
            check=False,
        )
        return (
            proc,
            gh_out.read_text(encoding="utf-8"),
            summary.read_text(encoding="utf-8"),
        )

    # Full label-transition cycle on PR #42: absent -> added -> removed on manual re-runs.
    proc, out, summary = _run_bypass(
        case_id="42_initial_absent", pr_number="42", gh_output='["1-maintenance"]'
    )
    assert proc.returncode == 0, proc.stderr
    assert out == "bypass=false\n"
    assert summary == ""

    proc, out, summary = _run_bypass(
        case_id="42_after_label_added",
        pr_number="42",
        gh_output='["1-maintenance","0-ci:duration-guard-ok"]',
    )
    assert proc.returncode == 0, proc.stderr
    assert out == "bypass=true\n"
    assert "Skipped: PR #42 carries `0-ci:duration-guard-ok`." in summary

    proc, out, summary = _run_bypass(
        case_id="42_after_label_removed", pr_number="42", gh_output='["1-maintenance"]'
    )
    assert proc.returncode == 0, proc.stderr
    assert out == "bypass=false\n"
    assert summary == ""

    # Multi-page paginated match writes bypass=true and step summary skip notice.
    proc, out, summary = _run_bypass(
        case_id="43_paginated",
        pr_number="43",
        gh_output='["1-maintenance"]\n["0-ci:duration-guard-ok"]',
    )
    assert proc.returncode == 0, proc.stderr
    assert out == "bypass=true\n"
    assert "Skipped: PR #43 carries `0-ci:duration-guard-ok`." in summary

    # Empty or non-numeric PR_NUMBER fails closed to bypass=false.
    for idx, bad_pr in enumerate(("", "not-a-number")):
        proc, out, summary = _run_bypass(
            case_id=f"bad_pr_{idx}",
            pr_number=bad_pr,
            gh_output='["0-ci:duration-guard-ok"]',
        )
        assert proc.returncode == 0, proc.stderr
        assert out == "bypass=false\n"
        assert summary == ""

    # API failure stops the job with its exact failure status instead of silently bypassing.
    proc, out, summary = _run_bypass(
        case_id="45_api_failure", pr_number="45", gh_fail=True
    )
    assert proc.returncode == 17, proc.stderr
    assert "simulated API failure" in proc.stderr
    assert "unexpected gh args" not in proc.stderr
    assert out == ""
    assert summary == ""


def _write_multi_axis_run(
    root: Path,
    *,
    factors: dict[str, float],
    unit_shard_factors: tuple[float, float],
    include_tooling: bool = True,
    extra_native: tuple[str, float] | None = None,
    extra_unit: tuple[str, float] | None = None,
    include_legacy_api: bool = False,
) -> None:
    tooling_nodes = [f"test/core/test_tool_{i:02d}.py::test_t" for i in range(8)]
    unit_nodes = [f"test/data_model/test_unit_{i:02d}.py::test_u" for i in range(30)]
    native_nodes = [f"test/core/test_native_{i:02d}.py::test_n" for i in range(10)]
    phys_nodes = [f"test/physics/test_phys_{i:02d}.py::test_p" for i in range(10)]

    if include_tooling:
        _write_artefact(
            root / "tooling" / "tooling-cp312-linux-x86_64.json",
            [
                _record(nid, call=1.5 * factors["tooling"], markers=("tooling",))
                for nid in tooling_nodes
            ],
        )
    for shard_idx, s_factor in enumerate(unit_shard_factors, start=1):
        recs = [
            _record(nid, call=2.0 * s_factor, markers=("unit",))
            for nid in unit_nodes
            if _shard_of(nid, 2) == shard_idx
        ]
        if extra_unit is not None and shard_idx == 1:
            recs.append(
                _record(extra_unit[0], call=extra_unit[1] * s_factor, markers=("unit",))
            )
        _write_artefact(
            root
            / "unit"
            / f"ci-metrics-unit-cp312-linux-x86_64-shard-{shard_idx}-of-2"
            / f"unit-cp312-linux-x86_64-shard-{shard_idx}-of-2.json",
            recs,
        )
    native_recs = [
        _record(nid, call=3.0 * factors["native"], markers=("native",))
        for nid in native_nodes
    ]
    if extra_native is not None:
        native_recs.append(
            _record(
                extra_native[0],
                call=extra_native[1] * factors["native"],
                markers=("native",),
            )
        )
    _write_artefact(root / "native" / "native-cp312-manylinux-x86_64.json", native_recs)
    _write_artefact(
        root / "physics" / "physics-cp312-manylinux-x86_64-pytest.json",
        [
            _record(nid, call=4.0 * factors["physics"], markers=("physics",))
            for nid in phys_nodes
        ],
    )
    if include_legacy_api:
        # Transitional legacy API artefact must be ignored when building/evaluating schema 2.
        _write_artefact(
            root / "api" / "api-cp312-manylinux-x86_64.json",
            [_record("test/core/test_legacy.py::test_old", call=5.0, markers=("api",))],
        )


def _build_schema2_baseline_file(tmp_path: Path) -> Path:
    unit_factors = {"tooling": 1.0, "native": 1.0, "physics": 1.0}
    run1 = tmp_path / "runs" / "2001"
    run2 = tmp_path / "runs" / "2002"
    _write_multi_axis_run(
        run1,
        factors=unit_factors,
        unit_shard_factors=(0.8, 1.2),
        include_legacy_api=True,
    )
    _write_multi_axis_run(
        run2,
        factors=unit_factors,
        unit_shard_factors=(1.2, 0.8),
        include_legacy_api=True,
    )
    baseline_path = tmp_path / "baseline_v2.json"
    rc = guard.main([
        "--write-baseline",
        "--baseline-schema",
        "2",
        "--baseline",
        str(baseline_path),
        str(run1),
        str(run2),
    ])
    assert rc == 0
    return baseline_path


@pytest.mark.smoke
@pytest.mark.core
def test_schema2_multi_axis_baseline_build_and_clean_bimodal_eval(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    """Schema 2 (`tooling|unit|native|physics`) builds, loads, and normalises bimodal shards."""
    baseline_path = _build_schema2_baseline_file(tmp_path)
    capsys.readouterr()

    raw = json.loads(baseline_path.read_text(encoding="utf-8"))
    assert raw["schema_version"] == 2
    assert list(raw["lanes"]) == ["tooling", "unit", "native", "physics"]
    assert raw["lanes"]["tooling"]["total_cpu_seconds"] == pytest.approx(12.0)
    assert raw["lanes"]["unit"]["total_cpu_seconds"] == pytest.approx(60.0)
    assert raw["lanes"]["native"]["total_cpu_seconds"] == pytest.approx(30.0)
    assert raw["lanes"]["physics"]["total_cpu_seconds"] == pytest.approx(40.0)
    loaded = guard.load_baseline(baseline_path)
    assert loaded.schema_version == 2
    assert tuple(loaded.lanes) == ("tooling", "unit", "native", "physics")

    clean_run = tmp_path / "eval_clean"
    _write_multi_axis_run(
        clean_run,
        factors={"tooling": 0.75, "native": 1.35, "physics": 1.60},
        unit_shard_factors=(0.70, 1.50),
        include_legacy_api=True,
    )
    clean_json = tmp_path / "clean_v2.json"
    clean_md = tmp_path / "clean_v2.md"
    rc = guard.main([
        str(clean_run),
        "--baseline",
        str(baseline_path),
        "--no-changed-test-files",
        "--json",
        str(clean_json),
        "--markdown",
        str(clean_md),
        "--annotations",
    ])
    capsys.readouterr()
    assert rc == 0
    payload = json.loads(clean_json.read_text(encoding="utf-8"))
    assert payload["ok"] is True
    assert payload["complete"] is True
    assert set(payload["lanes"]) == {"tooling", "unit", "native", "physics"}
    assert "api-cp312-manylinux-x86_64.json" not in payload["sources"]
    assert payload["lanes"]["unit"]["artefact_count"] == 2


@pytest.mark.smoke
@pytest.mark.core
def test_schema2_multi_axis_detects_regression_marker_drift_and_missing_lane(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    """Schema 2 flags lane regressions, under-marked changed tests, and missing axes."""
    baseline_path = _build_schema2_baseline_file(tmp_path)
    capsys.readouterr()

    drift_run = tmp_path / "eval_drift"
    _write_multi_axis_run(
        drift_run,
        factors={"tooling": 1.0, "native": 1.2, "physics": 1.0},
        unit_shard_factors=(0.70, 1.40),
        extra_native=("test/core/test_added_native.py::test_slow_bridge", 4.5),
        extra_unit=("test/data_model/test_added_unit.py::test_heavy_unit", 25.0),
    )
    drift_json = tmp_path / "drift_v2.json"
    rc_drift = guard.main([
        str(drift_run),
        "--baseline",
        str(baseline_path),
        "--test-file",
        "test/data_model/test_added_unit.py",
        "--json",
        str(drift_json),
        "--annotations",
    ])
    drift_out = capsys.readouterr().out
    assert rc_drift == 1
    drift_payload = json.loads(drift_json.read_text(encoding="utf-8"))
    assert drift_payload["lanes"]["native"]["regressed"] is True
    assert drift_payload["lanes"]["native"]["delta_ratio"] == pytest.approx(0.15)
    assert len(drift_payload["marker_warnings"]) == 1
    assert drift_payload["marker_warnings"][0]["lane"] == "unit"
    assert drift_payload["marker_warnings"][0]["wanted"] == "medium"
    assert "::warning title=Test duration regression::native lane" in drift_out
    assert (
        "::warning title=Test cost marker::"
        "test/data_model/test_added_unit.py::test_heavy_unit (unit)" in drift_out
    )

    missing_tooling = tmp_path / "eval_missing_tooling"
    _write_multi_axis_run(
        missing_tooling,
        factors={"tooling": 1.0, "native": 1.0, "physics": 1.0},
        unit_shard_factors=(1.0, 1.0),
        include_tooling=False,
    )
    incomplete_json = tmp_path / "incomplete_v2.json"
    rc_inc = guard.main([
        str(missing_tooling),
        "--baseline",
        str(baseline_path),
        "--no-changed-test-files",
        "--json",
        str(incomplete_json),
    ])
    capsys.readouterr()
    assert rc_inc == 1
    inc_payload = json.loads(incomplete_json.read_text(encoding="utf-8"))
    assert inc_payload["complete"] is False
    assert inc_payload["status"] == "incomplete"
    assert inc_payload["incomplete_lanes"] == ["tooling"]


@pytest.mark.smoke
@pytest.mark.core
def test_schema2_cohorts_alias_and_schema_validation_fail_closed(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    """Schema 2 accepts `lanes` or `cohorts`, and both schemas fail closed on mismatches."""
    v2_base = guard.DurationBaseline(
        schema_version=2,
        phase="call",
        min_reference_seconds=1.0,
        max_references_per_lane=200,
        generated_from_runs=("2001",),
        lanes={
            lane: guard.LaneBaseline(
                lane,
                10.0,
                5,
                {f"test/core/test_{lane}_{i}.py::test_r": 2.0 for i in range(5)},
            )
            for lane in ("tooling", "unit", "native", "physics")
        },
    )
    v2_dict = guard.baseline_to_dict(v2_base)

    # Schema 2 with `cohorts` alias loads identically to `lanes`.
    cohorts_path = tmp_path / "v2_cohorts.json"
    cohorts_path.write_text(
        json.dumps({
            **{k: v for k, v in v2_dict.items() if k != "lanes"},
            "cohorts": v2_dict["lanes"],
        }),
        encoding="utf-8",
    )
    loaded = guard.load_baseline(cohorts_path)
    assert loaded.schema_version == 2
    assert tuple(loaded.lanes) == ("tooling", "unit", "native", "physics")

    # Schema 2 defining both `lanes` and `cohorts` is rejected.
    both_path = tmp_path / "v2_both.json"
    both_path.write_text(
        json.dumps({**v2_dict, "cohorts": v2_dict["lanes"]}), encoding="utf-8"
    )
    with pytest.raises(ValueError, match="cannot define both 'lanes' and 'cohorts'"):
        guard.load_baseline(both_path)

    # Schema 2 missing any required axis or carrying unexpected lanes is rejected.
    for drop_lane in ("tooling", "unit", "native", "physics"):
        missing_dict = json.loads(json.dumps(v2_dict))
        del missing_dict["lanes"][drop_lane]
        bad_path = tmp_path / f"v2_missing_{drop_lane}.json"
        bad_path.write_text(json.dumps(missing_dict), encoding="utf-8")
        with pytest.raises(ValueError, match=rf"missing required lane.*{drop_lane}"):
            guard.load_baseline(bad_path)

    for extra_lane in ("api", "bogus"):
        extra_dict = json.loads(json.dumps(v2_dict))
        extra_dict["lanes"][extra_lane] = extra_dict["lanes"]["unit"]
        bad_path = tmp_path / f"v2_extra_{extra_lane}.json"
        bad_path.write_text(json.dumps(extra_dict), encoding="utf-8")
        with pytest.raises(ValueError, match=rf"unexpected lane.*{extra_lane}"):
            guard.load_baseline(bad_path)

    # Schema 1 rejects `cohorts` alias, extra schema 2 lanes, and invalid schema versions.
    v1_dict = guard.baseline_to_dict(_synthetic_baseline())
    bad_v1_cohorts = tmp_path / "v1_cohorts.json"
    bad_v1_cohorts.write_text(
        json.dumps({
            **{k: v for k, v in v1_dict.items() if k != "lanes"},
            "cohorts": v1_dict["lanes"],
        }),
        encoding="utf-8",
    )
    with pytest.raises(ValueError, match="must define required lanes"):
        guard.load_baseline(bad_v1_cohorts)

    v1_extra = json.loads(json.dumps(v1_dict))
    v1_extra["lanes"]["tooling"] = v1_extra["lanes"]["api"]
    bad_v1_extra = tmp_path / "v1_extra.json"
    bad_v1_extra.write_text(json.dumps(v1_extra), encoding="utf-8")
    with pytest.raises(ValueError, match=r"unexpected lane.*tooling"):
        guard.load_baseline(bad_v1_extra)

    for idx, bad_ver in enumerate((0, 4, True, [], {})):
        bad_ver_path = tmp_path / f"bad_ver_{idx}.json"
        bad_ver_path.write_text(
            json.dumps({**v1_dict, "schema_version": bad_ver}), encoding="utf-8"
        )
        with pytest.raises(ValueError, match="unsupported baseline schema"):
            guard.load_baseline(bad_ver_path)
        with pytest.raises(ValueError, match="unsupported baseline schema"):
            guard.build_baseline([tmp_path], schema_version=bad_ver)  # type: ignore[arg-type]
        assert guard.main([str(tmp_path), "--baseline", str(bad_ver_path)]) == 2
        cli_out = capsys.readouterr().out
        assert "[X]" in cli_out
        assert "unsupported baseline schema" in cli_out


@pytest.mark.smoke
@pytest.mark.core
def test_infer_lane_dual_schema_ambiguity_and_transitional_shim_isolation(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    """`infer_lane` handles schema 1/2 paths, transitional shim markers, and cross-schema isolation."""
    # Path-based inference across schema 1 & 2, plus ambiguity & tmp_path collision resistance.
    assert (
        guard.infer_lane(tmp_path / "tooling-cp312-linux-x86_64.json", []) == "tooling"
    )
    assert guard.infer_lane(tmp_path / "unit-cp312-linux-x86_64.json", []) == "unit"
    assert (
        guard.infer_lane(tmp_path / "native-cp312-manylinux-x86_64.json", [])
        == "native"
    )
    assert (
        guard.infer_lane(
            tmp_path / "physics-core-cp312-manylinux-x86_64-pytest.json", []
        )
        == "physics"
    )
    assert (
        guard.infer_lane(
            tmp_path / "ci-metrics-native-cp312-manylinux-x86_64" / "pytest.json", []
        )
        == "native"
    )
    assert guard.infer_lane(tmp_path / "api-physics.json", []) is None
    assert guard.infer_lane(tmp_path / "unit-native-cp312.json", []) is None
    assert (
        guard.infer_lane(tmp_path / "ci-metrics-unit-native-cp312" / "pytest.json", [])
        is None
    )
    # Labelled filenames inside ambiguous or contradictory directories must fail closed.
    assert (
        guard.infer_lane(
            tmp_path / "ci-metrics-unit-native-cp312" / "unit-cp312.json", []
        )
        is None
    )
    assert (
        guard.infer_lane(tmp_path / "native" / "unit-cp312.json", []) is None
    )

    # Unrelated pytest temp dir containing `unit` must not override marker fallback.
    api_test = cost_markers.TestCost(
        "test/core/test_x.py::test_a", ("api",), 1.0, 1.2, "results.json"
    )
    assert (
        guard.infer_lane(tmp_path / "test_unit_something0" / "results.json", [api_test])
        == "api"
    )

    # Transitional dual-marked (`unit` + `api` shim) artefact with generic filename resolves
    # by active `allowed_lanes` and fails closed when unscoped.
    shim_test = cost_markers.TestCost(
        "test/data_model/test_x.py::test_u", ("api", "unit"), 1.0, 1.2, "results.json"
    )
    generic_path = tmp_path / "run_x" / "results.json"
    assert guard.infer_lane(generic_path, [shim_test]) is None
    assert (
        guard.infer_lane(generic_path, [shim_test], allowed_lanes=("api", "physics"))
        == "api"
    )
    assert (
        guard.infer_lane(
            generic_path,
            [shim_test],
            allowed_lanes=("tooling", "unit", "native", "physics"),
        )
        == "unit"
    )
    # Mixed-lane generic artefact (`physics` + foreign `api`-only test) must fail closed
    # under schema 2 rather than assigning the foreign test to `physics`.
    phys_test = cost_markers.TestCost(
        "test/physics/test_p.py::test_p", ("physics",), 2.0, 2.4, "results.json"
    )
    assert (
        guard.infer_lane(
            generic_path,
            [phys_test, api_test],
            allowed_lanes=("tooling", "unit", "native", "physics"),
        )
        is None
    )

    # Cross-schema CLI isolation + ambiguous-directory rejection: schema 2 artefacts
    # (and a labelled api file under an ambiguous directory) evaluated against a
    # schema 1 baseline must leave `api` missing rather than entering evaluation.
    v1_baseline = _synthetic_baseline()
    v1_path = tmp_path / "v1_baseline.json"
    guard.write_baseline(v1_baseline, v1_path)

    mixed_dir = tmp_path / "schema2_artefacts"
    _write_artefact(
        mixed_dir / "unit" / "unit-cp312-linux-x86_64.json",
        [
            _record(nid, call=cpu, markers=("api", "unit"))
            for nid, cpu in v1_baseline.lanes["api"].reference_tests.items()
        ],
    )
    _write_artefact(
        mixed_dir
        / "ci-metrics-api-unit-cp312"
        / "api-cp312-manylinux-x86_64.json",
        [
            _record(nid, call=cpu, markers=("api",))
            for nid, cpu in v1_baseline.lanes["api"].reference_tests.items()
        ],
    )
    _write_artefact(
        mixed_dir / "physics" / "physics-cp312-manylinux-x86_64-pytest.json",
        [
            _record(nid, call=cpu, markers=("physics",))
            for nid, cpu in v1_baseline.lanes["physics"].reference_tests.items()
        ],
    )
    out_json = tmp_path / "cross_schema.json"
    rc = guard.main([
        str(mixed_dir),
        "--baseline",
        str(v1_path),
        "--no-changed-test-files",
        "--json",
        str(out_json),
    ])
    capsys.readouterr()
    assert rc == 1
    payload = json.loads(out_json.read_text(encoding="utf-8"))
    assert payload["complete"] is False
    assert payload["lanes"]["physics"]["status"] == "ok"
    assert payload["lanes"]["api"]["status"] == "missing"
    assert payload["incomplete_lanes"] == ["api"]
    assert "unit-cp312-linux-x86_64.json" not in payload["sources"]


@pytest.mark.smoke
@pytest.mark.core
def test_mixed_foreign_lane_generic_artefact_fails_closed_under_schema2(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    """An unlabelled `physics` + foreign `api`-only artefact must not pollute schema 2 `physics`."""
    v2_path = _build_schema2_baseline_file(tmp_path / "base")
    capsys.readouterr()
    v2_loaded = guard.load_baseline(v2_path)
    eval_dir = tmp_path / "eval"
    mixed_recs = [
        _record(nid, call=cpu, markers=("physics",))
        for nid, cpu in v2_loaded.lanes["physics"].reference_tests.items()
    ]
    mixed_recs.append(
        _record(
            "test/core/test_foreign_api.py::test_heavy", call=500.0, markers=("api",)
        )
    )
    _write_artefact(eval_dir / "results.json", mixed_recs)
    out_json = tmp_path / "report.json"
    rc = guard.main([
        str(eval_dir),
        "--baseline",
        str(v2_path),
        "--no-changed-test-files",
        "--json",
        str(out_json),
    ])
    capsys.readouterr()
    assert rc == 1
    payload = json.loads(out_json.read_text(encoding="utf-8"))
    assert payload["lanes"]["physics"]["status"] == "missing"
    assert payload["lanes"]["physics"]["regressed"] is False
    assert "results.json" not in payload["sources"]


def _write_stratified_nightly_run(
    root: Path,
    *,
    factor: float = 1.0,
    extra_unit_slow_cpu: float = 40.0,
) -> None:
    """Write an unsharded Schema 2 nightly ``all``-tier run with extra slow unit cost."""
    _write_multi_axis_run(
        root,
        factors={"tooling": factor, "native": factor, "physics": factor},
        unit_shard_factors=(factor, factor),
        extra_unit=(
            "test/data_model/test_nightly_slow.py::test_exhaustive_slow",
            extra_unit_slow_cpu,
        ),
    )


def _build_stratified_schema2_baseline(tmp_path: Path) -> Path:
    """Build a Schema 2 baseline containing both PR/merge-queue and nightly ``all`` cohorts."""
    unit_factors = {"tooling": 1.0, "native": 1.0, "physics": 1.0}
    mg1 = tmp_path / "mg" / "3001"
    mg2 = tmp_path / "mg" / "3002"
    _write_multi_axis_run(mg1, factors=unit_factors, unit_shard_factors=(0.8, 1.2))
    _write_multi_axis_run(mg2, factors=unit_factors, unit_shard_factors=(1.2, 0.8))
    n1 = tmp_path / "nightly" / "4001"
    n2 = tmp_path / "nightly" / "4002"
    _write_stratified_nightly_run(n1, factor=0.9)
    _write_stratified_nightly_run(n2, factor=1.1)

    baseline_path = tmp_path / "baseline_stratified.json"
    rc = guard.main([
        "--write-baseline",
        "--baseline-schema",
        "2",
        "--baseline",
        str(baseline_path),
        str(mg1),
        str(mg2),
        "--all-tier-runs",
        str(n1),
        str(n2),
    ])
    assert rc == 0
    return baseline_path


@pytest.mark.smoke
@pytest.mark.core
def test_stratified_all_tier_baseline_build_roundtrip_and_eval(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    """`--all-tier-runs` writes a stratified `all` cohort that round-trips and evaluates nightlies."""
    baseline_path = _build_stratified_schema2_baseline(tmp_path)
    out = capsys.readouterr().out
    assert "stratified tiers: all: 2 run(s)" in out

    loaded = guard.load_baseline(baseline_path)
    assert "all" in loaded.tiers
    assert loaded.tiers["all"].generated_from_runs == ("4001", "4002")
    assert loaded.tiers["all"].lanes["unit"].total_cpu_seconds == pytest.approx(100.0)
    assert loaded.lanes["unit"].total_cpu_seconds == pytest.approx(60.0)

    roundtrip = tmp_path / "roundtrip.json"
    guard.write_baseline(loaded, roundtrip)
    assert roundtrip.read_bytes() == baseline_path.read_bytes()

    nightly_ok = tmp_path / "eval_nightly_ok"
    _write_stratified_nightly_run(nightly_ok, factor=1.35)
    ok_json = tmp_path / "nightly_ok.json"
    ok_md = tmp_path / "nightly_ok.md"
    rc_ok = guard.main([
        str(nightly_ok),
        "--baseline",
        str(baseline_path),
        "--tier",
        "all",
        "--no-changed-test-files",
        "--json",
        str(ok_json),
        "--markdown",
        str(ok_md),
    ])
    capsys.readouterr()
    assert rc_ok == 0
    ok_payload = json.loads(ok_json.read_text(encoding="utf-8"))
    assert ok_payload["ok"] is True
    assert ok_payload["tier"] == "all"
    assert "tier `all`" in ok_md.read_text(encoding="utf-8")

    # Nightly slowdown over the stratified `all` baseline is caught cleanly.
    nightly_reg = tmp_path / "eval_nightly_reg"
    _write_stratified_nightly_run(nightly_reg, factor=1.0, extra_unit_slow_cpu=60.0)
    reg_json = tmp_path / "nightly_reg.json"
    rc_reg = guard.main([
        str(nightly_reg),
        "--baseline",
        str(baseline_path),
        "--tier",
        "all",
        "--no-changed-test-files",
        "--json",
        str(reg_json),
    ])
    capsys.readouterr()
    assert rc_reg == 1
    reg_payload = json.loads(reg_json.read_text(encoding="utf-8"))
    assert reg_payload["lanes"]["unit"]["regressed"] is True


@pytest.mark.smoke
@pytest.mark.core
def test_physics_core_tier_skips_valid_witness_and_fails_closed_on_defects(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    """`--tier physics-core` checks tooling/unit/native and validates before skipping physics."""
    baseline_path = _build_schema2_baseline_file(tmp_path / "base")
    capsys.readouterr()

    pc_run = tmp_path / "eval_pc"
    _write_multi_axis_run(
        pc_run,
        factors={"tooling": 1.2, "native": 0.9, "physics": 1.0},
        unit_shard_factors=(0.8, 1.3),
    )
    # Replace full physics with a 2-test witness artefact (far below 90% of full physics).
    _write_artefact(
        pc_run / "physics" / "physics-cp312-manylinux-x86_64-pytest.json",
        [
            _record(
                "test/core/test_sample_output_exact.py::test_exact",
                call=25.0,
                markers=("physics",),
            ),
            _record(
                "test/physics/test_anohm_revival.py::test_anohm",
                call=0.8,
                markers=("physics", "smoke"),
            ),
        ],
    )
    pc_json = tmp_path / "pc.json"
    pc_md = tmp_path / "pc.md"
    rc = guard.main([
        str(pc_run),
        "--baseline",
        str(baseline_path),
        "--tier",
        "physics-core",
        "--no-changed-test-files",
        "--json",
        str(pc_json),
        "--markdown",
        str(pc_md),
        "--annotations",
    ])
    cli_out = capsys.readouterr().out
    assert rc == 0
    assert "::warning" not in cli_out
    payload = json.loads(pc_json.read_text(encoding="utf-8"))
    assert payload["ok"] is True
    assert payload["complete"] is True
    assert payload["tier"] == "physics-core"
    assert payload["lanes"]["physics"]["status"] == "skipped"
    assert payload["lanes"]["physics"]["reason_code"] == "tier_subset"
    assert payload["lanes"]["physics"]["measured_count"] == 2
    assert "tier `physics-core`" in pc_md.read_text(encoding="utf-8")

    # Missing physics artefact still fails closed even under physics-core.
    (pc_run / "physics" / "physics-cp312-manylinux-x86_64-pytest.json").unlink()
    miss_json = tmp_path / "pc_missing.json"
    rc_miss = guard.main([
        str(pc_run),
        "--baseline",
        str(baseline_path),
        "--tier",
        "physics-core",
        "--no-changed-test-files",
        "--json",
        str(miss_json),
    ])
    capsys.readouterr()
    assert rc_miss == 1
    assert (
        json.loads(miss_json.read_text(encoding="utf-8"))["lanes"]["physics"]["status"]
        == "missing"
    )

    # Zero measured physics tests (all skipped) and incomplete session both fail closed.
    _write_artefact(
        pc_run / "physics" / "physics-cp312-manylinux-x86_64-pytest.json",
        [
            _record(
                "test/physics/test_s.py::test_skip",
                call=0.0,
                markers=("physics",),
                outcome="skipped",
            )
        ],
    )
    zero_json = tmp_path / "pc_zero.json"
    assert (
        guard.main([
            str(pc_run),
            "--baseline",
            str(baseline_path),
            "--tier",
            "physics-core",
            "--no-changed-test-files",
            "--json",
            str(zero_json),
        ])
        == 1
    )
    capsys.readouterr()
    assert (
        json.loads(zero_json.read_text(encoding="utf-8"))["lanes"]["physics"][
            "reason_code"
        ]
        == "no_measured_tests"
    )

    (pc_run / "physics" / "physics-cp312-manylinux-x86_64-pytest.json").write_text(
        json.dumps({
            "schema_version": 2,
            "tests": [
                _record(
                    "test/physics/test_p.py::test_a", call=1.0, markers=("physics",)
                )
            ],
            "result": {"exit_code": 2},
        }),
        encoding="utf-8",
    )
    bad_json = tmp_path / "pc_bad_exit.json"
    assert (
        guard.main([
            str(pc_run),
            "--baseline",
            str(baseline_path),
            "--tier",
            "physics-core",
            "--no-changed-test-files",
            "--json",
            str(bad_json),
        ])
        == 1
    )
    capsys.readouterr()
    assert (
        json.loads(bad_json.read_text(encoding="utf-8"))["lanes"]["physics"][
            "reason_code"
        ]
        == "incomplete_session_exit_code"
    )


@pytest.mark.smoke
@pytest.mark.core
def test_physics_core_tier_fails_closed_on_invalid_timings_and_missing_shards(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    """`--tier physics-core` fails closed on non-finite timings and incomplete shard sets."""
    baseline_path = _build_schema2_baseline_file(tmp_path / "base")
    capsys.readouterr()

    pc_run = tmp_path / "eval_pc_defects"
    _write_multi_axis_run(
        pc_run,
        factors={"tooling": 1.0, "native": 1.0, "physics": 1.0},
        unit_shard_factors=(1.0, 1.0),
    )
    phys_file = pc_run / "physics" / "physics-cp312-manylinux-x86_64-pytest.json"

    # Non-finite (negative) timing in physics artefact must fail closed as invalid_measurements.
    phys_file.write_text(
        json.dumps({
            "schema_version": 2,
            "tests": [
                _record(
                    "test/physics/test_p.py::test_bad", call=-1.0, markers=("physics",)
                )
            ],
        }),
        encoding="utf-8",
    )
    nan_json = tmp_path / "pc_invalid.json"
    assert (
        guard.main([
            str(pc_run),
            "--baseline",
            str(baseline_path),
            "--tier",
            "physics-core",
            "--no-changed-test-files",
            "--json",
            str(nan_json),
        ])
        == 1
    )
    capsys.readouterr()
    nan_payload = json.loads(nan_json.read_text(encoding="utf-8"))
    assert nan_payload["complete"] is False
    assert nan_payload["lanes"]["physics"]["status"] == "unavailable"
    assert nan_payload["lanes"]["physics"]["reason_code"] == "invalid_measurements"

    # Incomplete physics shard set (1 of 2) must fail closed as missing_shards.
    phys_file.unlink()
    _write_artefact(
        pc_run
        / "physics"
        / "ci-metrics-physics-cp312-manylinux-x86_64-shard-1-of-2"
        / "physics-cp312-manylinux-x86_64-shard-1-of-2-pytest.json",
        [_record("test/physics/test_p.py::test_ok", call=1.0, markers=("physics",))],
    )
    shard_json = tmp_path / "pc_missing_shard.json"
    assert (
        guard.main([
            str(pc_run),
            "--baseline",
            str(baseline_path),
            "--tier",
            "physics-core",
            "--no-changed-test-files",
            "--json",
            str(shard_json),
        ])
        == 1
    )
    capsys.readouterr()
    shard_payload = json.loads(shard_json.read_text(encoding="utf-8"))
    assert shard_payload["complete"] is False
    assert shard_payload["lanes"]["physics"]["status"] == "unavailable"
    assert shard_payload["lanes"]["physics"]["reason_code"] == "missing_shards"


@pytest.mark.smoke
@pytest.mark.core
def test_stratified_tiers_and_cli_options_fail_closed(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    """Invalid tier schemas, missing `all` cohorts, and conflicting CLI flags fail closed."""
    v2_path = _build_schema2_baseline_file(tmp_path / "v2")
    v1_path = tmp_path / "v1.json"
    guard.write_baseline(_synthetic_baseline(), v1_path)
    capsys.readouterr()

    # Requesting --tier all against a baseline without a stratified `all` cohort exits 2.
    assert guard.main([str(tmp_path), "--baseline", str(v2_path), "--tier", "all"]) == 2
    assert "does not define a stratified 'all' tier cohort" in capsys.readouterr().out

    # Schema 1 rejects --tier physics-core and --tier all.
    for tier in ("physics-core", "all"):
        assert (
            guard.main([str(tmp_path), "--baseline", str(v1_path), "--tier", tier]) == 2
        )
        assert "requires baseline schema 2" in capsys.readouterr().out

    # Conflicting CLI flag combinations exit 2.
    assert guard.main(["--write-baseline", "--tier", "all", str(tmp_path)]) == 2
    assert "--tier cannot be combined with --write-baseline" in capsys.readouterr().out
    assert (
        guard.main([
            str(tmp_path),
            "--baseline",
            str(v2_path),
            "--all-tier-runs",
            str(tmp_path),
        ])
        == 2
    )
    assert "--all-tier-runs requires --write-baseline" in capsys.readouterr().out
    assert (
        guard.main([
            "--write-baseline",
            "--baseline-schema",
            "1",
            "--baseline",
            str(tmp_path / "out.json"),
            str(tmp_path),
            "--all-tier-runs",
            str(tmp_path),
        ])
        == 2
    )
    assert "stratified tier_run_paths require baseline schema 2" in (
        capsys.readouterr().out
    )

    # Schema 1 JSON with `tiers`, unknown tier key, or non-dict `tiers` fail closed on load.
    v1_raw = json.loads(v1_path.read_text(encoding="utf-8"))
    bad_v1_tiers = tmp_path / "v1_tiers.json"
    bad_v1_tiers.write_text(json.dumps({**v1_raw, "tiers": {}}), encoding="utf-8")
    with pytest.raises(ValueError, match="does not support stratified 'tiers'"):
        guard.load_baseline(bad_v1_tiers)

    v2_raw = json.loads(v2_path.read_text(encoding="utf-8"))
    bad_tier_key = tmp_path / "v2_bad_tier.json"
    bad_tier_key.write_text(
        json.dumps({**v2_raw, "tiers": {"bogus": {"lanes": v2_raw["lanes"]}}}),
        encoding="utf-8",
    )
    with pytest.raises(ValueError, match="unexpected stratified tier 'bogus'"):
        guard.load_baseline(bad_tier_key)

    bad_runs = tmp_path / "v2_bad_runs.json"
    bad_runs.write_text(
        json.dumps({**v2_raw, "generated_from_runs": [123]}), encoding="utf-8"
    )
    with pytest.raises(
        ValueError, match="generated_from_runs must be a list of non-empty strings"
    ):
        guard.load_baseline(bad_runs)


# --- schema 3: hardware-kind baselines (#2675) --------------------------------

_SLOW_KIND = "Example Slow CPU 7700"
_FAST_KIND = "Example Fast CPU 9900"
_FAMILY_FILE = "test/tooling/test_contract_family.py"


def _write_tooling_kind_artefact(
    path: Path,
    *,
    speed: float,
    family_lag: float = 1.0,
    light_slowdown: float = 1.0,
    family_slowdown: float = 1.0,
    new_tests: int = 0,
    extra_tests: dict[str, float] | None = None,
) -> None:
    """Write a tooling artefact: 10 references, a 4-test family and 20 light tests.

    ``speed`` slows every test; ``family_lag`` slows only the family, as the
    slow hardware kind of #2675 does; the two ``*_slowdown`` factors inject a
    code slowdown into the light tests or the family; ``new_tests`` adds that
    many further light tests, as a grown suite would; ``extra_tests`` adds
    named tests at the given cost, scaled by ``speed``.
    """
    records = [
        _record(
            f"test/tooling/test_ref_{i:02d}.py::test_r", call=2.0 * speed,
            markers=("tooling",),
        )
        for i in range(10)
    ]
    records += [
        _record(
            f"{_FAMILY_FILE}::test_f{i}",
            call=3.0 * speed * family_lag * family_slowdown,
            markers=("tooling",),
        )
        for i in range(4)
    ]
    records += [
        _record(
            f"test/tooling/test_light_{i:02d}.py::test_l",
            call=0.2 * speed * light_slowdown,
            markers=("tooling",),
        )
        for i in range(20)
    ]
    records += [
        _record(
            f"test/tooling/test_new_{i:02d}.py::test_n",
            call=0.2 * speed,
            markers=("tooling",),
        )
        for i in range(new_tests)
    ]
    records += [
        _record(node_id, call=cost * speed, markers=("tooling",))
        for node_id, cost in (extra_tests or {}).items()
    ]
    _write_artefact(path, records)


def _set_hardware(root: Path, kinds: dict[str, str | None] | str | None) -> None:
    """Record ``environment.hardware`` in every artefact under ``root``.

    ``kinds`` is one CPU model for every artefact, ``None`` for no hardware
    block, or a mapping from artefact file name to CPU model.
    """
    for path in sorted(root.rglob("*.json")):
        kind = kinds.get(path.name) if isinstance(kinds, dict) else kinds
        if kind is None:
            continue
        payload = json.loads(path.read_text(encoding="utf-8"))
        payload["environment"] = {
            "hardware": {
                "cpu_model": kind,
                "logical_cpus": 4,
                "machine_product": "Virtual Machine",
                "machine_vendor": "Example Cloud",
            }
        }
        path.write_text(json.dumps(payload), encoding="utf-8")


def _set_generated_at(root: Path, stamp: str | None) -> None:
    """Set (or, with ``None``, remove) ``generated_at`` in every artefact under ``root``."""
    for path in sorted(root.rglob("*.json")):
        payload = json.loads(path.read_text(encoding="utf-8"))
        payload.pop("generated_at", None)
        if stamp is not None:
            payload["generated_at"] = stamp
        path.write_text(json.dumps(payload), encoding="utf-8")


def _write_kind_run(
    root: Path,
    kind: str | None,
    *,
    unit_kinds: tuple[str | None, str | None] | None = None,
    day: int = 1,
    speed_scale: float = 1.0,
    **tooling: Any,
) -> Path:
    """Write a complete schema 2/3 run whose tooling lane ran on ``kind``.

    The slow kind runs every test 1.2x and the family a further 1.8x; the
    fast kind runs every test 0.9x; ``speed_scale`` slows the whole tooling
    lane further, as a busier machine of the same kind would.  The two unit shards run on ``kind`` and
    on a third kind unless ``unit_kinds`` names theirs, so unit has no kind.
    Every artefact is stamped ``generated_at`` on 2026-12-``day``, at the
    run directory's number of seconds past midnight when it is numeric.
    """
    speed = (1.2 if kind == _SLOW_KIND else 0.9) * speed_scale
    family_lag = 1.8 if kind == _SLOW_KIND else 1.0
    _write_multi_axis_run(
        root,
        factors={"tooling": 1.0, "native": 1.0, "physics": 1.0},
        unit_shard_factors=(1.0, 1.0),
        include_tooling=False,
    )
    _write_tooling_kind_artefact(
        root / "tooling" / "tooling-cp312-manylinux-x86_64.json",
        speed=speed,
        family_lag=family_lag,
        **tooling,
    )
    _set_hardware(root, kind)
    if unit_kinds is None and kind is not None:
        unit_kinds = (kind, "Example Other CPU 1100")
    if unit_kinds is not None:
        _set_hardware(
            root / "unit",
            {
                f"unit-cp312-linux-x86_64-shard-{index}-of-2.json": unit_kind
                for index, unit_kind in enumerate(unit_kinds, start=1)
            },
        )
    seconds = int(root.name) % 86400 if root.name.isdigit() else 0
    _set_generated_at(
        root,
        f"2026-12-{day:02d}T{seconds // 3600:02d}:{seconds // 60 % 60:02d}:"
        f"{seconds % 60:02d}Z",
    )
    return root


def _write_kind_baseline(
    tmp_path: Path,
    *,
    slow_runs: int = 5,
    fast_runs: int = 5,
    schema: int = 3,
    extra_args: tuple[str, ...] = (),
) -> Path:
    """Build a baseline from ``slow_runs`` slow-kind and ``fast_runs`` fast-kind runs."""
    runs = [
        _write_kind_run(tmp_path / "runs" / f"{5000 + i}", _SLOW_KIND)
        for i in range(slow_runs)
    ] + [
        _write_kind_run(tmp_path / "runs" / f"{6000 + i}", _FAST_KIND)
        for i in range(fast_runs)
    ]
    baseline_path = tmp_path / f"baseline_v{schema}_{slow_runs}_{fast_runs}.json"
    rc = guard.main([
        "--write-baseline",
        "--baseline-schema",
        str(schema),
        "--baseline",
        str(baseline_path),
        *extra_args,
        *(str(run) for run in runs),
    ])
    assert rc == 0
    return baseline_path


def _judge(
    run: Path, baseline_path: Path, *extra: str
) -> tuple[int, dict[str, Any], str]:
    """Run the CLI on ``run`` and return its exit code, JSON report and Markdown."""
    out_json = run.parent / f"{run.name}-{baseline_path.stem}.json"
    out_md = run.parent / f"{run.name}-{baseline_path.stem}.md"
    out_md.unlink(missing_ok=True)
    rc = guard.main([
        str(run),
        "--baseline",
        str(baseline_path),
        "--json",
        str(out_json),
        "--markdown",
        str(out_md),
        *(extra or ("--no-changed-test-files",)),
    ])
    payload = json.loads(out_json.read_text(encoding="utf-8"))
    return rc, payload, out_md.read_text(encoding="utf-8")


def test_schema3_matched_kind_reads_a_family_lagging_runner_at_zero(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    """A slow kind whose test family lags is a false failure under two-band, not under its kind."""
    v3 = _write_kind_baseline(tmp_path)
    v2 = _write_kind_baseline(tmp_path / "v2", schema=2)
    capsys.readouterr()
    run = _write_kind_run(tmp_path / "eval" / "7001", _SLOW_KIND)

    rc2, two_band, _ = _judge(run, v2)
    assert rc2 == 1
    assert two_band["lanes"]["tooling"]["regressed"] is True
    assert two_band["lanes"]["tooling"]["comparison"] == "two-band"

    rc3, matched, markdown = _judge(run, v3)
    stdout = capsys.readouterr().out
    assert rc3 == 0
    tooling = matched["lanes"]["tooling"]
    assert tooling["comparison"] == "hardware-kind"
    assert tooling["hardware_kind"] == _SLOW_KIND
    assert tooling["kind_source_runs"] == 5
    assert tooling["delta_percent"] == pytest.approx(0.0, abs=0.01)
    assert tooling["two_band_delta_percent"] == pytest.approx(
        two_band["lanes"]["tooling"]["delta_percent"]
    )
    assert tooling["two_band_delta_percent"] > 10.0
    assert tooling["artefacts"][0]["runner_factor"] == pytest.approx(1.0)
    # The summary names the comparison on every surface.
    assert "| Compared with |" in markdown
    assert f"hardware kind '{_SLOW_KIND}' (5 baseline runs; two-band reads +" in markdown
    assert f"compared with hardware kind '{_SLOW_KIND}'" in stdout
    # Sharded lanes whose shards share no kind stay on the two-band estimator.
    assert matched["lanes"]["unit"]["comparison"] == "two-band"


def test_schema3_matched_kind_detects_lane_and_family_slowdowns(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    """A +15% lane slowdown, spread or confined to one family, fails under the kind comparison."""
    v3 = _write_kind_baseline(tmp_path)
    capsys.readouterr()
    kind_total = guard.load_baseline(v3).lanes["tooling"].hardware_kinds[
        _SLOW_KIND
    ].total_cpu_seconds
    # Light tests cost 20 x 0.2 x 1.2 = 4.8 s raw on the slow kind, whose
    # references read 1.0x against the kind, so raw seconds are kind seconds.
    light = _write_kind_run(
        tmp_path / "eval" / "7101",
        _SLOW_KIND,
        light_slowdown=1.0 + 0.15 * kind_total / 4.8,
    )
    rc, payload, _ = _judge(light, v3)
    assert rc == 1
    assert payload["lanes"]["tooling"]["comparison"] == "hardware-kind"
    assert payload["lanes"]["tooling"]["delta_percent"] == pytest.approx(15.0, abs=0.1)

    # The family costs 4 x 3.0 x 1.2 x 1.8 = 25.92 s raw; a PR that changes
    # the family's file leaves its references out of the factor.
    family = _write_kind_run(
        tmp_path / "eval" / "7102",
        _SLOW_KIND,
        family_slowdown=1.0 + 0.15 * kind_total / 25.92,
    )
    rc, payload, markdown = _judge(family, v3, "--test-file", _FAMILY_FILE)
    capsys.readouterr()
    assert rc == 1
    tooling = payload["lanes"]["tooling"]
    assert tooling["comparison"] == "hardware-kind"
    assert tooling["regressed"] is True
    assert tooling["delta_percent"] == pytest.approx(15.0, abs=0.1)
    # The top lists keep the two-band scaling, and both surfaces say so.
    assert tooling["top_tests_scaling"] == "two-band"
    assert tooling["top_changed_tests"]
    assert (
        "### Heaviest changed tests in `tooling` (two-band scaling; the lane "
        "total used its hardware kind)"
    ) in markdown


def test_schema3_kind_with_fewer_than_five_runs_falls_back(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    """A kind needs five source runs; below that the lane is judged by two-band and says why."""
    not_stored = _write_kind_baseline(tmp_path / "a", slow_runs=4)
    stored_low = _write_kind_baseline(
        tmp_path / "b", slow_runs=4, extra_args=("--min-kind-runs", "3")
    )
    two_band = _write_kind_baseline(tmp_path / "c", slow_runs=4, schema=2)
    capsys.readouterr()
    assert _SLOW_KIND not in guard.load_baseline(not_stored).lanes[
        "tooling"
    ].hardware_kinds
    assert guard.load_baseline(stored_low).lanes["tooling"].hardware_kinds[
        _SLOW_KIND
    ].source_run_count == 4

    run = _write_kind_run(tmp_path / "eval" / "7201", _SLOW_KIND)
    _rc, reference, _ = _judge(run, two_band)
    for path, reason in (
        (not_stored, f"hardware kind '{_SLOW_KIND}' is not in the baseline"),
        (stored_low, f"hardware kind '{_SLOW_KIND}' has 4 baseline runs, fewer than 5"),
    ):
        _rc, payload, markdown = _judge(run, path)
        tooling = payload["lanes"]["tooling"]
        assert tooling["comparison"] == "two-band"
        assert tooling["comparison_reason"] == reason
        assert tooling["delta_percent"] == reference["lanes"]["tooling"]["delta_percent"]
        assert f"two-band fallback ({reason})" in markdown
    # The fast kind, with five runs, is matched by the same baseline.
    fast = _write_kind_run(tmp_path / "eval" / "7202", _FAST_KIND)
    _rc, payload, _ = _judge(fast, not_stored)
    capsys.readouterr()
    assert payload["lanes"]["tooling"]["comparison"] == "hardware-kind"
    assert payload["lanes"]["tooling"]["kind_source_runs"] == 5


def test_schema3_artefact_without_hardware_judges_exactly_as_schema2(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    """With no hardware recorded a schema 3 baseline judges every lane as schema 2 does."""
    v3 = _write_kind_baseline(tmp_path)
    v2 = _write_kind_baseline(tmp_path / "v2", schema=2)
    capsys.readouterr()
    run = _write_kind_run(tmp_path / "eval" / "7301", None)
    rc3, matched, _ = _judge(run, v3)
    rc2, two_band, _ = _judge(run, v2)
    capsys.readouterr()
    assert rc3 == rc2
    for lane in ("tooling", "unit", "native", "physics"):
        # Unit shards never shared a kind, so only unit has no kinds stored.
        assert matched["lanes"][lane].pop("comparison_reason") == (
            "baseline has no hardware kinds for this lane"
            if lane == "unit"
            else "an artefact records no hardware kind"
        )
        assert two_band["lanes"][lane].pop("comparison_reason") == (
            "baseline has no hardware kinds for this lane"
        )
    assert matched["lanes"] == two_band["lanes"]
    assert matched["marker_warnings"] == two_band["marker_warnings"]


def test_schema3_shards_on_different_kinds_fall_back_to_two_band() -> None:
    """A sharded lane has a kind only when every shard ran on it."""
    refs = {f"test/unit/test_u{i:02d}.py::test_u": 2.0 for i in range(20)}
    kind_refs = dict.fromkeys(refs, 2.4)
    lane = guard.LaneBaseline(
        "unit",
        40.0,
        20,
        refs,
        hardware_kinds={
            _SLOW_KIND: guard.KindBaseline(
                _SLOW_KIND, 40.0, kind_refs, tuple(str(i) for i in range(5))
            )
        },
    )
    baseline = guard.DurationBaseline(
        schema_version=3,
        phase="call",
        min_reference_seconds=1.0,
        max_references_per_lane=200,
        generated_from_runs=("1",),
        lanes={"unit": lane},
    )
    nodes = sorted(refs)

    def shard(index: int, kind: str | None) -> guard.ArtefactTests:
        art = _artefact_from_costs(
            f"unit-shard-{index}-of-2.json",
            "unit",
            [(node, 2.4, ("unit",)) for node in nodes[(index - 1) * 10 : index * 10]],
        )
        return guard.ArtefactTests(
            source=art.source,
            lane="unit",
            tests=art.tests,
            shard=(index, 2),
            hardware_kind=kind,
        )

    same = guard.check_durations(
        [shard(1, _SLOW_KIND), shard(2, _SLOW_KIND)], baseline, changed_test_files=[]
    ).lanes["unit"]
    assert same.comparison == "hardware-kind"
    assert same.delta_ratio == pytest.approx(0.2)
    mixed = guard.check_durations(
        [shard(1, _SLOW_KIND), shard(2, _FAST_KIND)], baseline, changed_test_files=[]
    ).lanes["unit"]
    assert mixed.comparison == "two-band"
    assert mixed.comparison_reason == "its artefacts ran on 2 different hardware kinds"
    assert mixed.delta_ratio == pytest.approx(0.0)


def test_schema3_kind_with_fewer_references_than_its_lane_falls_back() -> None:
    """Too few unchanged kind references falls back to two-band, not to unavailable.

    A baseline the writer makes gives each kind every lane reference, so the
    state needs a kind holding fewer references than its lane.
    """
    refs = {f"test/tooling/test_t{i:02d}.py::test_t": 2.0 for i in range(20)}
    kind_refs = dict.fromkeys(sorted(refs)[:4], 2.4)
    lane = guard.LaneBaseline(
        "tooling",
        40.0,
        20,
        refs,
        hardware_kinds={
            _SLOW_KIND: guard.KindBaseline(
                _SLOW_KIND, 48.0, kind_refs, tuple(str(i) for i in range(5))
            )
        },
    )
    baseline = guard.DurationBaseline(
        schema_version=3,
        phase="call",
        min_reference_seconds=1.0,
        max_references_per_lane=200,
        generated_from_runs=tuple(str(i) for i in range(5)),
        lanes={"tooling": lane},
    )
    art = _artefact_from_costs(
        "tooling.json", "tooling", [(node, 2.4, ("tooling",)) for node in sorted(refs)]
    )
    artefact = guard.ArtefactTests(
        source=art.source, lane="tooling", tests=art.tests, hardware_kind=_SLOW_KIND
    )
    result = guard.check_durations([artefact], baseline, changed_test_files=[]).lanes[
        "tooling"
    ]
    assert result.status == "ok"
    assert result.comparison == "two-band"
    assert result.comparison_reason == (
        "too few unchanged kind references in tooling.json (4/5)"
    )
    assert result.delta_ratio == pytest.approx(0.0)


@pytest.mark.parametrize("schema", [2, 3])
def test_write_baseline_rejects_run_directories_sharing_a_name(
    tmp_path: Path, schema: int
) -> None:
    """Runs are recorded by directory name, so two runs with one name are refused."""
    runs = [
        _write_kind_run(tmp_path / f"batch{i}" / "5000", _SLOW_KIND) for i in range(5)
    ]
    with pytest.raises(ValueError, match="two run directories are both named '5000'"):
        guard.build_baseline(runs, schema_version=schema)


def test_schema3_write_baseline_round_trips_and_all_schemas_load(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    """Schema 3 writes per-lane kinds that round-trip; schemas 1 and 2 still load."""
    v3 = _write_kind_baseline(tmp_path, slow_runs=6)
    out = capsys.readouterr().out
    assert "tooling: " in out and "2 hardware kind(s)" in out
    raw = json.loads(v3.read_text(encoding="utf-8"))
    assert raw["schema_version"] == 3
    assert "--baseline-schema 3" in raw["description"]
    kinds = raw["lanes"]["tooling"]["hardware_kinds"]
    assert list(kinds) == [_FAST_KIND, _SLOW_KIND]
    slow = kinds[_SLOW_KIND]
    assert slow["source_run_count"] == 6
    assert slow["generated_from_runs"] == [str(5000 + i) for i in range(6)]
    # 10 x 2.0 x 1.2 + 4 x 3.0 x 1.2 x 1.8 + 20 x 0.2 x 1.2, scaled by 1.0.
    assert slow["total_cpu_seconds"] == pytest.approx(54.72)
    assert set(slow["reference_tests"]) == set(raw["lanes"]["tooling"]["reference_tests"])
    # Every unit run splits its shards over no kind, so unit has none.
    assert raw["lanes"]["unit"]["hardware_kinds"] == {}

    loaded = guard.load_baseline(v3)
    assert loaded.schema_version == 3
    roundtrip = tmp_path / "roundtrip_v3.json"
    guard.write_baseline(loaded, roundtrip)
    assert roundtrip.read_bytes() == v3.read_bytes()

    v2 = _write_kind_baseline(tmp_path / "v2", schema=2)
    capsys.readouterr()
    v2_raw = json.loads(v2.read_text(encoding="utf-8"))
    assert "hardware_kinds" not in v2_raw["lanes"]["tooling"]
    assert guard.load_baseline(v2).lanes["tooling"].hardware_kinds == {}
    # A schema 2 file is read as before even if it carries a kinds block.
    v2_with_kinds = tmp_path / "v2_with_kinds.json"
    v2_raw["lanes"]["tooling"]["hardware_kinds"] = kinds
    v2_with_kinds.write_text(json.dumps(v2_raw), encoding="utf-8")
    assert guard.load_baseline(v2_with_kinds).lanes["tooling"].hardware_kinds == {}
    v1 = guard.load_baseline(_write_v1_baseline(tmp_path / "v1.json"))
    assert v1.schema_version == 1
    assert set(v1.lanes) == {"api", "physics"}


def _write_v1_baseline(path: Path) -> Path:
    guard.write_baseline(_synthetic_baseline(), path)
    return path


def test_schema3_kind_total_follows_the_newest_suite(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    """The kind total is taken over the newest run's tests, at kind-scaled cost.

    The source runs differ in speed.  ``two`` is in only the two slowest
    runs, the newest among them; ``old`` is only in the three older runs, so
    the suite no longer has it.  A fill at raw cost, a total keeping ``old``
    and a median of each run's own total each give a different kind total.
    """
    two = "test/tooling/test_two_runs.py::test_t"
    old = "test/tooling/test_removed.py::test_o"
    plan = [  # (run, day, speed_scale, extra tests at base cost)
        ("5000", 2, 1.0, {old: 3.0}),
        ("5001", 3, 1.0, {old: 3.0}),
        ("5002", 4, 1.0, {old: 3.0}),
        ("5003", 5, 1.5, {two: 2.5}),
        ("4999", 9, 2.0, {two: 2.5}),  # the newest run
    ]
    runs = [
        _write_kind_run(
            tmp_path / "runs" / run, _SLOW_KIND, day=day, speed_scale=scale,
            extra_tests=extra,
        )
        for run, day, scale, extra in plan
    ]
    baseline_path = tmp_path / "baseline.json"
    assert guard.main([
        "--write-baseline", "--baseline-schema", "3", "--baseline",
        str(baseline_path), "--min-kind-runs", "5", *(str(run) for run in runs),
    ]) == 0
    capsys.readouterr()
    kind = guard.load_baseline(baseline_path).lanes["tooling"].hardware_kinds[
        _SLOW_KIND
    ]
    assert two not in kind.reference_tests
    assert old not in kind.reference_tests
    # 54.72 s for the shared suite plus ``two`` at 2.5 x 1.2 s once scaled to
    # the kind.  Filling ``two`` at its raw median (4.5 and 6.0 s) gives
    # 59.97; also keeping ``old`` (3.0 x 1.2 s) gives 61.32; the median of
    # each run's own total gives 58.32.
    assert kind.total_cpu_seconds == pytest.approx(57.72)
    current = _write_kind_run(
        tmp_path / "eval" / "7301", _SLOW_KIND, extra_tests={two: 2.5}
    )
    _rc, payload, _ = _judge(current, baseline_path)
    assert payload["lanes"]["tooling"]["comparison"] == "hardware-kind"
    assert payload["lanes"]["tooling"]["delta_percent"] == pytest.approx(0.0, abs=0.01)


def test_schema3_kind_coverage_floor_uses_the_newest_suite(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    """A kind-matched lane needs 90% of the kind's newest-run tests, not the lane's."""
    runs = [
        _write_kind_run(tmp_path / "runs" / f"{5000 + i}", _SLOW_KIND, day=2 + i)
        for i in range(4)
    ]
    runs.append(
        _write_kind_run(tmp_path / "runs" / "4999", _SLOW_KIND, day=9, new_tests=10)
    )
    baseline_path = tmp_path / "baseline.json"
    assert guard.main([
        "--write-baseline", "--baseline-schema", "3", "--baseline",
        str(baseline_path), "--min-kind-runs", "5", *(str(run) for run in runs),
    ]) == 0
    capsys.readouterr()
    lane = guard.load_baseline(baseline_path).lanes["tooling"]
    assert lane.measured_test_count == 34
    assert lane.hardware_kinds[_SLOW_KIND].measured_test_count == 44
    # 34 tests clear 90% of the lane's 34 but not 90% of the kind's 44.
    short = _write_kind_run(tmp_path / "eval" / "7301", _SLOW_KIND)
    rc, payload, markdown = _judge(short, baseline_path)
    tooling = payload["lanes"]["tooling"]
    assert rc == 1
    assert tooling["status"] == "unavailable"
    assert tooling["reason_code"] == "low_coverage"
    assert tooling["comparison"] == "hardware-kind"
    assert tooling["reason"] == (
        "incomplete lane coverage: 34 measured tests is below 90% of hardware "
        f"kind '{_SLOW_KIND}' baseline (44)"
    )
    assert "incomplete lane coverage" in markdown
    # 40 tests clear 90% of 44 (39.6), so the lane is compared with its kind.
    enough = _write_kind_run(tmp_path / "eval" / "7302", _SLOW_KIND, new_tests=6)
    _rc, payload, _ = _judge(enough, baseline_path)
    assert payload["lanes"]["tooling"]["status"] == "ok"
    assert payload["lanes"]["tooling"]["comparison"] == "hardware-kind"


def test_schema3_newest_run_ties_go_to_the_greater_run_label() -> None:
    """Runs stamped at the same time are ordered by run label."""
    stamp = datetime(2026, 12, 9, tzinfo=UTC)
    older = {"test/a.py::t": 1.0}
    newer = {"test/a.py::t": 1.0, "test/b.py::t": 2.0}
    assert guard._newest_suite_total([newer, older], [stamp, stamp], ["5002", "5001"]) == (
        3.0,
        2,
    )
    assert guard._newest_suite_total([older, newer], [stamp, stamp], ["5002", "5001"]) == (
        1.0,
        1,
    )


def test_schema3_kind_runs_without_generated_at_fail_the_build(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    """Without generated_at the newest run of a kind is unknown, so the build fails."""
    runs = [
        _write_kind_run(tmp_path / "runs" / f"{5000 + i}", _SLOW_KIND)
        for i in range(5)
    ]
    _set_generated_at(runs[2] / "tooling", "not a time")
    rc = guard.main([
        "--write-baseline", "--baseline-schema", "3", "--baseline",
        str(tmp_path / "baseline.json"), *(str(run) for run in runs),
    ])
    assert rc == 2
    captured = capsys.readouterr()
    assert "no artefact with a valid generated_at" in captured.out + captured.err
    assert not (tmp_path / "baseline.json").exists()


@pytest.mark.parametrize(
    ("mutate", "message"),
    [
        (lambda kind: kind.update(source_run_count=7), "source_run_count must equal"),
        (lambda kind: kind.update(total_cpu_seconds=0), "total_cpu_seconds must be"),
        (lambda kind: kind.update(reference_tests={}), "must define reference_tests"),
        (lambda kind: kind.pop("generated_from_runs"), "source_run_count must equal"),
        (
            lambda kind: kind.pop("measured_test_count"),
            "measured_test_count must be a positive integer",
        ),
        (
            lambda kind: kind.update(measured_test_count=0),
            "measured_test_count must be a positive integer",
        ),
        (
            lambda kind: kind.update(measured_test_count=True),
            "measured_test_count must be a positive integer",
        ),
    ],
    ids=[
        "count-mismatch",
        "zero-total",
        "no-references",
        "no-runs",
        "no-test-count",
        "zero-test-count",
        "bool-test-count",
    ],
)
def test_schema3_malformed_hardware_kinds_fail_closed(
    tmp_path: Path,
    capsys: pytest.CaptureFixture[str],
    mutate: Any,
    message: str,
) -> None:
    """A malformed kind entry makes the schema 3 baseline unloadable."""
    v3 = _write_kind_baseline(tmp_path)
    capsys.readouterr()
    raw = json.loads(v3.read_text(encoding="utf-8"))
    mutate(raw["lanes"]["tooling"]["hardware_kinds"][_SLOW_KIND])
    bad = tmp_path / "bad_v3.json"
    bad.write_text(json.dumps(raw), encoding="utf-8")
    with pytest.raises(ValueError, match=message):
        guard.load_baseline(bad)


def _strip_kinds(lanes: dict[str, Any]) -> dict[str, Any]:
    """Return a copy of schema 3 ``lanes`` without their ``hardware_kinds``."""
    return {
        name: {key: value for key, value in lane.items() if key != "hardware_kinds"}
        for name, lane in lanes.items()
    }


def _add_kind_to_tier(raw: dict[str, Any]) -> None:
    """Give the baseline an ``all`` tier whose tooling lane holds a hardware kind."""
    tier_lanes = _strip_kinds(raw["lanes"])
    tier_lanes["tooling"]["hardware_kinds"] = raw["lanes"]["tooling"]["hardware_kinds"]
    raw["tiers"] = {"all": {"generated_from_runs": ["9001"], "lanes": tier_lanes}}


def _list_run_under_two_kinds(raw: dict[str, Any]) -> None:
    """List one of the slow kind's runs under the fast kind of the same lane as well."""
    kinds = raw["lanes"]["tooling"]["hardware_kinds"]
    kinds[_FAST_KIND]["generated_from_runs"][0] = kinds[_SLOW_KIND][
        "generated_from_runs"
    ][0]


@pytest.mark.parametrize(
    ("mutate", "message"),
    [
        pytest.param(
            lambda raw: raw["lanes"]["unit"].pop("hardware_kinds"),
            "lane 'unit' hardware_kinds must be an object",
            id="lane-without-hardware-kinds",
        ),
        pytest.param(
            lambda raw: raw["lanes"]["tooling"].update(hardware_kinds=None),
            "lane 'tooling' hardware_kinds must be an object",
            id="null-hardware-kinds",
        ),
        pytest.param(
            lambda raw: raw["lanes"]["tooling"]["hardware_kinds"][_SLOW_KIND][
                "generated_from_runs"
            ].__setitem__(0, "9999"),
            "lists runs missing from the baseline's generated_from_runs",
            id="kind-run-outside-baseline-runs",
        ),
        pytest.param(
            lambda raw: raw["lanes"]["tooling"]["hardware_kinds"][_SLOW_KIND][
                "reference_tests"
            ].update({"test/tooling/test_other.py::test_o": 1.0}),
            "reference_tests must be reference tests of its lane",
            id="kind-reference-outside-lane",
        ),
        pytest.param(
            _add_kind_to_tier,
            "is a tier lane and cannot hold hardware_kinds",
            id="tier-lane-with-hardware-kinds",
        ),
        pytest.param(
            _list_run_under_two_kinds,
            "under two hardware kinds",
            id="run-under-two-kinds",
        ),
    ],
)
def test_schema3_baseline_structure_fails_closed(
    tmp_path: Path,
    capsys: pytest.CaptureFixture[str],
    mutate: Any,
    message: str,
) -> None:
    """Schema 3 requires hardware_kinds on every lane, consistent with the lane and runs."""
    v3 = _write_kind_baseline(tmp_path)
    capsys.readouterr()
    raw = json.loads(v3.read_text(encoding="utf-8"))
    guard.load_baseline(v3)
    mutate(raw)
    bad = tmp_path / "bad_v3.json"
    bad.write_text(json.dumps(raw), encoding="utf-8")
    with pytest.raises(ValueError, match=re.escape(message)):
        guard.load_baseline(bad)


@pytest.mark.parametrize(
    ("environment", "expected"),
    [
        pytest.param({"hardware": {"cpu_model": "  Example CPU 1 "}}, "Example CPU 1", id="padded"),
        pytest.param({"hardware": {"cpu_model": 7763}}, None, id="number"),
        pytest.param({"hardware": {"cpu_model": None}}, None, id="null"),
        pytest.param({"hardware": {"cpu_model": ["Example CPU 1"]}}, None, id="list"),
        pytest.param({"hardware": {"cpu_model": "   "}}, None, id="blank"),
        pytest.param({"hardware": {"cpu_model": "x" * 201}}, None, id="over-200"),
        pytest.param({"hardware": {"cpu_model": "x" * 200}}, "x" * 200, id="200"),
        pytest.param({"hardware": "Example CPU 1"}, None, id="hardware-not-object"),
        pytest.param({"python": "3.12.16"}, None, id="no-hardware"),
        pytest.param("Example CPU 1", None, id="environment-string"),
        pytest.param(["Example CPU 1"], None, id="environment-list"),
        pytest.param(None, None, id="environment-null"),
    ],
)
def test_hardware_kind_reads_only_a_plausible_cpu_model(
    tmp_path: Path, environment: Any, expected: str | None
) -> None:
    """Odd hardware records give no kind, so the artefact falls back to two-band."""
    path = tmp_path / "tooling" / "tooling-cp312-manylinux-x86_64.json"
    _write_tooling_kind_artefact(path, speed=1.0)
    payload = json.loads(path.read_text(encoding="utf-8"))
    payload["environment"] = environment
    path.write_text(json.dumps(payload), encoding="utf-8")
    (artefact,) = guard.load_artefacts([path], allowed_lanes=("tooling",))
    assert artefact.hardware_kind == expected


def _rename_kind(raw: dict[str, Any], name: str) -> None:
    """Rename the slow kind in the tooling lane of a raw schema 3 baseline."""
    kinds = raw["lanes"]["tooling"]["hardware_kinds"]
    kinds[name] = kinds.pop(_SLOW_KIND)


@pytest.mark.parametrize(
    "name",
    [
        pytest.param("", id="empty"),
        pytest.param("   ", id="blank"),
        pytest.param(f" {_SLOW_KIND}", id="leading-space"),
        pytest.param(f"{_SLOW_KIND} ", id="trailing-space"),
        pytest.param("x" * 201, id="over-200"),
    ],
)
def test_schema3_invalid_kind_name_fails_closed(
    tmp_path: Path, capsys: pytest.CaptureFixture[str], name: str
) -> None:
    """A kind name the loader could never match makes the baseline unloadable."""
    v3 = _write_kind_baseline(tmp_path)
    capsys.readouterr()
    raw = json.loads(v3.read_text(encoding="utf-8"))
    _rename_kind(raw, name)
    bad = tmp_path / "bad_v3.json"
    bad.write_text(json.dumps(raw), encoding="utf-8")
    with pytest.raises(ValueError, match="has an invalid hardware kind name"):
        guard.load_baseline(bad)


def test_schema3_tier_all_stays_two_band(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    """Tier cohorts hold no kinds, so --tier all judges every lane with two-band."""
    nightly = [
        _write_kind_run(tmp_path / "nightly" / f"{9000 + i}", _SLOW_KIND)
        for i in range(3)
    ]
    runs = [
        _write_kind_run(tmp_path / "runs" / f"{5000 + i}", _SLOW_KIND) for i in range(5)
    ]
    v3 = tmp_path / "baseline.json"
    assert guard.main([
        "--write-baseline", "--baseline-schema", "3", "--baseline", str(v3),
        *(str(run) for run in runs),
        "--all-tier-runs", *(str(run) for run in nightly),
    ]) == 0
    capsys.readouterr()
    assert guard.load_baseline(v3).tiers["all"].lanes["tooling"].hardware_kinds == {}
    run = _write_kind_run(tmp_path / "eval" / "7401", _SLOW_KIND)
    _rc, matched, _ = _judge(run, v3)
    assert matched["lanes"]["tooling"]["comparison"] == "hardware-kind"
    _rc, tier_all, _ = _judge(run, v3, "--no-changed-test-files", "--tier", "all")
    tooling = tier_all["lanes"]["tooling"]
    assert tooling["comparison"] == "two-band"
    assert tooling["comparison_reason"] == "baseline has no hardware kinds for this lane"


def test_min_kind_runs_below_one_is_rejected(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    """--min-kind-runs 0 is refused when writing and when checking."""
    runs = [
        _write_kind_run(tmp_path / "runs" / f"{5000 + i}", _SLOW_KIND) for i in range(5)
    ]
    with pytest.raises(ValueError, match="min_kind_runs must be an integer of at least 1"):
        guard.build_baseline(runs, schema_version=3, min_kind_runs=0)
    rc = guard.main([
        "--write-baseline", "--baseline-schema", "3", "--baseline",
        str(tmp_path / "baseline.json"), "--min-kind-runs", "0",
        *(str(run) for run in runs),
    ])
    assert rc == 2
    assert not (tmp_path / "baseline.json").exists()
    v3 = _write_kind_baseline(tmp_path / "ok")
    capsys.readouterr()
    rc = guard.main([str(runs[0]), "--baseline", str(v3), "--no-changed-test-files",
                     "--min-kind-runs", "0"])
    assert rc == 2
    captured = capsys.readouterr()
    assert "min_kind_runs must be at least 1" in captured.out + captured.err


def _api_items(baseline: guard.DurationBaseline, factor: float, extra: dict[str, float]):
    items = [
        (nid, cpu * factor, ("api",))
        for nid, cpu in baseline.lanes["api"].reference_tests.items()
    ]
    items.extend((nid, cpu * factor, ("api",)) for nid, cpu in extra.items())
    return items


_MERGED_SINCE_REFRESH = {
    f"test/core/test_merged_{i:02d}.py::test_m": 1.0 for i in range(20)
}


def test_base_run_cancels_suite_growth_merged_since_the_baseline_refresh() -> None:
    """Tests merged after the refresh are charged to the base run, not to the PR (#2828).

    The base commit's run already holds 20 s of tests merged since the
    baseline was written (+25% against the committed 80 s).  A pull request
    that adds nothing reads +25% against the baseline but 0% against its base,
    whatever the speed of either runner.
    """
    baseline = _api_only_baseline()
    head = _artefact_from_costs(
        "api-cp312-manylinux-x86_64.json",
        "api",
        _api_items(baseline, 1.3, _MERGED_SINCE_REFRESH),
    )
    base = _artefact_from_costs(
        "api-cp312-manylinux-x86_64.json",
        "api",
        _api_items(baseline, 0.8, _MERGED_SINCE_REFRESH),
    )

    without_base = guard.check_durations([head], baseline, changed_test_files=[])
    assert without_base.lanes["api"].regressed
    assert without_base.lanes["api"].delta_ratio == pytest.approx(0.25)

    report = guard.check_durations(
        [head], baseline, changed_test_files=[], base_artefacts=[base]
    )
    lane = report.lanes["api"]
    assert report.ok
    assert lane.comparison == guard.COMPARISON_BASE_RUN
    assert lane.base_estimator == guard.COMPARISON_TWO_BAND
    assert lane.delta_ratio == pytest.approx(0.0)
    assert lane.baseline_total_seconds == pytest.approx(100.0)
    assert lane.base_reading_ratio == pytest.approx(0.25)
    assert lane.head_reading_ratio == pytest.approx(0.25)
    assert lane.base_measured_count == 60
    assert "100.0 s base run" in report.message()
    payload = report.to_dict()["lanes"]["api"]
    assert payload["comparison"] == "base-run"
    assert payload["base_reading_percent"] == pytest.approx(25.0)
    assert "Baseline column" in report.markdown()


def test_base_run_still_charges_the_pull_request_for_its_own_tests() -> None:
    """Tests the PR itself adds count in full against its base run (#2828)."""
    baseline = _api_only_baseline()
    added = {f"test/core/test_added_{i:02d}.py::test_a": 2.0 for i in range(10)}
    head = _artefact_from_costs(
        "api-cp312-manylinux-x86_64.json",
        "api",
        _api_items(baseline, 1.0, {**_MERGED_SINCE_REFRESH, **added}),
    )
    base = _artefact_from_costs(
        "api-cp312-manylinux-x86_64.json",
        "api",
        _api_items(baseline, 1.0, _MERGED_SINCE_REFRESH),
    )

    report = guard.check_durations(
        [head], baseline, changed_test_files=[], base_artefacts=[base]
    )
    lane = report.lanes["api"]
    assert lane.comparison == guard.COMPARISON_BASE_RUN
    assert lane.delta_ratio == pytest.approx(0.20)
    assert lane.regressed
    assert not report.ok


def test_lane_the_base_run_cannot_judge_keeps_the_committed_baseline() -> None:
    """A missing or unusable base lane falls back to the baseline and says why."""
    baseline = _api_only_baseline()
    head = _artefact_from_costs(
        "api-cp312-manylinux-x86_64.json",
        "api",
        _api_items(baseline, 1.0, _MERGED_SINCE_REFRESH),
    )
    plain = guard.check_durations([head], baseline, changed_test_files=[])

    no_base = guard.check_durations(
        [head], baseline, changed_test_files=[], base_artefacts=[]
    )
    lane = no_base.lanes["api"]
    assert lane.comparison == guard.COMPARISON_TWO_BAND
    assert lane.delta_ratio == pytest.approx(plain.lanes["api"].delta_ratio)
    assert lane.regressed
    assert lane.comparison_reason.startswith("base run not used: no api artefacts")

    # The base run measures enough tests (40, the baseline's count) but keeps
    # only 2 of the 5 references needed to scale it.
    refs = list(baseline.lanes["api"].reference_tests.items())
    starved = _artefact_from_costs(
        "api-cp312-manylinux-x86_64.json",
        "api",
        [(nid, cpu, ("api",)) for nid, cpu in refs[:2]]
        + [
            (f"test/core/test_novel_{i:02d}.py::test_n", 1.0, ("api",))
            for i in range(38)
        ],
    )
    assert (
        guard.check_durations([starved], baseline, changed_test_files=[])
        .lanes["api"]
        .reason_code
        == "insufficient_references"
    )
    short = guard.check_durations(
        [head], baseline, changed_test_files=[], base_artefacts=[starved]
    )
    lane = short.lanes["api"]
    assert lane.comparison == guard.COMPARISON_TWO_BAND
    assert lane.comparison_reason.startswith(
        "base run not used: base run lane unavailable "
        "(too few unchanged reference matches"
    )
    assert lane.base_estimator is None
    assert lane.regressed is plain.lanes["api"].regressed is True
    assert lane.delta_ratio == pytest.approx(plain.lanes["api"].delta_ratio)

    # A base run measuring too few tests is a separate failure: low coverage.
    sparse = _artefact_from_costs(
        "api-cp312-manylinux-x86_64.json",
        "api",
        [(nid, cpu, ("api",)) for nid, cpu in refs[:10]],
    )
    thin = guard.check_durations(
        [head], baseline, changed_test_files=[], base_artefacts=[sparse]
    )
    assert thin.lanes["api"].comparison_reason.startswith(
        "base run not used: base run lane unavailable (incomplete lane coverage"
    )
    assert thin.lanes["api"].regressed is True

    # Without base artefacts the report is unchanged from the committed-baseline one.
    assert plain.lanes["api"].comparison == guard.COMPARISON_TWO_BAND
    assert plain.lanes["api"].base_estimator is None
    assert plain.to_dict()["lanes"]["api"]["base_reading_percent"] is None


def test_cli_base_run_judges_schema2_lanes_against_the_base_commit(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    """``--base-run`` turns a stale-baseline failure into a pass for an unchanged PR."""
    baseline_path = _build_schema2_baseline_file(tmp_path)
    merged = ("test/data_model/test_merged.py::test_m", 20.0)
    base_run = tmp_path / "base"
    _write_multi_axis_run(
        base_run,
        factors={"tooling": 1.0, "native": 1.0, "physics": 1.0},
        unit_shard_factors=(1.0, 1.0),
        extra_unit=merged,
    )
    head_run = tmp_path / "head"
    _write_multi_axis_run(
        head_run,
        factors={"tooling": 0.9, "native": 1.3, "physics": 1.1},
        unit_shard_factors=(1.25, 0.85),
        extra_unit=merged,
    )
    capsys.readouterr()

    stale = tmp_path / "stale.json"
    rc = guard.main([
        str(head_run), "--baseline", str(baseline_path),
        "--no-changed-test-files", "--json", str(stale),
    ])
    assert rc == 1
    assert json.loads(stale.read_text(encoding="utf-8"))["lanes"]["unit"]["regressed"]

    judged = tmp_path / "judged.json"
    rc = guard.main([
        str(head_run), "--baseline", str(baseline_path),
        "--no-changed-test-files", "--base-run", str(base_run),
        "--json", str(judged),
    ])
    out = capsys.readouterr().out
    assert rc == 0
    payload = json.loads(judged.read_text(encoding="utf-8"))
    assert payload["ok"] is True
    for lane in ("tooling", "unit", "native", "physics"):
        assert payload["lanes"][lane]["comparison"] == "base-run"
    assert payload["lanes"]["unit"]["delta_percent"] == pytest.approx(0.0, abs=0.01)
    assert payload["lanes"]["unit"]["base_reading_percent"] > 10.0
    assert "base commit's run" in out


def _without_lane(run: Path, lane: str) -> Path:
    """Remove one lane's artefacts from a written run."""
    for path in sorted((run / lane).rglob("*.json")):
        path.unlink()
    return run


def _base_run_judgement(
    tmp_path: Path, head_kind: str | None, base_kind: str | None, *, name: str
) -> tuple[int, dict[str, Any], str, str]:
    """Judge a ``head_kind`` run against a ``base_kind`` base run under schema 3."""
    v3 = _write_kind_baseline(tmp_path)
    head = _write_kind_run(tmp_path / name / "7101", head_kind)
    base = _write_kind_run(tmp_path / name / "7102", base_kind)
    rc, payload, markdown = _judge(
        head, v3, "--no-changed-test-files", "--base-run", str(base)
    )
    return rc, payload, markdown, str(base)


def test_schema3_base_run_on_the_same_kind_uses_the_kind_on_both_sides(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    """Head and base on one qualifying kind: both totals are kind-scaled (#2828)."""
    rc, payload, markdown, _ = _base_run_judgement(
        tmp_path, _SLOW_KIND, _SLOW_KIND, name="same"
    )
    out = capsys.readouterr().out
    tooling = payload["lanes"]["tooling"]
    assert rc == 0
    assert tooling["comparison"] == "base-run"
    assert tooling["base_estimator"] == "hardware-kind"
    assert tooling["hardware_kind"] == _SLOW_KIND
    assert tooling["kind_source_runs"] == 5
    assert tooling["delta_percent"] == pytest.approx(0.0, abs=0.01)
    # Each side reads ~0 against its own kind.
    assert tooling["head_reading_percent"] == pytest.approx(0.0, abs=0.01)
    assert tooling["base_reading_percent"] == pytest.approx(0.0, abs=0.01)
    # The reported factors are the kind scales that judged the lane.
    assert tooling["artefacts"][0]["runner_factor"] == pytest.approx(1.0)
    assert f"base commit's run (hardware kind '{_SLOW_KIND}'" in markdown
    assert "base run" in out


def test_schema3_base_run_on_different_kinds_uses_two_band_on_both_sides(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    """Head and base on different kinds: never compare a kind total with a two-band one.

    A slow-kind head reads ~0% against its kind and the fast-kind base ~0%
    against its own, so a mixed comparison would pass; two-band on both
    sides keeps the slow runner's family lag visible, as the head's own
    two-band reading against the committed baseline does.
    """
    v2 = _write_kind_baseline(tmp_path / "v2", schema=2)
    capsys.readouterr()
    rc, payload, markdown, _ = _base_run_judgement(
        tmp_path, _SLOW_KIND, _FAST_KIND, name="mixed"
    )
    tooling = payload["lanes"]["tooling"]
    assert tooling["comparison"] == "base-run"
    assert tooling["base_estimator"] == "two-band"
    assert tooling["hardware_kind"] is None
    assert tooling["kind_source_runs"] is None
    head_two_band = tooling["head_reading_percent"] / 100.0
    base_two_band = tooling["base_reading_percent"] / 100.0
    assert head_two_band > 0.10
    # JSON percentages carry two decimals.
    assert tooling["delta_percent"] == pytest.approx(
        ((1.0 + head_two_band) / (1.0 + base_two_band) - 1.0) * 100.0, abs=0.02
    )
    assert tooling["regressed"] is True and rc == 1
    # The factors are the two-band ones, as a schema 2 judgement reports them.
    head = tmp_path / "mixed" / "7101"
    _, two_band_payload, _ = _judge(head, v2)
    assert [a["runner_factor"] for a in tooling["artefacts"]] == pytest.approx(
        [a["runner_factor"] for a in two_band_payload["lanes"]["tooling"]["artefacts"]]
    )
    assert "two-band scaling against the committed per-test costs" in markdown
    capsys.readouterr()


@pytest.mark.parametrize(
    ("head_kind", "base_kind"),
    [(_SLOW_KIND, None), (None, _SLOW_KIND)],
    ids=["only-head-qualifies", "only-base-qualifies"],
)
def test_schema3_base_run_with_one_side_on_a_kind_uses_two_band_on_both(
    tmp_path: Path,
    capsys: pytest.CaptureFixture[str],
    head_kind: str | None,
    base_kind: str | None,
) -> None:
    """Only one side qualifies for a kind: both totals use two-band scaling."""
    _, payload, _, _ = _base_run_judgement(
        tmp_path, head_kind, base_kind, name="one"
    )
    capsys.readouterr()
    tooling = payload["lanes"]["tooling"]
    assert tooling["comparison"] == "base-run"
    assert tooling["base_estimator"] == "two-band"
    assert tooling["hardware_kind"] is None and tooling["kind_source_runs"] is None
    head_two_band = tooling["head_reading_percent"] / 100.0
    base_two_band = tooling["base_reading_percent"] / 100.0
    # JSON percentages carry two decimals.
    assert tooling["delta_percent"] == pytest.approx(
        ((1.0 + head_two_band) / (1.0 + base_two_band) - 1.0) * 100.0, abs=0.02
    )


def test_schema3_missing_base_lane_keeps_the_kind_judgement_and_says_why(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    """A qualifying head lane with no base lane keeps its kind judgement, naming the fallback."""
    v3 = _write_kind_baseline(tmp_path)
    head = _write_kind_run(tmp_path / "gone" / "7201", _SLOW_KIND)
    base = _without_lane(
        _write_kind_run(tmp_path / "gone" / "7202", _SLOW_KIND), "tooling"
    )
    capsys.readouterr()
    rc, payload, markdown = _judge(
        head, v3, "--no-changed-test-files", "--base-run", str(base)
    )
    out = capsys.readouterr().out
    tooling = payload["lanes"]["tooling"]
    assert rc == 0
    assert tooling["comparison"] == "hardware-kind"
    assert tooling["base_estimator"] is None
    reason = "base run not used: no tooling artefacts in the base run"
    assert tooling["comparison_reason"] == reason
    assert reason in markdown
    assert reason in out
    # The other lanes still use the base run.
    assert payload["lanes"]["native"]["comparison"] == "base-run"


def _schema2_head(tmp_path: Path, *, regressed: bool) -> tuple[Path, Path]:
    """Write a schema 2 baseline and a complete head run that passes or regresses."""
    baseline_path = _build_schema2_baseline_file(tmp_path)
    head = tmp_path / "head"
    _write_multi_axis_run(
        head,
        factors={"tooling": 1.0, "native": 1.0, "physics": 1.0},
        unit_shard_factors=(1.0, 1.0),
        extra_unit=(
            ("test/data_model/test_merged.py::test_m", 20.0) if regressed else None
        ),
    )
    return baseline_path, head


@pytest.mark.parametrize("regressed", [False, True], ids=["passing", "regressed"])
def test_unsupported_base_run_schema_keeps_every_judgement_inside_stop_commands(
    tmp_path: Path, capsys: pytest.CaptureFixture[str], regressed: bool
) -> None:
    """An unreadable base-run schema leaves every lane on the committed baseline.

    The exit code is the committed-baseline one (0 for a passing head, 1 for
    a regressed head), every lane names why the base run was not used, and
    the notice, which carries artefact data, stays inside stop-commands.
    """
    baseline_path, head = _schema2_head(tmp_path, regressed=regressed)
    plain = tmp_path / "plain.json"
    capsys.readouterr()
    plain_rc = guard.main([
        str(head), "--baseline", str(baseline_path), "--no-changed-test-files",
        "--json", str(plain),
    ])
    assert plain_rc == (1 if regressed else 0)
    bad_base = tmp_path / "base"
    bad_base.mkdir()
    name = (
        "unit[click](https__evil.test)~bad.json"
        if sys.platform == "win32"
        else "unit\n::error title=forged::pwned.json"
    )
    (bad_base / name).write_text(
        json.dumps({"schema_version": 99, "tests": [_record("t.py::t", call=1.0)]}),
        encoding="utf-8",
    )
    judged = tmp_path / "judged.json"
    capsys.readouterr()
    rc = guard.main([
        str(head), "--baseline", str(baseline_path), "--no-changed-test-files",
        "--base-run", str(bad_base), "--annotations", "--json", str(judged),
    ])
    captured = capsys.readouterr()
    assert rc == plain_rc
    payload = json.loads(judged.read_text(encoding="utf-8"))
    before = json.loads(plain.read_text(encoding="utf-8"))
    for lane, entry in payload["lanes"].items():
        assert entry["comparison"] != "base-run"
        assert entry["regressed"] == before["lanes"][lane]["regressed"]
        assert entry["delta_percent"] == before["lanes"][lane]["delta_percent"]
        assert entry["comparison_reason"].startswith(
            "base run not used: unsupported base run metrics"
        )
    lines = captured.out.splitlines()
    assert captured.err == ""
    assert not any(line.lstrip().startswith("::error") for line in lines), lines
    notice = next(i for i, line in enumerate(lines) if "base run not used" in line)
    starts = [i for i, line in enumerate(lines) if line.startswith("::stop-commands::")]
    assert any(start < notice for start in starts), lines
    token = lines[max(i for i in starts if i < notice)].removeprefix("::stop-commands::")
    assert f"::{token}::" in lines[notice + 1 :]


@pytest.mark.parametrize(
    "layout", ["same", "parent", "hardlink", "copy", "renamed-hardlink", "renamed-copy"]
)
def test_base_run_sharing_files_with_the_head_is_not_used(
    tmp_path: Path, capsys: pytest.CaptureFixture[str], layout: str
) -> None:
    """A base run that reaches the head's own files would hide a regression.

    Passing the head directory itself, a parent holding both runs, hard
    links to the head's files or a copy of them, under the same or another
    file name, as the base run must leave the regressed head failing against
    the committed baseline.
    """
    baseline_path, head = _schema2_head(tmp_path, regressed=True)
    if layout == "same":
        base = head
    elif layout != "parent":
        # Real artefacts record when they were written; a copy keeps that.
        for path in sorted(head.rglob("*.json")):
            doc = json.loads(path.read_text(encoding="utf-8"))
            if isinstance(doc, dict) and "tests" in doc:
                doc["generated_at"] = "2026-12-13T21:00:00Z"
                path.write_text(json.dumps(doc), encoding="utf-8")
        base = tmp_path / layout
        for path in sorted(head.rglob("*.json")):
            target = base / path.relative_to(head)
            if layout.startswith("renamed-"):
                target = target.with_name(f"copy-{target.name}")
            target.parent.mkdir(parents=True, exist_ok=True)
            if layout.endswith("hardlink"):
                os.link(path, target)
            else:
                target.write_bytes(path.read_bytes())
    else:
        base = tmp_path / "both"
        base.mkdir()
        head = head.rename(base / "head")
        _write_multi_axis_run(
            base / "base",
            factors={"tooling": 1.0, "native": 1.0, "physics": 1.0},
            unit_shard_factors=(1.0, 1.0),
        )
    judged = tmp_path / "judged.json"
    capsys.readouterr()
    rc = guard.main([
        str(head), "--baseline", str(baseline_path), "--no-changed-test-files",
        "--base-run", str(base), "--json", str(judged),
    ])
    out = capsys.readouterr().out
    assert rc == 1
    unit = json.loads(judged.read_text(encoding="utf-8"))["lanes"]["unit"]
    assert unit["regressed"] is True
    assert unit["comparison"] != "base-run"
    reason = (
        "repeat a head run artefact"
        if layout not in {"same", "parent"}
        else "given as both head and base run input"
    )
    assert reason in unit["comparison_reason"]
    assert "base run not used" in out


def test_base_run_with_two_unsharded_artefacts_for_a_lane_is_not_used(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    """Two runs mixed in the base directory: the lane keeps its committed judgement.

    Deduplication keeps the larger measurement per test, so a mixed base
    could inflate the denominator; one unsharded artefact per lane is the
    only base a run produces.
    """
    baseline_path, head = _schema2_head(tmp_path, regressed=True)
    base = tmp_path / "base"
    for run, factor in (("one", 1.01), ("two", 1.02)):
        _write_multi_axis_run(
            base / run,
            factors={"tooling": factor, "native": factor, "physics": factor},
            unit_shard_factors=(factor, factor),
        )
    judged = tmp_path / "judged.json"
    capsys.readouterr()
    guard.main([
        str(head), "--baseline", str(baseline_path), "--no-changed-test-files",
        "--base-run", str(base), "--json", str(judged),
    ])
    capsys.readouterr()
    native = json.loads(judged.read_text(encoding="utf-8"))["lanes"]["native"]
    assert native["comparison"] != "base-run"
    assert native["comparison_reason"].startswith(
        "base run not used: 2 unsharded native artefacts in the base run"
    )


def test_base_run_skipped_files_are_listed(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    """Unreadable base-run files are named in the output, apart from head skips."""
    baseline_path, head = _schema2_head(tmp_path, regressed=False)
    base = tmp_path / "base"
    _write_multi_axis_run(
        base,
        factors={"tooling": 1.01, "native": 1.01, "physics": 1.01},
        unit_shard_factors=(1.01, 1.01),
    )
    (base / "native" / "native-broken.json").write_text("{not json", encoding="utf-8")
    capsys.readouterr()
    rc = guard.main([
        str(head), "--baseline", str(baseline_path), "--no-changed-test-files",
        "--base-run", str(base),
    ])
    out = capsys.readouterr().out
    assert rc == 0
    assert "[skip] base run " in out and "native-broken.json" in out


def test_write_baseline_refuses_a_base_run(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    """--base-run with --write-baseline is an error, not silently ignored."""
    _, head = _schema2_head(tmp_path, regressed=False)
    out_path = tmp_path / "written.json"
    capsys.readouterr()
    rc = guard.main([
        "--write-baseline", "--baseline", str(out_path), str(head),
        "--base-run", str(head),
    ])
    captured = capsys.readouterr()
    assert rc == 2
    assert not out_path.exists()
    assert "--base-run is used only when checking" in captured.out + captured.err


def test_base_run_with_a_repeated_test_record_is_not_used() -> None:
    """A test measured twice in the base lane rejects that lane (#2828).

    Repeated records would count twice towards the reference minimum and the
    runner factor, so copies of one cheap reference could shrink the factor
    and inflate the base total.  The regressed head keeps failing against
    the committed baseline.
    """
    baseline = _api_only_baseline()
    added = {f"test/core/test_added_{i:02d}.py::test_a": 2.0 for i in range(10)}
    head = _artefact_from_costs(
        "api-cp312-manylinux-x86_64.json",
        "api",
        _api_items(baseline, 1.0, {**_MERGED_SINCE_REFRESH, **added}),
    )
    base_items = _api_items(baseline, 1.0, _MERGED_SINCE_REFRESH)
    base_items.append(("test/core/test_ref_00.py::test_r", 0.5, ("api",)))
    base = _artefact_from_costs("api-cp312-manylinux-x86_64.json", "api", base_items)

    report = guard.check_durations(
        [head], baseline, changed_test_files=[], base_artefacts=[base]
    )
    lane = report.lanes["api"]
    assert lane.comparison != guard.COMPARISON_BASE_RUN
    assert lane.comparison_reason.startswith(
        "base run not used: 1 test(s) measured more than once in the base run"
    )
    assert lane.regressed
    assert not report.ok


def test_api_base_run_that_repeats_head_artefacts_is_not_used() -> None:
    """The head's own artefacts, or copies stamped with the same time, are not a base run."""
    baseline = _api_only_baseline()
    added = {f"test/core/test_added_{i:02d}.py::test_a": 2.0 for i in range(10)}
    head = _artefact_from_costs(
        "api-cp312-manylinux-x86_64.json",
        "api",
        _api_items(baseline, 1.0, {**_MERGED_SINCE_REFRESH, **added}),
    )
    stamped = replace(head, generated_at=datetime(2026, 12, 13, 21, 0, tzinfo=UTC))
    copied = replace(stamped, source="api-cp312-manylinux-x86_64-copy.json")
    for head_run, base_run in (([head], [head]), ([stamped], [copied])):
        report = guard.check_durations(
            head_run, baseline, changed_test_files=[], base_artefacts=base_run
        )
        lane = report.lanes["api"]
        assert lane.comparison != guard.COMPARISON_BASE_RUN
        assert report.base_run_unusable == (
            "1 base run artefact(s) repeat a head run artefact"
        )
        assert lane.regressed
        assert not report.ok


@pytest.mark.parametrize("head_shape", ["incomplete", "physics-core"])
def test_unusable_base_run_is_recorded_for_the_whole_report(
    tmp_path: Path, capsys: pytest.CaptureFixture[str], head_shape: str
) -> None:
    """Lanes that are incomplete or skipped by tier still show why no base run was used.

    The reason is kept at report level, and its untrusted text reaches the
    job summary only inside a code span.
    """
    baseline_path, head = _schema2_head(tmp_path, regressed=False)
    extra: list[str] = []
    if head_shape == "incomplete":
        _without_lane(head, "native")
    else:
        extra = ["--tier", "physics-core"]
    bad_base = tmp_path / "base"
    bad_base.mkdir()
    (bad_base / "unit-cp312-manylinux-x86_64.json").write_text(
        json.dumps({
            "schema_version": "[click](https://evil.test) <b>x</b>",
            "tests": [_record("t.py::t", call=1.0)],
        }),
        encoding="utf-8",
    )
    judged = tmp_path / "judged.json"
    summary = tmp_path / "summary.md"
    capsys.readouterr()
    guard.main([
        str(head), "--baseline", str(baseline_path), "--no-changed-test-files",
        "--base-run", str(bad_base), "--json", str(judged),
        "--markdown", str(summary), *extra,
    ])
    capsys.readouterr()
    payload = json.loads(judged.read_text(encoding="utf-8"))
    assert payload["base_run_unusable"].startswith("unsupported base run metrics")
    statuses = {entry["status"] for entry in payload["lanes"].values()}
    assert statuses & {"missing", "skipped"}
    note = next(
        line
        for line in summary.read_text(encoding="utf-8").splitlines()
        if line.startswith("Base run not used: ")
    )
    code = note.removeprefix("Base run not used: ")
    assert code.startswith("`")
    span, rest = code[1:].split("`", 1)
    assert "click" in span
    assert "click" not in rest and "<" not in rest


def test_base_run_comparison_excludes_changed_references_on_both_sides() -> None:
    """References in changed files set neither runner factor (#2828).

    The pull request makes the tests in 25 of the 40 reference files three
    times slower; the base run measured those files at half its runner's
    speed-up.  Counted in the factors, either side's changed references
    would move its median and change the reading.
    """
    baseline = _api_only_baseline()
    changed = [f"test/core/test_ref_{i:02d}.py" for i in range(25)]
    refs = baseline.lanes["api"].reference_tests

    def items(factor: float, changed_factor: float) -> list[tuple[str, float, tuple[str, ...]]]:
        out = [
            (
                nid,
                cpu * (changed_factor if nid.split("::")[0] in changed else factor),
                ("api",),
            )
            for nid, cpu in refs.items()
        ]
        out.extend((nid, cpu * factor, ("api",)) for nid, cpu in _MERGED_SINCE_REFRESH.items())
        return out

    head = _artefact_from_costs("api-cp312-manylinux-x86_64.json", "api", items(1.0, 3.0))
    base = _artefact_from_costs("api-cp312-manylinux-x86_64.json", "api", items(2.0, 1.0))
    report = guard.check_durations(
        [head], baseline, changed_test_files=changed, base_artefacts=[base]
    )
    lane = report.lanes["api"]
    assert lane.comparison == guard.COMPARISON_BASE_RUN
    # Head at factor 1: 15 x 2 + 25 x 6 + 20 x 1 = 200 s.  Base at factor 2:
    # 15 x 2 + 25 x 1 + 20 x 1 = 75 s.
    assert lane.scaled_total_seconds == pytest.approx(200.0)
    assert lane.baseline_total_seconds == pytest.approx(75.0)
    assert lane.delta_ratio == pytest.approx(200.0 / 75.0 - 1.0)
    assert lane.regressed


def test_passing_base_run_comparison_keeps_an_under_marked_changed_test_failing() -> None:
    """A pull request that drops a slow marker still fails when its lane total holds (#2828)."""
    baseline = _api_only_baseline()
    slow = {"test/core/test_slow_one.py::test_s": 40.0}
    head = _artefact_from_costs(
        "api-cp312-manylinux-x86_64.json",
        "api",
        _api_items(baseline, 1.0, {**_MERGED_SINCE_REFRESH, **slow}),
    )
    base_items = _api_items(baseline, 1.0, _MERGED_SINCE_REFRESH)
    base_items.extend((nid, cpu, ("api", "slow")) for nid, cpu in slow.items())
    base = _artefact_from_costs("api-cp312-manylinux-x86_64.json", "api", base_items)

    report = guard.check_durations(
        [head],
        baseline,
        changed_test_files=["test/core/test_slow_one.py"],
        base_artefacts=[base],
    )
    lane = report.lanes["api"]
    assert lane.comparison == guard.COMPARISON_BASE_RUN
    assert lane.delta_ratio == pytest.approx(0.0)
    assert not lane.regressed
    assert [w.node_id for w in report.marker_warnings] == list(slow)
    assert not report.ok


def test_kinds_whose_display_forms_collide_are_still_different_kinds(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    """Head and base on two kinds that display alike: two-band on both sides.

    ``hardware_kind`` is sanitised for display, which maps both keys here to
    one string; the base-run comparison must match on the validated key.
    """
    kinds = ("Example Fast CPU \u00e9", "Example Fast CPU \u00e8")
    runs = [
        _write_kind_run(tmp_path / "runs" / f"{5000 + 100 * k + i}", kind)
        for k, kind in enumerate(kinds)
        for i in range(5)
    ]
    v3 = tmp_path / "baseline_v3.json"
    assert guard.main([
        "--write-baseline", "--baseline-schema", "3", "--baseline", str(v3),
        *(str(run) for run in runs),
    ]) == 0
    stored = json.loads(v3.read_text(encoding="utf-8"))["lanes"]["tooling"]
    assert set(stored["hardware_kinds"]) == set(kinds)
    head = _write_kind_run(tmp_path / "pair" / "7301", kinds[0])
    base = _write_kind_run(tmp_path / "pair" / "7302", kinds[1])
    capsys.readouterr()
    _, payload, _ = _judge(head, v3, "--no-changed-test-files", "--base-run", str(base))
    capsys.readouterr()
    tooling = payload["lanes"]["tooling"]
    assert tooling["comparison"] == "base-run"
    assert tooling["base_estimator"] == "two-band"


def _selection_case(
    base_extra: dict[str, float], head_extra: dict[str, float] | None = None
):
    """Head and base runs of one suite, the base also measuring ``base_extra``."""
    baseline = _api_only_baseline()
    head = _artefact_from_costs(
        "api-cp312-manylinux-x86_64.json",
        "api",
        _api_items(baseline, 1.0, {**_MERGED_SINCE_REFRESH, **(head_extra or {})}),
    )
    base = _artefact_from_costs(
        "api-cp312-manylinux-x86_64.json",
        "api",
        _api_items(baseline, 1.0, {**_MERGED_SINCE_REFRESH, **base_extra}),
    )
    return baseline, head, base


_ADDED_BY_PR = {f"test/core/test_added_{i:02d}.py::test_a": 2.0 for i in range(10)}


def test_base_run_with_tests_the_pr_did_not_touch_is_not_used() -> None:
    """A base-only test in a file the PR left alone rejects the base run (#2828).

    The base run measured 30 s more than the head in a file both runs
    measured and the PR did not change, so the runs did not select the same
    tests.  Judged against that base, the PR's 20 s of added tests would read
    as a saving; the lane falls back to the committed baseline and fails.
    """
    baseline, head, base = _selection_case(
        {"test/core/test_merged_00.py::test_extra": 30.0}, _ADDED_BY_PR
    )
    report = guard.check_durations(
        [head], baseline, changed_test_files=[], base_artefacts=[base]
    )
    lane = report.lanes["api"]
    assert lane.comparison != guard.COMPARISON_BASE_RUN
    assert lane.comparison_reason.startswith(
        "base run not used: 1 test(s) measured only in the base run, outside "
        "the pull request's changed test files"
    )
    assert lane.regressed
    assert not report.ok


def test_base_run_keeps_tests_the_pr_removed_from_a_changed_file() -> None:
    """A test the PR removed from a file it changed is the PR's own saving (#2828)."""
    baseline, head, base = _selection_case(
        {"test/core/test_merged_00.py::test_extra": 30.0}
    )
    report = guard.check_durations(
        [head],
        baseline,
        changed_test_files=["test/core/test_merged_00.py"],
        base_artefacts=[base],
    )
    lane = report.lanes["api"]
    assert lane.comparison == guard.COMPARISON_BASE_RUN
    assert lane.delta_ratio < 0
    assert report.ok


def test_base_run_keeps_tests_from_a_file_the_pr_deleted() -> None:
    """A file the head run measured nothing from reads as deleted or moved (#2828).

    The changed-file list given to the guard leaves out deletions and pure
    renames, so a deleted file's tests are base-only from a file outside it.
    """
    baseline, head, base = _selection_case({"test/core/test_gone.py::test_g": 30.0})
    report = guard.check_durations(
        [head], baseline, changed_test_files=[], base_artefacts=[base]
    )
    lane = report.lanes["api"]
    assert lane.comparison == guard.COMPARISON_BASE_RUN
    assert lane.delta_ratio < 0


def test_base_run_with_another_node_id_spelling_is_not_used() -> None:
    """``./`` and backslash spellings of a head test are not the same selection (#2828).

    The aliased base record is the only difference and costs 30 s more than
    the head's, so a check that matched spellings loosely would use the base
    run and let the PR's 20 s of added tests pass.
    """
    for alias in (
        "./test/core/test_merged_00.py::test_m",
        "test\\core\\test_merged_00.py::test_m",
    ):
        baseline, head, base = _selection_case({}, _ADDED_BY_PR)
        base = replace(
            base,
            tests=tuple(
                replace(test, node_id=alias, cpu_seconds=31.0, wall_seconds=31.0)
                if test.node_id == "test/core/test_merged_00.py::test_m"
                else test
                for test in base.tests
            ),
        )
        report = guard.check_durations(
            [head], baseline, changed_test_files=[], base_artefacts=[base]
        )
        lane = report.lanes["api"]
        assert lane.comparison != guard.COMPARISON_BASE_RUN, alias
        assert "measured only in the base run" in lane.comparison_reason, alias
        assert not report.ok, alias


def test_base_run_with_two_spellings_of_one_test_is_not_used() -> None:
    """``./x::t`` beside ``x::t`` is one test measured twice (#2828)."""
    baseline, head, base = _selection_case({}, _ADDED_BY_PR)
    alias = replace(
        next(t for t in base.tests if t.node_id == "test/core/test_merged_00.py::test_m"),
        node_id="./test/core/test_merged_00.py::test_m",
    )
    base = replace(base, tests=(*base.tests, alias))
    report = guard.check_durations(
        [head], baseline, changed_test_files=[], base_artefacts=[base]
    )
    assert report.lanes["api"].comparison_reason.startswith(
        "base run not used: 1 test(s) measured more than once in the base run"
    )


def _duration_guard_steps() -> tuple[dict[str, Any], list[dict[str, Any]]]:
    workflow = yaml.safe_load(
        (REPO_ROOT / ".github/workflows/build-publish_to_pypi.yml").read_text(
            encoding="utf-8"
        )
    )
    job = workflow["jobs"]["test_duration_guard"]
    return job, job["steps"]


def test_duration_guard_base_run_step_wiring() -> None:
    """The base commit's merge-queue metrics are fetched fail-soft and reach --base-run via env (#2828)."""
    job, steps = _duration_guard_steps()
    assert job["permissions"]["actions"] == "read"

    base_step = next(s for s in steps if s.get("id") == "base_run")
    assert base_step["name"] == "Download the base commit's merge-queue metrics"
    assert base_step["if"] == "steps.bypass.outputs.bypass != 'true'"
    # Fail-soft: a missing base run must never block the PR.
    assert base_step["continue-on-error"] is True
    # ...nor use up the job's time before the guard runs.
    assert base_step["timeout-minutes"] < job["timeout-minutes"]
    assert base_step["env"] == {
        "GH_TOKEN": "${{ github.token }}",
        "REPO": "${{ github.repository }}",
        "MERGE_SHA": "${{ github.sha }}",
        "WORKFLOW_FILE": "build-publish_to_pypi.yml",
        "BASE_RUN_MAX_DEPTH": "8",
        "BASE_RUN_MAX_AGE_DAYS": "13",
    }
    assert "${{" not in base_step["run"]
    assert (REPO_ROOT / ".github/workflows" / base_step["env"]["WORKFLOW_FILE"]).is_file()

    check_step = next(
        s
        for s in steps
        if s.get("name") == "Check runner-normalised test durations against baseline"
    )
    download_steps = [
        s for s in steps if str(s.get("uses", "")).startswith("actions/download-artifact@")
    ]
    assert (
        max(steps.index(dl) for dl in download_steps)
        < steps.index(base_step)
        < steps.index(check_step)
    )
    assert check_step["env"]["BASE_RUN_FOUND"] == (
        "${{ steps.base_run.outputs.found || 'false' }}"
    )


_STUB_SECOND_PARENT = "f" * 40


# The metrics artefacts of merge-queue run 49156133341 (13 Dec 2026), as
# `gh api repos/UMEP-dev/SUEWS/actions/runs/49156133341/artifacts` lists them.
_MERGE_QUEUE_METRICS_ARTEFACTS = (
    "ci-metrics-native-cp312-manylinux-x86_64-shard-1-of-2",
    "ci-metrics-native-cp312-manylinux-x86_64-shard-2-of-2",
    "ci-metrics-native-cp312-win-AMD64",
    "ci-metrics-os_compat-cp312-win-AMD64",
    "ci-metrics-physics-cp312-manylinux-x86_64",
    "ci-metrics-physics-cp312-manylinux-x86_64-shard-1-of-3",
    "ci-metrics-physics-cp312-manylinux-x86_64-shard-2-of-3",
    "ci-metrics-physics-cp312-manylinux-x86_64-shard-3-of-3",
    "ci-metrics-physics-cp312-win-AMD64",
    "ci-metrics-tooling-cp312-manylinux-x86_64",
    "ci-metrics-unit-cp312-manylinux-x86_64-shard-1-of-2",
    "ci-metrics-unit-cp312-manylinux-x86_64-shard-2-of-2",
    "ci-metrics-workflow-49156133341",
)


def _write_gh_base_run_stub(bin_dir: Path, jq_bin: str) -> None:
    """Stub `gh` that serves representative API JSON and applies the step's own ``--jq``.

    ``STUB_PARENTS`` maps commits to first parents (``child:parent ...``); every
    commit also lists a second parent, so a selector that picked the wrong
    one would walk the wrong history.  ``STUB_RUNS`` maps commits to their
    merge-queue run (``sha:run ...``), listed ahead of an older run that must
    not be used.  ``STUB_RUN_LANES`` names the lanes each run recorded
    (``run:lane,lane ...``; a run not named recorded all four); the run's
    artefact listing names only those lanes, as GitHub's listing does within
    the retention.  Runs named in ``STUB_OLD_RUNS`` were created 20 days ago,
    past the retention; the rest now.  A lane a run did not record,
    or one named in ``STUB_DOWNLOAD_FAIL`` (``run:lane ...``), fails to
    download after leaving a partial file behind, as an interrupted
    extraction would; one named in ``STUB_EMPTY_DOWNLOAD`` downloads with no
    JSON in it.  ``STUB_ARTIFACTS_FAIL=1`` fails the artefact listing.
    Downloads match the step's ``-p`` pattern against the artefact names of
    a real merge-queue run, so a pattern that misses the shards or picks up
    another platform shows.
    """
    gh_stub = bin_dir / "gh"
    gh_stub.write_text(
        "#!/usr/bin/env bash\n"
        "set -euo pipefail\n"
        'printf "%s\\n" "$*" >> "${STUB_GH_LOG}"\n'
        "lookup() {\n"
        '  local key="$1" map="$2" pair\n'
        '  for pair in $map; do [ "${pair%%:*}" = "$key" ] && { printf "%s" "${pair#*:}"; return 0; }; done\n'
        "  return 1\n"
        "}\n"
        "jq_filter() {\n"
        '  [ "${3:-}" = "--jq" ] || { echo "expected --jq" >&2; exit 98; }\n'
        f'  "{jq_bin}" -r "$4"\n'
        "}\n"
        'if [ "$1" = "api" ] && [[ "$2" == repos/${REPO}/commits/* ]]; then\n'
        '  sha="${2##*/}"\n'
        '  [ "${STUB_PARENT_FAIL:-}" = "$sha" ] && { echo "api down" >&2; exit 17; }\n'
        '  parent="$(lookup "$sha" "${STUB_PARENTS:-}" || true)"\n'
        '  printf \'{"sha": "%s", "parents": [{"sha": "%s"}, {"sha": "%s"}]}\' \\\n'
        '    "$sha" "$parent" "' + _STUB_SECOND_PARENT + '" | jq_filter "$@"\n'
        "  exit 0\n"
        "fi\n"
        'if [ "$1" = "api" ] && [[ "$2" == repos/${REPO}/actions/workflows/build-publish_to_pypi.yml/runs\\?event=merge_group\\&head_sha=*\\&status=success\\&per_page=1 ]]; then\n'
        '  [ "${STUB_RUNS_FAIL:-0}" = "1" ] && { echo "api down" >&2; exit 17; }\n'
        '  sha="${2#*head_sha=}"; sha="${sha%%&*}"\n'
        '  if run="$(lookup "$sha" "${STUB_RUNS:-}")"; then\n'
        '    created="$(date -u +%Y-%m-%dT%H:%M:%SZ)"\n'
        '    [[ " ${STUB_OLD_RUNS:-} " == *" ${run} "* ]] && created="$(date -u -d "20 days ago" +%Y-%m-%dT%H:%M:%SZ)"\n'
        '    runs="{\\"id\\": ${run}, \\"created_at\\": \\"${created}\\"}, {\\"id\\": 40000000009, \\"created_at\\": \\"${created}\\"}"\n'
        "  else\n"
        '    runs=""\n'
        "  fi\n"
        '  printf \'{"workflow_runs": [%s]}\' "$runs" | jq_filter "$@"\n'
        "  exit 0\n"
        "fi\n"
        'if [ "$1" = "api" ] && [[ "$2" == repos/${REPO}/actions/runs/*/artifacts\\?per_page=100 ]]; then\n'
        '  [ "${STUB_ARTIFACTS_FAIL:-0}" = "1" ] && { echo "api down" >&2; exit 17; }\n'
        '  run="${2#repos/${REPO}/actions/runs/}"; run="${run%%/*}"\n'
        '  lanes="$(lookup "$run" "${STUB_RUN_LANES:-}" || echo tooling,unit,native,physics)"\n'
        '  items=""\n'
        f'  for name in {" ".join(_MERGE_QUEUE_METRICS_ARTEFACTS)}; do\n'
        '    lane="${name#ci-metrics-}"; lane="${lane%%-*}"\n'
        '    [[ ",${lanes}," == *",${lane},"* ]] || continue\n'
        '    items="${items:+${items}, }{\\"name\\": \\"${name}\\"}"\n'
        "  done\n"
        '  printf \'{"artifacts": [%s]}\' "$items" | jq_filter "$@"\n'
        "  exit 0\n"
        "fi\n"
        'if [ "$1" = "run" ] && [ "$2" = "download" ]; then\n'
        '  run="$3"; pattern="$7"; dest="${9}"; matched=0\n'
        '  lanes="$(lookup "$run" "${STUB_RUN_LANES:-}" || echo tooling,unit,native,physics)"\n'
        f'  for name in {" ".join(_MERGE_QUEUE_METRICS_ARTEFACTS)}; do\n'
        '    [[ "$name" == $pattern ]] || continue\n'
        '    lane="${name#ci-metrics-}"; lane="${lane%%-*}"\n'
        '    mkdir -p "${dest}/${name}"\n'
        '    [[ " ${STUB_EMPTY_DOWNLOAD:-} " == *" ${run}:${lane} "* ]] && { matched=1; continue; }\n'
        '    printf "{}\\n" > "${dest}/${name}/${name#ci-metrics-}.json"\n'
        '    [[ ",${lanes}," == *",${lane},"* ]] || { echo "no artifact" >&2; exit 1; }\n'
        '    [[ " ${STUB_DOWNLOAD_FAIL:-} " == *" ${run}:${lane} "* ]] && { echo "download failed" >&2; exit 1; }\n'
        '    printf "%s\\n" "${run}" > "${dest}/${name}/run"\n'
        "    matched=1\n"
        "  done\n"
        '  [ "$matched" = 1 ] || { echo "no artifact matches ${pattern}" >&2; exit 1; }\n'
        "  exit 0\n"
        "fi\n"
        'echo "unexpected gh args: $*" >&2\n'
        "exit 99\n",
        encoding="utf-8",
    )
    gh_stub.chmod(gh_stub.stat().st_mode | stat.S_IXUSR)


def test_duration_guard_base_run_step_finds_the_base_commit_run(
    tmp_path: Path, workflow_bash_and_jq: tuple[str, str]
) -> None:
    """Each lane comes from the nearest first-parent merge-queue run that recorded it."""
    bash_bin, jq_bin = workflow_bash_and_jq
    # The step reads run dates with GNU `date -d`, as on the Linux runners.
    gnu_date = subprocess.run(
        ["date", "-u", "-d", "@0", "+%s"], capture_output=True, text=True, check=False
    )
    if gnu_date.returncode != 0 or gnu_date.stdout.strip() != "0":
        pytest.skip("Requires GNU date (as on the Linux runners)")
    _, steps = _duration_guard_steps()
    base_step = next(s for s in steps if s.get("id") == "base_run")
    bin_dir = tmp_path / "bin"
    bin_dir.mkdir()
    _write_gh_base_run_stub(bin_dir, jq_bin)
    merge, base, older, oldest = "b" * 40, "a" * 40, "c" * 40, "d" * 40
    chain = f"{merge}:{base} {base}:{older} {older}:{oldest}"

    def _run(case_id: str, **stub: str) -> tuple[int, str, str, str, Path]:
        work = tmp_path / case_id
        work.mkdir()
        gh_out = work / "github_output"
        gh_out.write_text("", encoding="utf-8")
        log = work / "gh.log"
        env = os.environ | {
            "PATH": f"{bin_dir}:{os.environ.get('PATH', '')}",
            "GH_TOKEN": "stub",
            "REPO": "UMEP-dev/SUEWS",
            "MERGE_SHA": merge,
            "WORKFLOW_FILE": "build-publish_to_pypi.yml",
            "BASE_RUN_MAX_DEPTH": base_step["env"]["BASE_RUN_MAX_DEPTH"],
            "BASE_RUN_MAX_AGE_DAYS": base_step["env"]["BASE_RUN_MAX_AGE_DAYS"],
            "GITHUB_OUTPUT": str(gh_out),
            "STUB_GH_LOG": str(log),
            "STUB_PARENTS": chain,
            "STUB_RUNS": f"{base}:48600000001 {older}:48500000002",
        } | stub
        proc = subprocess.run(
            [bash_bin, "-e", "-o", "pipefail", "-c", base_step["run"]],
            cwd=work,
            env=env,
            capture_output=True,
            text=True,
            check=False,
        )
        calls = log.read_text(encoding="utf-8") if log.exists() else ""
        return proc.returncode, gh_out.read_text(encoding="utf-8"), calls, proc.stdout, work

    def _lane_runs(work: Path) -> dict[str, str]:
        root = work / "base-metrics"
        if not root.exists():
            return {}
        runs: dict[str, str] = {}
        for lane in root.iterdir():
            found = {
                (art / "run").read_text(encoding="utf-8").strip()
                for art in lane.iterdir()
            }
            assert len(found) == 1, (lane.name, found)
            runs[lane.name] = found.pop()
        return runs

    all_lanes = ("tooling", "unit", "native", "physics")

    # The base commit's run recorded every lane: all four come from it.
    rc, out, calls, _, work = _run("found")
    assert (rc, out) == (0, "found=true\n")
    assert _lane_runs(work) == dict.fromkeys(all_lanes, "48600000001")
    # Every Linux cp312 artefact of a lane, shards and the unsuffixed physics
    # bundle included, and none from another platform.
    downloaded = sorted(
        art.name for lane in (work / "base-metrics").iterdir() for art in lane.iterdir()
    )
    assert downloaded == sorted(
        name
        for name in _MERGE_QUEUE_METRICS_ARTEFACTS
        if "-cp312-manylinux-x86_64" in name
    )
    # The first parent is followed, never the second (the PR head).
    assert _STUB_SECOND_PARENT not in calls
    # The newest listed run is used, and the search stops once every lane is found.
    assert "40000000009" not in calls
    assert f"head_sha={older}" not in calls
    assert not (work / "base-metrics-staging").exists()

    # The base commit ran no tests (a rules-only change) and its parent ran
    # only some lanes: each lane comes from the nearest run that recorded it.
    rc, out, _, stdout, work = _run(
        "walk_back",
        STUB_RUNS=f"{base}:48600000001 {older}:48500000002 {oldest}:48400000003",
        STUB_RUN_LANES="48600000001:none 48500000002:unit,native",
    )
    assert (rc, out) == (0, "found=true\n")
    assert _lane_runs(work) == {
        "unit": "48500000002",
        "native": "48500000002",
        "tooling": "48400000003",
        "physics": "48400000003",
    }
    assert f"Base unit metrics: commit {older}" in stdout
    assert not (work / "base-metrics-staging").exists()

    # A commit with no merge-queue run (a direct push, a stacked pull
    # request's parent branch) says nothing about which lanes it changed:
    # the search stops there rather than borrowing an older run.
    rc, out, calls, stdout, work = _run(
        "no_run_on_base", STUB_RUNS=f"{older}:48500000002"
    )
    assert (rc, out) == (0, "")
    assert not (work / "base-metrics").exists()
    assert f"No successful merge-queue run for {base}; stopping the search." in stdout
    assert f"head_sha={older}" not in calls

    # GitHub drops expired artefacts from a run's listing, so an older run's
    # listing cannot tell a skipped lane from an expired one: the search stops
    # at a run past the retention, keeping what nearer runs supplied.
    rc, out, calls, stdout, work = _run(
        "old_run",
        STUB_RUNS=f"{base}:48600000001 {older}:48500000002 {oldest}:48400000003",
        STUB_RUN_LANES="48600000001:unit,native 48500000002:none",
        STUB_OLD_RUNS="48500000002",
    )
    assert (rc, out) == (0, "found=true\n")
    assert _lane_runs(work) == dict.fromkeys(("unit", "native"), "48600000001")
    assert "Merge-queue run 48500000002 of " in stdout
    assert "artefacts may have expired; stopping the search" in stdout
    assert "actions/runs/48500000002/artifacts" not in calls
    assert f"head_sha={oldest}" not in calls
    rc, out, _, _, work = _run("old_base_run", STUB_OLD_RUNS="48600000001")
    assert (rc, out) == (0, "")
    assert not (work / "base-metrics").exists()

    # A lane the run recorded but that fails to download, or downloads no
    # JSON, keeps the committed baseline instead of coming from an older run.
    rc, out, calls, stdout, work = _run(
        "download_fails",
        STUB_DOWNLOAD_FAIL="48600000001:unit",
        STUB_EMPTY_DOWNLOAD="48600000001:tooling",
    )
    assert (rc, out) == (0, "found=true\n")
    assert _lane_runs(work) == dict.fromkeys(("native", "physics"), "48600000001")
    assert "run 48600000001 recorded unit but its metrics could not be downloaded" in stdout
    assert "run 48600000001 recorded tooling but its metrics could not be downloaded" in stdout
    assert f"head_sha={older}" not in calls
    assert not (work / "base-metrics-staging").exists()

    # The artefact listing failing ends the search cleanly with a notice.
    rc, out, _, stdout, work = _run("artifacts_api_error", STUB_ARTIFACTS_FAIL="1")
    assert (rc, out) == (0, "")
    assert "Could not list the artefacts of merge-queue run 48600000001" in stdout
    assert not (work / "base-metrics").exists()

    # A lane no run within reach recorded keeps the committed baseline.
    rc, out, _, stdout, work = _run(
        "partial", STUB_RUN_LANES="48600000001:unit 48500000002:native"
    )
    assert (rc, out) == (0, "found=true\n")
    assert sorted(_lane_runs(work)) == ["native", "unit"]
    assert "No tooling metrics found within 3 base commit(s)" in stdout
    assert "No physics metrics found" in stdout

    # The walk stops at BASE_RUN_MAX_DEPTH commits.
    rc, out, calls, stdout, _ = _run(
        "depth", STUB_RUN_LANES="48600000001:none", BASE_RUN_MAX_DEPTH="1"
    )
    assert (rc, out) == (0, "")
    assert f"head_sha={older}" not in calls
    assert "No merge-queue lane metrics found within 1 base commit(s)" in stdout

    # No run within reach recorded any lane: no found, nothing left behind.
    rc, out, _, stdout, work = _run(
        "expired", STUB_RUN_LANES="48600000001:none 48500000002:none"
    )
    assert (rc, out) == (0, "")
    assert not (work / "base-metrics").exists()
    assert "judging against the committed baseline" in stdout

    # A parent that is not a full commit SHA is never put into a query.
    rc, out, calls, _, _ = _run("bad_parent", STUB_PARENTS=f"{merge}:master;echo")
    assert (rc, out) == (0, "")
    assert "actions/workflows" not in calls

    # Either API lookup failing ends the step cleanly with a notice; found stays unset.
    rc, out, _, stdout, _ = _run("parent_api_error", STUB_PARENT_FAIL=merge)
    assert (rc, out) == (0, "")
    assert "Could not look up the parents of" in stdout
    rc, out, calls, stdout, _ = _run("runs_api_error", STUB_RUNS_FAIL="1")
    assert (rc, out) == (0, "")
    assert "Could not look up the merge-queue run of" in stdout
    assert "run download" not in calls


_GUARD_STAND_IN = """\
import argparse, json, sys
# The real guard once said "--base-run" only in a comment like this one.
parser = argparse.ArgumentParser()
parser.add_argument("paths", nargs="*")
for flag in ("--baseline", "--tier", "--json", "--markdown", "--test-file"):
    parser.add_argument(flag)
for flag in ("--no-changed-test-files", "--annotations"):
    parser.add_argument(flag, action="store_true")
{option}
args = parser.parse_args()
json.dump(sys.argv[1:], open({argv_file!r}, "w", encoding="utf-8"))
"""


@pytest.mark.parametrize(
    ("found", "option", "expect_base_run"),
    [
        ("true", 'parser.add_argument("--base-run", action="append")', True),
        ("true", "parser.add_argument('--base-run', action='append')", True),
        ("true", "", False),
        ("true", 'parser.add_argument("--base-run-extra")', False),
        (
            "true",
            'parser.add_argument("--other", help="unlike --base-run, this does nothing")',
            False,
        ),
        ("false", 'parser.add_argument("--base-run", action="append")', False),
        ("true", 'parser.add_argument("-b", "--base-run", action="append")', True),
    ],
    ids=[
        "accepts",
        "accepts-single-quoted",
        "comment-only",
        "other-option",
        "description-only",
        "not-found",
        "accepts-short-alias",
    ],
)
def test_duration_guard_check_step_passes_base_run_only_when_usable(
    tmp_path: Path,
    workflow_bash_and_jq: tuple[str, str],
    found: str,
    option: str,
    expect_base_run: bool,
) -> None:
    """--base-run is passed only with downloaded metrics and a base script whose parser takes it.

    The stand-in scripts use a real argument parser, so one that does not
    accept the option would fail the step if it were passed.
    """
    bash_bin, _ = workflow_bash_and_jq
    _, steps = _duration_guard_steps()
    check_step = next(
        s
        for s in steps
        if s.get("name") == "Check runner-normalised test durations against baseline"
    )
    lint = tmp_path / "scripts" / "lint"
    lint.mkdir(parents=True)
    argv_file = tmp_path / "argv.json"
    (lint / "check_test_duration.py").write_text(
        _GUARD_STAND_IN.format(option=option, argv_file=str(argv_file)),
        encoding="utf-8",
    )
    (lint / "test_duration_baseline.json").write_text("{}", encoding="utf-8")
    bin_dir = tmp_path / "bin"
    bin_dir.mkdir()
    (bin_dir / "python").symlink_to(sys.executable)
    env = os.environ | {
        "PATH": f"{bin_dir}:{os.environ.get('PATH', '')}",
        "TESTS_FILES": "[]",
        "TEST_TIER": "physics-core",
        "BASE_RUN_FOUND": found,
        "GITHUB_STEP_SUMMARY": str(tmp_path / "summary.md"),
    }
    proc = subprocess.run(
        [bash_bin, "-e", "-o", "pipefail", "-c", check_step["run"]],
        cwd=tmp_path,
        env=env,
        capture_output=True,
        text=True,
        check=False,
    )
    assert proc.returncode == 0, proc.stderr
    argv = json.loads(argv_file.read_text(encoding="utf-8"))
    assert ("--base-run" in argv) is expect_base_run
    if expect_base_run:
        assert argv[argv.index("--base-run") + 1] == "base-metrics"


@pytest.mark.parametrize(
    ("help_line", "matches"),
    [
        ("  --base-run PATH       Lane metrics of the base commit's run.", True),
        ("  --base-run=PATH", True),
        ("  -b, --base-run PATH   Python 3.13 layout of a short alias.", True),
        ("  -b PATH, --base-run PATH", True),
        ("  --base-run-extra PATH", False),
        ("  --tier TIER           Compare with --base-run output.", False),
        ("                        [--base-run PATH]", False),
    ],
    ids=["plain", "equals", "alias-3.13", "alias-3.12", "longer", "help-text", "usage"],
)
def test_duration_guard_probe_reads_argparse_option_lines(
    help_line: str, matches: bool, workflow_bash_and_jq: tuple[str, str]
) -> None:
    """The probe's pattern matches option lines of every argparse layout CI may use.

    Python 3.12 prints a short alias as ``-b PATH, --base-run PATH`` and 3.13
    as ``-b, --base-run PATH``; the stand-in scripts only show the layout of
    the interpreter running the tests, so the pattern is checked directly.
    """
    bash_bin, _ = workflow_bash_and_jq
    _, steps = _duration_guard_steps()
    run = next(
        s for s in steps
        if s.get("name") == "Check runner-normalised test durations against baseline"
    )["run"]
    pattern = re.search(r"grep -qE -- '([^']+)' <<<\"\$guard_help\"", run)
    assert pattern, "probe grep not found in the check step"
    proc = subprocess.run(
        [bash_bin, "-c", 'grep -qE -- "$1" <<<"$2"', "probe", pattern.group(1), help_line],
        check=False,
    )
    assert (proc.returncode == 0) is matches


def test_duration_guard_check_step_fails_when_the_base_script_cannot_print_help(
    tmp_path: Path, workflow_bash_and_jq: tuple[str, str]
) -> None:
    """A probe that fails is a broken script, not an old one: the step fails."""
    bash_bin, _ = workflow_bash_and_jq
    _, steps = _duration_guard_steps()
    check_step = next(
        s
        for s in steps
        if s.get("name") == "Check runner-normalised test durations against baseline"
    )
    lint = tmp_path / "scripts" / "lint"
    lint.mkdir(parents=True)
    argv_file = tmp_path / "argv.json"
    (lint / "check_test_duration.py").write_text(
        "import sys\n"
        "if '--help' in sys.argv:\n"
        "    sys.exit('ImportError: broken')\n"
        + _GUARD_STAND_IN.format(
            option='parser.add_argument("--base-run", action="append")',
            argv_file=str(argv_file),
        ),
        encoding="utf-8",
    )
    (lint / "test_duration_baseline.json").write_text("{}", encoding="utf-8")
    bin_dir = tmp_path / "bin"
    bin_dir.mkdir()
    (bin_dir / "python").symlink_to(sys.executable)
    env = os.environ | {
        "PATH": f"{bin_dir}:{os.environ.get('PATH', '')}",
        "TESTS_FILES": "[]",
        "TEST_TIER": "physics-core",
        "BASE_RUN_FOUND": "true",
        "GITHUB_STEP_SUMMARY": str(tmp_path / "summary.md"),
    }
    proc = subprocess.run(
        [bash_bin, "-e", "-o", "pipefail", "-c", check_step["run"]],
        cwd=tmp_path,
        env=env,
        capture_output=True,
        text=True,
        check=False,
    )
    assert proc.returncode == 1
    assert "failed to print its options" in proc.stdout
    assert "ImportError: broken" in proc.stdout
    assert not argv_file.exists()


_SUMMARY_HARNESS = r"""
const fs = require('fs');
const { durationGuardSection } = require(process.argv[1]);
const sections = {};
for (const [name, file] of Object.entries(JSON.parse(process.argv[2]))) {
  sections[name] = durationGuardSection(JSON.parse(fs.readFileSync(file, 'utf8')));
}
process.stdout.write(JSON.stringify(sections));
"""


def _guard_reports_against_base_runs(tmp_path: Path) -> dict[str, str]:
    """Write guard --json reports for a head run judged against three base runs.

    ``all``: every lane against the base run; ``mixed``: the base run lacks
    tooling, which falls back to the baseline; ``regressed``: the head adds
    a 20 s unit test the base run did not measure.
    """
    baseline_path = _build_schema2_baseline_file(tmp_path)
    merged = ("test/data_model/test_merged.py::test_m", 20.0)

    def run(name: str, extra_unit: tuple[str, float] | None) -> Path:
        _write_multi_axis_run(
            tmp_path / name,
            factors={"tooling": 1.0, "native": 1.0, "physics": 1.0},
            unit_shard_factors=(1.0, 1.0),
            extra_unit=extra_unit,
        )
        return tmp_path / name

    head = run("head", merged)
    reports = {}
    for name, base_dir, expected_rc in (
        ("all", run("base", merged), 0),
        ("mixed", _without_lane(run("base-partial", merged), "tooling"), 0),
        ("regressed", run("base-lean", None), 1),
    ):
        out = tmp_path / f"{name}.json"
        rc = guard.main([
            str(head), "--baseline", str(baseline_path), "--no-changed-test-files",
            "--base-run", str(base_dir), "--json", str(out),
        ])
        assert rc == expected_rc, name
        reports[name] = str(out)
    return reports


def test_pr_comment_names_the_base_run_the_guard_judged_against(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    """The guard's real --json output renders in the PR comment as a base-run comparison (#2828).

    The PR comment (``.github/scripts/post-ci-summary.js``) reads each
    lane's ``comparison`` field to say what the lane was judged against.
    Feeding it reports written by the guard itself, rather than hand-built
    objects, keeps the two sides of that field in step.
    """
    node = shutil.which("node")
    if node is None:
        pytest.skip("Node.js is not installed; required to render the PR comment")
    reports = _guard_reports_against_base_runs(tmp_path)
    capsys.readouterr()

    payload = json.loads(Path(reports["mixed"]).read_text(encoding="utf-8"))
    assert payload["lanes"]["tooling"]["comparison"] != "base-run"
    assert payload["lanes"]["unit"]["comparison"] == "base-run"

    rendered = subprocess.run(
        [
            node, "-e", _SUMMARY_HARNESS,
            str(REPO_ROOT / ".github/scripts/post-ci-summary.js"),
            json.dumps(reports),
        ],
        capture_output=True, text=True, check=True, timeout=60,
    )
    sections = json.loads(rendered.stdout)

    assert "within +10% of the base commit's run" in sections["all"]
    assert " vs base" not in sections["all"]

    assert "within +10% of each lane's reference" in sections["mixed"]
    assert re.search(r"tooling [+-]\d+\.\d+% vs baseline", sections["mixed"])
    assert re.search(r"unit [+-]\d+\.\d+% vs base run", sections["mixed"])

    assert "blocks merge" in sections["regressed"]
    assert re.search(
        r"\*\*unit\*\* lane: \+\d+\.\d+% .* s base run, threshold",
        sections["regressed"],
    )
