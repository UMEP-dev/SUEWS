#!/usr/bin/env python3
"""Blocking PR guard (Gate G6) for Python test-lane durations and cost markers.

GitHub-hosted Linux runners are bimodal (roughly 1.57x on the API lane and up
to ~1.95x on the physics lane for the same commit), so raw lane totals cannot
detect a +10% slowdown without flooding pull requests with false positives.

This script scales each metrics artefact independently relative to unchanged
reference tests in a committed baseline
(``scripts/lint/test_duration_baseline.json``).  Three baseline schemas are
supported: schema 1 (legacy ``api`` and ``physics`` lanes), schema 2
(multi-axis ``tooling``, ``unit``, ``native``, and ``physics`` lanes/cohorts)
and schema 3 (schema 2 plus per-lane hardware kinds, below).
Scaling per artefact cancels bimodal runner speed differences across both
unsharded and sharded lanes (2-way or 4-way SHA-256 sharding via
``scripts/suews/pytest_shard.py``) and reports cost relative to that reference
cohort.  Because heavy tests slow down more than light ones on a slower
runner, each test is scaled by the median ratio of the reference tests in its
own band (``HEAVY_REFERENCE_SECONDS``, ``band_factors``, ``_test_factor``).
A slowdown shared by a band's reference tests is absorbed into that band's
factor.  A reference test's band comes from its baseline cost, and every test
at or above ``PINNED_REFERENCE_SECONDS`` when the baseline is built is stored as
a reference, so its band is fixed by the baseline; any other test (new since
then, or cheaper than that margin at the time) is placed by its measured cost.
An artefact with too few heavy references scales its heavy tests by its
overall median and loses that correction (see ``band_factors``).
After scaling, shards of the same lane are
aggregated so each test is judged once, whichever shard ran it.

Hosted runners of one label also differ in which kinds of test they slow
down, not only by how much (#2675): on one processor model a family of tests
runs a quarter to a half slower than the references while the rest keep pace,
which no cost band absorbs.  A schema 3 baseline therefore also stores, per
lane and per hardware kind (the ``environment.hardware.cpu_model`` each
metrics artefact records), the reference costs and the lane total measured on
that kind, with the source runs they came from (``KindBaseline``).  A lane
whose artefacts all report one kind with at least ``DEFAULT_MIN_KIND_RUNS``
source runs is compared with its own kind: each artefact is scaled by one
median ratio of its unchanged references to the kind's reference costs, and
the summed total is judged against the kind's lane total.  Because that
total covers the suite of the kind's newest source run, the coverage floor
(``DEFAULT_MIN_COVERAGE_RATIO``) is then applied to that run's test count
(the kind's ``measured_test_count``) rather than to the lane's.  Any other lane
(no hardware recorded, shards on different kinds, a kind missing from the
baseline or with fewer source runs) falls back to the two-band estimator
above, unchanged.  So does a lane with too few unchanged kind references, a
state only a baseline whose kind holds fewer references than its lane can
reach: a baseline this script writes gives every kind the lane's references,
so there the two-band estimator runs short of unchanged references first and
the lane cannot be compared at all.  Per-test cost-marker checks always use
the two-band scaling, and the summary names the comparison each lane used.

The committed baseline lags ``master`` as tests are added, so judging a
pull request's lane total against it charges the pull request for every test
merged since the last refresh (#2828).  Given ``--base-run`` (the metrics of
the merge-queue run of the commit the pull request is tested on), each lane
the baseline can judge is judged instead by the ratio of its scaled total to
the base run's, both scaled with the same committed references and the same
estimator (``_compare_with_base_run``); the baseline then only supplies the
reference costs.  A lane the base run cannot judge keeps the
committed-baseline judgement and the report says why.

Two conditions fail the check (exit 1), as does a lane that cannot be
compared; on pull requests CI wires the job into ``pr-gate``, so either blocks
the merge (Gate G6, #2538):

1. Any new or changed test whose cohort-normalised ``call``-phase CPU seconds
   exceed the repository's cost-marker threshold without the matching marker
   (reusing ``MEDIUM_CPU_SECONDS``, ``SLOW_CPU_SECONDS``, and ``BAND`` from
   ``scripts/lint/check_cost_markers.py``; see ``.claude/rules/tests/patterns.md``).
2. Any lane whose cohort-normalised ``call``-phase CPU total exceeds the
   base run's (or, without one, the committed baseline's) by more than
   ``--max-regression`` (default 10%).

Regenerating the baseline
-------------------------
Regenerate ``scripts/lint/test_duration_baseline.json`` after deliberate suite
growth (e.g. a new test module) or after hotspot speed-ups land on ``master``
so the reference stays close to current ``master`` behaviour.  Download the
four Linux cp312 lane artefacts (using wildcards so sharded artefacts are
placed in separate subdirectories) from the 30 to 40 most recent green
``merge_group`` runs (for the PR/merge-queue cohort and its hardware kinds)
and from recent green scheduled nightly runs (for the stratified
``all``-tier cohort), then pass them to
``--write-baseline --baseline-schema 3``::

    for id in <merge_queue_run_id_1> <merge_queue_run_id_2> ...; do
      for lane in tooling unit native physics; do
        mkdir -p ".context/runs/merge_group/$id/$lane"
      done
      gh run download "$id" -p "ci-metrics-tooling-cp312-manylinux-x86_64*" -D ".context/runs/merge_group/$id/tooling"
      gh run download "$id" -p "ci-metrics-unit-cp312-manylinux-x86_64*" -D ".context/runs/merge_group/$id/unit"
      gh run download "$id" -p "ci-metrics-native-cp312-manylinux-x86_64*" -D ".context/runs/merge_group/$id/native"
      gh run download "$id" -p "ci-metrics-physics-cp312-manylinux-x86_64*" -D ".context/runs/merge_group/$id/physics"
    done
    python scripts/lint/check_test_duration.py --write-baseline --baseline-schema 3 \
      .context/runs/merge_group/* --all-tier-runs .context/runs/nightly/*

Hardware kinds come only from runs whose artefacts record
``environment.hardware``; older runs still count towards the two-band lane
totals.  A kind is stored when at least ``--min-kind-runs`` (default
``DEFAULT_MIN_KIND_RUNS``) source runs ran every artefact of the lane on it.

Usage::

    python scripts/lint/check_test_duration.py ci-metrics/ [--tier TIER] [--markdown SUMMARY] [--json out.json]
    python scripts/lint/check_test_duration.py ci-metrics/ --tier physics-core --test-file test/unit/test_x.py --annotations
    python scripts/lint/check_test_duration.py --write-baseline --baseline-schema 3 run_dir_1 run_dir_2 ... [--all-tier-runs nightly/*]
"""

from __future__ import annotations

import argparse
from collections import Counter
from collections.abc import Iterable, Mapping, Sequence
from dataclasses import dataclass, field, replace
from datetime import datetime
import hashlib
import json
import math
from pathlib import Path
import re
import secrets
import statistics
import sys
from typing import Any

try:
    from scripts.lint import check_cost_markers as cost_markers
except ImportError:
    _LINT_DIR = Path(__file__).resolve().parent
    if str(_LINT_DIR) not in sys.path:
        sys.path.insert(0, str(_LINT_DIR))
    import check_cost_markers as cost_markers  # type: ignore[no-redef]

BASELINE_SCHEMA_VERSION = 1
MULTI_AXIS_BASELINE_SCHEMA_VERSION = 2
HARDWARE_KIND_BASELINE_SCHEMA_VERSION = 3
SUPPORTED_BASELINE_SCHEMA_VERSIONS = (
    BASELINE_SCHEMA_VERSION,
    MULTI_AXIS_BASELINE_SCHEMA_VERSION,
    HARDWARE_KIND_BASELINE_SCHEMA_VERSION,
)
# Schemas with the multi-axis lanes, stratified tiers and the physics-core tier.
MULTI_AXIS_SCHEMA_VERSIONS = frozenset({
    MULTI_AXIS_BASELINE_SCHEMA_VERSION,
    HARDWARE_KIND_BASELINE_SCHEMA_VERSION,
})
DEFAULT_BASELINE_PATH = Path("scripts") / "lint" / "test_duration_baseline.json"
LEGACY_LANES = ("api", "physics")
MULTI_AXIS_LANES = ("tooling", "unit", "native", "physics")
LANES = LEGACY_LANES
ALL_LANES = ("api", "tooling", "unit", "native", "physics")
SCHEMA_REQUIRED_LANES: dict[int, tuple[str, ...]] = {
    BASELINE_SCHEMA_VERSION: LEGACY_LANES,
    MULTI_AXIS_BASELINE_SCHEMA_VERSION: MULTI_AXIS_LANES,
    HARDWARE_KIND_BASELINE_SCHEMA_VERSION: MULTI_AXIS_LANES,
}
SUPPORTED_TIERS = ("physics-full", "standard", "physics-core", "all")
STRATIFIED_TIER_KEYS = ("all",)
_PHYSICS_CORE_SKIPPED_LANES = frozenset({"physics"})
_CI_METRICS_PREFIXES = ("ci-metrics-", "ci_metrics_")
_API_SHIM_AXES = frozenset({"tooling", "unit", "native"})
DEFAULT_MAX_REGRESSION = 0.10
DEFAULT_MIN_REFERENCE_SECONDS = 1.0
DEFAULT_MAX_REFERENCES_PER_LANE = 200
DEFAULT_MIN_REFERENCE_MATCHES = 5
DEFAULT_MIN_COVERAGE_RATIO = 0.90
# Fewest baseline source runs a hardware kind needs before a lane is compared
# with it rather than with the two-band estimator [decision: software
# maintainer, 2026-12-09].
DEFAULT_MIN_KIND_RUNS = 5
# Longest hardware kind kept; pytest_ci_metrics.py caps the text at 120.
MAX_HARDWARE_KIND_LENGTH = 200
COMPARISON_KIND = "hardware-kind"
COMPARISON_TWO_BAND = "two-band"
COMPARISON_BASE_RUN = "base-run"
HEAVY_REFERENCE_SECONDS = 5.0
# Every test at or above this median baseline cost is a reference, on top of
# the ``max_references_per_lane`` sample, so its band is read from the baseline
# rather than from one run's measurement (#2598). The margin below
# ``HEAVY_REFERENCE_SECONDS`` keeps a light test measured a little slow from
# crossing the band edge; one cheaper than this at baseline must run 25%
# slower than its band to be placed as heavy.
PINNED_REFERENCE_SECONDS = 4.0
MAX_SHARD_TOTAL = 64
MAX_REPORTED_MISSING_SHARDS = 10
MAX_MEASURED_TEST_COUNT = 1_000_000_000
_INVALID_SHARD = (-1, -1)
_MAX_DISPLAY_FILENAME = 120
UNDERMARKED_KINDS = frozenset({"unmarked-over-medium", "medium-over-slow"})
INCOMPLETE_LANE_STATUSES = frozenset({"missing", "unavailable"})
TOP_CONTRIBUTORS_LIMIT = 10
_TOKEN_SPLIT_RE = re.compile(r"[^a-z0-9]+")
_SHARD_NAME_RE = re.compile(
    r"(?<![a-z0-9])shard[-_](\d+)[-_]of[-_](\d+)(?![a-z0-9])",
    re.IGNORECASE,
)
_SHARD_MARKER_RE = re.compile(r"(?<![a-z0-9])shard(?![a-z0-9])", re.IGNORECASE)
_COMPLETE_EXIT_CODES = frozenset({0, 1})
_VALID_OUTCOMES = frozenset({"passed", "failed", "skipped", "xfailed", "xpassed"})


@dataclass(frozen=True)
class KindBaseline:
    """Reference costs and lane total of one lane measured on one hardware kind.

    ``reference_tests`` holds the median raw cost of each lane reference test
    over ``generated_from_runs``, the source runs whose every artefact of the
    lane reported this kind.  ``total_cpu_seconds`` follows the suite of the
    newest of those runs: each run's tests are scaled by one median reference
    ratio (``_kind_factor``) and summed over the newest run's tests, a test
    the run lacked counting at its median scaled cost over the runs that had
    it, and the total is the median of those sums (``_newest_suite_total``).
    """

    kind: str
    total_cpu_seconds: float
    reference_tests: dict[str, float]
    generated_from_runs: tuple[str, ...]
    # Tests in the newest source run, the suite ``total_cpu_seconds`` covers;
    # 0 disables the kind coverage floor.
    measured_test_count: int = 0

    @property
    def source_run_count(self) -> int:
        """Return how many baseline runs this kind was measured from."""
        return len(self.generated_from_runs)


@dataclass(frozen=True)
class LaneBaseline:
    """Committed duration baseline for one test lane."""

    lane: str
    total_cpu_seconds: float
    measured_test_count: int
    reference_tests: dict[str, float]
    hardware_kinds: dict[str, KindBaseline] = field(default_factory=dict)


@dataclass(frozen=True)
class TierBaseline:
    """Stratified duration baseline cohort for a non-default CI tier."""

    tier: str
    generated_from_runs: tuple[str, ...]
    lanes: dict[str, LaneBaseline]


@dataclass(frozen=True)
class DurationBaseline:
    """Committed runner-normalised duration baseline across lanes."""

    schema_version: int
    phase: str
    min_reference_seconds: float
    max_references_per_lane: int
    generated_from_runs: tuple[str, ...]
    lanes: dict[str, LaneBaseline]
    tiers: dict[str, TierBaseline] = field(default_factory=dict)


@dataclass(frozen=True)
class ArtefactTests:
    """Per-test measurements loaded from a single metrics artefact file."""

    source: str
    lane: str
    tests: tuple[cost_markers.TestCost, ...]
    shard: tuple[int, int] | None = None
    exit_code: int | None = None
    collected_count: int | None = None
    recorded_outcome_count: int | None = None
    invalid_measurement_count: int = 0
    session_metadata_invalid: bool = False
    hardware_kind: str | None = None
    generated_at: datetime | None = None


@dataclass(frozen=True)
class ArtefactScale:
    """Runner-speed normalisation summary for one artefact (job or shard)."""

    source: str
    lane: str
    measured_count: int
    matched_references: int
    runner_factor: float | None


@dataclass(frozen=True)
class ScaledTest:
    """One measured test after per-artefact runner normalisation."""

    test: cost_markers.TestCost
    lane: str
    runner_factor: float
    scaled_cpu_seconds: float


@dataclass(frozen=True)
class TestDelta:
    """Summary entry for a top contributing test in a lane."""

    node_id: str
    lane: str
    scaled_cpu_seconds: float
    baseline_cpu_seconds: float | None
    delta_seconds: float | None


@dataclass(frozen=True)
class LaneResult:
    """Normalised lane-total comparison against the committed baseline."""

    lane: str
    status: str
    baseline_total_seconds: float
    raw_total_seconds: float
    scaled_total_seconds: float | None
    delta_ratio: float | None
    regressed: bool
    measured_count: int
    unmeasured_count: int
    artefacts: tuple[ArtefactScale, ...]
    top_changed_tests: tuple[TestDelta, ...] = ()
    top_reference_increases: tuple[TestDelta, ...] = ()
    reason: str | None = None
    reason_code: str | None = None
    reason_details: dict[str, Any] = field(default_factory=dict)
    comparison: str | None = None
    hardware_kind: str | None = None
    kind_source_runs: int | None = None
    comparison_reason: str | None = None
    two_band_delta_ratio: float | None = None
    # Set when the lane was judged against the base commit's run (#2828):
    # the estimator both sides used, and each side's own reading against the
    # committed baseline with that estimator.
    base_estimator: str | None = None
    base_reading_ratio: float | None = None
    head_reading_ratio: float | None = None
    base_measured_count: int | None = None
    # The two-band per-artefact scales, kept when a hardware-kind judgement
    # replaces ``artefacts`` so that a base-run comparison falling back to
    # two-band scaling reports the factors it actually used.
    two_band_artefacts: tuple[ArtefactScale, ...] = field(
        default=(), repr=False, compare=False
    )
    # The validated baseline key of the hardware kind, unsanitised: the
    # identity a base-run comparison matches on.  ``hardware_kind`` holds the
    # sanitised display form, which can map two distinct keys to one string.
    hardware_kind_key: str | None = field(default=None, repr=False, compare=False)

    def comparison_summary(self) -> str:
        """Name the comparison that judged this lane, as ASCII plain text."""
        if self.comparison == COMPARISON_BASE_RUN:
            readings = ""
            if (
                self.base_reading_ratio is not None
                and self.head_reading_ratio is not None
            ):
                readings = (
                    f"; against the committed baseline the base run reads "
                    f"{_format_signed_pct(self.base_reading_ratio)} and this run "
                    f"{_format_signed_pct(self.head_reading_ratio)}"
                )
            estimator = (
                f"hardware kind '{_sanitise_filename(self.hardware_kind or '')}'"
                if self.base_estimator == COMPARISON_KIND
                else "two-band scaling"
            )
            return (
                f"base commit's run ({estimator}, "
                f"{self.base_measured_count} measured tests there{readings})"
            )
        if self.comparison == COMPARISON_KIND:
            two_band = (
                ""
                if self.two_band_delta_ratio is None
                else f"; two-band reads {_format_signed_pct(self.two_band_delta_ratio)}"
            )
            reason = f"; {self.comparison_reason}" if self.comparison_reason else ""
            return (
                f"hardware kind '{_sanitise_filename(self.hardware_kind or '')}' "
                f"({self.kind_source_runs} baseline runs{two_band}{reason})"
            )
        if self.comparison == COMPARISON_TWO_BAND:
            reason = f" ({self.comparison_reason})" if self.comparison_reason else ""
            return f"two-band fallback{reason}"
        return "n/a"

    def factor_summary(self) -> str:
        """Render the per-artefact runner speed factor(s) as a compact string."""
        factors = [
            art.runner_factor for art in self.artefacts if art.runner_factor is not None
        ]
        if not factors:
            return "n/a"
        if len(factors) == 1:
            return f"{factors[0]:.2f}x"
        return f"{min(factors):.2f}x..{max(factors):.2f}x ({len(factors)} shards)"


def _denominator_name(res: LaneResult) -> str:
    """Name what a compared lane's total was judged against."""
    return "base run" if res.comparison == COMPARISON_BASE_RUN else "baseline"


def _contributor_scaling_note(res: LaneResult) -> str:
    """Say how contributor tables were scaled when the lane total used another comparison.

    Contributor tables always use two-band scaling against the committed
    per-test costs; the note appears when the lane total was judged otherwise.
    """
    if res.comparison == COMPARISON_BASE_RUN:
        return (
            " (two-band scaling against the committed per-test costs; the lane "
            "total was compared with the base commit's run)"
        )
    if res.comparison == COMPARISON_KIND:
        return " (two-band scaling; the lane total used its hardware kind)"
    return ""


@dataclass(frozen=True)
class MarkerWarning:
    """One new or changed test over a cost-marker threshold after normalisation."""

    kind: str
    node_id: str
    lane: str
    raw_cpu_seconds: float
    scaled_cpu_seconds: float
    runner_factor: float
    current: str | None
    wanted: str
    source: str

    def line(self) -> str:
        """Render a single plain-text bullet describing this finding."""
        current = _sanitise_identifier(self.current or "no cost marker")
        node_id = _sanitise_identifier(self.node_id)
        wanted = _sanitise_identifier(self.wanted)
        source = _sanitise_identifier(self.source)
        return (
            f"  - {node_id}: {self.scaled_cpu_seconds:.1f} normalised CPU-s "
            f"(raw {self.raw_cpu_seconds:.1f} s, runner {self.runner_factor:.2f}x; "
            f"{current} -> {wanted}; {source})"
        )


@dataclass
class DurationReport:
    """Complete duration guard outcome across lanes and changed tests."""

    max_regression: float
    medium_seconds: float
    slow_seconds: float
    band: float
    phase: str
    lanes: dict[str, LaneResult]
    marker_warnings: list[MarkerWarning]
    checked_changed_tests: int
    restricted_to: tuple[str, ...] | None
    sources: list[str]
    tier: str | None = None
    base_run_unusable: str | None = None

    @property
    def regressed_lanes(self) -> list[LaneResult]:
        """Return lanes whose normalised total exceeded the regression threshold."""
        return [result for result in self.lanes.values() if result.regressed]

    @property
    def incomplete_lanes(self) -> list[LaneResult]:
        """Return lanes that could not be compared (missing or unavailable)."""
        return [
            result
            for result in self.lanes.values()
            if result.status in INCOMPLETE_LANE_STATUSES
        ]

    @property
    def complete(self) -> bool:
        """Return True when every baseline lane was evaluated."""
        return not self.incomplete_lanes

    @property
    def status(self) -> str:
        """Return the overall report status: ``ok``, ``warning``, or ``incomplete``."""
        if self.regressed_lanes or self.marker_warnings:
            return "warning"
        if self.incomplete_lanes:
            return "incomplete"
        return "ok"

    @property
    def ok(self) -> bool:
        """Return True only when comparison completed cleanly with no warnings."""
        return self.complete and not self.regressed_lanes and not self.marker_warnings

    def to_dict(self) -> dict[str, Any]:
        """Serialise the report to plain JSON-compatible data."""
        return {
            "ok": self.ok,
            "complete": self.complete,
            "status": self.status,
            "tier": self.tier,
            "incomplete_lanes": [res.lane for res in self.incomplete_lanes],
            "max_regression": self.max_regression,
            "phase": self.phase,
            "medium_seconds": self.medium_seconds,
            "slow_seconds": self.slow_seconds,
            "band": self.band,
            "checked_changed_tests": self.checked_changed_tests,
            "restricted_to": (
                None if self.restricted_to is None else list(self.restricted_to)
            ),
            "sources": list(self.sources),
            "base_run_unusable": self.base_run_unusable,
            "lanes": {
                lane: {
                    "lane": res.lane,
                    "status": res.status,
                    "baseline_total_seconds": round(res.baseline_total_seconds, 2),
                    "raw_total_seconds": round(res.raw_total_seconds, 2),
                    "scaled_total_seconds": (
                        None
                        if res.scaled_total_seconds is None
                        else round(res.scaled_total_seconds, 2)
                    ),
                    "delta_ratio": (
                        None if res.delta_ratio is None else round(res.delta_ratio, 4)
                    ),
                    "delta_percent": (
                        None
                        if res.delta_ratio is None
                        else round(res.delta_ratio * 100.0, 2)
                    ),
                    "regressed": res.regressed,
                    "measured_count": res.measured_count,
                    "unmeasured_count": res.unmeasured_count,
                    "artefact_count": len(res.artefacts),
                    "factor_summary": res.factor_summary(),
                    "artefacts": [
                        {
                            "source": art.source,
                            "measured_count": art.measured_count,
                            "matched_references": art.matched_references,
                            "runner_factor": (
                                None
                                if art.runner_factor is None
                                else round(art.runner_factor, 4)
                            ),
                        }
                        for art in res.artefacts
                    ],
                    "top_changed_tests": [
                        {
                            "node_id": td.node_id,
                            "scaled_cpu_seconds": round(td.scaled_cpu_seconds, 2),
                            "baseline_cpu_seconds": (
                                None
                                if td.baseline_cpu_seconds is None
                                else round(td.baseline_cpu_seconds, 2)
                            ),
                            "delta_seconds": (
                                None
                                if td.delta_seconds is None
                                else round(td.delta_seconds, 2)
                            ),
                        }
                        for td in res.top_changed_tests
                    ],
                    "top_reference_increases": [
                        {
                            "node_id": td.node_id,
                            "scaled_cpu_seconds": round(td.scaled_cpu_seconds, 2),
                            "baseline_cpu_seconds": (
                                None
                                if td.baseline_cpu_seconds is None
                                else round(td.baseline_cpu_seconds, 2)
                            ),
                            "delta_seconds": (
                                None
                                if td.delta_seconds is None
                                else round(td.delta_seconds, 2)
                            ),
                        }
                        for td in res.top_reference_increases
                    ],
                    "reason": res.reason,
                    "reason_code": res.reason_code,
                    "reason_details": dict(res.reason_details),
                    "comparison": res.comparison,
                    # The two top lists and marker warnings always use the
                    # two-band scaling, also when the total used a kind.
                    "top_tests_scaling": COMPARISON_TWO_BAND,
                    "hardware_kind": res.hardware_kind,
                    "kind_source_runs": res.kind_source_runs,
                    "comparison_reason": res.comparison_reason,
                    "two_band_delta_percent": (
                        None
                        if res.two_band_delta_ratio is None
                        else round(res.two_band_delta_ratio * 100.0, 2)
                    ),
                    "base_estimator": res.base_estimator,
                    "base_reading_percent": (
                        None
                        if res.base_reading_ratio is None
                        else round(res.base_reading_ratio * 100.0, 2)
                    ),
                    "head_reading_percent": (
                        None
                        if res.head_reading_ratio is None
                        else round(res.head_reading_ratio * 100.0, 2)
                    ),
                    "base_measured_count": res.base_measured_count,
                }
                for lane, res in self.lanes.items()
            },
            "marker_warnings": [
                {
                    "kind": warning.kind,
                    "node_id": warning.node_id,
                    "lane": warning.lane,
                    "raw_cpu_seconds": round(warning.raw_cpu_seconds, 2),
                    "scaled_cpu_seconds": round(warning.scaled_cpu_seconds, 2),
                    "runner_factor": round(warning.runner_factor, 4),
                    "current": warning.current,
                    "wanted": warning.wanted,
                    "source": warning.source,
                }
                for warning in self.marker_warnings
            ],
        }

    def message(self) -> str:
        """Return an ASCII plain-text summary of the duration guard result."""
        threshold_pct = self.max_regression * 100.0
        tier_suffix = f", tier {self.tier}" if self.tier is not None else ""
        lines = [
            f"Test duration guard (Linux cp312{tier_suffix}, {self.phase}-phase CPU-s, "
            f"threshold +{threshold_pct:g}%, medium >= {self.medium_seconds:g} s, "
            f"slow >= {self.slow_seconds:g} s, band {self.band:g}):"
        ]
        for lane, res in self.lanes.items():
            if res.scaled_total_seconds is not None and res.delta_ratio is not None:
                tag = "[X]" if res.regressed else "[OK]"
                against = _denominator_name(res)
                lines.append(
                    f"  {tag} {lane}: {res.scaled_total_seconds:.1f} s normalised vs "
                    f"{res.baseline_total_seconds:.1f} s {against} "
                    f"({_format_signed_pct(res.delta_ratio)}; raw {res.raw_total_seconds:.1f} s, "
                    f"runner {res.factor_summary()}, {res.measured_count} measured tests; "
                    f"compared with {res.comparison_summary()})"
                )
            else:
                reason = _sanitise_identifier(res.reason or "unavailable")
                lines.append(f"  [skip] {lane}: {res.status} ({reason})")

        if self.marker_warnings:
            lines.append(
                f"[X] {len(self.marker_warnings)} test(s) over cost-marker threshold "
                "after runner normalisation:"
            )
            lines.extend(warning.line() for warning in self.marker_warnings)
            lines.append(
                "Fix the marker or reduce test cost; thresholds and their reasoning "
                "are in .claude/rules/tests/patterns.md."
            )
        if self.incomplete_lanes:
            summary = "; ".join(
                f"{res.lane} ({res.status}: {_sanitise_identifier(res.reason or res.status)})"
                for res in self.incomplete_lanes
            )
            lines.append(
                f"[INCOMPLETE] comparison incomplete; could not compare: {summary}."
            )
        elif self.ok:
            lines.append(
                "[OK] normalised lane totals within threshold and no under-marked "
                "changed tests."
            )
        return "\n".join(lines)

    def _markdown_headline(self) -> str:
        """Build the one-line status headline for the Markdown summary."""
        if self.status == "ok":
            return (
                "Status: **OK** -- comparison completed; normalised lane totals "
                "within threshold and no under-marked changed tests."
            )
        missing_summary = "; ".join(
            f"`{res.lane}` ({res.status}: {_sanitise_markdown_prose(res.reason or res.status)})"
            for res in self.incomplete_lanes
        )
        if self.status == "incomplete":
            return (
                "Status: **INCOMPLETE** -- comparison incomplete; could not "
                f"compare: {missing_summary}."
            )
        if self.incomplete_lanes:
            return (
                "Status: **WARNING (comparison incomplete)** -- regression or "
                f"under-marked test detected; could not compare: {missing_summary}."
            )
        return (
            "Status: **WARNING** -- duration regression or under-marked "
            "changed test detected."
        )

    def _base_run_notes(self) -> list[str]:
        """Return the summary lines that explain the base-run comparison (#2828)."""
        notes: list[str] = []
        if self.base_run_unusable is not None:
            notes.extend([
                "",
                "Base run not used: "
                f"`{_sanitise_markdown_code(self.base_run_unusable)}`; every lane "
                "keeps its committed-baseline judgement (#2828).",
            ])
        if any(res.comparison == COMPARISON_BASE_RUN for res in self.lanes.values()):
            notes.extend([
                "",
                "Lanes compared with the base commit's run show that run's "
                "normalised total in the Baseline column (#2828).",
            ])
        return notes

    def markdown(self) -> str:
        """Render a GitHub Actions step summary in ASCII Markdown."""
        threshold_pct = self.max_regression * 100.0
        tier_suffix = f", tier `{self.tier}`" if self.tier is not None else ""
        lines = [
            "## Test duration guard",
            "",
            self._markdown_headline(),
            "",
            f"Runner-normalised `{self.phase}`-phase CPU seconds on Linux cp312{tier_suffix} "
            f"(lane threshold `+{threshold_pct:g}%`; cost markers "
            f"`medium >= {self.medium_seconds:g} s`, `slow >= {self.slow_seconds:g} s`, "
            f"band `{self.band:g}`).",
            "",
            "| Lane | Status | Normalised CPU-s | Baseline CPU-s | Delta | Raw CPU-s | Runner factor | Measured | Compared with |",
            "|---|---|---:|---:|---:|---:|---|---:|---|",
        ]
        for lane, res in self.lanes.items():
            if res.scaled_total_seconds is not None and res.delta_ratio is not None:
                status = "WARNING" if res.regressed else "OK"
                lines.append(
                    f"| `{lane}` | {status} | {res.scaled_total_seconds:.1f} | "
                    f"{res.baseline_total_seconds:.1f} | {_format_signed_pct(res.delta_ratio)} | "
                    f"{res.raw_total_seconds:.1f} | {res.factor_summary()} | "
                    f"{res.measured_count} | "
                    f"`{_sanitise_markdown_code(res.comparison_summary())}` |"
                )
            else:
                lines.append(
                    f"| `{lane}` | {res.status} | - | "
                    f"{res.baseline_total_seconds:.1f} | - | "
                    f"{res.raw_total_seconds:.1f} | n/a | {res.measured_count} | - |"
                )

        lines.extend(self._base_run_notes())
        skipped_lanes = [res for res in self.lanes.values() if res.status == "skipped"]
        if self.incomplete_lanes or skipped_lanes:
            lines.append("")
            for res in self.incomplete_lanes:
                reason = _sanitise_markdown_prose(res.reason or res.status)
                lines.append(f"- `{res.lane}` ({res.status}): {reason}")
            for res in skipped_lanes:
                reason = _sanitise_markdown_prose(res.reason or res.status)
                lines.append(f"- `{res.lane}` ({res.status}): {reason}")

        if self.marker_warnings:
            lines.extend([
                "",
                "### Under-marked changed tests (runner-normalised)",
                "",
                "| Test | Lane | Normalised CPU-s | Raw CPU-s | Runner | Current | Wanted |",
                "|---|---|---:|---:|---:|---|---|",
            ])
            for warning in self.marker_warnings:
                node_md = _sanitise_markdown_code(warning.node_id)
                lines.append(
                    f"| `{node_md}` | `{warning.lane}` | "
                    f"{warning.scaled_cpu_seconds:.1f} | {warning.raw_cpu_seconds:.1f} | "
                    f"{warning.runner_factor:.2f}x | {warning.current or '-'} | "
                    f"{warning.wanted} |"
                )

        for lane, res in self.lanes.items():
            if not res.regressed:
                continue
            scaling = _contributor_scaling_note(res)
            if res.top_changed_tests:
                lines.extend([
                    "",
                    f"### Heaviest changed tests in `{lane}`{scaling}",
                    "",
                    "| Test | Normalised CPU-s | Baseline CPU-s | Delta |",
                    "|---|---:|---:|---:|",
                ])
                for item in res.top_changed_tests:
                    base_str = (
                        "-"
                        if item.baseline_cpu_seconds is None
                        else f"{item.baseline_cpu_seconds:.2f}"
                    )
                    delta_str = (
                        "new"
                        if item.delta_seconds is None
                        else f"{item.delta_seconds:+.2f}"
                    )
                    node_md = _sanitise_markdown_code(item.node_id)
                    lines.append(
                        f"| `{node_md}` | {item.scaled_cpu_seconds:.2f} | "
                        f"{base_str} | {delta_str} |"
                    )
            if res.top_reference_increases:
                lines.extend([
                    "",
                    f"### Largest reference-test increases in `{lane}`{scaling}",
                    "",
                    "| Test | Normalised CPU-s | Baseline CPU-s | Delta |",
                    "|---|---:|---:|---:|",
                ])
                for item in res.top_reference_increases:
                    node_md = _sanitise_markdown_code(item.node_id)
                    lines.append(
                        f"| `{node_md}` | {item.scaled_cpu_seconds:.2f} | "
                        f"{item.baseline_cpu_seconds:.2f} | {item.delta_seconds:+.2f} |"
                    )

        lines.append("")
        return "\n".join(lines)

    def annotations(self) -> list[str]:
        """Return GitHub Actions ``::warning`` workflow commands for each finding."""
        commands: list[str] = []
        threshold_pct = self.max_regression * 100.0
        for res in self.regressed_lanes:
            assert res.scaled_total_seconds is not None and res.delta_ratio is not None
            msg = (
                f"{res.lane} lane normalised call CPU-s is "
                f"{_format_signed_pct(res.delta_ratio)} vs {_denominator_name(res)} "
                f"({res.scaled_total_seconds:.1f} s vs {res.baseline_total_seconds:.1f} s, "
                f"threshold +{threshold_pct:g}%, runner {res.factor_summary()}, "
                f"compared with {res.comparison_summary()}; "
                "blocks merge, see job summary)."
            )
            commands.append(_format_warning_annotation("Test duration regression", msg))
        for warning in self.marker_warnings:
            current = _sanitise_identifier(warning.current or "no cost marker")
            node_id = _sanitise_identifier(warning.node_id)
            wanted = _sanitise_identifier(warning.wanted)
            msg = (
                f"{node_id} ({warning.lane}): "
                f"{warning.scaled_cpu_seconds:.1f} normalised CPU-s "
                f"(raw {warning.raw_cpu_seconds:.1f} s, runner {warning.runner_factor:.2f}x; "
                f"{current} -> {wanted}). See .claude/rules/tests/patterns.md."
            )
            commands.append(_format_warning_annotation("Test cost marker", msg))
        for res in self.incomplete_lanes:
            reason = _sanitise_identifier(res.reason or res.status)
            msg = (
                f"{res.lane} lane comparison incomplete ({res.status}: "
                f"{reason}); blocks merge, see job summary."
            )
            commands.append(
                _format_warning_annotation("Test duration guard incomplete", msg)
            )
        return commands


def _neutralise_html_comments(text: str) -> str:
    """Break any HTML comment delimiters so untrusted text cannot split marker blocks."""
    out = str(text)
    while True:
        updated = out.replace("<!--", "&lt;!--").replace("-->", "--&gt;")
        if updated == out:
            return out
        out = updated


def _sanitise_identifier(text: str) -> str:
    """Replace control/non-ASCII characters and neutralise leading ``::``."""
    cleaned = "".join(ch if 0x20 <= ord(ch) <= 0x7E else " " for ch in str(text))
    stripped = cleaned.lstrip()
    if stripped.startswith("::"):
        prefix_len = len(cleaned) - len(stripped)
        cleaned = cleaned[:prefix_len] + ": :" + stripped[2:]
    return cleaned


def _sanitise_filename(name: str) -> str:
    """Sanitise an artefact filename for safe inclusion in diagnostics."""
    cleaned = " ".join(_sanitise_identifier(name).split())
    cleaned = _neutralise_html_comments(cleaned)
    cleaned = cleaned.replace("<", "&lt;").replace(">", "&gt;")
    for ch in ("`", "[", "]", "*", "_", "~", "|"):
        cleaned = cleaned.replace(ch, "")
    if len(cleaned) > _MAX_DISPLAY_FILENAME:
        cleaned = cleaned[: _MAX_DISPLAY_FILENAME - 3] + "..."
    return cleaned or "<unnamed>"


def _sanitise_markdown_code(text: str) -> str:
    """Sanitise untrusted text for safe placement inside a Markdown table code span."""
    return (
        _neutralise_html_comments(_sanitise_identifier(text))
        .replace("`", "'")
        .replace("|", "/")
    )


def _sanitise_markdown_prose(text: str) -> str:
    """Sanitise untrusted text for safe placement in Markdown prose."""
    cleaned = _neutralise_html_comments(_sanitise_identifier(text))
    return cleaned.replace("<", "&lt;").replace(">", "&gt;")


def _parse_nonneg_finite(value: Any) -> float | None:
    """Parse a finite non-negative float, returning None for malformed/NaN/Inf/negative/overflow."""
    if not isinstance(value, (int, float)) or isinstance(value, bool):
        return None
    try:
        parsed = float(value)
    except (OverflowError, ValueError, TypeError):
        return None
    if not math.isfinite(parsed) or parsed < 0.0:
        return None
    return parsed


def _parse_positive_finite(value: Any) -> float | None:
    """Parse a finite positive float, returning None for malformed/NaN/Inf/<=0/overflow."""
    parsed = _parse_nonneg_finite(value)
    if parsed is None or parsed <= 0.0:
        return None
    return parsed


def _is_finite_nonneg(value: Any) -> bool:
    """Return True when ``value`` is a finite, non-negative real number (not bool)."""
    return _parse_nonneg_finite(value) is not None


def _is_finite_positive(value: Any) -> bool:
    """Return True when ``value`` is a finite, strictly positive real number (not bool)."""
    return _parse_positive_finite(value) is not None


def _format_signed_pct(ratio: float) -> str:
    """Format a fractional delta as a signed percentage without ``-0.0%``."""
    pct = ratio * 100.0
    if abs(pct) < 0.05:
        pct = 0.0
    return f"{pct:+.1f}%"


def _escape_annotation(text: str) -> str:
    """Escape characters that delimit GitHub Actions workflow commands."""
    return text.replace("%", "%25").replace("\r", "%0D").replace("\n", "%0A")


def _format_warning_annotation(title: str, message: str) -> str:
    """Format one GitHub Actions ``::warning`` command."""
    return f"::warning title={_escape_annotation(title)}::{_escape_annotation(message)}"


def _tokens(text: str) -> set[str]:
    """Split a path component into lowercase alphanumeric tokens."""
    return {tok for tok in _TOKEN_SPLIT_RE.split(text.lower()) if tok}


def parse_shard_from_name(name: str) -> tuple[int, int] | None:
    """Extract ``(index, total)`` from a ``-shard-K-of-N`` artefact name, or None.

    Any name carrying multiple ``shard`` tokens, malformed shard labels (e.g.
    ``shard-x-of-2``, ``shard--1-of-2``, ``shard-1-of``, or a malformed token
    beside a valid one), or oversized digit strings returns ``_INVALID_SHARD``
    so callers reject it rather than treating it as unsharded or accepting an
    ambiguous substring.
    """
    markers = list(_SHARD_MARKER_RE.finditer(name))
    if not markers:
        return None
    matches = list(_SHARD_NAME_RE.finditer(name))
    if len(markers) != 1 or len(matches) != 1 or markers[0].start() != matches[0].start():
        return _INVALID_SHARD
    match = matches[0]
    idx_str, total_str = match.group(1), match.group(2)
    if len(idx_str) > 9 or len(total_str) > 9:
        return _INVALID_SHARD
    return int(idx_str), int(total_str)


def _parse_shard_from_path(path: Path) -> tuple[int, int] | None:
    """Extract ``(index, total)`` from an artefact's filename and parent directory.

    When both carry shard labels they must agree; any malformed or
    contradictory label returns ``_INVALID_SHARD``.
    """
    stem_shard = parse_shard_from_name(path.stem)
    parent_shard = parse_shard_from_name(path.parent.name)
    if stem_shard == _INVALID_SHARD or parent_shard == _INVALID_SHARD:
        return _INVALID_SHARD
    if stem_shard is not None and parent_shard is not None:
        if stem_shard != parent_shard:
            return _INVALID_SHARD
        return stem_shard
    return stem_shard if stem_shard is not None else parent_shard


def _session_metadata(
    metrics: dict[str, Any],
    tests: Sequence[cost_markers.TestCost],
) -> tuple[int | None, int | None, int | None, bool]:
    """Read optional pytest exit code, collected count, recorded outcome count, and validity flag."""
    result = metrics.get("result")
    exit_code: int | None = None
    recorded_count: int | None = None
    invalid = False
    if result is not None:
        if not isinstance(result, dict):
            invalid = True
        else:
            raw_exit = result.get("exit_code")
            if raw_exit is not None:
                if isinstance(raw_exit, int) and not isinstance(raw_exit, bool):
                    exit_code = raw_exit
                else:
                    invalid = True
            outcomes = result.get("outcomes")
            if outcomes is not None:
                if not isinstance(outcomes, dict):
                    invalid = True
                else:
                    total_outcomes = 0
                    for val in outcomes.values():
                        if (
                            not isinstance(val, int)
                            or isinstance(val, bool)
                            or val < 0
                            or val > MAX_MEASURED_TEST_COUNT
                        ):
                            invalid = True
                            break
                        total_outcomes += val
                        if total_outcomes > MAX_MEASURED_TEST_COUNT:
                            invalid = True
                            break
                    if not invalid:
                        recorded_count = total_outcomes

    inventory = metrics.get("inventory")
    collected_count: int | None = None
    if inventory is not None:
        if not isinstance(inventory, dict):
            invalid = True
        else:
            raw_collected = inventory.get("node_count")
            if raw_collected is not None:
                if (
                    isinstance(raw_collected, int)
                    and not isinstance(raw_collected, bool)
                    and 0 <= raw_collected <= MAX_MEASURED_TEST_COUNT
                ):
                    collected_count = raw_collected
                else:
                    invalid = True

    if not invalid and recorded_count is None and collected_count is not None:
        recorded_count = sum(1 for test in tests if test.outcome in _VALID_OUTCOMES)
    return exit_code, collected_count, recorded_count, invalid


def _validate_allowed_lanes(
    allowed_lanes: Iterable[str] | None,
) -> tuple[str, ...]:
    """Return validated lane names, defaulting to ``ALL_LANES``."""
    if allowed_lanes is None:
        return ALL_LANES
    lanes = tuple(allowed_lanes)
    unknown = [lane for lane in lanes if lane not in ALL_LANES]
    if unknown:
        raise ValueError(
            f"unknown lane(s) {', '.join(repr(lane) for lane in unknown)}; "
            f"expected subset of {ALL_LANES}"
        )
    return lanes


def _lane_from_stem(stem: str) -> tuple[str | None, bool]:
    """Extract a unique lane token from a filename stem, flagging ambiguity."""
    toks = _tokens(stem)
    matched = [lane for lane in ALL_LANES if lane in toks]
    if len(matched) == 1:
        return matched[0], False
    if len(matched) > 1:
        return None, True
    return None, False


def _lane_from_parent_name(name: str) -> tuple[str | None, bool]:
    """Extract a lane from an immediate parent directory name.

    Matches exact lane directories (``unit``), ``ci-metrics-<lane>*`` artefact
    directories, or ``<lane>-*`` / ``<lane>_*`` lane folders so unrelated
    temporary parent names (such as pytest's ``test_unit_...``) never collide.
    """
    lowered = name.lower()
    if lowered in ALL_LANES:
        return lowered, False
    is_lane_dir = lowered.startswith(_CI_METRICS_PREFIXES) or any(
        lowered.startswith((f"{lane}-", f"{lane}_")) for lane in ALL_LANES
    )
    if not is_lane_dir:
        return None, False
    matched = [lane for lane in ALL_LANES if lane in _tokens(lowered)]
    if len(matched) == 1:
        return matched[0], False
    return None, len(matched) > 1


def _infer_lane_from_markers(
    measured: Sequence[cost_markers.TestCost],
    *,
    allowed_lanes: Iterable[str] | None,
    candidate_lanes: tuple[str, ...],
) -> str | None:
    """Infer a single lane from measured test markers without masking foreign lanes.

    When ``allowed_lanes`` is given, the transitional ``api`` compatibility shim
    is disambiguated only on records that carry both ``api`` and a replacement
    axis (``tooling``, ``unit``, or ``native``); any record carrying only a
    foreign-lane marker still contributes that marker so mixed-lane artefacts
    fail closed as ``None``.
    """
    candidate_set = frozenset(candidate_lanes)
    present: set[str] = set()
    for test in measured:
        test_lanes = [lane for lane in ALL_LANES if lane in test.markers]
        if not test_lanes:
            continue
        is_api_shim_record = (
            allowed_lanes is not None
            and "api" in test_lanes
            and any(lane in _API_SHIM_AXES for lane in test_lanes)
        )
        if is_api_shim_record:
            present.update(lane for lane in test_lanes if lane in candidate_set)
        else:
            present.update(test_lanes)
    if len(present) == 1:
        lane = next(iter(present))
        if lane in candidate_set:
            return lane
    return None


def infer_lane(
    path: Path,
    tests: Sequence[cost_markers.TestCost],
    *,
    allowed_lanes: Iterable[str] | None = None,
) -> str | None:
    """Infer which CI test lane an artefact belongs to.

    Supports both schema 1 (``api``, ``physics``) and schema 2
    (``tooling``, ``unit``, ``native``, ``physics``). Checks the filename stem
    and immediate parent directory name (never higher ancestors, so test
    temporary paths cannot collide), failing closed on ambiguity or stem/parent
    contradiction, and falls back to test markers when the path carries no lane
    token. When ``allowed_lanes`` is given, marker fallback resolves
    transitional dual-marked shim tests (``api`` paired with ``tooling``,
    ``unit``, or ``native``) against the active baseline schema while still
    rejecting artefacts that mix foreign-lane records.
    """
    candidate_lanes = _validate_allowed_lanes(allowed_lanes)

    stem_lane, stem_ambiguous = _lane_from_stem(path.stem)
    parent_lane, parent_ambiguous = _lane_from_parent_name(path.parent.name)
    if stem_ambiguous or parent_ambiguous:
        return None
    if stem_lane is not None and parent_lane is not None and stem_lane != parent_lane:
        return None
    if stem_lane is not None or parent_lane is not None:
        return stem_lane if stem_lane is not None else parent_lane

    measured = [test for test in tests if test.measured]
    if not measured:
        return None
    return _infer_lane_from_markers(
        measured, allowed_lanes=allowed_lanes, candidate_lanes=candidate_lanes
    )


def _hardware_kind(metrics: Mapping[str, Any]) -> str | None:
    """Return the artefact's hardware kind (``environment.hardware.cpu_model``).

    ``None`` when the artefact records no hardware or no processor model, or
    when the text is blank or implausibly long: unknown hardware is never one
    kind, so such an artefact falls back to the two-band estimator.
    """
    environment = metrics.get("environment")
    hardware = environment.get("hardware") if isinstance(environment, dict) else None
    cpu_model = hardware.get("cpu_model") if isinstance(hardware, dict) else None
    if not isinstance(cpu_model, str):
        return None
    kind = cpu_model.strip()
    if not kind or len(kind) > MAX_HARDWARE_KIND_LENGTH:
        return None
    return kind


def _generated_at(metrics: Mapping[str, Any]) -> datetime | None:
    """Return the artefact's timezone-aware ``generated_at`` time, or ``None``."""
    raw = metrics.get("generated_at")
    if not isinstance(raw, str):
        return None
    try:
        stamp = datetime.fromisoformat(raw.strip().replace("Z", "+00:00"))
    except ValueError:
        return None
    return stamp if stamp.tzinfo is not None else None


def load_artefacts(
    paths: Iterable[Path],
    *,
    phase: str = cost_markers.DEFAULT_PHASE,
    skipped: list[str] | None = None,
    allowed_lanes: Iterable[str] | None = None,
) -> list[ArtefactTests]:
    """Load per-test measurements grouped by artefact file and inferred lane.

    Skips non-pytest JSON files (``-phases.json``, ``-wheel-job.json``, etc.)
    through ``check_cost_markers._pytest_payload`` while propagating
    ``UnsupportedMetricsSchema`` if a per-test artefact carries an unknown
    schema version. When ``allowed_lanes`` is provided, artefacts belonging to
    other lanes are skipped cleanly.
    """
    allowed_set = (
        frozenset(_validate_allowed_lanes(allowed_lanes))
        if allowed_lanes is not None
        else None
    )
    artefacts: list[ArtefactTests] = []
    existing_paths = [path for path in paths if path.exists()]
    for path in cost_markers.iter_artefact_paths(existing_paths):
        try:
            payload = json.loads(path.read_text(encoding="utf-8"))
        except (OSError, ValueError):
            payload = None
        metrics = cost_markers._pytest_payload(payload, path)
        if metrics is None:
            if skipped is not None:
                skipped.append(path.as_posix())
            continue
        tests: list[cost_markers.TestCost] = []
        invalid_measurements = 0
        for record in metrics["tests"]:
            if not isinstance(record, dict):
                invalid_measurements += 1
                continue
            node_id = record.get("node_id")
            cpu_map = record.get("cpu_seconds")
            wall_map = record.get("wall_seconds")
            if (
                not isinstance(node_id, str)
                or not node_id
                or not isinstance(cpu_map, dict)
                or not isinstance(wall_map, dict)
                or phase not in cpu_map
                or phase not in wall_map
            ):
                invalid_measurements += 1
                continue
            cpu_val = _parse_nonneg_finite(cpu_map.get(phase))
            wall_val = _parse_nonneg_finite(wall_map.get(phase))
            if cpu_val is None or wall_val is None:
                invalid_measurements += 1
                continue
            raw_markers = record.get("markers", [])
            if not isinstance(raw_markers, list):
                invalid_measurements += 1
                continue
            raw_reasons = record.get("marker_reasons")
            if raw_reasons is None:
                reasons: dict[str, Any] = {}
            elif isinstance(raw_reasons, dict):
                reasons = raw_reasons
            else:
                invalid_measurements += 1
                continue
            tests.append(
                cost_markers.TestCost(
                    node_id=node_id,
                    markers=tuple(sorted(str(m) for m in raw_markers)),
                    cpu_seconds=cpu_val,
                    wall_seconds=wall_val,
                    source=path.name,
                    outcome=str(record.get("outcome")),
                    marker_reasons=tuple(
                        sorted((str(k), str(v)) for k, v in reasons.items())
                    ),
                )
            )
        lane = infer_lane(path, tests, allowed_lanes=allowed_set)
        if lane is None or (allowed_set is not None and lane not in allowed_set):
            if skipped is not None:
                skipped.append(path.as_posix())
            continue
        exit_code, collected_count, recorded_count, meta_invalid = _session_metadata(
            metrics, tests
        )
        artefacts.append(
            ArtefactTests(
                source=path.name,
                lane=lane,
                tests=tuple(tests),
                shard=_parse_shard_from_path(path),
                exit_code=exit_code,
                collected_count=collected_count,
                recorded_outcome_count=recorded_count,
                invalid_measurement_count=invalid_measurements,
                session_metadata_invalid=meta_invalid,
                hardware_kind=_hardware_kind(metrics),
                generated_at=_generated_at(metrics),
            )
        )
    return artefacts


def _extract_raw_baseline_lanes(
    payload: dict[str, Any],
    version: int,
    safe_path: str,
) -> tuple[dict[str, Any], tuple[str, ...]]:
    """Validate and return the raw lane/cohort mapping and required lane order."""
    expected_lanes = SCHEMA_REQUIRED_LANES[version]
    if version == BASELINE_SCHEMA_VERSION:
        raw_lanes = payload.get("lanes")
    else:
        has_lanes = "lanes" in payload
        has_cohorts = "cohorts" in payload
        if has_lanes and has_cohorts:
            raise ValueError(
                f"{safe_path}: baseline schema {version} cannot define both "
                "'lanes' and 'cohorts'"
            )
        raw_lanes = payload.get("lanes") if has_lanes else payload.get("cohorts")
    if not isinstance(raw_lanes, dict) or not raw_lanes:
        raise ValueError(f"{safe_path}: baseline must define required lanes")
    missing_lanes = [lane for lane in expected_lanes if lane not in raw_lanes]
    if missing_lanes:
        raise ValueError(
            f"{safe_path}: baseline is missing required lane(s): "
            f"{', '.join(missing_lanes)}"
        )
    unknown_lanes = sorted(set(raw_lanes) - set(expected_lanes))
    if unknown_lanes:
        raise ValueError(
            f"{safe_path}: baseline schema {version} contains unexpected lane(s): "
            f"{', '.join(unknown_lanes)}"
        )
    return raw_lanes, expected_lanes


def _parse_reference_tests(raw: Any, context: str) -> dict[str, float]:
    """Validate a non-empty ``reference_tests`` mapping of positive finite costs."""
    if not isinstance(raw, dict) or not raw:
        raise ValueError(f"{context} must define reference_tests")
    refs: dict[str, float] = {}
    for nid, val in raw.items():
        parsed = _parse_positive_finite(val)
        if parsed is None:
            raise ValueError(
                f"{context} reference_tests must be finite positive numbers"
            )
        refs[str(nid)] = parsed
    return refs


def _parse_hardware_kinds(
    raw: Any, context: str, lane_refs: Mapping[str, float]
) -> dict[str, KindBaseline]:
    """Validate a schema 3 lane's ``hardware_kinds`` mapping, failing closed.

    The mapping is required (empty when the lane has no kind), each kind's
    references must be references of its lane, and no run may be listed
    under two kinds, since a run counts towards a kind only when every
    artefact of the lane ran on it.
    """
    if not isinstance(raw, dict):
        raise ValueError(
            f"{context} hardware_kinds must be an object (empty when the lane has "
            "no hardware kind)"
        )
    kinds: dict[str, KindBaseline] = {}
    run_kinds: dict[str, str] = {}
    for kind, entry in raw.items():
        if (
            not isinstance(kind, str)
            or not kind.strip()
            or kind != kind.strip()
            or len(kind) > MAX_HARDWARE_KIND_LENGTH
        ):
            raise ValueError(f"{context} has an invalid hardware kind name")
        kind_ctx = f"{context} hardware kind {_sanitise_filename(kind)!r}"
        if not isinstance(entry, dict):
            raise ValueError(f"{kind_ctx} must be an object")
        total = _parse_positive_finite(entry.get("total_cpu_seconds"))
        if total is None:
            raise ValueError(
                f"{kind_ctx} total_cpu_seconds must be a finite positive number"
            )
        runs = _parse_generated_from_runs(entry.get("generated_from_runs"), kind_ctx)
        count = entry.get("source_run_count")
        if (
            not isinstance(count, int)
            or isinstance(count, bool)
            or count < 1
            or count != len(runs)
            or len(set(runs)) != len(runs)
        ):
            raise ValueError(
                f"{kind_ctx} source_run_count must equal the number of distinct "
                "generated_from_runs"
            )
        for run in runs:
            if run in run_kinds:
                raise ValueError(
                    f"{context} lists run {_sanitise_filename(run)!r} under two "
                    "hardware kinds"
                )
            run_kinds[run] = kind
        kind_refs = _parse_reference_tests(entry.get("reference_tests"), kind_ctx)
        if not set(kind_refs) <= set(lane_refs):
            raise ValueError(
                f"{kind_ctx} reference_tests must be reference tests of its lane"
            )
        kind_count = entry.get("measured_test_count")
        if not isinstance(kind_count, int) or isinstance(kind_count, bool) or kind_count < 1:
            raise ValueError(f"{kind_ctx} measured_test_count must be a positive integer")
        kinds[kind] = KindBaseline(
            kind=kind,
            total_cpu_seconds=total,
            reference_tests=kind_refs,
            generated_from_runs=runs,
            measured_test_count=kind_count,
        )
    return kinds


def _parse_lane_baselines(
    raw_lanes: dict[str, Any],
    expected_lanes: tuple[str, ...],
    safe_path: str,
    *,
    with_kinds: bool = False,
    forbid_kinds: bool = False,
) -> dict[str, LaneBaseline]:
    """Validate and construct ``LaneBaseline`` entries for ``expected_lanes``.

    ``hardware_kinds`` is required and read only when ``with_kinds`` is set
    (schema 3 lanes), and refused when ``forbid_kinds`` is set (schema 3 tier
    lanes); older schemas ignore the key, so they judge exactly as before.
    """
    lanes: dict[str, LaneBaseline] = {}
    for lane_name in expected_lanes:
        lane_data = raw_lanes[lane_name]
        if not isinstance(lane_data, dict):
            raise ValueError(f"{safe_path}: lane {lane_name!r} must be an object")
        total = _parse_positive_finite(lane_data.get("total_cpu_seconds"))
        if total is None:
            raise ValueError(
                f"{safe_path}: lane {lane_name!r} total_cpu_seconds must be a finite positive number"
            )
        raw_measured_count = lane_data.get("measured_test_count", 0)
        if (
            not isinstance(raw_measured_count, int)
            or isinstance(raw_measured_count, bool)
            or raw_measured_count < 0
            or raw_measured_count > MAX_MEASURED_TEST_COUNT
        ):
            raise ValueError(
                f"{safe_path}: lane {lane_name!r} measured_test_count must be an integer "
                f"in [0, {MAX_MEASURED_TEST_COUNT}]"
            )
        lane_ctx = f"{safe_path}: lane {lane_name!r}"
        refs = _parse_reference_tests(lane_data.get("reference_tests"), lane_ctx)
        if forbid_kinds and "hardware_kinds" in lane_data:
            raise ValueError(f"{lane_ctx} is a tier lane and cannot hold hardware_kinds")
        kinds = (
            _parse_hardware_kinds(lane_data.get("hardware_kinds"), lane_ctx, refs)
            if with_kinds
            else {}
        )
        lanes[str(lane_name)] = LaneBaseline(
            lane=str(lane_name),
            total_cpu_seconds=total,
            measured_test_count=raw_measured_count,
            reference_tests=refs,
            hardware_kinds=kinds,
        )
    return lanes


def _parse_generated_from_runs(
    raw_runs: Any,
    safe_path: str,
) -> tuple[str, ...]:
    """Validate optional ``generated_from_runs`` list as strings."""
    if raw_runs is None:
        return ()
    if not isinstance(raw_runs, list) or any(
        not isinstance(item, str) or not item for item in raw_runs
    ):
        raise ValueError(
            f"{safe_path}: generated_from_runs must be a list of non-empty strings"
        )
    return tuple(raw_runs)


def _parse_tiers(
    payload: dict[str, Any],
    version: int,
    safe_path: str,
) -> dict[str, TierBaseline]:
    """Parse optional Schema 2 stratified ``tiers`` cohorts, failing closed on invalid input."""
    if "tiers" not in payload:
        return {}
    if version not in MULTI_AXIS_SCHEMA_VERSIONS:
        raise ValueError(
            f"{safe_path}: baseline schema {version} does not support stratified 'tiers'"
        )
    raw_tiers = payload["tiers"]
    if not isinstance(raw_tiers, dict):
        raise ValueError(f"{safe_path}: 'tiers' must be a JSON object")
    tiers: dict[str, TierBaseline] = {}
    for tier_name, tier_payload in raw_tiers.items():
        if not isinstance(tier_name, str) or tier_name not in STRATIFIED_TIER_KEYS:
            raise ValueError(
                f"{safe_path}: unexpected stratified tier {tier_name!r} "
                f"(expected subset of {STRATIFIED_TIER_KEYS})"
            )
        if not isinstance(tier_payload, dict):
            raise ValueError(f"{safe_path}: tier {tier_name!r} must be an object")
        tier_ctx = f"{safe_path} (tier {tier_name!r})"
        raw_tier_lanes, expected_lanes = _extract_raw_baseline_lanes(
            tier_payload, version, tier_ctx
        )
        tier_lanes = _parse_lane_baselines(
            raw_tier_lanes,
            expected_lanes,
            tier_ctx,
            forbid_kinds=version == HARDWARE_KIND_BASELINE_SCHEMA_VERSION,
        )
        tier_runs = _parse_generated_from_runs(
            tier_payload.get("generated_from_runs"), tier_ctx
        )
        tiers[tier_name] = TierBaseline(
            tier=tier_name,
            generated_from_runs=tier_runs,
            lanes=tier_lanes,
        )
    return tiers


def load_baseline(path: Path) -> DurationBaseline:
    """Read and validate a committed duration baseline JSON file (schema 1, 2 or 3)."""
    safe_path = _sanitise_identifier(path.as_posix())
    payload = json.loads(path.read_text(encoding="utf-8"))
    if not isinstance(payload, dict):
        raise ValueError(f"{safe_path}: baseline root must be a JSON object")
    version = payload.get("schema_version")
    if (
        not isinstance(version, int)
        or isinstance(version, bool)
        or version not in SCHEMA_REQUIRED_LANES
    ):
        supported = ", ".join(str(v) for v in SUPPORTED_BASELINE_SCHEMA_VERSIONS)
        raise ValueError(
            f"{safe_path}: unsupported baseline schema {version!r} "
            f"(expected one of {supported})"
        )
    raw_lanes, expected_lanes = _extract_raw_baseline_lanes(payload, version, safe_path)
    lanes = _parse_lane_baselines(
        raw_lanes,
        expected_lanes,
        safe_path,
        with_kinds=version == HARDWARE_KIND_BASELINE_SCHEMA_VERSION,
    )
    tiers = _parse_tiers(payload, version, safe_path)
    min_ref = _parse_positive_finite(
        payload.get("min_reference_seconds", DEFAULT_MIN_REFERENCE_SECONDS)
    )
    if min_ref is None:
        raise ValueError(
            f"{safe_path}: min_reference_seconds must be a finite positive number"
        )
    max_refs = payload.get("max_references_per_lane", DEFAULT_MAX_REFERENCES_PER_LANE)
    if not isinstance(max_refs, int) or isinstance(max_refs, bool) or max_refs < 1:
        raise ValueError(
            f"{safe_path}: max_references_per_lane must be a positive integer"
        )
    generated_from_runs = _parse_generated_from_runs(
        payload.get("generated_from_runs"), safe_path
    )
    for lane in lanes.values():
        for kind in lane.hardware_kinds.values():
            if not set(kind.generated_from_runs) <= set(generated_from_runs):
                raise ValueError(
                    f"{safe_path}: lane {lane.lane!r} hardware kind "
                    f"{_sanitise_filename(kind.kind)!r} lists runs missing from "
                    "the baseline's generated_from_runs"
                )
    return DurationBaseline(
        schema_version=version,
        phase=str(payload.get("phase", cost_markers.DEFAULT_PHASE)),
        min_reference_seconds=min_ref,
        max_references_per_lane=max_refs,
        generated_from_runs=generated_from_runs,
        lanes=lanes,
        tiers=tiers,
    )


def _select_reference_nodes(
    median_costs: dict[str, float],
    *,
    min_reference_seconds: float,
    max_references_per_lane: int,
) -> list[str]:
    """Select a shard-balanced set of reference tests deterministically.

    Every test costing at least ``PINNED_REFERENCE_SECONDS`` is a reference,
    whatever ``min_reference_seconds`` is, so the band of each test near or
    above the heavy edge is fixed by its baseline cost (``_test_factor``);
    otherwise a heavy test left out of the sample is placed by one run's
    measurement, and a run whose heavy band is faster than its light band would
    scale it as light and understate the lane (#2598). Up to
    ``max_references_per_lane`` of the other tests costing at least
    ``min_reference_seconds`` are added as a sample, whose size does not depend
    on how many tests are pinned. Ordering by SHA-256 of the node id spreads
    that sample uniformly across test files and across SHA-256 shards, so each
    shard is likely, though not certain, to keep enough unchanged reference
    tests even when a PR edits a large test file.
    """
    pinned = [
        node_id
        for node_id, cost in median_costs.items()
        if cost >= PINNED_REFERENCE_SECONDS
    ]
    pinned_set = set(pinned)
    sampled = [
        node_id
        for node_id, cost in median_costs.items()
        if cost >= min_reference_seconds and node_id not in pinned_set
    ]
    if not pinned and not sampled:
        raise ValueError(
            f"no tests met min_reference_seconds={min_reference_seconds:g}"
        )
    hashed = sorted(
        sampled,
        key=lambda node_id: hashlib.sha256(node_id.encode("utf-8")).hexdigest(),
    )
    return sorted(pinned + hashed[:max_references_per_lane])


def _check_measurement_validity(
    lane_artefacts: Sequence[ArtefactTests],
) -> tuple[str, dict[str, Any], str] | None:
    """Return a structured reason if any artefact contains non-finite or negative timings."""
    bad_sources: list[str] = []
    for artefact in lane_artefacts:
        has_bad_test = any(
            not _is_finite_nonneg(test.cpu_seconds)
            or not _is_finite_nonneg(test.wall_seconds)
            for test in artefact.tests
        )
        if artefact.invalid_measurement_count > 0 or has_bad_test:
            bad_sources.append(_sanitise_filename(artefact.source))
    if not bad_sources:
        return None
    return (
        "invalid_measurements",
        {"artefact_count": len(bad_sources)},
        f"invalid or non-finite CPU measurements in {len(bad_sources)} artefact(s)",
    )


def _check_session_completeness(
    lane_artefacts: Sequence[ArtefactTests],
) -> tuple[str, dict[str, Any], str] | None:
    """Return a structured reason if any artefact records an incomplete pytest session."""
    for artefact in lane_artefacts:
        safe_src = _sanitise_filename(artefact.source)
        if artefact.session_metadata_invalid:
            return (
                "invalid_session_metadata",
                {},
                f"malformed session metadata in {safe_src}",
            )
        if (
            artefact.exit_code is not None
            and artefact.exit_code not in _COMPLETE_EXIT_CODES
        ):
            return (
                "incomplete_session_exit_code",
                {"exit_code": artefact.exit_code},
                f"incomplete session in {safe_src} "
                f"(pytest exit_code={artefact.exit_code})",
            )
        if (
            artefact.collected_count is not None
            and artefact.collected_count > 0
            and artefact.recorded_outcome_count is not None
            and artefact.recorded_outcome_count < artefact.collected_count
        ):
            return (
                "incomplete_session_outcomes",
                {
                    "recorded_outcome_count": artefact.recorded_outcome_count,
                    "collected_count": artefact.collected_count,
                },
                f"incomplete session in {safe_src} "
                f"({artefact.recorded_outcome_count}/{artefact.collected_count} "
                "collected tests recorded)",
            )
    return None


def _check_shard_completeness(
    lane_artefacts: Sequence[ArtefactTests],
) -> tuple[str, dict[str, Any], str] | None:
    """Return a structured reason if sharded artefacts are missing shards or inconsistent."""
    specs = [
        (art.source, art.shard or parse_shard_from_name(art.source))
        for art in lane_artefacts
    ]
    sharded = [(src, spec) for src, spec in specs if spec is not None]
    if not sharded:
        return None
    if len(sharded) != len(specs):
        return (
            "mixed_sharded_and_unsharded",
            {},
            "mixed sharded and unsharded artefacts in lane",
        )
    invalid: list[tuple[str, int, int]] = []
    for src, (index, total) in sharded:
        if total < 1 or total > MAX_SHARD_TOTAL or not 1 <= index <= total:
            invalid.append((_sanitise_filename(src), index, total))
    if invalid:
        first_src, first_idx, first_total = invalid[0]
        return (
            "invalid_shard_id",
            {"invalid_count": len(invalid)},
            f"invalid shard identifier {first_idx}-of-{first_total} in {first_src}",
        )
    totals = {total for _, (_, total) in sharded}
    if len(totals) > 1:
        sorted_totals = sorted(totals)
        return (
            "inconsistent_shard_totals",
            {"totals": sorted_totals},
            f"inconsistent shard totals ({', '.join(str(t) for t in sorted_totals)})",
        )
    expected_total = next(iter(totals))
    present = {index for _, (index, _) in sharded}
    if len(present) != len(sharded):
        return (
            "duplicate_shard_id",
            {
                "artefact_count": len(sharded),
                "distinct_count": len(present),
                "expected_total": expected_total,
            },
            f"duplicate shard identifier(s) (found {len(sharded)} artefacts for "
            f"{len(present)} distinct of {expected_total})",
        )
    if len(present) != expected_total:
        missing_count = expected_total - len(present)
        missing_sample: list[int] = []
        for idx in range(1, expected_total + 1):
            if idx not in present:
                missing_sample.append(idx)
                if len(missing_sample) >= MAX_REPORTED_MISSING_SHARDS:
                    break
        missing_str = ", ".join(str(idx) for idx in missing_sample)
        if missing_count > len(missing_sample):
            missing_str += f", ... (+{missing_count - len(missing_sample)} more)"
        return (
            "missing_shards",
            {
                "expected_total": expected_total,
                "present_count": len(present),
                "missing_count": missing_count,
                "missing_shards": missing_sample,
            },
            f"incomplete shard set: missing shard(s) {missing_str} of "
            f"{expected_total} (found {len(present)}/{expected_total})",
        )
    return None


def _check_artefact_and_shard_completeness(
    lane_artefacts: Sequence[ArtefactTests],
) -> tuple[str, dict[str, Any], str] | None:
    """Return a structured reason if any artefact session or shard set is incomplete."""
    return _check_session_completeness(lane_artefacts) or _check_shard_completeness(
        lane_artefacts
    )


def _build_lane_baseline(
    lane: str,
    run_artefacts_list: list[list[ArtefactTests]],
    *,
    min_reference_seconds: float,
    max_references_per_lane: int,
    min_reference_matches: int = DEFAULT_MIN_REFERENCE_MATCHES,
) -> LaneBaseline:
    """Compute reference tests and median normalised total for one lane.

    Normalises each artefact or shard independently with ``_scale_artefact``
    before aggregating across shards, matching the evaluation estimator, so
    mixed-speed shards do not bias the committed lane total as long as each
    shard holds ``min_reference_matches`` references in each band
    (``band_factors``).
    """
    per_run_raw: list[dict[str, float]] = []
    for run_artefacts in run_artefacts_list:
        invalid = _check_measurement_validity(run_artefacts)
        if invalid is not None:
            raise ValueError(f"lane {lane!r}: {invalid[2]}")
        incomplete = _check_artefact_and_shard_completeness(run_artefacts)
        if incomplete is not None:
            raise ValueError(f"lane {lane!r}: {incomplete[2]}")
        deduped_raw = cost_markers.largest_per_node(
            test for art in run_artefacts for test in art.tests if test.measured
        )
        per_run_raw.append({test.node_id: test.cpu_seconds for test in deduped_raw})

    common_nodes = sorted(set.intersection(*(set(run) for run in per_run_raw)))
    if not common_nodes:
        raise ValueError(f"lane {lane!r} has no measured tests common to all runs")
    median_costs = {
        node_id: statistics.median(run[node_id] for run in per_run_raw)
        for node_id in common_nodes
    }
    selected = _select_reference_nodes(
        median_costs,
        min_reference_seconds=min_reference_seconds,
        max_references_per_lane=max_references_per_lane,
    )
    reference_tests = {node_id: round(median_costs[node_id], 4) for node_id in selected}
    provisional = LaneBaseline(
        lane=lane,
        total_cpu_seconds=1.0,
        measured_test_count=0,
        reference_tests=reference_tests,
    )

    scaled_totals: list[float] = []
    measured_counts: list[int] = []
    for run_artefacts in run_artefacts_list:
        run_node_map = cost_markers.build_normalised_node_map(
            (
                test.node_id
                for artefact in run_artefacts
                for test in artefact.tests
                if test.measured
            ),
            provisional.reference_tests.keys(),
        )
        scaled_run: list[ScaledTest] = []
        for artefact in run_artefacts:
            scale, scaled, _unmeasured = _scale_artefact(
                artefact,
                provisional,
                set(),
                min_reference_matches=min_reference_matches,
                node_map=run_node_map,
            )
            if scale.runner_factor is None:
                raise ValueError(
                    f"lane {lane!r}: too few reference matches in "
                    f"{_sanitise_filename(artefact.source)} "
                    f"({scale.matched_references}/{min_reference_matches})"
                )
            scaled_run.extend(scaled)
        deduped_scaled = _dedupe_scaled(scaled_run)
        run_total = sum(item.scaled_cpu_seconds for item in deduped_scaled)
        if not _is_finite_positive(run_total):
            raise ValueError(
                f"lane {lane!r}: aggregated normalised CPU total is non-finite or non-positive"
            )
        scaled_totals.append(run_total)
        measured_counts.append(len(deduped_scaled))

    median_total = round(statistics.median(scaled_totals), 2)
    if not _is_finite_positive(median_total) or any(
        not _is_finite_positive(val) for val in reference_tests.values()
    ):
        raise ValueError(
            f"lane {lane!r}: computed baseline contains non-finite or non-positive values"
        )
    return LaneBaseline(
        lane=lane,
        total_cpu_seconds=median_total,
        measured_test_count=int(round(statistics.median(measured_counts))),
        reference_tests=reference_tests,
    )


def _lane_kind(lane_artefacts: Sequence[ArtefactTests]) -> tuple[str | None, str]:
    """Return the one hardware kind every artefact of a lane ran on.

    Returns ``(kind, "")`` when every artefact (shard) reports the same kind,
    and ``(None, reason)`` otherwise: an artefact without a kind, or shards
    that ran on different kinds, give the lane no kind of its own.
    """
    kinds = {artefact.hardware_kind for artefact in lane_artefacts}
    if None in kinds:
        return None, "an artefact records no hardware kind"
    if len(kinds) != 1:
        return None, f"its artefacts ran on {len(kinds)} different hardware kinds"
    return next(iter(kinds)), ""


def _kind_factor(
    artefact: ArtefactTests,
    kind_refs: Mapping[str, float],
    changed_files: set[str],
    *,
    min_reference_matches: int,
    node_map: Mapping[str, str],
) -> tuple[float | None, int]:
    """Return one median ratio of an artefact's unchanged references to a kind's costs.

    References in ``changed_files`` are left out, as in ``_scale_artefact``.
    The factor is ``None`` when fewer than ``min_reference_matches`` ratios
    remain or the median is not finite and positive.
    """
    ratios: list[float] = []
    for test in artefact.tests:
        if not test.measured:
            continue
        base_key = node_map.get(test.node_id)
        base_cpu = kind_refs.get(base_key) if base_key is not None else None
        if not _is_finite_positive(base_cpu) or not _is_finite_positive(
            test.cpu_seconds
        ):
            continue
        if cost_markers.node_file(test.node_id) in changed_files:
            continue
        ratio = test.cpu_seconds / base_cpu
        if _is_finite_positive(ratio):
            ratios.append(ratio)
    if len(ratios) < min_reference_matches:
        return None, len(ratios)
    factor = statistics.median(ratios)
    return (factor if _is_finite_positive(factor) else None), len(ratios)


def _kind_scaled_tests(
    lane_artefacts: Sequence[ArtefactTests],
    kind_refs: Mapping[str, float],
    changed_files: set[str],
    *,
    min_reference_matches: int,
    node_map: Mapping[str, str],
) -> tuple[dict[str, float] | None, tuple[ArtefactScale, ...], str]:
    """Scale each artefact by its kind factor, keeping the largest cost per test.

    Returns the kind-scaled cost per test (``None`` when an artefact has no
    factor), the per-artefact factors, and the reason for a ``None``.
    """
    scales: list[ArtefactScale] = []
    best: dict[str, float] = {}
    for artefact in lane_artefacts:
        factor, matched = _kind_factor(
            artefact,
            kind_refs,
            changed_files,
            min_reference_matches=min_reference_matches,
            node_map=node_map,
        )
        measured = [test for test in artefact.tests if test.measured]
        scales.append(
            ArtefactScale(
                source=artefact.source,
                lane=artefact.lane,
                measured_count=len(measured),
                matched_references=matched,
                runner_factor=factor,
            )
        )
        if factor is None:
            return (
                None,
                tuple(scales),
                f"too few unchanged kind references in "
                f"{_sanitise_filename(artefact.source)} "
                f"({matched}/{min_reference_matches})",
            )
        for test in measured:
            scaled = test.cpu_seconds / factor
            if scaled > best.get(test.node_id, -1.0):
                best[test.node_id] = scaled
    return best, tuple(scales), ""


def _kind_lane_total(
    lane_artefacts: Sequence[ArtefactTests],
    kind_refs: Mapping[str, float],
    changed_files: set[str],
    *,
    min_reference_matches: int,
    node_map: Mapping[str, str],
) -> tuple[float | None, tuple[ArtefactScale, ...], str]:
    """Return the kind-scaled lane total, counting each test once.

    Returns the total (``None`` when an artefact has no factor or the sum is
    not finite), the per-artefact factors, and the reason for a ``None``.
    """
    best, scales, problem = _kind_scaled_tests(
        lane_artefacts,
        kind_refs,
        changed_files,
        min_reference_matches=min_reference_matches,
        node_map=node_map,
    )
    if best is None:
        return None, scales, problem
    total = sum(best.values())
    if not _is_finite_positive(total):
        return None, scales, "kind-scaled lane total is not finite and positive"
    return total, scales, ""


def _newest_suite_total(
    scaled_runs: Sequence[Mapping[str, float]],
    stamps: Sequence[datetime],
    labels: Sequence[str],
) -> tuple[float, int]:
    """Return the median of the runs' kind-scaled totals over the newest suite.

    The newest run is the one with the latest stamp, ties going to the
    greater run label.  Each run's total is summed over the newest run's
    tests; a test the run did not have counts at its median kind-scaled cost
    over the runs that did, and a test the newest run no longer has is left
    out.  Also returns how many tests the newest run has.
    """
    newest_index = max(range(len(scaled_runs)), key=lambda i: (stamps[i], labels[i]))
    newest = scaled_runs[newest_index]
    fill = {
        node: statistics.median(run[node] for run in scaled_runs if node in run)
        for node in newest
    }
    totals = [sum(run.get(node, fill[node]) for node in newest) for run in scaled_runs]
    return round(statistics.median(totals), 2), len(newest)


def _build_kind_baselines(
    lane: str,
    lane_baseline: LaneBaseline,
    run_artefacts_list: Sequence[Sequence[ArtefactTests]],
    run_labels: Sequence[str],
    *,
    min_kind_runs: int,
    min_reference_matches: int,
) -> dict[str, KindBaseline]:
    """Build a ``KindBaseline`` for each kind at least ``min_kind_runs`` runs ran on.

    A run counts towards a kind only when every artefact of the lane reported
    that kind (``_lane_kind``).  The kind's reference costs are the median raw
    costs of the lane's reference tests over those runs.  Its lane total
    follows the suite as it stands in the newest of those runs
    (``_newest_suite_total``).  A run's time is the latest ``generated_at``
    among its artefacts of the lane; the build fails only when none of a
    source run's artefacts carries a valid one.  A total over each run's own
    tests would sit on the suite of the middle of the window and read a grown
    suite as a slowdown (#2675).
    """
    groups: dict[str, list[int]] = {}
    for index, run_artefacts in enumerate(run_artefacts_list):
        kind, _reason = _lane_kind(run_artefacts)
        if kind is not None:
            groups.setdefault(kind, []).append(index)
    kinds: dict[str, KindBaseline] = {}
    for kind in sorted(groups):
        members = groups[kind]
        if len(members) < min_kind_runs:
            continue
        safe_kind = _sanitise_filename(kind)
        raw_runs = [
            {
                test.node_id: test.cpu_seconds
                for test in cost_markers.largest_per_node(
                    test
                    for art in run_artefacts_list[index]
                    for test in art.tests
                    if test.measured
                )
            }
            for index in members
        ]
        refs: dict[str, float] = {}
        for node_id in lane_baseline.reference_tests:
            values = [run[node_id] for run in raw_runs if node_id in run]
            if len(values) != len(raw_runs):
                continue
            cost = round(statistics.median(values), 4)
            if _is_finite_positive(cost):
                refs[node_id] = cost
        if not refs:
            raise ValueError(
                f"lane {lane!r}, hardware kind {safe_kind!r}: no reference test "
                "has a positive cost in every source run"
            )
        stamps = [
            max((a.generated_at for a in run_artefacts_list[index] if a.generated_at),
                default=None)
            for index in members
        ]
        if any(stamp is None for stamp in stamps):
            raise ValueError(
                f"lane {lane!r}, hardware kind {safe_kind!r}: a source run has "
                "no artefact with a valid generated_at, so the newest run cannot "
                "be found"
            )
        scaled_runs: list[dict[str, float]] = []
        for index in members:
            run_artefacts = run_artefacts_list[index]
            node_map = cost_markers.build_normalised_node_map(
                (
                    test.node_id
                    for art in run_artefacts
                    for test in art.tests
                    if test.measured
                ),
                refs.keys(),
            )
            best, _scales, problem = _kind_scaled_tests(
                run_artefacts,
                refs,
                set(),
                min_reference_matches=min_reference_matches,
                node_map=node_map,
            )
            if best is None:
                raise ValueError(
                    f"lane {lane!r}, hardware kind {safe_kind!r}: {problem}"
                )
            scaled_runs.append(best)
        kind_total, kind_count = _newest_suite_total(
            scaled_runs, stamps, [run_labels[index] for index in members]
        )
        if not _is_finite_positive(kind_total):
            raise ValueError(
                f"lane {lane!r}, hardware kind {safe_kind!r}: lane total is not "
                "finite and positive"
            )
        kinds[kind] = KindBaseline(
            kind=kind,
            total_cpu_seconds=kind_total,
            reference_tests=refs,
            generated_from_runs=tuple(sorted(run_labels[index] for index in members)),
            measured_test_count=kind_count,
        )
    return kinds


def _build_cohort_lanes(
    run_paths: Sequence[Path],
    *,
    required_lanes: tuple[str, ...],
    phase: str,
    min_reference_seconds: float,
    max_references_per_lane: int,
    min_reference_matches: int,
    min_kind_runs: int | None = None,
) -> tuple[tuple[str, ...], dict[str, LaneBaseline]]:
    """Load run directories and build validated lane baselines for one cohort.

    With ``min_kind_runs`` set (schema 3), each lane also gets its hardware
    kinds (``_build_kind_baselines``).
    """
    if not run_paths:
        raise ValueError("at least one run directory is required to build a baseline")
    per_lane_runs: dict[str, list[list[ArtefactTests]]] = {
        lane: [] for lane in required_lanes
    }
    run_labels: list[str] = []

    for run_path in run_paths:
        run_label = _sanitise_filename(run_path.name)
        if run_path.name in run_labels:
            raise ValueError(
                f"two run directories are both named {run_label!r}; each run is "
                "recorded by its directory name, so the names must be unique"
            )
        run_labels.append(run_path.name)
        artefacts = load_artefacts(
            [run_path], phase=phase, allowed_lanes=required_lanes
        )
        by_lane: dict[str, list[ArtefactTests]] = {lane: [] for lane in required_lanes}
        for artefact in artefacts:
            if artefact.lane in by_lane:
                by_lane[artefact.lane].append(artefact)
        missing_lanes = [
            lane
            for lane in required_lanes
            if not any(test.measured for art in by_lane[lane] for test in art.tests)
        ]
        if missing_lanes:
            raise ValueError(
                f"run {run_label!r} is missing measured artefacts for required "
                f"lane(s): {', '.join(missing_lanes)}"
            )
        for lane in required_lanes:
            per_lane_runs[lane].append(by_lane[lane])

    lane_baselines = {
        lane: _build_lane_baseline(
            lane,
            per_lane_runs[lane],
            min_reference_seconds=min_reference_seconds,
            max_references_per_lane=max_references_per_lane,
            min_reference_matches=min_reference_matches,
        )
        for lane in required_lanes
    }
    if min_kind_runs is not None:
        for lane in required_lanes:
            lane_baselines[lane] = replace(
                lane_baselines[lane],
                hardware_kinds=_build_kind_baselines(
                    lane,
                    lane_baselines[lane],
                    per_lane_runs[lane],
                    run_labels,
                    min_kind_runs=min_kind_runs,
                    min_reference_matches=min_reference_matches,
                ),
            )
    return tuple(sorted(run_labels)), lane_baselines


def build_baseline(
    run_paths: Sequence[Path],
    *,
    phase: str = cost_markers.DEFAULT_PHASE,
    min_reference_seconds: float = DEFAULT_MIN_REFERENCE_SECONDS,
    max_references_per_lane: int = DEFAULT_MAX_REFERENCES_PER_LANE,
    min_reference_matches: int = DEFAULT_MIN_REFERENCE_MATCHES,
    schema_version: int = BASELINE_SCHEMA_VERSION,
    tier_run_paths: Mapping[str, Sequence[Path]] | None = None,
    min_kind_runs: int = DEFAULT_MIN_KIND_RUNS,
) -> DurationBaseline:
    """Build a duration baseline from one or more run artefact directories.

    Each entry in ``run_paths`` represents one CI run and must provide
    complete, measured artefacts for every lane required by ``schema_version``
    (schema 1: ``api`` and ``physics``; schema 2: ``tooling``, ``unit``,
    ``native``, and ``physics``). Optional ``tier_run_paths`` (schema 2 only)
    builds stratified cohorts under ``tiers`` (such as nightly ``all``). Only
    the basename of each directory is recorded in ``generated_from_runs`` so
    local filesystem paths never enter the committed baseline. Schema 3 also
    stores, per lane, each hardware kind that at least ``min_kind_runs`` of
    ``run_paths`` ran on; stratified tiers get no kinds.
    """
    if (
        not isinstance(schema_version, int)
        or isinstance(schema_version, bool)
        or schema_version not in SCHEMA_REQUIRED_LANES
    ):
        supported = ", ".join(str(v) for v in SUPPORTED_BASELINE_SCHEMA_VERSIONS)
        raise ValueError(
            f"unsupported baseline schema {schema_version!r} "
            f"(expected one of {supported})"
        )
    if not _is_finite_positive(min_reference_seconds):
        raise ValueError("min_reference_seconds must be a finite positive number")
    if max_references_per_lane < 1:
        raise ValueError("max_references_per_lane must be at least 1")
    if min_reference_matches < 1:
        raise ValueError("min_reference_matches must be at least 1")
    if (
        not isinstance(min_kind_runs, int)
        or isinstance(min_kind_runs, bool)
        or min_kind_runs < 1
    ):
        raise ValueError("min_kind_runs must be an integer of at least 1")
    if tier_run_paths:
        if schema_version not in MULTI_AXIS_SCHEMA_VERSIONS:
            raise ValueError(
                f"stratified tier_run_paths require baseline schema "
                f"{MULTI_AXIS_BASELINE_SCHEMA_VERSION} or "
                f"{HARDWARE_KIND_BASELINE_SCHEMA_VERSION}"
            )
        for tier_name in sorted(tier_run_paths):
            if tier_name not in STRATIFIED_TIER_KEYS:
                raise ValueError(
                    f"unsupported stratified tier {tier_name!r}; "
                    f"expected subset of {STRATIFIED_TIER_KEYS}"
                )
            if not tier_run_paths[tier_name]:
                raise ValueError(
                    f"at least one run directory is required for stratified tier {tier_name!r}"
                )

    required_lanes = SCHEMA_REQUIRED_LANES[schema_version]
    run_labels, lane_baselines = _build_cohort_lanes(
        run_paths,
        required_lanes=required_lanes,
        phase=phase,
        min_reference_seconds=min_reference_seconds,
        max_references_per_lane=max_references_per_lane,
        min_reference_matches=min_reference_matches,
        min_kind_runs=(
            min_kind_runs
            if schema_version == HARDWARE_KIND_BASELINE_SCHEMA_VERSION
            else None
        ),
    )

    tiers: dict[str, TierBaseline] = {}
    if tier_run_paths:
        for tier_name in sorted(tier_run_paths):
            tier_labels, tier_lanes = _build_cohort_lanes(
                tier_run_paths[tier_name],
                required_lanes=required_lanes,
                phase=phase,
                min_reference_seconds=min_reference_seconds,
                max_references_per_lane=max_references_per_lane,
                min_reference_matches=min_reference_matches,
            )
            tiers[tier_name] = TierBaseline(
                tier=tier_name,
                generated_from_runs=tier_labels,
                lanes=tier_lanes,
            )

    return DurationBaseline(
        schema_version=schema_version,
        phase=phase,
        min_reference_seconds=min_reference_seconds,
        max_references_per_lane=max_references_per_lane,
        generated_from_runs=run_labels,
        lanes=lane_baselines,
        tiers=tiers,
    )


def _lanes_to_dict(
    lanes: Mapping[str, LaneBaseline], *, with_kinds: bool = False
) -> dict[str, Any]:
    """Serialise a mapping of ``LaneBaseline`` entries deterministically."""
    out: dict[str, Any] = {}
    for lane, lane_base in lanes.items():
        entry: dict[str, Any] = {
            "total_cpu_seconds": lane_base.total_cpu_seconds,
            "measured_test_count": lane_base.measured_test_count,
            "reference_tests": dict(sorted(lane_base.reference_tests.items())),
        }
        if with_kinds:
            entry["hardware_kinds"] = {
                kind: {
                    "source_run_count": kind_base.source_run_count,
                    "total_cpu_seconds": kind_base.total_cpu_seconds,
                    "measured_test_count": kind_base.measured_test_count,
                    "generated_from_runs": list(kind_base.generated_from_runs),
                    "reference_tests": dict(sorted(kind_base.reference_tests.items())),
                }
                for kind, kind_base in sorted(lane_base.hardware_kinds.items())
            }
        out[lane] = entry
    return out


def baseline_to_dict(baseline: DurationBaseline) -> dict[str, Any]:
    """Serialise a ``DurationBaseline`` to a deterministic JSON dictionary."""
    schema_flag = (
        f" --baseline-schema {baseline.schema_version}"
        if baseline.schema_version != BASELINE_SCHEMA_VERSION
        else ""
    )
    tier_flag = (
        " --all-tier-runs <nightly_run_dirs...>" if "all" in baseline.tiers else ""
    )
    payload: dict[str, Any] = {
        "schema_version": baseline.schema_version,
        "description": (
            "Runner-normalised Linux cp312 call-phase CPU baseline for the "
            "Gate G6 CI test-duration guard. Regenerate with: "
            f"python scripts/lint/check_test_duration.py --write-baseline"
            f"{schema_flag} <run_dirs...>{tier_flag}"
        ),
        "phase": baseline.phase,
        "metric": "cpu_seconds",
        "min_reference_seconds": baseline.min_reference_seconds,
        "max_references_per_lane": baseline.max_references_per_lane,
        "generated_from_runs": list(baseline.generated_from_runs),
        "lanes": _lanes_to_dict(
            baseline.lanes,
            with_kinds=(
                baseline.schema_version == HARDWARE_KIND_BASELINE_SCHEMA_VERSION
            ),
        ),
    }
    if baseline.tiers:
        payload["tiers"] = {
            tier_name: {
                "generated_from_runs": list(tier_base.generated_from_runs),
                "lanes": _lanes_to_dict(tier_base.lanes),
            }
            for tier_name, tier_base in sorted(baseline.tiers.items())
        }
    return payload


def write_baseline(baseline: DurationBaseline, path: Path) -> None:
    """Write ``baseline`` as UTF-8, ASCII-only formatted JSON."""
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(
        json.dumps(
            baseline_to_dict(baseline),
            indent=2,
            ensure_ascii=True,
            allow_nan=False,
        )
        + "\n",
        encoding="utf-8",
    )


def band_factors(
    ratios: Sequence[tuple[float, float]], *, min_reference_matches: int
) -> tuple[float, float, float]:
    """Return the overall, light-band and heavy-band runner factors.

    Parameters
    ----------
    ratios : Sequence[tuple[float, float]]
        ``(measured / baseline, baseline CPU seconds)`` for each unchanged
        reference test matched in the artefact; must not be empty.
    min_reference_matches : int
        Fewest references a band needs for its own median; a smaller band
        falls back to the overall median.

    Returns
    -------
    tuple[float, float, float]
        Median ratio over all references, over references under
        ``HEAVY_REFERENCE_SECONDS`` of baseline CPU, and over the rest.

    Notes
    -----
    Hosted runners do not slow every test equally: on the slower runner type the
    few heavy tests (subprocess launches, whole-tree scans) slow down about 13%
    more than the many light ones. One median follows the light majority and
    leaves that extra cost in the lane total, which reads as a regression with no
    code change. A median per band normalises each kind of test by its own
    kind; one heavy test that slows down shifts its band's median by at most
    one order statistic instead of dragging the factor with it as a weighted
    mean would.

    The fallback is per band and loses the correction for that band: an
    artefact (typically one shard of a sharded lane) holding fewer than
    ``min_reference_matches`` heavy references scales its heavy tests by its
    overall median, as the single-median estimator before #2580 did, and reads
    high on a runner whose heavy tests lag its light ones. Its light band keeps
    its own median only if it has ``min_reference_matches`` light references
    itself; otherwise both bands use the overall median. Heavy references are
    not pooled across shards: shards run on different runners and the heavy
    lag differs by runner type, so a pooled factor would be unreliable.
    Every test of ``PINNED_REFERENCE_SECONDS`` or more is a reference, which
    makes the heavy band of each shard much larger than the sample alone did;
    references in files a pull request changes are still left out of the
    ratios, so the fallback stays possible.
    """
    overall = statistics.median(ratio for ratio, _ in ratios)
    light = [ratio for ratio, base in ratios if base < HEAVY_REFERENCE_SECONDS]
    heavy = [ratio for ratio, base in ratios if base >= HEAVY_REFERENCE_SECONDS]
    light_factor = (
        statistics.median(light) if len(light) >= min_reference_matches else overall
    )
    heavy_factor = (
        statistics.median(heavy) if len(heavy) >= min_reference_matches else overall
    )
    return overall, light_factor, heavy_factor


def _test_factor(
    test: cost_markers.TestCost,
    reference_cpu: float | None,
    light_factor: float,
    heavy_factor: float,
) -> float:
    """Return the band factor that scales ``test``.

    ``reference_cpu`` is the baseline cost of the test's reference entry
    (matched by normalised node id), or ``None`` when it is not a reference.
    A matched reference is placed by its stored baseline cost, the band its
    own ratio was counted in. Every test measured in every baseline source run
    with a median cost of ``PINNED_REFERENCE_SECONDS`` or more is a reference
    (``_select_reference_nodes``).

    Any other test (new since the baseline, cheaper than that margin then, or
    missing from a source run) is placed as heavy when its measured cost divided
    by the larger band factor reaches ``HEAVY_REFERENCE_SECONDS``, and as light
    otherwise. A test that cost under ``PINNED_REFERENCE_SECONDS`` at baseline
    therefore switches to heavy only after running at least 25% slower than
    its band. A heavy test is placed as heavy whenever the heavy band runs no
    faster than the light one; when it runs faster, one just above the edge
    may be scaled as light, which understates its cost rather than inventing
    a regression.
    """
    base_cpu = reference_cpu
    if base_cpu is None:
        base_cpu = test.cpu_seconds / max(light_factor, heavy_factor)
    return heavy_factor if base_cpu >= HEAVY_REFERENCE_SECONDS else light_factor


def _scale_artefact(
    artefact: ArtefactTests,
    lane_baseline: LaneBaseline,
    changed_files: set[str],
    *,
    min_reference_matches: int,
    node_map: Mapping[str, str] | None = None,
) -> tuple[ArtefactScale, list[ScaledTest], int]:
    """Normalise one artefact against unchanged reference tests in ``lane_baseline``."""
    measured = [test for test in artefact.tests if test.measured]
    unmeasured = len(artefact.tests) - len(measured)

    if node_map is None:
        node_map = cost_markers.build_normalised_node_map(
            (test.node_id for test in measured),
            lane_baseline.reference_tests.keys(),
        )

    ratios: list[tuple[float, float]] = []
    for test in measured:
        base_key = node_map.get(test.node_id)
        base_cpu = (
            lane_baseline.reference_tests.get(base_key)
            if base_key is not None
            else None
        )
        if not _is_finite_positive(base_cpu) or not _is_finite_positive(
            test.cpu_seconds
        ):
            continue
        if cost_markers.node_file(test.node_id) in changed_files:
            continue
        ratio = test.cpu_seconds / base_cpu
        if _is_finite_positive(ratio):
            ratios.append((ratio, base_cpu))

    if len(ratios) < min_reference_matches:
        scale = ArtefactScale(
            source=artefact.source,
            lane=artefact.lane,
            measured_count=len(measured),
            matched_references=len(ratios),
            runner_factor=None,
        )
        return scale, [], unmeasured

    factor, light_factor, heavy_factor = band_factors(
        ratios, min_reference_matches=min_reference_matches
    )
    if not all(
        _is_finite_positive(value) for value in (factor, light_factor, heavy_factor)
    ):
        scale = ArtefactScale(
            source=artefact.source,
            lane=artefact.lane,
            measured_count=len(measured),
            matched_references=len(ratios),
            runner_factor=None,
        )
        return scale, [], unmeasured

    scaled: list[ScaledTest] = []
    for test in measured:
        if not _is_finite_nonneg(test.cpu_seconds):
            scale = ArtefactScale(
                source=artefact.source,
                lane=artefact.lane,
                measured_count=len(measured),
                matched_references=len(ratios),
                runner_factor=None,
            )
            return scale, [], unmeasured
        base_key = node_map.get(test.node_id)
        reference_cpu = (
            lane_baseline.reference_tests.get(base_key)
            if base_key is not None
            else None
        )
        test_factor = _test_factor(test, reference_cpu, light_factor, heavy_factor)
        scaled_cpu = test.cpu_seconds / test_factor
        if not _is_finite_nonneg(scaled_cpu):
            scale = ArtefactScale(
                source=artefact.source,
                lane=artefact.lane,
                measured_count=len(measured),
                matched_references=len(ratios),
                runner_factor=None,
            )
            return scale, [], unmeasured
        scaled.append(
            ScaledTest(
                test=test,
                lane=artefact.lane,
                runner_factor=test_factor,
                scaled_cpu_seconds=scaled_cpu,
            )
        )
    scale = ArtefactScale(
        source=artefact.source,
        lane=artefact.lane,
        measured_count=len(measured),
        matched_references=len(ratios),
        runner_factor=factor,
    )
    return scale, scaled, unmeasured


def _dedupe_scaled(scaled_tests: Iterable[ScaledTest]) -> list[ScaledTest]:
    """Keep one scaled measurement per node id: the largest scaled CPU cost."""
    best: dict[str, ScaledTest] = {}
    for item in scaled_tests:
        current = best.get(item.test.node_id)
        if current is None or item.scaled_cpu_seconds > current.scaled_cpu_seconds:
            best[item.test.node_id] = item
    return [best[node_id] for node_id in sorted(best)]


def _lane_failure(
    lane: str,
    *,
    status: str,
    baseline_total: float,
    raw_total: float,
    measured_count: int,
    unmeasured_count: int,
    reason: str,
    reason_code: str,
    reason_details: dict[str, Any],
    artefacts: tuple[ArtefactScale, ...] = (),
) -> LaneResult:
    """Build a fail-closed ``missing`` or ``unavailable`` ``LaneResult``."""
    return LaneResult(
        lane=lane,
        status=status,
        baseline_total_seconds=baseline_total,
        raw_total_seconds=raw_total,
        scaled_total_seconds=None,
        delta_ratio=None,
        regressed=False,
        measured_count=measured_count,
        unmeasured_count=unmeasured_count,
        artefacts=artefacts,
        reason=reason,
        reason_code=reason_code,
        reason_details=reason_details,
    )


def _check_lane_preconditions(
    lane: str,
    lane_artefacts: list[ArtefactTests],
    lane_baseline: LaneBaseline,
) -> LaneResult | None:
    """Validate baseline finiteness, artefact presence, and measurement validity."""
    if not _is_finite_positive(lane_baseline.total_cpu_seconds):
        return _lane_failure(
            lane,
            status="unavailable",
            baseline_total=0.0,
            raw_total=0.0,
            measured_count=0,
            unmeasured_count=0,
            reason="invalid or non-finite baseline values",
            reason_code="invalid_baseline",
            reason_details={},
        )
    if not lane_artefacts:
        return _lane_failure(
            lane,
            status="missing",
            baseline_total=lane_baseline.total_cpu_seconds,
            raw_total=0.0,
            measured_count=0,
            unmeasured_count=0,
            reason="no metrics artefacts found for lane",
            reason_code="no_artefacts",
            reason_details={},
        )
    invalid_measurements = _check_measurement_validity(lane_artefacts)
    if invalid_measurements is None:
        return None
    code, details, reason = invalid_measurements
    valid_raw: dict[str, float] = {}
    unmeasured_total = 0
    for artefact in lane_artefacts:
        for test in artefact.tests:
            if test.measured and _is_finite_nonneg(test.cpu_seconds):
                prev = valid_raw.get(test.node_id)
                if prev is None or test.cpu_seconds > prev:
                    valid_raw[test.node_id] = test.cpu_seconds
            elif not test.measured:
                unmeasured_total += 1
    raw_sum = sum(valid_raw.values())
    return _lane_failure(
        lane,
        status="unavailable",
        baseline_total=lane_baseline.total_cpu_seconds,
        raw_total=raw_sum if math.isfinite(raw_sum) else 0.0,
        measured_count=len(valid_raw),
        unmeasured_count=unmeasured_total,
        reason=reason,
        reason_code=code,
        reason_details=details,
    )


def _collect_raw_lane_totals(
    lane_artefacts: Sequence[ArtefactTests],
) -> tuple[float, int, int]:
    """Deduplicate raw call CPU by node ID and return ``(raw_total, measured, unmeasured)``."""
    raw_by_node: dict[str, float] = {}
    unmeasured_total = 0
    for artefact in lane_artefacts:
        for test in artefact.tests:
            if test.measured:
                prev = raw_by_node.get(test.node_id)
                if prev is None or test.cpu_seconds > prev:
                    raw_by_node[test.node_id] = test.cpu_seconds
            else:
                unmeasured_total += 1
    return sum(raw_by_node.values()), len(raw_by_node), unmeasured_total


def _check_lane_raw_and_completeness(
    lane: str,
    lane_artefacts: Sequence[ArtefactTests],
    lane_baseline: LaneBaseline,
    *,
    raw_total: float,
    measured_count: int,
    unmeasured_count: int,
    artefacts: tuple[ArtefactScale, ...] = (),
) -> LaneResult | None:
    """Validate raw total finiteness and session/shard completeness."""
    if not _is_finite_nonneg(raw_total):
        return _lane_failure(
            lane,
            status="unavailable",
            baseline_total=lane_baseline.total_cpu_seconds,
            raw_total=0.0,
            measured_count=measured_count,
            unmeasured_count=unmeasured_count,
            reason="invalid or non-finite CPU measurements in lane total",
            reason_code="invalid_measurements",
            reason_details={"artefact_count": len(lane_artefacts)},
            artefacts=artefacts,
        )
    incomplete = _check_artefact_and_shard_completeness(lane_artefacts)
    if incomplete is None:
        return None
    code, details, reason = incomplete
    return _lane_failure(
        lane,
        status="unavailable",
        baseline_total=lane_baseline.total_cpu_seconds,
        raw_total=raw_total,
        measured_count=measured_count,
        unmeasured_count=unmeasured_count,
        reason=reason,
        reason_code=code,
        reason_details=details,
        artefacts=artefacts,
    )


def _evaluate_lane(
    lane: str,
    lane_artefacts: list[ArtefactTests],
    lane_baseline: LaneBaseline,
    changed_files: set[str],
    *,
    max_regression: float,
    min_reference_matches: int,
    min_coverage_ratio: float,
    min_kind_runs: int = DEFAULT_MIN_KIND_RUNS,
) -> tuple[LaneResult, list[ScaledTest]]:
    """Normalise every artefact in ``lane``, aggregate across shards, and judge total.

    A lane the two-band estimator can judge is then compared with its own
    hardware kind where it qualifies (``_compare_with_kind``).
    """
    precondition_failure = _check_lane_preconditions(
        lane, lane_artefacts, lane_baseline
    )
    if precondition_failure is not None:
        return precondition_failure, []

    lane_node_map = cost_markers.build_normalised_node_map(
        (
            test.node_id
            for artefact in lane_artefacts
            for test in artefact.tests
            if test.measured
        ),
        lane_baseline.reference_tests.keys(),
    )

    artefact_scales: list[ArtefactScale] = []
    scaled_all: list[ScaledTest] = []
    for artefact in lane_artefacts:
        scale, scaled, _unmeasured = _scale_artefact(
            artefact,
            lane_baseline,
            changed_files,
            min_reference_matches=min_reference_matches,
            node_map=lane_node_map,
        )
        artefact_scales.append(scale)
        scaled_all.extend(scaled)

    raw_total, measured_count, unmeasured_total = _collect_raw_lane_totals(
        lane_artefacts
    )
    completeness_failure = _check_lane_raw_and_completeness(
        lane,
        lane_artefacts,
        lane_baseline,
        raw_total=raw_total,
        measured_count=measured_count,
        unmeasured_count=unmeasured_total,
        artefacts=tuple(artefact_scales),
    )
    if completeness_failure is not None:
        scaled_partial = (
            []
            if completeness_failure.reason_code == "invalid_measurements"
            else _dedupe_scaled(scaled_all)
        )
        return completeness_failure, scaled_partial

    if (
        lane_baseline.measured_test_count > 0
        and min_coverage_ratio > 0.0
        and measured_count < lane_baseline.measured_test_count * min_coverage_ratio
    ):
        pct = round(min_coverage_ratio * 100.0, 2)
        return (
            LaneResult(
                lane=lane,
                status="unavailable",
                baseline_total_seconds=lane_baseline.total_cpu_seconds,
                raw_total_seconds=raw_total,
                scaled_total_seconds=None,
                delta_ratio=None,
                regressed=False,
                measured_count=measured_count,
                unmeasured_count=unmeasured_total,
                artefacts=tuple(artefact_scales),
                reason=(
                    f"incomplete lane coverage: {measured_count} measured tests is "
                    f"below {min_coverage_ratio * 100:g}% of baseline "
                    f"({lane_baseline.measured_test_count})"
                ),
                reason_code="low_coverage",
                reason_details={
                    "measured_count": measured_count,
                    "baseline_measured_count": lane_baseline.measured_test_count,
                    "min_coverage_percent": pct,
                },
            ),
            _dedupe_scaled(scaled_all),
        )

    missing_factors = [art for art in artefact_scales if art.runner_factor is None]
    if missing_factors:
        detail = ", ".join(
            f"{_sanitise_filename(art.source)} "
            f"({art.matched_references}/{min_reference_matches})"
            for art in missing_factors
        )
        return (
            LaneResult(
                lane=lane,
                status="unavailable",
                baseline_total_seconds=lane_baseline.total_cpu_seconds,
                raw_total_seconds=raw_total,
                scaled_total_seconds=None,
                delta_ratio=None,
                regressed=False,
                measured_count=measured_count,
                unmeasured_count=unmeasured_total,
                artefacts=tuple(artefact_scales),
                reason=f"too few unchanged reference matches in {detail}",
                reason_code="insufficient_references",
                reason_details={
                    "artefact_count": len(missing_factors),
                    "min_reference_matches": min_reference_matches,
                },
            ),
            _dedupe_scaled(scaled_all),
        )

    deduped = _dedupe_scaled(scaled_all)
    scaled_total = sum(item.scaled_cpu_seconds for item in deduped)
    if not _is_finite_nonneg(scaled_total):
        return (
            LaneResult(
                lane=lane,
                status="unavailable",
                baseline_total_seconds=lane_baseline.total_cpu_seconds,
                raw_total_seconds=raw_total,
                scaled_total_seconds=None,
                delta_ratio=None,
                regressed=False,
                measured_count=measured_count,
                unmeasured_count=unmeasured_total,
                artefacts=tuple(artefact_scales),
                reason="invalid or non-finite scaled CPU total",
                reason_code="invalid_measurements",
                reason_details={"artefact_count": len(lane_artefacts)},
            ),
            [],
        )
    delta_ratio = (
        scaled_total - lane_baseline.total_cpu_seconds
    ) / lane_baseline.total_cpu_seconds
    if not (math.isfinite(delta_ratio) and math.isfinite(delta_ratio * 100.0)):
        return (
            LaneResult(
                lane=lane,
                status="unavailable",
                baseline_total_seconds=lane_baseline.total_cpu_seconds,
                raw_total_seconds=raw_total,
                scaled_total_seconds=None,
                delta_ratio=None,
                regressed=False,
                measured_count=measured_count,
                unmeasured_count=unmeasured_total,
                artefacts=tuple(artefact_scales),
                reason="invalid or non-finite lane delta ratio",
                reason_code="invalid_measurements",
                reason_details={"artefact_count": len(lane_artefacts)},
            ),
            [],
        )
    regressed = delta_ratio > max_regression

    changed_deltas: list[TestDelta] = []
    for item in deduped:
        if cost_markers.node_file(item.test.node_id) not in changed_files:
            continue
        base_key = lane_node_map.get(item.test.node_id)
        base_cpu = (
            lane_baseline.reference_tests[base_key] if base_key is not None else None
        )
        changed_deltas.append(
            TestDelta(
                node_id=item.test.node_id,
                lane=lane,
                scaled_cpu_seconds=item.scaled_cpu_seconds,
                baseline_cpu_seconds=base_cpu,
                delta_seconds=(
                    None if base_cpu is None else item.scaled_cpu_seconds - base_cpu
                ),
            )
        )
    changed_deltas.sort(key=lambda td: (-td.scaled_cpu_seconds, td.node_id))

    ref_increases: list[TestDelta] = []
    for item in deduped:
        base_key = lane_node_map.get(item.test.node_id)
        if base_key is None:
            continue
        base_cpu = lane_baseline.reference_tests[base_key]
        if item.scaled_cpu_seconds > base_cpu:
            ref_increases.append(
                TestDelta(
                    node_id=item.test.node_id,
                    lane=lane,
                    scaled_cpu_seconds=item.scaled_cpu_seconds,
                    baseline_cpu_seconds=base_cpu,
                    delta_seconds=item.scaled_cpu_seconds - base_cpu,
                )
            )
    ref_increases.sort(
        key=lambda td: (-(td.delta_seconds or 0.0), td.node_id)
    )

    result = LaneResult(
        lane=lane,
        status="regressed" if regressed else "ok",
        baseline_total_seconds=lane_baseline.total_cpu_seconds,
        raw_total_seconds=raw_total,
        scaled_total_seconds=scaled_total,
        delta_ratio=delta_ratio,
        regressed=regressed,
        measured_count=len(deduped),
        unmeasured_count=unmeasured_total,
        artefacts=tuple(artefact_scales),
        top_changed_tests=tuple(changed_deltas[:TOP_CONTRIBUTORS_LIMIT]),
        top_reference_increases=tuple(ref_increases[:TOP_CONTRIBUTORS_LIMIT]),
        comparison=COMPARISON_TWO_BAND,
    )
    result = _compare_with_kind(
        result,
        lane_artefacts,
        lane_baseline,
        changed_files,
        lane_node_map,
        max_regression=max_regression,
        min_reference_matches=min_reference_matches,
        min_kind_runs=min_kind_runs,
        min_coverage_ratio=min_coverage_ratio,
    )
    return result, deduped


def _compare_with_kind(
    result: LaneResult,
    lane_artefacts: Sequence[ArtefactTests],
    lane_baseline: LaneBaseline,
    changed_files: set[str],
    node_map: Mapping[str, str],
    *,
    max_regression: float,
    min_reference_matches: int,
    min_kind_runs: int,
    min_coverage_ratio: float,
) -> LaneResult:
    """Judge a compared lane against its own hardware kind when it qualifies.

    ``result`` is the two-band judgement.  When every artefact of the lane
    ran on one kind that the baseline holds with at least ``min_kind_runs``
    source runs, and every artefact keeps ``min_reference_matches`` unchanged
    references of that kind, the lane total is replaced by the kind-scaled
    total (``_kind_lane_total``) judged against the kind's lane total.  A
    lane measuring fewer than ``min_coverage_ratio`` of the tests of the
    kind's newest source run cannot be compared (``low_coverage``), as the
    two-band floor does against the lane's count.  Otherwise ``result`` is
    returned unchanged, naming why it fell back.
    """

    def fallback(reason: str, kind: str | None = None) -> LaneResult:
        return replace(
            result,
            comparison=COMPARISON_TWO_BAND,
            hardware_kind=None if kind is None else _sanitise_identifier(kind),
            comparison_reason=reason,
        )

    if not lane_baseline.hardware_kinds:
        return fallback("baseline has no hardware kinds for this lane")
    kind, reason = _lane_kind(lane_artefacts)
    if kind is None:
        return fallback(reason)
    safe_kind = _sanitise_filename(kind)
    kind_base = lane_baseline.hardware_kinds.get(kind)
    if kind_base is None:
        return fallback(f"hardware kind '{safe_kind}' is not in the baseline", kind)
    if kind_base.source_run_count < min_kind_runs:
        return fallback(
            f"hardware kind '{safe_kind}' has {kind_base.source_run_count} "
            f"baseline runs, fewer than {min_kind_runs}",
            kind,
        )
    if (
        kind_base.measured_test_count > 0
        and min_coverage_ratio > 0.0
        and result.measured_count < kind_base.measured_test_count * min_coverage_ratio
    ):
        return replace(
            result,
            status="unavailable",
            baseline_total_seconds=kind_base.total_cpu_seconds,
            scaled_total_seconds=None,
            delta_ratio=None,
            regressed=False,
            reason=(
                f"incomplete lane coverage: {result.measured_count} measured tests "
                f"is below {min_coverage_ratio * 100:g}% of hardware kind "
                f"'{safe_kind}' baseline ({kind_base.measured_test_count})"
            ),
            reason_code="low_coverage",
            reason_details={
                "measured_count": result.measured_count,
                "baseline_measured_count": kind_base.measured_test_count,
                "min_coverage_percent": round(min_coverage_ratio * 100.0, 2),
            },
            comparison=COMPARISON_KIND,
            hardware_kind=_sanitise_identifier(kind),
            kind_source_runs=kind_base.source_run_count,
            comparison_reason=None,
            two_band_delta_ratio=result.delta_ratio,
        )
    total, scales, problem = _kind_lane_total(
        lane_artefacts,
        kind_base.reference_tests,
        changed_files,
        min_reference_matches=min_reference_matches,
        node_map=node_map,
    )
    if total is None:
        return fallback(problem, kind)
    delta_ratio = (total - kind_base.total_cpu_seconds) / kind_base.total_cpu_seconds
    if not (math.isfinite(delta_ratio) and math.isfinite(delta_ratio * 100.0)):
        return fallback("kind delta ratio is not finite", kind)
    regressed = delta_ratio > max_regression
    return replace(
        result,
        status="regressed" if regressed else "ok",
        baseline_total_seconds=kind_base.total_cpu_seconds,
        scaled_total_seconds=total,
        delta_ratio=delta_ratio,
        regressed=regressed,
        artefacts=scales,
        comparison=COMPARISON_KIND,
        hardware_kind=_sanitise_identifier(kind),
        hardware_kind_key=kind,
        kind_source_runs=kind_base.source_run_count,
        comparison_reason=None,
        two_band_delta_ratio=result.delta_ratio,
        two_band_artefacts=result.artefacts,
    )


def _resolve_tier_evaluation(
    baseline: DurationBaseline,
    tier: str | None,
) -> tuple[dict[str, LaneBaseline], frozenset[str]]:
    """Select the active lane baselines and intentionally skipped lanes for ``tier``."""
    if tier is None:
        return baseline.lanes, frozenset()
    if not isinstance(tier, str) or tier not in SUPPORTED_TIERS:
        raise ValueError(
            f"unsupported tier {tier!r}; expected one of {SUPPORTED_TIERS}"
        )
    if (
        tier in {"physics-core", "all"}
        and baseline.schema_version not in MULTI_AXIS_SCHEMA_VERSIONS
    ):
        raise ValueError(
            f"tier {tier!r} requires baseline schema "
            f"{MULTI_AXIS_BASELINE_SCHEMA_VERSION} or "
            f"{HARDWARE_KIND_BASELINE_SCHEMA_VERSION} "
            f"(loaded schema {baseline.schema_version})"
        )
    if tier == "physics-core":
        return baseline.lanes, _PHYSICS_CORE_SKIPPED_LANES
    if tier == "all":
        tier_base = baseline.tiers.get("all")
        if tier_base is None:
            raise ValueError("baseline does not define a stratified 'all' tier cohort")
        return tier_base.lanes, frozenset()
    return baseline.lanes, frozenset()


def _two_band_total(scaled: Sequence[ScaledTest]) -> float:
    """Sum the two-band scaled CPU seconds of a lane's deduplicated tests."""
    return sum(item.scaled_cpu_seconds for item in scaled)


def _base_lane_rejection(
    lane: str,
    base_artefacts: Sequence[ArtefactTests],
    head_artefacts: Sequence[ArtefactTests],
    changed_files: set[str] | frozenset[str],
) -> str | None:
    """Say why a base lane's artefacts cannot be one run's measurement of the lane."""
    if not base_artefacts:
        return f"no {lane} artefacts in the base run"
    unsharded = [
        art
        for art in base_artefacts
        if (art.shard or parse_shard_from_name(art.source)) is None
    ]
    if len(unsharded) > 1:
        return (
            f"{len(unsharded)} unsharded {lane} artefacts in the base run "
            "(expected one per run)"
        )
    measured_ids = [
        test.node_id for art in base_artefacts for test in art.tests if test.measured
    ]
    # Spellings such as ``./test/x.py::t`` and ``test/x.py::t`` are one test.
    counts = Counter(cost_markers._norm_node_key(node_id) for node_id in measured_ids)
    repeated = sum(1 for count in counts.values() if count > 1)
    if repeated:
        # Repeated records would count twice towards the reference minimum
        # and the runner factor, so one cheap reference copied five times
        # could shrink the factor and inflate the base total.
        return f"{repeated} test(s) measured more than once in the base run"
    outside = _base_only_tests_outside_changes(
        measured_ids, head_artefacts, changed_files
    )
    if outside:
        return (
            f"{outside} test(s) measured only in the base run, outside the pull "
            "request's changed test files (the two runs did not select the same tests)"
        )
    return None


def _base_only_tests_outside_changes(
    base_measured_ids: Iterable[str],
    head_artefacts: Sequence[ArtefactTests],
    changed_files: set[str] | frozenset[str],
) -> int:
    """Count base-run tests the pull request cannot account for (#2828).

    The base run is picked by the workflow, not checked for provenance here;
    what the guard can check is that both runs selected the same tests.  A
    test measured in the base run but not in the head run makes the base total
    larger and so hides a regression.  The pull request accounts for it only
    when it changed the test's file, or when the head run measured no test in
    that file at all, which is what deleting or moving the file looks like:
    the changed-file list passed to the guard leaves out deletions and pure
    renames.  Any other base-only test means the runs differ in commit, tier
    or node-id spelling, so the lane falls back to the committed baseline.
    Tests measured only in the head run are not counted: they can only make
    the pull request look more expensive.

    The check sees selection differences only inside files both runs
    measured.  A base run of another commit whose extra tests sit in files
    the head never measured passes it, so which run is the base run stays
    the workflow's responsibility.
    """
    head_ids = {
        test.node_id for art in head_artefacts for test in art.tests if test.measured
    }
    head_files = {cost_markers.node_file(node_id) for node_id in head_ids}
    count = 0
    for node_id in base_measured_ids:
        if node_id in head_ids:
            continue
        node_file = cost_markers.node_file(node_id)
        if node_file in changed_files or node_file not in head_files:
            continue
        count += 1
    return count


def _compare_with_base_run(
    result: LaneResult,
    head_scaled: Sequence[ScaledTest],
    base_artefacts: list[ArtefactTests],
    lane_baseline: LaneBaseline,
    changed_files: set[str],
    *,
    max_regression: float,
    min_reference_matches: int,
    min_coverage_ratio: float,
    min_kind_runs: int,
    head_artefacts: Sequence[ArtefactTests],
    unusable: str | None = None,
) -> LaneResult:
    """Judge a compared lane against the run of the commit the PR is tested on (#2828).

    The committed baseline lags ``master`` as tests are added, so a lane
    total judged against it charges every later pull request for every test
    merged since the last refresh.  The merge-queue run of the base commit
    measured the suite the pull request was merged onto, so the ratio of the
    two scaled totals is the pull request's own change.  Both sides are scaled
    with the committed references, excluding the same changed files, and use
    one estimator: their hardware kind when both qualified for the same kind,
    otherwise the two-band scaling.  When the base run cannot judge the lane,
    ``result`` (the committed-baseline judgement) is returned, naming why:
    ``unusable`` (the whole base run was rejected), no base artefacts for the
    lane, more than one unsharded base artefact for it (two runs mixed, so
    neither total is the base commit's), a test measured more than once in
    the base lane, base-only tests the pull request's changes do not account
    for (``_base_only_tests_outside_changes``), or a base lane that cannot be
    judged.  Which run is the base run is the workflow's choice; this
    function checks only that the two runs measured the same selection.
    """

    def keep(reason: str) -> LaneResult:
        prior = f"; {result.comparison_reason}" if result.comparison_reason else ""
        return replace(
            result, comparison_reason=f"base run not used: {reason}{prior}"
        )

    if result.delta_ratio is None or result.scaled_total_seconds is None:
        return result
    if unusable is not None:
        return keep(_sanitise_identifier(unusable))
    rejection = _base_lane_rejection(
        result.lane, base_artefacts, head_artefacts, changed_files
    )
    if rejection is not None:
        return keep(rejection)
    base_result, base_scaled = _evaluate_lane(
        result.lane,
        base_artefacts,
        lane_baseline,
        changed_files,
        max_regression=max_regression,
        min_reference_matches=min_reference_matches,
        min_coverage_ratio=min_coverage_ratio,
        min_kind_runs=min_kind_runs,
    )
    if base_result.delta_ratio is None or base_result.scaled_total_seconds is None:
        reason = _sanitise_identifier(
            base_result.reason or base_result.status or "unavailable"
        )
        return keep(f"base run lane {base_result.status} ({reason})")

    if (
        result.comparison == COMPARISON_KIND
        and base_result.comparison == COMPARISON_KIND
        and result.hardware_kind_key is not None
        and result.hardware_kind_key == base_result.hardware_kind_key
    ):
        estimator = COMPARISON_KIND
        head_total = result.scaled_total_seconds
        base_total = base_result.scaled_total_seconds
        head_reading = result.delta_ratio
        base_reading = base_result.delta_ratio
        artefacts = result.artefacts
    else:
        estimator = COMPARISON_TWO_BAND
        artefacts = result.two_band_artefacts or result.artefacts
        head_total = _two_band_total(head_scaled)
        base_total = _two_band_total(base_scaled)
        head_reading = (
            result.two_band_delta_ratio
            if result.comparison == COMPARISON_KIND
            else result.delta_ratio
        )
        base_reading = (
            base_result.two_band_delta_ratio
            if base_result.comparison == COMPARISON_KIND
            else base_result.delta_ratio
        )
    if not (_is_finite_positive(base_total) and _is_finite_nonneg(head_total)):
        return keep("base run total is not a finite positive number")
    delta_ratio = (head_total - base_total) / base_total
    if not (math.isfinite(delta_ratio) and math.isfinite(delta_ratio * 100.0)):
        return keep("delta against the base run is not finite")
    regressed = delta_ratio > max_regression
    return replace(
        result,
        status="regressed" if regressed else "ok",
        baseline_total_seconds=base_total,
        scaled_total_seconds=head_total,
        delta_ratio=delta_ratio,
        regressed=regressed,
        artefacts=artefacts,
        comparison=COMPARISON_BASE_RUN,
        comparison_reason=None,
        hardware_kind=result.hardware_kind if estimator == COMPARISON_KIND else None,
        hardware_kind_key=(
            result.hardware_kind_key if estimator == COMPARISON_KIND else None
        ),
        kind_source_runs=(
            result.kind_source_runs if estimator == COMPARISON_KIND else None
        ),
        base_estimator=estimator,
        base_reading_ratio=base_reading,
        head_reading_ratio=head_reading,
        base_measured_count=base_result.measured_count,
    )


def _evaluate_skipped_tier_lane(
    lane: str,
    lane_artefacts: list[ArtefactTests],
    lane_baseline: LaneBaseline,
    *,
    tier: str,
) -> LaneResult:
    """Validate a witness-only tier lane and mark it ``skipped`` rather than incomplete.

    Reuses the same baseline, presence, measurement-validity, and session/shard
    completeness checks as ``_evaluate_lane``, and additionally fails closed if
    zero measured tests are present.
    """
    precondition_failure = _check_lane_preconditions(
        lane, lane_artefacts, lane_baseline
    )
    if precondition_failure is not None:
        return precondition_failure
    raw_total, measured_count, unmeasured_total = _collect_raw_lane_totals(
        lane_artefacts
    )
    completeness_failure = _check_lane_raw_and_completeness(
        lane,
        lane_artefacts,
        lane_baseline,
        raw_total=raw_total,
        measured_count=measured_count,
        unmeasured_count=unmeasured_total,
    )
    if completeness_failure is not None:
        return completeness_failure
    if measured_count == 0:
        return _lane_failure(
            lane,
            status="unavailable",
            baseline_total=lane_baseline.total_cpu_seconds,
            raw_total=0.0,
            measured_count=0,
            unmeasured_count=unmeasured_total,
            reason=f"no measured {lane} tests in {tier} artefact",
            reason_code="no_measured_tests",
            reason_details={"tier": tier},
        )
    return LaneResult(
        lane=lane,
        status="skipped",
        baseline_total_seconds=lane_baseline.total_cpu_seconds,
        raw_total_seconds=raw_total,
        scaled_total_seconds=None,
        delta_ratio=None,
        regressed=False,
        measured_count=measured_count,
        unmeasured_count=unmeasured_total,
        artefacts=(),
        reason=(
            f"{tier} tier runs {measured_count} witness test(s); full {lane} "
            "baseline comparison deferred to physics-full/merge-queue"
        ),
        reason_code="tier_subset",
        reason_details={"tier": tier, "measured_count": measured_count},
    )


def check_durations(
    artefacts: Iterable[ArtefactTests],
    baseline: DurationBaseline,
    *,
    changed_test_files: Iterable[str] | None = None,
    max_regression: float = DEFAULT_MAX_REGRESSION,
    medium_seconds: float = cost_markers.MEDIUM_CPU_SECONDS,
    slow_seconds: float = cost_markers.SLOW_CPU_SECONDS,
    band: float = cost_markers.BAND,
    min_reference_matches: int = DEFAULT_MIN_REFERENCE_MATCHES,
    min_coverage_ratio: float = DEFAULT_MIN_COVERAGE_RATIO,
    tier: str | None = None,
    min_kind_runs: int = DEFAULT_MIN_KIND_RUNS,
    base_artefacts: Iterable[ArtefactTests] | None = None,
    base_run_unusable: str | None = None,
) -> DurationReport:
    """Evaluate normalised lane totals and cost markers of changed tests.

    Parameters
    ----------
    artefacts : Iterable[ArtefactTests]
        Loaded metrics artefacts across lanes and shards.
    baseline : DurationBaseline
        Committed duration baseline.
    changed_test_files : Iterable[str] | None, optional
        Repository-relative test files changed by the PR.  Pass an empty
        iterable when the PR changed no test files (lane totals are still
        checked; per-test marker checks examine zero tests).  Pass ``None``
        to judge every normalised test against the cost-marker thresholds.
    max_regression : float, optional
        Fractional lane-total increase above baseline that triggers a warning,
        by default ``0.10`` (+10%).
    medium_seconds : float, optional
        Medium cost-marker threshold in CPU seconds, by default ``10.0``.
    slow_seconds : float, optional
        Slow cost-marker threshold in CPU seconds, by default ``30.0``.
    band : float, optional
        Hysteresis factor reused from ``check_cost_markers.py``, by default ``2.0``.
    min_reference_matches : int, optional
        Minimum unchanged reference tests required per artefact to estimate a
        runner speed factor, by default ``5``.
    min_coverage_ratio : float, optional
        Minimum fraction of ``baseline.lanes[lane].measured_test_count``
        required before a lane total is judged, by default ``0.90``.
    tier : str | None, optional
        CI test tier being evaluated (``physics-full``, ``standard``,
        ``physics-core``, or ``all``). Under Schema 2, ``physics-core`` checks
        ``tooling``/``unit``/``native`` and marks a valid ``physics`` witness
        artefact as ``skipped`` rather than incomplete; ``all`` selects the
        stratified nightly cohort in ``baseline.tiers["all"]``.
    min_kind_runs : int, optional
        Fewest baseline source runs a hardware kind needs before a lane whose
        artefacts all ran on it is compared with it rather than with the
        two-band estimator, by default ``5`` (schema 3 only).
    base_artefacts : Iterable[ArtefactTests] | None, optional
        Metrics artefacts of the run of the commit the pull request is tested
        on (the merge-queue run of its base commit, #2828).  When given, each
        lane the committed baseline could judge is judged instead by its
        scaled total relative to the base run's (``_compare_with_base_run``);
        a lane the base run cannot judge keeps the committed-baseline
        judgement.  ``None`` (the default) judges every lane against the
        committed baseline only.
    base_run_unusable : str | None, optional
        Why a base run that was asked for cannot be used at all (for example
        an unsupported schema or input that overlaps the head run).  Every
        lane keeps its committed-baseline judgement, each judged lane names
        this reason, and the report records it as ``base_run_unusable``;
        ``base_artefacts`` is ignored.  Base artefacts that repeat head
        artefacts (the same objects, or copies with the same generation time
        and records) are rejected the same way.

    Returns
    -------
    DurationReport
        Aggregated duration-guard findings across lanes and changed tests.
    """
    if not (
        _is_finite_nonneg(max_regression)
        and math.isfinite(float(max_regression) * 100.0)
    ):
        raise ValueError(
            "max_regression must be a finite non-negative number with finite percentage"
        )
    if not (
        _is_finite_positive(medium_seconds)
        and _is_finite_positive(slow_seconds)
        and medium_seconds < slow_seconds
    ):
        raise ValueError(
            "medium_seconds and slow_seconds must be finite positive numbers with medium < slow"
        )
    if not (_is_finite_positive(band) and band >= 1.0):
        raise ValueError("the band must be a finite number at least 1")
    if min_reference_matches < 1:
        raise ValueError("min_reference_matches must be at least 1")
    if min_kind_runs < 1:
        raise ValueError("min_kind_runs must be at least 1")
    if not (_is_finite_nonneg(min_coverage_ratio) and min_coverage_ratio <= 1.0):
        raise ValueError("min_coverage_ratio must be a finite number in [0, 1]")

    active_lanes, skipped_lanes = _resolve_tier_evaluation(baseline, tier)

    artefact_list = list(artefacts)
    restricted_to: tuple[str, ...] | None = None
    changed_set: set[str] = set()
    if changed_test_files is not None:
        restricted_to = tuple(
            sorted({cost_markers._posix_path(p) for p in changed_test_files})
        )
        changed_set = set(restricted_to)

    by_lane: dict[str, list[ArtefactTests]] = {lane: [] for lane in active_lanes}
    for artefact in artefact_list:
        if artefact.lane in by_lane:
            by_lane[artefact.lane].append(artefact)

    base_by_lane, base_run_unusable = _group_base_artefacts(
        active_lanes, artefact_list, base_artefacts, base_run_unusable
    )

    lane_results: dict[str, LaneResult] = {}
    all_scaled: list[ScaledTest] = []
    for lane, lane_baseline in active_lanes.items():
        if lane in skipped_lanes and tier is not None:
            lane_results[lane] = _evaluate_skipped_tier_lane(
                lane, by_lane[lane], lane_baseline, tier=tier
            )
            continue
        result, scaled_lane = _evaluate_lane(
            lane,
            by_lane[lane],
            lane_baseline,
            changed_set,
            max_regression=max_regression,
            min_reference_matches=min_reference_matches,
            min_coverage_ratio=min_coverage_ratio,
            min_kind_runs=min_kind_runs,
        )
        if base_by_lane is not None:
            result = _compare_with_base_run(
                result,
                scaled_lane,
                base_by_lane[lane],
                lane_baseline,
                changed_set,
                max_regression=max_regression,
                min_reference_matches=min_reference_matches,
                min_coverage_ratio=min_coverage_ratio,
                min_kind_runs=min_kind_runs,
                unusable=base_run_unusable,
                head_artefacts=by_lane[lane],
            )
        lane_results[lane] = result
        all_scaled.extend(scaled_lane)

    # Judge each test once across lanes/shards (keeping its largest scaled cost).
    pooled = _dedupe_scaled(all_scaled)
    if restricted_to is not None:
        judged = [
            item
            for item in pooled
            if cost_markers.node_file(item.test.node_id) in changed_set
        ]
    else:
        judged = pooled

    marker_warnings: list[MarkerWarning] = []
    for item in judged:
        normalised_cost = cost_markers.TestCost(
            node_id=item.test.node_id,
            markers=item.test.markers,
            cpu_seconds=item.scaled_cpu_seconds,
            wall_seconds=item.test.wall_seconds,
            source=item.test.source,
            outcome=item.test.outcome,
            marker_reasons=item.test.marker_reasons,
        )
        finding = cost_markers.classify(
            normalised_cost,
            medium_seconds=medium_seconds,
            slow_seconds=slow_seconds,
            band=band,
        )
        if finding is not None and finding.kind in UNDERMARKED_KINDS:
            marker_warnings.append(
                MarkerWarning(
                    kind=finding.kind,
                    node_id=item.test.node_id,
                    lane=item.lane,
                    raw_cpu_seconds=item.test.cpu_seconds,
                    scaled_cpu_seconds=item.scaled_cpu_seconds,
                    runner_factor=item.runner_factor,
                    current=item.test.cost_marker,
                    wanted=finding.wanted,
                    source=item.test.source,
                )
            )
    marker_warnings.sort(key=lambda w: (-w.scaled_cpu_seconds, w.node_id))

    return DurationReport(
        max_regression=max_regression,
        medium_seconds=medium_seconds,
        slow_seconds=slow_seconds,
        band=band,
        phase=baseline.phase,
        lanes=lane_results,
        marker_warnings=marker_warnings,
        checked_changed_tests=len(judged),
        restricted_to=restricted_to,
        sources=[
            artefact.source for artefact in artefact_list if artefact.lane in by_lane
        ],
        tier=tier,
        base_run_unusable=(
            None
            if base_run_unusable is None
            else _sanitise_identifier(base_run_unusable)
        ),
    )


def _group_base_artefacts(
    active_lanes: Mapping[str, LaneBaseline],
    head: Sequence[ArtefactTests],
    base_artefacts: Iterable[ArtefactTests] | None,
    base_run_unusable: str | None,
) -> tuple[dict[str, list[ArtefactTests]] | None, str | None]:
    """Group a base run's artefacts by active lane, or say why it cannot be used.

    Returns ``(None, None)`` when no base run was asked for.  A rejected base
    run gives every lane an empty list, so each judged lane names the reason.
    """
    if base_artefacts is None and base_run_unusable is None:
        return None, None
    base_list = [] if base_run_unusable is not None else list(base_artefacts or ())
    repeated_head = _base_artefacts_repeating_head(head, base_list)
    if repeated_head:
        base_run_unusable = (
            f"{repeated_head} base run artefact(s) repeat a head run artefact"
        )
        base_list = []
    by_lane: dict[str, list[ArtefactTests]] = {lane: [] for lane in active_lanes}
    for artefact in base_list:
        if artefact.lane in by_lane:
            by_lane[artefact.lane].append(artefact)
    return by_lane, base_run_unusable


def _base_artefacts_repeating_head(
    head: Sequence[ArtefactTests], base: Sequence[ArtefactTests]
) -> int:
    """Count base artefacts that are a head artefact passed again.

    The same object, or a copy with the same generation time and the same
    test records, is the head run measured once, not the base commit's run:
    comparing it with the head would read 0% and clear a regression.  Each
    record carries the name of the file it was loaded from, so the records
    are compared without it and a copy under another name still matches.
    """

    def records(art: ArtefactTests) -> tuple[Any, ...]:
        return (art.generated_at, tuple(replace(test, source="") for test in art.tests))

    head_ids = {id(art) for art in head}
    head_records = {records(art) for art in head if art.generated_at is not None}
    return sum(
        1
        for art in base
        if id(art) in head_ids
        or (art.generated_at is not None and records(art) in head_records)
    )


def _parse_args(argv: list[str] | None) -> argparse.Namespace:
    parser = argparse.ArgumentParser(
        description=__doc__,
        formatter_class=argparse.RawDescriptionHelpFormatter,
    )
    parser.add_argument(
        "paths",
        nargs="+",
        type=Path,
        help=(
            "metrics JSON files or directories holding them (or one directory per "
            "run when used with --write-baseline)"
        ),
    )
    parser.add_argument(
        "--baseline",
        type=Path,
        default=DEFAULT_BASELINE_PATH,
        help=f"path to committed baseline JSON (default {DEFAULT_BASELINE_PATH.as_posix()})",
    )
    parser.add_argument(
        "--write-baseline",
        action="store_true",
        help="regenerate the baseline JSON from the given run directories",
    )
    parser.add_argument(
        "--baseline-schema",
        type=int,
        choices=SUPPORTED_BASELINE_SCHEMA_VERSIONS,
        default=BASELINE_SCHEMA_VERSION,
        help=(
            "baseline schema version when generating a baseline with "
            "--write-baseline (1 = api/physics, 2 = tooling/unit/native/physics, "
            "3 = schema 2 plus per-lane hardware kinds; "
            f"default {BASELINE_SCHEMA_VERSION})"
        ),
    )
    parser.add_argument(
        "--all-tier-runs",
        action="extend",
        nargs="+",
        type=Path,
        default=None,
        metavar="RUN_DIR",
        help=(
            "run directories (typically green scheduled nightly runs) used to "
            "populate the stratified 'all'-tier cohort in a schema 2 or 3 baseline "
            "when generating with --write-baseline"
        ),
    )
    parser.add_argument(
        "--tier",
        choices=SUPPORTED_TIERS,
        default=None,
        help=(
            "CI test tier being evaluated (physics-full, standard, "
            "physics-core, or all); physics-core checks tooling/unit/native "
            "and skips the full physics lane total when the witness artefact "
            "is valid, while all selects the stratified nightly cohort"
        ),
    )
    parser.add_argument(
        "--min-reference-seconds",
        type=float,
        default=DEFAULT_MIN_REFERENCE_SECONDS,
        help=(
            "minimum median call CPU-s for a sampled reference test when generating a "
            f"baseline (default {DEFAULT_MIN_REFERENCE_SECONDS:g})"
        ),
    )
    parser.add_argument(
        "--max-references",
        type=int,
        default=DEFAULT_MAX_REFERENCES_PER_LANE,
        help=(
            "maximum sampled reference tests stored per lane in the baseline, "
            "on top of every test of at least "
            f"{PINNED_REFERENCE_SECONDS:g} CPU-s, which is always a reference "
            "whatever --min-reference-seconds is "
            f"(default {DEFAULT_MAX_REFERENCES_PER_LANE})"
        ),
    )
    parser.add_argument(
        "--max-regression",
        type=float,
        default=DEFAULT_MAX_REGRESSION,
        help=(
            "fractional lane-total increase above baseline that emits a warning "
            f"(default {DEFAULT_MAX_REGRESSION:g} = +{DEFAULT_MAX_REGRESSION * 100:g}%%)"
        ),
    )
    parser.add_argument(
        "--medium-seconds",
        type=float,
        default=cost_markers.MEDIUM_CPU_SECONDS,
        help=(
            "CPU seconds from which a test is medium "
            f"(default {cost_markers.MEDIUM_CPU_SECONDS:g})"
        ),
    )
    parser.add_argument(
        "--slow-seconds",
        type=float,
        default=cost_markers.SLOW_CPU_SECONDS,
        help=(
            "CPU seconds from which a test is slow "
            f"(default {cost_markers.SLOW_CPU_SECONDS:g})"
        ),
    )
    parser.add_argument(
        "--band",
        type=float,
        default=cost_markers.BAND,
        help=(
            "hysteresis factor reused from check_cost_markers.py "
            f"(default {cost_markers.BAND:g})"
        ),
    )
    parser.add_argument(
        "--min-reference-matches",
        type=int,
        default=DEFAULT_MIN_REFERENCE_MATCHES,
        help=(
            "minimum unchanged reference tests required per artefact to compute "
            f"a runner factor (default {DEFAULT_MIN_REFERENCE_MATCHES})"
        ),
    )
    parser.add_argument(
        "--min-kind-runs",
        type=int,
        default=DEFAULT_MIN_KIND_RUNS,
        help=(
            "fewest baseline source runs a hardware kind needs: when writing a "
            "schema 3 baseline, kinds with fewer runs are not stored; when "
            "checking, a lane on such a kind uses the two-band estimator "
            f"(default {DEFAULT_MIN_KIND_RUNS})"
        ),
    )
    parser.add_argument(
        "--min-coverage-ratio",
        type=float,
        default=DEFAULT_MIN_COVERAGE_RATIO,
        help=(
            "minimum fraction of baseline measured_test_count required to judge "
            f"a lane total (default {DEFAULT_MIN_COVERAGE_RATIO:g})"
        ),
    )
    parser.add_argument(
        "--test-file",
        dest="test_files",
        action="append",
        metavar="PATH",
        help=(
            "restrict per-test cost-marker checks and reference exclusions to "
            "these changed test files (repeat for several files)"
        ),
    )
    parser.add_argument(
        "--base-run",
        dest="base_run",
        action="append",
        type=Path,
        metavar="PATH",
        help=(
            "metrics JSON files or directories of the run of the commit the PR "
            "is tested on (the merge-queue run of its base commit; repeatable); "
            "each lane is then judged against that run rather than the committed "
            "baseline, falling back to the baseline for a lane it cannot judge"
        ),
    )
    parser.add_argument(
        "--no-changed-test-files",
        action="store_true",
        help=(
            "indicate the PR changed no Python test files (check lane totals "
            "without judging unrelated pre-existing tests for cost markers)"
        ),
    )
    parser.add_argument(
        "--markdown",
        type=Path,
        help="append a Markdown report to this file (e.g. $GITHUB_STEP_SUMMARY)",
    )
    parser.add_argument(
        "--json",
        dest="json_path",
        type=Path,
        help="write the structured report as JSON to this file",
    )
    parser.add_argument(
        "--annotations",
        action="store_true",
        help="emit GitHub Actions ::warning annotations for each finding",
    )
    return parser.parse_args(argv)


def _emit_cli_output(
    report: DurationReport,
    skipped: Sequence[str],
    *,
    emit_annotations: bool,
    base_skipped: Sequence[str] = (),
    base_run_unusable: str | None = None,
) -> None:
    """Print sanitised plain-text output, guarded by ``::stop-commands::`` when emitting annotations."""
    stop_token = (
        f"end-duration-guard-{secrets.token_hex(12)}" if emit_annotations else None
    )
    if stop_token is not None:
        print(f"::stop-commands::{stop_token}")
    for path_str in skipped:
        print(
            f"[skip] {_sanitise_identifier(path_str)}: not a lane pytest metrics artefact"
        )
    for path_str in base_skipped:
        print(
            f"[skip] base run {_sanitise_identifier(path_str)}: not a lane pytest "
            "metrics artefact (unreadable, malformed, metadata or another lane)"
        )
    if base_run_unusable is not None:
        print(f"[skip] base run not used: {_sanitise_identifier(base_run_unusable)}")
    print(report.message())
    if stop_token is not None:
        print(f"::{stop_token}::")
        for command in report.annotations():
            print(command)


def _overlapping_inputs(
    head_paths: Iterable[Path], base_paths: Iterable[Path]
) -> list[str]:
    """Return the sanitised names of metrics files reached from both inputs.

    A base run that shares files with the head run would compare a run with
    itself (or inflate the base with head measurements) and hide a
    regression, so such a base run is not used.  Copies and hard links of
    head artefacts under another path are caught after loading, by
    ``check_durations`` (same generation time and test records); comparing
    file bytes here would also match metadata files such as the test
    inventory, which two runs of one suite can write identically.
    """

    def resolved(paths: Iterable[Path]) -> set[Path]:
        existing = [path for path in paths if path.exists()]
        return {path.resolve() for path in cost_markers.iter_artefact_paths(existing)}

    shared = resolved(head_paths) & resolved(base_paths)
    return sorted(_sanitise_filename(path.name) for path in shared)


def _emit_cli_line(line: str, *, emit_annotations: bool) -> None:
    """Print one sanitised line, guarded by ``::stop-commands::`` when emitting annotations."""
    stop_token = (
        f"end-duration-guard-{secrets.token_hex(12)}" if emit_annotations else None
    )
    if stop_token is not None:
        print(f"::stop-commands::{stop_token}")
    print(line)
    if stop_token is not None:
        print(f"::{stop_token}::")


def _emit_cli_error(prefix: str, exc: BaseException, *, emit_annotations: bool) -> None:
    """Print a sanitised error line, guarded by ``::stop-commands::`` when emitting annotations."""
    _emit_cli_line(
        f"[X] {prefix}{_sanitise_identifier(str(exc))}",
        emit_annotations=emit_annotations,
    )


def _run_write_baseline(args: argparse.Namespace) -> int:
    """Handle ``--write-baseline`` mode and return the CLI exit code."""
    if args.base_run:
        _emit_cli_error(
            "",
            ValueError("--base-run is used only when checking, not with --write-baseline"),
            emit_annotations=args.annotations,
        )
        return 2
    if args.tier is not None:
        _emit_cli_error(
            "",
            ValueError("--tier cannot be combined with --write-baseline"),
            emit_annotations=args.annotations,
        )
        return 2
    tier_run_paths = {"all": args.all_tier_runs} if args.all_tier_runs else None
    try:
        baseline = build_baseline(
            args.paths,
            min_reference_seconds=args.min_reference_seconds,
            max_references_per_lane=args.max_references,
            min_reference_matches=args.min_reference_matches,
            schema_version=args.baseline_schema,
            tier_run_paths=tier_run_paths,
            min_kind_runs=args.min_kind_runs,
        )
        write_baseline(baseline, args.baseline)
    except (OSError, ValueError, cost_markers.UnsupportedMetricsSchema) as exc:
        _emit_cli_error("", exc, emit_annotations=args.annotations)
        return 2
    summary = ", ".join(
        f"{lane}: {lb.total_cpu_seconds:.1f} s ({len(lb.reference_tests)} refs"
        + (
            f", {len(lb.hardware_kinds)} hardware kind(s)"
            if baseline.schema_version == HARDWARE_KIND_BASELINE_SCHEMA_VERSION
            else ""
        )
        + ")"
        for lane, lb in baseline.lanes.items()
    )
    tier_note = ""
    if baseline.tiers:
        tier_parts = [
            f"{t_name}: {len(tb.generated_from_runs)} run(s)"
            for t_name, tb in sorted(baseline.tiers.items())
        ]
        tier_note = f"; stratified tiers: {', '.join(tier_parts)}"
    print(
        f"[OK] wrote {_sanitise_identifier(args.baseline.as_posix())} from "
        f"{len(baseline.generated_from_runs)} run(s): {summary}{tier_note}"
    )
    return 0


def main(argv: list[str] | None = None) -> int:
    """Run the CLI to check or regenerate test-duration baselines."""
    args = _parse_args(argv)
    if args.write_baseline:
        return _run_write_baseline(args)

    if args.all_tier_runs:
        _emit_cli_error(
            "",
            ValueError("--all-tier-runs requires --write-baseline"),
            emit_annotations=args.annotations,
        )
        return 2

    try:
        baseline = load_baseline(args.baseline)
    except (OSError, ValueError) as exc:
        _emit_cli_error(
            "failed to load baseline: ", exc, emit_annotations=args.annotations
        )
        return 2

    skipped: list[str] = []
    try:
        artefacts = load_artefacts(
            args.paths,
            phase=baseline.phase,
            skipped=skipped,
            allowed_lanes=tuple(baseline.lanes),
        )
    except cost_markers.UnsupportedMetricsSchema as exc:
        _emit_cli_error("", exc, emit_annotations=args.annotations)
        return 2

    base_artefacts: list[ArtefactTests] | None = None
    base_skipped: list[str] = []
    base_run_unusable: str | None = None
    if args.base_run:
        # The base run only sharpens the comparison: when it cannot be used,
        # every lane keeps its committed-baseline judgement and the report
        # says why.  Messages carry artefact data, so they reach the log only
        # through the guarded output.
        overlap = _overlapping_inputs(args.paths, args.base_run)
        if overlap:
            base_run_unusable = (
                f"{len(overlap)} metrics file(s) were given as both head and "
                f"base run input (first: {overlap[0]})"
            )
        else:
            try:
                base_artefacts = load_artefacts(
                    args.base_run,
                    phase=baseline.phase,
                    skipped=base_skipped,
                    allowed_lanes=tuple(baseline.lanes),
                )
            except cost_markers.UnsupportedMetricsSchema as exc:
                base_run_unusable = f"unsupported base run metrics: {exc}"

    changed_test_files: list[str] | None
    if args.test_files:
        changed_test_files = list(args.test_files)
    elif args.no_changed_test_files:
        changed_test_files = []
    else:
        changed_test_files = None

    try:
        report = check_durations(
            artefacts,
            baseline,
            changed_test_files=changed_test_files,
            max_regression=args.max_regression,
            medium_seconds=args.medium_seconds,
            slow_seconds=args.slow_seconds,
            band=args.band,
            min_reference_matches=args.min_reference_matches,
            min_coverage_ratio=args.min_coverage_ratio,
            tier=args.tier,
            min_kind_runs=args.min_kind_runs,
            base_artefacts=base_artefacts,
            base_run_unusable=base_run_unusable,
        )
    except ValueError as exc:
        _emit_cli_error("", exc, emit_annotations=args.annotations)
        return 2
    _emit_cli_output(
        report,
        skipped,
        emit_annotations=args.annotations,
        base_skipped=base_skipped,
        base_run_unusable=base_run_unusable,
    )
    if args.markdown:
        args.markdown.parent.mkdir(parents=True, exist_ok=True)
        with args.markdown.open("a", encoding="utf-8") as handle:
            handle.write(report.markdown())
    if args.json_path:
        args.json_path.parent.mkdir(parents=True, exist_ok=True)
        args.json_path.write_text(
            json.dumps(
                report.to_dict(), indent=2, ensure_ascii=True, allow_nan=False
            )
            + "\n",
            encoding="utf-8",
        )
    return 0 if report.ok else 1


if __name__ == "__main__":
    sys.exit(main())
