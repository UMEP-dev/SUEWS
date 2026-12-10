"""Unit and workflow contract tests for the weekly duration-baseline reminder (#2700)."""

from __future__ import annotations

from collections.abc import Sequence
from datetime import UTC, datetime
import importlib.util
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
from typing import Any
from urllib.parse import parse_qs, urlsplit

import pytest
import yaml

pytestmark = [pytest.mark.tooling, pytest.mark.contract("C-TOOLING")]

REPO_ROOT = Path(__file__).resolve().parents[2]
SCRIPT_PATH = REPO_ROOT / ".github/scripts/duration_baseline_reminder.py"
WORKFLOW_PATH = REPO_ROOT / ".github/workflows/duration-baseline-reminder.yml"
PATH_FILTERS_PATH = REPO_ROOT / ".github/path-filters.yml"
CHECK_SCRIPT_PATH = REPO_ROOT / "scripts/lint/check_test_duration.py"

_SHA_PIN_RE = re.compile(r"^[^@]+@[0-9a-f]{40}$")


def _load_reminder_module():
    spec = importlib.util.spec_from_file_location(
        "duration_baseline_reminder", SCRIPT_PATH
    )
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


reminder = _load_reminder_module()

NOW = datetime(2026, 12, 7, 6, 30, tzinfo=UTC)


def _write_baseline(
    path: Path,
    *,
    schema_version: int = 2,
    generated_from_runs: Sequence[str] = ("1001", "1002"),
    all_tier_runs: Sequence[str] = ("9001",),
    lane_totals: dict[str, float] | None = None,
    lane_counts: dict[str, int] | None = None,
    use_cohorts: bool = False,
) -> Path:
    totals = lane_totals or {
        "tooling": 280.0,
        "unit": 60.0,
        "native": 200.0,
        "physics": 400.0,
    }
    counts = lane_counts or {
        "tooling": 1600,
        "unit": 2400,
        "native": 900,
        "physics": 500,
    }
    lanes_block = {
        lane: {
            "total_cpu_seconds": totals[lane],
            "measured_test_count": counts[lane],
            "reference_tests": {f"test/{lane}/test_ref.py::test_a": 2.0},
        }
        for lane in totals
    }
    lanes_key = "cohorts" if use_cohorts else "lanes"
    # Schema 3 requires hardware_kinds on each top-level lane, and none on tiers.
    top_block = (
        {lane: {**data, "hardware_kinds": {}} for lane, data in lanes_block.items()}
        if schema_version == 3
        else lanes_block
    )
    payload = {
        "schema_version": schema_version,
        "generated_from_runs": list(generated_from_runs),
        lanes_key: top_block,
        "tiers": {
            "all": {
                "generated_from_runs": list(all_tier_runs),
                lanes_key: lanes_block,
            }
        },
    }
    path.write_text(json.dumps(payload), encoding="utf-8")
    return path


def _complete_artifacts() -> list[dict[str, Any]]:
    """Return a genuinely complete merge_group Linux cp312 artefact set."""
    return [
        {"name": "ci-metrics-tooling-cp312-manylinux-x86_64", "expired": False},
        {
            "name": "ci-metrics-unit-cp312-manylinux-x86_64-shard-1-of-2",
            "expired": False,
        },
        {
            "name": "ci-metrics-unit-cp312-manylinux-x86_64-shard-2-of-2",
            "expired": False,
        },
        {
            "name": "ci-metrics-native-cp312-manylinux-x86_64-shard-1-of-2",
            "expired": False,
        },
        {
            "name": "ci-metrics-native-cp312-manylinux-x86_64-shard-2-of-2",
            "expired": False,
        },
        {"name": "ci-metrics-physics-cp312-manylinux-x86_64", "expired": False},
        {
            "name": "ci-metrics-physics-cp312-manylinux-x86_64-shard-1-of-3",
            "expired": False,
        },
        {
            "name": "ci-metrics-physics-cp312-manylinux-x86_64-shard-2-of-3",
            "expired": False,
        },
        {
            "name": "ci-metrics-physics-cp312-manylinux-x86_64-shard-3-of-3",
            "expired": False,
        },
    ]


def _complete_nightly_artifacts() -> list[dict[str, Any]]:
    """Return a complete unsharded nightly Linux cp312 artefact set."""
    return [
        {"name": f"ci-metrics-{lane}-cp312-manylinux-x86_64", "expired": False}
        for lane in ("tooling", "unit", "native", "physics")
    ]


def _raw_merge_run(
    run_id: str,
    *,
    created_at: str = "2026-12-06T12:00:00Z",
    branch: str = "gh-readonly-queue/master/pr-1-abc",
    status: str = "completed",
    conclusion: str = "success",
    event: str = "merge_group",
) -> dict[str, Any]:
    return {
        "id": int(run_id),
        "created_at": created_at,
        "head_sha": "a" * 40,
        "head_branch": branch,
        "status": status,
        "conclusion": conclusion,
        "event": event,
    }


def _raw_nightly_run(
    run_id: str,
    *,
    created_at: str = "2026-12-06T03:00:00Z",
    branch: str = "master",
    status: str = "completed",
    conclusion: str = "success",
    event: str = "schedule",
) -> dict[str, Any]:
    return {
        "id": int(run_id),
        "created_at": created_at,
        "head_sha": "b" * 40,
        "head_branch": branch,
        "status": status,
        "conclusion": conclusion,
        "event": event,
    }


class FakeGitHubClient:
    """In-memory fake implementing the reminder script's GitHubClient protocol."""

    def __init__(
        self,
        *,
        merge_runs: Sequence[dict[str, Any]] = (),
        nightly_runs: Sequence[dict[str, Any]] = (),
        artifacts_by_run: dict[str, list[dict[str, Any]]] | None = None,
        open_issues: Sequence[dict[str, Any]] = (),
        merge_truncated: bool = False,
        nightly_truncated: bool = False,
    ) -> None:
        self.merge_runs = list(merge_runs)
        self.nightly_runs = list(nightly_runs)
        self.artifacts_by_run = dict(artifacts_by_run or {})
        self.open_issues = list(open_issues)
        self.merge_truncated = merge_truncated
        self.nightly_truncated = nightly_truncated
        self.artifact_list_calls: list[str] = []
        self.downloads: list[tuple[str, str]] = []
        self.created_issues: list[dict[str, Any]] = []
        self.updated_issues: list[dict[str, Any]] = []
        self.added_assignees: list[dict[str, Any]] = []
        self.comments: list[dict[str, Any]] = []

    def list_workflow_runs(
        self,
        repo: str,
        workflow_file: str,
        *,
        event: str,
        branch: str | None = None,
        created_after: datetime | None = None,
        max_pages: int = reminder.DEFAULT_MAX_RUN_PAGES,
    ) -> tuple[list[dict[str, Any]], bool]:
        if event == "merge_group":
            return list(self.merge_runs), self.merge_truncated
        if event == "schedule":
            return list(self.nightly_runs), self.nightly_truncated
        return [], False

    def list_run_artifacts(self, repo: str, run_id: str) -> list[dict[str, Any]]:
        self.artifact_list_calls.append(run_id)
        return list(self.artifacts_by_run.get(run_id, []))

    def download_lane_artifacts(
        self, repo: str, run_id: str, lane: str, dest_dir: Path
    ) -> None:
        self.downloads.append((run_id, lane))
        dest_dir.mkdir(parents=True, exist_ok=True)

    def list_open_issues(self, repo: str, *, creator: str) -> list[dict[str, Any]]:
        return list(self.open_issues)

    def create_issue(
        self,
        repo: str,
        *,
        title: str,
        body: str,
        labels: Sequence[str],
        assignees: Sequence[str],
    ) -> int:
        number = 3000 + len(self.created_issues) + 1
        self.created_issues.append({
            "number": number,
            "title": title,
            "body": body,
            "labels": list(labels),
            "assignees": list(assignees),
        })
        return number

    def update_issue(
        self,
        repo: str,
        issue_number: int,
        *,
        body: str,
    ) -> None:
        self.updated_issues.append({
            "number": issue_number,
            "body": body,
        })

    def add_assignees(
        self,
        repo: str,
        issue_number: int,
        assignees: Sequence[str],
    ) -> None:
        self.added_assignees.append({
            "number": issue_number,
            "assignees": list(assignees),
        })

    def comment_issue(self, repo: str, issue_number: int, body: str) -> None:
        self.comments.append({"number": issue_number, "body": body})


def _make_fake_evaluator(
    deltas_by_lane: dict[str, float],
    *,
    counts_by_lane: dict[str, int] | None = None,
    status_by_lane: dict[str, str] | None = None,
    regressed_lanes: set[str] | None = None,
):
    counts = counts_by_lane or {
        "tooling": 1600,
        "unit": 2400,
        "native": 900,
        "physics": 500,
    }
    statuses = status_by_lane or {}
    regressed = regressed_lanes or set()

    def _eval(
        run_id: str,
        run_dir: Path,
        *,
        baseline_path: Path,
        check_script: Path,
    ) -> list[Any]:
        return [
            reminder.LaneEvaluation(
                run_id=run_id,
                lane=lane,
                status=statuses.get(lane, "regressed" if lane in regressed else "ok"),
                delta_percent=deltas_by_lane.get(lane),
                scaled_total_seconds=100.0,
                baseline_total_seconds=100.0,
                measured_count=counts[lane],
                regressed=lane in regressed,
            )
            for lane in ("tooling", "unit", "native", "physics")
        ]

    return _eval


def test_load_baseline_meta_preserves_schema_version_and_lane_order(
    tmp_path: Path,
) -> None:
    # Schema 4 is not yet read by check_test_duration.py, so this exercises
    # the reminder's own reader for a future schema (3 is supported since #2675).
    path = _write_baseline(
        tmp_path / "baseline.json",
        schema_version=4,
        generated_from_runs=("2001", "2002"),
        all_tier_runs=("9001", "9002"),
        lane_totals={
            "physics": 400.0,
            "extra": 12.0,
            "tooling": 280.0,
            "unit": 60.0,
            "native": 200.0,
        },
        lane_counts={
            "physics": 500,
            "extra": 5,
            "tooling": 1600,
            "unit": 2400,
            "native": 900,
        },
    )
    meta = reminder.load_baseline_meta(path)
    assert meta.schema_version == 4
    assert meta.generated_from_runs == ("2001", "2002")
    assert meta.all_tier_runs == ("9001", "9002")
    assert meta.lanes_order() == ("tooling", "unit", "native", "physics", "extra")


def test_filter_runs_enforces_branch_conclusion_retention_and_dedup() -> None:
    raw_merge = [
        _raw_merge_run("5005", created_at="2026-12-06T20:00:00Z"),
        _raw_merge_run("5005", created_at="2026-12-06T20:00:00Z"),  # duplicate
        _raw_merge_run(
            "5004",
            created_at="2026-12-06T18:00:00Z",
            branch="gh-readonly-queue/other/pr-2-def",
        ),  # wrong branch
        _raw_merge_run("5003", created_at="2026-12-06T17:00:00Z", conclusion="failure"),
        _raw_merge_run("5002", created_at="2026-11-10T00:00:00Z"),  # expired
        _raw_merge_run("5001", created_at="2026-12-05T10:00:00Z"),
    ]
    kept = reminder.filter_merge_group_runs(
        raw_merge,
        default_branch="master",
        now=NOW,
        retention_days=13,
        limit=5,
    )
    assert [r.run_id for r in kept] == ["5005", "5001"]

    raw_nightly = [
        _raw_nightly_run("9003", created_at="2026-12-06T03:00:00Z"),
        # 13.5 days old: still within the 15-day lookback covering 14-day artefact retention.
        _raw_nightly_run("9004", created_at="2026-11-23T18:30:00Z"),
        _raw_nightly_run("9002", created_at="2026-12-05T03:00:00Z", branch="dev"),
        _raw_nightly_run("9001", created_at="2026-11-01T03:00:00Z"),
    ]
    kept_nightly = reminder.filter_nightly_runs(
        raw_nightly,
        default_branch="master",
        now=NOW,
        retention_days=reminder.DEFAULT_RETENTION_DAYS,
        limit=5,
    )
    assert [r.run_id for r in kept_nightly] == ["9003", "9004"]


def test_has_required_lane_artifacts_checks_expiry_and_all_lanes() -> None:
    arts = _complete_artifacts()
    assert (
        reminder.has_required_lane_artifacts(
            arts, require_sharded_lanes=reminder.MERGE_GROUP_SHARDED_LANES
        )
        is True
    )
    assert reminder.has_required_lane_artifacts(_complete_nightly_artifacts()) is True

    # Removing every physics shard leaves only the wheel-job witness artefact;
    # merge_group runs require sharded physics so this must be rejected, while
    # an unsharded nightly still qualifies when require_sharded_lanes is empty.
    only_physics_witness = [
        a
        for a in arts
        if not a["name"].startswith("ci-metrics-physics-cp312-manylinux-x86_64-shard-")
    ]
    assert (
        reminder.has_required_lane_artifacts(
            only_physics_witness,
            require_sharded_lanes=reminder.MERGE_GROUP_SHARDED_LANES,
        )
        is False
    )

    # Missing shard 2-of-2 fails even though shard 1-of-2 survives.
    missing_shard = [
        a
        for a in arts
        if a["name"] != "ci-metrics-native-cp312-manylinux-x86_64-shard-2-of-2"
    ]
    assert reminder.has_required_lane_artifacts(missing_shard) is False

    # Expiring one physics shard fails even though the unsharded physics witness survives.
    expired_shard = [
        dict(
            a,
            expired=(
                a["name"] == "ci-metrics-physics-cp312-manylinux-x86_64-shard-2-of-3"
            ),
        )
        for a in arts
    ]
    assert reminder.has_required_lane_artifacts(expired_shard) is False

    # Inconsistent shard totals fail (e.g. 1-of-2 mixed with 2-of-3).
    inconsistent = [
        {
            "name": "ci-metrics-native-cp312-manylinux-x86_64-shard-2-of-3",
            "expired": False,
        }
        if a["name"] == "ci-metrics-native-cp312-manylinux-x86_64-shard-2-of-2"
        else a
        for a in arts
    ]
    assert reminder.has_required_lane_artifacts(inconsistent) is False

    # Duplicate shard indices are rejected even when count matches total.
    duplicate_shard = [
        {
            "name": "ci-metrics-native-cp312-manylinux-x86_64-shard-1-of-2",
            "expired": False,
        }
        if a["name"] == "ci-metrics-native-cp312-manylinux-x86_64-shard-2-of-2"
        else a
        for a in arts
    ]
    assert reminder.has_required_lane_artifacts(duplicate_shard) is False

    # Malformed huge shard totals above MAX_SHARD_TOTAL fail without allocating.
    huge_total = [
        {
            "name": "ci-metrics-native-cp312-manylinux-x86_64-shard-1-of-99999999",
            "expired": False,
        }
        if a["name"].startswith("ci-metrics-native-cp312-manylinux-x86_64-shard-")
        else a
        for a in arts
    ]
    assert reminder.has_required_lane_artifacts(huge_total) is False

    missing_lane = [a for a in arts if not a["name"].startswith("ci-metrics-native")]
    assert reminder.has_required_lane_artifacts(missing_lane) is False

    absent_expired = [
        {"name": a["name"]}
        if a["name"] == "ci-metrics-tooling-cp312-manylinux-x86_64"
        else a
        for a in arts
    ]
    assert reminder.has_required_lane_artifacts(absent_expired) is False

    null_expired = [
        {"name": a["name"], "expired": None}
        if a["name"] == "ci-metrics-tooling-cp312-manylinux-x86_64"
        else a
        for a in arts
    ]
    assert reminder.has_required_lane_artifacts(null_expired) is False


def test_find_open_reminder_issue_ignores_prs_spoofs_and_non_line1_markers() -> None:
    marker = reminder.REMINDER_MARKER
    issues = [
        {
            "number": 10,
            "user": {"login": "github-actions[bot]"},
            "body": f"{marker}\nPR masquerading as issue",
            "pull_request": {"url": "https://example.invalid/pr/10"},
        },
        {
            "number": 11,
            "user": {"login": "some-user"},
            "body": f"{marker}\nSpoofed by non-bot user",
        },
        {
            "number": 12,
            "user": {"login": "github-actions[bot]"},
            "body": f"Leading prose\n{marker}\nNot on line 1",
        },
        {
            "number": 25,
            "user": {"login": "github-actions[bot]"},
            "body": f"{marker}\nNewer bot reminder",
        },
        {
            "number": 18,
            "user": {"login": "github-actions[bot]"},
            "body": f"{marker}\nOlder bot reminder",
        },
    ]
    found = reminder.find_open_reminder_issue(issues)
    assert found is not None
    assert found["number"] == 18


def test_run_reminder_opens_issue_with_verified_runs_and_template_sections(
    tmp_path: Path,
) -> None:
    baseline = _write_baseline(
        tmp_path / "baseline.json",
        schema_version=3,
        generated_from_runs=("1001",),
    )
    # 2003 is a docs-only merge_group run with zero ci-metrics artefacts;
    # 2002 and 2001 are newer complete runs; 1001 is an earlier committed run.
    merge_runs = [
        _raw_merge_run("2003", created_at="2026-12-06T20:00:00Z"),
        _raw_merge_run("2002", created_at="2026-12-06T18:00:00Z"),
        _raw_merge_run("2001", created_at="2026-12-06T12:00:00Z"),
        _raw_merge_run("1001", created_at="2026-12-05T12:00:00Z"),
    ]
    artifacts_by_run: dict[str, list[dict[str, Any]]] = {
        "2003": [],
        "2002": _complete_artifacts(),
        "2001": _complete_artifacts(),
        "1001": _complete_artifacts(),
        "9002": _complete_nightly_artifacts(),
        "9001": [],
    }

    client = FakeGitHubClient(
        merge_runs=merge_runs,
        nightly_runs=[
            _raw_nightly_run("9002", created_at="2026-12-06T03:00:00Z"),
            _raw_nightly_run("9001", created_at="2026-12-05T03:00:00Z"),
        ],
        artifacts_by_run=artifacts_by_run,
    )
    outcome = reminder.run_reminder(
        client,
        repo="UMEP-dev/SUEWS",
        baseline_path=baseline,
        now=NOW,
        run_url="https://github.com/UMEP-dev/SUEWS/actions/runs/7777",
        evaluator=_make_fake_evaluator(
            {"tooling": 2.4, "unit": 0.2, "native": -0.3, "physics": 0.1},
            counts_by_lane={
                "tooling": 1612,
                "unit": 2400,
                "native": 900,
                "physics": 500,
            },
        ),
    )
    assert outcome.action == "open"
    assert outcome.issue_number == 3001
    assert outcome.evaluated_run_ids == ("2002", "2001")
    assert outcome.available_merge_run_ids == ("2002", "2001", "1001")
    assert outcome.available_nightly_run_ids == ("9002",)
    assert len(client.created_issues) == 1
    created = client.created_issues[0]
    assert created["assignees"] == ["sunt05"]
    assert created["labels"] == list(reminder.REMINDER_LABELS)
    body = created["body"]
    assert body.splitlines()[0] == reminder.REMINDER_MARKER
    assert "@sunt05 " in body
    assert "**Description**" in body
    assert "**Context**" in body
    assert "**Proposed scope / acceptance criteria**" in body
    assert "**Related**" in body
    assert "--baseline-schema 3" in body
    assert "--write-baseline" not in body
    assert "```bash" not in body
    assert "15-day creation-time lookback window" in body
    assert "Newer `merge_group` runs (2): `2002 2001`" in body
    assert "Earlier `merge_group` runs in window (1): `1001`" in body
    assert "Nightly runs in window (1): `9002`" in body
    assert "2003" not in body  # docs-only run excluded
    assert "9001" not in body


def test_run_reminder_scans_past_many_docs_only_runs_and_reports_unchecked_shortcut(
    tmp_path: Path,
) -> None:
    """More than 2*max_source_runs docs-only runs must not hide a later complete run."""
    baseline = _write_baseline(
        tmp_path / "baseline.json", generated_from_runs=("1001",)
    )
    # 75 docs-only runs followed by 1 complete run (2001) within the lookback window.
    docs_runs = [
        _raw_merge_run(str(3000 + i), created_at="2026-12-06T12:00:00Z")
        for i in range(75)
    ]
    complete_run = _raw_merge_run("2001", created_at="2026-12-05T12:00:00Z")
    client = FakeGitHubClient(
        merge_runs=[*docs_runs, complete_run],
        artifacts_by_run={"2001": _complete_artifacts()},
    )
    outcome = reminder.run_reminder(
        client,
        repo="UMEP-dev/SUEWS",
        baseline_path=baseline,
        now=NOW,
        dry_run=True,
        evaluator=_make_fake_evaluator({
            "tooling": 3.0,
            "unit": 0.0,
            "native": 0.0,
            "physics": 0.0,
        }),
    )
    assert outcome.action == "open"
    assert outcome.available_merge_run_ids == ("2001",)
    assert outcome.evaluated_run_ids == ("2001",)
    assert "--write-baseline" not in outcome.summary_markdown
    assert "Newer `merge_group` runs (1): `2001`" in outcome.summary_markdown

    # On the no-new-runs shortcut, availability must be reported as unchecked (not counted).
    fresh_client = FakeGitHubClient(merge_runs=[_raw_merge_run("1001")])
    fresh_outcome = reminder.run_reminder(
        fresh_client,
        repo="UMEP-dev/SUEWS",
        baseline_path=baseline,
        now=NOW,
    )
    assert fresh_outcome.action == "skip"
    assert fresh_outcome.available_merge_run_ids == ()
    assert "unchecked" in fresh_outcome.summary_markdown


def test_run_reminder_updates_existing_bot_issue_without_duplicating(
    tmp_path: Path,
) -> None:
    baseline = _write_baseline(
        tmp_path / "baseline.json", generated_from_runs=("1001",)
    )
    client = FakeGitHubClient(
        merge_runs=[_raw_merge_run("2001")],
        artifacts_by_run={"2001": _complete_artifacts()},
        open_issues=[
            {
                "number": 4242,
                "user": {"login": "github-actions[bot]"},
                "body": f"{reminder.REMINDER_MARKER}\nPrevious weekly summary",
            }
        ],
    )
    outcome = reminder.run_reminder(
        client,
        repo="UMEP-dev/SUEWS",
        baseline_path=baseline,
        now=NOW,
        evaluator=_make_fake_evaluator(
            {"tooling": 0.0, "unit": 0.0, "native": 0.0, "physics": 0.0},
            counts_by_lane={
                "tooling": 1600,
                "unit": 2405,
                "native": 900,
                "physics": 500,
            },
        ),
    )
    assert outcome.action == "update"
    assert outcome.issue_number == 4242
    assert client.created_issues == []
    assert len(client.updated_issues) == 1
    assert client.updated_issues[0]["number"] == 4242
    assert client.added_assignees == [{"number": 4242, "assignees": ["sunt05"]}]
    assert len(client.comments) == 1
    assert "@sunt05 " in client.comments[0]["body"]


def test_run_reminder_uses_additive_assignees_endpoint_to_preserve_co_assignees(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """Weekly update patches only body and uses additive POST .../assignees when needed."""
    baseline = _write_baseline(
        tmp_path / "baseline.json", generated_from_runs=("1001",)
    )
    # Case 1: sunt05 and helper-dev are already assigned -> no add_assignees call.
    client_both = FakeGitHubClient(
        merge_runs=[_raw_merge_run("2001")],
        artifacts_by_run={"2001": _complete_artifacts()},
        open_issues=[
            {
                "number": 4242,
                "user": {"login": "github-actions[bot]"},
                "assignees": [{"login": "sunt05"}, {"login": "helper-dev"}],
                "body": f"{reminder.REMINDER_MARKER}\nPrevious weekly summary",
            }
        ],
    )
    reminder.run_reminder(
        client_both,
        repo="UMEP-dev/SUEWS",
        baseline_path=baseline,
        now=NOW,
        evaluator=_make_fake_evaluator({
            "tooling": 3.0,
            "unit": 0.0,
            "native": 0.0,
            "physics": 0.0,
        }),
    )
    assert len(client_both.updated_issues) == 1
    assert client_both.added_assignees == []

    # Case 2: only helper-dev is assigned -> add only sunt05 via additive endpoint.
    client_other = FakeGitHubClient(
        merge_runs=[_raw_merge_run("2001")],
        artifacts_by_run={"2001": _complete_artifacts()},
        open_issues=[
            {
                "number": 4242,
                "user": {"login": "github-actions[bot]"},
                "assignees": [{"login": "helper-dev"}],
                "body": f"{reminder.REMINDER_MARKER}\nPrevious weekly summary",
            }
        ],
    )
    reminder.run_reminder(
        client_other,
        repo="UMEP-dev/SUEWS",
        baseline_path=baseline,
        now=NOW,
        evaluator=_make_fake_evaluator({
            "tooling": 3.0,
            "unit": 0.0,
            "native": 0.0,
            "physics": 0.0,
        }),
    )
    assert len(client_other.updated_issues) == 1
    assert client_other.added_assignees == [{"number": 4242, "assignees": ["sunt05"]}]

    # Verify SubprocessGhClient.add_assignees calls POST .../issues/{n}/assignees.
    prod = reminder.SubprocessGhClient()
    calls: list[tuple[list[str], Any]] = []
    monkeypatch.setattr(
        prod,
        "_run_gh",
        lambda args, *, stdin_json=None: (calls.append((list(args), stdin_json)), "{}")[
            1
        ],
    )
    prod.add_assignees("UMEP-dev/SUEWS", 4242, ["sunt05"])
    assert calls == [
        (
            [
                "api",
                "repos/UMEP-dev/SUEWS/issues/4242/assignees",
                "--method",
                "POST",
                "--input",
                "-",
            ],
            {"assignees": ["sunt05"]},
        )
    ]


def test_run_reminder_skips_with_zero_artifact_calls_when_no_new_runs(
    tmp_path: Path,
) -> None:
    baseline = _write_baseline(
        tmp_path / "baseline.json", generated_from_runs=("1001", "1002")
    )
    client = FakeGitHubClient(
        merge_runs=[_raw_merge_run("1002"), _raw_merge_run("1001")],
    )
    outcome = reminder.run_reminder(
        client,
        repo="UMEP-dev/SUEWS",
        baseline_path=baseline,
        now=NOW,
    )
    assert outcome.action == "skip"
    assert client.artifact_list_calls == []
    assert client.downloads == []
    assert client.created_issues == []


def test_run_reminder_skips_downloads_when_only_docs_only_runs_are_new(
    tmp_path: Path,
) -> None:
    """New docs-only merge runs skip downloads and leave any open reminder untouched."""
    baseline = _write_baseline(
        tmp_path / "baseline.json", generated_from_runs=("1001",)
    )
    client = FakeGitHubClient(
        merge_runs=[_raw_merge_run("2001"), _raw_merge_run("1001")],
        artifacts_by_run={"2001": [], "1001": _complete_artifacts()},
        open_issues=[
            {
                "number": 4242,
                "user": {"login": "github-actions[bot]"},
                "body": f"{reminder.REMINDER_MARKER}\nExisting open reminder",
            }
        ],
    )
    outcome = reminder.run_reminder(
        client,
        repo="UMEP-dev/SUEWS",
        baseline_path=baseline,
        now=NOW,
    )
    assert outcome.action == "skip"
    assert client.downloads == []
    assert client.created_issues == []
    assert client.updated_issues == []
    assert client.comments == []


def test_run_reminder_skips_without_closing_existing_issue_when_back_within_bounds(
    tmp_path: Path,
) -> None:
    """Quiet runs skip without closing an existing reminder (maintainer closes manually)."""
    baseline = _write_baseline(
        tmp_path / "baseline.json", generated_from_runs=("1001",)
    )
    client = FakeGitHubClient(
        merge_runs=[_raw_merge_run("2001")],
        artifacts_by_run={"2001": _complete_artifacts()},
        open_issues=[
            {
                "number": 4242,
                "user": {"login": "github-actions[bot]"},
                "body": f"{reminder.REMINDER_MARKER}\nOld drift reminder",
            }
        ],
    )
    outcome = reminder.run_reminder(
        client,
        repo="UMEP-dev/SUEWS",
        baseline_path=baseline,
        now=NOW,
        evaluator=_make_fake_evaluator({
            "tooling": 0.4,
            "unit": -0.3,
            "native": 0.1,
            "physics": -0.5,
        }),
    )
    assert outcome.action == "skip"
    assert outcome.issue_number is None
    assert client.created_issues == []
    assert client.updated_issues == []
    assert client.comments == []


def test_run_reminder_empty_merge_reports_nightly_unchecked_and_preserves_open_issue(
    tmp_path: Path,
) -> None:
    """Empty merge listing skips without falsely reporting 0 nightly or touching open issues."""
    baseline = _write_baseline(
        tmp_path / "baseline.json", generated_from_runs=("1001",)
    )
    client = FakeGitHubClient(
        merge_runs=[],
        nightly_runs=[_raw_nightly_run("9002", created_at="2026-12-06T03:00:00Z")],
        artifacts_by_run={"9002": _complete_nightly_artifacts()},
        open_issues=[
            {
                "number": 4242,
                "user": {"login": "github-actions[bot]"},
                "body": f"{reminder.REMINDER_MARKER}\nOld drift reminder",
            }
        ],
    )
    outcome = reminder.run_reminder(
        client,
        repo="UMEP-dev/SUEWS",
        baseline_path=baseline,
        now=NOW,
    )
    assert outcome.action == "skip"
    assert "nightly unchecked" in outcome.summary_markdown
    assert "0 nightly" not in outcome.summary_markdown
    assert client.artifact_list_calls == []
    assert client.updated_issues == []
    assert client.comments == []


def test_subprocess_client_list_workflow_runs_pages_through_retention_and_flags_cap(
    monkeypatch: pytest.MonkeyPatch,
    tmp_path: Path,
) -> None:
    """Production client reads past page 3 within retention and reports cap truncation."""
    client = reminder.SubprocessGhClient()
    cutoff = datetime(2026, 11, 24, 6, 30, tzinfo=UTC)
    requested_pages: list[str] = []

    def _make_page(
        start_id: int, created_at: str, count: int = 100
    ) -> list[dict[str, Any]]:
        return [
            _raw_merge_run(str(start_id - i), created_at=created_at)
            for i in range(count)
        ]

    # Pages 1-3 hold 300 recent runs; page 4 holds the first qualifying run + older runs.
    pages = {
        "1": _make_page(4000, "2026-12-06T12:00:00Z", 100),
        "2": _make_page(3900, "2026-12-05T12:00:00Z", 100),
        "3": _make_page(3800, "2026-12-04T12:00:00Z", 100),
        "4": [_raw_merge_run("3700", created_at="2026-12-03T12:00:00Z")],
    }

    def _fake_run_gh(args: Sequence[str], *, stdin_json=None) -> str:
        page = parse_qs(urlsplit(args[1]).query)["page"][0]
        requested_pages.append(page)
        return json.dumps({"workflow_runs": pages.get(page, [])})

    monkeypatch.setattr(client, "_run_gh", _fake_run_gh)
    runs, truncated = client.list_workflow_runs(
        "UMEP-dev/SUEWS",
        "build-publish_to_pypi.yml",
        event="merge_group",
        created_after=cutoff,
    )
    assert requested_pages == ["1", "2", "3", "4"]
    assert truncated is False
    assert any(str(item["id"]) == "3700" for item in runs)

    # Stopping early once every run on a full page is strictly older than cutoff.
    requested_pages.clear()
    pages_old = {
        "1": _make_page(4000, "2026-12-06T12:00:00Z", 100),
        "2": _make_page(3900, "2026-11-01T12:00:00Z", 100),
        "3": _make_page(3800, "2026-10-01T12:00:00Z", 100),
    }
    monkeypatch.setattr(
        client,
        "_run_gh",
        lambda args, *, stdin_json=None: (
            requested_pages.append(parse_qs(urlsplit(args[1]).query)["page"][0]),
            json.dumps({
                "workflow_runs": pages_old.get(
                    parse_qs(urlsplit(args[1]).query)["page"][0], []
                )
            }),
        )[1],
    )
    _, truncated_old = client.list_workflow_runs(
        "UMEP-dev/SUEWS",
        "build-publish_to_pypi.yml",
        event="merge_group",
        created_after=cutoff,
        max_pages=5,
    )
    assert requested_pages == ["1", "2"]
    assert truncated_old is False

    # Hitting the GitHub 1,000-run (10-page) boundary inside retention stops at
    # page 10, sets truncated=True, and never requests page 11.
    requested_pages.clear()

    def _ten_full_pages(args: Sequence[str], *, stdin_json=None) -> str:
        page = parse_qs(urlsplit(args[1]).query)["page"][0]
        requested_pages.append(page)
        return json.dumps({
            "workflow_runs": _make_page(
                5000 - int(page) * 100, "2026-12-06T12:00:00Z", 100
            )
        })

    monkeypatch.setattr(client, "_run_gh", _ten_full_pages)
    _, truncated_cap = client.list_workflow_runs(
        "UMEP-dev/SUEWS",
        "build-publish_to_pypi.yml",
        event="merge_group",
        created_after=cutoff,
    )
    assert truncated_cap is True
    assert requested_pages == [str(i) for i in range(1, 11)]

    # A mixed 10th page containing both retained and older-than-cutoff timestamps
    # has already crossed the cutoff and must report truncated=False.
    requested_pages.clear()

    def _mixed_tenth_page(args: Sequence[str], *, stdin_json=None) -> str:
        page = parse_qs(urlsplit(args[1]).query)["page"][0]
        requested_pages.append(page)
        if int(page) < 10:
            batch = _make_page(5000 - int(page) * 100, "2026-12-06T12:00:00Z", 100)
        else:
            batch = [
                *_make_page(4000, "2026-12-01T12:00:00Z", 50),
                *_make_page(3950, "2026-11-01T12:00:00Z", 50),
            ]
        return json.dumps({"workflow_runs": batch})

    monkeypatch.setattr(client, "_run_gh", _mixed_tenth_page)
    _, truncated_mixed_10 = client.list_workflow_runs(
        "UMEP-dev/SUEWS",
        "build-publish_to_pypi.yml",
        event="merge_group",
        created_after=cutoff,
    )
    assert truncated_mixed_10 is False
    assert requested_pages == [str(i) for i in range(1, 11)]

    baseline = _write_baseline(
        tmp_path / "baseline.json", generated_from_runs=("1001",)
    )
    truncated_client = FakeGitHubClient(
        merge_runs=[_raw_merge_run("2001")],
        artifacts_by_run={"2001": []},
        merge_truncated=True,
    )
    outcome = reminder.run_reminder(
        truncated_client,
        repo="UMEP-dev/SUEWS",
        baseline_path=baseline,
        now=NOW,
    )
    assert outcome.action == "skip"
    assert "scan incomplete" in outcome.reason
    assert "scan incomplete" in outcome.summary_markdown


def test_run_reminder_evaluates_only_newer_runs_so_baseline_runs_cannot_mask_drift(
    tmp_path: Path,
) -> None:
    """Two drifted newer runs plus three 0% baseline runs must not dilute median drift to 0%."""
    baseline = _write_baseline(
        tmp_path / "baseline.json", generated_from_runs=("1001", "1002", "1003")
    )
    all_ids = ("2002", "2001", "1003", "1002", "1001")
    client = FakeGitHubClient(
        merge_runs=[
            _raw_merge_run(run_id, created_at=f"2026-12-06T1{idx}:00:00Z")
            for idx, run_id in enumerate(reversed(all_ids))
        ],
        artifacts_by_run={run_id: _complete_artifacts() for run_id in all_ids},
    )

    def _per_run_eval(
        run_id: str,
        run_dir: Path,
        *,
        baseline_path: Path,
        check_script: Path,
    ) -> list[Any]:
        drift = 4.0 if run_id in {"2002", "2001"} else 0.0
        return _make_fake_evaluator({
            "tooling": drift,
            "unit": 0.0,
            "native": 0.0,
            "physics": 0.0,
        })(run_id, run_dir, baseline_path=baseline_path, check_script=check_script)

    outcome = reminder.run_reminder(
        client,
        repo="UMEP-dev/SUEWS",
        baseline_path=baseline,
        sample_runs=5,
        now=NOW,
        evaluator=_per_run_eval,
    )
    assert outcome.evaluated_run_ids == ("2002", "2001")
    assert outcome.available_merge_run_ids == all_ids
    assert outcome.action == "open"
    assert len(client.created_issues) == 1
    assert "+4.0%" in client.created_issues[0]["body"]
    assert (
        "Newer `merge_group` runs (2): `2002 2001`" in client.created_issues[0]["body"]
    )
    assert (
        "Earlier `merge_group` runs in window (3): `1003 1002 1001`"
        in client.created_issues[0]["body"]
    )


def test_subprocess_client_list_run_artifacts_pages_past_page_3_and_fails_on_cap(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """Artefact lookup follows pagination past page 3 and fails closed if capped."""
    client = reminder.SubprocessGhClient()
    complete = _complete_artifacts()
    head_arts, tail_art = complete[:-1], complete[-1]
    noise = lambda prefix: [  # noqa: E731
        {"name": f"{prefix}-{i}", "expired": False} for i in range(100)
    ]
    pages = {
        "1": [*head_arts, *noise("p1")[: 100 - len(head_arts)]],
        "2": noise("p2"),
        "3": noise("p3"),
        "4": [tail_art],
    }
    requested_pages: list[str] = []

    def _fake_run_gh(args: Sequence[str], *, stdin_json=None) -> str:
        page = parse_qs(urlsplit(args[1]).query)["page"][0]
        requested_pages.append(page)
        return json.dumps({"artifacts": pages.get(page, [])})

    monkeypatch.setattr(client, "_run_gh", _fake_run_gh)
    artifacts = client.list_run_artifacts("UMEP-dev/SUEWS", "5001")
    assert requested_pages == ["1", "2", "3", "4"]
    assert (
        reminder.has_required_lane_artifacts(
            artifacts, require_sharded_lanes=reminder.MERGE_GROUP_SHARDED_LANES
        )
        is True
    )

    monkeypatch.setattr(
        client,
        "_run_gh",
        lambda args, *, stdin_json=None: json.dumps({"artifacts": noise("cap")}),
    )
    with pytest.raises(RuntimeError, match="exceeded 2 pages"):
        client.list_run_artifacts("UMEP-dev/SUEWS", "5001", max_pages=2)


def test_run_reminder_dry_run_and_force_issue(tmp_path: Path) -> None:
    baseline = _write_baseline(
        tmp_path / "baseline.json", generated_from_runs=("1001",)
    )
    client = FakeGitHubClient(
        merge_runs=[_raw_merge_run("1001")],
        artifacts_by_run={"1001": _complete_artifacts()},
    )
    outcome = reminder.run_reminder(
        client,
        repo="UMEP-dev/SUEWS",
        baseline_path=baseline,
        now=NOW,
        dry_run=True,
        force_issue=True,
        evaluator=_make_fake_evaluator({
            "tooling": 0.1,
            "unit": 0.0,
            "native": 0.0,
            "physics": 0.0,
        }),
    )
    assert outcome.action == "open"
    assert outcome.issue_number is None
    assert "Forced reminder dispatch" in outcome.reason
    assert client.created_issues == []
    assert client.updated_issues == []
    assert client.comments == []


def test_run_reminder_skips_when_only_older_omitted_run_is_uncommitted(
    tmp_path: Path,
) -> None:
    """An older retained run omitted from generated_from_runs must not trigger a reminder."""
    baseline = _write_baseline(
        tmp_path / "baseline.json", generated_from_runs=("1001", "1002")
    )
    # Supply runs out of order with an older omitted run (1000 < newest committed 1002).
    client = FakeGitHubClient(
        merge_runs=[
            _raw_merge_run("1000", created_at="2026-12-04T12:00:00Z"),
            _raw_merge_run("1002", created_at="2026-12-06T12:00:00Z"),
            _raw_merge_run("1001", created_at="2026-12-05T12:00:00Z"),
        ],
    )
    outcome = reminder.run_reminder(
        client,
        repo="UMEP-dev/SUEWS",
        baseline_path=baseline,
        now=NOW,
    )
    assert outcome.action == "skip"
    assert client.artifact_list_calls == []
    assert client.downloads == []
    assert client.created_issues == []


def test_run_reminder_enforces_dry_run_on_non_default_branch_ref(
    tmp_path: Path,
) -> None:
    """Manual dispatch from a non-master ref must never mutate master's rolling issue."""
    baseline = _write_baseline(
        tmp_path / "baseline.json", generated_from_runs=("1001",)
    )
    client = FakeGitHubClient(
        merge_runs=[_raw_merge_run("2001")],
        nightly_runs=[_raw_nightly_run("9002")],
        artifacts_by_run={
            "2001": _complete_artifacts(),
            "9002": _complete_nightly_artifacts(),
        },
        open_issues=[
            {
                "number": 4242,
                "user": {"login": "github-actions[bot]"},
                "body": f"{reminder.REMINDER_MARKER}\nLive master reminder",
            }
        ],
    )
    outcome = reminder.run_reminder(
        client,
        repo="UMEP-dev/SUEWS",
        baseline_path=baseline,
        now=NOW,
        dry_run=False,
        github_ref="refs/heads/feature-branch",
        evaluator=_make_fake_evaluator({
            "tooling": 3.0,
            "unit": 0.0,
            "native": 0.0,
            "physics": 0.0,
        }),
    )
    assert outcome.action == "update"
    assert "dry-run enforced on non-default ref" in outcome.reason
    assert "[dry-run]" in outcome.summary_markdown
    assert client.created_issues == []
    assert client.updated_issues == []
    assert client.comments == []


def test_run_reminder_skips_quietly_during_docs_only_period(
    tmp_path: Path,
) -> None:
    """Candidate runs lacking metrics artefacts skip without failing or closing open reminders."""
    baseline = _write_baseline(
        tmp_path / "baseline.json", generated_from_runs=("1001",)
    )
    client = FakeGitHubClient(
        merge_runs=[_raw_merge_run("2001")],
        artifacts_by_run={"2001": []},
        open_issues=[
            {
                "number": 4242,
                "user": {"login": "github-actions[bot]"},
                "body": f"{reminder.REMINDER_MARKER}\nExisting open reminder",
            }
        ],
    )
    outcome = reminder.run_reminder(
        client,
        repo="UMEP-dev/SUEWS",
        baseline_path=baseline,
        now=NOW,
    )
    assert outcome.action == "skip"
    assert client.created_issues == []
    assert client.updated_issues == []
    assert client.comments == []


def test_run_reminder_force_issue_with_zero_merge_runs_verifies_nightly_and_renders_no_data(
    tmp_path: Path,
) -> None:
    """Forced dry-run with zero merge runs filters expired nightlies and marks lanes no data."""
    baseline = _write_baseline(
        tmp_path / "baseline.json", generated_from_runs=("1001",)
    )
    expired_nightly = [dict(a, expired=True) for a in _complete_nightly_artifacts()]
    client = FakeGitHubClient(
        merge_runs=[],
        nightly_runs=[
            _raw_nightly_run("9003", created_at="2026-12-06T03:00:00Z"),
            _raw_nightly_run("9002", created_at="2026-12-05T03:00:00Z"),
        ],
        artifacts_by_run={
            "9003": expired_nightly,
            "9002": _complete_nightly_artifacts(),
        },
    )
    outcome = reminder.run_reminder(
        client,
        repo="UMEP-dev/SUEWS",
        baseline_path=baseline,
        now=NOW,
        dry_run=True,
        force_issue=True,
    )
    assert outcome.action == "open"
    assert outcome.available_merge_run_ids == ()
    assert outcome.available_nightly_run_ids == ("9002",)
    assert "| no data |" in outcome.summary_markdown
    assert "| ok |" not in outcome.summary_markdown
    assert "9003" not in outcome.summary_markdown


def test_subprocess_client_paginates_open_issues_and_fails_on_cap(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """SubprocessGhClient reads across pages and fails closed if pagination cap is hit."""
    client = reminder.SubprocessGhClient()
    page1 = [
        {"number": i, "user": {"login": "github-actions[bot]"}, "body": None}
        for i in range(1, 101)
    ]
    page2 = [
        {
            "number": 101,
            "user": {"login": "github-actions[bot]"},
            "body": f"{reminder.REMINDER_MARKER}\nOn page 2",
        }
    ]

    requested_pages: list[str] = []

    def _fake_run_gh(args: Sequence[str], *, stdin_json=None) -> str:
        endpoint = args[1]
        page_vals = parse_qs(urlsplit(endpoint).query).get("page")
        assert page_vals and len(page_vals) == 1
        page = page_vals[0]
        requested_pages.append(page)
        if page == "1":
            return json.dumps(page1)
        if page == "2":
            return json.dumps(page2)
        return "[]"

    monkeypatch.setattr(client, "_run_gh", _fake_run_gh)
    issues = client.list_open_issues("UMEP-dev/SUEWS", creator="github-actions[bot]")
    assert requested_pages == ["1", "2"]
    assert len(issues) == 101
    found = reminder.find_open_reminder_issue(issues)
    assert found is not None and found["number"] == 101

    monkeypatch.setattr(
        client,
        "_run_gh",
        lambda args, *, stdin_json=None: json.dumps(page1),
    )
    with pytest.raises(RuntimeError, match="exceeded 2 pages"):
        client.list_open_issues(
            "UMEP-dev/SUEWS", creator="github-actions[bot]", max_pages=2
        )


def test_load_baseline_meta_supports_cohorts_and_rejects_empty_or_ambiguous_lanes(
    tmp_path: Path,
) -> None:
    """Schema 2 ``cohorts`` loads cleanly; ambiguous or empty lanes fail closed."""
    cohorts_path = _write_baseline(
        tmp_path / "cohorts.json",
        schema_version=2,
        generated_from_runs=("2001",),
        use_cohorts=True,
    )
    meta = reminder.load_baseline_meta(cohorts_path, check_script=CHECK_SCRIPT_PATH)
    assert meta.schema_version == 2
    assert meta.lanes_order() == ("tooling", "unit", "native", "physics")
    assert meta.lane_measured_counts["physics"] == 500

    both_payload = json.loads(cohorts_path.read_text(encoding="utf-8"))
    both_payload["lanes"] = both_payload["cohorts"]
    both_path = tmp_path / "both.json"
    both_path.write_text(json.dumps(both_payload), encoding="utf-8")
    with pytest.raises(ValueError, match="cannot define both 'lanes' and 'cohorts'"):
        reminder.load_baseline_meta(both_path, check_script=CHECK_SCRIPT_PATH)

    empty_path = tmp_path / "empty.json"
    empty_path.write_text(
        json.dumps({"schema_version": 2, "lanes": {}}), encoding="utf-8"
    )
    with pytest.raises(ValueError, match="must define required lanes"):
        reminder.load_baseline_meta(empty_path, check_script=CHECK_SCRIPT_PATH)

    # Empty lane sequence must never vacuously validate as complete artefacts.
    assert reminder.has_required_lane_artifacts([], ()) is False


def _make_per_run_evaluator(
    by_run: dict[str, dict[str, tuple[float | None, int, str, bool]]],
):
    def _eval(
        run_id: str,
        run_dir: Path,
        *,
        baseline_path: Path,
        check_script: Path,
    ) -> list[Any]:
        per_lane = by_run[run_id]
        return [
            reminder.LaneEvaluation(
                run_id=run_id,
                lane=lane,
                status=status,
                delta_percent=delta,
                scaled_total_seconds=100.0 if delta is not None else None,
                baseline_total_seconds=100.0,
                measured_count=measured,
                regressed=regressed,
            )
            for lane, (delta, measured, status, regressed) in per_lane.items()
        ]

    return _eval


def test_run_reminder_with_cohorts_baseline_rejects_docs_only_run_and_samples_complete_run(
    tmp_path: Path,
) -> None:
    """With a Schema 2 ``cohorts`` baseline, docs-only runs are skipped and complete runs sampled."""
    baseline = _write_baseline(
        tmp_path / "baseline_cohorts.json",
        schema_version=2,
        generated_from_runs=("1001", "1002"),
        use_cohorts=True,
    )
    client = FakeGitHubClient(
        merge_runs=[
            _raw_merge_run("1006", created_at="2026-12-06T20:00:00Z"),
            _raw_merge_run("1005", created_at="2026-12-06T12:00:00Z"),
        ],
        nightly_runs=[_raw_nightly_run("9002")],
        artifacts_by_run={
            "1006": [{"name": "docs-html-preview", "expired": False}],
            "1005": _complete_artifacts(),
            "9002": _complete_nightly_artifacts(),
        },
    )
    outcome = reminder.run_reminder(
        client,
        repo="UMEP-dev/SUEWS",
        baseline_path=baseline,
        check_script=CHECK_SCRIPT_PATH,
        now=NOW,
        evaluator=_make_per_run_evaluator({
            "1005": {
                "tooling": (2.5, 1600, "ok", False),
                "unit": (0.2, 2400, "ok", False),
                "native": (0.1, 900, "ok", False),
                "physics": (0.0, 500, "ok", False),
            }
        }),
    )
    assert outcome.action == "open"
    assert outcome.available_merge_run_ids == ("1005",)
    assert outcome.evaluated_run_ids == ("1005",)
    assert "1006" not in outcome.available_merge_run_ids
    assert all(run_id == "1005" for run_id, _lane in client.downloads)
    assert len(client.downloads) == 4


def test_incomplete_newest_sample_renders_na_count_delta_in_table_and_comment(
    tmp_path: Path,
) -> None:
    """When the newest sample is incomplete, count delta renders as n/a, not -baseline."""
    baseline = _write_baseline(
        tmp_path / "baseline.json",
        generated_from_runs=("1001", "1002"),
    )
    existing = {
        "number": 88,
        "user": {"login": "github-actions[bot]"},
        "body": f"{reminder.REMINDER_MARKER}\nPrior reminder body",
        "assignees": [{"login": "sunt05"}],
    }
    client = FakeGitHubClient(
        merge_runs=[
            _raw_merge_run("1006", created_at="2026-12-06T20:00:00Z"),
            _raw_merge_run("1005", created_at="2026-12-06T12:00:00Z"),
        ],
        nightly_runs=[_raw_nightly_run("9002")],
        artifacts_by_run={
            "1006": _complete_artifacts(),
            "1005": _complete_artifacts(),
            "9002": _complete_nightly_artifacts(),
        },
        open_issues=[existing],
    )
    outcome = reminder.run_reminder(
        client,
        repo="UMEP-dev/SUEWS",
        baseline_path=baseline,
        check_script=CHECK_SCRIPT_PATH,
        now=NOW,
        evaluator=_make_per_run_evaluator({
            "1006": {
                "tooling": (0.1, 1600, "ok", False),
                "unit": (0.1, 2400, "ok", False),
                "native": (0.1, 900, "ok", False),
                "physics": (None, 0, "missing", False),
            },
            "1005": {
                "tooling": (0.1, 1600, "ok", False),
                "unit": (0.1, 2400, "ok", False),
                "native": (0.1, 900, "ok", False),
                "physics": (1.2, 500, "ok", False),
            },
        }),
    )
    assert outcome.action == "update"
    assert len(client.updated_issues) == 1
    assert len(client.comments) == 1
    body = client.updated_issues[0]["body"]
    comment = client.comments[0]["body"]
    assert (
        "| `physics` | 400.00 | +1.2% | +1.2%..+1.2% | n/a | incomplete (1/2) |" in body
    )
    assert "500 (n/a)" not in body
    assert "0 (-500)" not in body
    assert "`physics` +1.2% (tests n/a)" in comment
    assert "tests -500" not in comment


def test_subprocess_client_rejects_non_list_open_issues_and_blocks_creation(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """Non-list JSON from the open-issues endpoint fails closed and prevents duplicate creation."""
    client = reminder.SubprocessGhClient()
    monkeypatch.setattr(
        client,
        "_run_gh",
        lambda args, *, stdin_json=None: json.dumps({"message": "unexpected object"}),
    )
    with pytest.raises(RuntimeError, match="Expected JSON list"):
        client.list_open_issues("UMEP-dev/SUEWS", creator="github-actions[bot]")
    with pytest.raises(RuntimeError, match="workflow_runs"):
        client.list_workflow_runs(
            "UMEP-dev/SUEWS", "build-publish_to_pypi.yml", event="merge_group"
        )
    with pytest.raises(RuntimeError, match="artifacts"):
        client.list_run_artifacts("UMEP-dev/SUEWS", "1005")

    baseline = _write_baseline(tmp_path / "baseline.json")

    bad_client = FakeGitHubClient(
        merge_runs=[_raw_merge_run("1005")],
        nightly_runs=[_raw_nightly_run("9002")],
        artifacts_by_run={
            "1005": _complete_artifacts(),
            "9002": _complete_nightly_artifacts(),
        },
    )
    monkeypatch.setattr(bad_client, "list_open_issues", client.list_open_issues)
    with pytest.raises(RuntimeError, match="Expected JSON list"):
        reminder.run_reminder(
            bad_client,
            repo="UMEP-dev/SUEWS",
            baseline_path=baseline,
            check_script=CHECK_SCRIPT_PATH,
            now=NOW,
            evaluator=_make_per_run_evaluator({
                "1005": {
                    "tooling": (3.0, 1600, "ok", False),
                    "unit": (0.0, 2400, "ok", False),
                    "native": (0.0, 900, "ok", False),
                    "physics": (0.0, 500, "ok", False),
                }
            }),
        )
    assert bad_client.created_issues == []


def test_malformed_open_issue_record_fails_closed_without_creating_duplicate(
    tmp_path: Path,
) -> None:
    """A malformed non-PR record in a valid open-issues list blocks duplicate creation."""
    baseline = _write_baseline(tmp_path / "baseline.json")

    # Bodyless GitHub issue (explicit null body) is valid and safely skipped.
    bodyless_only = [
        {"number": 42, "user": {"login": "github-actions[bot]"}, "body": None}
    ]
    assert reminder.find_open_reminder_issue(bodyless_only) is None

    for malformed in (
        [{"number": 42, "body": reminder.REMINDER_MARKER}],  # missing user.login
        [{"number": 42, "user": {"login": "github-actions[bot]"}}],  # missing body key
        ["not-a-dict"],
    ):
        client = FakeGitHubClient(
            merge_runs=[_raw_merge_run("1005")],
            nightly_runs=[_raw_nightly_run("9002")],
            artifacts_by_run={
                "1005": _complete_artifacts(),
                "9002": _complete_nightly_artifacts(),
            },
            open_issues=malformed,  # type: ignore[arg-type]
        )
        with pytest.raises(RuntimeError, match="duplicate reminder issue"):
            reminder.run_reminder(
                client,
                repo="UMEP-dev/SUEWS",
                baseline_path=baseline,
                check_script=CHECK_SCRIPT_PATH,
                now=NOW,
                evaluator=_make_per_run_evaluator({
                    "1005": {
                        "tooling": (3.0, 1600, "ok", False),
                        "unit": (0.0, 2400, "ok", False),
                        "native": (0.0, 900, "ok", False),
                        "physics": (0.0, 500, "ok", False),
                    }
                }),
            )
        assert client.created_issues == []


def test_unrounded_median_boundary_triggers_reminder_on_even_sample(
    tmp_path: Path,
) -> None:
    """An even-sized sample with exact median +1.005% exceeds 1.0% without banker-rounding away."""
    baseline = _write_baseline(
        tmp_path / "baseline.json",
        generated_from_runs=("1001", "1002"),
    )
    client = FakeGitHubClient(
        merge_runs=[
            _raw_merge_run("1006", created_at="2026-12-06T20:00:00Z"),
            _raw_merge_run("1005", created_at="2026-12-06T12:00:00Z"),
        ],
        nightly_runs=[_raw_nightly_run("9002")],
        artifacts_by_run={
            "1006": _complete_artifacts(),
            "1005": _complete_artifacts(),
            "9002": _complete_nightly_artifacts(),
        },
    )
    outcome = reminder.run_reminder(
        client,
        repo="UMEP-dev/SUEWS",
        baseline_path=baseline,
        check_script=CHECK_SCRIPT_PATH,
        max_quiet_drift_percent=1.0,
        now=NOW,
        evaluator=_make_per_run_evaluator({
            "1006": {
                "tooling": (1.01, 1600, "ok", False),
                "unit": (0.0, 2400, "ok", False),
                "native": (0.0, 900, "ok", False),
                "physics": (0.0, 500, "ok", False),
            },
            "1005": {
                "tooling": (1.00, 1600, "ok", False),
                "unit": (0.0, 2400, "ok", False),
                "native": (0.0, 900, "ok", False),
                "physics": (0.0, 500, "ok", False),
            },
        }),
    )
    assert outcome.action == "open"
    assert "tooling median" in outcome.reason


def test_evaluate_run_dir_invokes_real_check_test_duration_script(
    tmp_path: Path,
) -> None:
    """Verify subprocess invocation against the live check_test_duration.py CLI."""
    lanes = ("tooling", "unit", "native", "physics")
    baseline_lanes: dict[str, Any] = {}
    run_dir = tmp_path / "run_1234"
    for lane in lanes:
        refs = {f"test/{lane}/test_sample.py::test_r{i}": 2.0 for i in range(6)}
        baseline_lanes[lane] = {
            "total_cpu_seconds": 12.0,
            "measured_test_count": 6,
            "reference_tests": refs,
        }
        lane_dir = run_dir / lane / f"ci-metrics-{lane}-cp312-manylinux-x86_64"
        lane_dir.mkdir(parents=True, exist_ok=True)
        metrics_payload = {
            "schema_version": 2,
            "lane": lane,
            "tests": [
                {
                    "node_id": node_id,
                    "outcome": "passed",
                    "markers": [lane],
                    "marker_reasons": {},
                    "cpu_method": "os.times",
                    "cpu_seconds": {
                        "setup": 0.0,
                        "call": 2.0,
                        "teardown": 0.0,
                        "total": 2.0,
                    },
                    "wall_seconds": {
                        "setup": 0.0,
                        "call": 2.4,
                        "teardown": 0.0,
                        "total": 2.4,
                    },
                }
                for node_id in refs
            ],
        }
        (lane_dir / f"{lane}.json").write_text(
            json.dumps(metrics_payload), encoding="utf-8"
        )

    baseline_path = tmp_path / "baseline.json"
    baseline_path.write_text(
        json.dumps({
            "schema_version": 2,
            "generated_from_runs": ["1000"],
            "lanes": baseline_lanes,
        }),
        encoding="utf-8",
    )

    evals = reminder.evaluate_run_dir(
        "1234",
        run_dir,
        baseline_path=baseline_path,
        check_script=CHECK_SCRIPT_PATH,
    )
    by_lane = {item.lane: item for item in evals}
    assert set(by_lane) == set(lanes)
    for lane in lanes:
        assert by_lane[lane].status == "ok"
        assert by_lane[lane].delta_percent == pytest.approx(0.0, abs=0.2)
        assert by_lane[lane].measured_count == 6
        assert by_lane[lane].regressed is False


def test_main_rejects_invalid_sample_runs_and_env(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    with pytest.raises(SystemExit, match="between 1 and 15"):
        reminder.main(["--sample-runs", "0"])
    with pytest.raises(SystemExit, match="between 1 and 15"):
        reminder.main(["--sample-runs", "16"])
    for bad_threshold in ("nan", "inf", "-inf", "-1"):
        with pytest.raises(SystemExit, match="finite non-negative"):
            reminder.main([f"--max-quiet-drift-percent={bad_threshold}"])
    monkeypatch.setenv("INPUT_SAMPLE_RUNS", "not-an-int")
    with pytest.raises(SystemExit, match="INPUT_SAMPLE_RUNS must be an integer"):
        reminder.main([])


@pytest.mark.smoke
@pytest.mark.core
def test_workflow_route_job_rejects_case_variant_master(tmp_path: Path) -> None:
    """Checkout-free route job must match refs/heads/master case-sensitively."""
    wf = yaml.safe_load(WORKFLOW_PATH.read_text(encoding="utf-8"))
    route_job = wf["jobs"]["route"]
    assert route_job["permissions"] == {}
    assert route_job["timeout-minutes"] <= 10
    assert all("uses" not in step for step in route_job["steps"])
    route_step = route_job["steps"][0]
    assert route_step["env"]["CURRENT_REF"] == "${{ github.ref }}"
    assert "${{" not in route_step["run"]

    if shutil.which("bash") is None:
        pytest.skip("requires bash")

    for ref, expected in (
        ("refs/heads/master", "is_default_branch=true"),
        ("refs/heads/MASTER", "is_default_branch=false"),
        ("refs/heads/feature-branch", "is_default_branch=false"),
    ):
        gh_out = tmp_path / f"gh_out_{ref.rsplit('/', 1)[-1]}.txt"
        gh_out.write_text("", encoding="utf-8")
        proc = subprocess.run(
            ["bash", "-euo", "pipefail", "-c", route_step["run"]],
            env=dict(os.environ, CURRENT_REF=ref, GITHUB_OUTPUT=str(gh_out)),
            capture_output=True,
            text=True,
            encoding="utf-8",
            check=False,
        )
        assert proc.returncode == 0, proc.stderr
        assert gh_out.read_text(encoding="utf-8").strip() == expected


@pytest.mark.smoke
@pytest.mark.core
def test_workflow_contract_security_permissions_and_pins() -> None:
    raw_text = WORKFLOW_PATH.read_text(encoding="utf-8")
    wf = yaml.safe_load(raw_text)
    triggers = wf.get(True, wf.get("on", {}))
    assert "schedule" in triggers
    assert "workflow_dispatch" in triggers
    assert wf["permissions"] == {}

    jobs = wf["jobs"]
    assert set(jobs) == {"route", "remind", "preview"}

    remind_job = jobs["remind"]
    assert remind_job["needs"] == "route"
    assert remind_job["if"] == "needs.route.outputs.is_default_branch == 'true'"
    assert remind_job["permissions"] == {
        "contents": "read",
        "actions": "read",
        "issues": "write",
    }
    assert remind_job["timeout-minutes"] <= 30
    assert remind_job["concurrency"]["cancel-in-progress"] is False
    assert remind_job["steps"][0]["with"]["ref"] == "refs/heads/master"

    preview_job = jobs["preview"]
    assert preview_job["needs"] == "route"
    assert (
        preview_job["if"]
        == "github.event_name == 'workflow_dispatch' && needs.route.outputs.is_default_branch != 'true'"
    )
    assert preview_job["permissions"] == {
        "contents": "read",
        "actions": "read",
        "issues": "read",
    }
    assert preview_job["timeout-minutes"] <= 30

    for job_name in ("remind", "preview"):
        job = jobs[job_name]
        if job_name != "remind":
            assert job["permissions"].get("issues") != "write"
        steps = job["steps"]
        checkout = steps[0]
        assert checkout["uses"].startswith("actions/checkout@")
        assert checkout["with"]["persist-credentials"] is False
        sparse = checkout["with"]["sparse-checkout"]
        for required_path in (
            "scripts/lint/check_cost_markers.py",
            "scripts/lint/check_test_duration.py",
            "scripts/lint/test_duration_baseline.json",
            ".github/scripts",
        ):
            assert required_path in sparse

        for step in steps:
            if "uses" in step:
                assert _SHA_PIN_RE.fullmatch(step["uses"]), step["uses"]
            if "run" in step:
                assert "${{" not in step["run"], "Pass expressions via env:, not run:"
                assert step["env"]["REMINDER_REF"] == "${{ github.ref }}"
                if job_name == "preview":
                    assert step["env"]["INPUT_DRY_RUN"] == "true"

    path_filters = yaml.safe_load(PATH_FILTERS_PATH.read_text(encoding="utf-8"))
    assert ".github/workflows/duration-baseline-reminder.yml" in path_filters["ci"]
