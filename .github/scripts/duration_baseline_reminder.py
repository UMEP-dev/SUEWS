#!/usr/bin/env python3
"""Weekly reminder check for the Gate G6 CI test-duration baseline.

Inspects recent green ``merge_group`` runs targeting the default branch and
evaluates a small sample against ``scripts/lint/test_duration_baseline.json``
using ``scripts/lint/check_test_duration.py`` directly (no duplicated estimator
logic).  When the baseline has drifted or new tests have been added, opens or
updates one rolling reminder issue assigned to and tagging the maintainer, with
the per-lane drift summary, verified recent source run IDs (split into newer
versus already-committed runs) and a pointer to the documented regeneration
procedure in ``scripts/lint/check_test_duration.py``.  When the baseline is
already current and within bounds, skips quietly without opening or closing any
issue (the maintainer closes the reminder once they refresh the baseline).

Designed to run under the built-in ``GITHUB_TOKEN`` with zero extra secrets
(``contents: read``, ``actions: read``, ``issues: write``).
"""

from __future__ import annotations

import argparse
from collections.abc import Sequence
from dataclasses import dataclass
from datetime import UTC, datetime, timedelta
import importlib.util
import json
import math
import os
from pathlib import Path
import re
import statistics
import subprocess
import sys
import tempfile
from types import ModuleType
from typing import Any, Protocol
from urllib.parse import urlencode

REPO_ROOT = Path(__file__).resolve().parents[2]
DEFAULT_BASELINE_PATH = REPO_ROOT / "scripts/lint/test_duration_baseline.json"
DEFAULT_CHECK_SCRIPT = REPO_ROOT / "scripts/lint/check_test_duration.py"
DEFAULT_WORKFLOW_FILE = "build-publish_to_pypi.yml"
DEFAULT_BRANCH = "master"
DEFAULT_ASSIGNEE = "sunt05"
DEFAULT_BOT_LOGIN = "github-actions[bot]"
# Bounded creation-time lookback window (in days) for workflow run discovery;
# each candidate run's artefacts are still verified against live `expired`
# metadata (note: an older run created before this cutoff and rerun later is
# outside this bounded scan).
DEFAULT_RETENTION_DAYS = 15
DEFAULT_SAMPLE_RUNS = 5
DEFAULT_MAX_SOURCE_RUNS = 35
DEFAULT_MAX_NIGHTLY_RUNS = 5
# GitHub's filtered workflow-runs endpoint caps responses at 1,000 results
# (10 pages x 100). Stopping here lets us mark the scan incomplete reliably
# instead of requesting page 11 beyond the service boundary.
DEFAULT_MAX_RUN_PAGES = 10
DEFAULT_MAX_ARTIFACT_PAGES = 20
DEFAULT_MAX_QUIET_DRIFT_PERCENT = 1.0
MAX_SHARD_TOTAL = 64

REMINDER_MARKER = "<!-- duration-baseline-reminder -->"
REMINDER_TITLE = "Test duration baseline drift summary (weekly reminder)"
REMINDER_LABELS = (
    "1-maintenance",
    "2-infra:ci",
    "2-infra:test",
    "3-P2",
    "4-ready",
)

LINUX_LANES = ("tooling", "unit", "native", "physics")
MERGE_GROUP_SHARDED_LANES = ("unit", "native", "physics")
_DIGITS_RE = re.compile(r"^\d+$")
_LANE_RE = re.compile(r"^[a-z0-9_]+$")
_SAFE_CONTROL_RE = re.compile(r"[\x00-\x08\x0b-\x1f\x7f]")
_CHECK_DURATION_MODULES: dict[Path, ModuleType] = {}


@dataclass(frozen=True)
class BaselineMeta:
    """Summary of the committed duration baseline JSON."""

    schema_version: int
    generated_from_runs: tuple[str, ...]
    lane_totals: dict[str, float]
    lane_measured_counts: dict[str, int]
    lane_reference_counts: dict[str, int]
    all_tier_runs: tuple[str, ...]

    def lanes_order(self) -> tuple[str, ...]:
        """Return lane names in canonical Linux order followed by any extras."""
        ordered = [lane for lane in LINUX_LANES if lane in self.lane_totals]
        extras = sorted(lane for lane in self.lane_totals if lane not in ordered)
        return (*ordered, *extras)


@dataclass(frozen=True)
class WorkflowRun:
    """Minimal metadata for one completed green workflow run."""

    run_id: str
    created_at: str
    head_sha: str
    head_branch: str
    event: str


@dataclass(frozen=True)
class LaneEvaluation:
    """Evaluation of one lane from one sampled run."""

    run_id: str
    lane: str
    status: str
    delta_percent: float | None
    scaled_total_seconds: float | None
    baseline_total_seconds: float
    measured_count: int
    regressed: bool


@dataclass(frozen=True)
class LaneDriftSummary:
    """Aggregated drift statistics for one lane across sampled runs."""

    lane: str
    baseline_total_seconds: float
    baseline_measured_count: int
    sample_count: int
    incomplete_count: int
    median_delta_percent: float | None
    min_delta_percent: float | None
    max_delta_percent: float | None
    latest_measured_count: int | None
    measured_delta: int | None
    any_regressed: bool


@dataclass(frozen=True)
class ReminderOutcome:
    """Decision and rendered output from one reminder check."""

    action: str  # "open", "update", "skip"
    reason: str
    issue_number: int | None
    summary_markdown: str
    evaluated_run_ids: tuple[str, ...]
    available_merge_run_ids: tuple[str, ...]
    available_nightly_run_ids: tuple[str, ...]


class GitHubClient(Protocol):
    """Minimal GitHub API + artefact download surface for dependency injection."""

    def list_workflow_runs(
        self,
        repo: str,
        workflow_file: str,
        *,
        event: str,
        branch: str | None = None,
        created_after: datetime | None = None,
        max_pages: int = DEFAULT_MAX_RUN_PAGES,
    ) -> tuple[list[dict[str, Any]], bool]:
        """List successful workflow runs matching ``event`` within ``created_after``.

        Returns ``(runs, truncated)`` where ``truncated`` is True if ``max_pages``
        was exhausted before reaching ``created_after`` or the end of the listing.
        """
        ...

    def list_run_artifacts(self, repo: str, run_id: str) -> list[dict[str, Any]]:
        """List artefacts uploaded by workflow run ``run_id``."""
        ...

    def download_lane_artifacts(
        self, repo: str, run_id: str, lane: str, dest_dir: Path
    ) -> None:
        """Download all Linux cp312 metrics artefacts for ``lane`` into ``dest_dir``."""
        ...

    def list_open_issues(self, repo: str, *, creator: str) -> list[dict[str, Any]]:
        """List open issues created by ``creator``."""
        ...

    def create_issue(
        self,
        repo: str,
        *,
        title: str,
        body: str,
        labels: Sequence[str],
        assignees: Sequence[str],
    ) -> int:
        """Create an issue and return its issue number."""
        ...

    def update_issue(
        self,
        repo: str,
        issue_number: int,
        *,
        body: str,
    ) -> None:
        """Update an existing issue's body."""
        ...

    def add_assignees(
        self,
        repo: str,
        issue_number: int,
        assignees: Sequence[str],
    ) -> None:
        """Add assignees to an issue without replacing existing co-assignees."""
        ...

    def comment_issue(self, repo: str, issue_number: int, body: str) -> None:
        """Post a comment on ``issue_number``."""
        ...


class SubprocessGhClient:
    """Production client backed by the pre-installed ``gh`` CLI."""

    @staticmethod
    def _run_gh(
        args: Sequence[str],
        *,
        stdin_json: dict[str, Any] | None = None,
    ) -> str:
        input_text = json.dumps(stdin_json) if stdin_json is not None else None
        proc = subprocess.run(
            ["gh", *args],
            input=input_text,
            capture_output=True,
            text=True,
            encoding="utf-8",
            check=False,
        )
        if proc.returncode != 0:
            detail = _sanitise_text((proc.stderr or proc.stdout).strip())
            raise RuntimeError(
                f"gh {' '.join(args[:3])} failed ({proc.returncode}): {detail}"
            )
        return proc.stdout

    def list_workflow_runs(
        self,
        repo: str,
        workflow_file: str,
        *,
        event: str,
        branch: str | None = None,
        created_after: datetime | None = None,
        max_pages: int = DEFAULT_MAX_RUN_PAGES,
    ) -> tuple[list[dict[str, Any]], bool]:
        """List successful workflow runs matching ``event`` within ``created_after``."""
        runs: list[dict[str, Any]] = []
        for page in range(1, max_pages + 1):
            params: dict[str, str | int] = {
                "event": event,
                "status": "success",
                "per_page": 100,
                "page": page,
            }
            if branch:
                params["branch"] = branch
            endpoint = (
                f"repos/{repo}/actions/workflows/{workflow_file}/runs"
                f"?{urlencode(params)}"
            )
            payload = json.loads(self._run_gh(["api", endpoint]))
            if not isinstance(payload, dict) or not isinstance(
                payload.get("workflow_runs"), list
            ):
                raise RuntimeError(
                    f"Expected JSON object with 'workflow_runs' list from {endpoint}."
                )
            batch = list(payload["workflow_runs"])
            runs.extend(batch)
            if len(batch) < 100:
                return runs, False
            if created_after is not None:
                timestamps = [
                    _parse_iso_utc(str(item["created_at"]))
                    for item in batch
                    if item.get("created_at")
                ]
                if timestamps and min(timestamps) < created_after:
                    return runs, False
        return runs, True

    def list_run_artifacts(
        self, repo: str, run_id: str, *, max_pages: int = DEFAULT_MAX_ARTIFACT_PAGES
    ) -> list[dict[str, Any]]:
        """List artefacts uploaded by workflow run ``run_id`` across all pages."""
        _require_run_id(run_id)
        artifacts: list[dict[str, Any]] = []
        for page in range(1, max_pages + 1):
            params = urlencode({"per_page": 100, "page": page})
            endpoint = f"repos/{repo}/actions/runs/{run_id}/artifacts?{params}"
            payload = json.loads(self._run_gh(["api", endpoint]))
            if not isinstance(payload, dict) or not isinstance(
                payload.get("artifacts"), list
            ):
                raise RuntimeError(
                    f"Expected JSON object with 'artifacts' list from {endpoint}."
                )
            batch = list(payload["artifacts"])
            artifacts.extend(batch)
            if len(batch) < 100:
                return artifacts
        raise RuntimeError(
            f"Artefact listing for run {run_id} exceeded {max_pages} pages; "
            "refusing to treat a truncated artefact inventory as complete."
        )

    def download_lane_artifacts(
        self, repo: str, run_id: str, lane: str, dest_dir: Path
    ) -> None:
        """Download all Linux cp312 metrics artefacts for ``lane`` into ``dest_dir``."""
        _require_run_id(run_id)
        _require_lane(lane)
        dest_dir.mkdir(parents=True, exist_ok=True)
        pattern = f"ci-metrics-{lane}-cp312-manylinux-x86_64*"
        self._run_gh([
            "run",
            "download",
            run_id,
            "-R",
            repo,
            "-p",
            pattern,
            "-D",
            str(dest_dir),
        ])

    def list_open_issues(
        self, repo: str, *, creator: str, max_pages: int = 50
    ) -> list[dict[str, Any]]:
        """List open issues created by ``creator`` across all pages."""
        issues: list[dict[str, Any]] = []
        for page in range(1, max_pages + 1):
            params = urlencode({
                "state": "open",
                "creator": creator,
                "per_page": 100,
                "page": page,
            })
            endpoint = f"repos/{repo}/issues?{params}"
            payload = json.loads(self._run_gh(["api", endpoint]))
            if not isinstance(payload, list):
                raise RuntimeError(
                    f"Expected JSON list from {endpoint}, got {type(payload).__name__}; "
                    "refusing to risk creating a duplicate reminder issue."
                )
            for item in payload:
                _validate_open_issue_record(item)
            batch = list(payload)
            issues.extend(batch)
            if len(batch) < 100:
                return issues
        raise RuntimeError(
            f"Open issue lookup for creator={creator!r} exceeded {max_pages} pages; "
            "refusing to risk creating a duplicate reminder issue."
        )

    def create_issue(
        self,
        repo: str,
        *,
        title: str,
        body: str,
        labels: Sequence[str],
        assignees: Sequence[str],
    ) -> int:
        """Create an issue and return its issue number."""
        payload: dict[str, Any] = {
            "title": title,
            "body": body,
            "labels": list(labels),
        }
        if assignees:
            payload["assignees"] = list(assignees)
        out = self._run_gh(
            ["api", f"repos/{repo}/issues", "--method", "POST", "--input", "-"],
            stdin_json=payload,
        )
        return int(json.loads(out)["number"])

    def update_issue(
        self,
        repo: str,
        issue_number: int,
        *,
        body: str,
    ) -> None:
        """Update an existing issue's body."""
        self._run_gh(
            [
                "api",
                f"repos/{repo}/issues/{issue_number}",
                "--method",
                "PATCH",
                "--input",
                "-",
            ],
            stdin_json={"body": body},
        )

    def add_assignees(
        self,
        repo: str,
        issue_number: int,
        assignees: Sequence[str],
    ) -> None:
        """Add assignees via GitHub's additive assignees endpoint."""
        if not assignees:
            return
        self._run_gh(
            [
                "api",
                f"repos/{repo}/issues/{issue_number}/assignees",
                "--method",
                "POST",
                "--input",
                "-",
            ],
            stdin_json={"assignees": list(assignees)},
        )

    def comment_issue(self, repo: str, issue_number: int, body: str) -> None:
        """Post a comment on ``issue_number``."""
        self._run_gh(
            [
                "api",
                f"repos/{repo}/issues/{issue_number}/comments",
                "--method",
                "POST",
                "--input",
                "-",
            ],
            stdin_json={"body": body},
        )


def _sanitise_text(value: str) -> str:
    """Keep user-facing output ASCII-only and free of control characters."""
    cleaned = _SAFE_CONTROL_RE.sub("", value)
    return cleaned.encode("ascii", errors="replace").decode("ascii")


def _require_run_id(run_id: str) -> str:
    if not _DIGITS_RE.fullmatch(run_id):
        raise ValueError(f"Expected numeric workflow run id, got {run_id!r}")
    return run_id


def _require_lane(lane: str) -> str:
    if not _LANE_RE.fullmatch(lane):
        raise ValueError(f"Expected safe lane name, got {lane!r}")
    return lane


def _parse_iso_utc(raw: str) -> datetime:
    text = raw.strip()
    if text.endswith("Z"):
        text = text[:-1] + "+00:00"
    dt = datetime.fromisoformat(text)
    if dt.tzinfo is None:
        return dt.replace(tzinfo=UTC)
    return dt.astimezone(UTC)


def _load_check_duration_module(check_script: Path) -> ModuleType | None:
    """Dynamically load ``check_test_duration.py`` to reuse its baseline loader."""
    resolved = check_script.resolve()
    if not resolved.is_file():
        return None
    cached = _CHECK_DURATION_MODULES.get(resolved)
    if cached is not None:
        return cached
    spec = importlib.util.spec_from_file_location(
        "_suews_check_test_duration", resolved
    )
    if spec is None or spec.loader is None:
        return None
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    _CHECK_DURATION_MODULES[resolved] = module
    return module


def _load_baseline_meta_fallback(
    payload: dict[str, Any],
    schema_version: int,
    path: Path,
) -> BaselineMeta:
    """Parse a future baseline schema not yet handled by ``check_test_duration.py``."""
    has_lanes = "lanes" in payload
    has_cohorts = "cohorts" in payload
    if schema_version == 1:
        raw_lanes = payload.get("lanes")
    else:
        if has_lanes and has_cohorts:
            raise ValueError(
                f"{path}: baseline schema {schema_version} cannot define both "
                "'lanes' and 'cohorts'"
            )
        raw_lanes = payload.get("lanes") if has_lanes else payload.get("cohorts")
    if not isinstance(raw_lanes, dict) or not raw_lanes:
        raise ValueError(
            f"{path}: baseline must define a non-empty 'lanes' or 'cohorts' mapping"
        )
    generated = tuple(str(item) for item in payload.get("generated_from_runs") or ())
    lane_totals: dict[str, float] = {}
    lane_measured: dict[str, int] = {}
    lane_refs: dict[str, int] = {}
    for lane, entry in raw_lanes.items():
        safe_lane = _require_lane(str(lane))
        if not isinstance(entry, dict):
            raise ValueError(f"{path}: lane {safe_lane!r} must be an object")
        lane_totals[safe_lane] = float(entry["total_cpu_seconds"])
        lane_measured[safe_lane] = int(entry["measured_test_count"])
        lane_refs[safe_lane] = len(entry.get("reference_tests") or {})
    tiers = payload.get("tiers") or {}
    all_tier = tiers.get("all") if isinstance(tiers, dict) else None
    all_tier_runs = (
        tuple(str(item) for item in all_tier.get("generated_from_runs") or ())
        if isinstance(all_tier, dict)
        else ()
    )
    return BaselineMeta(
        schema_version=schema_version,
        generated_from_runs=generated,
        lane_totals=lane_totals,
        lane_measured_counts=lane_measured,
        lane_reference_counts=lane_refs,
        all_tier_runs=all_tier_runs,
    )


def load_baseline_meta(
    path: Path,
    *,
    check_script: Path = DEFAULT_CHECK_SCRIPT,
) -> BaselineMeta:
    """Read schema version, source runs and per-lane totals from the baseline JSON.

    Uses ``check_test_duration.load_baseline`` for schemas supported by the
    estimator (Schemas 1 to 3, including Schema 2 ``cohorts`` baselines) and
    falls back to strict schema-agnostic validation for future schemas (such
    as Schema 4).
    """
    payload = json.loads(path.read_text(encoding="utf-8"))
    if not isinstance(payload, dict):
        raise ValueError(f"{path}: baseline root must be a JSON object")
    schema_version = payload.get("schema_version")
    if (
        not isinstance(schema_version, int)
        or isinstance(schema_version, bool)
        or schema_version < 1
    ):
        raise ValueError(
            f"{path}: baseline schema_version must be a positive integer, got {schema_version!r}"
        )

    guard = _load_check_duration_module(check_script)
    supported = (
        getattr(guard, "SUPPORTED_BASELINE_SCHEMA_VERSIONS", ())
        if guard is not None
        else ()
    )
    if guard is not None and schema_version in supported:
        parsed = guard.load_baseline(path)
        lane_totals = {
            _require_lane(str(lane)): float(entry.total_cpu_seconds)
            for lane, entry in parsed.lanes.items()
        }
        lane_measured = {
            str(lane): int(entry.measured_test_count)
            for lane, entry in parsed.lanes.items()
        }
        lane_refs = {
            str(lane): len(entry.reference_tests)
            for lane, entry in parsed.lanes.items()
        }
        if not lane_totals:
            raise ValueError(f"{path}: baseline contains no lanes")
        all_tier = parsed.tiers.get("all")
        all_tier_runs = tuple(all_tier.generated_from_runs) if all_tier else ()
        return BaselineMeta(
            schema_version=int(parsed.schema_version),
            generated_from_runs=tuple(str(item) for item in parsed.generated_from_runs),
            lane_totals=lane_totals,
            lane_measured_counts=lane_measured,
            lane_reference_counts=lane_refs,
            all_tier_runs=all_tier_runs,
        )

    return _load_baseline_meta_fallback(payload, schema_version, path)


def filter_merge_group_runs(
    raw_runs: Sequence[dict[str, Any]],
    *,
    default_branch: str,
    now: datetime,
    retention_days: int,
    limit: int | None = None,
) -> list[WorkflowRun]:
    """Keep green ``merge_group`` runs targeting ``default_branch`` within the lookback window."""
    prefix = f"gh-readonly-queue/{default_branch}/"
    cutoff = now - timedelta(days=retention_days)
    selected: list[WorkflowRun] = []
    seen: set[str] = set()
    for item in raw_runs:
        if item.get("status") != "completed" or item.get("conclusion") != "success":
            continue
        if item.get("event") != "merge_group":
            continue
        head_branch = str(item.get("head_branch") or "")
        if not head_branch.startswith(prefix):
            continue
        run_id = str(item.get("id") or "")
        if not _DIGITS_RE.fullmatch(run_id) or run_id in seen:
            continue
        created_raw = str(item.get("created_at") or "")
        if not created_raw:
            continue
        if _parse_iso_utc(created_raw) < cutoff:
            continue
        seen.add(run_id)
        selected.append(
            WorkflowRun(
                run_id=run_id,
                created_at=created_raw,
                head_sha=str(item.get("head_sha") or ""),
                head_branch=head_branch,
                event="merge_group",
            )
        )
    selected.sort(
        key=lambda run: (_parse_iso_utc(run.created_at), int(run.run_id)),
        reverse=True,
    )
    return selected if limit is None else selected[:limit]


def filter_nightly_runs(
    raw_runs: Sequence[dict[str, Any]],
    *,
    default_branch: str,
    now: datetime,
    retention_days: int,
    limit: int | None = None,
) -> list[WorkflowRun]:
    """Keep green scheduled nightly runs on ``default_branch`` within the lookback window."""
    cutoff = now - timedelta(days=retention_days)
    selected: list[WorkflowRun] = []
    seen: set[str] = set()
    for item in raw_runs:
        if item.get("status") != "completed" or item.get("conclusion") != "success":
            continue
        if item.get("event") != "schedule":
            continue
        head_branch = str(item.get("head_branch") or "")
        if head_branch != default_branch:
            continue
        run_id = str(item.get("id") or "")
        if not _DIGITS_RE.fullmatch(run_id) or run_id in seen:
            continue
        created_raw = str(item.get("created_at") or "")
        if not created_raw:
            continue
        if _parse_iso_utc(created_raw) < cutoff:
            continue
        seen.add(run_id)
        selected.append(
            WorkflowRun(
                run_id=run_id,
                created_at=created_raw,
                head_sha=str(item.get("head_sha") or ""),
                head_branch=head_branch,
                event="schedule",
            )
        )
    selected.sort(
        key=lambda run: (_parse_iso_utc(run.created_at), int(run.run_id)),
        reverse=True,
    )
    return selected if limit is None else selected[:limit]


def _lane_artifacts_complete(
    all_names: Sequence[str],
    live_names: Sequence[str],
    lane: str,
    *,
    require_sharded: bool = False,
) -> bool:
    """Return True when ``lane`` has a complete unexpired unsharded or sharded artefact set.

    When a lane uploads sharded artefacts (or ``require_sharded`` is True, as on
    split Linux ``merge_group`` runs where the wheel job uploads an untested
    unsharded physics bundle alongside the split shards), every shard ``1..N``
    must be present, unique and unexpired with one consistent shard total
    ``2 <= N <= MAX_SHARD_TOTAL``.
    """
    exact = f"ci-metrics-{lane}-cp312-manylinux-x86_64"
    shard_prefix = f"{exact}-shard-"
    shard_re = re.compile(rf"^{re.escape(exact)}-shard-(\d+)-of-(\d+)$")

    all_shard_names = [name for name in all_names if name.startswith(shard_prefix)]
    if not all_shard_names:
        return False if require_sharded else (exact in live_names)

    live_shard_names = [name for name in live_names if name.startswith(shard_prefix)]
    if not live_shard_names:
        return False

    totals: set[int] = set()
    indices: set[int] = set()
    for name in live_shard_names:
        match = shard_re.fullmatch(name)
        if match is None:
            return False
        shard_idx = int(match.group(1))
        shard_total = int(match.group(2))
        if (
            shard_total < 2
            or shard_total > MAX_SHARD_TOTAL
            or not (1 <= shard_idx <= shard_total)
            or shard_idx in indices
        ):
            return False
        totals.add(shard_total)
        indices.add(shard_idx)
    return len(totals) == 1 and len(indices) == next(iter(totals))


def has_required_lane_artifacts(
    artifacts: Sequence[dict[str, Any]],
    lanes: Sequence[str] = LINUX_LANES,
    *,
    require_sharded_lanes: Sequence[str] = (),
) -> bool:
    """Return True when every Linux cp312 lane has a complete unexpired artefact set."""
    if not lanes:
        return False
    lane_prefixes = tuple(f"ci-metrics-{lane}-cp312-manylinux-x86_64" for lane in lanes)
    all_names: list[str] = []
    live_names: list[str] = []
    for art in artifacts:
        if not isinstance(art, dict):
            return False
        name = str(art.get("name") or "")
        all_names.append(name)
        is_relevant = any(
            name == prefix or name.startswith(f"{prefix}-shard-")
            for prefix in lane_prefixes
        )
        expired = art.get("expired")
        if is_relevant and not isinstance(expired, bool):
            return False
        if expired is False:
            live_names.append(name)
    sharded_set = set(require_sharded_lanes)
    return all(
        _lane_artifacts_complete(
            all_names, live_names, lane, require_sharded=(lane in sharded_set)
        )
        for lane in lanes
    )


def evaluate_run_dir(
    run_id: str,
    run_dir: Path,
    *,
    baseline_path: Path,
    check_script: Path,
) -> list[LaneEvaluation]:
    """Run ``check_test_duration.py --json`` on one downloaded run directory."""
    with tempfile.TemporaryDirectory() as tmp_dir:
        report_path = Path(tmp_dir) / "report.json"
        proc = subprocess.run(
            [
                sys.executable,
                str(check_script),
                str(run_dir),
                "--baseline",
                str(baseline_path),
                "--tier",
                "physics-full",
                "--no-changed-test-files",
                "--json",
                str(report_path),
            ],
            capture_output=True,
            text=True,
            encoding="utf-8",
            check=False,
        )
        if proc.returncode not in {0, 1} or not report_path.is_file():
            detail = _sanitise_text((proc.stderr or proc.stdout).strip())
            raise RuntimeError(
                f"check_test_duration.py failed on run {run_id} (exit {proc.returncode}): {detail}"
            )
        payload = json.loads(report_path.read_text(encoding="utf-8"))

    results: list[LaneEvaluation] = []
    for lane, entry in (payload.get("lanes") or {}).items():
        results.append(
            LaneEvaluation(
                run_id=run_id,
                lane=lane,
                status=str(entry.get("status") or "unknown"),
                delta_percent=(
                    None
                    if entry.get("delta_percent") is None
                    else float(entry["delta_percent"])
                ),
                scaled_total_seconds=(
                    None
                    if entry.get("scaled_total_seconds") is None
                    else float(entry["scaled_total_seconds"])
                ),
                baseline_total_seconds=float(entry["baseline_total_seconds"]),
                measured_count=int(entry.get("measured_count") or 0),
                regressed=bool(entry.get("regressed", False)),
            )
        )
    return results


def summarise_lane_drift(
    baseline: BaselineMeta,
    evaluations: Sequence[LaneEvaluation],
    ordered_run_ids: Sequence[str],
) -> list[LaneDriftSummary]:
    """Aggregate per-lane drift across sampled runs (newest run first)."""
    by_lane: dict[str, list[LaneEvaluation]] = {
        lane: [] for lane in baseline.lanes_order()
    }
    for item in evaluations:
        if item.lane in by_lane:
            by_lane[item.lane].append(item)

    newest_rank = {run_id: idx for idx, run_id in enumerate(ordered_run_ids)}
    summaries: list[LaneDriftSummary] = []
    for lane, lane_items in by_lane.items():
        lane_items_sorted = sorted(
            lane_items, key=lambda x: newest_rank.get(x.run_id, len(ordered_run_ids))
        )
        deltas = [
            item.delta_percent
            for item in lane_items_sorted
            if item.delta_percent is not None and item.status in {"ok", "regressed"}
        ]
        incomplete_count = sum(
            1 for item in lane_items_sorted if item.status not in {"ok", "regressed"}
        )
        newest_item = lane_items_sorted[0] if lane_items_sorted else None
        latest_measured = (
            newest_item.measured_count
            if newest_item is not None and newest_item.status in {"ok", "regressed"}
            else None
        )
        baseline_measured = baseline.lane_measured_counts[lane]
        summaries.append(
            LaneDriftSummary(
                lane=lane,
                baseline_total_seconds=baseline.lane_totals[lane],
                baseline_measured_count=baseline_measured,
                sample_count=len(lane_items_sorted),
                incomplete_count=incomplete_count,
                median_delta_percent=(
                    float(statistics.median(deltas)) if deltas else None
                ),
                min_delta_percent=float(min(deltas)) if deltas else None,
                max_delta_percent=float(max(deltas)) if deltas else None,
                latest_measured_count=latest_measured,
                measured_delta=(
                    None
                    if latest_measured is None
                    else latest_measured - baseline_measured
                ),
                any_regressed=any(item.regressed for item in lane_items_sorted),
            )
        )
    return summaries


def _newest_committed_run_id(baseline: BaselineMeta) -> int | None:
    numeric = [
        int(run_id)
        for run_id in baseline.generated_from_runs
        if _DIGITS_RE.fullmatch(run_id)
    ]
    return max(numeric) if numeric else None


def _is_run_newer_than_baseline(run_id: str, baseline: BaselineMeta) -> bool:
    """Return True when ``run_id`` is strictly newer than the newest committed run."""
    newest_committed = _newest_committed_run_id(baseline)
    if newest_committed is not None and _DIGITS_RE.fullmatch(run_id):
        return int(run_id) > newest_committed
    return run_id not in set(baseline.generated_from_runs)


def _is_non_default_ref(github_ref: str | None, default_branch: str) -> bool:
    """Return True when running in Actions on a ref other than ``refs/heads/<default_branch>``."""
    if not github_ref or not github_ref.strip():
        return False
    return github_ref.strip() != f"refs/heads/{default_branch}"


def _format_drift_reasons(
    lane_summaries: Sequence[LaneDriftSummary],
    max_quiet_drift_percent: float,
) -> str:
    """Summarise why drift or suite growth triggered a reminder."""
    reasons: list[str] = []
    for summary in lane_summaries:
        if summary.any_regressed:
            reasons.append(f"{summary.lane} exceeded +10%")
        elif summary.incomplete_count > 0:
            reasons.append(
                f"{summary.lane} had {summary.incomplete_count} incomplete sample(s)"
            )
        elif (
            summary.median_delta_percent is not None
            and abs(summary.median_delta_percent) > max_quiet_drift_percent
        ):
            reasons.append(
                f"{summary.lane} median {summary.median_delta_percent:+.1f}%"
            )
        elif summary.measured_delta:
            reasons.append(f"{summary.lane} tests {summary.measured_delta:+d}")
    return "; ".join(reasons) if reasons else "Baseline drift detected."


def should_skip_reminder(
    baseline: BaselineMeta,
    available_merge_runs: Sequence[WorkflowRun],
    lane_summaries: Sequence[LaneDriftSummary],
    *,
    max_quiet_drift_percent: float,
    no_new_candidates: bool = False,
    merge_scan_truncated: bool = False,
) -> tuple[bool, str]:
    """Return ``(skip, reason)`` deciding whether to post or skip the weekly reminder."""
    if not math.isfinite(max_quiet_drift_percent) or max_quiet_drift_percent < 0.0:
        raise ValueError("max_quiet_drift_percent must be a finite non-negative number")
    if no_new_candidates:
        return (
            True,
            "No new measurable green merge_group runs since the committed baseline.",
        )

    if not available_merge_runs:
        suffix = (
            " (merge_group run listing hit pagination cap; scan incomplete)"
            if merge_scan_truncated
            else ""
        )
        return (
            True,
            "No green merge_group runs with complete unexpired Linux cp312 metrics artefacts "
            f"found within the creation-time lookback window{suffix}.",
        )

    new_runs = [
        run
        for run in available_merge_runs
        if _is_run_newer_than_baseline(run.run_id, baseline)
    ]
    if not new_runs:
        return (
            True,
            "No new measurable green merge_group runs since the committed baseline.",
        )

    if not lane_summaries or any(s.sample_count == 0 for s in lane_summaries):
        return False, "Missing lane samples; attention needed."

    all_quiet = all(
        not summary.any_regressed
        and summary.incomplete_count == 0
        and summary.median_delta_percent is not None
        and summary.measured_delta is not None
        and abs(summary.median_delta_percent) <= max_quiet_drift_percent
        and summary.measured_delta == 0
        for summary in lane_summaries
    )
    if all_quiet:
        return (
            True,
            f"All lanes within +-{max_quiet_drift_percent:g}% of baseline with unchanged measured-test counts.",
        )

    reason_text = _format_drift_reasons(lane_summaries, max_quiet_drift_percent)
    return False, f"Drift or suite growth detected ({reason_text})."


def _validate_open_issue_record(issue: Any) -> bool:
    """Validate one issue record from GitHub's open-issues API.

    Returns ``False`` for pull requests (which are skipped) and ``True`` for
    valid non-PR issue records. Raises ``RuntimeError`` if a non-PR record is
    missing the fields required to identify an existing reminder, preventing
    accidental duplicate creation.
    """
    if not isinstance(issue, dict):
        raise RuntimeError(
            f"Expected issue object in open-issues list, got {type(issue).__name__}; "
            "refusing to risk creating a duplicate reminder issue."
        )
    if issue.get("pull_request"):
        return False
    number = issue.get("number")
    if not isinstance(number, int) or isinstance(number, bool) or number <= 0:
        raise RuntimeError(
            "Malformed open-issue record (missing positive integer 'number'); "
            "refusing to risk creating a duplicate reminder issue."
        )
    user = issue.get("user")
    if (
        not isinstance(user, dict)
        or not isinstance(user.get("login"), str)
        or not user["login"]
    ):
        raise RuntimeError(
            f"Malformed open-issue record #{number} (missing 'user.login'); "
            "refusing to risk creating a duplicate reminder issue."
        )
    if "body" not in issue or (
        issue["body"] is not None and not isinstance(issue["body"], str)
    ):
        raise RuntimeError(
            f"Malformed open-issue record #{number} (missing or invalid 'body'); "
            "refusing to risk creating a duplicate reminder issue."
        )
    return True


def find_open_reminder_issue(
    open_issues: Sequence[dict[str, Any]],
    *,
    bot_login: str = DEFAULT_BOT_LOGIN,
) -> dict[str, Any] | None:
    """Return the oldest open reminder issue authored by ``bot_login`` with the marker on line 1."""
    candidates: list[dict[str, Any]] = []
    for issue in open_issues:
        if not _validate_open_issue_record(issue):
            continue
        if issue["user"]["login"] == bot_login:
            candidates.append(issue)
    candidates.sort(key=lambda item: int(item["number"]))
    for issue in candidates:
        body = issue["body"] or ""
        first_line = body.splitlines()[0].strip() if body.splitlines() else ""
        if first_line == REMINDER_MARKER:
            return issue
    return None


def _format_signed_pct(value: float | None) -> str:
    if value is None:
        return "n/a"
    return f"{value:+.1f}%"


def _format_signed_int(value: int | None) -> str:
    if value is None:
        return "n/a"
    if value == 0:
        return "0"
    return f"{value:+d}"


def _format_run_id_list(run_ids: Sequence[str]) -> str:
    if not run_ids:
        return "none"
    return " ".join(_require_run_id(run_id) for run_id in run_ids)


def _render_drift_table(lane_summaries: Sequence[LaneDriftSummary]) -> list[str]:
    table_lines = [
        "| Lane | Committed total (CPU-s) | Median drift | Range | Measured tests (delta) | Status |",
        "|---|---:|---:|---:|---:|---|",
    ]
    for s in lane_summaries:
        drift_range = (
            f"{s.min_delta_percent:+.1f}%..{s.max_delta_percent:+.1f}%"
            if s.min_delta_percent is not None and s.max_delta_percent is not None
            else "n/a"
        )
        measured_cell = (
            f"{s.latest_measured_count} ({_format_signed_int(s.measured_delta)})"
            if s.latest_measured_count is not None
            else "n/a"
        )
        if s.sample_count == 0:
            status = "no data"
        elif s.any_regressed:
            status = "regressed (> +10%)"
        elif s.incomplete_count > 0:
            status = f"incomplete ({s.incomplete_count}/{s.sample_count})"
        else:
            status = "ok"
        table_lines.append(
            f"| `{s.lane}` | {s.baseline_total_seconds:.2f} | "
            f"{_format_signed_pct(s.median_delta_percent)} | {drift_range} | "
            f"{measured_cell} | {status} |"
        )
    return table_lines


def render_issue_body(
    *,
    baseline: BaselineMeta,
    lane_summaries: Sequence[LaneDriftSummary],
    evaluated_run_ids: Sequence[str],
    available_merge_runs: Sequence[WorkflowRun],
    available_nightly_runs: Sequence[WorkflowRun],
    reason: str,
    assignee: str,
    run_url: str | None,
    checked_at: datetime,
    retention_days: int = DEFAULT_RETENTION_DAYS,
    max_source_runs: int = DEFAULT_MAX_SOURCE_RUNS,
    max_nightly_runs: int = DEFAULT_MAX_NIGHTLY_RUNS,
    scan_incomplete: bool = False,
) -> str:
    """Render the reminder issue body matching ``.github/ISSUE_TEMPLATE/general.md``."""
    date_str = checked_at.astimezone(UTC).strftime("%Y-%m-%d %H:%M UTC")
    ping = f"@{assignee} " if assignee else ""
    source_line = f" (generated by [workflow run]({run_url}))" if run_url else ""
    table_lines = _render_drift_table(lane_summaries)

    newer_merge_ids = [
        r.run_id
        for r in available_merge_runs
        if _is_run_newer_than_baseline(r.run_id, baseline)
    ]
    older_merge_ids = [
        r.run_id
        for r in available_merge_runs
        if not _is_run_newer_than_baseline(r.run_id, baseline)
    ]
    nightly_ids = [r.run_id for r in available_nightly_runs]

    newest_committed = _newest_committed_run_id(baseline)
    committed_latest = (
        str(newest_committed)
        if newest_committed is not None
        else (
            baseline.generated_from_runs[-1] if baseline.generated_from_runs else "none"
        )
    )
    evaluated_str = ", ".join(f"`{r}`" for r in evaluated_run_ids) or "none"

    sections = [
        REMINDER_MARKER,
        "",
        "**Description**",
        "",
        (
            f"{ping}Weekly Gate G6 duration baseline check on {date_str}{source_line}: "
            f"{_sanitise_text(reason)} Review whether `scripts/lint/test_duration_baseline.json` "
            "should be refreshed so pull requests stay clear of the +10% duration guard limit."
        ),
        "",
        "**Context**",
        "",
        (
            f"Committed baseline: schema {baseline.schema_version}, built from "
            f"{len(baseline.generated_from_runs)} run(s) (latest committed run `{committed_latest}`; "
            f'`tiers["all"]` built from {len(baseline.all_tier_runs)} nightly run(s)). '
            f"Sampled {len(evaluated_run_ids)} recent green `merge_group` run(s) on `master`: {evaluated_str}."
        ),
        "",
        *table_lines,
        "",
        (
            f"Verified green source runs found in the {retention_days}-day creation-time "
            f"lookback window (capped at {max_source_runs} `merge_group` and "
            f"{max_nightly_runs} nightly): {len(available_merge_runs)} `merge_group` run(s) "
            f"({len(newer_merge_ids)} newer than committed baseline) and "
            f"{len(nightly_ids)} nightly run(s)"
            f"{' (run listing hit the GitHub 1,000-run query cap; older runs in the lookback window may be omitted)' if scan_incomplete else ''}."
        ),
        "",
        "<details><summary>Verified source run IDs (for manual baseline refresh)</summary>",
        "",
        f"- Newer `merge_group` runs ({len(newer_merge_ids)}): `{_format_run_id_list(newer_merge_ids)}`",
        f"- Earlier `merge_group` runs in window ({len(older_merge_ids)}): `{_format_run_id_list(older_merge_ids)}`",
        f"- Nightly runs in window ({len(nightly_ids)}): `{_format_run_id_list(nightly_ids)}`",
        f"- Committed baseline schema version: `{baseline.schema_version}` (lanes: `{', '.join(baseline.lanes_order())}`)",
        "",
        "</details>",
        "",
        "**Proposed scope / acceptance criteria**",
        "",
        "- Decide whether the drift above warrants refreshing `scripts/lint/test_duration_baseline.json` now or waiting for the next batch of changes.",
        f"- If refreshing, follow the regeneration procedure in `scripts/lint/check_test_duration.py` (with `--baseline-schema {baseline.schema_version}`), open a PR and close this reminder issue once merged.",
        "",
        "**Related**",
        "",
        "- Automated weekly reminder from `.github/workflows/duration-baseline-reminder.yml` (#2700, parent #2676).",
    ]
    return "\n".join(sections) + "\n"


def render_update_comment(
    *,
    lane_summaries: Sequence[LaneDriftSummary],
    evaluated_run_ids: Sequence[str],
    reason: str,
    assignee: str,
    run_url: str | None,
    checked_at: datetime,
) -> str:
    """Render a concise weekly ping comment on an existing open reminder issue."""
    date_str = checked_at.astimezone(UTC).strftime("%Y-%m-%d %H:%M UTC")
    ping = f"@{assignee} " if assignee else ""
    run_note = f" ([workflow run]({run_url}))" if run_url else ""
    lane_bits = ", ".join(
        f"`{s.lane}` {_format_signed_pct(s.median_delta_percent)} "
        f"(tests {_format_signed_int(s.measured_delta)})"
        for s in lane_summaries
    )
    return (
        f"{ping}Weekly update ({date_str}){run_note}: {_sanitise_text(reason)} "
        f"Latest {len(evaluated_run_ids)} sampled run(s): {lane_bits}. "
        "The issue body above has been updated with the latest drift summary and verified run IDs.\n"
    )


@dataclass(frozen=True)
class _CollectionResult:
    available_merge: list[WorkflowRun]
    available_nightly: list[WorkflowRun]
    evaluated_run_ids: list[str]
    evaluations: list[LaneEvaluation]
    no_new_candidates: bool
    merge_availability_checked: bool
    nightly_availability_checked: bool
    merge_scan_truncated: bool
    nightly_scan_truncated: bool


def _verify_runs_with_artifacts(
    client: GitHubClient,
    repo: str,
    candidates: Sequence[WorkflowRun],
    *,
    lanes: Sequence[str],
    limit: int,
    require_sharded_lanes: Sequence[str] = (),
) -> list[WorkflowRun]:
    verified: list[WorkflowRun] = []
    for run in candidates:
        if len(verified) >= limit:
            break
        artifacts = client.list_run_artifacts(repo, run.run_id)
        if has_required_lane_artifacts(
            artifacts, lanes, require_sharded_lanes=require_sharded_lanes
        ):
            verified.append(run)
    return verified


def _collect_and_evaluate_runs(
    client: GitHubClient,
    *,
    repo: str,
    workflow_file: str,
    default_branch: str,
    baseline: BaselineMeta,
    baseline_path: Path,
    check_script: Path,
    sample_runs: int,
    max_source_runs: int,
    max_nightly_runs: int,
    retention_days: int,
    force_issue: bool,
    checked_at: datetime,
    evaluator,
) -> _CollectionResult:
    cutoff = checked_at - timedelta(days=retention_days)
    raw_merge, merge_truncated = client.list_workflow_runs(
        repo,
        workflow_file,
        event="merge_group",
        created_after=cutoff,
        max_pages=DEFAULT_MAX_RUN_PAGES,
    )
    candidate_merge = filter_merge_group_runs(
        raw_merge,
        default_branch=default_branch,
        now=checked_at,
        retention_days=retention_days,
        limit=None,
    )
    raw_nightly, nightly_truncated = client.list_workflow_runs(
        repo,
        workflow_file,
        event="schedule",
        branch=default_branch,
        created_after=cutoff,
        max_pages=DEFAULT_MAX_RUN_PAGES,
    )
    candidate_nightly = filter_nightly_runs(
        raw_nightly,
        default_branch=default_branch,
        now=checked_at,
        retention_days=retention_days,
        limit=None,
    )

    lanes_to_download = baseline.lanes_order()
    raw_has_new = any(
        _is_run_newer_than_baseline(run.run_id, baseline) for run in candidate_merge
    )
    if not candidate_merge:
        if force_issue:
            available_nightly = _verify_runs_with_artifacts(
                client,
                repo,
                candidate_nightly,
                lanes=lanes_to_download,
                limit=max_nightly_runs,
            )
            return _CollectionResult(
                [],
                available_nightly,
                [],
                [],
                no_new_candidates=False,
                merge_availability_checked=True,
                nightly_availability_checked=True,
                merge_scan_truncated=merge_truncated,
                nightly_scan_truncated=nightly_truncated,
            )
        return _CollectionResult(
            [],
            [],
            [],
            [],
            no_new_candidates=False,
            merge_availability_checked=True,
            nightly_availability_checked=False,
            merge_scan_truncated=merge_truncated,
            nightly_scan_truncated=nightly_truncated,
        )

    if not raw_has_new and not force_issue:
        return _CollectionResult(
            [],
            [],
            [],
            [],
            no_new_candidates=True,
            merge_availability_checked=False,
            nightly_availability_checked=False,
            merge_scan_truncated=merge_truncated,
            nightly_scan_truncated=nightly_truncated,
        )

    available_merge = _verify_runs_with_artifacts(
        client,
        repo,
        candidate_merge,
        lanes=lanes_to_download,
        limit=max_source_runs,
        require_sharded_lanes=MERGE_GROUP_SHARDED_LANES,
    )
    available_nightly = _verify_runs_with_artifacts(
        client, repo, candidate_nightly, lanes=lanes_to_download, limit=max_nightly_runs
    )
    if not available_merge:
        return _CollectionResult(
            [],
            available_nightly,
            [],
            [],
            no_new_candidates=False,
            merge_availability_checked=True,
            nightly_availability_checked=True,
            merge_scan_truncated=merge_truncated,
            nightly_scan_truncated=nightly_truncated,
        )

    newer_verified = [
        run
        for run in available_merge
        if _is_run_newer_than_baseline(run.run_id, baseline)
    ]
    if not newer_verified and not force_issue:
        return _CollectionResult(
            available_merge,
            available_nightly,
            [],
            [],
            no_new_candidates=True,
            merge_availability_checked=True,
            nightly_availability_checked=True,
            merge_scan_truncated=merge_truncated,
            nightly_scan_truncated=nightly_truncated,
        )

    # Evaluate only runs newer than the committed baseline so older baselined
    # runs cannot dilute drift medians; fall back to available_merge only on a
    # forced dispatch with no newer runs.
    evaluated_run_ids: list[str] = []
    evaluations: list[LaneEvaluation] = []
    with tempfile.TemporaryDirectory() as tmp_root:
        for run in (newer_verified or available_merge)[:sample_runs]:
            run_dir = Path(tmp_root) / run.run_id
            for lane in lanes_to_download:
                client.download_lane_artifacts(repo, run.run_id, lane, run_dir / lane)
            evaluations.extend(
                evaluator(
                    run.run_id,
                    run_dir,
                    baseline_path=baseline_path,
                    check_script=check_script,
                )
            )
            evaluated_run_ids.append(run.run_id)
    return _CollectionResult(
        available_merge,
        available_nightly,
        evaluated_run_ids,
        evaluations,
        no_new_candidates=False,
        merge_availability_checked=True,
        nightly_availability_checked=True,
        merge_scan_truncated=merge_truncated,
        nightly_scan_truncated=nightly_truncated,
    )


def _handle_skip_decision(
    *,
    reason: str,
    dry_run: bool,
    collected: _CollectionResult,
) -> ReminderOutcome:
    prefix = "[dry-run] " if dry_run else ""
    merge_part = (
        f"{len(collected.available_merge)} merge_group"
        if collected.merge_availability_checked
        else "merge_group unchecked"
    )
    nightly_part = (
        f"{len(collected.available_nightly)} nightly"
        if collected.nightly_availability_checked
        else "nightly unchecked"
    )
    truncated_note = (
        " (run listing hit pagination cap; scan incomplete)"
        if collected.merge_scan_truncated or collected.nightly_scan_truncated
        else ""
    )
    summary_md = (
        "## Test duration baseline reminder\n\n"
        f"- **Action:** {prefix}skipped (no issue opened or updated)\n"
        f"- **Reason:** {_sanitise_text(reason)}\n"
        f"- **Available runs:** {merge_part}, {nightly_part}{truncated_note}\n"
    )
    return ReminderOutcome(
        action="skip",
        reason=reason,
        issue_number=None,
        summary_markdown=summary_md,
        evaluated_run_ids=tuple(collected.evaluated_run_ids),
        available_merge_run_ids=tuple(r.run_id for r in collected.available_merge),
        available_nightly_run_ids=tuple(r.run_id for r in collected.available_nightly),
    )


def _needs_assignee(existing_issue: dict[str, Any] | None, assignee: str) -> bool:
    if not assignee:
        return False
    current = {
        str(user.get("login") or "")
        for user in ((existing_issue or {}).get("assignees") or ())
        if isinstance(user, dict) and user.get("login")
    }
    return assignee not in current


def _handle_post_decision(
    client: GitHubClient,
    *,
    repo: str,
    baseline: BaselineMeta,
    lane_summaries: Sequence[LaneDriftSummary],
    existing_issue: dict[str, Any] | None,
    reason: str,
    assignee: str,
    dry_run: bool,
    run_url: str | None,
    checked_at: datetime,
    retention_days: int,
    max_source_runs: int,
    max_nightly_runs: int,
    collected: _CollectionResult,
) -> ReminderOutcome:
    existing_number = (
        int(existing_issue["number"]) if existing_issue is not None else None
    )
    issue_body = render_issue_body(
        baseline=baseline,
        lane_summaries=lane_summaries,
        evaluated_run_ids=collected.evaluated_run_ids,
        available_merge_runs=collected.available_merge,
        available_nightly_runs=collected.available_nightly,
        reason=reason,
        assignee=assignee,
        run_url=run_url,
        checked_at=checked_at,
        retention_days=retention_days,
        max_source_runs=max_source_runs,
        max_nightly_runs=max_nightly_runs,
        scan_incomplete=(
            collected.merge_scan_truncated or collected.nightly_scan_truncated
        ),
    )
    prefix = "[dry-run] " if dry_run else ""
    assignees = [assignee] if assignee else []
    if existing_number is not None:
        update_comment = render_update_comment(
            lane_summaries=lane_summaries,
            evaluated_run_ids=collected.evaluated_run_ids,
            reason=reason,
            assignee=assignee,
            run_url=run_url,
            checked_at=checked_at,
        )
        if not dry_run:
            client.update_issue(repo, existing_number, body=issue_body)
            if _needs_assignee(existing_issue, assignee):
                client.add_assignees(repo, existing_number, [assignee])
            client.comment_issue(repo, existing_number, update_comment)
        action = "update"
        issue_number: int | None = existing_number
        action_line = f"{prefix}updated reminder issue #{existing_number}"
    else:
        issue_number = None
        if not dry_run:
            issue_number = client.create_issue(
                repo,
                title=REMINDER_TITLE,
                body=issue_body,
                labels=REMINDER_LABELS,
                assignees=assignees,
            )
        action = "open"
        suffix = f" #{issue_number}" if issue_number is not None else ""
        action_line = f"{prefix}opened reminder issue{suffix}"

    summary_md = (
        "## Test duration baseline reminder\n\n"
        f"- **Action:** {action_line}\n"
        f"- **Reason:** {_sanitise_text(reason)}\n\n"
        f"{issue_body}"
    )
    return ReminderOutcome(
        action=action,
        reason=reason,
        issue_number=issue_number,
        summary_markdown=summary_md,
        evaluated_run_ids=tuple(collected.evaluated_run_ids),
        available_merge_run_ids=tuple(r.run_id for r in collected.available_merge),
        available_nightly_run_ids=tuple(r.run_id for r in collected.available_nightly),
    )


def run_reminder(
    client: GitHubClient,
    *,
    repo: str,
    workflow_file: str = DEFAULT_WORKFLOW_FILE,
    default_branch: str = DEFAULT_BRANCH,
    baseline_path: Path = DEFAULT_BASELINE_PATH,
    check_script: Path = DEFAULT_CHECK_SCRIPT,
    assignee: str = DEFAULT_ASSIGNEE,
    bot_login: str = DEFAULT_BOT_LOGIN,
    sample_runs: int = DEFAULT_SAMPLE_RUNS,
    max_source_runs: int = DEFAULT_MAX_SOURCE_RUNS,
    max_nightly_runs: int = DEFAULT_MAX_NIGHTLY_RUNS,
    retention_days: int = DEFAULT_RETENTION_DAYS,
    max_quiet_drift_percent: float = DEFAULT_MAX_QUIET_DRIFT_PERCENT,
    dry_run: bool = False,
    force_issue: bool = False,
    run_url: str | None = None,
    github_ref: str | None = None,
    now: datetime | None = None,
    evaluator=evaluate_run_dir,
) -> ReminderOutcome:
    """Execute one weekly baseline-drift check and optional issue update."""
    checked_at = now or datetime.now(UTC)
    baseline = load_baseline_meta(baseline_path, check_script=check_script)
    effective_dry_run = dry_run
    forced_dry_run_note = ""
    if _is_non_default_ref(github_ref, default_branch) and not effective_dry_run:
        effective_dry_run = True
        forced_dry_run_note = f" (dry-run enforced on non-default ref `{_sanitise_text(str(github_ref))}`)"

    collected = _collect_and_evaluate_runs(
        client,
        repo=repo,
        workflow_file=workflow_file,
        default_branch=default_branch,
        baseline=baseline,
        baseline_path=baseline_path,
        check_script=check_script,
        sample_runs=sample_runs,
        max_source_runs=max_source_runs,
        max_nightly_runs=max_nightly_runs,
        retention_days=retention_days,
        force_issue=force_issue,
        checked_at=checked_at,
        evaluator=evaluator,
    )

    lane_summaries = summarise_lane_drift(
        baseline, collected.evaluations, collected.evaluated_run_ids
    )
    skip, reason = should_skip_reminder(
        baseline,
        collected.available_merge,
        lane_summaries,
        max_quiet_drift_percent=max_quiet_drift_percent,
        no_new_candidates=collected.no_new_candidates,
        merge_scan_truncated=collected.merge_scan_truncated,
    )
    if force_issue and skip:
        skip = False
        reason = f"Forced reminder dispatch ({reason})"

    if skip:
        return _handle_skip_decision(
            reason=f"{reason}{forced_dry_run_note}",
            dry_run=effective_dry_run,
            collected=collected,
        )

    open_issues = client.list_open_issues(repo, creator=bot_login)
    existing = find_open_reminder_issue(open_issues, bot_login=bot_login)

    return _handle_post_decision(
        client,
        repo=repo,
        baseline=baseline,
        lane_summaries=lane_summaries,
        existing_issue=existing,
        reason=f"{reason}{forced_dry_run_note}",
        assignee=assignee,
        dry_run=effective_dry_run,
        run_url=run_url,
        checked_at=checked_at,
        retention_days=retention_days,
        max_source_runs=max_source_runs,
        max_nightly_runs=max_nightly_runs,
        collected=collected,
    )


def _env_bool(name: str, default: bool = False) -> bool:
    raw = os.environ.get(name)
    if raw is None or not raw.strip():
        return default
    return raw.strip().lower() in {"1", "true", "yes", "on"}


def _env_int(name: str, default: int) -> int:
    raw = os.environ.get(name)
    if raw is None or not raw.strip():
        return default
    try:
        return int(raw.strip())
    except ValueError as exc:
        raise SystemExit(f"{name} must be an integer, got {raw!r}") from exc


def _parse_args(argv: list[str] | None = None) -> argparse.Namespace:
    parser = argparse.ArgumentParser(
        description="Weekly check for Gate G6 test-duration baseline drift."
    )
    parser.add_argument(
        "--repo",
        default=os.environ.get("GITHUB_REPOSITORY", "UMEP-dev/SUEWS"),
        help="GitHub repository in owner/name form.",
    )
    parser.add_argument(
        "--workflow-file",
        default=DEFAULT_WORKFLOW_FILE,
        help=f"CI workflow filename to sample (default {DEFAULT_WORKFLOW_FILE}).",
    )
    parser.add_argument(
        "--default-branch",
        default=DEFAULT_BRANCH,
        help=f"Default branch whose merge_group runs are sampled (default {DEFAULT_BRANCH}).",
    )
    parser.add_argument(
        "--baseline",
        type=Path,
        default=DEFAULT_BASELINE_PATH,
        help="Path to committed duration baseline JSON.",
    )
    parser.add_argument(
        "--check-script",
        type=Path,
        default=DEFAULT_CHECK_SCRIPT,
        help="Path to scripts/lint/check_test_duration.py.",
    )
    parser.add_argument(
        "--assignee",
        default=os.environ.get("REMINDER_ASSIGNEE", DEFAULT_ASSIGNEE),
        help="GitHub username to assign and tag on the reminder issue.",
    )
    parser.add_argument(
        "--sample-runs",
        type=int,
        default=_env_int("INPUT_SAMPLE_RUNS", DEFAULT_SAMPLE_RUNS),
        help=f"Number of recent green merge_group runs to evaluate (1-15, default {DEFAULT_SAMPLE_RUNS}).",
    )
    parser.add_argument(
        "--max-source-runs",
        type=int,
        default=DEFAULT_MAX_SOURCE_RUNS,
        help=f"Maximum green merge_group run IDs listed for regeneration (default {DEFAULT_MAX_SOURCE_RUNS}).",
    )
    parser.add_argument(
        "--max-nightly-runs",
        type=int,
        default=DEFAULT_MAX_NIGHTLY_RUNS,
        help=f"Maximum green nightly run IDs listed for tiers['all'] (default {DEFAULT_MAX_NIGHTLY_RUNS}).",
    )
    parser.add_argument(
        "--retention-days",
        type=int,
        default=DEFAULT_RETENTION_DAYS,
        help=f"Bounded creation-time lookback window in days for candidate runs (default {DEFAULT_RETENTION_DAYS}).",
    )
    parser.add_argument(
        "--max-quiet-drift-percent",
        type=float,
        default=DEFAULT_MAX_QUIET_DRIFT_PERCENT,
        help=(
            "Skip opening a reminder when every lane's median |drift| is at or "
            f"below this percentage and measured test counts are unchanged "
            f"(default {DEFAULT_MAX_QUIET_DRIFT_PERCENT:g})."
        ),
    )
    parser.add_argument(
        "--dry-run",
        action="store_true",
        default=_env_bool("INPUT_DRY_RUN", False),
        help="Evaluate runs and render the summary without creating or editing issues.",
    )
    parser.add_argument(
        "--force-issue",
        action="store_true",
        default=_env_bool("INPUT_FORCE_ISSUE", False),
        help="Open or update the reminder issue even when drift is below threshold.",
    )
    parser.add_argument(
        "--summary-path",
        type=Path,
        default=(
            Path(os.environ["GITHUB_STEP_SUMMARY"])
            if os.environ.get("GITHUB_STEP_SUMMARY")
            else None
        ),
        help="Optional Markdown file to append the run summary to.",
    )
    return parser.parse_args(argv)


def main(argv: list[str] | None = None) -> int:
    """CLI entry point for the weekly duration-baseline reminder check."""
    args = _parse_args(argv)
    if not 1 <= args.sample_runs <= 15:
        raise SystemExit("--sample-runs must be between 1 and 15")
    if args.max_source_runs < 1:
        raise SystemExit("--max-source-runs must be at least 1")
    if args.max_nightly_runs < 0:
        raise SystemExit("--max-nightly-runs must be at least 0")
    if args.retention_days < 1:
        raise SystemExit("--retention-days must be at least 1")
    if (
        not math.isfinite(args.max_quiet_drift_percent)
        or args.max_quiet_drift_percent < 0.0
    ):
        raise SystemExit(
            "--max-quiet-drift-percent must be a finite non-negative number"
        )

    server_url = os.environ.get("GITHUB_SERVER_URL", "https://github.com")
    gh_run_id = os.environ.get("GITHUB_RUN_ID", "").strip()
    run_url = (
        f"{server_url}/{args.repo}/actions/runs/{gh_run_id}"
        if _DIGITS_RE.fullmatch(gh_run_id)
        else None
    )

    github_ref = os.environ.get("REMINDER_REF") or os.environ.get("GITHUB_REF")
    outcome = run_reminder(
        SubprocessGhClient(),
        repo=args.repo,
        workflow_file=args.workflow_file,
        default_branch=args.default_branch,
        baseline_path=args.baseline,
        check_script=args.check_script,
        assignee=args.assignee,
        sample_runs=args.sample_runs,
        max_source_runs=args.max_source_runs,
        max_nightly_runs=args.max_nightly_runs,
        retention_days=args.retention_days,
        max_quiet_drift_percent=args.max_quiet_drift_percent,
        dry_run=args.dry_run,
        force_issue=args.force_issue,
        run_url=run_url,
        github_ref=github_ref,
    )

    if args.summary_path is not None:
        with args.summary_path.open("a", encoding="utf-8") as handle:
            handle.write(outcome.summary_markdown)
            if not outcome.summary_markdown.endswith("\n"):
                handle.write("\n")

    print(
        f"[OK] duration-baseline-reminder: action={outcome.action} "
        f"issue={outcome.issue_number} evaluated={len(outcome.evaluated_run_ids)} "
        f"reason={_sanitise_text(outcome.reason)}"
    )
    if args.dry_run:
        print()
        print(outcome.summary_markdown)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
