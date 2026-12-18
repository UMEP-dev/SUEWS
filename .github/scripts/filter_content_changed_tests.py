"""Filter PR-changed ``test/**/*.py`` files to exclude byte-identical pure renames.

When a pull request moves test files without editing their contents
(``git diff -M100% --name-status`` reports ``R100``), excluding those pure
renames keeps Gate G6 (``cost_markers_pr`` and ``test_duration_guard``) focused
on content-changed tests rather than treating an entire tree reorganisation as
new or modified tests with zero unchanged reference matches.
"""

from __future__ import annotations

import json
import os
from pathlib import Path
import re
import subprocess
import sys

_TEST_PY_RE = re.compile(r"^test/.+\.py$")


def _parse_tests_files(raw: str) -> list[str] | None:
    """Parse ``TESTS_FILES`` JSON into sorted ``test/**/*.py`` paths, or ``None``."""
    if not raw.strip():
        return None
    try:
        parsed = json.loads(raw)
    except json.JSONDecodeError:
        return None
    if not isinstance(parsed, list):
        return None
    return sorted({
        path
        for path in parsed
        if isinstance(path, str) and _TEST_PY_RE.fullmatch(path) is not None
    })


def _fallback_tests_files(raw: str) -> list[str]:
    """Return parsed ``TESTS_FILES`` filtered to ``test/**/*.py`` on fail-closed fallback."""
    parsed = _parse_tests_files(raw)
    return parsed if parsed is not None else []


def _verify_commit(ref: str, repo_root: Path | None) -> str | None:
    """Return the resolved commit SHA if ``ref`` names a local commit, else ``None``."""
    if not ref or ref.startswith("-"):
        return None
    proc = subprocess.run(
        ["git", "rev-parse", "--verify", "--quiet", f"{ref}^{{commit}}"],
        cwd=repo_root,
        check=False,
        stdout=subprocess.PIPE,
        stderr=subprocess.DEVNULL,
        text=True,
        encoding="utf-8",
    )
    if proc.returncode != 0:
        return None
    resolved = proc.stdout.strip()
    return resolved or None


def _head_parents(repo_root: Path | None) -> list[str]:
    """Return raw parent SHAs from ``HEAD`` (works even on shallow depth=1 clones)."""
    proc = subprocess.run(
        ["git", "cat-file", "-p", "HEAD"],
        cwd=repo_root,
        check=False,
        stdout=subprocess.PIPE,
        stderr=subprocess.DEVNULL,
        text=True,
        encoding="utf-8",
    )
    if proc.returncode != 0:
        return []
    parents: list[str] = []
    for line in proc.stdout.splitlines():
        if not line:
            break
        if line.startswith("parent "):
            parents.append(line.split(" ", 1)[1].strip())
    return parents


def _resolve_compare_base(
    base: str,
    *,
    pr_head_sha: str = "",
    event_name: str = "",
    repo_root: Path | None = None,
) -> str | None:
    """Resolve the git comparison base commit, preferring ``HEAD^1`` on synthetic PR merges.

    On ``pull_request`` runs, GitHub checks out a synthetic two-parent merge
    commit whose first parent is the current target tip and whose second parent
    is ``pull_request.head.sha``; diffing from that first parent avoids sweeping
    in intervening target-branch commits when ``pull_request.base.sha`` lags.
    """
    pr_head = pr_head_sha.strip()
    event = event_name.strip()
    if pr_head and not pr_head.startswith("-") and event in {"", "pull_request"}:
        parents = _head_parents(repo_root)
        if len(parents) == 2:
            resolved_pr_head = _verify_commit(pr_head, repo_root) or pr_head.lower()
            if parents[1].lower() == resolved_pr_head.lower():
                synthetic_base = _verify_commit(parents[0], repo_root)
                if synthetic_base is not None:
                    return synthetic_base

    return _verify_commit(base, repo_root)


def _parse_diff_name_status_z(diff_out: str) -> set[str]:
    """Parse ``git diff -M100% --name-status -z`` output, dropping ``R100`` and ``D``."""
    changed: set[str] = set()
    records = diff_out.split("\0")
    idx = 0
    while idx < len(records):
        status = records[idx]
        idx += 1
        if not status:
            continue
        if status[0] in {"R", "C"}:
            if idx + 1 >= len(records):
                break
            idx += 1  # skip source path
            target = records[idx]
            idx += 1
            if status == "R100":
                continue
        else:
            if idx >= len(records):
                break
            target = records[idx]
            idx += 1
            if status == "D":
                continue
        if _TEST_PY_RE.fullmatch(target) is not None:
            changed.add(target)
    return changed


def filter_content_changed_tests(
    base_sha: str,
    tests_files_json: str,
    *,
    pr_head_sha: str = "",
    event_name: str = "",
    repo_root: Path | None = None,
) -> list[str]:
    """Return sorted PR-scoped content-changed ``test/**/*.py`` paths.

    On ``pull_request`` synthetic two-parent merge checkouts (where ``HEAD^2``
    matches ``pr_head_sha``), diffs ``HEAD^1..HEAD`` so a stale ``base_sha``
    cannot sweep in intervening target-branch commits. Otherwise diffs
    ``base_sha..HEAD`` and, whenever ``tests_files_json`` parses as a JSON
    list, intersects with those PR-changed paths.

    Pure 100% renames (``R100``) and deletions (``D``) are excluded. If
    ``base_sha`` is empty or ``git diff`` fails, fails closed by returning all
    ``test/**/*.py`` entries parsed from ``tests_files_json``.
    """
    base = base_sha.strip()
    if not base or base.startswith("-"):
        return _fallback_tests_files(tests_files_json)

    compare_base = _resolve_compare_base(
        base,
        pr_head_sha=pr_head_sha,
        event_name=event_name,
        repo_root=repo_root,
    )
    if compare_base is None:
        print(
            f"::warning::Cannot resolve base commit {base} for pure-rename filtering; "
            "falling back to raw tests-files (fail-closed).",
            file=sys.stderr,
        )
        return _fallback_tests_files(tests_files_json)

    try:
        diff_out = subprocess.check_output(
            [
                "git",
                "-c",
                "diff.renameLimit=0",
                "diff",
                "-M100%",
                "--name-status",
                "-z",
                compare_base,
                "HEAD",
                "--",
                "test",
            ],
            cwd=repo_root,
            text=True,
            encoding="utf-8",
            stderr=subprocess.PIPE,
        )
    except (OSError, subprocess.CalledProcessError) as exc:
        print(
            f"::warning::Cannot diff {compare_base}..HEAD for pure-rename filtering ({exc}); "
            "falling back to raw tests-files (fail-closed).",
            file=sys.stderr,
        )
        return _fallback_tests_files(tests_files_json)

    changed = _parse_diff_name_status_z(diff_out)
    allowed_tests = _parse_tests_files(tests_files_json)
    if allowed_tests is not None:
        changed &= set(allowed_tests)
    return sorted(changed)


def main() -> int:
    """Compute ``tests_content_files`` and append it to ``GITHUB_OUTPUT``."""
    base_sha = os.environ.get("BASE_SHA", "")
    tests_files_json = os.environ.get("TESTS_FILES", "[]")
    pr_head_sha = os.environ.get("PR_HEAD_SHA", "")
    event_name = os.environ.get("EVENT_NAME", "")
    content_files = filter_content_changed_tests(
        base_sha,
        tests_files_json,
        pr_head_sha=pr_head_sha,
        event_name=event_name,
    )
    payload = json.dumps(content_files, separators=(",", ":"))
    print(f"tests_content_files ({len(content_files)}): {payload}")

    output_path = os.environ.get("GITHUB_OUTPUT")
    if output_path:
        with Path(output_path).open("a", encoding="utf-8") as fh:
            fh.write(f"tests_content_files={payload}\n")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
