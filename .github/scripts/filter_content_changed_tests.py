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


def _fallback_tests_files(raw: str) -> list[str]:
    """Return parsed ``TESTS_FILES`` filtered to ``test/**/*.py`` on fail-closed fallback."""
    if not raw.strip():
        return []
    try:
        parsed = json.loads(raw)
    except json.JSONDecodeError:
        return []
    if not isinstance(parsed, list):
        return []
    return sorted({
        path
        for path in parsed
        if isinstance(path, str) and _TEST_PY_RE.fullmatch(path) is not None
    })


def filter_content_changed_tests(
    base_sha: str,
    tests_files_json: str,
    *,
    repo_root: Path | None = None,
) -> list[str]:
    """Return sorted content-changed ``test/**/*.py`` paths between ``base_sha`` and ``HEAD``.

    Pure 100% renames (``R100``) and deletions (``D``) are excluded. If
    ``base_sha`` is empty or ``git diff`` fails, fails closed by returning all
    ``test/**/*.py`` entries parsed from ``tests_files_json``.
    """
    base = base_sha.strip()
    if not base or base.startswith("-"):
        return _fallback_tests_files(tests_files_json)

    try:
        subprocess.run(
            ["git", "rev-parse", "--verify", "--quiet", f"{base}^{{commit}}"],
            cwd=repo_root,
            check=True,
            stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL,
        )
        diff_out = subprocess.check_output(
            [
                "git",
                "-c",
                "diff.renameLimit=0",
                "diff",
                "-M100%",
                "--name-status",
                "-z",
                base,
                "HEAD",
                "--",
                "test",
            ],
            cwd=repo_root,
            text=True,
            stderr=subprocess.PIPE,
        )
    except (OSError, subprocess.CalledProcessError) as exc:
        print(
            f"::warning::Cannot diff {base}..HEAD for pure-rename filtering ({exc}); "
            "falling back to raw tests-files (fail-closed).",
            file=sys.stderr,
        )
        return _fallback_tests_files(tests_files_json)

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
    return sorted(changed)


def main() -> int:
    """Compute ``tests_content_files`` and append it to ``GITHUB_OUTPUT``."""
    base_sha = os.environ.get("BASE_SHA", "")
    tests_files_json = os.environ.get("TESTS_FILES", "[]")
    content_files = filter_content_changed_tests(base_sha, tests_files_json)
    payload = json.dumps(content_files, separators=(",", ":"))
    print(f"tests_content_files ({len(content_files)}): {payload}")

    output_path = os.environ.get("GITHUB_OUTPUT")
    if output_path:
        with Path(output_path).open("a", encoding="utf-8") as fh:
            fh.write(f"tests_content_files={payload}\n")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
