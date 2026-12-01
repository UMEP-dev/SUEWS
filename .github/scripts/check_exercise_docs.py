#!/usr/bin/env python3
"""Gate pull requests that change hand-written pages on an exercise-docs report.

The check (gh#2187) finds the RST pages under ``docs/source`` that a pull
request changes and whose ``:doc-source:`` field is ``hand-written`` at the
merge base or at the head. With none, it passes. Otherwise it passes only when:

1. the latest pull-request comment carrying the exercise-docs PR report
   (``<!-- exercise-docs:pr-report:v1 -->``, schema in
   ``.agents/skills/exercise-docs/references/record-format.md``) is valid,
   names every changed hand-written page with the commit it was run at, and
   compares each page with its baseline entry under ``dev-ref/docs-baseline/``
   (known findings must name a real baseline finding);
2. none of those pages, nor any source the report lists for them, changed
   after the report was run: the bytes at the head match the reported SHA-256
   digests, and the page hash is recomputed from them;
3. the label ``0-docs:exercised`` is present, its effective ``labeled`` event
   was made by a maintainer listed under "## Maintainers" in ``MAINTAINERS.md``
   at the base commit who is not the pull request's author, and that event is
   no older than the report comment's last edit.

The report's verdict (``new-findings``, ``incomplete``) does not fail the
check: the maintainer's label is the sign-off for those. Trusted inputs
(``MAINTAINERS.md`` and baseline entries) are read from the base commit; page
bytes are read from the head commit with ``git show``, never executed.

The check never runs the skill and never creates or applies labels. Until
``--enforce`` is given (switched on after gh#2188 gives every hand-written page
a baseline entry), it reports what it would decide and exits 0. Enforcement
also fails when any hand-written page at the base lacks a valid baseline entry.

Exit codes: 0 pass (or report-only), 1 gate failure, 2 usage or input error.
Standard library only.
"""

from __future__ import annotations

import argparse
from dataclasses import dataclass, field
from datetime import datetime
import hashlib
import json
import os
from pathlib import Path, PurePosixPath
import posixpath
import re
import subprocess
import sys
from typing import Any

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "docs/source/_ext"))

from doc_source import read_header

LABEL = "0-docs:exercised"
MARKER_OPEN = "<!-- exercise-docs:pr-report:v1 -->"
MARKER_CLOSE = "<!-- /exercise-docs:pr-report -->"
DOCS_ROOT = "docs/source"
BASELINE_DIR = "dev-ref/docs-baseline"
MAINTAINERS_FILE = "MAINTAINERS.md"

_COMMIT = re.compile(r"[0-9a-f]{40}")
_HASH = re.compile(r"[0-9a-f]{64}")
_FENCE = re.compile(r"\s*```json[ \t]*\r?\n(.*?)\r?\n```\s*", re.DOTALL)
_HANDLE = re.compile(r"@([A-Za-z0-9](?:[A-Za-z0-9-]{0,38}))")


class InputError(Exception):
    """Raised when the inputs needed to reach a decision are missing or invalid."""


# ---------------------------------------------------------------------------
# Git access (read-only)
# ---------------------------------------------------------------------------


class Git:
    """Read objects from a local clone holding the base and head commits."""

    def __init__(self, root: Path) -> None:
        self.root = root

    def _run(self, *args: str, check: bool = True) -> subprocess.CompletedProcess:
        return subprocess.run(
            ["git", "-C", str(self.root), *args],
            capture_output=True,
            check=check,
        )

    def resolve(self, rev: str) -> str:
        """Return the full commit for ``rev``."""
        proc = self._run(
            "rev-parse", "--verify", "-q", f"{rev}^{{commit}}", check=False
        )
        if proc.returncode != 0:
            raise InputError(f"commit {rev!r} is not available in {self.root}")
        return proc.stdout.decode().strip()

    def has_commit(self, rev: str) -> bool:
        """Return True when ``rev`` names a commit present in the clone."""
        proc = self._run("cat-file", "-e", f"{rev}^{{commit}}", check=False)
        return proc.returncode == 0

    def is_ancestor(self, rev: str, of: str) -> bool:
        """Return True when commit ``rev`` exists and is an ancestor of ``of``."""
        if not self.has_commit(rev):
            return False
        proc = self._run("merge-base", "--is-ancestor", rev, of, check=False)
        return proc.returncode == 0

    def merge_base(self, base: str, head: str) -> str:
        """Return the merge base of ``base`` and ``head``."""
        proc = self._run("merge-base", base, head, check=False)
        if proc.returncode != 0:
            raise InputError(f"no merge base between {base} and {head}")
        return proc.stdout.decode().strip()

    def show(self, rev: str, path: str) -> bytes | None:
        """Return the bytes of ``path`` at ``rev``, or None when absent."""
        proc = self._run("show", f"{rev}:{path}", check=False)
        return proc.stdout if proc.returncode == 0 else None

    def _tree_entry(self, rev: str, path: str) -> tuple[str, str] | None:
        """Return (mode, object id) of ``path`` in the tree at ``rev``."""
        proc = self._run("ls-tree", "-z", rev, "--", path, check=False)
        for item in proc.stdout.decode("utf-8", "replace").split("\0"):
            meta, _, name = item.partition("\t")
            if name == path:
                mode, _, rest = meta.partition(" ")
                return mode, rest.partition(" ")[2]
        return None

    def resolve_path(self, rev: str, path: str, max_hops: int = 40) -> str | None:
        """Resolve symbolic links in ``path`` within the tree at ``rev``.

        Returns the path with every symlinked component replaced by its
        target, ``path`` unchanged when no component is a link, or None when a
        link leaves the repository or the chain does not end.
        """
        parts = [p for p in path.split("/") if p not in {"", "."}]
        i, hops = 0, 0
        while i < len(parts):
            entry = self._tree_entry(rev, "/".join(parts[: i + 1]))
            if entry is None:
                break
            mode, oid = entry
            if mode != "120000":
                i += 1
                continue
            hops += 1
            target = self._run("cat-file", "blob", oid).stdout.decode("utf-8")
            if hops > max_hops or target.startswith("/"):
                return None
            joined = posixpath.normpath(
                posixpath.join(*parts[:i], target) if i else target
            )
            if joined == ".." or joined.startswith("../"):
                return None
            parts = [p for p in joined.split("/") if p not in {"", "."}] + parts[
                i + 1 :
            ]
            i = 0
        return "/".join(parts)

    def list_files(self, rev: str, prefix: str) -> list[str]:
        """List tracked file paths under ``prefix`` at ``rev``."""
        proc = self._run("ls-tree", "-r", "-z", "--name-only", rev, "--", prefix)
        return sorted(p for p in proc.stdout.decode().split("\0") if p)

    def diff_name_status(self, old: str, new: str, prefix: str) -> list[tuple]:
        """Return (status, old path, new path) for changes under ``prefix``."""
        proc = self._run("diff", "--name-status", "-M", "-z", old, new, "--", prefix)
        items = proc.stdout.decode().split("\0")
        out = []
        i = 0
        while i < len(items) and items[i]:
            status = items[i]
            if status[0] in "RC":
                out.append((status[0], items[i + 1], items[i + 2]))
                i += 3
            else:
                out.append((status[0], items[i + 1], items[i + 1]))
                i += 2
        return out


# ---------------------------------------------------------------------------
# Pure helpers
# ---------------------------------------------------------------------------


def doc_source(text: str) -> str | None:
    """Return the single top-of-file ``:doc-source:`` value, or None.

    Uses ``read_header`` from ``docs/source/_ext/doc_source.py``, the rule the
    docs build enforces, so both read the same initial field list.
    """
    fields, _ = read_header(text)
    values = fields.get("doc-source", [])
    return values[0] if len(values) == 1 else None


def page_hash(sources: list[tuple[str, str]]) -> str:
    """Hash ``[[path, sha256], ...]`` as record-format.md defines ``page_hash``."""
    canonical = json.dumps(
        sorted([list(item) for item in sources]),
        ensure_ascii=True,
        separators=(",", ":"),
    )
    return hashlib.sha256(canonical.encode("utf-8")).hexdigest()


def baseline_path(page: str) -> str:
    """Mirror a page path below the baseline directory, appending ``.json``."""
    return f"{BASELINE_DIR}/{page}.json"


def parse_maintainers(text: str) -> set[str]:
    """Return lower-case GitHub logins listed in the ``## Maintainers`` section."""
    section: list[str] = []
    inside = False
    for line in text.splitlines():
        if line.startswith("## "):
            if inside:
                break
            inside = line.strip() == "## Maintainers"
            continue
        if inside:
            section.append(line)
    handles = {h.lower() for h in _HANDLE.findall("\n".join(section))}
    if not handles:
        raise InputError("no maintainer handles found under '## Maintainers'")
    return handles


def _no_duplicates(pairs: list[tuple[str, Any]]) -> dict[str, Any]:
    keys = [k for k, _ in pairs]
    if len(keys) != len(set(keys)):
        raise ValueError("duplicate keys in JSON object")
    return dict(pairs)


def _load_json(text: str) -> Any:
    return json.loads(text, object_pairs_hook=_no_duplicates)


def _parse_time(value: str) -> datetime:
    return datetime.fromisoformat(value.replace("Z", "+00:00"))


# ---------------------------------------------------------------------------
# Schema validation (record-format.md, schema version 1)
# ---------------------------------------------------------------------------


def _check_keys(obj: Any, keys: set[str], where: str, errors: list[str]) -> bool:
    if not isinstance(obj, dict):
        errors.append(f"{where}: expected an object")
        return False
    missing = sorted(keys - obj.keys())
    unknown = sorted(obj.keys() - keys)
    if missing:
        errors.append(f"{where}: missing fields {missing}")
    if unknown:
        errors.append(f"{where}: unknown fields {unknown}")
    return not missing


def _is_str(value: Any) -> bool:
    return isinstance(value, str) and bool(value)


def _is_str_list(value: Any) -> bool:
    return isinstance(value, list) and all(isinstance(v, str) for v in value)


def _is_evidence(value: Any) -> bool:
    """Return True for a list of non-blank strings (it may be empty)."""
    return isinstance(value, list) and all(_is_str(v) and v.strip() for v in value)


def _one_of(value: Any, choices: set[str]) -> bool:
    """Membership that tolerates unhashable JSON values."""
    return isinstance(value, str) and value in choices


def _unique(values: list[Any]) -> bool:
    """Return True when no two JSON values are equal (hashable or not)."""
    seen = [json.dumps(v, sort_keys=True) for v in values]
    return len(seen) == len(set(seen))


def _is_cache_key(value: Any) -> bool:
    return (
        isinstance(value, list)
        and len(value) == 3
        and all(isinstance(v, str) for v in value)
        and bool(_HASH.fullmatch(value[0]))
    )


def _is_repo_path(value: Any) -> bool:
    if not _is_str(value) or "\\" in value:
        return False
    path = PurePosixPath(value)
    return not path.is_absolute() and ".." not in path.parts and str(path) == value


_REPORT_KEYS = {
    "schema_version", "mode", "base_commit", "head_commit", "merge_base_commit",
    "pages", "removed_pages", "new_findings", "verdict",
}  # fmt: skip
_PAGE_KEYS = {
    "path", "selection_reason", "commit", "page_hash", "sources", "cache_key",
    "independent_cache_keys", "status", "complete", "baseline", "findings",
    "untested_scope", "blockers", "evidence",
}  # fmt: skip
_FINDING_KEYS = {
    "id", "summary", "classification", "verification", "evidence", "baseline_id",
}  # fmt: skip
_STATUSES = {"exercised", "no-executable-steps", "blocked"}
MIN_INDEPENDENT_COMPILES = 2
_VERDICTS = {"no-new-findings", "new-findings", "incomplete"}
_BASELINE_KEYS = {
    "schema_version", "page", "commit", "page_hash", "cache_key", "status",
    "blocking_reason", "findings", "untested_scope", "evidence", "sign_off",
}  # fmt: skip


def _err_if(cond: bool, errors: list[str], message: str) -> None:
    if cond:
        errors.append(message)


def _is_commit(value: Any) -> bool:
    return isinstance(value, str) and bool(_COMMIT.fullmatch(value))


def _is_hash(value: Any) -> bool:
    return isinstance(value, str) and bool(_HASH.fullmatch(value))


def validate_report(report: Any) -> list[str]:
    """Return schema errors in a PR report (empty when valid)."""
    errors: list[str] = []
    if not isinstance(report, dict):
        return ["report: expected a JSON object"]
    version = report.get("schema_version")
    if type(version) is not int or version != 1:
        return [f"report: unsupported schema_version {report.get('schema_version')!r}"]
    if not _check_keys(report, _REPORT_KEYS, "report", errors):
        return errors
    _err_if(report["mode"] != "pr", errors, "report: mode must be 'pr'")
    for key in ("base_commit", "head_commit", "merge_base_commit"):
        _err_if(
            not _is_commit(report[key]),
            errors,
            f"report: {key} must be a full lower-case commit",
        )
    _err_if(
        not _one_of(report["verdict"], _VERDICTS),
        errors,
        f"report: unknown verdict {report['verdict']!r}",
    )
    new_count = report["new_findings"]
    _err_if(
        not isinstance(new_count, int) or isinstance(new_count, bool) or new_count < 0,
        errors,
        "report: new_findings must be a non-negative integer",
    )
    errors.extend(_validate_removed(report["removed_pages"]))
    pages = report["pages"]
    if not isinstance(pages, list):
        return [*errors, "report: pages must be an array"]
    paths = [p.get("path") for p in pages if isinstance(p, dict)]
    _err_if(not _unique(paths), errors, "report: page paths must be unique")
    for i, page in enumerate(pages):
        where = f"report.pages[{i}]"
        if _check_keys(page, _PAGE_KEYS, where, errors):
            errors.extend(_validate_page(page, where))
    if not errors:
        errors.extend(_validate_verdict(report))
    return errors


def _validate_removed(removed: Any) -> list[str]:
    if not isinstance(removed, list):
        return ["report: removed_pages must be an array"]
    errors: list[str] = []
    for i, item in enumerate(removed):
        where = f"report.removed_pages[{i}]"
        if _check_keys(item, {"path", "reason"}, where, errors):
            _err_if(
                not _is_repo_path(item["path"]) or not _is_str(item["reason"]),
                errors,
                f"{where}: path and reason must be non-empty",
            )
    return errors


def _validate_verdict(report: dict) -> list[str]:
    """Check ``new_findings`` and ``verdict`` against the pages (record-format.md)."""
    pages = report["pages"]
    counted_new = sum(
        f["classification"] == "new" for page in pages for f in page["findings"]
    )
    incomplete = any(not p["complete"] or p["status"] == "blocked" for p in pages)
    errors: list[str] = []
    _err_if(
        report["new_findings"] != counted_new,
        errors,
        f"report: new_findings is {report['new_findings']} but "
        f"{counted_new} findings are new",
    )
    if incomplete:
        expected = "incomplete"
    else:
        expected = "new-findings" if counted_new else "no-new-findings"
    # A report may always declare itself incomplete; it may never claim more.
    _err_if(
        report["verdict"] not in {expected, "incomplete"},
        errors,
        f"report: verdict {report['verdict']!r} contradicts the pages "
        f"(expected {expected!r})",
    )
    return errors


def _validate_page(page: dict, where: str) -> list[str]:
    errors: list[str] = []
    _err_if(
        not _is_repo_path(page["path"]),
        errors,
        f"{where}: path must be a repository-relative POSIX path",
    )
    _err_if(
        not _is_str(page["selection_reason"]),
        errors,
        f"{where}: selection_reason must be a non-empty string",
    )
    _err_if(
        not _is_commit(page["commit"]),
        errors,
        f"{where}: commit must be a full lower-case commit",
    )
    _err_if(
        not _is_hash(page["page_hash"]),
        errors,
        f"{where}: page_hash must be a SHA-256 hex digest",
    )
    _err_if(
        not _one_of(page["status"], _STATUSES),
        errors,
        f"{where}: unknown status {page['status']!r}",
    )
    _err_if(
        not isinstance(page["complete"], bool),
        errors,
        f"{where}: complete must be a boolean",
    )
    for key in ("untested_scope", "blockers"):
        _err_if(
            not _is_str_list(page[key]),
            errors,
            f"{where}: {key} must be an array of strings",
        )
    _err_if(
        not _is_evidence(page["evidence"]) or not page["evidence"],
        errors,
        f"{where}: evidence must be a non-empty array of non-blank strings "
        "pointing to the retained run or factual-check record",
    )
    errors.extend(_validate_sources(page, where))
    errors.extend(_validate_cache_keys(page, where))
    if not errors:
        errors.extend(_validate_completion(page, where))
    errors.extend(_validate_baseline_ref(page["baseline"], where))
    finding_errors = _validate_findings(page["findings"], where, _check_report_finding)
    errors.extend(finding_errors)
    if not finding_errors and _is_str_list(page["untested_scope"]):
        # An untested finding is a gap in the run, so it must be listed as
        # untested scope, which in turn makes the page incomplete.
        untested = [
            f["id"] for f in page["findings"] if f["verification"] == "untested"
        ]
        _err_if(
            bool(untested) and not page["untested_scope"],
            errors,
            f"{where}: untested findings {untested} must be listed in untested_scope",
        )
    return errors


def _validate_sources(page: dict, where: str) -> list[str]:
    sources = page["sources"]
    if not isinstance(sources, list) or not sources:
        return [f"{where}: sources must be a non-empty array"]
    errors: list[str] = []
    for j, src in enumerate(sources):
        sw = f"{where}.sources[{j}]"
        if _check_keys(src, {"path", "sha256"}, sw, errors):
            _err_if(not _is_repo_path(src["path"]), errors, f"{sw}: invalid path")
            _err_if(
                not _is_hash(src["sha256"]),
                errors,
                f"{sw}: sha256 must be a SHA-256 hex digest",
            )
    paths = [s.get("path") for s in sources if isinstance(s, dict)]
    if all(isinstance(p, str) for p in paths) and len(paths) == len(sources):
        _err_if(
            paths != sorted(paths) or len(paths) != len(set(paths)),
            errors,
            f"{where}: sources must be unique and sorted by path",
        )
    _err_if(
        page["path"] not in paths,
        errors,
        f"{where}: sources must include the page itself",
    )
    return errors


def _validate_cache_keys(page: dict, where: str) -> list[str]:
    errors: list[str] = []
    key = page["cache_key"]
    keys = page["independent_cache_keys"]
    _err_if(
        key is not None and not _is_cache_key(key),
        errors,
        f"{where}: cache_key must be null or [hash, version, model]",
    )
    if not isinstance(keys, list) or not all(_is_cache_key(k) for k in keys):
        errors.append(f"{where}: independent_cache_keys must be an array of cache keys")
    elif key is not None and key not in keys:
        errors.append(f"{where}: independent_cache_keys must include cache_key")
    _err_if(
        page["status"] == "exercised" and key is None,
        errors,
        f"{where}: an exercised page needs a cache_key",
    )
    if errors or not isinstance(keys, list):
        return errors
    # Two independent blind compiles are the standing rule (SKILL.md, section 3);
    # every compile key starts with the page hash it compiled.
    _err_if(
        page["status"] == "exercised"
        and len({json.dumps(k) for k in keys}) < MIN_INDEPENDENT_COMPILES,
        errors,
        f"{where}: an exercised page needs {MIN_INDEPENDENT_COMPILES} independent "
        "compile keys",
    )
    # Compile keys are null only for no executable steps or a block before
    # compilation; a page blocked during execution keeps its compile provenance.
    _err_if(
        page["status"] == "no-executable-steps" and (key is not None or keys),
        errors,
        f"{where}: a page with no executable steps carries no compile keys",
    )
    _err_if(
        any(k[0] != page["page_hash"] for k in keys),
        errors,
        f"{where}: every compile key must start with the page_hash",
    )
    return errors


def _validate_completion(page: dict, where: str) -> list[str]:
    """``complete`` must agree with status, blockers and evidence."""
    errors: list[str] = []
    _err_if(
        page["complete"] is True and (page["blockers"] or page["status"] == "blocked"),
        errors,
        f"{where}: a page with blockers or status 'blocked' cannot be complete",
    )
    _err_if(
        page["complete"] is True and bool(page["untested_scope"]),
        errors,
        f"{where}: a page with untested scope cannot be complete",
    )
    _err_if(
        page["status"] == "blocked" and not page["blockers"],
        errors,
        f"{where}: a blocked page must state its blockers",
    )
    return errors


def _validate_baseline_ref(baseline: Any, where: str) -> list[str]:
    errors: list[str] = []
    if baseline is not None and _check_keys(
        baseline, {"path", "revision"}, f"{where}.baseline", errors
    ):
        _err_if(
            not _is_repo_path(baseline["path"]) or not _is_commit(baseline["revision"]),
            errors,
            f"{where}.baseline: invalid path or revision",
        )
    return errors


def _validate_findings(findings: Any, where: str, check_one: Any) -> list[str]:
    if not isinstance(findings, list):
        return [f"{where}: findings must be an array"]
    errors: list[str] = []
    ids = [f.get("id") for f in findings if isinstance(f, dict)]
    _err_if(
        len(ids) != len(set(map(str, ids))),
        errors,
        f"{where}: finding ids must be unique",
    )
    for k, finding in enumerate(findings):
        errors.extend(check_one(finding, f"{where}.findings[{k}]"))
    return errors


def _check_report_finding(finding: Any, fw: str) -> list[str]:
    errors: list[str] = []
    if not _check_keys(finding, _FINDING_KEYS, fw, errors):
        return errors
    cls = finding["classification"]
    _err_if(
        not _is_str(finding["id"]) or not _is_str(finding["summary"]),
        errors,
        f"{fw}: id and summary must be non-empty strings",
    )
    _err_if(
        not _one_of(cls, {"known", "new", "resolved"}),
        errors,
        f"{fw}: unknown classification {cls!r}",
    )
    _err_if(
        not _one_of(finding["verification"], {"observed", "untested"}),
        errors,
        f"{fw}: unknown verification {finding['verification']!r}",
    )
    _err_if(
        not _is_evidence(finding["evidence"]),
        errors,
        f"{fw}: evidence must be an array of non-blank strings",
    )
    _err_if(
        not finding["evidence"],
        errors,
        f"{fw}: a finding must point to its evidence (observed, or retained "
        "from the baseline when untested)",
    )
    _err_if(
        cls == "new" and finding["baseline_id"] is not None,
        errors,
        f"{fw}: a new finding must have a null baseline_id",
    )
    _err_if(
        _one_of(cls, {"known", "resolved"}) and not _is_str(finding["baseline_id"]),
        errors,
        f"{fw}: a {cls} finding must name its baseline_id",
    )
    _err_if(
        _one_of(cls, {"new", "resolved"}) and finding["verification"] != "observed",
        errors,
        f"{fw}: a {cls} finding requires observed evidence",
    )
    return errors


def _check_baseline_finding(finding: Any, fw: str) -> list[str]:
    errors: list[str] = []
    if not _check_keys(
        finding, {"id", "summary", "evidence", "disposition"}, fw, errors
    ):
        return errors
    _err_if(
        not _is_str(finding["id"]) or not _is_str(finding["summary"]),
        errors,
        f"{fw}: id and summary must be non-empty strings",
    )
    _err_if("\n" in str(finding["summary"]), errors, f"{fw}: summary must be one line")
    _err_if(
        not _is_str_list(finding["evidence"]),
        errors,
        f"{fw}: evidence must be an array of strings",
    )
    disp = finding["disposition"]
    valid = (
        isinstance(disp, dict)
        and len(disp) == 1
        and next(iter(disp)) in {"issue", "declined"}
        and _is_str(next(iter(disp.values())))
    )
    _err_if(
        not valid,
        errors,
        f"{fw}: disposition must be {{issue: url}} or {{declined: reason}}",
    )
    return errors


def validate_baseline(entry: Any, page: str) -> list[str]:
    """Return schema errors in one baseline entry (empty when valid)."""
    errors: list[str] = []
    where = baseline_path(page)
    version = entry.get("schema_version") if isinstance(entry, dict) else None
    if type(version) is not int or version != 1:
        return [f"{where}: expected a schema_version 1 object"]
    if not _check_keys(entry, _BASELINE_KEYS, where, errors):
        return errors
    _err_if(
        entry["page"] != page,
        errors,
        f"{where}: page is {entry['page']!r}, expected {page!r}",
    )
    _err_if(
        not _is_commit(entry["commit"]),
        errors,
        f"{where}: commit must be a full lower-case commit",
    )
    _err_if(
        not _is_hash(entry["page_hash"]),
        errors,
        f"{where}: page_hash must be a SHA-256 hex digest",
    )
    _err_if(
        entry["cache_key"] is not None and not _is_cache_key(entry["cache_key"]),
        errors,
        f"{where}: cache_key must be null or [hash, version, model]",
    )
    for key in ("untested_scope", "evidence"):
        _err_if(
            not _is_str_list(entry[key]),
            errors,
            f"{where}: {key} must be an array of strings",
        )
    errors.extend(_validate_baseline_status(entry, where))
    sign_off = entry["sign_off"]
    if _check_keys(sign_off, {"maintainer", "evidence"}, f"{where}.sign_off", errors):
        _err_if(
            not _is_str(sign_off["maintainer"]) or not _is_str(sign_off["evidence"]),
            errors,
            f"{where}.sign_off: maintainer and evidence are required",
        )
    errors.extend(_validate_findings(entry["findings"], where, _check_baseline_finding))
    return errors


def _validate_baseline_status(entry: dict, where: str) -> list[str]:
    errors: list[str] = []
    status = entry["status"]
    _err_if(
        not _one_of(status, _STATUSES), errors, f"{where}: unknown status {status!r}"
    )
    if status == "blocked":
        _err_if(
            not _is_str(entry["blocking_reason"]) or not entry["untested_scope"],
            errors,
            f"{where}: a blocked entry needs a blocking_reason and untested_scope",
        )
    else:
        _err_if(
            entry["blocking_reason"] is not None,
            errors,
            f"{where}: blocking_reason must be null unless blocked",
        )
    _err_if(
        status == "exercised" and entry["cache_key"] is None,
        errors,
        f"{where}: an exercised entry needs a cache_key",
    )
    return errors


# ---------------------------------------------------------------------------
# Pull-request state
# ---------------------------------------------------------------------------


def extract_report(comments: list[dict]) -> tuple[dict | None, Any, str | None]:
    """Return (comment, parsed report, error) for the latest report comment.

    Only the latest comment carrying the opening marker counts; an older valid
    report is never used as a fallback for a malformed newer one.
    """
    candidates = [c for c in comments if MARKER_OPEN in (c.get("body") or "")]
    if not candidates:
        return None, None, None
    comment = max(candidates, key=lambda c: (_parse_time(c["created_at"]), c["id"]))
    body = comment["body"]
    if body.count(MARKER_OPEN) != 1 or body.count(MARKER_CLOSE) != 1:
        return comment, None, "the report comment must hold exactly one marked block"
    start = body.index(MARKER_OPEN) + len(MARKER_OPEN)
    end = body.find(MARKER_CLOSE, start)
    if end < 0:
        return comment, None, "the closing marker precedes the opening marker"
    match = _FENCE.fullmatch(body[start:end])
    if not match:
        return comment, None, "the marked block must be exactly one fenced json block"
    try:
        return comment, _load_json(match.group(1)), None
    except (ValueError, RecursionError) as error:
        return comment, None, f"the report is not valid JSON: {error}"


def effective_label_event(events: list[dict], label: str) -> dict | None:
    """Return the latest ``labeled`` event for ``label`` if not later removed."""
    relevant = [e for e in events if e.get("label") == label]
    if not relevant:
        return None
    latest = max(
        enumerate(relevant),
        key=lambda pair: (_parse_time(pair[1]["created_at"]), pair[0]),
    )[1]
    return latest if latest.get("event") == "labeled" else None


# ---------------------------------------------------------------------------
# Evaluation
# ---------------------------------------------------------------------------


@dataclass
class Result:
    """Outcome of one evaluation."""

    changed: list[str] = field(default_factory=list)
    removed: list[str] = field(default_factory=list)
    renamed: dict[str, str] = field(default_factory=dict)
    failures: list[str] = field(default_factory=list)
    notes: list[str] = field(default_factory=list)
    coverage_missing: list[str] = field(default_factory=list)
    coverage_invalid: list[str] = field(default_factory=list)
    inventory: int = 0
    verdict: str | None = None

    @property
    def passed(self) -> bool:
        """Return True when no condition failed."""
        return not self.failures


_DIRECTIVE = re.compile(r"^\.\.[ \t]+([A-Za-z0-9][A-Za-z0-9_:+.-]*)::(?:[ \t]+(.*))?$")
_NOT_COMMENT = re.compile(r"^\.\.[ \t]+(?:_|\[|\|)")
# Directives whose body docutils does not parse as reStructuredText.
_LITERAL_BODY = {"code-block", "code", "sourcecode", "parsed-literal", "raw", "math"}


def include_targets(text: str) -> list[tuple[str, str]]:
    """Return (directive, argument) for each ``include``/``literalinclude``.

    Skips the bodies of comments, literal blocks (``::``) and directives whose
    body is not parsed as reStructuredText, so an example in a code block is
    not a dependency. The argument is the rest of the directive line, so a
    path containing spaces is kept whole. Docutils standard includes
    (``<name>``) are not repository files and are skipped.
    """
    out: list[tuple[str, str]] = []
    skip_deeper_than: int | None = None
    for raw in text.splitlines():
        line = raw.expandtabs(8)
        stripped = line.strip()
        if not stripped:
            continue
        indent = len(line) - len(line.lstrip(" "))
        if skip_deeper_than is not None:
            if indent > skip_deeper_than:
                continue
            skip_deeper_than = None
        match = _DIRECTIVE.match(stripped)
        if match:
            name, arg = match.group(1), (match.group(2) or "").strip()
            if name in {"include", "literalinclude"}:
                if arg and not arg.startswith("<"):
                    out.append((name, arg))
            elif name in _LITERAL_BODY:
                skip_deeper_than = indent
        elif (
            stripped.startswith("..")
            and (stripped == ".." or stripped[2] in " \t")
            and not _NOT_COMMENT.match(stripped)
        ):
            skip_deeper_than = indent  # a comment and its indented body
        elif stripped.endswith("::"):
            skip_deeper_than = indent  # an expanded literal block follows
    return out


def _is_doc_page(path: str) -> bool:
    return path.startswith(f"{DOCS_ROOT}/") and path.endswith(".rst")


def _label(git: Git, rev: str, path: str) -> str | None:
    data = git.show(rev, path)
    return doc_source(data.decode("utf-8", "replace")) if data is not None else None


def include_closure(git: Git, rev: str, page: str) -> set[str]:
    """Return the page plus every file it includes, transitively, at ``rev``.

    Follows ``include`` directives into the included file, whatever its
    extension, and records ``literalinclude`` targets without reading them
    (their content is literal text). A file reached both ways is parsed. A
    leading ``/`` is relative to ``docs/source`` (Sphinx's source root),
    otherwise to the including file's directory. A symbolic link within the
    repository is recorded together with the file it resolves to, and the
    target is what gets parsed. Other file-reading directives
    (``csv-table :file:``, ``raw :file:``, images, ``:download:``) are not
    followed.
    """
    seen: set[str] = set()
    parsed: set[str] = set()
    todo: list[tuple[str, bool]] = [(page, True)]
    while todo:
        path, parse = todo.pop()
        seen.add(path)
        real = git.resolve_path(rev, path)
        if real is not None and real != path:
            seen.add(real)
            path = real
        if not parse or path in parsed:
            continue
        parsed.add(path)
        data = git.show(rev, path) if real is not None else None
        if data is None:
            continue
        for directive, target in include_targets(data.decode("utf-8", "replace")):
            root = DOCS_ROOT if target.startswith("/") else posixpath.dirname(path)
            resolved = posixpath.normpath(posixpath.join(root, target.lstrip("/")))
            if resolved == ".." or resolved.startswith("../"):
                continue
            todo.append((resolved, directive == "include"))
    return seen


def hand_written_pages(git: Git, rev: str) -> list[str]:
    """List the hand-written RST pages under ``docs/source`` at ``rev``."""
    return [
        p
        for p in git.list_files(rev, DOCS_ROOT)
        if p.endswith(".rst") and _label(git, rev, p) == "hand-written"
    ]


def select_pages(
    git: Git, merge_base: str, head: str
) -> tuple[list[str], list[str], dict[str, set[str]], dict[str, str]]:
    """Select the hand-written pages a pull request affects.

    Returns (pages to report on, deleted hand-written pages, include closure of
    each selected page at head, renamed pages as {head path: base path}). A
    page is selected when it changed directly and is hand-written at the merge
    base or the head (a lost label is no escape), or when a file it includes
    changed.
    """
    changed: set[str] = set()
    removed: set[str] = set()
    renamed: dict[str, str] = {}
    touched: set[str] = set()
    # The diff is repository-wide: a page may include files outside docs/source.
    for status, old, new in git.diff_name_status(merge_base, head, "."):
        touched.update({old, new})
        if not _is_doc_page(old) and not _is_doc_page(new):
            continue
        base_hw = _is_doc_page(old) and _label(git, merge_base, old) == "hand-written"
        if status == "D" or (status == "R" and not _is_doc_page(new)):
            # A page renamed out of docs/source or away from .rst is gone as a page.
            if base_hw:
                removed.add(old)
            continue
        if base_hw or (_is_doc_page(new) and _label(git, head, new) == "hand-written"):
            changed.add(new)
            if status == "R" and base_hw:
                # The baseline entry is keyed by the base path; keep the link.
                renamed[new] = old
    closures: dict[str, set[str]] = {}
    if touched:
        for page in hand_written_pages(git, head):
            closure = include_closure(git, head, page)
            closures[page] = closure
            if closure & touched:
                changed.add(page)
        for page in hand_written_pages(git, merge_base):
            if (
                page not in closures
                and git.show(head, page) is not None
                and include_closure(git, merge_base, page) & touched
            ):
                changed.add(page)
    for page in changed:
        closures.setdefault(page, include_closure(git, head, page))
    return sorted(changed), sorted(removed), closures, renamed


def baseline_coverage(git: Git, base: str) -> tuple[int, list[str], list[str]]:
    """Return (hand-written page count, pages lacking entries, invalid entries)."""
    pages = hand_written_pages(git, base)
    missing, invalid = [], []
    for page in pages:
        data = git.show(base, baseline_path(page))
        if data is None:
            missing.append(page)
            continue
        try:
            errors = validate_baseline(_load_json(data.decode("utf-8")), page)
        except ValueError as error:
            errors = [f"{baseline_path(page)}: {error}"]
        invalid.extend(errors)
    return len(pages), missing, invalid


def evaluate(git: Git, base: str, head: str, snapshot: dict) -> Result:
    """Decide the gate for one pull request.

    ``snapshot`` is the recorded pull-request state: ``author``, ``labels``,
    ``comments`` ({id, author, created_at, updated_at, body}) and
    ``label_events`` ({event, label, actor, created_at}).
    """
    result = Result()
    base = git.resolve(base)
    head = git.resolve(head)
    merge_base = git.merge_base(base, head)
    result.inventory, result.coverage_missing, result.coverage_invalid = (
        baseline_coverage(git, base)
    )
    result.changed, result.removed, closures, result.renamed = select_pages(
        git, merge_base, head
    )
    if not result.changed and not result.removed:
        result.notes.append("no hand-written page changed; nothing to check")
        return result

    comment, report, error = extract_report(snapshot.get("comments", []))
    # Condition 1: a valid, current report naming every changed page.
    if comment is None:
        result.failures.append(
            "no exercise-docs PR report comment found "
            f"(expected a comment containing {MARKER_OPEN})"
        )
    elif error:
        result.failures.append(f"report comment {comment['id']}: {error}")
    else:
        try:
            schema_errors = validate_report(report)
        except (TypeError, AttributeError, IndexError, KeyError, RecursionError) as exc:
            # A shape the validators did not anticipate is still a bad report,
            # never a crash: report-only mode must stay green.
            schema_errors = [f"report: malformed ({type(exc).__name__}: {exc})"]
        if schema_errors:
            result.failures.extend(
                f"report comment {comment['id']}: {e}" for e in schema_errors
            )
        else:
            result.verdict = report["verdict"]
            _check_report_content(git, base, head, report, closures, result)

    # Condition 3: the sign-off label.
    _check_label(git, base, snapshot, comment, result)
    return result


def _check_report_content(
    git: Git,
    base: str,
    head: str,
    report: dict,
    closures: dict[str, set[str]],
    result: Result,
) -> None:
    pages = {p["path"]: p for p in report["pages"]}
    removed = {p["path"] for p in report["removed_pages"]}
    for path in result.changed:
        if path not in pages:
            result.failures.append(
                f"{path}: changed hand-written page missing from the report"
            )
    for path in result.removed:
        if path not in removed:
            result.failures.append(
                f"{path}: deleted hand-written page missing from the report's removed_pages"
            )
        elif not git.has_commit(report["head_commit"]):
            # Without the report's commit the deletion cannot be dated against it.
            result.failures.append(
                f"{path}: the report's head_commit {report['head_commit'][:12]} is "
                "not available, so the deletion cannot be confirmed; a fresh "
                "report is needed"
            )
        elif git.show(report["head_commit"], path) is not None:
            # The report must have been made after the deletion it signs off.
            result.failures.append(
                f"{path}: still present at the report's head_commit "
                f"{report['head_commit'][:12]}; the deletion needs a fresh report"
            )
    for path in result.changed:
        page = pages.get(path)
        if page is None:
            continue
        listed = {s["path"] for s in page["sources"]}
        # A link's own bytes are its target's name; the target it resolves
        # to is the source that must be listed.
        required = {
            p
            for p in closures.get(path, {path})
            if git.show(head, p) is not None and git.resolve_path(head, p) == p
        }
        unlisted = sorted(required - listed)
        if unlisted:
            result.failures.append(
                f"{path}: report sources omit included files {unlisted}"
            )
        _check_current(git, head, page, result)
        source = result.renamed.get(path, path)
        _check_baseline(git, base, report["base_commit"], page, source, result)


def _check_current(git: Git, head: str, page: dict, result: Result) -> None:
    """Condition 2: nothing the report covered for this page changed since its run."""
    path = page["path"]
    reported = [(s["path"], s["sha256"]) for s in page["sources"]]
    if page_hash(reported) != page["page_hash"]:
        result.failures.append(f"{path}: page_hash does not match the listed sources")
    run_commit = page["commit"]
    run_known = git.has_commit(run_commit)
    if not run_known:
        result.notes.append(
            f"{path}: run commit {run_commit[:12]} is not in this clone "
            "(rebased or force-pushed); currency judged on content hashes only"
        )
    for src_path, digest in reported:
        data = git.show(head, src_path)
        if data is None:
            result.failures.append(
                f"{path}: source {src_path} no longer exists at head"
            )
            continue
        if hashlib.sha256(data).hexdigest() != digest:
            result.failures.append(
                f"{path}: {src_path} changed after the report was run at "
                f"{run_commit[:12]}; a fresh report is needed"
            )
        if run_known:
            at_run = git.show(run_commit, src_path)
            if at_run is None or hashlib.sha256(at_run).hexdigest() != digest:
                result.failures.append(
                    f"{path}: reported digest of {src_path} does not match its bytes "
                    f"at the run commit {run_commit[:12]}"
                )


def _check_baseline(
    git: Git, base: str, report_base: str, page: dict, source: str, result: Result
) -> None:
    """Compare the report's baseline use with the entry trusted at the base.

    ``source`` is the page's path at the base: the page itself, or the path it
    was renamed from, whose entry still holds its recorded findings. The entry
    must have been read at the report's pinned base commit, which lies on the
    base branch, and must be unchanged at the current base. Every finding the
    entry records is accounted for as ``known`` or ``resolved``, and every
    such finding cites an ID the entry records.
    """
    path = page["path"]
    expected = baseline_path(source)
    current = git.show(base, expected)
    ref = page["baseline"]
    if ref is None:
        if current is not None:
            result.failures.append(
                f"{path}: report does not compare against the baseline entry {expected}"
            )
        bad = [f["id"] for f in page["findings"] if f["classification"] != "new"]
        if bad:
            result.failures.append(
                f"{path}: findings {bad} cite a baseline but the report names none"
            )
        return
    if ref["path"] != expected:
        result.failures.append(
            f"{path}: baseline path is {ref['path']!r}, expected {expected!r}"
        )
        return
    revision = ref["revision"]
    # Trust the baseline only as it stands on the base branch: a revision on the
    # PR branch, or an older entry, could supply forged or retired findings.
    if revision != report_base or not git.is_ancestor(revision, base):
        result.failures.append(
            f"{path}: baseline revision {revision[:12]} must be the report's "
            "base_commit and lie on the base branch"
        )
        return
    if current is None or git.show(revision, expected) != current:
        result.failures.append(
            f"{path}: baseline entry {expected} changed since the report read it; "
            "a fresh report is needed"
        )
        return
    try:
        entry = _load_json(current.decode("utf-8"))
    except ValueError as error:
        result.failures.append(f"{path}: baseline entry is not valid JSON: {error}")
        return
    errors = validate_baseline(entry, source)
    if errors:
        result.failures.extend(errors)
        return
    recorded = {f["id"] for f in entry["findings"]}
    cited = set()
    for finding in page["findings"]:
        if finding["classification"] == "new":
            continue
        cited.add(finding["baseline_id"])
        if finding["baseline_id"] not in recorded:
            result.failures.append(
                f"{path}: finding {finding['id']} cites baseline id "
                f"{finding['baseline_id']!r}, which {expected} does not record"
            )
    missing = sorted(recorded - cited)
    if missing:
        result.failures.append(
            f"{path}: baseline findings {missing} are not accounted for as known "
            "or resolved"
        )


def _check_label(
    git: Git, base: str, snapshot: dict, comment: dict | None, result: Result
) -> None:
    author = str(snapshot.get("author", "")).lower()
    if LABEL not in snapshot.get("labels", []):
        result.failures.append(f"label {LABEL!r} is not on the pull request")
        return
    event = effective_label_event(snapshot.get("label_events", []), LABEL)
    if event is None:
        result.failures.append(f"no current 'labeled' event found for {LABEL!r}")
        return
    text = git.show(base, MAINTAINERS_FILE)
    if text is None:
        raise InputError(f"{MAINTAINERS_FILE} not found at the base commit")
    maintainers = parse_maintainers(text.decode("utf-8"))
    actor = str(event.get("actor") or "").lower()
    if actor not in maintainers:
        result.failures.append(
            f"{LABEL!r} was applied by @{actor or 'unknown'}, who is not a maintainer "
            f"in {MAINTAINERS_FILE}"
        )
    elif actor == author:
        result.failures.append(
            f"{LABEL!r} was applied by the pull request's author @{actor}; "
            "another maintainer must apply it"
        )
    if comment is not None:
        edited = _parse_time(comment.get("updated_at") or comment["created_at"])
        if _parse_time(event["created_at"]) < edited:
            result.failures.append(
                f"{LABEL!r} was applied before the report comment was last posted "
                "or edited; the maintainer must re-apply it after reading the report"
            )


# ---------------------------------------------------------------------------
# GitHub fetch (live mode) and CLI
# ---------------------------------------------------------------------------


def _gh_items(endpoint: str) -> list[dict]:
    proc = subprocess.run(
        ["gh", "api", "--paginate", endpoint, "--jq", ".[]"],
        capture_output=True,
        text=True,
        check=False,
    )
    if proc.returncode != 0:
        raise InputError(f"gh api {endpoint} failed: {proc.stderr.strip()}")
    return [json.loads(line) for line in proc.stdout.splitlines() if line.strip()]


def fetch_snapshot(repo: str, number: int) -> dict:
    """Read the pull request's author, labels, comments and label events."""
    proc = subprocess.run(
        ["gh", "api", f"repos/{repo}/pulls/{number}"],
        capture_output=True,
        text=True,
        check=False,
    )
    if proc.returncode != 0:
        raise InputError(f"gh api pulls/{number} failed: {proc.stderr.strip()}")
    pull = json.loads(proc.stdout)
    comments = _gh_items(f"repos/{repo}/issues/{number}/comments?per_page=100")
    events = _gh_items(f"repos/{repo}/issues/{number}/events?per_page=100")
    return {
        "number": number,
        "author": pull["user"]["login"],
        "labels": sorted(label["name"] for label in pull["labels"]),
        "comments": [
            {
                "id": c["id"],
                "author": (c.get("user") or {}).get("login"),
                "created_at": c["created_at"],
                "updated_at": c.get("updated_at") or c["created_at"],
                "body": c.get("body") or "",
            }
            for c in comments
        ],
        "label_events": [
            {
                "event": e["event"],
                "label": (e.get("label") or {}).get("name"),
                "actor": (e.get("actor") or {}).get("login"),
                "created_at": e["created_at"],
            }
            for e in events
            if e.get("event") in {"labeled", "unlabeled"}
        ],
    }


def render(result: Result, enforce: bool) -> str:
    """Render a Markdown summary (ASCII only)."""
    if (not result.changed and not result.removed) or result.passed:
        state = "PASS"
    else:
        state = "FAIL" if enforce else "WOULD FAIL (report-only)"
    lines = [f"## Exercise-docs gate: {state}", ""]
    lines.append(
        f"- Mode: {'enforcing' if enforce else 'report-only (gh#2188 pending)'}"
    )
    lines.append(
        f"- Baseline coverage at base: {result.inventory - len(result.coverage_missing)}"
        f" of {result.inventory} hand-written pages have an entry"
        + (
            f"; {len(result.coverage_invalid)} entry problems"
            if result.coverage_invalid
            else ""
        )
    )
    lines.append(f"- Changed hand-written pages: {len(result.changed)}")
    lines.extend(f"  - `{p}`" for p in result.changed)
    if result.removed:
        lines.append(f"- Deleted hand-written pages: {len(result.removed)}")
        lines.extend(f"  - `{p}`" for p in result.removed)
    if result.verdict:
        lines.append(f"- Report verdict: `{result.verdict}` (informational)")
    if result.failures:
        lines += ["", "### Failures", ""]
        lines.extend(f"- [X] {f}" for f in result.failures)
    if result.notes:
        lines += ["", "### Notes", ""]
        lines.extend(f"- {n}" for n in result.notes)
    return "\n".join(lines) + "\n"


def main(argv: list[str] | None = None) -> int:
    """Run the gate from the command line and return the exit code."""
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--repo-root", type=Path, default=Path.cwd())
    parser.add_argument("--base", required=True, help="base commit of the pull request")
    parser.add_argument("--head", required=True, help="head commit of the pull request")
    source = parser.add_mutually_exclusive_group(required=True)
    source.add_argument(
        "--snapshot", type=Path, help="recorded pull-request state (JSON)"
    )
    source.add_argument("--pr", type=int, help="pull request number to fetch with gh")
    parser.add_argument("--repo", default=os.environ.get("GITHUB_REPOSITORY", ""))
    parser.add_argument("--write-snapshot", type=Path, help="save the fetched state")
    parser.add_argument(
        "--enforce",
        action="store_true",
        help="fail on gate failures and on incomplete baseline coverage",
    )
    args = parser.parse_args(argv)
    try:
        if args.snapshot:
            snapshot = _load_json(args.snapshot.read_text(encoding="utf-8"))
        else:
            if not args.repo:
                raise InputError("--repo (or GITHUB_REPOSITORY) is required with --pr")
            snapshot = fetch_snapshot(args.repo, args.pr)
            if args.write_snapshot:
                args.write_snapshot.write_text(
                    json.dumps(snapshot, indent=2, sort_keys=True) + "\n",
                    encoding="utf-8",
                )
        result = evaluate(Git(args.repo_root), args.base, args.head, snapshot)
    except (
        InputError,
        OSError,
        ValueError,
        KeyError,
        subprocess.CalledProcessError,
    ) as error:
        print(f"::error::exercise-docs gate cannot decide: {error}")
        return 2
    if args.enforce and (result.coverage_missing or result.coverage_invalid):
        result.failures.insert(
            0,
            f"switch-on precondition unmet: {len(result.coverage_missing)} hand-written "
            f"pages lack a baseline entry and {len(result.coverage_invalid)} entry "
            "problems were found (gh#2188)",
        )
        result.failures[1:1] = result.coverage_invalid
    summary = render(result, args.enforce)
    print(summary)
    path_summary = os.environ.get("GITHUB_STEP_SUMMARY")
    if path_summary:
        with open(path_summary, "a", encoding="utf-8") as handle:
            handle.write(summary)
    if result.passed:
        return 0
    if args.enforce:
        for failure in result.failures:
            print(f"::error::{failure}")
        return 1
    print(
        "::notice::exercise-docs gate is report-only until gh#2188 lands; "
        f"{len(result.failures)} condition(s) would fail"
    )
    return 0


if __name__ == "__main__":
    sys.exit(main())
