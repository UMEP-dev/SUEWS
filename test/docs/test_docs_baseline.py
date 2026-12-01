"""Contracts for the exercise-docs baseline entries under ``dev-ref/docs-baseline/``.

The entries follow the baseline schema (version 1) in
``.claude/skills/exercise-docs/references/record-format.md``; the rules below
mirror the baseline validation in the #2187 merge check so that an entry
committed here is read the same way by that check. Two fields are owned by a
maintainer and may be ``null`` while an entry awaits sign-off: ``sign_off`` and
each finding's ``disposition``. An entry with either left ``null`` is a draft:
it lives under ``drafts/``, outside the path the #2187 check reads, and the
inventory records it as ``drafted-pending-sign-off``. An entry directly under
``dev-ref/docs-baseline/`` must be complete, exactly as the check requires.
"""

import hashlib
import importlib.util
import json
import os
from pathlib import Path, PurePosixPath
import re
import subprocess

import pytest

pytestmark = [pytest.mark.tooling, pytest.mark.contract("C-TOOLING")]

ROOT = Path(__file__).resolve().parents[2]
DOCS_ROOT = "docs/source"
BASELINE_DIR = ROOT / "dev-ref/docs-baseline"
INVENTORY = BASELINE_DIR / "inventory.json"
DRAFTS_DIR = BASELINE_DIR / "drafts"

_spec = importlib.util.spec_from_file_location(
    "doc_source", ROOT / "docs/source/_ext/doc_source.py"
)
assert _spec is not None and _spec.loader is not None
_doc_source = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(_doc_source)

_COMMIT = re.compile(r"[0-9a-f]{40}")
_HASH = re.compile(r"[0-9a-f]{64}")
_FINDING_ID = re.compile(r"F[0-9]{2}")
_INCLUDE = re.compile(r"^[ \t]*\.\.[ \t]+(?:include|literalinclude)::[ \t]+(\S+)", re.M)
_FILE_OPTION = re.compile(r"^[ \t]+:file:[ \t]+(\S+)", re.M)
_BASELINE_KEYS = {
    "schema_version",
    "page",
    "commit",
    "page_hash",
    "cache_key",
    "status",
    "blocking_reason",
    "findings",
    "untested_scope",
    "evidence",
    "sign_off",
}
_STATUSES = {"exercised", "no-executable-steps", "blocked"}
_CLASSIFICATIONS = {"no-executable-steps", "executable"}
_BASELINE_STATES = {"drafted-pending-sign-off", "signed-off", "pending-exercise-run"}


def _no_duplicates(pairs):
    keys = [key for key, _ in pairs]
    if len(keys) != len(set(keys)):
        raise ValueError(f"duplicate keys in JSON object: {keys}")
    return dict(pairs)


def _load(path: Path):
    return json.loads(
        path.read_text(encoding="utf-8"), object_pairs_hook=_no_duplicates
    )


def _hand_written_pages() -> list[str]:
    """List tracked hand-written RST pages, as the #2187 check does."""
    tracked = subprocess.run(
        ["git", "-C", str(ROOT), "ls-files", "-z", "--", DOCS_ROOT],
        check=True,
        capture_output=True,
        text=True,
    ).stdout.split("\0")
    pages = []
    for path in sorted(p for p in tracked if p.endswith(".rst")):
        fields, _ = _doc_source.read_header((ROOT / path).read_text(encoding="utf-8"))
        values = fields.get("doc-source", [])
        if len(values) == 1 and values[0] == "hand-written":
            pages.append(path)
    return pages


def _committed_bytes(path: str) -> bytes | None:
    """Return a file's bytes at HEAD, as the #2187 check reads them with git."""
    result = subprocess.run(
        ["git", "-C", str(ROOT), "show", f"HEAD:{path}"],
        capture_output=True,
        check=False,
    )
    return result.stdout if result.returncode == 0 else None


def _include_closure(page: str) -> set[str]:
    """Return the page plus every file it draws text from, transitively.

    Follows ``include`` and ``literalinclude`` as the #2187 check does, and also
    the ``:file:`` option of ``csv-table`` and similar directives, whose files
    are part of the page's source snapshot under record-format.md.
    """
    seen: set[str] = set()
    todo = [page]
    while todo:
        path = todo.pop()
        if path in seen:
            continue
        seen.add(path)
        data = _committed_bytes(path)
        if data is None or not path.endswith((".rst", ".txt", ".inc")):
            continue
        text = data.decode("utf-8", "replace")
        for target in _INCLUDE.findall(text) + _FILE_OPTION.findall(text):
            root = (
                DOCS_ROOT if target.startswith("/") else str(PurePosixPath(path).parent)
            )
            resolved = os.path.normpath(f"{root}/{target.lstrip('/')}").replace(
                os.sep, "/"
            )
            if not resolved.startswith(".."):
                todo.append(resolved)
    return seen


def _page_hash(page: str) -> str:
    """Hash ``[[path, sha256], ...]`` over the committed source closure."""
    sources = []
    for path in _include_closure(page):
        data = _committed_bytes(path)
        if data is not None:
            sources.append([path, hashlib.sha256(data).hexdigest()])
    canonical = json.dumps(sorted(sources), ensure_ascii=True, separators=(",", ":"))
    return hashlib.sha256(canonical.encode("utf-8")).hexdigest()


def _entry_files() -> list[Path]:
    """Every entry, drafted or signed off."""
    return sorted(BASELINE_DIR.rglob("*.rst.json"))


def _is_draft(entry_file: Path) -> bool:
    return DRAFTS_DIR in entry_file.parents


def _page_of(entry_file: Path) -> str:
    root = DRAFTS_DIR if _is_draft(entry_file) else BASELINE_DIR
    return entry_file.relative_to(root).as_posix()[: -len(".json")]


def _entry_id(entry_file: Path) -> str:
    return entry_file.relative_to(BASELINE_DIR).as_posix()


def _is_str(value) -> bool:
    return isinstance(value, str) and bool(value)


def _is_str_list(value) -> bool:
    return isinstance(value, list) and all(_is_str(item) for item in value)


def _cache_key_valid(cache_key) -> bool:
    return cache_key is None or (
        isinstance(cache_key, list)
        and len(cache_key) == 3
        and all(isinstance(item, str) for item in cache_key)
        and bool(_HASH.fullmatch(cache_key[0]))
    )


def _status_errors(entry) -> list[str]:
    errors = []
    status = entry["status"]
    if status not in _STATUSES:
        errors.append(f"unknown status {status!r}")
    if not _cache_key_valid(entry["cache_key"]):
        errors.append("cache_key must be null or [hash, version, model]")
    if status == "exercised" and entry["cache_key"] is None:
        errors.append("an exercised entry needs a cache_key")
    if status == "no-executable-steps" and entry["cache_key"] is not None:
        errors.append(
            "a no-executable-steps entry has no compile, so cache_key is null"
        )
    if status == "blocked":
        if not _is_str(entry["blocking_reason"]) or not entry["untested_scope"]:
            errors.append("a blocked entry needs a blocking_reason and untested_scope")
    elif entry["blocking_reason"] is not None:
        errors.append("blocking_reason must be null unless blocked")
    return errors


def _identity_errors(entry, page: str) -> list[str]:
    errors = []
    if entry["page"] != page:
        errors.append(f"page is {entry['page']!r}, expected {page!r}")
    if not (isinstance(entry["commit"], str) and _COMMIT.fullmatch(entry["commit"])):
        errors.append("commit must be a full lower-case commit")
    if not (
        isinstance(entry["page_hash"], str) and _HASH.fullmatch(entry["page_hash"])
    ):
        errors.append("page_hash must be a SHA-256 hex digest")
    for key in ("untested_scope", "evidence"):
        if not isinstance(entry[key], list) or not all(
            isinstance(item, str) for item in entry[key]
        ):
            errors.append(f"{key} must be an array of strings")
    if not entry["evidence"]:
        errors.append("evidence must point to the factual-check or run record")
    sign_off = entry["sign_off"]
    if sign_off is not None and not (
        isinstance(sign_off, dict)
        and set(sign_off) == {"maintainer", "evidence"}
        and _is_str(sign_off["maintainer"])
        and _is_str(sign_off["evidence"])
    ):
        errors.append("sign_off must be null (pending) or {maintainer, evidence}")
    return errors


def _finding_errors(finding, signed: bool) -> list[str]:
    if not isinstance(finding, dict) or set(finding) != {
        "id",
        "summary",
        "evidence",
        "disposition",
    }:
        return [f"finding has the wrong fields: {finding!r}"]
    errors = []
    fid = finding["id"]
    if not (isinstance(fid, str) and _FINDING_ID.fullmatch(fid)):
        errors.append(f"finding id {fid!r} must match F<two digits>")
    if not _is_str(finding["summary"]) or "\n" in finding["summary"]:
        errors.append(f"{fid}: summary must be one non-empty line")
    if not _is_str_list(finding["evidence"]) or not finding["evidence"]:
        errors.append(f"{fid}: evidence must be a non-empty array of strings")
    disp = finding["disposition"]
    if disp is not None and not (
        isinstance(disp, dict)
        and len(disp) == 1
        and next(iter(disp)) in {"issue", "declined"}
        and _is_str(next(iter(disp.values())))
    ):
        errors.append(f"{fid}: disposition must be null, {{issue}} or {{declined}}")
    if signed and disp is None:
        errors.append(f"{fid}: a signed-off entry needs a disposition for each finding")
    return errors


def _schema_errors(entry, page: str) -> list[str]:
    """Return baseline schema errors, allowing ``null`` for maintainer-owned fields."""
    if not isinstance(entry, dict) or entry.get("schema_version") != 1:
        return ["expected a schema_version 1 object"]
    if set(entry) != _BASELINE_KEYS:
        return [f"fields differ from the schema: {sorted(set(entry) ^ _BASELINE_KEYS)}"]
    errors = _identity_errors(entry, page) + _status_errors(entry)
    findings = entry["findings"]
    if not isinstance(findings, list):
        return [*errors, "findings must be an array"]
    ids = [f.get("id") for f in findings if isinstance(f, dict)]
    if len(ids) != len(set(ids)):
        errors.append(f"duplicate finding ids: {ids}")
    signed = entry["sign_off"] is not None
    for finding in findings:
        errors.extend(_finding_errors(finding, signed))
    return errors


@pytest.fixture(scope="module")
def inventory():
    return _load(INVENTORY)


@pytest.fixture(scope="module")
def hand_written():
    return _hand_written_pages()


def test_inventory_covers_every_hand_written_page(inventory, hand_written):
    """Every hand-written page is triaged exactly once, and nothing else is."""
    pages = [item["page"] for item in inventory["pages"]]
    assert len(pages) == len(set(pages)), "duplicate pages in the inventory"
    assert sorted(pages) == hand_written


def test_inventory_records_classification_and_state(inventory):
    """Each page is classified, and an executable page is ranked for a run."""
    assert _COMMIT.fullmatch(inventory["inventory_commit"])
    ranks = []
    for item in inventory["pages"]:
        assert item["classification"] in _CLASSIFICATIONS, item
        assert item["baseline_state"] in _BASELINE_STATES, item
        if item["classification"] == "executable":
            assert isinstance(item["rank"], int) and item["rank"] > 0, item
            ranks.append(item["rank"])
        else:
            assert item["rank"] is None, item
            assert item["baseline_state"] != "pending-exercise-run", item
    assert sorted(ranks) == list(range(1, len(ranks) + 1)), "ranks must be 1..N"


def _entry_path(item) -> Path:
    root = (
        DRAFTS_DIR
        if item["baseline_state"] == "drafted-pending-sign-off"
        else BASELINE_DIR
    )
    return root / f"{item['page']}.json"


def test_entry_status_matches_classification(inventory):
    """A non-executable page records no steps; an executable one a run or a block."""
    for item in inventory["pages"]:
        if item["baseline_state"] == "pending-exercise-run":
            continue
        status = _load(_entry_path(item))["status"]
        if item["classification"] == "no-executable-steps":
            assert status == "no-executable-steps", item["page"]
        else:
            assert status in {"exercised", "blocked"}, item["page"]


def test_entry_files_match_the_inventory(inventory):
    """Each drafted or signed-off page has exactly one entry, in the right place."""
    expected = {
        _entry_path(item)
        for item in inventory["pages"]
        if item["baseline_state"] != "pending-exercise-run"
    }
    assert set(_entry_files()) == expected


@pytest.mark.parametrize("entry_file", _entry_files(), ids=_entry_id)
def test_entry_is_schema_valid(entry_file):
    """Each entry parses without duplicate keys and follows the baseline schema."""
    assert _schema_errors(_load(entry_file), _page_of(entry_file)) == []


@pytest.mark.parametrize("entry_file", _entry_files(), ids=_entry_id)
def test_only_drafts_leave_maintainer_fields_empty(entry_file):
    """Unsigned entries stay under drafts/; entries the check reads are complete."""
    entry = _load(entry_file)
    pending = entry["sign_off"] is None or any(
        finding["disposition"] is None for finding in entry["findings"]
    )
    assert pending == _is_draft(entry_file)


@pytest.mark.parametrize("entry_file", _entry_files(), ids=_entry_id)
def test_entry_page_hash_matches_current_sources(entry_file):
    """The recorded hash still describes the page and its sources at HEAD."""
    entry = _load(entry_file)
    assert entry["page_hash"] == _page_hash(_page_of(entry_file)), (
        f"{_page_of(entry_file)} or one of its sources changed since the baseline "
        f"was recorded at {entry['commit'][:12]}; refresh the entry"
    )


def test_schema_errors_reject_malformed_entries():
    """The validator itself rejects the malformations the #2187 check rejects."""
    page = "docs/source/example.rst"
    good = {
        "schema_version": 1,
        "page": page,
        "commit": "a" * 40,
        "page_hash": "b" * 64,
        "cache_key": None,
        "status": "no-executable-steps",
        "blocking_reason": None,
        "findings": [
            {"id": "F01", "summary": "one line", "evidence": ["e"], "disposition": None}
        ],
        "untested_scope": [],
        "evidence": ["record"],
        "sign_off": None,
    }
    assert _schema_errors(good, page) == []
    bad_cases = [
        {**good, "extra": 1},
        {**good, "commit": "abc"},
        {**good, "status": "passed"},
        {**good, "blocking_reason": "x"},
        {**good, "sign_off": {"maintainer": ""}},
        {**good, "findings": good["findings"] * 2},
        {**good, "findings": [{**good["findings"][0], "id": "1"}]},
        {**good, "findings": [{**good["findings"][0], "summary": "a\nb"}]},
        {
            **good,
            "findings": [{**good["findings"][0], "disposition": {"pending": "x"}}],
        },
        {**good, "sign_off": {"maintainer": "m", "evidence": "e"}},
    ]
    for case in bad_cases:
        assert _schema_errors(case, page), case
    with pytest.raises(ValueError, match="duplicate keys"):
        json.loads('{"a": 1, "a": 2}', object_pairs_hook=_no_duplicates)
