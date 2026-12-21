r"""Stage and fail-closed combine sharded Python coverage databases.

The nightly `python_coverage` job in `.github/workflows/build-wheels-reusable.yml`
runs the test suite across six parallel shards using `scripts.suews.pytest_shard`,
`scripts.suews.pytest_ci_metrics`, and `scripts.suews.pytest_coverage_guard`.
Because `actions/upload-artifact` excludes dotfiles by default, each shard
verifies session completeness through `pytest_ci_metrics.validate_lane_document()`,
checks shard membership (`shard_of(node_id, shard_total) == shard_index`),
rejects fixture errors and missing `pytest-cov` worker acknowledgements via the
guard document, folds in any coverage data file written after pytest-cov's
combine, validates its combined `.coverage` SQLite database, and stages it under a non-dot filename
(`coverage-shard-K.db`) beside a completion marker JSON (`shard-K-marker.json`).

The downstream `python_coverage_combine` job downloads the shard artefacts and
runs this script's `combine` subcommand in an environment carrying only the
pinned `coverage` package (no `pytest` import at module load or combine time).
It fails closed unless every expected shard `1..N` is present with a valid
completion marker, distinct inventory fingerprint, matching SHA-256 digest, and
intact branch-coverage SQLite database readable by the pinned `coverage.py`
reader. Reporting is scoped with `--include=src/supy/*,mcp/src/suews_mcp/*` so
temporary fixture modules loaded under `supy.*` (e.g. `test_code_examples.py`)
do not break report generation on the fresh combine runner, while genuinely
missing production sources under `src/supy/` or `mcp/src/suews_mcp/` still fail
closed.

Certification boundary (advisory nightly recording job): each shard certifies
its own session (`validate_lane_document()`, `shard_of` membership, and
`pytest_coverage_guard` fixture and worker-ack checks) and `combine` checks
distinct shard inventories and database integrity. Nothing checks that the
shards together ran the whole selection: the node-id hash split is
deterministic, and no other job reads these shards' metrics (the gating lanes'
`Core-test guard (Linux)` does not run on the scheduled run that records
coverage), so a collection that differs between shard runners would go
unnoticed here.

Usage::

    python scripts/suews/coverage_shards.py stage \
        --shard 1 --total 6 --pytest-exit-code 0 \
        --metrics-json coverage-shard-metrics/shard-1-metrics.json \
        --guard-json coverage-shard-metrics/shard-1-guard.json \
        --source-db .coverage --out-dir coverage-shard

    python scripts/suews/coverage_shards.py combine \
        --shards-dir downloaded-shards --expected-shards 6 \
        --json-out coverage/coverage.json --xml-out coverage/coverage.xml \
        --markdown-error "$GITHUB_STEP_SUMMARY"
"""

from __future__ import annotations

import argparse
import glob
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import sqlite3
import subprocess
import sys
import tempfile
from typing import Any

SCHEMA_VERSION = 1
# Must equal pytest_coverage_guard.GUARD_SCHEMA_VERSION; this module cannot
# import that plugin because combine runs without pytest installed.
GUARD_SCHEMA_VERSION = 2
EXPECTED_COVERAGE_SCHEMA_VERSION = 7
ALLOWED_PYTEST_EXIT_CODES = (0, 1)
REPORT_INCLUDE_PATTERNS = "src/supy/*,mcp/src/suews_mcp/*"
_UNMAPPED_WHEEL_SEGMENTS = ("/site-packages/supy/", "/site-packages/suews_mcp/")
REQUIRED_TABLES = frozenset({
    "coverage_schema",
    "meta",
    "file",
    "arc",
    "context",
    "line_bits",
    "tracer",
})
_SHA256_RE = re.compile(r"[0-9a-f]{64}")  # always used with fullmatch()
_FLAT_MARKER_RE = re.compile(r"^shard-(\d+)-marker\.json$")
_FLAT_DB_RE = re.compile(r"^coverage-shard-(\d+)\.db$")
_COMBINE_WARNING_MARKERS = (
    "CoverageWarning",
    "Couldn't use data file",
    "No data to combine",
)


def _is_strict_int(value: Any) -> bool:
    """Return True when ``value`` is an int and not a bool."""
    return isinstance(value, int) and not isinstance(value, bool)


def shard_artifact_name(shard_index: int, shard_total: int) -> str:
    """Return the canonical artefact directory name for shard ``K`` of ``N``."""
    return f"python-coverage-shard-{shard_index}-of-{shard_total}"


def shard_db_filename(shard_index: int) -> str:
    """Return the non-dot staged SQLite filename for shard ``K``."""
    return f"coverage-shard-{shard_index}.db"


def shard_marker_filename(shard_index: int) -> str:
    """Return the completion marker JSON filename for shard ``K``."""
    return f"shard-{shard_index}-marker.json"


def sha256_file(path: Path) -> str:
    """Return the lowercase hex SHA-256 digest of ``path``."""
    digest = hashlib.sha256()
    with path.open("rb") as handle:
        for chunk in iter(lambda: handle.read(65536), b""):
            digest.update(chunk)
    return digest.hexdigest()


def _expected_coverage_schema_version() -> int:
    """Return the SQLite schema version expected by the installed coverage.py."""
    try:
        from coverage import sqldata  # ruff: ignore[import-outside-top-level]
    except ImportError:
        return EXPECTED_COVERAGE_SCHEMA_VERSION
    return int(getattr(sqldata, "SCHEMA_VERSION", EXPECTED_COVERAGE_SCHEMA_VERSION))


def _check_relational_integrity(con: sqlite3.Connection, db_path: Path) -> None:
    """Reject NULL or dangling foreign-key references that SQLite FK checks allow."""
    integrity_queries = (
        (
            "invalid file path",
            "SELECT COUNT(*) FROM file WHERE path IS NULL OR path = ''",
        ),
        (
            "null context value",
            "SELECT COUNT(*) FROM context WHERE context IS NULL",
        ),
        (
            "arc with missing or null file_id",
            "SELECT COUNT(*) FROM arc WHERE file_id IS NULL OR file_id NOT IN (SELECT id FROM file)",
        ),
        (
            "arc with missing or null context_id",
            "SELECT COUNT(*) FROM arc WHERE context_id IS NULL OR context_id NOT IN (SELECT id FROM context)",
        ),
        (
            "arc with null line numbers",
            "SELECT COUNT(*) FROM arc WHERE fromno IS NULL OR tono IS NULL",
        ),
        (
            "line_bits with missing or null file_id",
            "SELECT COUNT(*) FROM line_bits WHERE file_id IS NULL OR file_id NOT IN (SELECT id FROM file)",
        ),
        (
            "line_bits with missing or null context_id",
            "SELECT COUNT(*) FROM line_bits WHERE context_id IS NULL OR context_id NOT IN (SELECT id FROM context)",
        ),
    )
    for label, sql in integrity_queries:
        bad_count = int(con.execute(sql).fetchone()[0])
        if bad_count > 0:
            raise ValueError(f"{db_path} contains {bad_count} row(s) with {label}")


def _query_coverage_db(con: sqlite3.Connection, db_path: Path) -> tuple[int, int]:
    """Read schema version, integrity, branch metadata, and counts from a coverage DB."""
    quick_check = con.execute("PRAGMA quick_check").fetchall()
    if quick_check != [("ok",)]:
        raise ValueError(f"{db_path} failed SQLite quick_check: {quick_check!r}")

    fk_errors = con.execute("PRAGMA foreign_key_check").fetchall()
    if fk_errors:
        raise ValueError(
            f"{db_path} failed SQLite foreign_key_check ({len(fk_errors)} violation(s))"
        )

    tables = {
        row[0]
        for row in con.execute(
            "SELECT name FROM sqlite_master WHERE type = 'table'"
        ).fetchall()
    }
    missing_tables = sorted(REQUIRED_TABLES - tables)
    if missing_tables:
        raise ValueError(
            f"{db_path} is missing coverage tables: {', '.join(missing_tables)}"
        )

    schema_rows = con.execute("SELECT version FROM coverage_schema").fetchall()
    expected_schema = _expected_coverage_schema_version()
    if len(schema_rows) != 1 or not _is_strict_int(schema_rows[0][0]):
        raise ValueError(
            f"{db_path} has malformed coverage_schema version "
            f"{schema_rows!r} (expected integer {expected_schema})"
        )
    if schema_rows[0][0] != expected_schema:
        raise ValueError(
            f"{db_path} has incompatible coverage_schema version "
            f"{schema_rows[0][0]!r} (expected {expected_schema})"
        )

    meta = dict(con.execute("SELECT key, value FROM meta").fetchall())
    if str(meta.get("has_arcs", "")) != "1":
        raise ValueError(
            f"{db_path} does not record branch coverage "
            f"(meta.has_arcs={meta.get('has_arcs')!r})"
        )

    _check_relational_integrity(con, db_path)

    file_count = int(con.execute("SELECT COUNT(*) FROM file").fetchone()[0])
    arc_count = int(con.execute("SELECT COUNT(*) FROM arc").fetchone()[0])
    return file_count, arc_count


def _check_no_unmapped_wheel_paths(db_path: Path, measured_files: set[str]) -> None:
    """Fail closed if any installed wheel path was not remapped to the checkout tree.

    `coverage.py` only applies `[tool.coverage.paths]` when the destination file
    exists on disk. If a production wheel module is missing from the checkout,
    its path stays under `site-packages/...` and `--include` would silently drop
    it. Temporary fixture files loaded from outside `site-packages` are allowed
    here and excluded by `--include` during reporting.
    """
    unmapped_wheel = sorted(
        path
        for path in measured_files
        if any(
            segment in path.replace("\\", "/")
            for segment in _UNMAPPED_WHEEL_SEGMENTS
        )
    )
    if unmapped_wheel:
        sample = ", ".join(unmapped_wheel[:5])
        raise ValueError(
            f"{db_path} contains {len(unmapped_wheel)} unmapped wheel source(s) "
            f"whose checkout file is missing: {sample}"
        )


def _validate_with_coverage_reader(
    db_path: Path,
    expected_files: int,
    *,
    required: bool,
    reject_unmapped_wheel: bool = False,
) -> None:
    """Read ``db_path`` through coverage.py's own CoverageData reader."""
    try:
        from coverage import CoverageData  # ruff: ignore[import-outside-top-level]
    except ImportError as exc:
        if required:
            raise ValueError(
                f"coverage package is required to validate {db_path}: {exc}"
            ) from exc
        return

    data = CoverageData(basename=str(db_path))
    try:
        data.read()
    except Exception as exc:
        raise ValueError(f"coverage.py rejected {db_path}: {exc}") from exc

    if not data.has_arcs():
        raise ValueError(f"coverage.py reports no branch arcs in {db_path}")
    measured_files = set(data.measured_files())
    measured_count = len(measured_files)
    if measured_count != expected_files:
        raise ValueError(
            f"coverage.py read {measured_count} measured file(s) from {db_path} "
            f"(SQLite file table has {expected_files})"
        )
    if reject_unmapped_wheel:
        _check_no_unmapped_wheel_paths(db_path, measured_files)


def validate_coverage_db(
    db_path: Path,
    *,
    require_coverage_reader: bool = False,
    reject_unmapped_wheel: bool = False,
) -> tuple[int, int]:
    """Validate that ``db_path`` is an intact branch-coverage SQLite database.

    Returns ``(measured_files, measured_arcs)`` on success and raises
    ``ValueError`` on any structural, integrity, schema, or branch-tracking error.
    """
    if db_path.is_symlink():
        raise ValueError(f"{db_path} must be a regular file, not a symlink")
    if not db_path.is_file():
        raise ValueError(f"{db_path} does not exist or is not a regular file")
    if db_path.stat().st_size == 0:
        raise ValueError(f"{db_path} is empty (0 bytes)")

    uri = f"{db_path.resolve().as_uri()}?mode=ro"
    try:
        con = sqlite3.connect(uri, uri=True)
    except sqlite3.Error as exc:
        raise ValueError(f"{db_path} could not be opened as SQLite: {exc}") from exc

    try:
        file_count, arc_count = _query_coverage_db(con, db_path)
    except sqlite3.Error as exc:
        raise ValueError(f"{db_path} is not a valid coverage database: {exc}") from exc
    finally:
        con.close()

    if file_count <= 0:
        raise ValueError(f"{db_path} contains no measured files")
    if arc_count <= 0:
        raise ValueError(f"{db_path} contains no measured arcs")

    _validate_with_coverage_reader(
        db_path,
        file_count,
        required=require_coverage_reader,
        reject_unmapped_wheel=reject_unmapped_wheel,
    )
    return file_count, arc_count


def _load_stage_helpers() -> tuple[Any, Any]:
    """Lazily import pytest-dependent stage helpers so ``combine`` needs no pytest."""
    try:
        from .pytest_ci_metrics import (  # ruff: ignore[import-outside-top-level]
            validate_lane_document,
        )
        from .pytest_shard import shard_of  # ruff: ignore[import-outside-top-level]
    except ImportError:
        from pytest_ci_metrics import (  # ruff: ignore[import-outside-top-level]
            validate_lane_document,
        )
        from pytest_shard import shard_of  # ruff: ignore[import-outside-top-level]
    return validate_lane_document, shard_of


def _validate_coverage_guard(guard_json: Path) -> None:
    """Reject shards with fixture errors or missing worker cov acks."""
    if guard_json.is_symlink():
        raise ValueError(f"coverage guard file {guard_json} must not be a symlink")
    if not guard_json.is_file():
        raise ValueError(f"missing shard coverage guard file {guard_json}")

    try:
        payload = json.loads(guard_json.read_text(encoding="utf-8"))
    except (OSError, ValueError) as exc:
        raise ValueError(f"unreadable coverage guard {guard_json}: {exc}") from exc

    if not isinstance(payload, dict):
        raise ValueError(f"coverage guard {guard_json} must be a JSON object")
    if not _is_strict_int(payload.get("schema_version")) or (
        payload["schema_version"] != GUARD_SCHEMA_VERSION
    ):
        raise ValueError(
            f"unexpected coverage guard schema_version {payload.get('schema_version')!r}"
        )

    for key, label in (
        ("fixture_error_nodes", "fixture setup/teardown error"),
        ("missing_cov_workers", "xdist worker missing pytest-cov acknowledgement"),
    ):
        entries = payload.get(key)
        if not isinstance(entries, list) or not all(
            isinstance(item, str) for item in entries
        ):
            raise ValueError(
                f"coverage guard {key} must be a list of strings, got {entries!r}"
            )
        if entries:
            sample = ", ".join(entries[:5])
            raise ValueError(
                f"shard recorded {len(entries)} {label}(s): {sample}"
            )


def _validate_session_metrics(
    metrics_json: Path,
    *,
    expected_exit_code: int,
    shard_index: int,
    shard_total: int,
) -> tuple[int, str]:
    """Certify the shard's pytest session and verify every node belongs to this shard."""
    if metrics_json.is_symlink():
        raise ValueError(f"metrics file {metrics_json} must not be a symlink")
    if not metrics_json.is_file():
        raise ValueError(f"missing shard session metrics file {metrics_json}")

    try:
        document = json.loads(metrics_json.read_text(encoding="utf-8"))
    except (OSError, ValueError) as exc:
        raise ValueError(f"unreadable shard metrics {metrics_json}: {exc}") from exc

    validate_lane_document, shard_of = _load_stage_helpers()
    reasons = validate_lane_document(document)
    if reasons:
        joined = "; ".join(reasons)
        raise ValueError(
            f"shard session failed pytest_ci_metrics certification: {joined}"
        )

    recorded_exit = document["result"]["exit_code"]
    if recorded_exit != expected_exit_code:
        raise ValueError(
            f"shard metrics exit_code={recorded_exit!r} disagrees with "
            f"pytest_exit_code={expected_exit_code!r}"
        )

    node_count = document["inventory"]["node_count"]
    node_id_sha256 = document["inventory"]["node_id_sha256"]
    if not _is_strict_int(node_count) or node_count <= 0:
        raise ValueError(
            f"shard ran zero tests (inventory.node_count={node_count!r})"
        )
    if not isinstance(node_id_sha256, str) or not _SHA256_RE.fullmatch(node_id_sha256):
        raise ValueError(
            f"invalid inventory.node_id_sha256 in shard metrics: {node_id_sha256!r}"
        )

    wrong_shard = [
        record["node_id"]
        for record in document["tests"]
        if shard_of(record["node_id"], shard_total) != shard_index
    ]
    if wrong_shard:
        sample = ", ".join(wrong_shard[:5])
        raise ValueError(
            f"shard {shard_index}/{shard_total} executed {len(wrong_shard)} node(s) "
            f"belonging to another shard: {sample}"
        )
    return node_count, node_id_sha256


def _fragments_beside(source_db: Path) -> list[Path]:
    """Return the parallel data files left beside ``source_db``, sorted by name.

    The directory is listed with ``os.scandir`` rather than ``Path.glob``,
    which swallows errors and would report an unreadable directory as empty.
    """
    prefix = f"{source_db.name}."
    directory = source_db.parent
    try:
        with os.scandir(directory) as entries:
            names = [
                entry.name
                for entry in entries
                if entry.name.startswith(prefix)
                and (entry.is_symlink() or entry.is_file())
            ]
    except OSError as exc:
        raise ValueError(
            f"could not list {directory} for coverage fragments: {exc}"
        ) from exc
    return [directory / name for name in sorted(names)]


_FOLD_PASSES = 3


def _check_fragment(fragment: Path) -> None:
    """Refuse a fragment that is a symlink or not an intact coverage database.

    Run before ``coverage combine`` touches it: combine deletes what it
    consumes, so a symlink would cost its target, and coverage's merge drops
    rows with dangling references without a warning. An empty database is
    allowed: the resource tracker's fragment has the full schema and no rows.
    """
    if fragment.is_symlink():
        raise ValueError(f"{fragment.name} is a symlink")
    uri = f"{fragment.absolute().as_uri()}?mode=ro"
    try:
        con = sqlite3.connect(uri, uri=True)
    except sqlite3.Error as exc:
        raise ValueError(f"{fragment.name} could not be opened: {exc}") from exc
    try:
        _query_coverage_db(con, fragment)
    except sqlite3.Error as exc:
        raise ValueError(f"{fragment.name} is not a coverage database: {exc}") from exc
    finally:
        con.close()


def _fold_late_fragments(source_db: Path) -> list[str]:
    """Combine data files written after pytest-cov's combine into ``source_db``.

    A Python process that outlives an xdist worker writes its data file when it
    exits, after pytest-cov has combined the session. The multiprocessing
    resource tracker that every ``spawn`` start creates is one: it measures
    nothing, but with ``patch = ["subprocess"]`` it still leaves an empty data
    file. Such files are folded in with ``coverage combine --append`` rather
    than refused, so that their data (if any) is kept. Each fragment is checked
    first (`_check_fragment`); a fragment that fails that check, that combine
    cannot use or warns about, or that combine leaves behind refuses the shard.
    Fragments that appear while folding are folded in a further pass, up to
    `_FOLD_PASSES` passes, and `stage_shard` looks once more just before it
    writes the marker. A fragment written after that last look, by a process
    still running once staging has finished, is outside what this can see.
    """
    folded: list[str] = []
    work_dir = source_db.parent.resolve()
    for _ in range(_FOLD_PASSES):
        fragments = _fragments_beside(source_db)
        if not fragments:
            return folded
        names = [p.name for p in fragments]
        try:
            for fragment in fragments:
                _check_fragment(fragment)
        except ValueError as exc:
            raise ValueError(
                f"uncombined coverage fragments remain beside {source_db} "
                f"({', '.join(names[:10])}) and could not be folded in: {exc}"
            ) from exc
        proc = _run_coverage_cmd(
            work_dir,
            [
                "combine",
                "--append",
                *_rcfile_args(work_dir),
                *(str(p.absolute()) for p in fragments),
            ],
            coverage_file=source_db.absolute(),
        )
        output = "\n".join(
            part.strip() for part in (proc.stdout, proc.stderr) if part and part.strip()
        )
        problem = None
        if proc.returncode != 0:
            problem = f"coverage combine failed (exit {proc.returncode})"
        else:
            problem = next(
                (
                    f"coverage combine emitted warning ({marker_text})"
                    for marker_text in _COMBINE_WARNING_MARKERS
                    if marker_text in output
                ),
                None,
            )
        unconsumed = [p.name for p in fragments if p.exists() or p.is_symlink()]
        if problem is None and unconsumed:
            problem = f"combining left {', '.join(unconsumed[:10])}"
        if problem is not None:
            detail = f"; output: {output}" if output else ""
            raise ValueError(
                f"uncombined coverage fragments remain beside {source_db} "
                f"({', '.join(names[:10])}) and could not be folded in: "
                f"{problem}{detail}"
            )
        folded.extend(names)
    remaining = [p.name for p in _fragments_beside(source_db)]
    if remaining:
        raise ValueError(
            f"uncombined coverage fragments remain beside {source_db}: "
            f"{', '.join(remaining[:10])} kept appearing after "
            f"{_FOLD_PASSES} folding passes"
        )
    return folded


def stage_shard(
    *,
    shard_index: int,
    shard_total: int,
    pytest_exit_code: int,
    metrics_json: Path,
    guard_json: Path,
    source_db: Path,
    out_dir: Path,
) -> dict[str, Any]:
    """Certify a shard session, validate `.coverage`, and stage a non-dot copy."""
    if not _is_strict_int(shard_total) or shard_total < 1:
        raise ValueError(f"shard_total must be >= 1, got {shard_total!r}")
    if not _is_strict_int(shard_index) or not 1 <= shard_index <= shard_total:
        raise ValueError(
            f"shard_index must be in 1..{shard_total}, got {shard_index!r}"
        )
    if (
        not _is_strict_int(pytest_exit_code)
        or pytest_exit_code not in ALLOWED_PYTEST_EXIT_CODES
    ):
        raise ValueError(
            f"refusing to stage incomplete shard {shard_index}/{shard_total}: "
            f"pytest_exit_code={pytest_exit_code!r} "
            f"(allowed: {ALLOWED_PYTEST_EXIT_CODES})"
        )

    _validate_coverage_guard(guard_json)
    node_count, node_id_sha256 = _validate_session_metrics(
        metrics_json,
        expected_exit_code=pytest_exit_code,
        shard_index=shard_index,
        shard_total=shard_total,
    )

    # Check the session's own database first, so that a late fragment cannot
    # stand in for a missing or empty one once folded in.
    validate_coverage_db(source_db)
    folded = _fold_late_fragments(source_db)
    if folded:
        print(
            f"Folded {len(folded)} late coverage fragment(s) into {source_db}: "
            f"{', '.join(folded[:10])}"
        )

    measured_files, measured_arcs = validate_coverage_db(source_db)

    out_dir.mkdir(parents=True, exist_ok=True)
    db_name = shard_db_filename(shard_index)
    marker_name = shard_marker_filename(shard_index)
    staged_db = out_dir / db_name
    staged_marker = out_dir / marker_name

    shutil.copy2(source_db, staged_db)
    digest = sha256_file(staged_db)
    # Last look before the marker certifies the shard. A fragment written
    # after this point is not seen; see `_fold_late_fragments`.
    late = [p.name for p in _fragments_beside(source_db)]
    if late:
        staged_db.unlink()
        raise ValueError(
            f"uncombined coverage fragments appeared beside {source_db} "
            f"while staging: {', '.join(late[:10])}"
        )

    marker: dict[str, Any] = {
        "schema_version": SCHEMA_VERSION,
        "shard_index": shard_index,
        "shard_total": shard_total,
        "completed": True,
        "session_certified": True,
        "pytest_exit_code": pytest_exit_code,
        "node_count": node_count,
        "node_id_sha256": node_id_sha256,
        "db_filename": db_name,
        "db_sha256": digest,
        "measured_files": measured_files,
        "measured_arcs": measured_arcs,
    }
    staged_marker.write_text(
        json.dumps(marker, indent=2, sort_keys=True) + "\n",
        encoding="utf-8",
    )
    return marker


def _validate_marker(
    marker_path: Path,
    *,
    expected_index: int,
    expected_total: int,
) -> dict[str, Any]:
    """Load and strictly validate a single shard completion marker."""
    if marker_path.is_symlink():
        raise ValueError(f"marker {marker_path} must not be a symlink")
    if not marker_path.is_file():
        raise ValueError(f"missing completion marker {marker_path.name}")

    try:
        marker = json.loads(marker_path.read_text(encoding="utf-8"))
    except (OSError, ValueError) as exc:
        raise ValueError(f"unreadable marker {marker_path.name}: {exc}") from exc

    if not isinstance(marker, dict):
        raise ValueError(f"marker {marker_path.name} must be a JSON object")

    _validate_marker_scalars(
        marker, expected_index=expected_index, expected_total=expected_total
    )
    _validate_marker_hashes_and_counts(marker, expected_index=expected_index)
    return marker


def _validate_marker_scalars(
    marker: dict[str, Any], *, expected_index: int, expected_total: int
) -> None:
    """Validate schema, completion, certification, shard bounds, and exit code."""
    if not _is_strict_int(marker.get("schema_version")) or (
        marker["schema_version"] != SCHEMA_VERSION
    ):
        raise ValueError(
            f"unexpected schema_version {marker.get('schema_version')!r} "
            f"(expected {SCHEMA_VERSION})"
        )
    if marker.get("completed") is not True:
        raise ValueError(
            f"shard marker is not completed (completed={marker.get('completed')!r})"
        )
    if marker.get("session_certified") is not True:
        raise ValueError(
            "shard marker is missing session_certified=true "
            f"(got {marker.get('session_certified')!r})"
        )
    if not _is_strict_int(marker.get("shard_index")) or (
        marker["shard_index"] != expected_index
    ):
        raise ValueError(
            f"marker shard_index={marker.get('shard_index')!r} "
            f"does not match expected shard {expected_index}"
        )
    if not _is_strict_int(marker.get("shard_total")) or (
        marker["shard_total"] != expected_total
    ):
        raise ValueError(
            f"marker shard_total={marker.get('shard_total')!r} "
            f"does not match expected total {expected_total}"
        )
    exit_code = marker.get("pytest_exit_code")
    if not _is_strict_int(exit_code) or exit_code not in ALLOWED_PYTEST_EXIT_CODES:
        raise ValueError(
            f"marker pytest_exit_code={exit_code!r} is not a completed pytest exit code"
        )


def _validate_marker_hashes_and_counts(
    marker: dict[str, Any], *, expected_index: int
) -> None:
    """Validate DB filename, SHA-256 digests, and positive counts in a marker."""
    expected_db_name = shard_db_filename(expected_index)
    if marker.get("db_filename") != expected_db_name:
        raise ValueError(
            f"marker db_filename={marker.get('db_filename')!r} "
            f"does not match expected {expected_db_name!r}"
        )

    for hash_field in ("db_sha256", "node_id_sha256"):
        digest = marker.get(hash_field)
        if not isinstance(digest, str) or not _SHA256_RE.fullmatch(digest):
            raise ValueError(f"marker {hash_field} is invalid: {digest!r}")

    for count_field in ("node_count", "measured_files", "measured_arcs"):
        value = marker.get(count_field)
        if not _is_strict_int(value) or value <= 0:
            raise ValueError(
                f"marker {count_field} must be a positive integer, got {value!r}"
            )


def _detect_single_flat_shard(
    shards_dir: Path, expected_shards: int
) -> list[str] | None:
    """Diagnose actions/download-artifact's flat layout when only 1 artefact matched."""
    if expected_shards <= 1:
        return None
    entries = sorted(shards_dir.iterdir(), key=lambda p: p.name)
    if not entries or any(p.is_dir() for p in entries):
        return None
    names = [p.name for p in entries]
    marker_indices = [
        int(m.group(1))
        for name in names
        if (m := _FLAT_MARKER_RE.match(name)) is not None
    ]
    db_indices = [
        int(m.group(1)) for name in names if (m := _FLAT_DB_RE.match(name)) is not None
    ]
    if len(marker_indices) == 1 and marker_indices == db_indices and len(names) == 2:
        arrived = marker_indices[0]
        if 1 <= arrived <= expected_shards:
            missing = [k for k in range(1, expected_shards + 1) if k != arrived]
            missing_list = ", ".join(str(k) for k in missing)
            return [
                f"only 1 of {expected_shards} coverage shards uploaded "
                f"(shard {arrived}/{expected_shards} extracted flat into {shards_dir.name}; "
                f"missing shards: {missing_list})"
            ]
    return None


def _validate_one_shard_dir(
    *,
    shards_dir: Path,
    shard_index: int,
    expected_shards: int,
    require_coverage_reader: bool,
) -> tuple[Path, dict[str, Any]]:
    """Validate one shard directory, marker, digest, and SQLite DB."""
    dir_name = shard_artifact_name(shard_index, expected_shards)
    shard_dir = shards_dir / dir_name
    if shard_dir.is_symlink() or not shard_dir.is_dir():
        raise ValueError(f"missing artefact {dir_name}")

    marker_path = shard_dir / shard_marker_filename(shard_index)
    marker = _validate_marker(
        marker_path,
        expected_index=shard_index,
        expected_total=expected_shards,
    )
    db_path = shard_dir / marker["db_filename"]
    file_count, arc_count = validate_coverage_db(
        db_path, require_coverage_reader=require_coverage_reader
    )
    actual_sha256 = sha256_file(db_path)
    if actual_sha256 != marker["db_sha256"]:
        raise ValueError(
            f"SHA-256 mismatch for {db_path.name} "
            f"(expected {marker['db_sha256']}, got {actual_sha256})"
        )
    if (file_count, arc_count) != (
        marker["measured_files"],
        marker["measured_arcs"],
    ):
        raise ValueError(
            f"DB counts ({file_count} files, {arc_count} arcs) disagree with marker "
            f"({marker['measured_files']} files, {marker['measured_arcs']} arcs)"
        )
    return db_path, marker


def validate_staged_shards(
    *,
    shards_dir: Path,
    expected_shards: int,
    require_coverage_reader: bool = False,
) -> tuple[list[tuple[int, Path, dict[str, Any]]], list[str]]:
    """Verify that all ``expected_shards`` directories, markers, and DBs are valid."""
    if not _is_strict_int(expected_shards) or expected_shards < 1:
        return [], [f"expected_shards must be >= 1, got {expected_shards!r}"]

    if not shards_dir.is_dir():
        missing = ", ".join(str(k) for k in range(1, expected_shards + 1))
        return [], [
            f"shard artefact directory does not exist: {shards_dir} "
            f"(missing shards: {missing})"
        ]

    flat_errors = _detect_single_flat_shard(shards_dir, expected_shards)
    if flat_errors is not None:
        return [], flat_errors

    errors: list[str] = []
    expected_dir_names = {
        shard_artifact_name(k, expected_shards)
        for k in range(1, expected_shards + 1)
    }
    actual_entries = sorted(p.name for p in shards_dir.iterdir())
    unexpected = sorted(set(actual_entries) - expected_dir_names)
    if unexpected:
        errors.append(
            f"unexpected entries in {shards_dir}: {', '.join(unexpected)}"
        )

    validated: list[tuple[int, Path, dict[str, Any]]] = []
    seen_inventories: dict[str, int] = {}
    for k in range(1, expected_shards + 1):
        try:
            db_path, marker = _validate_one_shard_dir(
                shards_dir=shards_dir,
                shard_index=k,
                expected_shards=expected_shards,
                require_coverage_reader=require_coverage_reader,
            )
        except ValueError as exc:
            errors.append(f"shard {k}/{expected_shards}: {exc}")
            continue

        inv_hash = marker["node_id_sha256"]
        if inv_hash in seen_inventories:
            other = seen_inventories[inv_hash]
            errors.append(
                f"shard {k}/{expected_shards}: duplicate inventory fingerprint "
                f"{inv_hash} matches shard {other}/{expected_shards}"
            )
            continue
        seen_inventories[inv_hash] = k
        validated.append((k, db_path, marker))

    return validated, errors


def _write_markdown_error(markdown_path: Path | None, errors: list[str]) -> None:
    """Append a concise failure summary when combining fails closed."""
    if markdown_path is None:
        return
    lines = [
        "## Python coverage",
        "",
        "[X] Refused to publish `python-coverage` because shard validation or combination failed:",
        "",
        *(f"- {err}" for err in errors),
        "",
    ]
    with markdown_path.open("a", encoding="utf-8") as handle:
        handle.write("\n".join(lines))


def _coverage_env(coverage_file: Path) -> dict[str, str]:
    """Return a clean subprocess environment pinned to ``coverage_file``."""
    env = {
        k: v
        for k, v in os.environ.items()
        if not k.startswith(("COV_", "COVERAGE_"))
    }
    env["COVERAGE_FILE"] = str(coverage_file)
    return env


def _run_coverage_cmd(
    work_dir: Path, args: list[str], *, coverage_file: Path
) -> subprocess.CompletedProcess[str]:
    """Run ``python -m coverage <args>`` inside ``work_dir`` with isolated data path."""
    return subprocess.run(
        [sys.executable, "-m", "coverage", *args],
        cwd=work_dir,
        env=_coverage_env(coverage_file),
        capture_output=True,
        text=True,
        encoding="utf-8",
        check=False,
    )


def _fail_combine(markdown_error: Path | None, errors: list[str]) -> int:
    """Emit fail-closed errors to stderr and optional Markdown summary."""
    for err in errors:
        print(f"[X] {err}", file=sys.stderr)
    _write_markdown_error(markdown_error, errors)
    return 1


def _stage_report_copies(
    tmp_json: Path,
    staged_json: Path,
    tmp_xml: Path,
    staged_xml: Path,
    json_dst: Path,
    backup_json: Path,
) -> bool:
    """Copy generated reports to sibling staging files and back up existing JSON."""
    shutil.copy2(tmp_json, staged_json)
    shutil.copy2(tmp_xml, staged_xml)
    if json_dst.is_file():
        shutil.copy2(json_dst, backup_json)
        return True
    return False


def _publish_report_pair(
    tmp_json: Path,
    json_dst: Path,
    tmp_xml: Path,
    xml_dst: Path,
) -> None:
    """Replace ``json_dst`` and ``xml_dst``, rolling back ``json_dst`` on failure."""
    json_dst.parent.mkdir(parents=True, exist_ok=True)
    xml_dst.parent.mkdir(parents=True, exist_ok=True)
    pid = os.getpid()
    staged_json = json_dst.parent / f".{json_dst.name}.tmp.{pid}"
    staged_xml = xml_dst.parent / f".{xml_dst.name}.tmp.{pid}"
    backup_json = json_dst.parent / f".{json_dst.name}.bak.{pid}"
    had_prev_json = False
    json_replaced = False
    try:
        had_prev_json = _stage_report_copies(
            tmp_json, staged_json, tmp_xml, staged_xml, json_dst, backup_json
        )
        os.replace(staged_json, json_dst)
        json_replaced = True
        os.replace(staged_xml, xml_dst)
    except BaseException:
        if json_replaced:
            if had_prev_json and backup_json.is_file():
                os.replace(backup_json, json_dst)
            else:
                json_dst.unlink(missing_ok=True)
        raise
    finally:
        for leftover in (staged_json, staged_xml, backup_json):
            leftover.unlink(missing_ok=True)


def _rcfile_args(work_dir: Path) -> list[str]:
    """Return ``--rcfile`` argument when ``pyproject.toml`` lives in ``work_dir``."""
    pyproject = work_dir / "pyproject.toml"
    return [f"--rcfile={pyproject.resolve()}"] if pyproject.is_file() else []


def _emit_coverage_reports(
    *,
    work_dir: Path,
    temp_dir: Path,
    coverage_file: Path,
    run_report: bool,
    include_patterns: str | None = REPORT_INCLUDE_PATTERNS,
) -> tuple[Path | None, Path | None, str | None, str]:
    """Generate JSON/XML into ``temp_dir`` and capture the optional terminal report.

    The report text is returned, not printed, so that no figures reach the log
    unless the report pair is then published.
    """
    tmp_json = temp_dir / "coverage.json"
    tmp_xml = temp_dir / "coverage.xml"
    rc_args = _rcfile_args(work_dir)
    include_args = [f"--include={include_patterns}"] if include_patterns else []
    commands: list[tuple[str, list[str], bool]] = [
        ("coverage json", ["json", *rc_args, *include_args, "-o", str(tmp_json)], False),
        ("coverage xml", ["xml", *rc_args, *include_args, "-o", str(tmp_xml)], False),
    ]
    if run_report:
        commands.append(("coverage report", ["report", *rc_args, *include_args], True))

    report_text = ""
    for label, cmd, keep_stdout in commands:
        proc = _run_coverage_cmd(work_dir, cmd, coverage_file=coverage_file)
        if proc.returncode != 0:
            detail = (proc.stderr or proc.stdout).strip()
            return None, None, f"{label} failed (exit {proc.returncode}): {detail}", ""
        if keep_stdout:
            report_text = proc.stdout or ""
    return tmp_json, tmp_xml, None, report_text


def _run_and_verify_combine(
    *,
    validated: list[tuple[int, Path, dict[str, Any]]],
    work_dir: Path,
    temp_dir: Path,
    coverage_file: Path,
    require_coverage_reader: bool,
) -> tuple[tuple[int, int] | None, str | None]:
    """Restore shard DBs into ``temp_dir``, run ``coverage combine``, verify all consumed."""
    restored_paths: list[Path] = []
    for shard_index, db_path, _ in validated:
        restored = temp_dir / f".coverage.{shard_index}"
        shutil.copy2(db_path, restored)
        restored_paths.append(restored)

    combine_args = [
        "combine",
        *_rcfile_args(work_dir),
        *(str(p) for p in restored_paths),
    ]
    combine_proc = _run_coverage_cmd(
        work_dir, combine_args, coverage_file=coverage_file
    )
    combined_output = "\n".join(
        part.strip()
        for part in (combine_proc.stdout, combine_proc.stderr)
        if part and part.strip()
    )
    if combine_proc.returncode != 0:
        return (
            None,
            f"coverage combine failed (exit {combine_proc.returncode}): {combined_output}",
        )

    unconsumed = sorted(
        p.name for p in temp_dir.glob(".coverage.*") if p.is_file() or p.is_symlink()
    )
    if unconsumed:
        detail = f" (output: {combined_output})" if combined_output else ""
        return (
            None,
            f"coverage combine left unconsumed shard file(s): "
            f"{', '.join(unconsumed)}{detail}",
        )

    for marker_text in _COMBINE_WARNING_MARKERS:
        if marker_text in combined_output:
            return (
                None,
                f"coverage combine emitted warning ({marker_text}): {combined_output}",
            )

    if combined_output:
        print(combined_output)

    try:
        counts = validate_coverage_db(
            coverage_file,
            require_coverage_reader=require_coverage_reader,
            reject_unmapped_wheel=True,
        )
    except ValueError as exc:
        return None, f"combined .coverage failed validation: {exc}"
    return counts, None


def combine_shards(
    *,
    shards_dir: Path,
    expected_shards: int,
    work_dir: Path,
    json_out: Path,
    xml_out: Path,
    markdown_error: Path | None = None,
    run_report: bool = True,
    require_coverage_reader: bool = True,
) -> int:
    """Validate all shards, combine in a temp dir, and publish the report pair."""
    validated, errors = validate_staged_shards(
        shards_dir=shards_dir,
        expected_shards=expected_shards,
        require_coverage_reader=require_coverage_reader,
    )
    if errors or len(validated) != expected_shards:
        all_errors = errors or [
            f"expected {expected_shards} validated shards, got {len(validated)}"
        ]
        return _fail_combine(markdown_error, all_errors)

    with tempfile.TemporaryDirectory(prefix="suews-cov-combine-") as tmp_root:
        temp_dir = Path(tmp_root)
        coverage_file = temp_dir / ".coverage"

        counts, combine_err = _run_and_verify_combine(
            validated=validated,
            work_dir=work_dir,
            temp_dir=temp_dir,
            coverage_file=coverage_file,
            require_coverage_reader=require_coverage_reader,
        )
        if combine_err is not None or counts is None:
            return _fail_combine(markdown_error, [combine_err or "combine failed"])

        tmp_json, tmp_xml, report_err, report_text = _emit_coverage_reports(
            work_dir=work_dir,
            temp_dir=temp_dir,
            coverage_file=coverage_file,
            run_report=run_report,
        )
        if report_err is not None or tmp_json is None or tmp_xml is None:
            return _fail_combine(markdown_error, [report_err or "report failed"])

        try:
            _publish_report_pair(
                tmp_json, json_out.resolve(), tmp_xml, xml_out.resolve()
            )
        except OSError as exc:
            # _publish_report_pair has already rolled back coverage.json.
            return _fail_combine(
                markdown_error, [f"could not publish the coverage reports: {exc}"]
            )

    if report_text:
        print(report_text, end="")
    combined_files, combined_arcs = counts
    failing_shards = [
        k for k, _, marker in validated if marker["pytest_exit_code"] == 1
    ]
    print(
        f"[OK] Combined {expected_shards} coverage shards "
        f"({combined_files} files, {combined_arcs} arcs) -> {json_out}, {xml_out}"
    )
    if failing_shards:
        joined = ", ".join(str(k) for k in failing_shards)
        print(
            f"Note: shard(s) {joined} finished with pytest exit code 1 "
            "(test failures); combined coverage reflects the completed suite."
        )
    return 0


def _build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(
        description=__doc__,
        formatter_class=argparse.RawDescriptionHelpFormatter,
    )
    sub = parser.add_subparsers(dest="command", required=True)

    stage_p = sub.add_parser(
        "stage",
        help="Certify a shard session, validate .coverage, and stage a non-dot copy.",
    )
    stage_p.add_argument("--shard", type=int, required=True, help="1-based shard index")
    stage_p.add_argument("--total", type=int, required=True, help="Total shard count")
    stage_p.add_argument(
        "--pytest-exit-code",
        type=int,
        required=True,
        help="Exit code returned by pytest (only 0 or 1 is accepted)",
    )
    stage_p.add_argument(
        "--metrics-json",
        type=Path,
        required=True,
        help="Private pytest_ci_metrics JSON document certifying session completeness",
    )
    stage_p.add_argument(
        "--guard-json",
        type=Path,
        required=True,
        help="Private pytest_coverage_guard JSON recording fixture errors and missing worker acknowledgements",
    )
    stage_p.add_argument(
        "--source-db",
        type=Path,
        default=Path(".coverage"),
        help="Path to pytest-cov's combined .coverage database",
    )
    stage_p.add_argument(
        "--out-dir",
        type=Path,
        default=Path("coverage-shard"),
        help="Output directory for the non-dot DB copy and marker JSON",
    )

    combine_p = sub.add_parser(
        "combine",
        help="Fail-closed validate all shards, combine them, and write JSON/XML reports.",
    )
    combine_p.add_argument(
        "--shards-dir",
        type=Path,
        required=True,
        help="Directory holding downloaded python-coverage-shard-K-of-N subdirectories",
    )
    combine_p.add_argument(
        "--expected-shards",
        type=int,
        default=6,
        help="Number of shards required before publishing reports (default: 6)",
    )
    combine_p.add_argument(
        "--work-dir",
        type=Path,
        default=Path("."),
        help="Repository root where pyproject.toml and mapped source trees live",
    )
    combine_p.add_argument(
        "--json-out",
        type=Path,
        default=Path("coverage/coverage.json"),
        help="Output path for coverage.json",
    )
    combine_p.add_argument(
        "--xml-out",
        type=Path,
        default=Path("coverage/coverage.xml"),
        help="Output path for coverage.xml",
    )
    combine_p.add_argument(
        "--markdown-error",
        type=Path,
        default=None,
        help="Optional Markdown file (e.g. $GITHUB_STEP_SUMMARY) to append errors to",
    )
    combine_p.add_argument(
        "--no-report",
        action="store_true",
        help="Skip printing `coverage report` to stdout",
    )
    return parser


def main(argv: list[str] | None = None) -> int:
    """CLI entry point for staging and combining sharded coverage databases."""
    args = _build_parser().parse_args(argv)
    if args.command == "stage":
        try:
            marker = stage_shard(
                shard_index=args.shard,
                shard_total=args.total,
                pytest_exit_code=args.pytest_exit_code,
                metrics_json=args.metrics_json,
                guard_json=args.guard_json,
                source_db=args.source_db,
                out_dir=args.out_dir,
            )
        except ValueError as exc:
            print(f"[X] {exc}", file=sys.stderr)
            return 1
        print(
            f"[OK] Staged coverage shard {marker['shard_index']}/{marker['shard_total']}: "
            f"{marker['db_filename']} ({marker['node_count']} tests, "
            f"{marker['measured_files']} files, {marker['measured_arcs']} arcs, "
            f"pytest exit {marker['pytest_exit_code']})"
        )
        return 0

    return combine_shards(
        shards_dir=args.shards_dir,
        expected_shards=args.expected_shards,
        work_dir=args.work_dir,
        json_out=args.json_out,
        xml_out=args.xml_out,
        markdown_error=args.markdown_error,
        run_report=not args.no_report,
    )


if __name__ == "__main__":
    sys.exit(main())
