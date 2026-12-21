"""Contract and integration tests for sharded Python coverage staging and combining.

`scripts/suews/coverage_shards.py` certifies each shard session via
`scripts.suews.pytest_ci_metrics.validate_lane_document()`, checks shard
membership (`shard_of`), rejects fixture errors and missing worker acknowledgements via
`scripts.suews.pytest_coverage_guard`, stages each shard's `.coverage` SQLite
database under a non-dot filename beside a completion marker, and fails closed
in `python_coverage_combine` (without importing `pytest`) unless all six shards
are complete, certified with distinct inventories, and readable by the pinned
`coverage.py` implementation.
"""

from __future__ import annotations

import contextlib
import io
import json
import os
from pathlib import Path
import shutil
import signal
import sqlite3
import subprocess
import sys
from typing import Any

import pytest

REPO_ROOT = Path(__file__).resolve().parents[2]
if str(REPO_ROOT) not in sys.path:
    sys.path.insert(0, str(REPO_ROOT))

from scripts.suews import (  # ruff: ignore[module-import-not-at-top-of-file]
    coverage_shards as shards,
    coverage_summary as summary,
    pytest_ci_metrics as ci_metrics,
    pytest_coverage_guard as coverage_guard,
    pytest_shard,
)

pytestmark = [pytest.mark.tooling, pytest.mark.contract("C-TOOLING")]

_COV_SKIP_REASON = (
    "Requires coverage (installed on the tooling and python_coverage CI lanes)"
)
_PYTEST_COV_SKIP_REASON = (
    "Requires pytest-cov (installed on the tooling and python_coverage CI lanes)"
)


def _clean_subprocess_env(*, pythonpath: str | None = None) -> dict[str, str]:
    """Return an environment stripped of outer coverage variables."""
    env = {
        k: v
        for k, v in os.environ.items()
        if not k.startswith(("COV_", "COVERAGE_")) and k != "PYTHONPATH"
    }
    if pythonpath is not None:
        env["PYTHONPATH"] = pythonpath
    return env


def _node_id_for_shard(shard_index: int, shard_total: int = 4) -> str:
    """Return a deterministic synthetic node id hashing to ``shard_index``."""
    for i in range(1000):
        candidate = f"test/unit/test_shard_demo.py::test_case_{i}"
        if pytest_shard.shard_of(candidate, shard_total) == shard_index:
            return candidate
    raise AssertionError(f"Could not find node id for shard {shard_index}/{shard_total}")


def _make_guard_json(
    path: Path,
    *,
    fixture_error_nodes: list[str] | None = None,
    missing_cov_workers: list[str] | None = None,
) -> Path:
    """Write a pytest_coverage_guard JSON file."""
    path.parent.mkdir(parents=True, exist_ok=True)
    payload = {
        "schema_version": shards.GUARD_SCHEMA_VERSION,
        "fixture_error_nodes": list(fixture_error_nodes or []),
        "missing_cov_workers": list(missing_cov_workers or []),
    }
    path.write_text(json.dumps(payload), encoding="utf-8")
    return path


def _make_synthetic_coverage_db(
    path: Path,
    *,
    schema_version: int = 7,
    has_arcs: str = "1",
    files: tuple[str, ...] = ("src/supy/_run.py",),
    arcs: tuple[tuple[int | None, int | None, int, int], ...] = (
        (1, 1, -1, 1),
        (1, 1, 1, 2),
    ),
) -> Path:
    """Create a coverage.py-compatible SQLite database with all seven tables."""
    if path.exists():
        path.unlink()
    con = sqlite3.connect(path)
    try:
        con.execute("CREATE TABLE coverage_schema (version integer)")
        con.execute("INSERT INTO coverage_schema (version) VALUES (?)", (schema_version,))
        con.execute("CREATE TABLE meta (key text, value text)")
        con.execute("INSERT INTO meta (key, value) VALUES ('has_arcs', ?)", (has_arcs,))
        con.execute("INSERT INTO meta (key, value) VALUES ('version', '7.17.3')")
        con.execute("CREATE TABLE file (id integer primary key, path text unique)")
        con.execute("CREATE TABLE context (id integer primary key, context text unique)")
        con.execute("INSERT INTO context (id, context) VALUES (1, '')")
        con.execute(
            "CREATE TABLE line_bits (file_id integer, context_id integer, numbits blob, "
            "unique (file_id, context_id))"
        )
        con.execute(
            "CREATE TABLE arc (file_id integer, context_id integer, fromno integer, tono integer, "
            "unique (file_id, context_id, fromno, tono))"
        )
        con.execute(
            "CREATE TABLE tracer (file_id integer primary key, tracer text)"
        )
        for idx, file_path in enumerate(files, start=1):
            con.execute("INSERT INTO file (id, path) VALUES (?, ?)", (idx, file_path))
        for file_id, context_id, fromno, tono in arcs:
            con.execute(
                "INSERT INTO arc (file_id, context_id, fromno, tono) VALUES (?, ?, ?, ?)",
                (file_id, context_id, fromno, tono),
            )
        con.commit()
    finally:
        con.close()
    return path


def _make_certified_metrics(
    path: Path,
    *,
    node_id: str | None = None,
    exit_code: int = 0,
) -> Path:
    """Write a minimal certified pytest_ci_metrics document."""
    chosen_node = node_id or _node_id_for_shard(1, 4)
    seconds = {"setup": 0.01, "call": 0.1, "teardown": 0.01, "total": 0.12}
    measurement = {
        "available": True,
        "method": "linux-procfs-sampling",
        "reason": None,
        "status": "sampled",
        "unit": "bytes",
        "value": 100,
    }
    doc = {
        "schema_version": ci_metrics.SCHEMA_VERSION,
        "generated_at": "2026-12-19T00:00:00Z",
        "environment": {"hardware": None},
        "result": {
            "collection_errors": [],
            "exit_code": exit_code,
            "interrupted": False,
            "outcomes": {
                "failed": int(exit_code == 1),
                "passed": int(exit_code == 0),
                "skipped": 0,
                "xfailed": 0,
                "xpassed": 0,
            },
            "repeated_nodes": [],
            "workers_lost": [],
        },
        "phases": {
            phase: {"duration_seconds": 1.0}
            for phase in ci_metrics.SESSION_PHASES
        },
        "inventory": ci_metrics.inventory_of([chosen_node]),
        "execution": {
            "effective_worker_count": 2,
            "worker_finish_skew_seconds": 0.0,
            "worker_tail_over_median_seconds": 0.0,
            "workers": [],
            "xdist": True,
        },
        "resources": {
            "sample_count": 1,
            "sample_interval_seconds": 0.25,
            "process_tree_cpu_seconds": {**measurement, "unit": "seconds"},
            "process_tree_peak_rss_bytes": measurement,
            "controller_peak_rss_bytes": measurement,
        },
        "tests": [
            {
                "cpu_method": "os.times",
                "cpu_seconds": dict(seconds),
                "marker_reasons": {},
                "markers": [],
                "node_id": chosen_node,
                "outcome": "failed" if exit_code == 1 else "passed",
                "teardown_finished": True,
                "wall_seconds": dict(seconds),
            }
        ],
        "warnings": [],
    }
    doc["certification"] = ci_metrics.certification(doc)
    assert ci_metrics.validate_lane_document(doc) == []
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(json.dumps(doc), encoding="utf-8")
    return path


def _stage_four_synthetic_shards(tmp_path: Path) -> Path:
    shards_dir = tmp_path / "downloaded-shards"
    for k in range(1, 5):
        work = tmp_path / f"shard_work_{k}"
        work.mkdir(parents=True)
        exit_code = 1 if k == 2 else 0
        src_db = _make_synthetic_coverage_db(
            work / ".coverage",
            files=(f"src/supy/mod_{k}.py",),
            arcs=((1, 1, -1, k), (1, 1, k, k + 1)),
        )
        metrics_path = _make_certified_metrics(
            work / f"shard-{k}-metrics.json",
            node_id=_node_id_for_shard(k, 4),
            exit_code=exit_code,
        )
        guard_path = _make_guard_json(work / f"shard-{k}-guard.json")
        out_dir = shards_dir / shards.shard_artifact_name(k, 4)
        shards.stage_shard(
            shard_index=k,
            shard_total=4,
            pytest_exit_code=exit_code,
            metrics_json=metrics_path,
            guard_json=guard_path,
            source_db=src_db,
            out_dir=out_dir,
        )
    return shards_dir


@pytest.mark.smoke
def test_stage_renames_dotfile_and_writes_certified_marker(tmp_path: Path) -> None:
    source_db = _make_synthetic_coverage_db(tmp_path / ".coverage")
    metrics_path = _make_certified_metrics(
        tmp_path / "metrics.json", node_id=_node_id_for_shard(1, 4), exit_code=0
    )
    guard_path = _make_guard_json(tmp_path / "guard.json")
    out_dir = tmp_path / "coverage-shard"

    marker = shards.stage_shard(
        shard_index=1,
        shard_total=4,
        pytest_exit_code=0,
        metrics_json=metrics_path,
        guard_json=guard_path,
        source_db=source_db,
        out_dir=out_dir,
    )

    db_file = out_dir / marker["db_filename"]
    marker_file = out_dir / shards.shard_marker_filename(1)
    assert not marker["db_filename"].startswith(".")
    assert db_file.is_file()
    assert marker_file.is_file()
    assert marker["completed"] is True
    assert marker["session_certified"] is True
    assert marker["pytest_exit_code"] == 0
    assert marker["node_count"] == 1
    assert marker["measured_files"] == 1
    assert marker["measured_arcs"] == 2
    assert marker["db_sha256"] == shards.sha256_file(db_file)


def test_stage_folds_late_fragments_into_the_shard_database(tmp_path: Path) -> None:
    """A data file written after pytest-cov's combine is folded in, not lost.

    The empty fragment stands in for the multiprocessing resource tracker,
    which exits after its xdist worker and so writes its (empty) data file
    after the session has been combined; the second carries real arcs, which
    must reach the staged database.
    """
    coverage = pytest.importorskip("coverage", reason=_COV_SKIP_REASON)
    source_db = tmp_path / ".coverage"
    session = coverage.CoverageData(str(source_db))
    session.add_arcs({"src/supy/_run.py": {(-1, 1), (1, 2)}})
    session.write()
    empty = coverage.CoverageData(str(source_db), suffix=True)
    empty.add_arcs({})
    empty.write()
    late = coverage.CoverageData(str(source_db), suffix=True)
    late.add_arcs({"src/supy/_late.py": {(-1, 3), (3, -1)}})
    late.write()
    assert len(list(tmp_path.glob(".coverage.*"))) == 2

    marker = shards.stage_shard(
        shard_index=1,
        shard_total=4,
        pytest_exit_code=0,
        metrics_json=_make_certified_metrics(
            tmp_path / "metrics.json", node_id=_node_id_for_shard(1, 4), exit_code=0
        ),
        guard_json=_make_guard_json(tmp_path / "guard.json"),
        source_db=source_db,
        out_dir=tmp_path / "out",
    )

    assert not list(tmp_path.glob(".coverage.*"))
    assert marker["measured_files"] == 2
    assert marker["measured_arcs"] == 4
    staged = coverage.CoverageData(str(tmp_path / "out" / marker["db_filename"]))
    staged.read()
    assert {Path(f).name for f in staged.measured_files()} == {"_run.py", "_late.py"}


def _session_db_with_late_fragment_dir(coverage, tmp_path: Path) -> Path:
    """Write a valid branch-coverage session database and return its path."""
    source_db = tmp_path / ".coverage"
    session = coverage.CoverageData(str(source_db))
    session.add_arcs({"src/supy/_run.py": {(-1, 1), (1, 2)}})
    session.write()
    return source_db


def _stage_one(tmp_path: Path, source_db: Path) -> dict[str, Any]:
    """Stage ``source_db`` as shard 1 of 4 with certified metrics and a clean guard."""
    return shards.stage_shard(
        shard_index=1,
        shard_total=4,
        pytest_exit_code=0,
        metrics_json=_make_certified_metrics(
            tmp_path / "metrics.json", node_id=_node_id_for_shard(1, 4), exit_code=0
        ),
        guard_json=_make_guard_json(tmp_path / "guard.json"),
        source_db=source_db,
        out_dir=tmp_path / "out",
    )


@pytest.mark.parametrize(
    ("kind", "reason"),
    [
        ("statement-data", "does not record branch coverage"),
        ("garbage", "is not a coverage database"),
        ("dangling-arc", "failed SQLite foreign_key_check"),
        ("symlink", "is a symlink"),
    ],
)
def test_stage_refuses_a_late_fragment_before_combining_it(
    tmp_path: Path, kind: str, reason: str
) -> None:
    """A fragment that is not an intact branch database refuses the shard untouched.

    The check runs before `coverage combine`, which deletes what it consumes
    and drops rows with dangling references without a warning.
    """
    coverage = pytest.importorskip("coverage", reason=_COV_SKIP_REASON)
    source_db = _session_db_with_late_fragment_dir(coverage, tmp_path)
    fragment = tmp_path / ".coverage.runner.pid1.Xabcdefx"
    if kind == "statement-data":
        late = coverage.CoverageData(str(source_db), suffix=True)
        late.add_lines({"src/supy/_late.py": {1, 2}})
        late.write()
        (fragment,) = tmp_path.glob(".coverage.*")
    elif kind == "garbage":
        fragment.write_bytes(b"fragment")
    elif kind == "dangling-arc":
        late = coverage.CoverageData(str(fragment))
        late.add_arcs({"src/supy/_late.py": {(-1, 3)}})
        late.write()
        con = sqlite3.connect(fragment)
        con.execute("UPDATE arc SET file_id = 99")
        con.commit()
        con.close()
    else:
        target = tmp_path / "elsewhere"
        late = coverage.CoverageData(str(target))
        late.add_arcs({"src/supy/_late.py": {(-1, 3)}})
        late.write()
        try:
            fragment.symlink_to(target)
        except OSError as exc:
            pytest.skip(f"cannot create a symlink here: {exc}")
    before = fragment.read_bytes()

    with pytest.raises(ValueError, match=f"uncombined coverage fragments.*{reason}"):
        _stage_one(tmp_path, source_db)
    assert fragment.read_bytes() == before
    assert not (tmp_path / "out").exists()


@pytest.mark.parametrize(
    ("fault", "reason"),
    [
        ("exit", r"coverage combine failed \(exit 1\)"),
        ("warning", r"emitted warning \(CoverageWarning\)"),
        ("left", "combining left"),
    ],
)
def test_stage_refuses_when_combine_misbehaves(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch, fault: str, reason: str
) -> None:
    """A failed, warning, or incomplete combine refuses the shard."""
    coverage = pytest.importorskip("coverage", reason=_COV_SKIP_REASON)
    source_db = _session_db_with_late_fragment_dir(coverage, tmp_path)
    late = coverage.CoverageData(str(source_db), suffix=True)
    late.add_arcs({"src/supy/_late.py": {(-1, 3)}})
    late.write()

    def fake_run(work_dir, args, *, coverage_file):
        del work_dir, coverage_file
        if fault == "exit":
            return subprocess.CompletedProcess(args, 1, "", "No usable data files")
        if fault == "warning":
            return subprocess.CompletedProcess(args, 0, "", "CoverageWarning: odd")
        return subprocess.CompletedProcess(args, 0, "Combined 1 file", "")

    monkeypatch.setattr(shards, "_run_coverage_cmd", fake_run)
    with pytest.raises(ValueError, match=f"uncombined coverage fragments.*{reason}"):
        _stage_one(tmp_path, source_db)
    assert not (tmp_path / "out").exists()


@pytest.mark.parametrize("base", ["missing", "empty"])
def test_stage_checks_the_session_database_before_folding(
    tmp_path: Path, base: str
) -> None:
    """A late fragment cannot stand in for a missing or empty session database."""
    coverage = pytest.importorskip("coverage", reason=_COV_SKIP_REASON)
    source_db = tmp_path / ".coverage"
    if base == "empty":
        empty = coverage.CoverageData(str(source_db))
        empty.add_arcs({})
        empty.write()
    late = coverage.CoverageData(str(source_db), suffix=True)
    late.add_arcs({"src/supy/_late.py": {(-1, 3), (3, -1)}})
    late.write()

    with pytest.raises(ValueError, match=r"does not exist|no measured files"):
        _stage_one(tmp_path, source_db)
    assert len(list(tmp_path.glob(".coverage.*"))) == 1
    assert not (tmp_path / "out").exists()


def test_stage_maps_installed_paths_in_late_fragments(tmp_path: Path) -> None:
    """Folding uses the repository's `[tool.coverage.paths]`, as pytest-cov did."""
    coverage = pytest.importorskip("coverage", reason=_COV_SKIP_REASON)
    (tmp_path / "pyproject.toml").write_text(
        "[tool.coverage.run]\nbranch = true\nparallel = true\n"
        "[tool.coverage.paths]\n"
        'supy = ["src/supy/", "*/site-packages/supy/"]\n',
        encoding="utf-8",
    )
    # coverage.py remaps a path only to a file that exists.
    (tmp_path / "src/supy").mkdir(parents=True)
    (tmp_path / "src/supy/_late.py").write_text("x = 1\n", encoding="utf-8")
    source_db = _session_db_with_late_fragment_dir(coverage, tmp_path)
    late = coverage.CoverageData(str(source_db), suffix=True)
    late.add_arcs({"/opt/py/lib/site-packages/supy/_late.py": {(-1, 3), (3, -1)}})
    late.write()

    marker = _stage_one(tmp_path, source_db)

    staged = coverage.CoverageData(str(tmp_path / "out" / marker["db_filename"]))
    staged.read()
    late_paths = [f for f in staged.measured_files() if f.endswith("_late.py")]
    assert len(late_paths) == 1
    assert "site-packages" not in late_paths[0]
    assert Path(late_paths[0]).as_posix().endswith("src/supy/_late.py")


def test_stage_folds_fragments_that_appear_while_folding(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """A fragment written during a fold is folded in a further pass; an endless stream refuses."""
    coverage = pytest.importorskip("coverage", reason=_COV_SKIP_REASON)
    source_db = _session_db_with_late_fragment_dir(coverage, tmp_path)
    late = coverage.CoverageData(str(source_db), suffix=True)
    late.add_arcs({"src/supy/_late.py": {(-1, 3)}})
    late.write()
    real_run = shards._run_coverage_cmd
    calls = {"n": 0, "limit": 1}

    def run_and_spawn(work_dir, args, *, coverage_file):
        result = real_run(work_dir, args, coverage_file=coverage_file)
        calls["n"] += 1
        if calls["n"] <= calls["limit"]:
            extra = coverage.CoverageData(str(source_db), suffix=True)
            extra.add_arcs({f"src/supy/_extra{calls['n']}.py": {(-1, 4)}})
            extra.write()
        return result

    monkeypatch.setattr(shards, "_run_coverage_cmd", run_and_spawn)
    marker = _stage_one(tmp_path, source_db)
    assert calls["n"] == 2
    assert marker["measured_files"] == 3

    (tmp_path / "again").mkdir()
    source_db = _session_db_with_late_fragment_dir(coverage, tmp_path / "again")
    late = coverage.CoverageData(str(source_db), suffix=True)
    late.add_arcs({"src/supy/_late.py": {(-1, 3)}})
    late.write()
    calls.update(n=0, limit=99)
    with pytest.raises(ValueError, match="kept appearing"):
        _stage_one(tmp_path / "again", source_db)


def test_stage_refuses_a_fragment_that_appears_while_copying(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """A fragment written after folding but before the marker refuses the shard."""
    coverage = pytest.importorskip("coverage", reason=_COV_SKIP_REASON)
    source_db = _session_db_with_late_fragment_dir(coverage, tmp_path)
    real_copy = shutil.copy2

    def copy_then_spawn(src, dst, *args, **kwargs):
        result = real_copy(src, dst, *args, **kwargs)
        extra = coverage.CoverageData(str(source_db), suffix=True)
        extra.add_arcs({"src/supy/_extra.py": {(-1, 4)}})
        extra.write()
        return result

    monkeypatch.setattr(shards.shutil, "copy2", copy_then_spawn)
    with pytest.raises(ValueError, match=r"appeared beside .* while staging"):
        _stage_one(tmp_path, source_db)
    assert not list((tmp_path / "out").glob("*"))
    monkeypatch.undo()

    # The last look comes after hashing, just before the marker.
    for leftover in tmp_path.glob(".coverage.*"):
        leftover.unlink()
    real_hash = shards.sha256_file

    def hash_then_spawn(path):
        digest = real_hash(path)
        extra = coverage.CoverageData(str(source_db), suffix=True)
        extra.add_arcs({"src/supy/_extra.py": {(-1, 5)}})
        extra.write()
        return digest

    monkeypatch.setattr(shards, "sha256_file", hash_then_spawn)
    with pytest.raises(ValueError, match=r"appeared beside .* while staging"):
        _stage_one(tmp_path, source_db)
    assert not list((tmp_path / "out").glob("*"))


def test_stage_refuses_when_the_directory_cannot_be_listed(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """An unreadable directory is a refusal, not an empty listing."""
    coverage = pytest.importorskip("coverage", reason=_COV_SKIP_REASON)
    source_db = _session_db_with_late_fragment_dir(coverage, tmp_path)

    def denied(path):
        raise PermissionError(13, "Permission denied", str(path))

    monkeypatch.setattr(shards.os, "scandir", denied)
    with pytest.raises(ValueError, match=r"could not list .*Permission denied"):
        _stage_one(tmp_path, source_db)
    monkeypatch.undo()
    assert not (tmp_path / "out").exists()


def test_stage_rejects_bad_exit_codes_membership_leftovers_and_db_corruption(
    tmp_path: Path,
) -> None:
    source_db = _make_synthetic_coverage_db(tmp_path / ".coverage")
    metrics_path = _make_certified_metrics(
        tmp_path / "metrics.json", node_id=_node_id_for_shard(1, 4), exit_code=0
    )
    guard_path = _make_guard_json(tmp_path / "guard.json")
    out_dir = tmp_path / "out"

    for bad_rc in (2, 3, 4, 5, 130, 143):
        with pytest.raises(ValueError, match="incomplete shard"):
            shards.stage_shard(
                shard_index=1,
                shard_total=4,
                pytest_exit_code=bad_rc,
                metrics_json=metrics_path,
                guard_json=guard_path,
                source_db=source_db,
                out_dir=out_dir,
            )

    # Wrong shard membership: node hashes to shard 2, not shard 1.
    wrong_shard_metrics = _make_certified_metrics(
        tmp_path / "wrong_shard_metrics.json",
        node_id=_node_id_for_shard(2, 4),
        exit_code=0,
    )
    with pytest.raises(ValueError, match="belonging to another shard"):
        shards.stage_shard(
            shard_index=1,
            shard_total=4,
            pytest_exit_code=0,
            metrics_json=wrong_shard_metrics,
            guard_json=guard_path,
            source_db=source_db,
            out_dir=out_dir,
        )

    leftover = tmp_path / ".coverage.runner.123.456"
    leftover.write_bytes(b"fragment")
    with pytest.raises(ValueError, match="uncombined coverage fragments"):
        shards.stage_shard(
            shard_index=1,
            shard_total=4,
            pytest_exit_code=0,
            metrics_json=metrics_path,
            guard_json=guard_path,
            source_db=source_db,
            out_dir=out_dir,
        )
    leftover.unlink()

    no_branch = _make_synthetic_coverage_db(tmp_path / "no_branch.db", has_arcs="0")
    with pytest.raises(ValueError, match="branch coverage"):
        shards.stage_shard(
            shard_index=1,
            shard_total=4,
            pytest_exit_code=0,
            metrics_json=metrics_path,
            guard_json=guard_path,
            source_db=no_branch,
            out_dir=out_dir,
        )

    bad_schema = _make_synthetic_coverage_db(
        tmp_path / "bad_schema.db", schema_version=999
    )
    with pytest.raises(ValueError, match="incompatible coverage_schema"):
        shards.stage_shard(
            shard_index=1,
            shard_total=4,
            pytest_exit_code=0,
            metrics_json=metrics_path,
            guard_json=guard_path,
            source_db=bad_schema,
            out_dir=out_dir,
        )

    # Malformed (NULL or non-integral) coverage_schema version raises ValueError cleanly.
    for raw_ver in (None, "not-an-int"):
        malformed = _make_synthetic_coverage_db(tmp_path / f"malformed_{raw_ver}.db")
        con = sqlite3.connect(malformed)
        try:
            con.execute("UPDATE coverage_schema SET version = ?", (raw_ver,))
            con.commit()
        finally:
            con.close()
        with pytest.raises(ValueError, match="malformed coverage_schema"):
            shards.stage_shard(
                shard_index=1,
                shard_total=4,
                pytest_exit_code=0,
                metrics_json=metrics_path,
                guard_json=guard_path,
                source_db=malformed,
                out_dir=out_dir,
            )

    # Guard defects (fixture setup/teardown error or missing worker cov ack) fail closed.
    for label, kwargs in (
        ("fixture setup/teardown error", {"fixture_error_nodes": ["t.py::test_a"]}),
        ("missing pytest-cov acknowledgement", {"missing_cov_workers": ["gw0"]}),
    ):
        defect_guard = _make_guard_json(tmp_path / f"guard_{label[:6]}.json", **kwargs)
        with pytest.raises(ValueError, match=label):
            shards.stage_shard(
                shard_index=1,
                shard_total=4,
                pytest_exit_code=0,
                metrics_json=metrics_path,
                guard_json=defect_guard,
                source_db=source_db,
                out_dir=out_dir,
            )

    orphan_db = _make_synthetic_coverage_db(
        tmp_path / "orphan.db",
        files=("src/supy/_run.py",),
        arcs=((1, 1, -1, 1), (99, 1, 1, 2)),
    )
    with pytest.raises(ValueError, match="missing or null file_id"):
        shards.stage_shard(
            shard_index=1,
            shard_total=4,
            pytest_exit_code=0,
            metrics_json=metrics_path,
            guard_json=guard_path,
            source_db=orphan_db,
            out_dir=out_dir,
        )

    null_context_db = _make_synthetic_coverage_db(
        tmp_path / "null_ctx.db",
        files=("src/supy/_run.py",),
        arcs=((1, 1, -1, 1), (1, None, 1, 2)),
    )
    with pytest.raises(ValueError, match="missing or null context_id"):
        shards.stage_shard(
            shard_index=1,
            shard_total=4,
            pytest_exit_code=0,
            metrics_json=metrics_path,
            guard_json=guard_path,
            source_db=null_context_db,
            out_dir=out_dir,
        )


def test_validate_staged_shards_fails_closed_on_missing_flat_duplicate_or_tampered(
    tmp_path: Path,
) -> None:
    # Missing shard 3
    shards_dir = _stage_four_synthetic_shards(tmp_path / "missing_case")
    shutil.rmtree(shards_dir / shards.shard_artifact_name(3, 4))
    _, errors = shards.validate_staged_shards(shards_dir=shards_dir, expected_shards=4)
    assert any("shard 3/4: missing artefact" in e for e in errors)

    # Single downloaded shard extracted flat by actions/download-artifact@v8
    flat_dir = tmp_path / "single_flat"
    flat_dir.mkdir()
    src_shard2 = shards_dir / shards.shard_artifact_name(2, 4)
    for item in src_shard2.iterdir():
        shutil.copy2(item, flat_dir / item.name)
    _, flat_errors = shards.validate_staged_shards(
        shards_dir=flat_dir, expected_shards=4
    )
    assert len(flat_errors) == 1
    assert "only 1 of 4 coverage shards uploaded" in flat_errors[0]
    assert "shard 2/4" in flat_errors[0]
    assert "missing shards: 1, 3, 4" in flat_errors[0]

    # Duplicate inventory fingerprint across two shards
    shards_dir = _stage_four_synthetic_shards(tmp_path / "dup_inventory")
    m1_data = json.loads(
        (
            shards_dir
            / shards.shard_artifact_name(1, 4)
            / shards.shard_marker_filename(1)
        ).read_text(encoding="utf-8")
    )
    m2_path = (
        shards_dir / shards.shard_artifact_name(2, 4) / shards.shard_marker_filename(2)
    )
    m2_data = json.loads(m2_path.read_text(encoding="utf-8"))
    m2_data["node_id_sha256"] = m1_data["node_id_sha256"]
    m2_path.write_text(json.dumps(m2_data), encoding="utf-8")
    _, errors = shards.validate_staged_shards(shards_dir=shards_dir, expected_shards=4)
    assert any("duplicate inventory fingerprint" in e for e in errors)

    # The same fingerprint with a trailing newline must not pass as "distinct".
    shards_dir = _stage_four_synthetic_shards(tmp_path / "dup_inventory_newline")
    m2_path = (
        shards_dir / shards.shard_artifact_name(2, 4) / shards.shard_marker_filename(2)
    )
    m2_data = json.loads(m2_path.read_text(encoding="utf-8"))
    m2_data["node_id_sha256"] = m1_data["node_id_sha256"] + "\n"
    m2_path.write_text(json.dumps(m2_data), encoding="utf-8")
    _, errors = shards.validate_staged_shards(shards_dir=shards_dir, expected_shards=4)
    assert any("node_id_sha256 is invalid" in e for e in errors), errors

    # Unexpected extra directory
    shards_dir = _stage_four_synthetic_shards(tmp_path / "extra_case")
    (shards_dir / "python-coverage-shard-5-of-4").mkdir()
    _, errors = shards.validate_staged_shards(shards_dir=shards_dir, expected_shards=4)
    assert any("unexpected entries" in e for e in errors)

    # Tampered marker (session_certified=false)
    shards_dir = _stage_four_synthetic_shards(tmp_path / "uncertified_marker")
    marker_path = (
        shards_dir / shards.shard_artifact_name(4, 4) / shards.shard_marker_filename(4)
    )
    data = json.loads(marker_path.read_text(encoding="utf-8"))
    data["session_certified"] = False
    marker_path.write_text(json.dumps(data), encoding="utf-8")
    _, errors = shards.validate_staged_shards(shards_dir=shards_dir, expected_shards=4)
    assert any("session_certified" in e for e in errors)

    # Corrupted DB bytes
    shards_dir = _stage_four_synthetic_shards(tmp_path / "corrupt_db")
    db_path = (
        shards_dir / shards.shard_artifact_name(2, 4) / shards.shard_db_filename(2)
    )
    db_path.write_bytes(b"not a sqlite database")
    _, errors = shards.validate_staged_shards(shards_dir=shards_dir, expected_shards=4)
    assert any("shard 2/4" in e for e in errors)

    # Swapped DB -> SHA-256 mismatch
    shards_dir = _stage_four_synthetic_shards(tmp_path / "sha_mismatch")
    db1 = shards_dir / shards.shard_artifact_name(1, 4) / shards.shard_db_filename(1)
    db2 = shards_dir / shards.shard_artifact_name(2, 4) / shards.shard_db_filename(2)
    shutil.copy2(db1, db2)
    _, errors = shards.validate_staged_shards(shards_dir=shards_dir, expected_shards=4)
    assert any("SHA-256 mismatch" in e for e in errors)


def test_combine_preserves_existing_workdir_files_and_rolls_back_report_pair(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """Failed validation leaves work_dir intact; failed second replace rolls back JSON."""
    shards_dir = _stage_four_synthetic_shards(tmp_path / "incomplete")
    shutil.rmtree(shards_dir / shards.shard_artifact_name(4, 4))

    work_dir = tmp_path / "local_repo"
    work_dir.mkdir()
    local_cov = work_dir / ".coverage"
    local_frag = work_dir / ".coverage.local.1"
    local_cov.write_bytes(b"keep-local-cov")
    local_frag.write_bytes(b"keep-local-frag")

    json_out = tmp_path / "coverage/coverage.json"
    xml_out = tmp_path / "coverage/coverage.xml"
    json_out.parent.mkdir(parents=True)
    json_out.write_text('{"previous": true}\n', encoding="utf-8")
    xml_out.write_text("<previous/>\n", encoding="utf-8")
    summary_md = tmp_path / "summary.md"

    rc = shards.combine_shards(
        shards_dir=shards_dir,
        expected_shards=4,
        work_dir=work_dir,
        json_out=json_out,
        xml_out=xml_out,
        markdown_error=summary_md,
        run_report=False,
        require_coverage_reader=False,
    )

    assert rc == 1
    assert local_cov.read_bytes() == b"keep-local-cov"
    assert local_frag.read_bytes() == b"keep-local-frag"
    assert json_out.read_text(encoding="utf-8") == '{"previous": true}\n'
    assert xml_out.read_text(encoding="utf-8") == "<previous/>\n"
    md = summary_md.read_text(encoding="utf-8")
    assert "Refused to publish `python-coverage`" in md
    assert "shard 4/4" in md

    # Rollback test when the second os.replace (XML) fails after JSON was replaced.
    tmp_json = tmp_path / "new.json"
    tmp_xml = tmp_path / "new.xml"
    tmp_json.write_text('{"new": true}\n', encoding="utf-8")
    tmp_xml.write_text("<new/>\n", encoding="utf-8")
    real_replace = os.replace
    calls = 0

    def _fail_second_replace(src: Path, dst: Path) -> None:
        nonlocal calls
        calls += 1
        if calls == 2:
            raise OSError("simulated disk error on xml replace")
        real_replace(src, dst)

    monkeypatch.setattr(shards.os, "replace", _fail_second_replace)
    with pytest.raises(OSError, match="simulated disk error"):
        shards._publish_report_pair(tmp_json, json_out, tmp_xml, xml_out)
    assert json_out.read_text(encoding="utf-8") == '{"previous": true}\n'
    assert xml_out.read_text(encoding="utf-8") == "<previous/>\n"


def test_combine_reports_publish_failure_as_refusal(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch, capsys: pytest.CaptureFixture[str]
) -> None:
    """An OSError while publishing the report pair refuses, printing no figures."""
    tmp_json = tmp_path / "gen" / "coverage.json"
    tmp_xml = tmp_path / "gen" / "coverage.xml"
    tmp_json.parent.mkdir()
    tmp_json.write_text('{"new": true}\n', encoding="utf-8")
    tmp_xml.write_text("<new/>\n", encoding="utf-8")
    marker = {"pytest_exit_code": 0}
    validated = [(k, tmp_path / f"s{k}", marker) for k in range(1, 3)]
    monkeypatch.setattr(
        shards, "validate_staged_shards", lambda **_: (validated, [])
    )
    monkeypatch.setattr(shards, "_run_and_verify_combine", lambda **_: ((1, 1), None))
    monkeypatch.setattr(
        shards,
        "_emit_coverage_reports",
        lambda **_: (tmp_json, tmp_xml, None, "TOTAL   100   0   100%\n"),
    )

    def _refuse_publish(*_args: object) -> None:
        raise OSError("simulated full disk")

    monkeypatch.setattr(shards, "_publish_report_pair", _refuse_publish)
    json_out = tmp_path / "coverage" / "coverage.json"
    xml_out = tmp_path / "coverage" / "coverage.xml"
    summary_md = tmp_path / "summary.md"

    rc = shards.combine_shards(
        shards_dir=tmp_path / "unused",
        expected_shards=2,
        work_dir=tmp_path,
        json_out=json_out,
        xml_out=xml_out,
        markdown_error=summary_md,
        run_report=False,
        require_coverage_reader=False,
    )

    assert rc == 1
    assert not json_out.exists()
    assert not xml_out.exists()
    md = summary_md.read_text(encoding="utf-8")
    assert "Refused to publish `python-coverage`" in md
    assert "could not publish the coverage reports: simulated full disk" in md
    assert "TOTAL" not in capsys.readouterr().out


@pytest.mark.parametrize(
    ("leave_fragment", "warning", "refusal"),
    [
        (True, "", "left unconsumed shard file"),
        (False, "CoverageWarning: Couldn't use data file '.coverage.4'\n", "emitted warning"),
    ],
    ids=["leftover-fragment", "warning-only"],
)
def test_combine_rejects_unconsumed_shard_file_left_by_coverage_combine(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    leave_fragment: bool,
    warning: str,
    refusal: str,
) -> None:
    """If coverage combine exits 0 but skips an input or warns, combine_shards still fails closed.

    Each safeguard is exercised on its own, so removing either one fails a case.
    """
    shards_dir = _stage_four_synthetic_shards(tmp_path / "unconsumed")
    work_dir = tmp_path / "work"
    work_dir.mkdir()
    json_out = tmp_path / "out/coverage.json"
    xml_out = tmp_path / "out/coverage.xml"

    def _fake_combine(
        cmd: list[str], **kwargs: object
    ) -> subprocess.CompletedProcess[str]:
        env = kwargs["env"]
        assert isinstance(env, dict)
        cov_file = Path(env["COVERAGE_FILE"])
        temp_dir = cov_file.parent
        consumed = (1, 2, 3) if leave_fragment else (1, 2, 3, 4)
        for k in consumed:
            (temp_dir / f".coverage.{k}").unlink()
        _make_synthetic_coverage_db(cov_file)
        return subprocess.CompletedProcess(
            cmd,
            0,
            stdout=f"Combined {len(consumed)} files\n",
            stderr=warning,
        )

    monkeypatch.setattr(shards.subprocess, "run", _fake_combine)
    rc = shards.combine_shards(
        shards_dir=shards_dir,
        expected_shards=4,
        work_dir=work_dir,
        json_out=json_out,
        xml_out=xml_out,
        require_coverage_reader=False,
    )
    assert rc == 1
    assert refusal in capsys.readouterr().err
    assert not json_out.exists()
    assert not xml_out.exists()


def _run_xdist_guard_case(
    tmp_path: Path,
    case_name: str,
    test_source: str,
    *,
    refusal: str | None = None,
    extra_modules: dict[str, str] | None = None,
) -> tuple[int, int]:
    """Run one xdist + pytest-cov + guard case and return ``(pytest_rc, stage_rc)``.

    With ``refusal``, also require that staging refused and that its error
    names that reason, so a refusal for some unrelated cause cannot pass.
    """
    case_dir = tmp_path / case_name
    (case_dir / "src/demo_pkg").mkdir(parents=True)
    (case_dir / "tests").mkdir(parents=True)
    (case_dir / "pyproject.toml").write_text(
        "[tool.coverage.run]\n"
        "branch = true\n"
        "parallel = true\n"
        'source = ["src/demo_pkg"]\n',
        encoding="utf-8",
    )
    (case_dir / "src/demo_pkg/__init__.py").write_text("", encoding="utf-8")
    (case_dir / "src/demo_pkg/mod.py").write_text(
        "def f(x: int) -> int:\n    return x + 1 if x > 0 else -x\n",
        encoding="utf-8",
    )
    for name, source in (extra_modules or {}).items():
        (case_dir / f"src/demo_pkg/{name}.py").write_text(source, encoding="utf-8")
    (case_dir / "tests/test_sample.py").write_text(test_source, encoding="utf-8")

    metrics_path = case_dir / "metrics.json"
    guard_path = case_dir / "guard.json"
    env = _clean_subprocess_env(pythonpath=f"{REPO_ROOT}{os.pathsep}{case_dir / 'src'}")
    env["SUEWS_CI_METRICS"] = str(metrics_path)
    env["SUEWS_COVERAGE_GUARD_JSON"] = str(guard_path)
    env["GITHUB_STEP_SUMMARY"] = ""

    proc = subprocess.run(
        [
            sys.executable,
            "-m",
            "pytest",
            "tests/test_sample.py",
            "-p",
            "scripts.suews.pytest_ci_metrics",
            "-p",
            "scripts.suews.pytest_coverage_guard",
            "-n",
            "2",
            "-q",
            "--tb=short",
            "-p",
            "no:cacheprovider",
            "--cov",
            "--cov-report=",
        ],
        cwd=case_dir,
        env=env,
        capture_output=True,
        text=True,
        encoding="utf-8",
        check=False,
    )
    stage_err = io.StringIO()
    with contextlib.redirect_stderr(stage_err):
        stage_rc = shards.main([
            "stage",
            "--shard",
            "1",
            "--total",
            "1",
            "--pytest-exit-code",
            str(proc.returncode),
            "--metrics-json",
            str(metrics_path),
            "--guard-json",
            str(guard_path),
            "--source-db",
            str(case_dir / ".coverage"),
            "--out-dir",
            str(case_dir / "staged"),
        ])
    if refusal is not None:
        assert stage_rc == 1, f"{case_name}: staging accepted the shard"
        assert refusal in stage_err.getvalue(), (
            f"{case_name}: staging refused for another reason: {stage_err.getvalue()!r}"
        )
    return proc.returncode, stage_rc


@pytest.mark.core
@pytest.mark.medium
def test_xdist_certification_rejects_crashes_collection_errors_and_timeouts(
    tmp_path: Path,
) -> None:
    """Assertion failure certifies; crash, collection, thread-timeout, and fixture errors fail closed."""
    pytest.importorskip("coverage", reason=_COV_SKIP_REASON)
    pytest.importorskip("pytest_cov", reason=_PYTEST_COV_SKIP_REASON)
    pytest.importorskip("xdist", reason="Requires pytest-xdist for worker-crash test")
    pytest.importorskip(
        "pytest_timeout", reason="Requires pytest-timeout for timeout guard test"
    )

    # 1. Ordinary assertion failure -> exits 1, certifies and stages.
    pytest_rc, stage_rc = _run_xdist_guard_case(
        tmp_path,
        "assertion_failure",
        "from demo_pkg.mod import f\n"
        "def test_ok():\n    assert f(1) == 2\n"
        "def test_fail():\n    assert f(-1) == 999\n",
    )
    assert pytest_rc == 1
    assert stage_rc == 0

    # 2. xdist collection error -> exits 1/2, staging fails closed.
    pytest_rc, stage_rc = _run_xdist_guard_case(
        tmp_path,
        "collection_error",
        "from demo_pkg.mod import f\n"
        "assert f(1) == 2\n"
        "raise RuntimeError('broken module import')\n",
        refusal="collection errors",
    )
    assert pytest_rc in {1, 2}
    assert stage_rc == 1

    # 3. xdist worker crash (os._exit) -> exits 1, staging fails closed.
    pytest_rc, stage_rc = _run_xdist_guard_case(
        tmp_path,
        "worker_crash",
        "import os\n"
        "from demo_pkg.mod import f\n"
        "def test_ok():\n    assert f(1) == 2\n"
        "def test_crash():\n    f(-1)\n    os._exit(1)\n",
        refusal="workers lost",
    )
    assert pytest_rc == 1
    assert stage_rc == 1

    # 4. Thread-based pytest-timeout (method="thread") -> kills xdist worker, fails closed.
    pytest_rc, stage_rc = _run_xdist_guard_case(
        tmp_path,
        "thread_timeout",
        "import time, pytest\n"
        "from demo_pkg.mod import f\n"
        "def test_ok():\n    assert f(1) == 2\n"
        "@pytest.mark.timeout(1, method='thread')\n"
        "def test_thr_timeout():\n    f(-1)\n    time.sleep(5)\n",
        refusal="workers lost",
    )
    assert pytest_rc == 1
    assert stage_rc == 1

    # 5. Fixture setup error (plain and under xfail(strict=True)) -> guard rejects both.
    pytest_rc, stage_rc = _run_xdist_guard_case(
        tmp_path,
        "fixture_setup_error",
        "import pytest\n"
        "from demo_pkg.mod import f\n"
        "@pytest.fixture\n"
        "def broken():\n    raise RuntimeError('fixture broke')\n"
        "def test_ok():\n    assert f(1) == 2\n"
        "def test_with_broken_fixture(broken):\n    assert f(-1) == 1\n",
        refusal="fixture setup/teardown error",
    )
    assert pytest_rc == 1
    assert stage_rc == 1

    pytest_rc, stage_rc = _run_xdist_guard_case(
        tmp_path,
        "xfail_fixture_setup_error",
        "import pytest\n"
        "from demo_pkg.mod import f\n"
        "@pytest.fixture\n"
        "def broken():\n    raise RuntimeError('xfail setup broke')\n"
        "def test_ok():\n    assert f(1) == 2\n"
        "@pytest.mark.xfail(strict=True, reason='expected failure')\n"
        "def test_xfail_broken_setup(broken):\n    assert f(-1) == 1\n",
        refusal="fixture setup/teardown error",
    )
    assert pytest_rc == 0
    assert stage_rc == 1

    pytest_rc, stage_rc = _run_xdist_guard_case(
        tmp_path,
        "xfail_fixture_teardown_error",
        "import pytest\n"
        "from demo_pkg.mod import f\n"
        "@pytest.fixture\n"
        "def broken_td():\n"
        "    yield\n"
        "    raise RuntimeError('xfail teardown broke')\n"
        "def test_ok():\n    assert f(1) == 2\n"
        "@pytest.mark.xfail(strict=True, reason='expected failure')\n"
        "def test_xfail_broken_teardown(broken_td):\n    assert f(-1) == 999\n",
        refusal="fixture setup/teardown error",
    )
    assert pytest_rc == 0
    assert stage_rc == 1


@pytest.mark.core
@pytest.mark.skipif(
    not hasattr(signal, "SIGALRM"),
    reason="pytest-timeout method='signal' requires POSIX SIGALRM",
)
def test_signal_timeout_counts_as_an_ordinary_failure(tmp_path: Path) -> None:
    """A call-phase signal timeout stages like any failure; in a fixture it refuses.

    The shard keeps the coverage of what ran, exactly as for an assertion
    failure. A timeout inside a fixture is a fixture error, which refuses the
    shard because it can stop many test bodies running.
    """
    pytest.importorskip("coverage", reason=_COV_SKIP_REASON)
    pytest.importorskip("pytest_cov", reason=_PYTEST_COV_SKIP_REASON)
    pytest.importorskip("xdist", reason="Requires pytest-xdist for signal-timeout test")
    pytest.importorskip(
        "pytest_timeout", reason="Requires pytest-timeout for signal-timeout test"
    )

    pytest_rc, stage_rc = _run_xdist_guard_case(
        tmp_path,
        "call_signal_timeout",
        "import time, pytest\n"
        "from demo_pkg.mod import f\n"
        "def test_ok():\n    assert f(1) == 2\n"
        "@pytest.mark.timeout(1, method='signal')\n"
        "def test_sig_timeout():\n"
        "    from demo_pkg.slow import reached_before_timeout\n"
        "    reached_before_timeout()\n"
        "    time.sleep(5)\n",
        extra_modules={"slow": "def reached_before_timeout():\n    return 7\n"},
    )
    assert pytest_rc == 1
    assert stage_rc == 0
    staged_dir = tmp_path / "call_signal_timeout/staged"
    marker = json.loads((staged_dir / "shard-1-marker.json").read_text(encoding="utf-8"))
    assert marker["node_count"] == 2
    # What the timed-out test ran before the timeout is in the staged data:
    # an arc into the function body (line 2), not merely a listed file.
    con = sqlite3.connect(staged_dir / marker["db_filename"])
    try:
        arcs = con.execute(
            "SELECT arc.fromno, arc.tono, file.path FROM arc "
            "JOIN file ON file.id = arc.file_id"
        ).fetchall()
    finally:
        con.close()
    assert any(
        Path(path).name == "slow.py" and tono == 2 for _, tono, path in arcs
    ), arcs

    pytest_rc, stage_rc = _run_xdist_guard_case(
        tmp_path,
        "setup_signal_timeout",
        "import time, pytest\n"
        "from demo_pkg.mod import f\n"
        "@pytest.fixture\n"
        "def slow():\n    time.sleep(5)\n"
        "def test_ok():\n    assert f(1) == 2\n"
        "@pytest.mark.timeout(1, method='signal')\n"
        "def test_sig_timeout_in_setup(slow):\n    f(-1)\n",
        refusal="fixture setup/teardown error",
    )
    assert pytest_rc == 1


@pytest.mark.core
def test_coverage_guard_rejects_worker_missing_pytest_cov_acknowledgement(
    tmp_path: Path,
) -> None:
    """A worker finishing normally without cov_worker_node_id is recorded and rejected."""
    pytest.importorskip("coverage", reason=_COV_SKIP_REASON)
    pytest.importorskip("pytest_cov", reason=_PYTEST_COV_SKIP_REASON)
    pytest.importorskip("xdist", reason="Requires pytest-xdist for worker-ack test")

    case_dir = tmp_path / "missing_cov_ack"
    (case_dir / "src/demo_pkg").mkdir(parents=True)
    (case_dir / "tests").mkdir(parents=True)
    (case_dir / "pyproject.toml").write_text(
        "[tool.coverage.run]\nbranch = true\nparallel = true\nsource = ['src/demo_pkg']\n",
        encoding="utf-8",
    )
    (case_dir / "src/demo_pkg/__init__.py").write_text("", encoding="utf-8")
    (case_dir / "src/demo_pkg/mod.py").write_text(
        "def f(x: int) -> int:\n    return x + 1 if x > 0 else -x\n",
        encoding="utf-8",
    )
    # Strip cov_worker_node_id from workeroutput on gw0 before worker shutdown.
    (case_dir / "tests/conftest.py").write_text(
        "import pytest\n"
        "@pytest.hookimpl(trylast=True)\n"
        "def pytest_sessionfinish(session):\n"
        "    if hasattr(session.config, 'workeroutput') and session.config.workerinput.get('workerid') == 'gw0':\n"
        "        session.config.workeroutput.pop('cov_worker_node_id', None)\n",
        encoding="utf-8",
    )
    (case_dir / "tests/test_ok.py").write_text(
        "from demo_pkg.mod import f\n"
        "def test_one():\n    assert f(1) == 2\n"
        "def test_two():\n    assert f(-1) == 1\n",
        encoding="utf-8",
    )
    metrics_path = case_dir / "metrics.json"
    guard_path = case_dir / "guard.json"
    env = _clean_subprocess_env(pythonpath=f"{REPO_ROOT}{os.pathsep}{case_dir / 'src'}")
    env["SUEWS_CI_METRICS"] = str(metrics_path)
    env["SUEWS_COVERAGE_GUARD_JSON"] = str(guard_path)
    env["GITHUB_STEP_SUMMARY"] = ""

    proc = subprocess.run(
        [
            sys.executable,
            "-m",
            "pytest",
            "tests/test_ok.py",
            "-p",
            "scripts.suews.pytest_ci_metrics",
            "-p",
            "scripts.suews.pytest_coverage_guard",
            "-n",
            "2",
            "-q",
            "-p",
            "no:cacheprovider",
            "--cov",
            "--cov-report=",
        ],
        cwd=case_dir,
        env=env,
        capture_output=True,
        text=True,
        encoding="utf-8",
        check=False,
    )
    assert proc.returncode == 0, proc.stdout + proc.stderr
    guard_data = json.loads(guard_path.read_text(encoding="utf-8"))
    assert "gw0" in guard_data["missing_cov_workers"]
    stage_err = io.StringIO()
    with contextlib.redirect_stderr(stage_err):
        stage_rc = shards.main([
            "stage",
            "--shard",
            "1",
            "--total",
            "1",
            "--pytest-exit-code",
            str(proc.returncode),
            "--metrics-json",
            str(metrics_path),
            "--guard-json",
            str(guard_path),
            "--source-db",
            str(case_dir / ".coverage"),
            "--out-dir",
            str(case_dir / "staged"),
        ])
    assert stage_rc == 1
    assert "xdist worker missing pytest-cov acknowledgement" in stage_err.getvalue()


@pytest.mark.core
def test_combine_rejects_wrong_schema_and_null_context_in_real_shards(
    tmp_path: Path,
) -> None:
    """Real coverage.py DBs tampered with wrong schema or NULL context_id fail closed."""
    pytest.importorskip("coverage", reason=_COV_SKIP_REASON)

    def _build_four_real_shards(base: Path) -> tuple[Path, Path]:
        repo = base / "repo"
        (repo / "src/supy").mkdir(parents=True)
        (repo / "pyproject.toml").write_text(
            "[tool.coverage.run]\n"
            "branch = true\n"
            "parallel = true\n"
            'source = ["src/supy"]\n',
            encoding="utf-8",
        )
        (repo / "src/supy/__init__.py").write_text("", encoding="utf-8")
        (repo / "src/supy/calc.py").write_text(
            "def f(x: int) -> int:\n    return x + 1 if x > 0 else -x\n",
            encoding="utf-8",
        )
        shards_dir = base / "downloaded-shards"
        env = _clean_subprocess_env(pythonpath=str(repo / "src"))

        for k in range(1, 5):
            for stale in [repo / ".coverage", *repo.glob(".coverage.*")]:
                stale.unlink(missing_ok=True)
            driver = base / f"drv_{k}.py"
            driver.write_text(
                f"from supy.calc import f\nassert f({k if k % 2 else -k}) > 0\n",
                encoding="utf-8",
            )
            subprocess.run(
                [sys.executable, "-m", "coverage", "run", str(driver)],
                cwd=repo,
                env=env,
                check=True,
            )
            subprocess.run(
                [sys.executable, "-m", "coverage", "combine"],
                cwd=repo,
                env=env,
                check=True,
            )
            metrics_path = _make_certified_metrics(
                base / f"metrics_{k}.json",
                node_id=_node_id_for_shard(k, 4),
            )
            guard_path = _make_guard_json(base / f"guard_{k}.json")
            shards.stage_shard(
                shard_index=k,
                shard_total=4,
                pytest_exit_code=0,
                metrics_json=metrics_path,
                guard_json=guard_path,
                source_db=repo / ".coverage",
                out_dir=shards_dir / shards.shard_artifact_name(k, 4),
            )
        return repo, shards_dir

    def _tamper_shard4(shards_dir: Path, sql: str) -> None:
        shard4_dir = shards_dir / shards.shard_artifact_name(4, 4)
        shard4_db = shard4_dir / shards.shard_db_filename(4)
        con = sqlite3.connect(shard4_db)
        try:
            con.execute(sql)
            con.commit()
        finally:
            con.close()
        marker_path = shard4_dir / shards.shard_marker_filename(4)
        marker = json.loads(marker_path.read_text(encoding="utf-8"))
        marker["db_sha256"] = shards.sha256_file(shard4_db)
        marker_path.write_text(json.dumps(marker), encoding="utf-8")

    # Case A: incompatible coverage_schema version (999)
    repo_a, shards_a = _build_four_real_shards(tmp_path / "wrong_schema")
    _tamper_shard4(shards_a, "UPDATE coverage_schema SET version = 999")
    json_a, xml_a = tmp_path / "out_a/coverage.json", tmp_path / "out_a/coverage.xml"
    assert (
        shards.combine_shards(
            shards_dir=shards_a,
            expected_shards=4,
            work_dir=repo_a,
            json_out=json_a,
            xml_out=xml_a,
            run_report=False,
        )
        == 1
    )
    assert not json_a.exists()
    assert not xml_a.exists()

    # Case B: NULL context_id in arc table (SQLite FK check permits NULL; inner join drops it)
    repo_b, shards_b = _build_four_real_shards(tmp_path / "null_ctx")
    _tamper_shard4(
        shards_b,
        "UPDATE arc SET context_id = NULL WHERE rowid = (SELECT MIN(rowid) FROM arc)",
    )
    json_b, xml_b = tmp_path / "out_b/coverage.json", tmp_path / "out_b/coverage.xml"
    assert (
        shards.combine_shards(
            shards_dir=shards_b,
            expected_shards=4,
            work_dir=repo_b,
            json_out=json_b,
            xml_out=xml_b,
            run_report=False,
        )
        == 1
    )
    assert not json_b.exists()
    assert not xml_b.exists()


def _setup_e2e_sharded_fixture(tmp_path: Path) -> tuple[Path, Path]:
    """Create a repo + simulated site-packages tree with subprocess-exclusive coverage."""
    repo = tmp_path / "repo"
    installed = tmp_path / "fake-venv/lib/python3.12/site-packages"
    for base in (repo / "src/supy", installed / "supy"):
        base.mkdir(parents=True)
        (base / "__init__.py").write_text("", encoding="utf-8")
        (base / "calc.py").write_text(
            "def branch_fn(x: int) -> int:\n"
            "    if x > 0:\n"
            "        return x + 1\n"
            "    return -x\n\n"
            "def subproc_only_fn(x: int) -> int:\n"
            "    if x > 10:\n"
            "        return x * 3\n"
            "    return x + 10\n",
            encoding="utf-8",
        )
        (base / "unimported.py").write_text(
            "def never_called(v: int) -> int:\n"
            "    return v * 2\n",
            encoding="utf-8",
        )
    for base in (repo / "mcp/src/suews_mcp", installed / "suews_mcp"):
        base.mkdir(parents=True)
        (base / "__init__.py").write_text("", encoding="utf-8")
        (base / "tool.py").write_text(
            "def mcp_fn(flag: bool) -> str:\n"
            "    if flag:\n"
            '        return "yes"\n'
            '    return "no"\n',
            encoding="utf-8",
        )
    (repo / "pyproject.toml").write_text(
        "[tool.coverage.run]\n"
        "branch = true\n"
        "parallel = true\n"
        'patch = ["subprocess"]\n'
        'source_pkgs = ["supy", "suews_mcp"]\n'
        "[tool.coverage.paths]\n"
        'supy = ["src/supy/", "*/site-packages/supy/"]\n'
        'suews_mcp = ["mcp/src/suews_mcp/", "*/site-packages/suews_mcp/"]\n'
        "[tool.coverage.report]\n"
        "precision = 1\n",
        encoding="utf-8",
    )
    (repo / "tests").mkdir()
    (repo / "tests/test_suite.py").write_text(
        "import importlib.util, subprocess, sys\n"
        "from pathlib import Path\n"
        "from supy.calc import branch_fn\n"
        "from suews_mcp.tool import mcp_fn\n\n"
        "def test_subproc_only_high():\n"
        "    out = subprocess.check_output(\n"
        "        [sys.executable, '-c', 'from supy.calc import subproc_only_fn; print(subproc_only_fn(20))'],\n"
        "        text=True,\n"
        "    )\n"
        "    assert out.strip() == '60'\n\n"
        "def test_subproc_only_low():\n"
        "    out = subprocess.check_output(\n"
        "        [sys.executable, '-c', 'from supy.calc import subproc_only_fn; print(subproc_only_fn(2))'],\n"
        "        text=True,\n"
        "    )\n"
        "    assert out.strip() == '12'\n\n"
        "def test_temp_supy_fixture_module(tmp_path: Path):\n"
        "    # Mirrors test/tooling/test_code_examples.py loading a temp supy.* module.\n"
        "    mod_file = tmp_path / 'fixture_cli.py'\n"
        "    mod_file.write_text('def tmp_helper(v): return v + 1\\n', encoding='utf-8')\n"
        "    spec = importlib.util.spec_from_file_location('supy.cmd.fixture_cli', mod_file)\n"
        "    mod = importlib.util.module_from_spec(spec)\n"
        "    sys.modules['supy.cmd.fixture_cli'] = mod\n"
        "    spec.loader.exec_module(mod)\n"
        "    assert mod.tmp_helper(4) == 5\n"
        "    mod_file.unlink()\n\n"
        "def test_neg_and_fail():\n"
        "    assert branch_fn(-2) == 2\n"
        "    assert False, 'intentional assertion failure'\n\n"
        "def test_mcp_true():\n    assert mcp_fn(True) == 'yes'\n"
        "def test_mcp_false():\n    assert mcp_fn(False) == 'no'\n"
        "def test_extra_1():\n    assert branch_fn(5) == 6\n"
        "def test_extra_2():\n    assert branch_fn(-5) == 5\n"
        "def test_extra_3():\n    assert mcp_fn(True) == 'yes'\n"
        "def test_extra_4():\n    assert mcp_fn(False) == 'no'\n"
        "def test_extra_5():\n    assert branch_fn(9) == 10\n"
        "def test_extra_6():\n    assert branch_fn(-9) == 9\n",
        encoding="utf-8",
    )
    return repo, installed


def _run_and_stage_four_e2e_shards(
    tmp_path: Path, repo: Path, installed: Path
) -> tuple[Path, list[str], list[str]]:
    """Run all four pytest-cov shards against ``repo`` and stage each one."""
    shards_dir = tmp_path / "downloaded-shards"
    base_env = _clean_subprocess_env(pythonpath=f"{installed}{os.pathsep}{REPO_ROOT}")
    base_env["GITHUB_STEP_SUMMARY"] = ""
    executed_nodes: list[str] = []
    failed_nodes: list[str] = []

    for idx in range(1, 5):
        for stale in [repo / ".coverage", *repo.glob(".coverage.*")]:
            stale.unlink(missing_ok=True)
        metrics_path = tmp_path / f"shard-{idx}-metrics.json"
        guard_path = tmp_path / f"shard-{idx}-guard.json"
        proc = subprocess.run(
            [
                sys.executable,
                "-m",
                "pytest",
                "tests/test_suite.py",
                "-p",
                "scripts.suews.pytest_ci_metrics",
                "-p",
                "scripts.suews.pytest_coverage_guard",
                "-p",
                "scripts.suews.pytest_shard",
                "--suews-shard",
                f"{idx}/4",
                "-n",
                "2",
                "--dist",
                "worksteal",
                "-q",
                "--tb=short",
                "-p",
                "no:cacheprovider",
                "--cov",
                "--cov-report=",
            ],
            cwd=repo,
            env={
                **base_env,
                "SUEWS_CI_METRICS": str(metrics_path),
                "SUEWS_COVERAGE_GUARD_JSON": str(guard_path),
            },
            capture_output=True,
            text=True,
            encoding="utf-8",
            check=False,
        )
        assert proc.returncode in {0, 1}, proc.stdout + proc.stderr
        for rec in json.loads(metrics_path.read_text(encoding="utf-8"))["tests"]:
            executed_nodes.append(rec["node_id"])
            if rec["outcome"] == "failed":
                failed_nodes.append(rec["node_id"])
        assert (
            shards.main([
                "stage",
                "--shard",
                str(idx),
                "--total",
                "4",
                "--pytest-exit-code",
                str(proc.returncode),
                "--metrics-json",
                str(metrics_path),
                "--guard-json",
                str(guard_path),
                "--source-db",
                str(repo / ".coverage"),
                "--out-dir",
                str(shards_dir / shards.shard_artifact_name(idx, 4)),
            ])
            == 0
        )
    return shards_dir, executed_nodes, failed_nodes


@pytest.mark.core
@pytest.mark.medium
def test_end_to_end_four_shard_pytest_cov_subprocess_combine_without_pytest(
    tmp_path: Path,
) -> None:
    """Real 4-shard pytest-cov + xdist + exclusive subprocess branch + pytest-free combine CLI."""
    pytest.importorskip("coverage", reason=_COV_SKIP_REASON)
    pytest.importorskip("pytest_cov", reason=_PYTEST_COV_SKIP_REASON)
    pytest.importorskip("xdist", reason="Requires pytest-xdist for sharded e2e test")

    repo, installed = _setup_e2e_sharded_fixture(tmp_path)
    shards_dir, executed_nodes, failed_nodes = _run_and_stage_four_e2e_shards(
        tmp_path, repo, installed
    )
    assert len(executed_nodes) == 12
    assert len(set(executed_nodes)) == 12
    assert failed_nodes == ["tests/test_suite.py::test_neg_and_fail"]

    # Invoke the real combine CLI as a standalone subprocess with `pytest` blocked,
    # mirroring python_coverage_combine (which installs only `coverage==7.17.3`).
    (repo / ".coverage").unlink()
    blocker_dir = tmp_path / "no_pytest"
    blocker_dir.mkdir()
    (blocker_dir / "pytest.py").write_text(
        "raise ModuleNotFoundError(\"No module named 'pytest'\")\n",
        encoding="utf-8",
    )
    json_out = repo / "coverage/coverage.json"
    xml_out = repo / "coverage/coverage.xml"
    combine_proc = subprocess.run(
        [
            sys.executable,
            str(REPO_ROOT / "scripts/suews/coverage_shards.py"),
            "combine",
            "--shards-dir",
            str(shards_dir),
            "--expected-shards",
            "4",
            "--work-dir",
            str(repo),
            "--json-out",
            str(json_out),
            "--xml-out",
            str(xml_out),
        ],
        cwd=repo,
        env=_clean_subprocess_env(pythonpath=str(blocker_dir)),
        capture_output=True,
        text=True,
        encoding="utf-8",
        check=False,
    )
    assert combine_proc.returncode == 0, combine_proc.stdout + combine_proc.stderr
    assert json_out.is_file()
    assert xml_out.is_file()
    assert not (repo / ".coverage").exists()

    report = json.loads(json_out.read_text(encoding="utf-8"))
    total, packages, unmapped = summary.tally_by_package(report)
    assert unmapped == []
    assert set(packages) == {"supy (top-level modules)", "suews_mcp"}
    calc_info = report["files"]["src/supy/calc.py"]
    assert {6, 7, 8, 9} <= set(calc_info["executed_lines"])
    assert calc_info["summary"]["percent_covered"] == pytest.approx(100.0)
    assert report["files"]["mcp/src/suews_mcp/tool.py"]["summary"]["percent_covered"] == pytest.approx(100.0)
    assert report["files"]["src/supy/unimported.py"]["summary"]["covered_lines"] == 0
    assert (total.branches, total.covered_branches) == (6, 6)

    # Deleting a real production source file must still fail closed.
    (repo / "src/supy/calc.py").unlink()
    missing_dir = tmp_path / "missing_prod"
    assert (
        shards.combine_shards(
            shards_dir=shards_dir,
            expected_shards=4,
            work_dir=repo,
            json_out=missing_dir / "coverage.json",
            xml_out=missing_dir / "coverage.xml",
            run_report=False,
        )
        == 1
    )
    assert not (missing_dir / "coverage.json").exists()
    assert not (missing_dir / "coverage.xml").exists()


@pytest.mark.core
def test_combine_rejects_unmapped_wheel_path_missing_from_checkout_before_shard_run(
    tmp_path: Path,
) -> None:
    """A wheel module absent from checkout stays under site-packages and must fail closed."""
    pytest.importorskip("coverage", reason=_COV_SKIP_REASON)
    pytest.importorskip("pytest_cov", reason=_PYTEST_COV_SKIP_REASON)
    pytest.importorskip("xdist", reason="Requires pytest-xdist for wheel-remapping test")

    repo, installed = _setup_e2e_sharded_fixture(tmp_path)
    # Add a wheel-only module under site-packages/supy/ with NO checkout counterpart.
    (installed / "supy/wheel_only.py").write_text(
        "def ghost(v: int) -> int:\n    return v + 1 if v > 0 else -v\n",
        encoding="utf-8",
    )
    (repo / "tests/test_wheel_only.py").write_text(
        "from supy.calc import branch_fn\n"
        "from supy.wheel_only import ghost\n"
        "def test_a():\n    assert branch_fn(1) == 2\n"
        "def test_b():\n    assert ghost(3) == 4\n",
        encoding="utf-8",
    )
    env = _clean_subprocess_env(pythonpath=f"{installed}{os.pathsep}{REPO_ROOT}")
    metrics_path = tmp_path / "metrics.json"
    guard_path = tmp_path / "guard.json"
    env["SUEWS_CI_METRICS"] = str(metrics_path)
    env["SUEWS_COVERAGE_GUARD_JSON"] = str(guard_path)
    env["GITHUB_STEP_SUMMARY"] = ""

    proc = subprocess.run(
        [
            sys.executable,
            "-m",
            "pytest",
            "tests/test_wheel_only.py",
            "-p",
            "scripts.suews.pytest_ci_metrics",
            "-p",
            "scripts.suews.pytest_coverage_guard",
            "-n",
            "2",
            "-q",
            "-p",
            "no:cacheprovider",
            "--cov",
            "--cov-report=",
        ],
        cwd=repo,
        env=env,
        capture_output=True,
        text=True,
        encoding="utf-8",
        check=False,
    )
    assert proc.returncode == 0, proc.stdout + proc.stderr
    shards_dir = tmp_path / "shards"
    assert (
        shards.main([
            "stage",
            "--shard",
            "1",
            "--total",
            "1",
            "--pytest-exit-code",
            "0",
            "--metrics-json",
            str(metrics_path),
            "--guard-json",
            str(guard_path),
            "--source-db",
            str(repo / ".coverage"),
            "--out-dir",
            str(shards_dir / shards.shard_artifact_name(1, 1)),
        ])
        == 0
    )
    err_md = tmp_path / "err.md"
    out_dir = tmp_path / "out"
    rc = shards.combine_shards(
        shards_dir=shards_dir,
        expected_shards=1,
        work_dir=repo,
        json_out=out_dir / "coverage.json",
        xml_out=out_dir / "coverage.xml",
        markdown_error=err_md,
        run_report=False,
    )
    assert rc == 1
    assert not (out_dir / "coverage.json").exists()
    assert not (out_dir / "coverage.xml").exists()
    assert "unmapped wheel source" in err_md.read_text(encoding="utf-8")


def test_guard_schema_version_matches_between_plugin_and_stager() -> None:
    """The stager's copy of the guard schema version tracks the plugin's."""
    assert shards.GUARD_SCHEMA_VERSION == coverage_guard.GUARD_SCHEMA_VERSION

