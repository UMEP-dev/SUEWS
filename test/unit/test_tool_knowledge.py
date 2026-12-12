"""Unit tests for ``query_knowledge`` and ``read_knowledge_manifest``."""

from __future__ import annotations

import json
import re
import subprocess
from pathlib import Path

import pytest

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-API")]


def _stub_envelope(captured: dict, payload: dict):
    def fake_run(cmd, **_kwargs):
        captured["cmd"] = cmd
        envelope = {
            "status": "success",
            "data": payload,
            "errors": [],
            "warnings": [],
            "meta": {"command": " ".join(cmd), "git_commit": "abc1234"},
        }
        return subprocess.CompletedProcess(
            args=cmd, returncode=0, stdout=json.dumps(envelope), stderr=""
        )

    return fake_run


def test_query_knowledge_passes_question_and_limit(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    from suews_mcp.tools import query_knowledge

    captured: dict = {}
    monkeypatch.setattr(
        subprocess,
        "run",
        _stub_envelope(captured, {"matches": [], "manifest": {}}),
    )

    query_knowledge("STEBBS", limit=3)
    assert captured["cmd"][0].lower().endswith(("suews", "suews.exe"))
    assert captured["cmd"][1:3] == ["knowledge", "query"]
    assert "STEBBS" in captured["cmd"]
    assert "--limit" in captured["cmd"]
    assert "3" in captured["cmd"]


def test_query_knowledge_default_limit_is_three(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """Default ``limit`` lowered from 5 to 3 so the bounded snippet
    response stays well under any host's per-tool token cap (gh#1403).
    """
    from suews_mcp.tools import query_knowledge

    captured: dict = {}
    monkeypatch.setattr(
        subprocess,
        "run",
        _stub_envelope(captured, {"matches": [], "manifest": {}}),
    )

    query_knowledge("anything")
    # --limit value follows the flag in the argv list.
    limit_index = captured["cmd"].index("--limit")
    assert captured["cmd"][limit_index + 1] == "3"


def test_query_knowledge_forwards_scope(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    from suews_mcp.tools import query_knowledge

    captured: dict = {}
    monkeypatch.setattr(
        subprocess,
        "run",
        _stub_envelope(captured, {"matches": [], "manifest": {}}),
    )

    query_knowledge("OHM", scope="fortran")
    assert "--scope" in captured["cmd"]
    assert "fortran" in captured["cmd"]


def test_query_knowledge_sandbox_violation_returns_error(tmp_path: Path) -> None:
    from suews_mcp.tools import query_knowledge

    (tmp_path / "case").mkdir()
    result = query_knowledge(
        "anything",
        project_root=str(tmp_path / "case"),
        pack="/etc/pack",
    )
    assert result["status"] == "error"


def test_query_knowledge_rejects_empty_question() -> None:
    from suews_mcp.tools import query_knowledge

    result = query_knowledge("   ")
    assert result["status"] == "error"


def test_read_knowledge_manifest_calls_subcommand(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    from suews_mcp.tools import read_knowledge_manifest

    captured: dict = {}
    monkeypatch.setattr(
        subprocess,
        "run",
        _stub_envelope(
            captured,
            {
                "manifest": {
                    "git_sha": "deadbeef",
                    "schema_version": "2026.5",
                    "pack_version": "1",
                }
            },
        ),
    )

    result = read_knowledge_manifest()
    assert result["status"] == "success"
    assert captured["cmd"][0].lower().endswith(("suews", "suews.exe"))
    assert captured["cmd"][1:3] == ["knowledge", "manifest"]
    assert result["data"]["manifest"]["git_sha"] == "deadbeef"


def test_read_knowledge_manifest_with_pack(
    monkeypatch: pytest.MonkeyPatch, tmp_path: Path
) -> None:
    from suews_mcp.tools import read_knowledge_manifest

    pack_dir = tmp_path / "pack"
    pack_dir.mkdir()

    captured: dict = {}
    monkeypatch.setattr(
        subprocess,
        "run",
        _stub_envelope(captured, {"manifest": {}}),
    )

    read_knowledge_manifest(project_root=str(tmp_path), pack=str(pack_dir))
    assert "--pack" in captured["cmd"]
    assert str(pack_dir) in captured["cmd"]


# ---------------------------------------------------------------------------
# Envelope size policy — gh#1403
# ---------------------------------------------------------------------------


def _bulky_match(text_size: int, idx: int = 0) -> dict:
    return {
        "id": f"chunk-{idx}",
        "content_type": "fortran",
        "git_sha": "deadbeef",
        "github_url": f"https://example/blob/deadbeef/file.f95#L1-L100",
        "repo_path": "src/file.f95",
        "line_start": 1,
        "line_end": 100,
        "score": 10,
        "text": "X" * text_size,
    }


def test_query_knowledge_default_mode_caps_match_text(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """Default ``mode="snippet"`` caps each match's ``text`` so a single
    bulky chunk does not blow the agent's token budget (gh#1403).
    """
    from suews_mcp.tools import query_knowledge
    from suews_mcp.tools.knowledge import _SNIPPET_BYTES_CAP

    captured: dict = {}
    bulky = [_bulky_match(text_size=10_000, idx=i) for i in range(2)]
    monkeypatch.setattr(
        subprocess,
        "run",
        _stub_envelope(captured, {"matches": bulky, "manifest": {}}),
    )

    result = query_knowledge("anything")
    assert result["status"] == "success"
    assert result["data"]["mode"] == "snippet"
    for match in result["data"]["matches"]:
        assert len(match["text"].encode("utf-8")) <= _SNIPPET_BYTES_CAP
        assert match["text_truncated"] is True
        assert match["text_full_bytes"] == 10_000


def test_query_knowledge_summary_mode_drops_text(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """``mode="summary"`` drops the chunk text entirely while preserving
    citation metadata so the agent can still link to the source
    (gh#1403).
    """
    from suews_mcp.tools import query_knowledge

    captured: dict = {}
    bulky = [_bulky_match(text_size=10_000, idx=i) for i in range(2)]
    monkeypatch.setattr(
        subprocess,
        "run",
        _stub_envelope(captured, {"matches": bulky, "manifest": {}}),
    )

    result = query_knowledge("anything", mode="summary")
    assert result["status"] == "success"
    assert result["data"]["mode"] == "summary"
    for match in result["data"]["matches"]:
        assert match["text"] is None
        assert match["text_truncated"] is True
        # Citation fields preserved.
        for key in ("git_sha", "github_url", "repo_path", "line_start", "line_end"):
            assert key in match


def test_query_knowledge_full_mode_passes_through(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """``mode="full"`` is the explicit opt-in for the original
    unbounded envelope; no trimming applied (gh#1403).
    """
    from suews_mcp.tools import query_knowledge

    captured: dict = {}
    bulky = [_bulky_match(text_size=10_000, idx=0)]
    monkeypatch.setattr(
        subprocess,
        "run",
        _stub_envelope(captured, {"matches": bulky, "manifest": {}}),
    )

    result = query_knowledge("anything", mode="full")
    assert result["status"] == "success"
    assert result["data"]["mode"] == "full"
    assert len(result["data"]["matches"][0]["text"]) == 10_000
    assert "text_truncated" not in result["data"]["matches"][0]


def test_query_knowledge_unknown_mode_returns_error() -> None:
    from suews_mcp.tools import query_knowledge

    result = query_knowledge("anything", mode="not-a-mode")
    assert result["status"] == "error"
    assert any("Unknown mode" in str(e) for e in result["errors"])


# ---------------------------------------------------------------------------
# Audience + legacy-name annotations — gh#1402
# ---------------------------------------------------------------------------


def test_query_knowledge_tags_user_yaml_audience(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """Chunks under ``src/supy/data_model/`` are tagged ``user_yaml``
    so an agent knows it is safe to quote the field names back to the
    user (gh#1402).
    """
    from suews_mcp.tools import query_knowledge

    captured: dict = {}
    matches = [
        {
            "id": "py-chunk",
            "content_type": "python",
            "git_sha": "deadbeef",
            "github_url": "https://example/blob/deadbeef/foo.py",
            "repo_path": "src/supy/data_model/core/config.py",
            "line_start": 1,
            "line_end": 50,
            "score": 5,
            "text": "class ModelPhysics(...):",
        }
    ]
    monkeypatch.setattr(
        subprocess,
        "run",
        _stub_envelope(captured, {"matches": matches, "manifest": {}}),
    )

    result = query_knowledge("anything", mode="full")
    assert result["data"]["matches"][0]["audience"] == "user_yaml"


def test_query_knowledge_tags_internal_runtime_audience(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """Fortran kernel / Rust bridge chunks are tagged
    ``internal_runtime``; the field names here should NOT leak into
    user-facing YAML answers (gh#1402).
    """
    from suews_mcp.tools import query_knowledge

    captured: dict = {}
    matches = [
        {
            "id": "f-chunk",
            "content_type": "fortran",
            "git_sha": "deadbeef",
            "github_url": "https://example/blob/deadbeef/foo.f95",
            "repo_path": "src/suews/src/suews_phys_stebbs.f95",
            "line_start": 1,
            "line_end": 50,
            "score": 5,
            "text": "MODULE module_phys_stebbs",
        },
        {
            "id": "rust-chunk",
            "content_type": "rust",
            "git_sha": "deadbeef",
            "github_url": "https://example/blob/deadbeef/lib.rs",
            "repo_path": "src/suews_bridge/src/forcing_io.rs",
            "line_start": 1,
            "line_end": 50,
            "score": 5,
            "text": "fn read_forcing_block(...) {}",
        },
    ]
    monkeypatch.setattr(
        subprocess,
        "run",
        _stub_envelope(captured, {"matches": matches, "manifest": {}}),
    )

    result = query_knowledge("anything", mode="full")
    audiences = [m["audience"] for m in result["data"]["matches"]]
    assert audiences == ["internal_runtime", "internal_runtime"]


def test_query_knowledge_tags_pipeline_chunks_internal_runtime(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """Pipeline chunks live under ``src/supy/data_model`` but are
    internal validator/runtime evidence, not user-facing YAML schema
    fields.
    """
    from suews_mcp.tools import query_knowledge

    captured: dict = {}
    matches = [
        {
            "id": "pipeline-chunk",
            "content_type": "python",
            "git_sha": "deadbeef",
            "github_url": "https://example/blob/deadbeef/phase_a.py",
            "repo_path": "src/supy/data_model/validation/pipeline/structure_checks.py",
            "line_start": 1,
            "line_end": 50,
            "score": 5,
            "text": "internal validation pipeline code",
        },
    ]
    monkeypatch.setattr(
        subprocess,
        "run",
        _stub_envelope(captured, {"matches": matches, "manifest": {}}),
    )

    result = query_knowledge("anything", mode="full")
    assert result["data"]["matches"][0]["audience"] == "internal_runtime"


def test_query_knowledge_attaches_legacy_name_for(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """When a chunk references a known legacy field name, the wrapper
    attaches a ``legacy_name_for`` hint pointing at the current name
    so the agent does not paste the legacy form into a user-facing
    YAML answer (gh#1402).
    """
    pytest.importorskip(
        "supy.data_model.core.field_names",
        reason="field-name ledger not available without supy data-model layer",
    )
    from suews_mcp.tools import query_knowledge
    from supy.data_model.core.field_names import bridge_renames

    # Pick a legacy name we know is in the registry.
    all_renames = bridge_renames(None)
    legacy_sample = next(iter(all_renames))
    current_sample = all_renames[legacy_sample]

    captured: dict = {}
    matches = [
        {
            "id": "legacy-chunk",
            "content_type": "python",
            "git_sha": "deadbeef",
            "github_url": "https://example/blob/deadbeef/foo.py",
            "repo_path": "src/supy/data_model/validation/pipeline/structure_checks.py",
            "line_start": 1,
            "line_end": 50,
            "score": 5,
            "text": f"# Legacy alias for ``{legacy_sample}`` — see field_renames.",
        }
    ]
    monkeypatch.setattr(
        subprocess,
        "run",
        _stub_envelope(captured, {"matches": matches, "manifest": {}}),
    )

    result = query_knowledge("anything", mode="full")
    legacy_hits = result["data"]["matches"][0].get("legacy_name_for", [])
    assert any(
        h["legacy"] == legacy_sample and h["current"] == current_sample
        for h in legacy_hits
    )


def test_query_knowledge_does_not_attach_legacy_for_clean_text(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """Chunks without legacy names get no ``legacy_name_for`` field —
    so the absence of the field is itself a positive signal (gh#1402).
    """
    from suews_mcp.tools import query_knowledge

    captured: dict = {}
    matches = [
        {
            "id": "clean-chunk",
            "content_type": "python",
            "git_sha": "deadbeef",
            "github_url": "https://example/blob/deadbeef/foo.py",
            "repo_path": "src/supy/data_model/core/config.py",
            "line_start": 1,
            "line_end": 50,
            "score": 5,
            "text": "class SUEWSConfig: pass",
        }
    ]
    monkeypatch.setattr(
        subprocess,
        "run",
        _stub_envelope(captured, {"matches": matches, "manifest": {}}),
    )

    result = query_knowledge("anything", mode="full")
    assert "legacy_name_for" not in result["data"]["matches"][0]


# Field-rename registry preload - gh#1762
#
# `_legacy_names_in_text` used to import supy's data-model layer, and
# with it numpy, the first time a match was annotated. The FastMCP
# server runs tool bodies on an anyio worker thread, and on Windows
# that first compiled-extension load never returned: the loader lock
# is held for the whole of `LoadLibraryExW` and the load waits on work
# that lock blocks, so the MCP session hung on its first
# `query_knowledge` call. The registry is now loaded once, eagerly, by
# `preload_field_renames`, which the server calls at start-up on the
# main thread.


def test_preload_field_renames_is_idempotent() -> None:
    from suews_mcp.tools import knowledge

    knowledge.preload_field_renames()
    first = knowledge._field_renames()
    knowledge.preload_field_renames()
    assert knowledge._field_renames() is first


def test_annotation_performs_no_import_once_preloaded(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """After the preload, annotating a match must not execute a single
    import statement (gh#1762).

    The guard is deliberately blunt: any `import` reached from the
    annotation path fails the test, because on the server that path
    runs on a worker thread where a compiled-extension import can
    deadlock on Windows.
    """
    import builtins

    from suews_mcp.tools import knowledge

    knowledge.preload_field_renames()

    def _no_imports(name, *args, **kwargs):
        raise AssertionError(f"annotation path imported {name!r}")

    monkeypatch.setattr(builtins, "__import__", _no_imports)
    annotated = knowledge._annotate_match({
        "repo_path": "src/supy/data_model/core/model.py",
        "text": "netradiationmethod is the legacy spelling",
    })
    assert annotated["audience"] == "user_yaml"
    # Proves the registry was actually loaded, rather than the
    # annotation path having returned early on an empty registry.
    assert "legacy_name_for" in annotated


def test_server_preloads_field_renames_before_running(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """`suews-mcp` loads the registry during start-up, before FastMCP
    builds its event loop and worker-thread pool (gh#1762).

    The preload now lives in `_build_server` itself (so every caller
    gets it, not only `main`), so this leaves `_build_server` real and
    patches only `FastMCP.run` - the point is that the preload must
    have already happened by the time `run()` is entered.
    """
    pytest.importorskip(
        "mcp.server.fastmcp",
        reason=(
            "The optional 'mcp' SDK FastMCP server is not installed in the "
            "standard supy wheel matrix."
        ),
    )
    from mcp.server.fastmcp import FastMCP

    from suews_mcp import server
    from suews_mcp.tools import knowledge

    knowledge._field_renames.cache_clear()
    monkeypatch.setattr(server, "_check_knowledge_pack_freshness", lambda: None)

    observed: dict = {}

    def _run(self) -> None:
        observed["cached"] = knowledge._field_renames.cache_info().currsize

    monkeypatch.setattr(FastMCP, "run", _run)
    server.main([])

    assert observed["cached"] == 1


# One-pass legacy-name detection - gh#1814
#
# `_legacy_names_in_text` used to build and run one `re.search` per
# registry entry over the match's full text, so annotation cost scaled
# with registry size x chunk bytes: a 205 KB single-line chunk cost
# hundreds of milliseconds on every `query_knowledge` call that
# surfaced it, even in the default `snippet` mode that then discards
# all but 2 KB. It now tokenises the text once and intersects the
# tokens with the registry keys.
#
# The tests below pin the replacement to the behaviour of the loop it
# replaced rather than to a description of that behaviour, so neither
# side can drift without the other. Annotating before trimming stays
# deliberate (gh#1402), so a name past the snippet prefix must still
# be found.


def _reference_legacy_names(text, renames):
    """The pre-gh#1814 per-name loop, frozen as the equivalence oracle.

    Do not refactor this to share code with the implementation: its
    whole value is being an independent statement of the contract.
    """
    if not text:
        return []
    if not renames:
        return []
    hits = []
    seen = set()
    for legacy, current in renames.items():
        if legacy in seen:
            continue
        pattern = rf"(?<![A-Za-z0-9_]){re.escape(legacy)}(?![A-Za-z0-9_])"
        if re.search(pattern, text):
            hits.append({"legacy": legacy, "current": current})
            seen.add(legacy)
    return hits


# A registry the real one does not currently contain, chosen to
# exercise every branch of the index: plain names, a name that is a
# prefix of a word in the texts, PascalCase, an underscore inside the
# key, a key that is not a single token (so it needs the compiled
# lookaround fallback), and the degenerate empty key, whose pattern
# matches between any two non-word characters.
_SYNTHETIC_RENAMES = {
    "netradiationmethod": "net_radiation",
    "method": "scheme",
    "Occupants": "occupants",
    "lai_max": "laimax",
    "foo-bar": "foo_bar",
    "": "degenerate",
}

_EDGE_TEXTS = (
    "",
    "nothing to see here",
    "netradiationmethod",
    "netradiationmethod at the start",
    "ends with netradiationmethod",
    # Adjacency to each member of the boundary class must suppress the hit.
    "xnetradiationmethod and netradiationmethodx",
    "netradiationmethod9 and 9netradiationmethod",
    "netradiationmethod_ and _netradiationmethod",
    # An accented letter is outside [A-Za-z0-9_], so it is a boundary
    # and the name IS found. A Unicode-aware \w tokeniser would
    # disagree here, which is why the implementation does not use one.
    "\u00e9netradiationmethod",
    "netradiationmethod\u00e9",
    "methodology mentions method once",
    "a foo-bar key and a foo_bar one",
    "lai_max and lai_maximum",
    "Occupants and occupants",
    # Only the casing the registry does NOT hold. Matching is exact,
    # so this must yield nothing: a detector that folded case before
    # intersecting would report ``Occupants`` here and pass every other
    # text in this tuple. 109 of the 188 real keys carry uppercase.
    "occupants only",
    "tab\tnetradiationmethod\nnewline",
    'json-ish {"netradiationmethod": 1}',
    # Text order deliberately differs from registry order, so an
    # implementation that emitted hits in token order would disagree.
    "lai_max then method then Occupants",
)


def test_legacy_detection_matches_the_reference_loop_on_edge_texts(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """The one-pass detector returns exactly what the per-name loop
    returned - same entries, same order - across boundary, casing and
    non-token cases (gh#1814).
    """
    from suews_mcp.tools import knowledge

    monkeypatch.setattr(knowledge, "_field_renames", lambda: _SYNTHETIC_RENAMES)

    # A legacy name that appears only past the snippet cap: annotation
    # runs on the full text, so it must still be found (gh#1402).
    filler = "padding text with no legacy field name in it. " * 60
    assert len(filler.encode("utf-8")) > 2_000
    beyond_prefix = filler + "and finally netradiationmethod"

    for text in (*_EDGE_TEXTS, beyond_prefix):
        assert knowledge._legacy_names_in_text(text) == _reference_legacy_names(
            text, _SYNTHETIC_RENAMES
        ), f"detector disagreed with the reference loop on {text[:60]!r}"

    # Hits come out in registry order, not in the order the names
    # happen to appear in the text.
    assert knowledge._legacy_names_in_text("lai_max then method then Occupants") == [
        {"legacy": "method", "current": "scheme"},
        {"legacy": "Occupants", "current": "occupants"},
        {"legacy": "lai_max", "current": "laimax"},
    ]

    # The synthetic registry is only useful if it actually exercised
    # both branches of the index.
    index = knowledge._legacy_name_index()
    assert set(index.fallback) == {"foo-bar", ""}
    assert "netradiationmethod" in index.token_keys


def test_legacy_detection_is_inert_when_the_registry_is_unavailable(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """An older supy without ``ALL_FIELD_RENAMES`` yields an empty
    registry; the detector must then return no hits rather than fail,
    exactly as the per-name loop did (gh#1402, gh#1814).
    """
    from suews_mcp.tools import knowledge

    empty: dict[str, str] = {}
    monkeypatch.setattr(knowledge, "_field_renames", lambda: empty)

    for text in (*_EDGE_TEXTS, None):
        assert knowledge._legacy_names_in_text(text) == _reference_legacy_names(
            text, empty
        )

    assert knowledge._annotate_match({
        "repo_path": "src/supy/data_model/core/model.py",
        "text": "netradiationmethod is the legacy spelling",
    }) == {
        "repo_path": "src/supy/data_model/core/model.py",
        "text": "netradiationmethod is the legacy spelling",
        "audience": "user_yaml",
    }


def test_legacy_name_index_is_rebuilt_when_the_registry_is_reloaded() -> None:
    """The index is keyed on the identity of the registry mapping, so
    dropping the registry cache drops the index with it instead of
    leaving a stale one behind (gh#1814).
    """
    from suews_mcp.tools import knowledge

    knowledge.preload_field_renames()
    before = knowledge._legacy_name_index()
    assert knowledge._legacy_name_index() is before

    knowledge._field_renames.cache_clear()
    after = knowledge._legacy_name_index()
    assert after is not before
    assert after.entries == before.entries

    # Leave the module as the rest of the suite expects to find it.
    knowledge.preload_field_renames()


def test_legacy_detection_matches_the_reference_loop_on_the_real_registry() -> None:
    """Equivalence holds for the shipped registry over real chunk text,
    including the generated output catalogue that motivated gh#1814.
    """
    pytest.importorskip(
        "supy.data_model.core.field_names",
        reason="field-name ledger not available without supy data-model layer",
    )
    from suews_mcp.tools import knowledge
    from supy.data_model.core.field_names import bridge_renames

    all_renames = bridge_renames(None)
    knowledge.preload_field_renames()
    renames = knowledge._field_renames()

    texts = [
        "class SUEWSConfig: pass",
        f"the legacy {next(iter(all_renames))} spelling",
        # Every legacy name at once, which also pins the emitted order.
        " ".join(all_renames),
    ]
    catalogue = (
        Path(__file__).resolve().parents[2]
        / "src/supy/data_model/output/artefacts/1.0.0/catalogue.json"
    )
    if catalogue.is_file():
        texts.append(catalogue.read_text(encoding="utf-8"))

    for text in texts:
        assert knowledge._legacy_names_in_text(text) == _reference_legacy_names(
            text, renames
        )

    # The full-registry text must report every name, in registry order.
    assert knowledge._legacy_names_in_text(" ".join(all_renames)) == [
        {"legacy": legacy, "current": current}
        for legacy, current in all_renames.items()
    ]


def test_legacy_name_past_the_snippet_cap_is_still_annotated(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """End to end in the default ``snippet`` mode: a legacy name that
    survives only beyond the 2 KB cap is absent from the returned text
    yet still reported in ``legacy_name_for`` (gh#1402, gh#1814).
    """
    pytest.importorskip(
        "supy.data_model.core.field_names",
        reason="field-name ledger not available without supy data-model layer",
    )
    from suews_mcp.tools import query_knowledge
    from supy.data_model.core.field_names import bridge_renames

    all_renames = bridge_renames(None)
    legacy_sample = next(iter(all_renames))
    filler = "padding text with no legacy field name in it. " * 60
    assert len(filler.encode("utf-8")) > 2_000
    assert legacy_sample not in filler

    captured: dict = {}
    matches = [
        {
            "id": "long-chunk",
            "content_type": "python",
            "git_sha": "deadbeef",
            "github_url": "https://example/blob/deadbeef/foo.py",
            "repo_path": "src/supy/data_model/core/model.py",
            "line_start": 1,
            "line_end": 50,
            "score": 5,
            "text": f"{filler}and finally {legacy_sample} appears",
        }
    ]
    monkeypatch.setattr(
        subprocess,
        "run",
        _stub_envelope(captured, {"matches": matches, "manifest": {}}),
    )

    match = query_knowledge("anything")["data"]["matches"][0]
    assert match["text_truncated"] is True
    assert legacy_sample not in match["text"]
    assert {
        "legacy": legacy_sample,
        "current": all_renames[legacy_sample],
    } in match["legacy_name_for"]
