"""The configuration-schema freezer (gh#2733)."""

from __future__ import annotations

import importlib.util
import json
from pathlib import Path
import re
import shutil
import sys
import sysconfig

import pytest

pytestmark = [pytest.mark.tooling, pytest.mark.contract("C-SCHEMA", "C-TOOLING")]

PROJECT_ROOT = Path(__file__).resolve().parents[2]
SCRIPT = PROJECT_ROOT / "scripts" / "data_model" / "freeze_configuration_schema.py"
RELEASE_SAMPLES = PROJECT_ROOT / "test" / "fixtures" / "release_configs"


def _load_script(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    assert spec is not None
    assert spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


freezer = _load_script("freeze_configuration_schema", SCRIPT)


def test_artefacts_are_consistent() -> None:
    """Index, manifests, digests, canonical bytes, release coverage, registry."""
    assert freezer.check() == []


def test_mappings_agree_with_the_tree() -> None:
    assert set(freezer.RELEASE_LINEAGE) == set(freezer.CURRENT_SCHEMA_VERSIONS)
    assert set(freezer.RELEASE_LINEAGE.values()) <= set(freezer.lineage_labels())
    for release in freezer.RELEASE_LINEAGE:
        assert (RELEASE_SAMPLES / f"{release}.yml").is_file()


def test_generated_files_are_ascii() -> None:
    for path in sorted(freezer.ARTEFACTS.rglob("*.json")):
        data = path.read_bytes()
        assert data.isascii(), path
        assert data.endswith(b"\n"), path


# A small export: the root and a def are objects with properties, one left
# open; a map schema; literal data that looks like schema keywords.
EXPORT = {
    "type": "object",
    "properties": {
        "site": {"$ref": "#/$defs/Site"},
        "tags": {"type": "object", "additionalProperties": {"type": "string"}},
    },
    "additionalProperties": True,
    "$defs": {
        "Site": {
            "type": "object",
            "properties": {"lat": {"type": "number"}},
            "default": {"type": "object", "properties": {"x": {}}},
            "examples": [{"type": "object", "properties": {"y": {}}}],
        },
    },
}


def test_close_schema_closes_named_objects_only() -> None:
    closed, opened = freezer.inner.close_schema(EXPORT)
    # The root is open with additionalProperties: true; Site is open because
    # it has no additionalProperties at all, which JSON Schema reads as true.
    assert opened == ["#", "Site"]
    assert closed["additionalProperties"] is False
    assert closed["$defs"]["Site"]["additionalProperties"] is False
    assert closed["properties"]["tags"]["additionalProperties"] == {"type": "string"}
    assert closed["$defs"]["Site"]["default"] == EXPORT["$defs"]["Site"]["default"]
    assert closed["$defs"]["Site"]["examples"] == EXPORT["$defs"]["Site"]["examples"]
    assert EXPORT["additionalProperties"] is True
    assert freezer.inner.unclosed_objects(closed) == []


@pytest.mark.parametrize(
    ("node", "pointer"),
    [
        ({"type": ["object", "null"], "properties": {"a": {}}}, "#/$defs/Node"),
        ({"properties": {"a": {}}}, "#/$defs/Node"),
        (
            {"anyOf": [{"properties": {"a": {}}}, {"type": "null"}]},
            "#/$defs/Node/anyOf/0",
        ),
        (
            {"type": ["object"], "properties": {"a": {}}, "additionalProperties": {}},
            "#/$defs/Node",
        ),
    ],
)
def test_export_fails_when_an_object_schema_is_left_open(node, pointer) -> None:
    export = {**EXPORT, "$defs": {**EXPORT["$defs"], "Node": node}}
    closed, _ = freezer.inner.close_schema(export)
    assert freezer.inner.unclosed_objects(closed) == [pointer]
    with pytest.raises(ValueError, match=re.escape(pointer)):
        freezer.inner.require_closed(closed)


def test_guard_ignores_schemas_that_cannot_hold_an_object() -> None:
    node = {"type": "string", "properties": {"a": {}}}
    export = {**EXPORT, "$defs": {**EXPORT["$defs"], "Node": node}}
    closed, _ = freezer.inner.close_schema(export)
    freezer.inner.require_closed(closed)


# ---------------------------------------------------------------------------
# check() and main() against an isolated copy of the artefacts
# ---------------------------------------------------------------------------

# A synthetic release newer than any real one, so the tests hold whatever
# the tree's own release list becomes.
NEW_RELEASE = "9999.1.1"
NEW_LINEAGE = "9999.1"


@pytest.fixture
def isolated(tmp_path: Path, monkeypatch: pytest.MonkeyPatch) -> Path:
    """Point the freezer at a copy of the artefacts and its own release maps.

    ``ARTEFACTS`` and ``INDEX`` are both patched (``INDEX`` is derived from
    ``ARTEFACTS`` at import), and so are the two release maps, the registry
    lookup and the lineage labels, so nothing reads or writes the tree. The
    release maps hold the frozen releases only and ``pending`` starts empty,
    so a release PR's own pending entry in the tree does not leak in.
    """
    copied = tmp_path / "artefacts"
    shutil.copytree(freezer.ARTEFACTS, copied)
    release_lineage = {
        leaf.name: leaf.parent.name for leaf in copied.glob("*/*") if leaf.is_dir()
    }
    current = {
        release: freezer.CURRENT_SCHEMA_VERSIONS[release] for release in release_lineage
    }
    labels = [*freezer.lineage_labels(), NEW_LINEAGE]
    monkeypatch.setattr(freezer, "ARTEFACTS", copied)
    monkeypatch.setattr(freezer, "INDEX", copied / "index.json")
    monkeypatch.setattr(freezer, "RELEASE_LINEAGE", release_lineage)
    monkeypatch.setattr(freezer, "CURRENT_SCHEMA_VERSIONS", current)
    monkeypatch.setattr(freezer, "registry_lineages", lambda: dict(release_lineage))
    monkeypatch.setattr(freezer, "lineage_labels", lambda: list(labels))
    _write_index([])
    return copied


def _add_release(tag: str = NEW_RELEASE, lineage: str = NEW_LINEAGE) -> None:
    freezer.RELEASE_LINEAGE[tag] = lineage
    freezer.CURRENT_SCHEMA_VERSIONS[tag] = lineage


def _write_index(pending: list[str]) -> None:
    freezer.INDEX.write_bytes(freezer.dump_json(freezer.build_index(pending)))


def _snapshot(root: Path) -> dict[str, bytes]:
    return {
        str(path.relative_to(root)): path.read_bytes()
        for path in sorted(root.rglob("*"))
        if path.is_file()
    }


def test_newest_release_orders_calver_and_hotfix_tags(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    releases = {"2026.6.5": "2026.5", "2026.10.2": "2026.10", "2026.9.30": "2026.9"}
    monkeypatch.setattr(freezer, "RELEASE_LINEAGE", releases)
    assert freezer.newest_release() == "2026.10.2"
    releases["2026.10.2.1"] = "2026.10"
    assert freezer.newest_release() == "2026.10.2.1"


def _newest_frozen(root: Path) -> tuple[str, str]:
    """Return ``(lineage, release)`` of the newest leaf on disk."""
    leaf = max(
        (p for p in root.glob("*/*") if p.is_dir()),
        key=lambda p: freezer.release_key(p.name),
    )
    return leaf.parent.name, leaf.name


def test_check_accepts_the_newest_release_pending(isolated: Path) -> None:
    _add_release()
    _write_index([NEW_RELEASE])
    assert freezer.check() == []


def test_check_fails_when_a_release_has_no_artefact_and_no_pending_entry(
    isolated: Path,
) -> None:
    _add_release()
    _write_index([])
    assert freezer.check() == [
        f"release {NEW_RELEASE} has neither an artefact under {NEW_LINEAGE}/ "
        "nor a pending entry"
    ]


def test_check_fails_when_pending_holds_an_older_release(isolated: Path) -> None:
    _add_release()
    lineage, older = _newest_frozen(isolated)
    shutil.rmtree(isolated / lineage / older)
    _write_index([older, NEW_RELEASE])
    assert freezer.check() == [
        f"pending holds {older}, which is not the newest formal release "
        f"({NEW_RELEASE})"
    ]


def test_check_fails_when_a_pending_release_has_an_artefact(isolated: Path) -> None:
    _, newest = _newest_frozen(isolated)
    _write_index([newest])
    assert freezer.check() == [
        f"release {newest} is pending but already has an artefact"
    ]


def test_check_reports_a_malformed_pending_entry(isolated: Path) -> None:
    index = json.loads(freezer.INDEX.read_text(encoding="utf-8"))
    index["pending"] = ["not-a-tag"]
    freezer.INDEX.write_bytes(freezer.dump_json(index))
    assert freezer.check() == [
        "artefacts/index.json: pending holds entries that are not release tags: "
        "['not-a-tag']",
        "artefacts/index.json does not match the leaves on disk",
    ]


def test_check_fails_on_an_open_but_self_consistent_leaf(isolated: Path) -> None:
    leaf = isolated / "2026.5" / "2026.6.5"
    schema = json.loads((leaf / "schema.json").read_bytes())
    del schema["additionalProperties"]
    data = freezer.inner.canonical_bytes(schema)
    (leaf / "schema.json").write_bytes(data)
    manifest = json.loads((leaf / "manifest.json").read_bytes())
    manifest["files"]["schema.json"] = freezer.digest_bytes(data)
    (leaf / "manifest.json").write_bytes(freezer.dump_json(manifest))
    _write_index([])
    assert freezer.check() == [
        "2026.5/2026.6.5/schema.json leaves 1 object schemas open, first #"
    ]


# A stand-in release package for main(): supy, its SUEWSConfig and its
# CURRENT_SCHEMA_VERSION, run by the real inner script in a subprocess.
FAKE_PACKAGE = {
    "supy/__init__.py": f'__version__ = "{NEW_RELEASE}"\n',
    "supy/data_model/__init__.py": (
        "import json\n"
        "from pathlib import Path\n\n\n"
        "class SUEWSConfig:\n"
        "    @classmethod\n"
        "    def model_json_schema(cls):\n"
        "        path = Path(__file__).with_name('export.json')\n"
        "        return json.loads(path.read_text(encoding='utf-8'))\n"
    ),
    "supy/data_model/configuration/__init__.py": "",
    "supy/data_model/configuration/version.py": (
        f'CURRENT_SCHEMA_VERSION = "{NEW_LINEAGE}"\n'
    ),
}

CLOSABLE = {"type": "object", "properties": {"x": {"type": "number"}}}
UNCLOSABLE = {"properties": {"x": {"type": "number"}}}


def _fake_release(tmp_path: Path, monkeypatch, loose: dict) -> None:
    """Make main() --release install a fake package whose export is given.

    The stand-in interpreter runs with ``-S``, so no ``.pth`` file is read
    and an editable install of the real supy (whose import hook would
    otherwise take precedence) cannot shadow the fake package; the current
    environment's site-packages follow it on ``PYTHONPATH`` for pydantic.
    """
    site = tmp_path / "fake-site"
    for name, text in FAKE_PACKAGE.items():
        path = site / name
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text, encoding="utf-8")
    export = {
        "type": "object",
        "properties": {"loose": {"$ref": "#/$defs/Loose"}},
        "$defs": {"Loose": loose},
    }
    (site / "supy" / "data_model" / "export.json").write_text(
        json.dumps(export), encoding="utf-8"
    )
    paths = sysconfig.get_paths()
    search = ":".join(dict.fromkeys([str(site), paths["purelib"], paths["platlib"]]))
    python = tmp_path / "bin" / "python"
    python.parent.mkdir()
    python.write_text(
        f"#!/bin/sh\nPYTHONPATH='{search}' exec '{sys.executable}' -S \"$@\"\n",
        encoding="utf-8",
    )
    python.chmod(0o755)
    monkeypatch.setattr(
        freezer,
        "pypi_release",
        lambda version: {"files": [], "exclude_newer": "2026-12-01T00:00:00Z"},
    )
    monkeypatch.setattr(
        freezer,
        "install_release",
        lambda version, work, release: (
            python,
            {"filename": "supy-fake.whl", "sha256": "0" * 64},
        ),
    )


posix_only = pytest.mark.skipif(
    sys.platform == "win32", reason="the stand-in interpreter is a POSIX shell script"
)


@posix_only
def test_main_refuses_an_open_export_before_writing(
    isolated: Path, tmp_path: Path, monkeypatch, capsys
) -> None:
    _add_release()
    _write_index([NEW_RELEASE])
    before = _snapshot(isolated)
    _fake_release(tmp_path, monkeypatch, UNCLOSABLE)
    argv = ["--release", NEW_RELEASE, "--work-dir", str(tmp_path / "work")]
    assert freezer.main(argv) == 1
    err = capsys.readouterr().err
    assert "still open to other keys after closing: #/$defs/Loose" in err
    assert _snapshot(isolated) == before


@posix_only
def test_main_writes_the_leaf_and_drops_the_tag_from_pending(
    isolated: Path, tmp_path: Path, monkeypatch
) -> None:
    _add_release()
    _write_index([NEW_RELEASE])
    _fake_release(tmp_path, monkeypatch, CLOSABLE)
    argv = ["--release", NEW_RELEASE, "--work-dir", str(tmp_path / "work")]
    assert freezer.main(argv) == 0
    leaf = isolated / NEW_LINEAGE / NEW_RELEASE
    schema = json.loads((leaf / "schema.json").read_bytes())
    assert schema["additionalProperties"] is False
    assert schema["$defs"]["Loose"]["additionalProperties"] is False
    manifest = json.loads((leaf / "manifest.json").read_bytes())
    assert manifest["opened_before_closing"] == ["#", "Loose"]
    assert freezer.read_pending() == []
    assert freezer.check() == []
