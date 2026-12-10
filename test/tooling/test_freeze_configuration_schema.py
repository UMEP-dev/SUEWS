"""The configuration-schema freezer (gh#2733)."""

from __future__ import annotations

import hashlib
import importlib.util
import json
import os
from pathlib import Path
import re
import shutil
import sys
import sysconfig
import typing

from jsonschema import Draft7Validator, Draft201909Validator, Draft202012Validator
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
    lineages = freezer.release_lineages()
    assert lineages
    assert set(lineages) == set(freezer.CURRENT_SCHEMA_VERSIONS)
    assert set(lineages.values()) <= set(freezer.lineage_labels())
    for release in lineages:
        assert (RELEASE_SAMPLES / f"{release}.yml").is_file()


@pytest.mark.parametrize(
    "text",
    ["versions: [{tag\n", "versions:\n  - released: 2026\n"],
    ids=["yaml", "no tag"],
)
def test_an_unreadable_registry_is_a_fail_line(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch, capsys, text: str
) -> None:
    registry = tmp_path / "registry.yaml"
    registry.write_text(text, encoding="utf-8")
    monkeypatch.setattr(freezer, "REGISTRY", registry)
    assert freezer.main(["--check"]) == 1
    err = capsys.readouterr().err
    assert err.startswith("FAIL registry.yaml is not readable: ")
    assert err.count("\n") == 1


def test_a_missing_yaml_module_is_a_fail_line(
    monkeypatch: pytest.MonkeyPatch, capsys
) -> None:
    # A None entry in sys.modules makes `import yaml` raise ImportError.
    monkeypatch.setitem(sys.modules, "yaml", None)
    assert freezer.main(["--check"]) == 1
    assert capsys.readouterr().err == (
        "FAIL registry.yaml cannot be read: PyYAML is not installed\n"
    )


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


# An object schema with named properties, left open, to place in every form
# the walker's table handles.
OPEN = {"type": "object", "properties": {"a": {}}}


def _placements(keyword: str, form: str):
    """Yield ``(value, pointer suffix of OPEN)`` for each form of a keyword."""
    if form in ("schema", "schema|list"):
        yield OPEN, ""
    if form in ("list", "schema|list"):
        yield [{"type": "null"}, OPEN], "/1"
    if form == "map":
        yield {"n": OPEN}, "/n"
    if form == "dependencies":
        yield {"n": OPEN, "m": ["a"]}, "/n"


FORM_CASES = [
    pytest.param(keyword, value, suffix, id=f"{keyword}-{suffix or 'schema'}")
    for keyword, form in freezer.inner.SCHEMA_FORMS.items()
    for value, suffix in _placements(keyword, form)
]


def test_schema_form_table_covers_draft_07_and_2020_12() -> None:
    assert set(freezer.inner.SCHEMA_FORMS) >= {
        "additionalItems", "additionalProperties", "allOf", "anyOf", "contains",
        "definitions", "$defs", "dependencies", "dependentSchemas", "else", "if",
        "items", "not", "oneOf", "patternProperties", "prefixItems", "properties",
        "propertyNames", "then", "unevaluatedItems", "unevaluatedProperties",
    }  # fmt: skip


@pytest.mark.parametrize(("keyword", "value", "suffix"), FORM_CASES)
def test_guard_finds_and_closes_an_open_object_in_every_form(
    keyword: str, value, suffix: str
) -> None:
    node = {"type": "object", keyword: value}
    export = {**EXPORT, "$defs": {**EXPORT["$defs"], "Node": node}}
    pointer = f"#/$defs/Node/{keyword}{suffix}"
    if keyword in {*freezer.inner.NOT_CLOSABLE_UNDER, "oneOf"}:
        # Both export and checking refuse unsafe testing contexts.
        refused = freezer.inner.UnhandledSchemaForm
        with pytest.raises(refused, match=f"under {keyword},"):
            freezer.inner.unclosed_objects(export)
        with pytest.raises(refused, match=f"under {keyword},"):
            freezer.inner.close_schema(export)
        return
    assert pointer in freezer.inner.unclosed_objects(export)
    closed, opened = freezer.inner.close_schema(export)
    assert freezer.inner._def_name(pointer) in opened
    assert freezer.inner.unclosed_objects(closed) == []


@pytest.mark.parametrize(
    ("node", "pointer", "keyword"),
    [
        ({"not": OPEN}, "#/$defs/Node/not", "not"),
        ({"if": OPEN, "then": {}}, "#/$defs/Node/if", "if"),
        ({"contains": OPEN}, "#/$defs/Node/contains", "contains"),
        ({"propertyNames": OPEN}, "#/$defs/Node/propertyNames", "propertyNames"),
        # Anywhere below the keyword, not only directly under it.
        (
            {"not": {"anyOf": [{"type": "null"}, OPEN]}},
            "#/$defs/Node/not/anyOf/1",
            "not",
        ),
        ({"if": {"properties": {"x": OPEN}}}, "#/$defs/Node/if", "if"),
        # Closed already: refused all the same.
        (
            {"not": {**OPEN, "additionalProperties": False}},
            "#/$defs/Node/not",
            "not",
        ),
    ],
)
def test_close_schema_refuses_an_object_below_a_testing_keyword(
    node, pointer: str, keyword: str
) -> None:
    # Closing it would make `not` accept more, or change what `if`,
    # `contains` or `propertyNames` selects.
    export = {**EXPORT, "$defs": {**EXPORT["$defs"], "Node": node}}
    message = f"{pointer} is an object schema with named properties under {keyword},"
    with pytest.raises(freezer.inner.UnhandledSchemaForm, match=re.escape(message)):
        freezer.inner.close_schema(export)


def test_close_schema_closes_properties_named_like_testing_keywords() -> None:
    node = {"type": "object", "properties": {"not": OPEN, "if": OPEN}}
    export = {**EXPORT, "$defs": {**EXPORT["$defs"], "Node": node}}
    closed, _ = freezer.inner.close_schema(export)
    properties = closed["$defs"]["Node"]["properties"]
    for name in ("not", "if"):
        assert properties[name]["additionalProperties"] is False


@pytest.mark.parametrize(
    ("schema", "instance"),
    [
        ({"items": [OPEN]}, [{"a": 1, "extra": 1}]),
    ],
    ids=["draft-07 items array"],
)
def test_closed_draft_07_forms_refuse_unknown_keys(schema, instance) -> None:
    assert Draft7Validator(schema).is_valid(instance)
    closed, _ = freezer.inner.close_schema(schema)
    assert not Draft7Validator(closed).is_valid(instance)


@pytest.mark.parametrize(
    ("node", "pointer"),
    [
        ({"items": 3}, "#/$defs/Node/items"),
        ({"not": []}, "#/$defs/Node/not"),
        ({"anyOf": [OPEN, 1]}, "#/$defs/Node/anyOf"),
        ({"properties": {"a": "x"}}, "#/$defs/Node/properties/a"),
        ({"dependencies": {"n": 3}}, "#/$defs/Node/dependencies/n"),
        ({"prefixItems": OPEN}, "#/$defs/Node/prefixItems"),
        # draft-07 takes one schema here, never an array (unlike items).
        ({"additionalItems": [OPEN]}, "#/$defs/Node/additionalItems"),
    ],
)
def test_walker_refuses_a_form_its_table_does_not_handle(node, pointer) -> None:
    export = {**EXPORT, "$defs": {**EXPORT["$defs"], "Node": node}}
    with pytest.raises(freezer.inner.UnhandledSchemaForm, match=re.escape(pointer)):
        freezer.inner.close_schema(export)
    with pytest.raises(freezer.inner.UnhandledSchemaForm, match=re.escape(pointer)):
        freezer.inner.unclosed_objects(export)


# ---------------------------------------------------------------------------
# check() and main() against an isolated copy of the artefacts
# ---------------------------------------------------------------------------

# A synthetic release newer than any real one, so the tests hold whatever
# the tree's own release list becomes.
NEW_RELEASE = "9999.1.1"
NEW_LINEAGE = "9999.1"
# A synthetic development label: a release branch collapses the tree's own
# .devN labels, so the tests cannot rely on finding one there.
DEV_LINEAGE = "9999.1.dev1"

# The registry the isolated freezer reads: tag -> schema_version or None.
REGISTRY: dict[str, str | None] = {}


@pytest.fixture
def isolated(tmp_path: Path, monkeypatch: pytest.MonkeyPatch) -> Path:
    """Point the freezer at a one-leaf copy of the artefacts and its own maps.

    The copy holds the newest frozen leaf only: every ``check()`` walks each
    leaf's schema, and the tests here exercise the rules around the leaves,
    not each release's content, which ``test_artefacts_are_consistent``
    checks on the real tree. ``ARTEFACTS`` and ``INDEX`` are both patched
    (``INDEX`` is derived from ``ARTEFACTS`` at import), and so are
    ``CURRENT_SCHEMA_VERSIONS``, the registry lookup (from which the release
    lineages derive) and the lineage labels, so nothing reads or writes the
    tree. The map and the registry hold the copied release (and the
    pre-schema exceptions) only and ``pending`` starts empty, so a release
    PR's own entries in the tree do not leak in.
    """
    copied = tmp_path / "artefacts"
    lineage, release = _newest_frozen(freezer.ARTEFACTS)
    shutil.copytree(freezer.ARTEFACTS / lineage / release, copied / lineage / release)
    release_lineage = {
        leaf.name: leaf.parent.name for leaf in copied.glob("*/*") if leaf.is_dir()
    }
    current = {
        release: freezer.CURRENT_SCHEMA_VERSIONS[release] for release in release_lineage
    }
    labels = [*freezer.lineage_labels(), NEW_LINEAGE, DEV_LINEAGE]
    monkeypatch.setattr(freezer, "ARTEFACTS", copied)
    monkeypatch.setattr(freezer, "INDEX", copied / "index.json")
    monkeypatch.setattr(freezer, "CURRENT_SCHEMA_VERSIONS", current)
    REGISTRY.clear()
    REGISTRY.update(dict.fromkeys(freezer.PRE_SCHEMA_RELEASES))
    REGISTRY.update(release_lineage)
    monkeypatch.setattr(freezer, "registry_entries", lambda: dict(REGISTRY))
    monkeypatch.setattr(freezer, "lineage_labels", lambda: list(labels))
    _write_index([])
    assert release_lineage == {release: lineage}
    return copied


def _add_release(tag: str = NEW_RELEASE, lineage: str = NEW_LINEAGE) -> None:
    """Add a release as a release PR does: registry and CURRENT_SCHEMA_VERSIONS."""
    REGISTRY[tag] = lineage
    freezer.CURRENT_SCHEMA_VERSIONS[tag] = lineage


def _write_index(pending: list[str]) -> None:
    freezer.INDEX.write_bytes(freezer.dump_json(freezer.build_index(pending)))


def _snapshot(root: Path) -> dict[str, bytes | None]:
    """Every file's bytes and every directory (as ``None``) under ``root``."""
    return {
        str(path.relative_to(root)): path.read_bytes() if path.is_file() else None
        for path in sorted(root.rglob("*"))
    }


def test_newest_release_orders_calver_and_hotfix_tags(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    releases = {"2026.6.5": "2026.5", "2026.10.2": "2026.10", "2026.9.30": "2026.9"}
    monkeypatch.setattr(freezer, "release_lineages", lambda: dict(releases))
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


def test_check_and_freeze_refuse_a_development_lineage(isolated: Path) -> None:
    dev = DEV_LINEAGE
    _add_release(NEW_RELEASE, dev)
    _write_index([NEW_RELEASE])
    assert freezer.check() == [
        f"release {NEW_RELEASE}: lineage label {dev!r} is a development label, "
        "not a released one (YYYY.M)"
    ]
    with pytest.raises(freezer.FreezeFailure, match="development labels"):
        freezer.release_lineage(NEW_RELEASE)


def test_publish_removes_a_temporary_file_whose_write_fails(
    isolated: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    lineage, release = _newest_frozen(isolated)
    target = isolated / lineage / release / "manifest.json"
    before = _snapshot(isolated)
    real_fdopen = os.fdopen

    class FailingStream:
        def __init__(self, handle, mode):
            self._stream = real_fdopen(handle, mode)

        def __enter__(self):
            return self

        def __exit__(self, *exc):
            self._stream.close()
            return False

        def write(self, data):
            raise OSError("simulated failure writing a temporary file")

    monkeypatch.setattr(freezer.os, "fdopen", FailingStream)
    with pytest.raises(freezer.FreezeFailure, match="artefacts left as they were"):
        freezer._publish_files({target: b"replacement"})
    assert _snapshot(isolated) == before


def test_publish_rolls_back_when_interrupted_between_renames(
    isolated: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    # The new leaf's files are renamed into place, then an interrupt arrives
    # before the index: the leaf and its directories go again, and the
    # interrupt is re-raised as it was.
    before = _snapshot(isolated)
    leaf = isolated / NEW_LINEAGE / NEW_RELEASE
    real_replace = os.replace

    def replace(src, dst):
        if Path(dst) == freezer.INDEX:
            raise KeyboardInterrupt
        return real_replace(src, dst)

    monkeypatch.setattr(freezer.os, "replace", replace)
    with pytest.raises(KeyboardInterrupt):
        freezer._publish_files({
            leaf / "schema.json": b"{}\n",
            leaf / "manifest.json": b"{}\n",
            freezer.INDEX: b"{}\n",
        })
    assert _snapshot(isolated) == before


@pytest.mark.parametrize(
    "when", ["after the rename", "before the rename"], ids=["after", "before"]
)
def test_publish_rolls_back_an_interrupt_at_either_side_of_a_rename(
    isolated: Path, monkeypatch: pytest.MonkeyPatch, when: str
) -> None:
    # An interrupt arrives during a rename, just after the file is in place
    # or just before: either way the tree is left as it was. After: a file
    # that existed must get its old bytes back. Before: a file that did not
    # exist must not be looked for. Both sit in directories that exist, so
    # removing new directories cannot tidy up for the rollback.
    before = _snapshot(isolated)
    lineage, release = _newest_frozen(isolated)
    leaf = isolated / lineage / release
    target = leaf / ("manifest.json" if when == "after the rename" else "new.json")
    real_replace = os.replace

    def replace(src, dst):
        if Path(dst) == target:
            if when == "after the rename":
                real_replace(src, dst)
            raise KeyboardInterrupt
        return real_replace(src, dst)

    monkeypatch.setattr(freezer.os, "replace", replace)
    with pytest.raises(KeyboardInterrupt):
        freezer._publish_files({target: b"{}\n", freezer.INDEX: b"{}\n"})
    assert _snapshot(isolated) == before


def test_publish_restores_the_old_bytes_of_a_replaced_file(
    isolated: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    # A file that existed is replaced, then the index rename fails: the file
    # gets its old bytes back (the other branch of the rollback removes a
    # file that did not exist).
    lineage, release = _newest_frozen(isolated)
    target = isolated / lineage / release / "manifest.json"
    before = _snapshot(isolated)
    real_replace = os.replace

    def replace(src, dst):
        if Path(dst) == freezer.INDEX:
            assert target.read_bytes() == b"replacement"
            raise OSError("simulated failure renaming the index")
        return real_replace(src, dst)

    monkeypatch.setattr(freezer.os, "replace", replace)
    with pytest.raises(freezer.FreezeFailure, match="artefacts left as they were"):
        freezer._publish_files({target: b"replacement", freezer.INDEX: b"{}\n"})
    assert _snapshot(isolated) == before


def test_install_refuses_a_wheel_whose_sha256_differs_from_pypi(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    # PyPI lists one digest, the download has another: refused before install.
    work = tmp_path / "work"
    python = work / f"venv-{NEW_RELEASE}" / "bin" / "python"
    python.parent.mkdir(parents=True)
    python.write_text("", encoding="utf-8")
    wheel = f"supy-{NEW_RELEASE}-cp312-abi3-manylinux_2_28_x86_64.whl"
    installs = []

    def run(command, **kwargs):
        if "install" in command:
            installs.append(command)
        stdout = "cp312-abi3-manylinux_2_28_x86_64\n"
        return freezer.subprocess.CompletedProcess(command, 0, stdout=stdout)

    class Download:
        def __enter__(self):
            return self

        def __exit__(self, *exc):
            return False

        def read(self):
            return b"not the published wheel"

    monkeypatch.setattr(freezer.subprocess, "run", run)
    monkeypatch.setattr(
        freezer.urllib.request, "urlopen", lambda url, timeout: Download()
    )
    release = {
        "files": [
            {
                "filename": wheel,
                "sha256": hashlib.sha256(b"the published wheel").hexdigest(),
                "upload_time": "2026-12-01T00:00:00Z",
                "url": f"https://files.example/{wheel}",
            }
        ],
        "exclude_newer": "2026-12-01T01:00:00Z",
    }
    with pytest.raises(freezer.FreezeFailure, match="sha256 does not match PyPI"):
        freezer.install_release(NEW_RELEASE, work, release)
    # Only the packaging helper was installed, never the wheel.
    assert all(str(work / "wheels" / wheel) not in c for c in installs)


@pytest.mark.parametrize("differ", ["bytes", "bases"])
def test_export_refuses_two_runs_that_differ(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch, differ: str
) -> None:
    runs = []

    def run(command, **kwargs):
        runs.append(command)
        schema = Path(command[command.index("--schema") + 1])
        out = Path(command[command.index("--out") + 1])
        schema.write_bytes(b'{"run":%d}\n' % (len(runs) if differ == "bytes" else 0))
        bases = {"A": [f"B{len(runs)}" if differ == "bases" else "B"]}
        out.write_text(json.dumps({"bases": bases}), encoding="utf-8")
        return freezer.subprocess.CompletedProcess(command, 0, stdout="", stderr="")

    monkeypatch.setattr(freezer.subprocess, "run", run)
    with pytest.raises(freezer.FreezeFailure, match=f"gave different {differ}"):
        freezer.export(tmp_path / "python")
    assert len(runs) == 2


@pytest.mark.parametrize(
    ("record", "message"),
    [
        (
            {"package_version": "9999.1.0", "current_schema_version": NEW_LINEAGE},
            "environment has supy 9999.1.0",
        ),
        (
            {"package_version": NEW_RELEASE, "current_schema_version": "0.1"},
            f"supy {NEW_RELEASE} carries CURRENT_SCHEMA_VERSION '0.1', "
            f"expected '{NEW_LINEAGE}'",
        ),
    ],
    ids=["package version", "CURRENT_SCHEMA_VERSION"],
)
def test_prepare_refuses_an_environment_that_is_not_the_release(
    isolated: Path, tmp_path: Path, monkeypatch, record: dict, message: str
) -> None:
    _add_release()
    monkeypatch.setattr(
        freezer,
        "pypi_release",
        lambda version: {"files": [], "exclude_newer": "2026-12-01T00:00:00Z"},
    )
    monkeypatch.setattr(
        freezer,
        "install_release",
        lambda version, work, release: (
            tmp_path / "python",
            {"filename": "supy-fake.whl", "sha256": "0" * 64},
        ),
    )
    monkeypatch.setattr(freezer, "export", lambda python: (b"{}\n", record))
    with pytest.raises(freezer.FreezeFailure, match=re.escape(message)):
        freezer.prepare_release(NEW_RELEASE, tmp_path / "work")


def test_check_fails_when_pending_holds_an_older_release(isolated: Path) -> None:
    _add_release()
    lineage, older = _newest_frozen(isolated)
    shutil.rmtree(isolated / lineage / older)
    _write_index([older, NEW_RELEASE])
    assert freezer.check() == [
        f"pending holds {older}, which is not the newest formal release ({NEW_RELEASE})"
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


def test_check_fails_for_a_registry_release_with_no_schema_version(
    isolated: Path,
) -> None:
    # A newer release in the registry with schema_version null, no leaf and
    # no pending entry: outside PRE_SCHEMA_RELEASES it must have a schema.
    REGISTRY[NEW_RELEASE] = None
    assert freezer.check() == [
        f"release {NEW_RELEASE} has no schema_version in registry.yaml; give it "
        "one, or list it in PRE_SCHEMA_RELEASES"
    ]


def test_check_fails_for_a_pending_release_missing_from_the_maps(
    isolated: Path,
) -> None:
    # A pending release whose lineage is unknown and which has no
    # CURRENT_SCHEMA_VERSIONS entry.
    REGISTRY[NEW_RELEASE] = "9998.1"
    _write_index([NEW_RELEASE])
    assert freezer.check() == [
        "registry.yaml and CURRENT_SCHEMA_VERSIONS name different formal "
        f"releases: ['{NEW_RELEASE}']",
        f"release {NEW_RELEASE}: lineage label '9998.1' is not in SCHEMA_VERSIONS",
        f"pending release {NEW_RELEASE} is not in CURRENT_SCHEMA_VERSIONS",
    ]


def test_check_fails_for_a_pending_tag_in_neither_map(isolated: Path) -> None:
    _, newest = _newest_frozen(isolated)
    _write_index([NEW_RELEASE])
    assert freezer.check() == [
        f"pending release {NEW_RELEASE} is not in registry.yaml or "
        "CURRENT_SCHEMA_VERSIONS",
        f"pending holds {NEW_RELEASE}, which is not the newest formal release "
        f"({newest})",
    ]


def test_check_fails_for_stale_pre_schema_exceptions(isolated: Path) -> None:
    del REGISTRY["2016a"]
    REGISTRY["2025.7.6"] = "2025.7"
    assert freezer.check() == [
        "pre-schema release 2016a (PRE_SCHEMA_RELEASES) is not in registry.yaml",
        "pre-schema release 2025.7.6 has schema_version '2025.7' in registry.yaml",
    ]


def test_check_reports_an_unhandled_form_in_a_leaf(isolated: Path) -> None:
    lineage, release = _newest_frozen(isolated)
    leaf = isolated / lineage / release
    schema = json.loads((leaf / "schema.json").read_bytes())
    schema["not"] = 3
    data = freezer.inner.canonical_bytes(schema)
    (leaf / "schema.json").write_bytes(data)
    manifest = json.loads((leaf / "manifest.json").read_bytes())
    manifest["files"]["schema.json"] = freezer.digest_bytes(data)
    (leaf / "manifest.json").write_bytes(freezer.dump_json(manifest))
    _write_index([])
    assert freezer.check() == [
        f"{lineage}/{release}/schema.json: #/not has a form the walker does not "
        "handle (int; expected schema)"
    ]


def _unsafe_branch_schema(keyword: str, referenced: bool) -> dict:
    """Return compositions whose naive closure reverses acceptance of a and b."""
    branch = {"type": "object", "properties": {"b": {}}, "required": ["b"]}
    definitions = {}
    if keyword == "oneOf":
        branch["properties"]["a"] = {}
        branch["required"] = ["a", "b"]
    if referenced:
        definitions = {"$defs": {"Alias": {"$ref": "#/$defs/Branch"}, "Branch": branch}}
        branch = {"$ref": "#/$defs/Alias"}
    parent = {"type": "object", "properties": {"a": {}}, "required": ["a"]}
    if keyword == "oneOf":
        if referenced:
            definitions["$defs"]["Parent"] = parent
            parent = {"$ref": "#/$defs/Parent"}
        return {**definitions, "oneOf": [parent, branch]}
    if keyword == "anyOf":
        return {**definitions, **parent, "anyOf": [branch]}
    return {**definitions, **parent, "if": keyword == "then", keyword: branch}


BRANCH_CASES = [
    pytest.param(
        keyword, referenced, id=f"{keyword}-{'ref-chain' if referenced else 'inline'}"
    )
    for keyword in ("oneOf", "anyOf", "then", "else")
    for referenced in (False, True)
]


@pytest.mark.parametrize(("keyword", "referenced"), BRANCH_CASES)
def test_branch_closure_changes_acceptance(keyword: str, referenced: bool) -> None:
    schema = _unsafe_branch_schema(keyword, referenced)
    instance = {"a": 1, "b": 2}
    # This deliberately models the old, unsafe closure to pin the semantic
    # counterexample independently of the new guard's diagnostic.
    closed = json.loads(json.dumps(schema))
    for node, _ in freezer.inner._walk(closed, "#"):
        if node.get("type") == "object" and "properties" in node:
            node["additionalProperties"] = False
    assert Draft7Validator(schema).is_valid(instance) is (keyword != "oneOf")
    assert Draft7Validator(closed).is_valid(instance) is (keyword == "oneOf")


UNSAFE_BRANCH_SCHEMAS = [
    pytest.param(
        _unsafe_branch_schema(keyword, referenced),
        "under oneOf,"
        if keyword == "oneOf"
        else f"unsafe object composition ({keyword})",
        id=f"{keyword}-{'ref-chain' if referenced else 'inline'}",
    )
    for keyword in ("oneOf", "anyOf", "then", "else")
    for referenced in (False, True)
]


def _unsafe_dependency_schema(keyword: str, referenced: bool, parent: bool) -> dict:
    """A dependency whose independent closure rejects a valid trigger key."""
    branch = {"type": "object", "properties": {"b": {}}, "required": ["b"]}
    schema = {}
    if referenced:
        schema["$defs"] = {"Alias": {"$ref": "#/$defs/Branch"}, "Branch": branch}
        branch = {"$ref": "#/$defs/Alias"}
    if parent:
        schema.update(type="object", properties={"a": {}}, required=["a"])
    schema[keyword] = {"a": branch}
    return schema


DEPENDENCY_CASES = [
    (keyword, referenced, parent)
    for keyword in ("dependencies", "dependentSchemas")
    for referenced in (False, True)
    for parent in (False, True)
]


@pytest.mark.parametrize(("keyword", "referenced", "parent"), DEPENDENCY_CASES)
def test_dependency_closure_changes_acceptance(keyword, referenced, parent) -> None:
    schema = _unsafe_dependency_schema(keyword, referenced, parent)
    closed = json.loads(json.dumps(schema))
    for node, _ in freezer.inner._walk(closed, "#"):
        if node.get("type") == "object" and "properties" in node:
            node["additionalProperties"] = False
    validators = (
        (Draft7Validator,)
        if keyword == "dependencies"
        else (Draft201909Validator, Draft202012Validator)
    )
    for validator in validators:
        assert validator(schema).is_valid({"a": 1, "b": 2})
        assert not validator(closed).is_valid({"a": 1, "b": 2})


def test_property_name_dependencies_remain_closable() -> None:
    schema = {
        "type": "object",
        "properties": {"a": {}, "b": {}},
        "dependencies": {"a": ["b"]},
    }
    closed, opened = freezer.inner.close_schema(schema)
    assert opened == ["#"]
    assert closed == {**schema, "additionalProperties": False}
    freezer.inner.validate_structure(closed)
    freezer.inner.require_closed(closed)
    validator = Draft7Validator(closed)
    assert validator.is_valid({"a": 1, "b": 2})
    assert not validator.is_valid({"a": 1})
    assert not validator.is_valid({"a": 1, "b": 2, "extra": 3})


UNSAFE_DEPENDENCY_SCHEMAS = [
    pytest.param(
        _unsafe_dependency_schema(keyword, referenced, parent),
        f"under {keyword},",
        id=f"{keyword}-ref-{referenced}-parent-{parent}",
    )
    for keyword, referenced, parent in DEPENDENCY_CASES
]


UNSAFE_SCHEMAS = [
    pytest.param(
        {
            "$defs": {"Open": OPEN},
            keyword: (
                {"a": {"$ref": "#/$defs/Open"}}
                if keyword in {"dependencies", "dependentSchemas"}
                else {"$ref": "#/$defs/Open"}
            ),
        },
        f"under {keyword},",
        id=f"{keyword}-ref",
    )
    for keyword in freezer.inner.NOT_CLOSABLE_UNDER
] + [
    pytest.param(
        {
            "$defs": {
                "Alias": {"$ref": "#/$defs/a~1b~0c"},
                "a/b~c": {**OPEN, "properties": {"next": {"$ref": "#/$defs/Alias"}}},
            },
            "not": {"$ref": "#/$defs/Alias"},
        },
        "under not,",
        id="not-ref-chain-cycle-escaped-pointer",
    ),
    pytest.param(
        {"allOf": [OPEN, {"type": "object", "properties": {"b": {}}}]},
        "unsafe object composition",
        id="allOf-separate-properties",
    ),
    pytest.param(
        {
            "$defs": {"A": OPEN, "B": {"$ref": "#/$defs/A"}},
            "allOf": [{"$ref": "#/$defs/B"}, {"properties": {"b": {}}}],
        },
        "unsafe object composition",
        id="allOf-ref-chain",
    ),
    pytest.param(
        {**OPEN, "$defs": {"A": OPEN}, "allOf": [{"$ref": "#/$defs/A"}]},
        "unsafe object composition",
        id="allOf-parent-properties",
    ),
    pytest.param(
        {"allOf": [{"allOf": [OPEN]}, {"properties": {"b": {}}}]},
        "unsafe object composition",
        id="nested-allOf",
    ),
]


@pytest.mark.parametrize(
    ("schema", "message"),
    UNSAFE_SCHEMAS + UNSAFE_BRANCH_SCHEMAS + UNSAFE_DEPENDENCY_SCHEMAS,
)
@pytest.mark.parametrize("already_closed", [False, True])
def test_closing_and_check_refuse_unsafe_structure(
    isolated: Path, schema, message: str, already_closed: bool, capsys
) -> None:
    schema = json.loads(json.dumps(schema))
    if already_closed:
        for node, _ in freezer.inner._walk(schema, "#"):
            if "properties" in node:
                node["additionalProperties"] = False
    for guard in (
        freezer.inner.close_schema,
        freezer.inner.validate_structure,
        freezer.inner.require_closed,
        freezer.inner.unclosed_objects,
    ):
        with pytest.raises(freezer.inner.UnhandledSchemaForm, match=re.escape(message)):
            guard(schema)
    lineage, release = _newest_frozen(isolated)
    leaf = isolated / lineage / release
    data = freezer.inner.canonical_bytes(schema)
    (leaf / "schema.json").write_bytes(data)
    manifest = json.loads((leaf / "manifest.json").read_bytes())
    manifest["files"]["schema.json"] = freezer.digest_bytes(data)
    (leaf / "manifest.json").write_bytes(freezer.dump_json(manifest))
    _write_index([])
    problems = freezer.check()
    assert len(problems) == 1
    assert message in problems[0]
    assert freezer.main(["--check"]) == 1
    assert capsys.readouterr().err == f"FAIL {problems[0]}\n"


def test_safe_recursive_ref_and_single_allOf_remain_closable() -> None:
    schema = {
        "$defs": {
            "Node": {
                "type": "object",
                "properties": {"next": {"$ref": "#/$defs/Node"}},
            },
            "Cycle": {"$ref": "#/$defs/Cycle"},
        },
        "allOf": [{"$ref": "#/$defs/Node"}],
        "not": {"$ref": "#/$defs/Cycle"},
    }
    closed, _ = freezer.inner.close_schema(schema)
    assert closed["$defs"]["Node"]["additionalProperties"] is False
    assert freezer.inner.unclosed_objects(closed) == []


@pytest.mark.parametrize("keyword", ["oneOf", "anyOf", "then", "else"])
def test_branch_ref_cycles_terminate(keyword: str) -> None:
    schema = {
        "$defs": {"Cycle": {"$ref": "#/$defs/Cycle"}},
        keyword: [{"$ref": "#/$defs/Cycle"}]
        if keyword in {"oneOf", "anyOf"}
        else {"$ref": "#/$defs/Cycle"},
    }
    if keyword != "oneOf":
        schema.update(OPEN)
    closed, _ = freezer.inner.close_schema(schema)
    assert freezer.inner.unclosed_objects(closed) == []


def test_scalar_oneOf_remains_closable() -> None:
    schema = {"oneOf": [{"type": "string"}, {"type": "number"}]}
    closed, opened = freezer.inner.close_schema(schema)
    assert closed == schema
    assert opened == []


def test_closing_committed_schemas_preserves_every_byte() -> None:
    for path in sorted(freezer.ARTEFACTS.rglob("schema.json")):
        data = path.read_bytes()
        closed, opened = freezer.inner.close_schema(json.loads(data))
        assert opened == []
        assert freezer.inner.unclosed_objects(closed) == []
        assert freezer.inner.canonical_bytes(closed) == data


@pytest.mark.parametrize(
    "manifest_bytes",
    [b"not json\n", b'{\n "label": "2026.5"\n}\n', b'{\n "files": []\n}\n'],
    ids=["not JSON", "no files", "files not an object"],
)
def test_check_reports_a_damaged_manifest_as_a_fail_line(
    isolated: Path, capsys, manifest_bytes: bytes
) -> None:
    lineage, release = _newest_frozen(isolated)
    (isolated / lineage / release / "manifest.json").write_bytes(manifest_bytes)
    _write_index([])
    problem = (
        f"{lineage}/{release}/manifest.json is not a JSON object with a "
        "schema.json digest under files"
    )
    # main() prints check()'s problems one per line, so this pins both.
    assert freezer.main(["--check"]) == 1
    assert capsys.readouterr().err == f"FAIL {problem}\n"


def test_check_reports_a_schema_that_is_not_json(isolated: Path) -> None:
    lineage, release = _newest_frozen(isolated)
    leaf = isolated / lineage / release
    (leaf / "schema.json").write_bytes(b"{\n")
    manifest = json.loads((leaf / "manifest.json").read_bytes())
    manifest["files"]["schema.json"] = freezer.digest_bytes(b"{\n")
    (leaf / "manifest.json").write_bytes(freezer.dump_json(manifest))
    _write_index([])
    assert freezer.check() == [f"{lineage}/{release}/schema.json is not a JSON object"]


def _newest_leaf(root: Path) -> tuple[str, str, Path]:
    lineage, release = _newest_frozen(root)
    return lineage, release, root / lineage / release


def test_check_reports_a_schema_whose_digest_differs_from_its_manifest(
    isolated: Path,
) -> None:
    lineage, release, leaf = _newest_leaf(isolated)
    schema = json.loads((leaf / "schema.json").read_bytes())
    schema["title"] = "edited after freezing"
    (leaf / "schema.json").write_bytes(freezer.inner.canonical_bytes(schema))
    assert freezer.check() == [f"{lineage}/{release}/schema.json: digest mismatch"]


@pytest.mark.parametrize("target", ["schema.json", "manifest.json", "index.json"])
def test_check_reports_a_file_that_is_not_canonical(
    isolated: Path, target: str
) -> None:
    # Same content, other bytes, every digest consistent with them.
    lineage, release, leaf = _newest_leaf(isolated)
    if target == "index.json":
        index = json.loads(freezer.INDEX.read_bytes())
        freezer.INDEX.write_bytes(json.dumps(index).encode("ascii"))
        expected = "artefacts/index.json is not in canonical form"
    else:
        manifest = json.loads((leaf / "manifest.json").read_bytes())
        if target == "schema.json":
            schema = json.loads((leaf / "schema.json").read_bytes())
            data = json.dumps(schema, indent=1, sort_keys=True).encode("ascii")
            (leaf / "schema.json").write_bytes(data)
            manifest["files"]["schema.json"] = freezer.digest_bytes(data)
            manifest_bytes = freezer.dump_json(manifest)
        else:
            manifest_bytes = json.dumps(manifest, sort_keys=True).encode("ascii")
        (leaf / "manifest.json").write_bytes(manifest_bytes)
        _write_index([])
        expected = f"{lineage}/{release}/{target} is not canonical"
    assert freezer.check() == [expected]


def test_check_reports_a_manifest_with_another_current_schema_version(
    isolated: Path,
) -> None:
    lineage, release, leaf = _newest_leaf(isolated)
    manifest = json.loads((leaf / "manifest.json").read_bytes())
    manifest["current_schema_version"] = "0.1"
    (leaf / "manifest.json").write_bytes(freezer.dump_json(manifest))
    _write_index([])
    expected = freezer.CURRENT_SCHEMA_VERSIONS[release]
    assert expected != "0.1"
    assert freezer.check() == [
        f"{lineage}/{release}: current_schema_version '0.1' is not {expected!r}"
    ]


@pytest.mark.parametrize("name", freezer.LEAF_FILES)
def test_check_reports_a_leaf_with_a_file_missing(isolated: Path, name: str) -> None:
    lineage, release, leaf = _newest_leaf(isolated)
    (leaf / name).unlink()
    _write_index([])
    assert freezer.check() == [f"{lineage}/{release}: missing {name}"]


def test_check_reports_a_leaf_for_a_release_not_in_the_registry(
    isolated: Path,
) -> None:
    _, _, leaf = _newest_leaf(isolated)
    shutil.copytree(leaf, isolated / NEW_LINEAGE / NEW_RELEASE)
    _write_index([])
    assert freezer.check() == [
        f"{NEW_LINEAGE}/{NEW_RELEASE} is not a formal release with that "
        "schema_version in registry.yaml"
    ]


def test_model_bases_keys_generic_parametrisations_by_class_name() -> None:
    pydantic = pytest.importorskip(
        "pydantic", reason="model_bases walks pydantic models"
    )
    T = typing.TypeVar("T")

    class Ref(pydantic.BaseModel, typing.Generic[T]):
        value: T

    class Section(pydantic.BaseModel):
        pass

    class Config(Section):
        a: Ref[float]
        b: list[Ref[int]] = []

    assert freezer.inner.model_bases(Config) == {
        "Config": ["Section"],
        "Ref[float]": ["Ref"],
        "Ref[int]": ["Ref"],
    }


def test_model_bases_refuses_two_models_with_one_class_name() -> None:
    pydantic = pytest.importorskip(
        "pydantic", reason="model_bases walks pydantic models"
    )

    def make():
        class Twin(pydantic.BaseModel):
            x: int = 0

        return Twin

    first, second = make(), make()

    class Config(pydantic.BaseModel):
        a: first | None = None
        b: list[second] = []

    with pytest.raises(ValueError, match="share a class name.*'Twin'"):
        freezer.inner.model_bases(Config)


def test_check_reports_a_malformed_bases_map(isolated: Path) -> None:
    lineage, release = _newest_frozen(isolated)
    leaf = isolated / lineage / release
    manifest = json.loads((leaf / "manifest.json").read_bytes())
    manifest["bases"] = {"Loose": "Section"}
    (leaf / "manifest.json").write_bytes(freezer.dump_json(manifest))
    _write_index([])
    assert freezer.check() == [
        f"{lineage}/{release}/manifest.json: bases is not a map of model "
        "name -> [base model names]"
    ]


@pytest.mark.parametrize(
    ("key", "value"), [("label", "2025.10"), ("release", "2025.10.15")]
)
def test_check_reports_a_manifest_that_names_another_leaf(
    isolated: Path, key: str, value: str
) -> None:
    # Self-consistent digests, but the manifest says it belongs elsewhere.
    lineage, release = _newest_frozen(isolated)
    leaf = isolated / lineage / release
    manifest = json.loads((leaf / "manifest.json").read_bytes())
    manifest[key] = value
    (leaf / "manifest.json").write_bytes(freezer.dump_json(manifest))
    _write_index([])
    expected = {"label": lineage, "release": release}[key]
    assert freezer.check() == [
        f"{lineage}/{release}/manifest.json: {key} is {value!r}, "
        f"not {expected!r} as its path says"
    ]


def test_check_fails_on_an_open_but_self_consistent_leaf(isolated: Path) -> None:
    lineage, release = _newest_frozen(isolated)
    leaf = isolated / lineage / release
    schema = json.loads((leaf / "schema.json").read_bytes())
    del schema["additionalProperties"]
    data = freezer.inner.canonical_bytes(schema)
    (leaf / "schema.json").write_bytes(data)
    manifest = json.loads((leaf / "manifest.json").read_bytes())
    manifest["files"]["schema.json"] = freezer.digest_bytes(data)
    (leaf / "manifest.json").write_bytes(freezer.dump_json(manifest))
    _write_index([])
    assert freezer.check() == [
        f"{lineage}/{release}/schema.json leaves 1 object schemas open, first #"
    ]


# A stand-in release package for main(): supy, its SUEWSConfig and its
# CURRENT_SCHEMA_VERSION, run by the real inner script in a subprocess.
FAKE_PACKAGE = {
    "supy/__init__.py": f'__version__ = "{NEW_RELEASE}"\n',
    "supy/data_model/__init__.py": (
        "import json\n"
        "from pathlib import Path\n\n"
        "from pydantic import BaseModel\n\n\n"
        "class Section(BaseModel):\n"
        "    pass\n\n\n"
        "class Loose(Section):\n"
        "    x: float = 0.0\n\n\n"
        "class Plain(BaseModel):\n"
        "    y: int = 0\n\n\n"
        "class SUEWSConfig(Section):\n"
        "    loose: Loose | None = None\n"
        "    plain: list[Plain] = []\n\n"
        "    @classmethod\n"
        "    def model_json_schema(cls, *args, **kwargs):\n"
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


def _fake_package(tmp_path: Path, loose: dict) -> Path:
    """Write a fake release package whose export is given; return its interpreter.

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
    python.parent.mkdir(exist_ok=True)
    python.write_text(
        f"#!/bin/sh\nPYTHONPATH='{search}' exec '{sys.executable}' -S \"$@\"\n",
        encoding="utf-8",
    )
    python.chmod(0o755)
    return python


def _fake_install(monkeypatch, python: Path) -> None:
    """Make main() --release take ``python`` as the release's environment."""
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


def _fake_release(tmp_path: Path, monkeypatch, loose: dict) -> None:
    """Make main() --release install and export a fake package (real subprocesses)."""
    _fake_install(monkeypatch, _fake_package(tmp_path, loose))


CHANGED = {**CLOSABLE, "title": "changed"}


@pytest.fixture(scope="module")
def exports(tmp_path_factory: pytest.TempPathFactory) -> dict[str, tuple]:
    """The real ``export()`` of the fake package, once per module and export.

    Each export spawns the inner script twice. The tests that use this
    fixture check what --release does with an export (comparison with a
    frozen leaf, publishing), not the export itself, which
    ``test_main_writes_the_leaf_and_drops_the_tag_from_pending`` and
    ``test_main_refuses_an_export_before_writing`` run for real.
    """
    return {
        name: freezer.export(_fake_package(tmp_path_factory.mktemp(name), loose))
        for name, loose in (("closable", CLOSABLE), ("changed", CHANGED))
    }


def _exported_release(tmp_path: Path, monkeypatch, result: tuple) -> None:
    """Make main() --release take ``result`` as the export of the fake package."""
    _fake_install(monkeypatch, tmp_path / "bin" / "python")
    schema_bytes, record = result
    monkeypatch.setattr(
        freezer, "export", lambda python: (schema_bytes, json.loads(json.dumps(record)))
    )


posix_only = pytest.mark.skipif(
    sys.platform == "win32", reason="the stand-in interpreter is a POSIX shell script"
)


def test_main_refuses_a_malformed_index_before_installing(
    isolated: Path, tmp_path: Path, monkeypatch, capsys
) -> None:
    _add_release()
    index = json.loads(freezer.INDEX.read_text(encoding="utf-8"))
    index["pending"] = [NEW_RELEASE, "not-a-tag"]
    freezer.INDEX.write_bytes(freezer.dump_json(index))
    before = _snapshot(isolated)

    def no_install(*args):
        pytest.fail("the index must be validated before anything is installed")

    monkeypatch.setattr(freezer, "pypi_release", no_install)
    argv = ["--release", NEW_RELEASE, "--work-dir", str(tmp_path / "work")]
    assert freezer.main(argv) == 1
    assert "not release tags: ['not-a-tag']" in capsys.readouterr().err
    assert _snapshot(isolated) == before


def test_main_refuses_a_broken_digest_pin_before_installing(
    isolated: Path, tmp_path: Path, monkeypatch, capsys
) -> None:
    # A valid pending list, but the index pins a manifest that is not on
    # disk: --release must stop before fetching a wheel, and must not
    # rebuild the index over the evidence.
    _add_release()
    index = freezer.build_index([NEW_RELEASE])
    lineage, release = _newest_frozen(isolated)
    index["lineages"][lineage][release] = "sha256:" + "0" * 64
    freezer.INDEX.write_bytes(freezer.dump_json(index))
    before = _snapshot(isolated)

    def no_install(*args):
        pytest.fail("the artefacts must be checked before anything is installed")

    monkeypatch.setattr(freezer, "pypi_release", no_install)
    argv = ["--release", NEW_RELEASE, "--work-dir", str(tmp_path / "work")]
    assert freezer.main(argv) == 1
    assert "does not match the leaves on disk" in capsys.readouterr().err
    assert _snapshot(isolated) == before


@posix_only
@pytest.mark.os_compat
@pytest.mark.parametrize(
    ("loose", "message"),
    [
        (UNCLOSABLE, "still open to other keys after closing: #/$defs/Loose"),
        (
            {**CLOSABLE, "items": 3},
            "#/$defs/Loose/items has a form the walker does not handle",
        ),
    ],
    ids=["open object", "unhandled form"],
)
def test_main_refuses_an_export_before_writing(
    isolated: Path, tmp_path: Path, monkeypatch, capsys, loose, message
) -> None:
    _add_release()
    _write_index([NEW_RELEASE])
    before = _snapshot(isolated)
    _fake_release(tmp_path, monkeypatch, loose)
    argv = ["--release", NEW_RELEASE, "--work-dir", str(tmp_path / "work")]
    assert freezer.main(argv) == 1
    assert message in capsys.readouterr().err
    assert _snapshot(isolated) == before


@posix_only
@pytest.mark.os_compat
def test_main_leaves_the_tree_unchanged_when_publishing_fails(
    isolated: Path, tmp_path: Path, monkeypatch, capsys, exports
) -> None:
    # The two leaf files are renamed into place, then the index rename fails:
    # the leaf must go again, with the directories it needed.
    _add_release()
    _write_index([NEW_RELEASE])
    before = _snapshot(isolated)
    _exported_release(tmp_path, monkeypatch, exports["closable"])
    real_replace = os.replace

    def replace(src, dst):
        if Path(dst) == freezer.INDEX:
            raise OSError("simulated failure renaming the index")
        return real_replace(src, dst)

    monkeypatch.setattr(freezer.os, "replace", replace)
    argv = ["--release", NEW_RELEASE, "--work-dir", str(tmp_path / "work")]
    assert freezer.main(argv) == 1
    assert "publishing failed, artefacts left as they were" in capsys.readouterr().err
    assert _snapshot(isolated) == before


@posix_only
@pytest.mark.os_compat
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
    # Reached through Optional and list annotations; Plain has no base model
    # other than BaseModel, so it is left out.
    assert manifest["bases"] == {"Loose": ["Section"], "SUEWSConfig": ["Section"]}
    assert freezer.read_pending() == []
    assert freezer.check() == []


@posix_only
@pytest.mark.os_compat
def test_release_refuses_to_change_a_frozen_release_without_force(
    isolated: Path, tmp_path: Path, monkeypatch, capsys, exports
) -> None:
    _add_release()
    _write_index([NEW_RELEASE])
    _exported_release(tmp_path, monkeypatch, exports["closable"])
    argv = ["--release", NEW_RELEASE, "--work-dir", str(tmp_path / "work")]
    assert freezer.main(argv) == 0
    frozen = _snapshot(isolated)
    capsys.readouterr()

    # The same export again: success, nothing written.
    assert freezer.main(argv) == 0
    assert f"unchanged {NEW_RELEASE}" in capsys.readouterr().out
    assert _snapshot(isolated) == frozen

    # A different export: refused, naming the files, unless --force.
    _exported_release(tmp_path, monkeypatch, exports["changed"])
    assert freezer.main(argv) == 1
    err = capsys.readouterr().err
    assert "is already frozen and the new export differs in schema.json, " in err
    assert "manifest.json" in err
    assert _snapshot(isolated) == frozen
    assert freezer.main([*argv, "--force"]) == 0
    schema = json.loads(
        (isolated / NEW_LINEAGE / NEW_RELEASE / "schema.json").read_bytes()
    )
    assert schema["$defs"]["Loose"]["title"] == "changed"
    assert freezer.check() == []


@posix_only
@pytest.mark.os_compat
@pytest.mark.parametrize("force", [False, True], ids=["plain", "force"])
@pytest.mark.parametrize("field", ["package", "python", "pydantic", "pydantic_core"])
def test_release_keeps_a_leaf_whose_environment_record_alone_differs(
    isolated: Path, tmp_path: Path, monkeypatch, capsys, exports, field, force
) -> None:
    # Another machine freezes the same release: same schema, but another
    # interpreter or pydantic, or another wheel for its platform with another
    # digest and cut-off. The leaf is kept as committed and the run
    # succeeds, with --force too.
    _add_release()
    _write_index([NEW_RELEASE])
    _exported_release(tmp_path, monkeypatch, exports["closable"])
    argv = ["--release", NEW_RELEASE, "--work-dir", str(tmp_path / "work")]
    assert freezer.main(argv) == 0
    frozen = _snapshot(isolated)
    capsys.readouterr()
    if field == "package":
        python = tmp_path / "bin" / "python"
        monkeypatch.setattr(
            freezer,
            "pypi_release",
            lambda version: {"files": [], "exclude_newer": "2026-12-02T00:00:00Z"},
        )
        monkeypatch.setattr(
            freezer,
            "install_release",
            lambda version, work, release: (
                python,
                {"filename": "supy-other-platform.whl", "sha256": "1" * 64},
            ),
        )
    else:
        schema_bytes, record = exports["closable"]
        assert record[field] != "0.0.0"
        other = (schema_bytes, {**record, field: "0.0.0"})
        _exported_release(tmp_path, monkeypatch, other)
    assert freezer.main([*argv, "--force"] if force else argv) == 0
    out = capsys.readouterr().out
    assert (
        f"unchanged {NEW_RELEASE} as {NEW_LINEAGE}/{NEW_RELEASE}: " in out
        and "the environment record in manifest.json differs and the committed "
        "one was kept"
        in out
    )
    assert _snapshot(isolated) == frozen


@posix_only
@pytest.mark.os_compat
def test_release_refuses_a_leaf_whose_manifest_differs_outside_the_environment(
    isolated: Path, tmp_path: Path, monkeypatch, capsys, exports
) -> None:
    # Same schema.json, but the committed manifest's bases differ from the
    # new export's: a field of the release, so it is refused, naming it.
    _add_release()
    _write_index([NEW_RELEASE])
    _exported_release(tmp_path, monkeypatch, exports["closable"])
    argv = ["--release", NEW_RELEASE, "--work-dir", str(tmp_path / "work")]
    assert freezer.main(argv) == 0
    path = isolated / NEW_LINEAGE / NEW_RELEASE / "manifest.json"
    manifest = json.loads(path.read_bytes())
    manifest["bases"] = {"Loose": ["Other"]}
    path.write_bytes(freezer.dump_json(manifest))
    _write_index([])
    assert freezer.check() == []
    frozen = _snapshot(isolated)
    capsys.readouterr()
    assert freezer.main(argv) == 1
    err = capsys.readouterr().err
    assert (
        "is already frozen and the new export differs in manifest.json (bases);" in err
    )
    assert "schema.json," not in err
    assert _snapshot(isolated) == frozen


def test_mark_pending_writes_the_canonical_index(isolated: Path, capsys) -> None:
    _add_release()
    assert freezer.main(["--mark-pending", NEW_RELEASE]) == 0
    assert freezer.INDEX.read_bytes() == freezer.dump_json(
        freezer.build_index([NEW_RELEASE])
    )
    assert freezer.read_pending() == [NEW_RELEASE]
    out = capsys.readouterr().out
    assert f"marked {NEW_RELEASE} pending" in out
    assert "frozen configuration schemas: OK" in out
    marked = _snapshot(isolated)
    assert freezer.main(["--mark-pending", NEW_RELEASE]) == 0
    assert "already pending" in capsys.readouterr().out
    assert _snapshot(isolated) == marked


def test_mark_pending_reports_what_the_release_pr_still_lacks(
    isolated: Path, capsys
) -> None:
    # The registry entry is there but CURRENT_SCHEMA_VERSIONS is not: the tag
    # is marked, and the check that follows names what is missing.
    REGISTRY[NEW_RELEASE] = NEW_LINEAGE
    assert freezer.main(["--mark-pending", NEW_RELEASE]) == 1
    assert freezer.read_pending() == [NEW_RELEASE]
    err = capsys.readouterr().err
    assert (
        f"FAIL pending release {NEW_RELEASE} is not in CURRENT_SCHEMA_VERSIONS" in err
    )


@pytest.mark.parametrize("case", ["frozen", "not a tag", "index out of step"])
def test_mark_pending_refuses(isolated: Path, capsys, case: str) -> None:
    _add_release()
    lineage, newest = _newest_frozen(isolated)
    tag, message = NEW_RELEASE, ""
    if case == "frozen":
        tag, message = newest, f"{newest} already has an artefact ({lineage}/{newest})"
    elif case == "not a tag":
        tag, message = "2026.12", "'2026.12' is not a release tag"
    else:
        index = freezer.build_index([])
        index["lineages"][lineage][newest] = "sha256:" + "0" * 64
        freezer.INDEX.write_bytes(freezer.dump_json(index))
        message = "does not match the leaves on disk; fix it first"
    before = _snapshot(isolated)
    assert freezer.main(["--mark-pending", tag]) == 1
    err = capsys.readouterr().err
    assert err.startswith("FAIL ")
    assert message in err
    assert err.count("\n") == 1
    assert _snapshot(isolated) == before


def test_release_reports_pypi_refusal_as_one_fail_line(
    isolated: Path, tmp_path: Path, monkeypatch, capsys
) -> None:
    # Step 8 run before the wheel is on PyPI: one FAIL line, no traceback.
    _add_release()
    _write_index([NEW_RELEASE])
    before = _snapshot(isolated)

    def not_found(url, timeout):
        raise freezer.urllib.error.HTTPError(url, 404, "Not Found", None, None)

    monkeypatch.setattr(freezer.urllib.request, "urlopen", not_found)
    argv = ["--release", NEW_RELEASE, "--work-dir", str(tmp_path / "work")]
    assert freezer.main(argv) == 1
    err = capsys.readouterr().err
    assert err.startswith(f"FAIL supy {NEW_RELEASE} on PyPI")
    assert "answered HTTP 404" in err
    assert err.count("\n") == 1
    assert _snapshot(isolated) == before


@pytest.mark.parametrize(
    ("error", "message"),
    [
        (FileNotFoundError("uv"), "FAIL uv is not on PATH"),
        (
            freezer.subprocess.CalledProcessError(2, ["uv", "venv"]),
            "FAIL uv venv --quiet ... failed with exit status 2",
        ),
    ],
    ids=["uv missing", "uv fails"],
)
def test_release_reports_a_uv_failure_as_one_fail_line(
    isolated: Path, tmp_path: Path, monkeypatch, capsys, error, message
) -> None:
    _add_release()
    _write_index([NEW_RELEASE])
    monkeypatch.setattr(
        freezer,
        "pypi_release",
        lambda version: {"files": [], "exclude_newer": "2026-12-01T00:00:00Z"},
    )

    def run(command, **kwargs):
        raise error

    monkeypatch.setattr(freezer.subprocess, "run", run)
    argv = ["--release", NEW_RELEASE, "--work-dir", str(tmp_path / "work")]
    assert freezer.main(argv) == 1
    assert capsys.readouterr().err == message + "\n"


def test_force_needs_release(capsys) -> None:
    with pytest.raises(SystemExit) as caught:
        freezer.main(["--check", "--force"])
    assert caught.value.code == 2
    assert "--force applies to --release only" in capsys.readouterr().err
