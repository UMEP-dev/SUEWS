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


def test_encoded_leading_slash_validates_instances():
    schema = {"$defs": {"A": {"type": "integer"}}, "$ref": "#%2F$defs%2FA"}
    forms = {"properties": {}, "exclusive": {}, "alternatives": {}, "bookkeeping": {}}
    freezer._check_local_refs(schema)
    assembled = freezer.frozen_schema.assemble_input_schema(schema, forms)
    freezer._check_local_refs(assembled)
    validator = Draft202012Validator(assembled)
    assert validator.is_valid(1)
    assert not validator.is_valid("1")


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

# The source record the fake releases are frozen with; release_source itself
# is tested against a temporary git repository at the end.
FAKE_SOURCE = {"commit": "a" * 40, "evidence": "wheel-commit-hash"}


def _stub_release_source(
    wheel, source_commit=None, committed=None, force=False, base_ref=None, **_
):
    """Stand in for release_source: the committed record, else FAKE_SOURCE."""
    return dict(committed or FAKE_SOURCE)


# The registry the isolated freezer reads: tag -> schema_version or None.
REGISTRY: dict[str, str | None] = {}


@pytest.fixture
def isolated(tmp_path: Path, monkeypatch: pytest.MonkeyPatch) -> Path:
    """Keep the newest manifest but use a tiny closed schema for mutations.

    The tree integrity tests cover every real schema and supplement.
    ``ARTEFACTS`` and ``INDEX`` are both patched
    (``INDEX`` is derived from ``ARTEFACTS`` at import), and so are
    ``CURRENT_SCHEMA_VERSIONS``, the registry lookup (from which the release
    lineages derive) and the lineage labels, so nothing reads or writes the
    tree. The map and the registry hold the copied release (and the
    pre-schema exceptions) only and ``pending`` starts empty, so a release
    PR's own entries in the tree do not leak in.
    """
    copied = tmp_path / "artefacts"
    lineage, release = _newest_frozen(freezer.ARTEFACTS)
    leaf = copied / lineage / release
    leaf.mkdir(parents=True)
    shutil.copyfile(
        freezer.ARTEFACTS / lineage / release / "manifest.json", leaf / "manifest.json"
    )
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
    # Retain both the overwritten field and June's non-schema default target.
    default = {"DOI": "test doi", "ID": "test id", "desc": None}
    _replace_isolated_schema(copied, {
        "title": "SUEWSConfig",
        "type": "object",
        "additionalProperties": False,
        "properties": {"physics": {"$ref": "#/$defs/ModelPhysics"}},
        "$defs": {
            "ModelPhysics": {
                "type": "object",
                "additionalProperties": False,
                "properties": {"stebbs": {"type": "boolean"}},
            },
            "Conductance": {
                "type": "object",
                "additionalProperties": False,
                "properties": {"ref": {"default": default}},
            },
        },
    })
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
    monkeypatch.setattr(freezer, "release_source", _stub_release_source)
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
    _replace_isolated_schema(isolated, schema)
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
    # The standalone supplement check also needs the manifest digest.
    assert freezer.main(["--check"]) == 1
    assert capsys.readouterr().err == (
        f"FAIL {problem}\n"
        f"FAIL input_forms/{release}.json: missing or invalid schema.json digest in manifest.json\n"
    )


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
    """Make main() --release take ``python`` as the release's environment.

    The fake wheel is not a file, so its source record is given too.
    """
    monkeypatch.setattr(freezer, "release_source", _stub_release_source)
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
    assert manifest["source"] == FAKE_SOURCE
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


# ---------------------------------------------------------------------------
# The source record, --reexport and --append-only
# ---------------------------------------------------------------------------


@pytest.mark.parametrize(
    ("source", "problem"),
    [
        (None, "no source (the commit the schema is exported from)"),
        (
            {"commit": "a" * 40},
            "source is not an object with exactly commit and evidence",
        ),
        (
            {"commit": "a" * 12, "evidence": "wheel-commit-hash"},
            f"source commit {'a' * 12!r} is not a full 40-character SHA",
        ),
        (
            {"commit": "A" * 40, "evidence": "wheel-commit-hash"},
            f"source commit {'A' * 40!r} is not a full 40-character SHA",
        ),
        (
            {"commit": "a" * 40, "evidence": "tag"},
            "source evidence 'tag' is not one of wheel-commit-hash, "
            "release-build-run, wheel-build-time, sources-match-wheel",
        ),
    ],
    ids=["missing", "no evidence", "short", "upper case", "unknown evidence"],
)
def test_check_reports_a_bad_source_record(isolated: Path, source, problem) -> None:
    lineage, release, leaf = _newest_leaf(isolated)
    manifest = json.loads((leaf / "manifest.json").read_bytes())
    if source is None:
        del manifest["source"]
    else:
        manifest["source"] = source
    (leaf / "manifest.json").write_bytes(freezer.dump_json(manifest))
    _write_index([])
    assert freezer.check() == [f"{lineage}/{release}/manifest.json: {problem}"]


# The commit date of the repo fixture's commit, and the build time of the
# wheels the release-source tests write: twelve hours after it.
BASE_DATE = "2026-01-01T00:00:00Z"
BUILT = (2026, 1, 1, 12, 0, 0)


def _git(repo: Path, *args: str, date: str | None = None) -> str:
    """Run git in ``repo`` free of the caller's repository and identity.

    ``date`` (ISO 8601) is the author and committer date of a commit made.
    """
    env = {k: v for k, v in os.environ.items() if not k.startswith("GIT_")}
    env.update(GIT_CONFIG_GLOBAL=os.devnull, GIT_CONFIG_NOSYSTEM="1")
    if date is not None:
        env.update(GIT_AUTHOR_DATE=date, GIT_COMMITTER_DATE=date)
    command = ["git", "-C", str(repo), "-c", "user.name=t", "-c", "user.email=t@t"]
    command += ["-c", "commit.gpgsign=false", *args]
    return freezer.subprocess.run(
        command, check=True, capture_output=True, text=True, env=env
    ).stdout.strip()


def _commit(repo: Path, message: str, date: str = BASE_DATE) -> str:
    _git(repo, "add", "-A")
    _git(repo, "commit", "-q", "--allow-empty", "-m", message, date=date)
    return _git(repo, "rev-parse", "HEAD")


# A frozen leaf at the base of the append-only tests, and the source tree
# the release-source and re-export tests archive.
BASE_MANIFEST = {"files": {"schema.json": freezer.digest_bytes(b"{}\n")}, "release": "2026.1.1"}
SOURCE_FILES = {"src/supy/data_model/model.py": b"X = 1\n", "src/supy/a.json": b"{}\n"}


@pytest.fixture
def repo(tmp_path: Path, monkeypatch: pytest.MonkeyPatch) -> tuple[Path, str]:
    """A git repository holding one leaf and a source tree; return it and its commit.

    The freezer's ``REPO``, ``ARTEFACTS`` and ``INDEX`` point into it. The
    index lists the leaf and has ``2026.2.1`` pending.
    """
    for name in ("GIT_DIR", "GIT_WORK_TREE", "GIT_INDEX_FILE"):
        monkeypatch.delenv(name, raising=False)
    root = tmp_path / "repo"
    _git(tmp_path, "init", "-q", str(root))
    artefacts = root / "art"
    leaf = artefacts / "2026.1" / "2026.1.1"
    leaf.mkdir(parents=True)
    (leaf / "schema.json").write_bytes(b"{}\n")
    (leaf / "manifest.json").write_bytes(freezer.dump_json(BASE_MANIFEST))
    index = {"lineages": {"2026.1": {"2026.1.1": "sha256:0"}}, "pending": ["2026.2.1"]}
    (artefacts / "index.json").write_bytes(freezer.dump_json(index))
    for name, data in SOURCE_FILES.items():
        (root / name).parent.mkdir(parents=True, exist_ok=True)
        (root / name).write_bytes(data)
    commit = _commit(root, "base")
    monkeypatch.setattr(freezer, "REPO", root)
    monkeypatch.setattr(freezer, "ARTEFACTS", artefacts)
    monkeypatch.setattr(freezer, "INDEX", artefacts / "index.json")
    return root, commit


def _edit_json(path: Path, edit) -> None:
    data = json.loads(path.read_bytes())
    edit(data)
    path.write_bytes(freezer.dump_json(data))


def _freeze_new_leaf(artefacts: Path) -> None:
    """Add the pending release's leaf and move it from pending to the index."""
    leaf = artefacts / "2026.2" / "2026.2.1"
    leaf.mkdir(parents=True)
    (leaf / "schema.json").write_bytes(APPENDED_BYTES)
    (leaf / "manifest.json").write_bytes(b"{}\n")

    def edit(index):
        index["lineages"]["2026.2"] = {"2026.2.1": "sha256:1"}
        index["pending"].remove("2026.2.1")

    _edit_json(artefacts / "index.json", edit)


def test_append_only_accepts_additions(repo, capsys) -> None:
    _, base = repo
    artefacts = freezer.ARTEFACTS
    _write_base_forms()
    assert freezer.append_only_problems(base) == []
    # A release PR marks a newer tag pending; the freeze PR adds its leaf and
    # drops it from pending.
    _edit_json(artefacts / "index.json", lambda i: i["pending"].append("2026.3.1"))
    _append_supplement()
    assert freezer.main(["--append-only", base]) == 0
    assert "unchanged since" in capsys.readouterr().out


def _change_schema(artefacts: Path) -> None:
    (artefacts / "2026.1" / "2026.1.1" / "schema.json").write_bytes(b"{ }\n")


def _remove_manifest(artefacts: Path) -> None:
    (artefacts / "2026.1" / "2026.1.1" / "manifest.json").unlink()


def _add_source(artefacts: Path) -> None:
    # Even a record the base lacks: a manifest never changes in any byte.
    _edit_json(
        artefacts / "2026.1" / "2026.1.1" / "manifest.json",
        lambda m: m.update(source=FAKE_SOURCE),
    )


def _drop_leaf_from_index(artefacts: Path) -> None:
    _edit_json(artefacts / "index.json", lambda i: i["lineages"].pop("2026.1"))


def _drop_pending(artefacts: Path) -> None:
    _edit_json(artefacts / "index.json", lambda i: i.update(pending=[]))


@pytest.mark.parametrize(
    ("edit", "problem"),
    [
        (_change_schema, "2026.1/2026.1.1/schema.json differs from {base}"),
        (_remove_manifest, "2026.1/2026.1.1/manifest.json is at {base} but is gone"),
        (_add_source, "2026.1/2026.1.1/manifest.json differs from {base}"),
        (
            _drop_leaf_from_index,
            "index.json no longer lists 2026.1/2026.1.1, which it lists at {base}",
        ),
        (
            _drop_pending,
            "index.json drops 2026.2.1 from pending, but no leaf for 2026.2.1 is added",
        ),
    ],
    ids=["schema", "vanished", "manifest gains source", "index leaf", "pending"],
)
def test_append_only_refuses_a_change_to_the_base(repo, edit, problem) -> None:
    _, base = repo
    edit(freezer.ARTEFACTS)
    problems = freezer.append_only_problems(base)
    assert len(problems) == 2
    assert problems[0] == "input_forms/index.json is missing"
    assert problems[1].startswith(problem.format(base=base))


def _rename_base_lineage(
    artefacts: Path, *, old_lineage: str = "2026.1", release: str = "2026.1.1", new_lineage: str = "2025.11"
) -> Path:
    """Perform a pure 1-to-1 lineage directory rename of old_lineage/release."""
    old_leaf = artefacts / old_lineage / release
    new_leaf = artefacts / new_lineage / release
    new_leaf.parent.mkdir(parents=True, exist_ok=True)
    shutil.move(str(old_leaf), str(new_leaf))
    if not any((artefacts / old_lineage).iterdir()):
        (artefacts / old_lineage).rmdir()
    manifest_path = new_leaf / "manifest.json"
    manifest = json.loads(manifest_path.read_bytes())
    manifest["label"] = new_lineage
    new_manifest_bytes = freezer.dump_json(manifest)
    manifest_path.write_bytes(new_manifest_bytes)
    new_digest = freezer.digest_bytes(new_manifest_bytes)

    def edit_index(index):
        del index["lineages"][old_lineage]
        index["lineages"][new_lineage] = {release: new_digest}

    _edit_json(artefacts / "index.json", edit_index)
    return new_leaf


def test_append_only_accepts_pure_lineage_rename(repo, capsys) -> None:
    root, _ = repo
    manifest_path = freezer.ARTEFACTS / "2026.1" / "2026.1.1" / "manifest.json"
    _edit_json(manifest_path, lambda m: m.update(label="2026.1"))
    real_digest = freezer.digest_bytes(manifest_path.read_bytes())
    _edit_json(
        freezer.ARTEFACTS / "index.json",
        lambda i: i["lineages"]["2026.1"].update({"2026.1.1": real_digest}),
    )
    base = _with_input_forms(root)
    _rename_base_lineage(freezer.ARTEFACTS)
    assert freezer.append_only_problems(base) == []
    assert freezer.main(["--append-only", base]) == 0
    assert "unchanged since" in capsys.readouterr().out


@pytest.mark.parametrize(
    ("damage", "expected"),
    [
        ("schema_bytes", "must keep identical bytes"),
        ("manifest_field", "changes fields other than 'label'"),
        ("manifest_label", "expected '2025.11'"),
        ("manifest_noncanonical", "not canonical JSON"),
        ("index_digest", "does not match"),
        ("old_left_behind", "still exists alongside renamed"),
    ],
)
def test_append_only_refuses_impure_lineage_rename(repo, damage, expected) -> None:
    root, _ = repo
    base = _with_input_forms(root)
    new_leaf = _rename_base_lineage(freezer.ARTEFACTS)
    if damage == "schema_bytes":
        (new_leaf / "schema.json").write_bytes(b"{ }\n")
    elif damage == "manifest_field":
        _edit_json(
            new_leaf / "manifest.json",
            lambda m: m.update(current_schema_version="changed"),
        )
        new_digest = freezer.digest_bytes((new_leaf / "manifest.json").read_bytes())
        _edit_json(
            freezer.ARTEFACTS / "index.json",
            lambda i: i["lineages"]["2025.11"].update({"2026.1.1": new_digest}),
        )
    elif damage == "manifest_label":
        _edit_json(
            new_leaf / "manifest.json",
            lambda m: m.update(label="2026.1"),
        )
    elif damage == "manifest_noncanonical":
        manifest = json.loads((new_leaf / "manifest.json").read_bytes())
        raw = json.dumps(manifest, indent=2).encode("ascii")
        (new_leaf / "manifest.json").write_bytes(raw)
        new_digest = freezer.digest_bytes(raw)
        _edit_json(
            freezer.ARTEFACTS / "index.json",
            lambda i: i["lineages"]["2025.11"].update({"2026.1.1": new_digest}),
        )
    elif damage == "index_digest":
        _edit_json(
            freezer.ARTEFACTS / "index.json",
            lambda i: i["lineages"]["2025.11"].update({"2026.1.1": "sha256:" + "0" * 64}),
        )
    elif damage == "old_left_behind":
        (freezer.ARTEFACTS / "2026.1" / "2026.1.1").mkdir(parents=True)
    problems = freezer.append_only_problems(base)
    assert any(expected in p for p in problems), problems


def test_append_only_refuses_merging_lineage_into_existing_lineage(repo) -> None:
    root, _ = repo
    artefacts = freezer.ARTEFACTS
    _write_base_forms()
    # Add a second existing lineage 2026.2/2026.2.1 before cutting the base commit.
    _append_supplement()
    base = _commit(root, "two lineages")
    # Attempt to move 2026.2/2026.2.1 into existing lineage 2026.1 (merge).
    old_leaf = artefacts / "2026.2" / "2026.2.1"
    merged_leaf = artefacts / "2026.1" / "2026.2.1"
    shutil.move(str(old_leaf), str(merged_leaf))
    (artefacts / "2026.2").rmdir()
    manifest_path = merged_leaf / "manifest.json"
    manifest = json.loads(manifest_path.read_bytes())
    manifest["label"] = "2026.1"
    new_manifest_bytes = freezer.dump_json(manifest)
    manifest_path.write_bytes(new_manifest_bytes)
    new_digest = freezer.digest_bytes(new_manifest_bytes)

    def edit_index(index):
        del index["lineages"]["2026.2"]
        index["lineages"]["2026.1"]["2026.2.1"] = new_digest

    _edit_json(artefacts / "index.json", edit_index)
    problems = freezer.append_only_problems(base)
    assert any("no longer lists 2026.2/2026.2.1" in p for p in problems), problems


def test_append_only_refuses_splitting_multi_release_lineage(repo) -> None:
    root, _ = repo
    artefacts = freezer.ARTEFACTS
    _write_base_forms()
    # Place a second release 2026.1.2 inside existing lineage 2026.1 before base commit.
    leaf2 = artefacts / "2026.1" / "2026.1.2"
    leaf2.mkdir(parents=True)
    (leaf2 / "schema.json").write_bytes(APPENDED_BYTES)
    m2 = dict(BASE_MANIFEST, release="2026.1.2", label="2026.1", files={"schema.json": freezer.digest_bytes(APPENDED_BYTES)})
    m2_bytes = freezer.dump_json(m2)
    (leaf2 / "manifest.json").write_bytes(m2_bytes)
    _edit_json(
        artefacts / "index.json",
        lambda i: i["lineages"]["2026.1"].update({"2026.1.2": freezer.digest_bytes(m2_bytes)}),
    )
    forms = artefacts / "input_forms"
    sup2 = freezer.dump_json({**APPENDED_FORMS, "release": "2026.1.2", "schema_sha256": m2["files"]["schema.json"]})
    (forms / "2026.1.2.json").write_bytes(sup2)
    _edit_json(forms / "index.json", lambda i: i.update({"2026.1.2": freezer.digest_bytes(sup2)}))
    base = _commit(root, "multi-release lineage")

    # Attempt to split 2026.1 into two new lineages 2025.10 and 2025.11.
    for rel, dest_lin in (("2026.1.1", "2025.10"), ("2026.1.2", "2025.11")):
        src = artefacts / "2026.1" / rel
        dst = artefacts / dest_lin / rel
        dst.parent.mkdir(parents=True, exist_ok=True)
        shutil.move(str(src), str(dst))
        mp = dst / "manifest.json"
        m = json.loads(mp.read_bytes())
        m["label"] = dest_lin
        mb = freezer.dump_json(m)
        mp.write_bytes(mb)
        _edit_json(
            artefacts / "index.json",
            lambda i, dl=dest_lin, r=rel, d=freezer.digest_bytes(mb): i["lineages"].setdefault(dl, {}).update({r: d}),
        )
    (artefacts / "2026.1").rmdir()
    _edit_json(artefacts / "index.json", lambda i: i["lineages"].pop("2026.1"))
    problems = freezer.append_only_problems(base)
    assert any("no longer lists 2026.1/2026.1.1" in p for p in problems), problems
    assert any("no longer lists 2026.1/2026.1.2" in p for p in problems), problems


def _write_base_forms() -> None:
    forms = freezer.ARTEFACTS / "input_forms"
    forms.mkdir()
    data = freezer.dump_json({
        **APPENDED_FORMS,
        "release": "2026.1.1",
        "schema_sha256": BASE_MANIFEST["files"]["schema.json"],
    })
    (forms / "2026.1.1.json").write_bytes(data)
    index = {"2026.1.1": freezer.digest_bytes(data)}
    (forms / "index.json").write_bytes(freezer.dump_json(index))


def _with_input_forms(root: Path) -> str:
    """Record one release supplement digest at a new base commit."""
    _write_base_forms()
    return _commit(root, "input forms")


@pytest.mark.parametrize(
    ("damage", "message"),
    [
        ("absent", "input_forms/index.json is missing"),
        ("empty", "has no entry for frozen release 2026.1.1"),
        ("unlisted", "has no entry for frozen release 2026.2.1"),
        ("missing", "input_forms/2026.2.1.json is missing"),
    ],
)
def test_r8_standalone_append_only_coverage(repo, capsys, damage, message):
    root, base = repo
    if damage == "empty":
        forms = freezer.ARTEFACTS / "input_forms"
        forms.mkdir()
        (forms / "index.json").write_bytes(b"{}")
    elif damage in {"unlisted", "missing"}:
        base = _with_input_forms(root)
        if damage == "unlisted":
            _freeze_new_leaf(freezer.ARTEFACTS)
        else:
            _append_supplement().unlink()
    assert freezer.main(["--append-only", base]) == 1
    assert message in capsys.readouterr().err


APPENDED_BYTES = freezer.dump_json({"$defs": {"ModelPhysics": {"properties": {}}}})
APPENDED_SCHEMA = freezer.digest_bytes(APPENDED_BYTES)
APPENDED_FORMS = {
    "release": "2026.2.1",
    "schema_sha256": APPENDED_SCHEMA,
    "rules": {"version": 1, "inventory": {}, "enums": {}, "profiles": {},
              "timezone": None, "nonnull": {}, "folds": {}},
    "properties": {},
    "exclusive": {},
    "alternatives": {},
    "bookkeeping": {},
}


def _append_supplement(supplement: bytes | None = None, digest: str | None = None):
    """Freeze 2026.2.1 and list its supplement; return the supplement path."""
    _freeze_new_leaf(freezer.ARTEFACTS)
    manifest = {"files": {"schema.json": APPENDED_SCHEMA}, "release": "2026.2.1"}
    leaf = freezer.ARTEFACTS / "2026.2" / "2026.2.1"
    (leaf / "manifest.json").write_bytes(freezer.dump_json(manifest))
    forms = freezer.ARTEFACTS / "input_forms"
    forms.mkdir(exist_ok=True)
    if supplement is None:
        supplement = freezer.dump_json(APPENDED_FORMS)
    path = forms / "2026.2.1.json"
    path.write_bytes(supplement)
    entry = {"2026.2.1": digest or freezer.digest_bytes(supplement)}
    index = forms / "index.json"
    if index.is_file():
        _edit_json(index, lambda i: i.update(entry))
    else:
        index.write_bytes(freezer.dump_json(entry))
    return path


def test_r5_input_forms_index_accepts_an_appended_release(repo) -> None:
    root, _ = repo
    base = _with_input_forms(root)
    _append_supplement()
    assert freezer.append_only_problems(base) == []


@pytest.mark.parametrize(
    ("edit", "problem"),
    [
        (
            lambda i: i.update({"2026.1.1": "sha256:c"}),
            "input_forms/index.json changes the digest of 2026.1.1 recorded at {base}",
        ),
        (
            lambda i: i.pop("2026.1.1"),
            "input_forms/index.json no longer lists 2026.1.1, which it lists at {base}",
        ),
    ],
    ids=["mutated", "deleted"],
)
def test_r5_input_forms_index_refuses_a_recorded_digest_change(
    repo, edit, problem
) -> None:
    root, _ = repo
    base = _with_input_forms(root)
    _edit_json(freezer.ARTEFACTS / "input_forms" / "index.json", edit)
    problems = freezer.append_only_problems(base)
    if "digest" in problem:
        assert problems == [
            "input_forms/2026.1.1.json: digest does not match input_forms/index.json",
            problem.format(base=base) + "; a released supplement never changes",
        ]
    else:
        assert problems == [
            "input_forms/index.json has no entry for frozen release 2026.1.1",
            "input_forms/2026.1.1.json is not listed in input_forms/index.json",
            problem.format(base=base),
        ]


@pytest.mark.parametrize("with_base_index", [True, False], ids=["indexed", "unindexed"])
@pytest.mark.parametrize(
    ("damage", "problem"),
    [
        (
            "digest",
            "input_forms/2026.2.1.json: digest does not match input_forms/index.json",
        ),
        (
            "missing",
            "input_forms/2026.2.1.json is missing (input_forms/index.json lists it)",
        ),
        (
            "schema",
            "input_forms/2026.2.1.json: schema_sha256 does not match "
            "2026.2/2026.2.1/manifest.json",
        ),
    ],
)
def test_r6_append_only_checks_an_appended_supplement(
    repo, with_base_index, damage, problem
) -> None:
    """An appended supplement must match its index digest and its release schema.

    ``unindexed`` is a base with no supplement index at all, where every
    listed supplement is appended.
    """
    root, base = repo
    if with_base_index:
        base = _with_input_forms(root)
    else:
        _write_base_forms()
    if damage == "schema":
        _append_supplement(
            freezer.dump_json({**APPENDED_FORMS, "schema_sha256": "sha256:9"})
        )
    else:
        path = _append_supplement(digest="sha256:b" if damage == "digest" else None)
        if damage == "missing":
            path.unlink()
    assert freezer.append_only_problems(base) == [problem]


def _isolated_supplement(isolated: Path) -> tuple[str, Path]:
    """Return the release and the directory holding its signed supplement."""
    _, release = _newest_frozen(isolated)
    return release, isolated / "input_forms"


def _replace_isolated_schema(isolated: Path, schema: dict) -> None:
    _, release, leaf = _newest_leaf(isolated)
    data = freezer.inner.canonical_bytes(schema)
    (leaf / "schema.json").write_bytes(data)
    manifest = json.loads((leaf / "manifest.json").read_bytes())
    manifest["files"]["schema.json"] = freezer.digest_bytes(data)
    (leaf / "manifest.json").write_bytes(freezer.dump_json(manifest))
    _resign_supplement(isolated, release, freezer.digest_bytes(data))
    _write_index([])


def _resign_supplement(isolated: Path, release: str, schema_digest: str) -> None:
    """Point the isolated supplement at a rewritten schema, as a refreeze would."""
    forms = isolated / "input_forms"
    forms.mkdir(exist_ok=True)
    _, _, leaf = _newest_leaf(isolated)
    manifest = json.loads((leaf / "manifest.json").read_bytes())
    supplement = {**APPENDED_FORMS, "release": release, "schema_sha256": schema_digest,
                  "package": manifest["package"]}
    data = freezer.dump_json(supplement)
    (forms / f"{release}.json").write_bytes(data)
    (forms / "index.json").write_bytes(
        freezer.dump_json({release: freezer.digest_bytes(data)})
    )


def test_r6_input_forms_of_the_tree_are_complete_and_intact() -> None:
    assert freezer.input_forms_problems() == []


def test_r6_check_reports_input_form_problems(isolated: Path, capsys) -> None:
    release, forms = _isolated_supplement(isolated)
    assert freezer.check() == []
    assert freezer.input_forms_problems() == []
    assert freezer.main(["--check"]) == 0
    assert "input-form supplements: OK" in capsys.readouterr().out

    (forms / f"{release}.json").unlink()
    assert freezer.input_forms_problems() == [
        f"input_forms/{release}.json is missing (input_forms/index.json lists it)"
    ]
    assert freezer.main(["--check"]) == 1
    assert capsys.readouterr().err == (
        f"FAIL input_forms/{release}.json is missing (input_forms/index.json "
        "lists it)\n"
    )


def test_r6_check_reports_a_supplement_with_a_wrong_digest(isolated: Path) -> None:
    release, forms = _isolated_supplement(isolated)
    path = forms / f"{release}.json"
    path.write_bytes(path.read_bytes() + b" ")
    assert freezer.input_forms_problems() == [
        f"input_forms/{release}.json: digest does not match input_forms/index.json"
    ]


def test_r6_check_reports_a_supplement_of_another_schema(isolated: Path) -> None:
    release, forms = _isolated_supplement(isolated)
    path = forms / f"{release}.json"
    supplement = json.loads(path.read_bytes())
    supplement["schema_sha256"] = "sha256:" + "0" * 64
    data = json.dumps(supplement, sort_keys=True, indent=1).encode() + b"\n"
    path.write_bytes(data)
    _edit_json(forms / "index.json", lambda i: i.update({release: freezer.digest_bytes(data)}))
    lineage, _ = _newest_frozen(isolated)
    assert freezer.input_forms_problems() == [
        f"input_forms/{release}.json: schema_sha256 does not match "
        f"{lineage}/{release}/manifest.json"
    ]


def test_r6_check_reports_uncovered_and_unlisted_supplements(isolated: Path) -> None:
    release, forms = _isolated_supplement(isolated)
    (forms / "index.json").write_bytes(freezer.dump_json({}))
    assert freezer.input_forms_problems() == [
        f"input_forms/index.json has no entry for frozen release {release}",
        f"input_forms/{release}.json is not listed in input_forms/index.json",
    ]
    (forms / "index.json").unlink()
    assert freezer.input_forms_problems() == ["input_forms/index.json is missing"]


def test_append_only_reports_an_unknown_base(repo, capsys) -> None:
    assert freezer.main(["--append-only", "no-such-ref"]) == 1
    assert capsys.readouterr().err == (
        "FAIL base ref no-such-ref is not a commit in this clone\n"
    )


def _wheel(
    path: Path,
    commit_hash: str | None,
    files: dict[str, bytes],
    scm: str = "",
    built: tuple[int, ...] = BUILT,
    stamps: dict[str, tuple[int, ...]] | None = None,
) -> Path:
    """Write a wheel with ``files`` and a _version_scm.py naming ``commit_hash``.

    ``scm`` is appended to the _version_scm.py written. Every file carries
    the zip timestamp ``built``, except those ``stamps`` gives another.
    """
    version = "__version__ = version = '2026.1.1'\n"
    if commit_hash is not None:
        version += f"__commit_hash__ = commit_hash = '{commit_hash}'\n"
    version += scm
    stamps = stamps or {}
    with freezer.zipfile.ZipFile(path, "w") as wheel:
        for name, data in {"supy/_version_scm.py": version, **files}.items():
            info = freezer.zipfile.ZipInfo(name, date_time=stamps.get(name, built))
            wheel.writestr(info, data)
    return path


# The wheel's view of SOURCE_FILES, plus files written at build time.
WHEEL_FILES = {
    **{name.removeprefix("src/"): data for name, data in SOURCE_FILES.items()},
    "supy/supy_driver.py": b"generated\n",
    "supy/_vendor/f90wrap/runtime.py": b"vendored\n",
    "supy/_supy_driver.so": b"binary",
}


def test_release_source_resolves_the_commit_the_wheel_names(repo, tmp_path) -> None:
    _, commit = repo
    wheel = _wheel(tmp_path / "w.whl", commit[:7], {})
    assert freezer.release_source(wheel) == {
        "commit": commit,
        "evidence": "wheel-commit-hash",
    }
    assert freezer.release_source(wheel, commit)["commit"] == commit


def test_release_source_accepts_a_commit_whose_sources_match(repo, tmp_path) -> None:
    # --source-commit overrides the build-time inference; the inferred commit
    # keeps its evidence, and any other matching commit is sources-match-wheel.
    root, commit = repo
    later = _commit(root, "docs only", "2026-01-02T00:00:00Z")
    wheel = _wheel(tmp_path / "w.whl", None, WHEEL_FILES)
    assert freezer.release_source(wheel, commit, base_ref="HEAD") == {
        "commit": commit,
        "evidence": "wheel-build-time",
    }
    assert freezer.release_source(wheel, later, base_ref="HEAD") == {
        "commit": later,
        "evidence": "sources-match-wheel",
    }


@pytest.mark.parametrize(
    "case",
    [
        "not literal",
        "abbreviated",
        "not in the clone",
        "sources differ",
        "absent",
        "disagrees",
        "unknown",
    ],
)
def test_release_source_refuses(repo, tmp_path, case: str) -> None:
    _, commit = repo
    files, commit_hash, given, scm = dict(WHEEL_FILES), None, commit, ""
    if case == "not literal":
        scm, given = "__commit_hash__ = compute()\n", None
        message = "supy/_version_scm.py does not give __commit_hash__ as a literal"
    elif case == "not in the clone":
        given = "b" * 40
        message = f"commit {given} is not in this clone; fetch the history of "
    elif case == "abbreviated":
        given, message = commit[:12], "is not a full 40-character commit SHA"
    elif case == "sources differ":
        files["supy/a.json"] = b"[]\n"
        message = "1 files differ, first supy/a.json"
    elif case == "absent":
        files["supy/extra.py"] = b""
        message = "first supy/extra.py (absent at the commit)"
    elif case == "disagrees":
        commit_hash, given = commit[:7], "b" * 40
        message = f"is not the commit {commit} that"
    else:
        commit_hash, given = "abcdef0", None
        message = "which git cannot resolve to one commit"
    wheel = _wheel(tmp_path / "w.whl", commit_hash, files, scm)
    with pytest.raises(freezer.FreezeFailure, match=re.escape(message)):
        freezer.release_source(wheel, given, base_ref="HEAD")


def test_release_source_carries_the_committed_record_forward(repo, tmp_path) -> None:
    _, commit = repo
    committed = {"commit": "c" * 40, "evidence": "release-build-run"}
    plain = _wheel(tmp_path / "plain.whl", None, WHEEL_FILES)
    # No --source-commit needed, and the evidence is kept whatever it is.
    assert freezer.release_source(plain, committed=committed) == committed
    assert freezer.release_source(plain, "c" * 40, committed=committed) == committed
    with pytest.raises(freezer.FreezeFailure, match="give --force only to fix it"):
        freezer.release_source(plain, commit, committed=committed)
    named = _wheel(tmp_path / "named.whl", commit[:7], {})
    with pytest.raises(freezer.FreezeFailure, match=f"named.whl names commit {commit}"):
        freezer.release_source(named, committed=committed)
    # --force replaces it, by the usual rules.
    assert freezer.release_source(
        plain, committed=committed, force=True, base_ref="HEAD"
    ) == {"commit": commit, "evidence": "wheel-build-time"}


def _side_branch_merge(root: Path, base: str) -> tuple[str, str]:
    """Merge a side-branch commit into HEAD; return the side commit and the merge.

    The side commit (06:00) is newer than the base (00:00) but older than the
    wheels' build time (12:00); the merge is the next day.
    """
    branch = _git(root, "rev-parse", "--abbrev-ref", "HEAD")
    _git(root, "checkout", "-q", "-b", "side", base)
    (root / "src/supy/side.py").write_bytes(b"S = 1\n")
    side = _commit(root, "side", "2026-01-01T06:00:00Z")
    _git(root, "checkout", "-q", branch)
    _git(
        root,
        "merge",
        "-q",
        "--no-ff",
        "-m",
        "merge",
        "side",
        date="2026-01-02T00:00:00Z",
    )
    return side, _git(root, "rev-parse", "HEAD")


@pytest.mark.parametrize("commit_hash", [None, "unknown"])
def test_release_source_infers_the_build_commit_from_the_build_time(
    repo, tmp_path, capsys, commit_hash: str | None
) -> None:
    # A wheel with no usable commit hash (none, or a build without git): the
    # newest first-parent commit at or before its build time, not the newer
    # side-branch commit that only a walk of all parents would reach.
    root, commit = repo
    _side, merge = _side_branch_merge(root, commit)
    wheel = _wheel(tmp_path / "w.whl", commit_hash, WHEEL_FILES)
    assert freezer.wheel_build_time(wheel) == freezer.dt.datetime(
        *BUILT, tzinfo=freezer.dt.UTC
    )
    assert freezer.wheel_build_commit(wheel, "HEAD") == commit
    assert freezer.release_source(wheel, base_ref="HEAD") == {
        "commit": commit,
        "evidence": "wheel-build-time",
    }
    assert "warning" not in capsys.readouterr().err
    # At or before: a commit made at the build time itself is the build commit.
    # It is the tip of the base, so the base may be stale: a warning only.
    at_merge = _wheel(tmp_path / "m.whl", None, {}, built=(2026, 1, 2, 0, 0, 0))
    assert freezer.wheel_build_commit(at_merge, "HEAD") == merge
    assert capsys.readouterr().err == (
        "warning: the build commit inferred for m.whl is the tip of HEAD; "
        "fetch HEAD if it may be stale\n"
    )


def _pypi_file(name: str, path: Path) -> dict:
    """A PyPI file entry for the wheel at ``path``, served by the fake _fetch."""
    return {
        "filename": name,
        "sha256": hashlib.sha256(path.read_bytes()).hexdigest(),
        "upload_time": "2026-01-01T13:00:00Z",
        "url": f"https://pypi.invalid/{name}",
    }


LINUX = "manylinux2014_x86_64.manylinux_2_17_x86_64"


@pytest.mark.parametrize(
    ("names", "chosen"),
    [
        (
            [
                "supy-1-cp312-cp312-macosx_11_0_arm64.whl",
                "supy-1-cp312-cp312-win_amd64.whl",
                "supy-1-cp312-cp312-manylinux2014_aarch64.whl",
                f"supy-1-cp311-cp311-{LINUX}.whl",
                f"supy-1-cp312-cp312-{LINUX}.whl",
                "supy-1.tar.gz",
            ],
            f"supy-1-cp312-cp312-{LINUX}.whl",
        ),
        (
            ["supy-1-cp39-abi3-macosx_11_0_arm64.whl", f"supy-1-cp39-abi3-{LINUX}.whl"],
            f"supy-1-cp39-abi3-{LINUX}.whl",
        ),
        (["supy-1-cp312-cp312-macosx_11_0_arm64.whl"], None),
    ],
    ids=["cp312", "abi3", "none"],
)
def test_reference_wheel_file_is_the_manylinux_x86_64_wheel(names, chosen) -> None:
    release = {"files": [{"filename": name} for name in names]}
    if chosen is None:
        with pytest.raises(
            freezer.FreezeFailure,
            match="has no cp312 or abi3 manylinux x86_64 wheel on PyPI",
        ):
            freezer.reference_wheel_file("1", release)
    else:
        assert freezer.reference_wheel_file("1", release)["filename"] == chosen


def test_prepare_infers_the_build_commit_from_the_manylinux_wheel(
    repo, tmp_path, monkeypatch
) -> None:
    # The installed wheel is a macOS one, whose files carry several
    # timestamps; the build commit still comes from the cp312 manylinux
    # x86_64 wheel on PyPI, not from it nor from the cp311 one.
    _, commit = repo
    pypi = tmp_path / "pypi"
    pypi.mkdir()
    mac = "supy-2026.1.1-cp312-cp312-macosx_11_0_arm64.whl"
    old = f"supy-2026.1.1-cp311-cp311-{LINUX}.whl"
    linux = f"supy-2026.1.1-cp312-cp312-{LINUX}.whl"
    _wheel(
        pypi / mac, None, WHEEL_FILES, stamps={"supy/a.json": (2026, 1, 1, 12, 0, 2)}
    )
    _wheel(pypi / old, None, WHEEL_FILES, built=(2025, 12, 31, 0, 0, 0))
    _wheel(pypi / linux, None, WHEEL_FILES)
    files = [_pypi_file(name, pypi / name) for name in (mac, old, linux)]
    work = tmp_path / "work"

    def install(version, work, release):
        (work / "wheels").mkdir(parents=True, exist_ok=True)
        shutil.copy(pypi / mac, work / "wheels" / mac)
        return tmp_path / "python", files[0]

    def stop(python):
        raise freezer.FreezeFailure("stopped after the source record")

    seen = []
    real_release_source = freezer.release_source
    monkeypatch.setattr(
        freezer,
        "release_source",
        lambda *a, **k: seen.append(real_release_source(*a, **k)) or seen[-1],
    )
    monkeypatch.setattr(
        freezer,
        "pypi_release",
        lambda version: {"files": files, "exclude_newer": "2026-01-01T14:00:00Z"},
    )
    monkeypatch.setattr(freezer, "install_release", install)
    monkeypatch.setattr(
        freezer,
        "_fetch",
        lambda url, what, timeout: (pypi / url.rsplit("/", 1)[1]).read_bytes(),
    )
    monkeypatch.setattr(freezer, "release_lineage", lambda version: "2026.1")
    monkeypatch.setattr(freezer, "_committed_source", lambda lineage, version: None)
    monkeypatch.setattr(freezer, "export", stop)
    with pytest.raises(freezer.FreezeFailure, match="stopped after the source record"):
        freezer.prepare_release("2026.1.1", work, base_ref="HEAD")
    assert seen == [{"commit": commit, "evidence": "wheel-build-time"}]
    assert (work / "wheels" / linux).is_file()
    assert not (work / "wheels" / old).exists()


@pytest.mark.parametrize(
    "case",
    ["timestamps differ", "built before every commit", "sources differ", "no base"],
)
def test_release_source_refuses_an_inferred_build_commit(
    repo, tmp_path, case: str
) -> None:
    root, _ = repo
    files, built, stamps, base_ref = dict(WHEEL_FILES), BUILT, None, "HEAD"
    if case == "timestamps differ":
        stamps = {"supy/a.json": (2026, 1, 1, 12, 0, 2)}
        message = "w.whl: its files carry 2 different timestamps"
    elif case == "built before every commit":
        built = (2025, 12, 31, 23, 59, 58)
        message = (
            "no first-parent commit of HEAD was made at or before "
            "2025-12-31T23:59:58Z, when w.whl was built"
        )
    elif case == "sources differ":
        # The build commit by time is a later commit whose sources differ.
        (root / "src/supy/a.json").write_bytes(b"[]\n")
        later = _commit(root, "later", "2026-01-01T06:00:00Z")
        message = f"the sources in w.whl do not match commit {later}: 1 files differ"
    else:
        base_ref = "no-such-ref"
        message = "base ref no-such-ref is not a commit in this clone"
    wheel = _wheel(tmp_path / "w.whl", None, files, built=built, stamps=stamps)
    with pytest.raises(freezer.FreezeFailure, match=re.escape(message)):
        freezer.release_source(wheel, base_ref=base_ref)


def test_release_passes_the_base_ref_on(monkeypatch) -> None:
    seen = {}
    monkeypatch.setattr(
        freezer, "freeze_releases", lambda versions, work, **kw: seen.update(kw)
    )
    assert freezer.main(["--release", "2026.1.1", "--base-ref", "upstream/master"]) == 0
    assert seen["base_ref"] == "upstream/master"


def test_base_ref_applies_to_reexport_and_release_only(capsys) -> None:
    with pytest.raises(SystemExit) as caught:
        freezer.main(["--check", "--base-ref", "upstream/master"])
    assert caught.value.code == 2
    assert (
        "--base-ref applies to --reexport and --release only" in capsys.readouterr().err
    )


def test_source_commit_needs_exactly_one_release(capsys) -> None:
    with pytest.raises(SystemExit) as caught:
        freezer.main(["--check", "--source-commit", "a" * 40])
    assert caught.value.code == 2
    assert "--source-commit applies to one --release only" in capsys.readouterr().err


def _reexport_leaf(source: dict, schema_bytes: bytes) -> None:
    """Freeze ``schema_bytes`` as the repo's leaf, built from ``source``."""
    leaf = freezer.ARTEFACTS / "2026.1" / "2026.1.1"
    manifest = {
        "bases": {"A": ["B"]},
        "current_schema_version": "2026.1",
        "files": {"schema.json": freezer.digest_bytes(schema_bytes)},
        "opened_before_closing": ["#"],
        "package": {"exclude_newer": "2026-01-01T00:00:00Z"},
        "pydantic": "2.0.0",
        "pydantic_core": "2.1.0",
        "source": source,
    }
    (leaf / "manifest.json").write_bytes(freezer.dump_json(manifest))
    (leaf / "schema.json").write_bytes(schema_bytes)


RECORD = {"bases": {"A": ["B"]}, "current_schema_version": "2026.1"}
RECORD["opened_before_closing"] = ["#"]
VERSIONS = {"pydantic": "2.0.0", "pydantic_core": "2.1.0"}


def _fake_reexport(monkeypatch, exported: bytes, seen: list) -> None:
    """Replace the environment and the export of --reexport (no network, no uv)."""
    monkeypatch.setattr(
        freezer, "reexport_environment", lambda release, manifest, work: Path("py")
    )
    monkeypatch.setattr(freezer, "environment_versions", lambda python: dict(VERSIONS))

    def export(python, source=None):
        root, version = source
        seen.append((version, (root / "data_model" / "model.py").read_bytes()))
        return exported, dict(RECORD)

    monkeypatch.setattr(freezer, "export", export)


def test_reexport_reproduces_the_stored_digest(repo, tmp_path, monkeypatch, capsys):
    _, commit = repo
    _reexport_leaf({"commit": commit, "evidence": "wheel-commit-hash"}, b"{}\n")
    seen: list = []
    _fake_reexport(monkeypatch, b"{}\n", seen)
    argv = ["--reexport", "--base-ref", commit, "--work-dir", str(tmp_path / "w")]
    assert freezer.main(argv) == 0
    # The export read the release's own tree, archived from its commit.
    assert seen == [("2026.1.1", SOURCE_FILES["src/supy/data_model/model.py"])]
    out = capsys.readouterr().out
    assert "re-export of 2026.1/2026.1.1 reproduces schema.json" in out


def _no_export(*args, **kwargs):
    pytest.fail("no code of a refused commit may be installed or exported")


@pytest.mark.parametrize("shallow", [False, True], ids=["full", "shallow"])
def test_reexport_refuses_a_commit_that_is_not_an_ancestor(
    repo, tmp_path, monkeypatch, capsys, shallow: bool
):
    root, first = repo
    (root / "later.txt").write_text("x", encoding="utf-8")
    later = _commit(root, "later")
    _reexport_leaf({"commit": later, "evidence": "wheel-commit-hash"}, b"{}\n")
    monkeypatch.setattr(freezer, "reexport_environment", _no_export)
    monkeypatch.setattr(freezer, "export", _no_export)
    monkeypatch.setattr(freezer, "is_shallow", lambda: shallow)
    argv = ["--reexport", "2026.1.1", "--base-ref", first, "--work-dir", str(tmp_path)]
    assert freezer.main(argv) == 1
    hint = (
        f"; this clone is shallow, and the check needs the full history of {first}"
        if shallow
        else ""
    )
    assert capsys.readouterr().err.splitlines() == [
        f"FAIL 2026.1/2026.1.1: commit {later} is not an ancestor of {first}{hint}"
    ]


def test_reexport_never_fetches_a_missing_commit(repo, tmp_path, monkeypatch, capsys):
    _, first = repo
    absent = "b" * 40
    _reexport_leaf({"commit": absent, "evidence": "wheel-commit-hash"}, b"{}\n")
    monkeypatch.setattr(freezer, "reexport_environment", _no_export)
    calls: list = []
    real_git = freezer._git
    monkeypatch.setattr(
        freezer, "_git", lambda *args, **kw: calls.append(args) or real_git(*args, **kw)
    )
    argv = ["--reexport", "--base-ref", first, "--work-dir", str(tmp_path)]
    assert freezer.main(argv) == 1
    assert capsys.readouterr().err.startswith(
        f"FAIL 2026.1/2026.1.1: commit {absent} is not in this clone; fetch the "
        f"history of {first} and retry"
    )
    assert not [args for args in calls if args[0] == "fetch"]


def test_reexport_reports_each_problem_on_its_own_line(
    repo, tmp_path, monkeypatch, capsys
):
    _, commit = repo
    # Frozen with other bytes than the export gives, committed with other
    # bytes than the manifest records, in an environment with another
    # pydantic_core.
    _reexport_leaf({"commit": commit, "evidence": "wheel-commit-hash"}, b"[]\n")
    (freezer.ARTEFACTS / "2026.1" / "2026.1.1" / "schema.json").write_bytes(b"[ ]\n")
    _fake_reexport(monkeypatch, b"{}\n", [])
    monkeypatch.setattr(
        freezer,
        "environment_versions",
        lambda python: {**VERSIONS, "pydantic_core": "2.9.9"},
    )
    argv = ["--reexport", "2026.1.1", "--base-ref", commit, "--work-dir", str(tmp_path)]
    assert freezer.main(argv) == 1
    exported, stored = freezer.digest_bytes(b"{}\n"), freezer.digest_bytes(b"[]\n")
    assert capsys.readouterr().err.splitlines() == [
        "FAIL 2026.1/2026.1.1/schema.json on disk does not match the manifest's "
        f"digest {stored}",
        "FAIL 2026.1/2026.1.1: the environment has pydantic_core 2.9.9, the "
        "manifest records 2.1.0",
        f"FAIL 2026.1/2026.1.1: schema.json digest mismatch: the re-export from "
        f"{commit} gives {exported}, the manifest records {stored}",
    ]


def test_reexport_reports_an_unknown_release_and_a_missing_source(
    repo, tmp_path, monkeypatch, capsys
):
    monkeypatch.setattr(
        freezer,
        "reexport_environment",
        lambda *args: pytest.fail("nothing may be installed without a source"),
    )
    argv = ["--reexport", "2026.1.1", "2099.1.1", "--work-dir", str(tmp_path)]
    assert freezer.main(argv) == 1
    # The repo's leaf has no source and no record of its environment.
    assert capsys.readouterr().err.splitlines() == [
        "FAIL 2026.1/2026.1.1/manifest.json: no source (the commit the schema is "
        "exported from)",
        "FAIL 2026.1/2026.1.1/manifest.json: package.exclude_newer is missing or "
        "not a string",
        "FAIL 2026.1/2026.1.1/manifest.json: pydantic is missing or not a string",
        "FAIL 2026.1/2026.1.1/manifest.json: pydantic_core is missing or not a string",
        "FAIL 2099.1.1 has no frozen artefact",
    ]


@posix_only
@pytest.mark.os_compat
def test_export_from_a_source_tree_reads_the_tree(tmp_path: Path) -> None:
    # The interpreter sees pydantic but no supy; the launcher supplies the
    # release's package from the tree, without running its __init__.py.
    tree = _fake_package(tmp_path / "tree", CLOSABLE).parents[1] / "fake-site"
    (tree / "supy" / "__init__.py").write_text("raise ImportError\n", encoding="utf-8")
    paths = sysconfig.get_paths()
    search = ":".join(dict.fromkeys([paths["purelib"], paths["platlib"]]))
    python = tmp_path / "python"
    python.write_text(
        f"#!/bin/sh\nPYTHONPATH='{search}' exec '{sys.executable}' -S \"$@\"\n",
        encoding="utf-8",
    )
    python.chmod(0o755)
    schema_bytes, record = freezer.export(python, source=(tree / "supy", NEW_RELEASE))
    assert json.loads(schema_bytes)["$defs"]["Loose"]["additionalProperties"] is False
    assert record["package_version"] == NEW_RELEASE
    assert record["supy_file"] == str(tree / "supy" / "__init__.py")


def test_check_reports_an_extra_file_in_a_leaf(isolated: Path) -> None:
    lineage, release, leaf = _newest_leaf(isolated)
    (leaf / "notes.txt").write_text("x", encoding="utf-8")
    assert freezer.check() == [
        f"{lineage}/{release}: holds files other than schema.json, manifest.json: "
        "notes.txt"
    ]


@posix_only
@pytest.mark.os_compat
@pytest.mark.parametrize(
    "evidence", ["sources-match-wheel", "release-build-run", "wheel-build-time"]
)
def test_release_keeps_the_committed_source_of_a_frozen_release(
    isolated: Path, tmp_path: Path, monkeypatch, capsys, exports, evidence: str
) -> None:
    # A leaf recorded with a source no wheel gives: re-running --release, with
    # the real release_source and a wheel that names no commit, needs no
    # --source-commit, carries the record forward and writes nothing.
    _add_release()
    _write_index([NEW_RELEASE])
    real_release_source = freezer.release_source
    _exported_release(tmp_path, monkeypatch, exports["closable"])
    argv = ["--release", NEW_RELEASE, "--work-dir", str(tmp_path / "work")]
    assert freezer.main(argv) == 0
    committed = {"commit": "c" * 40, "evidence": evidence}
    manifest = isolated / NEW_LINEAGE / NEW_RELEASE / "manifest.json"
    _edit_json(manifest, lambda m: m.update(source=committed))
    _write_index([])
    assert freezer.check() == []
    frozen = _snapshot(isolated)
    monkeypatch.setattr(freezer, "release_source", real_release_source)
    wheel = tmp_path / "work" / "wheels" / "supy-fake.whl"
    wheel.parent.mkdir(parents=True, exist_ok=True)
    _wheel(wheel, None, {})
    capsys.readouterr()
    assert freezer.main(argv) == 0
    assert f"unchanged {NEW_RELEASE} as " in capsys.readouterr().out
    assert _snapshot(isolated) == frozen
    # Another commit is refused, and nothing is written.
    assert freezer.main([*argv, "--source-commit", "d" * 40]) == 1
    assert "give --force only to fix it" in capsys.readouterr().err
    assert _snapshot(isolated) == frozen


@pytest.mark.parametrize("section", ["properties", "exclusive", "alternatives", "bookkeeping"])
def test_r7_check_refuses_missing_section(isolated, section, capsys):
    release, forms = _isolated_supplement(isolated)
    path = forms / f"{release}.json"
    _edit_json(path, lambda data: data.pop(section))
    digest = freezer.digest_bytes(path.read_bytes())
    _edit_json(forms / "index.json", lambda index: index.update({release: digest}))
    assert freezer.main(["--check"]) == 1
    assert section in capsys.readouterr().err


@pytest.mark.parametrize("section", ["properties", "exclusive", "alternatives", "bookkeeping"])
@pytest.mark.parametrize("damage", ["missing", "wrong type", "malformed entry"])
def test_r7_append_only_refuses_invalid_section(repo, section, damage, capsys):
    _, base = repo
    forms = APPENDED_FORMS.copy()
    if damage == "missing":
        forms.pop(section)
    else:
        forms[section] = [] if damage == "wrong type" else {"ModelPhysics": None}
    _append_supplement(freezer.dump_json(forms))
    assert freezer.main(["--append-only", base]) == 1
    diagnostic = f"{section} must be an object"
    if damage == "malformed entry":
        reason = {
            "properties": "must map field names to schema objects",
            "exclusive": "must be a list of distinct spelling pairs",
            "alternatives": "must be a schema object",
            "bookkeeping": "must be a schema object",
        }[section]
        diagnostic = f"{section}.ModelPhysics {reason}"
    assert diagnostic in capsys.readouterr().err


def test_percent_encoded_leading_slash_in_fragment():
    assert freezer.inner.pointer_tokens("#%2F$defs%2Fa~1b") == ("$defs", "a/b")


@pytest.mark.parametrize("indexed", [False, True])
@pytest.mark.parametrize("damage", ["missing", "unreadable", "no digest", "invalid digest"])
def test_r7_append_only_requires_manifest_digest(repo, indexed, damage, capsys):
    root, base = repo
    if indexed:
        base = _with_input_forms(root)
    _append_supplement()
    path = freezer.ARTEFACTS / "2026.2" / "2026.2.1" / "manifest.json"
    if damage == "missing":
        path.unlink()
    elif damage == "unreadable":
        path.write_bytes(b"{")
    elif damage == "no digest":
        _edit_json(path, lambda data: data["files"].pop("schema.json"))
    else:
        _edit_json(path, lambda data: data["files"].update({"schema.json": 42}))
    assert freezer.main(["--append-only", base]) == 1
    assert "manifest.json" in capsys.readouterr().err


@pytest.mark.parametrize(
    ("section", "bad"),
    [
        ("properties", {"ModelPhysics": {"stebbs": []}}),
        ("exclusive", {"ModelPhysics": [["stebbs", 1]]}),
        ("exclusive", {"ModelPhysics": [["stebbs"]]}),
        ("alternatives", {"ModelPhysics": []}),
        ("bookkeeping", {"_path": "string"}),
    ],
)
def test_r7_nested_supplement_shapes(isolated, section, bad):
    release, forms = _isolated_supplement(isolated)
    path = forms / f"{release}.json"
    _edit_json(path, lambda data: data.update({section: bad}))
    digest = freezer.digest_bytes(path.read_bytes())
    _edit_json(forms / "index.json", lambda index: index.update({release: digest}))
    assert any(section in error for error in freezer.input_forms_problems())


@pytest.mark.parametrize("mode", ["--check", "--append-only"])
@pytest.mark.parametrize(
    ("damage", "message"),
    [
        ({"type": "invalid-type"}, "invalid input schema"),
        ({"$ref": "#/$defs/DoesNotExist"}, "unresolved local $ref"),
        (None, "duplicate release"),
    ],
)
def test_r9_candidate_integrity(isolated, monkeypatch, capsys, mode, damage, message):
    _assert_candidate_result(isolated, monkeypatch, capsys, mode, damage, message)


@pytest.mark.parametrize("mode", ["--check", "--append-only"])
def test_r10_ref_to_title(isolated, monkeypatch, capsys, mode):
    _assert_candidate_result(
        isolated, monkeypatch, capsys, mode, {"$ref": "#/title"}, "does not target a schema"
    )


@pytest.mark.parametrize("mode", ["--check", "--append-only"])
@pytest.mark.parametrize("ref", ["#MissingAnchor", "https://example.invalid/schema.json"])
def test_r11_unsupported_ref(isolated, monkeypatch, capsys, mode, ref):
    _assert_candidate_result(
        isolated, monkeypatch, capsys, mode, {"$ref": ref}, f"unsupported $ref {ref!r}"
    )


@pytest.mark.parametrize("mode", ["--check", "--append-only"])
@pytest.mark.parametrize(
    "damage",
    [
        {"$id": "urn:example:inner", "$ref": "#/$defs/Reference"},
        {"$anchor": "meta"},
        {"$dynamicAnchor": "meta"},
        {"$dynamicRef": "#meta"},
        {"$recursiveAnchor": True},
        {"$recursiveRef": "#"},
    ],
)
def test_r12_resource_keywords(isolated, monkeypatch, capsys, mode, damage):
    keyword = next(iter(damage))
    _assert_candidate_result(
        isolated, monkeypatch, capsys, mode, damage, f"unsupported {keyword} in input schema"
    )


@pytest.mark.parametrize("mode", ["--check", "--append-only"])
@pytest.mark.parametrize(
    ("ref", "error"),
    [
        ("#/$defs/Conductance/properties/ref/default", "does not target a schema location"),
        ("#/$defs/bad~2name", "malformed JSON Pointer escape"),
        ("#/$defs/bad~02name", None),
        ("#/$defs/bad%ZZname", "malformed percent escape"),
        ("#/$defs/a%2Fb", "unresolved local $ref"),
        ("#/$defs/%41", None),
        ("#/$defs/a~1b", None),
        ("#/$defs/%25", None),
        ("#/$defs/%FF", "invalid UTF-8"),
        ("#/$defs/choices/anyOf/-1", "unresolved local $ref"),
        ("#/$defs/choices/anyOf/+1", "unresolved local $ref"),
        ("#/$defs/choices/anyOf/01", "unresolved local $ref"),
        *[
            (f"#/$defs/choices/{suffix}", "does not target a schema location")
            for suffix in ("const", "enum/0", "examples/0", "title")
        ],
        ("#/$defs/choices/anyOf/0", None),
        ("#/$defs/choices/anyOf/00", "unresolved local $ref"),
        ("#/additionalProperties", None),
        ("#", None),
    ],
)
def test_r14_schema_pointers(isolated, monkeypatch, capsys, mode, ref, error):
    _, _, leaf = _newest_leaf(isolated)
    schema = json.loads((leaf / "schema.json").read_bytes())
    schema["$defs"].update({
        "bad~2name": {}, "bad%ZZname": {}, "a/b": {}, "A": {}, "%": {},
        "choices": {
            "anyOf": [True, False], "const": {}, "enum": [{}], "examples": [{}],
            "title": "Choices",
        },
    })
    if error is None:
        schema["$defs"]["probe"] = {"$ref": ref}
        assert freezer.inner.unclosed_objects(schema) == []
        validator = Draft202012Validator(schema).evolve(schema={"$ref": ref})
        # False schemas resolve successfully and reject every instance.
        expected = Draft202012Validator(schema).is_valid({}) if ref == "#" else ref != "#/additionalProperties"
        assert validator.is_valid({}) is expected

    assert schema["additionalProperties"] is False
    assert isinstance(schema["$defs"]["Conductance"]["properties"]["ref"]["default"], dict)
    _replace_isolated_schema(isolated, schema)
    _assert_candidate_result(isolated, monkeypatch, capsys, mode, {"$ref": ref}, error)


@pytest.mark.parametrize("mode", ["--check", "--append-only"])
def test_r14_hidden_raw_ref(isolated, monkeypatch, capsys, mode):
    _, _, leaf = _newest_leaf(isolated)
    schema = json.loads((leaf / "schema.json").read_bytes())
    schema["$defs"]["ModelPhysics"]["properties"]["stebbs"] = {"$ref": "#/$defs/missing"}
    _replace_isolated_schema(isolated, schema)
    _assert_candidate_result(
        isolated, monkeypatch, capsys, mode, {}, "unresolved local $ref"
    )


def test_r14_escaped_closure_paths():
    schema = {"$defs": {"a/b~%": {"type": "object", "properties": {}}}}
    assert freezer.inner.unclosed_objects(schema) == ["#/$defs/a~1b~0%25"]
    assert freezer.inner.close_schema(schema)[1] == ["a/b~%"]


@pytest.mark.parametrize("mode", ["--check", "--append-only"])
def test_r13_ref_in_default(isolated, monkeypatch, capsys, mode):
    _assert_candidate_result(
        isolated,
        monkeypatch,
        capsys,
        mode,
        {"default": {"$ref": "#"}},
        "outside a schema location",
    )


def _assert_candidate_result(isolated, monkeypatch, capsys, mode, damage, message):
    lineage, release = _newest_frozen(isolated)
    args = [mode]
    if mode == "--append-only":
        # Start with an empty base so immutability cannot mask a bad new leaf.
        root = isolated.parent
        for name in ("GIT_DIR", "GIT_WORK_TREE", "GIT_INDEX_FILE"):
            monkeypatch.delenv(name, raising=False)
        _git(root, "init", "-q")
        _git(root, "commit", "-q", "--allow-empty", "-m", "base")
        monkeypatch.setattr(freezer, "REPO", root)
        args.append("HEAD")
    if damage is None:
        shutil.copytree(isolated / lineage / release, isolated / NEW_LINEAGE / release)
    else:
        forms = isolated / "input_forms"
        path = forms / f"{release}.json"
        supplement = json.loads(path.read_bytes())
        supplement["properties"] = {"ModelPhysics": {"stebbs": damage}}
        path.write_bytes(freezer.dump_json(supplement))
        digest = freezer.digest_bytes(path.read_bytes())
        _edit_json(forms / "index.json", lambda index: index.update({release: digest}))
    status = freezer.main(args)
    stderr = capsys.readouterr().err
    if message is None:
        assert status == 0, stderr
    else:
        assert status == 1
        assert message in stderr


@pytest.mark.parametrize("damage", [
    {"version": True},
    {"folds": {"unknown": True}},
    {"nonnull": {"ModelPhysics": ["absent"]}},
    {"profiles": {"absent": {"bool": True}}},
    {"enums": {"absent": ["int"]}},
    {"inventory": {"ModelPhysics.unknown": "aliases"}},
    {"unknown": {}},
])
def test_r23_resigned_invalid_rules_fail_runtime_and_check(isolated, monkeypatch, damage):
    release, forms = _isolated_supplement(isolated)
    path = forms / f"{release}.json"
    _edit_json(path, lambda data: data["rules"].update(damage))
    digest = freezer.digest_bytes(path.read_bytes())
    _edit_json(forms / "index.json", lambda index: index.update({release: digest}))
    runtime = freezer.frozen_schema
    monkeypatch.setattr(runtime, "_artefacts_root", lambda: isolated)
    with pytest.raises(runtime.FrozenSchemaError):
        runtime.input_schema(release)
    assert freezer.main(["--check"]) == 1
