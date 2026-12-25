"""The configuration-schema freezer (gh#2733).

The closing rule, the local references and the sections of a supplement are
pure functions and are asked directly. ``--check``, ``--append-only``,
``--release`` and ``--reexport`` work on a small artefact tree of their own, so
that a new release changes nothing for them. The first tests check the artefacts
that the repository holds.
"""

from __future__ import annotations

from dataclasses import dataclass
from datetime import UTC, datetime
import hashlib
import importlib.util
import io
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import sysconfig
import typing
import zipfile

from jsonschema import Draft202012Validator
import pydantic
import pydantic_core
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
inner = freezer.inner
frozen_schema = freezer.frozen_schema

# The tests that run the export itself start it through a stand-in interpreter.
posix_only = pytest.mark.skipif(
    sys.platform == "win32", reason="the stand-in interpreter is a POSIX shell script"
)


# ---------------------------------------------------------------------------
# The committed artefacts
# ---------------------------------------------------------------------------


def test_committed_artefacts_are_consistent() -> None:
    """Index, manifests, digests, canonical bytes, release coverage, registry."""
    assert freezer.check() == []


def test_committed_supplements_are_complete_and_intact() -> None:
    assert freezer.input_forms_problems() == []


def test_committed_schemas_are_closed_and_ascii() -> None:
    for path in sorted(freezer.ARTEFACTS.rglob("*.json")):
        data = path.read_bytes()
        assert data.isascii(), path
        assert data.endswith(b"\n"), path
        if path.name == "schema.json":
            closed, opened = inner.close_schema(json.loads(data))
            assert opened == [], path
            assert inner.canonical_bytes(closed) == data, path


def test_every_formal_release_has_a_sample_configuration() -> None:
    releases = freezer.release_lineages()
    assert releases
    for release in releases:
        assert (RELEASE_SAMPLES / f"{release}.yml").is_file()


# ---------------------------------------------------------------------------
# Closing a schema
# ---------------------------------------------------------------------------

# An object schema with a named property that still accepts other keys.
OPEN = {"type": "object", "properties": {"a": {}}}
CLOSED = {**OPEN, "additionalProperties": False}


def _with_node(node: dict, **definitions) -> dict:
    """Return a closed root whose definition ``Node`` is ``node``."""
    return {**CLOSED, "$defs": {"Node": node, **definitions}}


def test_closing_shuts_objects_with_named_properties_only() -> None:
    literal = {"type": "object", "properties": {"x": {}}}
    export = {
        "type": "object",
        "properties": {
            "site": {"$ref": "#/$defs/Site"},
            "whole": {"$ref": "#"},
            "tags": {"type": "object", "additionalProperties": {"type": "string"}},
        },
        "additionalProperties": True,
        "$defs": {"Site": {**OPEN, "default": literal, "examples": [literal]}},
    }
    before = json.dumps(export)
    closed, opened = inner.close_schema(export)
    # The root says that it is open; Site says nothing, which means the same.
    assert opened == ["#", "Site"]
    assert closed == {
        **export,
        "additionalProperties": False,
        "$defs": {"Site": {**export["$defs"]["Site"], "additionalProperties": False}},
    }
    assert json.dumps(export) == before
    assert inner.close_schema(closed) == (closed, [])


@pytest.mark.parametrize(
    ("node", "left_open"),
    [
        ({"properties": {"a": {}}}, "#/$defs/Node"),
        ({"type": ["object", "null"], "properties": {"a": {}}}, "#/$defs/Node"),
        (
            {"type": ["object"], "properties": {"a": {}}, "additionalProperties": {}},
            "#/$defs/Node",
        ),
        (
            {"anyOf": [{"properties": {"a": {}}}, {"type": "null"}]},
            "#/$defs/Node/anyOf/0",
        ),
        ({"type": "string", "properties": {"a": {}}}, None),
    ],
    ids=["no type", "nullable", "any value", "branch", "never an object"],
)
def test_the_guard_names_an_object_that_closing_leaves_open(node, left_open) -> None:
    closed, _ = inner.close_schema(_with_node(node))
    if left_open is None:
        inner.require_closed(closed)
        return
    assert inner.unclosed_objects(closed) == [left_open]
    with pytest.raises(ValueError, match=re.escape(left_open)):
        inner.require_closed(closed)


def _placements(form: str, held: dict = OPEN):
    """Yield each value that holds a schema in this form, and the pointer to it."""
    if form in {"schema", "schema|list"}:
        yield held, ""
    if form in {"list", "schema|list"}:
        yield [{"type": "null"}, held], "/1"
    if form == "map":
        yield {"n": held}, "/n"
    if form == "dependencies":
        yield {"n": held, "m": ["a"]}, "/n"
        yield {"m": ["a"], "n": held}, "/n"


# An object under one of these cannot be closed without changing what the
# schema accepts.
REFUSED_UNDER = {
    "contains", "dependencies", "dependentSchemas", "if", "not", "oneOf",
    "propertyNames",
}  # fmt: skip


# What a value holds -> the keywords of draft-07 and 2020-12 that take such a value.
KEYWORDS = {
    "schema": (
        "additionalItems", "additionalProperties", "contains", "contentSchema", "else",
        "if", "not", "propertyNames", "then", "unevaluatedItems", "unevaluatedProperties",
    ),
    "list": ("allOf", "anyOf", "oneOf", "prefixItems"),
    "schema|list": ("items",),
    "map": (
        "$defs", "definitions", "dependentSchemas", "patternProperties", "properties",
    ),
    "dependencies": ("dependencies",),
}  # fmt: skip
VALUE_FORMS = {
    keyword: form for form, keywords in KEYWORDS.items() for keyword in keywords
}


def test_the_walker_knows_every_keyword_that_holds_schemas() -> None:
    assert inner.SCHEMA_FORMS == VALUE_FORMS


@pytest.mark.parametrize(
    ("keyword", "value", "suffix"),
    [
        pytest.param(keyword, value, suffix, id=keyword + suffix)
        for keyword, form in VALUE_FORMS.items()
        for value, suffix in _placements(form)
    ],
)
def test_an_open_object_is_found_under_every_keyword(keyword, value, suffix) -> None:
    schema = _with_node({"type": "object", keyword: value})
    pointer = f"#/$defs/Node/{keyword}{suffix}"
    if keyword in REFUSED_UNDER:
        for guard in (inner.close_schema, inner.unclosed_objects):
            with pytest.raises(
                inner.UnhandledSchemaForm, match=re.escape(f"{pointer} is an object")
            ) as caught:
                guard(schema)
            assert f"under {keyword}," in str(caught.value)
        return
    assert pointer in inner.unclosed_objects(schema)
    closed, opened = inner.close_schema(schema)
    assert opened == ["n" if keyword in {"definitions", "$defs"} else "Node"]
    assert inner.unclosed_objects(closed) == []


REF = {"$ref": "#/$defs/Open"}
OTHER = {"type": "object", "properties": {"b": {}}}

# schema -> what the refusal says. Closing any of these would change which
# documents the schema accepts.
UNSAFE = {
    "deep under a keyword": (
        _with_node({"not": {"anyOf": [{"type": "null"}, OPEN]}}),
        "#/$defs/Node/not/anyOf/1 is an object schema with named properties under not,",
    ),
    "in a property under a keyword": (
        _with_node({"if": {"properties": {"x": OPEN}}}),
        "#/$defs/Node/if is an object schema with named properties under if,",
    ),
    "closed already": (
        _with_node({"not": CLOSED}),
        "#/$defs/Node/not is an object schema with named properties under not,",
    ),
    **{
        f"reference under {keyword}": (
            {"$defs": {"Open": OPEN}, keyword: value},
            f"under {keyword},",
        )
        for keyword in sorted(REFUSED_UNDER)
        for value, _ in _placements(VALUE_FORMS[keyword], REF)
    },
    "reference chain with a cycle and an escaped name": (
        {
            "$defs": {
                "Alias": {"$ref": "#/$defs/a~1b~0c"},
                "a/b~c": {**OPEN, "properties": {"next": {"$ref": "#/$defs/Alias"}}},
            },
            "not": {"$ref": "#/$defs/Alias"},
        },
        "under not,",
    ),
    "two conjuncts": (
        {"allOf": [OPEN, OTHER]},
        "unsafe object composition ($ref/allOf)",
    ),
    "two conjuncts, one referenced": (
        {
            "$defs": {"Open": OPEN, "Alias": REF},
            "allOf": [{"$ref": "#/$defs/Alias"}, OTHER],
        },
        "unsafe object composition ($ref/allOf)",
    ),
    "two conjuncts, one nested": (
        {"allOf": [{"allOf": [OPEN]}, OTHER]},
        "unsafe object composition ($ref/allOf)",
    ),
    "a parent and a conjunct": (
        {**OTHER, "$defs": {"Open": OPEN}, "allOf": [REF]},
        "unsafe object composition ($ref/allOf)",
    ),
    "two conjuncts, closed already": (
        {"allOf": [CLOSED, {**OTHER, "additionalProperties": False}]},
        "unsafe object composition ($ref/allOf)",
    ),
    "a parent and a branch, closed already": (
        {**OTHER, "additionalProperties": False, "anyOf": [CLOSED]},
        "unsafe object composition (anyOf)",
    ),
    **{
        f"a parent and {keyword}{', referenced' if definitions else ''}": (
            {
                **OTHER,
                **definitions,
                keyword: [branch] if keyword == "anyOf" else branch,
            },
            f"unsafe object composition ({keyword})",
        )
        for keyword in ("anyOf", "then", "else")
        for branch, definitions in (
            (OPEN, {}),
            ({"$ref": "#/$defs/Alias"}, {"$defs": {"Open": OPEN, "Alias": REF}}),
        )
    },
    "a reference to nothing": (
        _with_node({"$ref": "#/$defs/Absent"}),
        "#/$defs/Node: unresolved local $ref '#/$defs/Absent'",
    ),
}


@pytest.mark.parametrize(("schema", "message"), UNSAFE.values(), ids=UNSAFE)
def test_closing_refuses_a_schema_that_it_would_change(schema, message) -> None:
    with pytest.raises(inner.UnhandledSchemaForm, match=re.escape(message)):
        inner.close_schema(schema)


CYCLE = {"$ref": "#/$defs/Cycle"}


@pytest.mark.parametrize(
    ("schema", "opened"),
    [
        pytest.param(
            {
                "$defs": {
                    "Node": {**OPEN, "properties": {"a": {"$ref": "#/$defs/Node"}}}
                },
                "allOf": [{"$ref": "#/$defs/Node"}],
            },
            ["Node"],
            id="recursion in a single conjunct",
        ),
        pytest.param({**OPEN, "allOf": [True, {}]}, ["#"], id="conjuncts of any value"),
        *[
            pytest.param(
                {
                    **({} if keyword in REFUSED_UNDER else OPEN),
                    "$defs": {"Cycle": CYCLE},
                    keyword: [CYCLE] if keyword in {"anyOf", "oneOf"} else CYCLE,
                },
                [] if keyword in REFUSED_UNDER else ["#"],
                id=f"cycle under {keyword}",
            )
            for keyword in ("not", "oneOf", "anyOf", "then", "else")
        ],
        pytest.param(
            {"oneOf": [{"type": "string"}, {"type": "number"}]}, [], id="scalar oneOf"
        ),
        pytest.param(
            {**OPEN, "dependencies": {"a": ["b"]}}, ["#"], id="property-name dependency"
        ),
        pytest.param(
            _with_node({
                "properties": {"not": OPEN, "if": OPEN},
                "additionalProperties": False,
            }),
            ["Node"],
            id="properties named like keywords",
        ),
    ],
)
def test_closing_accepts_what_only_looks_unsafe(schema, opened) -> None:
    closed, found = inner.close_schema(schema)
    assert found == opened
    assert inner.unclosed_objects(closed) == []


@pytest.mark.parametrize(
    ("node", "pointer"),
    [
        ({"items": 3}, "#/$defs/Node/items"),
        ({"not": []}, "#/$defs/Node/not"),
        ({"anyOf": [OPEN, 1]}, "#/$defs/Node/anyOf"),
        ({"properties": {"a": "x"}}, "#/$defs/Node/properties/a"),
        ({"dependencies": {"n": 3}}, "#/$defs/Node/dependencies/n"),
        ({"prefixItems": OPEN}, "#/$defs/Node/prefixItems"),
        # Unlike items, this takes one schema and never an array.
        ({"additionalItems": [OPEN]}, "#/$defs/Node/additionalItems"),
    ],
)
def test_the_walker_refuses_a_value_that_its_table_does_not_hold(node, pointer) -> None:
    with pytest.raises(inner.UnhandledSchemaForm, match=re.escape(pointer)):
        inner.unclosed_objects(_with_node(node))


def test_pointers_to_definitions_are_escaped() -> None:
    schema = {"$defs": {"a/b~%": OPEN, "last": {**OPEN, "properties": {}}}}
    assert inner.unclosed_objects(schema) == ["#/$defs/a~1b~0%25", "#/$defs/last"]
    assert inner.close_schema(schema)[1] == ["a/b~%", "last"]


def test_model_bases_names_models_by_class() -> None:
    T = typing.TypeVar("T")

    class Ref(pydantic.BaseModel, typing.Generic[T]):
        value: T

    class Section(pydantic.BaseModel):
        pass

    class Config(Section):
        a: Ref[float]
        b: list[Ref[int]] | None = None

    assert inner.model_bases(Config) == {
        "Config": ["Section"],
        "Ref[float]": ["Ref"],
        "Ref[int]": ["Ref"],
    }


def test_model_bases_refuses_two_models_with_one_class_name() -> None:
    def twin():
        class Twin(pydantic.BaseModel):
            x: int = 0

        return Twin

    first, second = twin(), twin()

    class Config(pydantic.BaseModel):
        a: first | None = None
        b: list[second] | None = None

    with pytest.raises(ValueError, match=r"share a class name.*'Twin'"):
        inner.model_bases(Config)


# ---------------------------------------------------------------------------
# Local references
# ---------------------------------------------------------------------------

NO_FORMS = {"properties": {}, "exclusive": {}, "alternatives": {}, "bookkeeping": {}}
NAMES = ("A", "%", "a/b", "bad~2name", "bad%ZZname")
REFERENCES = {
    "title": "References",
    "type": "object",
    "additionalProperties": False,
    "$defs": {
        **{name: {"const": name} for name in NAMES},
        "choices": {
            "anyOf": [{"const": "first"}, {"const": "second"}],
            "const": {},
            "enum": [{}],
            "examples": [{}],
            "title": "Choices",
        },
    },
}


def _with_probe(probe: dict) -> dict:
    return {**REFERENCES, "$defs": {**REFERENCES["$defs"], "probe": probe}}


@pytest.mark.parametrize(
    ("ref", "accepted"),
    [
        ("#", [{}]),
        ("#/additionalProperties", []),
        ("#/$defs/%41", ["A"]),
        ("#%2F$defs%2FA", ["A"]),
        ("#/$defs/%25", ["%"]),
        ("#/$defs/a~1b", ["a/b"]),
        ("#/$defs/bad~02name", ["bad~2name"]),
        ("#/$defs/choices/anyOf/1", ["second"]),
    ],
)
def test_a_reference_reaches_the_schema_that_it_names(ref, accepted) -> None:
    """The walker accepts it, and jsonschema then reads the same schema."""
    document = _with_probe({"$ref": ref})
    frozen_schema.check_local_refs(document)
    document = frozen_schema.assemble_input_schema(document, NO_FORMS)
    frozen_schema.check_local_refs(document)
    probe = Draft202012Validator(document).evolve(schema=document["$defs"]["probe"])
    values = [*NAMES, "first", "second", {}]
    assert [value for value in values if probe.is_valid(value)] == accepted


NOT_A_SCHEMA = "does not target a schema location"


@pytest.mark.parametrize(
    ("probe", "message"),
    [
        *[
            pytest.param({"$ref": ref}, message, id=ref)
            for ref, message in (
                ("#/$defs/Absent", "unresolved local $ref"),
                ("#/$defs/a%2Fb", "unresolved local $ref"),
                ("#/$defs/choices/anyOf/2", "unresolved local $ref"),
                ("#/$defs/choices/anyOf/-1", "unresolved local $ref"),
                ("#/$defs/choices/anyOf/+1", "unresolved local $ref"),
                ("#/$defs/choices/anyOf/01", "unresolved local $ref"),
                ("#/title", NOT_A_SCHEMA),
                ("#/$defs/choices/title", NOT_A_SCHEMA),
                ("#/$defs/choices/const", NOT_A_SCHEMA),
                ("#/$defs/choices/enum/0", NOT_A_SCHEMA),
                ("#/$defs/choices/examples/0", NOT_A_SCHEMA),
                ("#/$defs/bad~2name", "malformed JSON Pointer escape"),
                ("#/$defs/bad%ZZname", "malformed percent escape"),
                ("#/$defs/%FF", "invalid UTF-8"),
                ("#Anchor", "unsupported $ref '#Anchor'"),
                (
                    "https://example.invalid/schema.json",
                    "unsupported $ref 'https://example.invalid/schema.json'",
                ),
            )
        ],
        *[
            pytest.param(probe, f"unsupported {next(iter(probe))} in input schema")
            for probe in (
                {"$id": "urn:example:inner", "$ref": "#/$defs/A"},
                {"$anchor": "meta"},
                {"$dynamicAnchor": "meta"},
                {"$dynamicRef": "#meta"},
                {"$recursiveAnchor": True},
                {"$recursiveRef": "#"},
            )
        ],
        pytest.param(
            {"default": {"$ref": "#"}}, "outside a schema location", id="in a default"
        ),
        pytest.param(
            {"not": {"$ref": "#"}, "default": {"$ref": "#"}, "if": {"$ref": "#"}},
            "outside a schema location",
            id="in a default between two good ones",
        ),
        pytest.param(
            {"anyOf": [{"$ref": "#"}, {"$ref": "#/$defs/Absent"}, {"$ref": "#"}]},
            "unresolved local $ref",
            id="between two good ones",
        ),
    ],
)
def test_a_reference_that_cannot_be_followed_is_refused(probe, message) -> None:
    with pytest.raises(ValueError, match=re.escape(message)):
        frozen_schema.check_local_refs(_with_probe(probe))


# ---------------------------------------------------------------------------
# A small artefact tree
# ---------------------------------------------------------------------------

LINEAGE, RELEASE = "2026.1", "2026.1.1"
NEW_LINEAGE, NEW_RELEASE = "2026.2", "2026.2.1"
DEV_LINEAGE = "2026.2.dev1"
LEAF, NEW_LEAF = f"{LINEAGE}/{RELEASE}", f"{NEW_LINEAGE}/{NEW_RELEASE}"
FORMS_INDEX = "input_forms/index.json"
FORMS = f"input_forms/{RELEASE}.json"
NO_DIGEST = "sha256:" + "0" * 64

SOURCE = {"commit": "a" * 40, "evidence": "wheel-commit-hash"}
SCHEMA = {
    **CLOSED,
    "$defs": {
        "ModelPhysics": {**CLOSED, "properties": {"stebbs": {"type": "boolean"}}},
        # Not a selector, so it needs no rule in a supplement.
        "Mixed": {"enum": ["a", 1, None]},
    },
}
MANIFEST = {
    "bases": {"ModelPhysics": ["Section"]},
    "opened_before_closing": ["#"],
    "python": "3.12.0",
    "pydantic": "2.0.0",
    "pydantic_core": "2.1.0",
    "package": {
        "wheel": "supy.whl",
        "wheel_sha256": "0" * 64,
        "exclude_newer": "2026-01-01T00:00:00Z",
    },
    "source": SOURCE,
}
SUPPLEMENT = {
    **NO_FORMS,
    "rules": {
        "version": 1,
        "inventory": {},
        "enums": {},
        "profiles": {},
        "timezone": None,
        "nonnull": {},
        "folds": {},
    },
}


def _read(path: Path):
    return json.loads(path.read_bytes())


def _edit(path: Path, change) -> None:
    """Apply ``change`` to the JSON value in ``path``; write it in canonical form."""
    data = _read(path)
    change(data)
    path.write_bytes(freezer.dump_json(data))


@dataclass
class Tree:
    """Artefacts that hold one release, and the registry that goes with them."""

    root: Path
    registry: dict[str, str | None]
    current: dict[str, str]

    @property
    def leaf(self) -> Path:
        return self.root / LEAF

    def freeze(
        self,
        lineage: str = LINEAGE,
        release: str = RELEASE,
        schema: dict | bytes = SCHEMA,
        **fields,
    ) -> None:
        """Write a leaf and its supplement; ``fields`` go into the manifest."""
        data = schema if isinstance(schema, bytes) else inner.canonical_bytes(schema)
        manifest = {
            **MANIFEST,
            "label": lineage,
            "release": release,
            "current_schema_version": lineage,
            "files": {"schema.json": freezer.digest_bytes(data)},
            **fields,
        }
        leaf = self.root / lineage / release
        leaf.mkdir(parents=True, exist_ok=True)
        (leaf / "schema.json").write_bytes(data)
        (leaf / "manifest.json").write_bytes(freezer.dump_json(manifest))
        self.supplement(release, manifest)

    def supplement(self, release: str = RELEASE, manifest=None, **sections) -> None:
        """Write a release's supplement; ``sections`` replace those of an empty one."""
        manifest = manifest or _read(self.leaf / "manifest.json")
        forms = {
            **SUPPLEMENT,
            "release": release,
            "package": manifest["package"],
            "schema_sha256": manifest["files"]["schema.json"],
            **sections,
        }
        path = self.root / "input_forms" / f"{release}.json"
        path.parent.mkdir(exist_ok=True)
        path.write_bytes(freezer.dump_json(forms))

    def index(self, *pending: str) -> None:
        """Write both indexes for the files on disk."""
        index = freezer.build_index(list(pending))
        (self.root / "index.json").write_bytes(freezer.dump_json(index))
        forms = self.root / "input_forms"
        digests = {
            path.stem: freezer.digest_bytes(path.read_bytes())
            for path in forms.glob("*.json")
            if path.name != "index.json"
        }
        (forms / "index.json").write_bytes(freezer.dump_json(digests))

    def announce(self, release: str = NEW_RELEASE, lineage: str = NEW_LINEAGE) -> None:
        """Register a release, as the pull request that prepares it does."""
        self.registry[release] = self.current[release] = lineage

    def rename(self, lineage: str) -> None:
        """Move the leaf to another lineage and change its label, nothing else."""
        self.root.joinpath(lineage).mkdir(exist_ok=True)
        shutil.move(self.leaf, self.root / lineage / RELEASE)
        self.leaf.parent.rmdir()
        manifest = self.root / lineage / RELEASE / "manifest.json"
        _edit(manifest, lambda data: data.update(label=lineage))

    def snapshot(self) -> dict[str, bytes | None]:
        """Every file's bytes, and every directory as ``None``."""
        return {
            path.relative_to(self.root).as_posix(): (
                path.read_bytes() if path.is_file() else None
            )
            for path in sorted(self.root.rglob("*"))
        }


@pytest.fixture
def tree(tmp_path: Path, monkeypatch: pytest.MonkeyPatch) -> Tree:
    """Point the freezer at a small tree and registry of its own."""
    made = Tree(
        tmp_path / "clone" / "artefacts",
        registry={**dict.fromkeys(freezer.PRE_SCHEMA_RELEASES), RELEASE: LINEAGE},
        current={RELEASE: LINEAGE},
    )
    for name, value in {
        "REPO": made.root.parent,
        "ARTEFACTS": made.root,
        "INDEX": made.root / "index.json",
        "CURRENT_SCHEMA_VERSIONS": made.current,
        "registry_entries": lambda: dict(made.registry),
        "lineage_labels": lambda: [LINEAGE, NEW_LINEAGE, DEV_LINEAGE],
    }.items():
        monkeypatch.setattr(freezer, name, value)
    made.freeze()
    made.index()
    return made


def _refuses(tree: Tree, capsys, *argv: str) -> str:
    """Run a command that must refuse and write nothing; return its FAIL line."""
    before = tree.snapshot()
    capsys.readouterr()
    assert freezer.main([*argv]) == 1
    assert tree.snapshot() == before
    (line,) = capsys.readouterr().err.splitlines()
    assert line.startswith("FAIL ")
    return line


# ---------------------------------------------------------------------------
# --check
# ---------------------------------------------------------------------------


def _rewrite(tree: Tree, name: str) -> None:
    """Write a file of the leaf with spaces, every digest in step."""
    data = json.dumps(_read(tree.leaf / name), indent=2).encode()
    if name == "schema.json":
        tree.freeze(schema=data)
    else:
        (tree.leaf / name).write_bytes(data)
    tree.index()


def _manifest(tree: Tree, **fields) -> None:
    """Change fields of the manifest, every digest in step."""
    _edit(tree.leaf / "manifest.json", lambda manifest: manifest.update(fields))
    tree.index()


def _manifest_without(tree: Tree, field: str) -> None:
    """Take a field out of the manifest, every digest in step."""
    _edit(tree.leaf / "manifest.json", lambda manifest: manifest.pop(field))
    tree.index()


def _pin(digest: str) -> None:
    """Make the index record ``digest`` for the leaf."""
    _edit(
        freezer.INDEX,
        lambda index: index["lineages"][LINEAGE].update({RELEASE: digest}),
    )


NO_FILES = (
    f"{LEAF}/manifest.json is not a JSON object with a schema.json digest under files"
)
OUT_OF_STEP = "artefacts/index.json does not match the leaves on disk"

# What is done to the tree -> every problem that --check then reports.
CHECKS = {
    "nothing": (lambda t: None, []),
    # The index.
    "no index": (lambda t: freezer.INDEX.unlink(), ["artefacts/index.json is missing"]),
    "an index that is no object": (
        lambda t: freezer.INDEX.write_bytes(b"[]\n"),
        ["artefacts/index.json is not a JSON object"],
    ),
    "an index with spaces": (
        lambda t: freezer.INDEX.write_bytes(json.dumps(_read(freezer.INDEX)).encode()),
        ["artefacts/index.json is not in canonical form"],
    ),
    "another digest in the index": (lambda t: _pin(NO_DIGEST), [OUT_OF_STEP]),
    "a pending entry that is no tag": (
        lambda t: (
            t.announce(),
            _edit(
                freezer.INDEX,
                lambda index: index.update(pending=[NEW_RELEASE, "not-a-tag"]),
            ),
        ),
        [
            "artefacts/index.json: pending holds entries that are not release tags: "
            "['not-a-tag']",
            OUT_OF_STEP,
        ],
    ),
    # Releases and the pending list.
    "the newest release is pending": (
        lambda t: (t.announce(), t.index(NEW_RELEASE)),
        [],
    ),
    "a release is not pending": (
        lambda t: (t.announce(), t.index()),
        [
            f"release {NEW_RELEASE} has neither an artefact under {NEW_LINEAGE}/ "
            "nor a pending entry"
        ],
    ),
    "an older release is pending": (
        lambda t: (t.announce(), shutil.rmtree(t.leaf), t.index(RELEASE, NEW_RELEASE)),
        [
            f"pending holds {RELEASE}, which is not the newest formal release "
            f"({NEW_RELEASE})"
        ],
    ),
    "a frozen release is pending": (
        lambda t: t.index(RELEASE),
        [f"release {RELEASE} is pending but already has an artefact"],
    ),
    "a pending release that nothing names": (
        lambda t: t.index(NEW_RELEASE),
        [
            f"pending release {NEW_RELEASE} is not in registry.yaml or "
            "CURRENT_SCHEMA_VERSIONS",
            f"pending holds {NEW_RELEASE}, which is not the newest formal release "
            f"({RELEASE})",
        ],
    ),
    # The registry and the two maps.
    "a release without a schema version": (
        lambda t: t.registry.update({NEW_RELEASE: None}),
        [
            f"release {NEW_RELEASE} has no schema_version in registry.yaml; give it "
            "one, or list it in PRE_SCHEMA_RELEASES"
        ],
    ),
    "a development lineage": (
        lambda t: (t.announce(lineage=DEV_LINEAGE), t.index(NEW_RELEASE)),
        [
            f"release {NEW_RELEASE}: lineage label {DEV_LINEAGE!r} is a development "
            "label, not a released one (YYYY.M)"
        ],
    ),
    "a release that only the registry names": (
        lambda t: (t.registry.update({NEW_RELEASE: "2026.9"}), t.index(NEW_RELEASE)),
        [
            "registry.yaml and CURRENT_SCHEMA_VERSIONS name different formal "
            f"releases: ['{NEW_RELEASE}']",
            f"release {NEW_RELEASE}: lineage label '2026.9' is not in SCHEMA_VERSIONS",
            f"pending release {NEW_RELEASE} is not in CURRENT_SCHEMA_VERSIONS",
        ],
    ),
    "exceptions that no longer hold": (
        lambda t: (t.registry.pop("2016a"), t.registry.update({"2025.7.6": "2025.7"})),
        [
            "pre-schema release 2016a (PRE_SCHEMA_RELEASES) is not in registry.yaml",
            "pre-schema release 2025.7.6 has schema_version '2025.7' in registry.yaml",
        ],
    ),
    # Its wrong label is not reported: the leaf is not looked into.
    "a leaf that the registry does not name": (
        lambda t: (t.freeze(NEW_LINEAGE, NEW_RELEASE, label="other"), t.index()),
        [
            f"{NEW_LEAF} is not a formal release with that schema_version in registry.yaml"
        ],
    ),
    # The files of a leaf.
    "no schema": (
        lambda t: (t.leaf / "schema.json").unlink(),
        [f"{LEAF}: missing schema.json"],
    ),
    "no manifest": (
        lambda t: ((t.leaf / "manifest.json").unlink(), t.index()),
        [f"{LEAF}: missing manifest.json"],
    ),
    "a third file": (
        lambda t: (t.leaf / "notes.txt").write_bytes(b""),
        [f"{LEAF}: holds files other than schema.json, manifest.json: notes.txt"],
    ),
    "a schema with spaces": (
        lambda t: _rewrite(t, "schema.json"),
        [f"{LEAF}/schema.json is not canonical"],
    ),
    "a manifest with spaces": (
        lambda t: _rewrite(t, "manifest.json"),
        [f"{LEAF}/manifest.json is not canonical"],
    ),
    "a schema edited after freezing": (
        lambda t: (t.leaf / "schema.json").write_bytes(
            inner.canonical_bytes({**SCHEMA, "title": "edited"})
        ),
        [f"{LEAF}/schema.json: digest mismatch"],
    ),
    "a schema that is no JSON": (
        lambda t: (t.freeze(schema=b"{\n"), t.index()),
        [f"{LEAF}/schema.json is not a JSON object"],
    ),
    "an open schema": (
        lambda t: (
            t.freeze(schema={**SCHEMA, **OPEN, "additionalProperties": {}}),
            t.index(),
        ),
        [f"{LEAF}/schema.json leaves 1 object schemas open, first #"],
    ),
    "a schema form without a rule": (
        lambda t: (t.freeze(schema={**SCHEMA, "not": 3}), t.index()),
        [
            f"{LEAF}/schema.json: #/not has a form the walker does not handle "
            "(int; expected schema)"
        ],
    ),
    # The manifest.
    "a manifest that is no JSON": (
        lambda t: ((t.leaf / "manifest.json").write_bytes(b"no\n"), t.index()),
        [NO_FILES],
    ),
    "no digests": (lambda t: _manifest_without(t, "files"), [NO_FILES]),
    "digests that are no object": (lambda t: _manifest(t, files=[]), [NO_FILES]),
    "a digest that is no text": (
        lambda t: _manifest(t, files={"schema.json": 42}),
        [NO_FILES],
    ),
    "a label of another leaf": (
        lambda t: _manifest(t, label="2025.10"),
        [f"{LEAF}/manifest.json: label is '2025.10', not '{LINEAGE}' as its path says"],
    ),
    "a release of another leaf": (
        lambda t: _manifest(t, release="2025.10.15"),
        [
            f"{LEAF}/manifest.json: release is '2025.10.15', not '{RELEASE}' as its "
            "path says"
        ],
    ),
    "another current schema version": (
        lambda t: _manifest(t, current_schema_version="0.1"),
        [f"{LEAF}: current_schema_version '0.1' is not '{LINEAGE}'"],
    ),
    "bases that are no lists": (
        lambda t: _manifest(t, bases={"Loose": "Section"}),
        [
            f"{LEAF}/manifest.json: bases is not a map of model name -> "
            "[base model names]"
        ],
    ),
    "no source": (
        lambda t: _manifest_without(t, "source"),
        [f"{LEAF}/manifest.json: no source (the commit the schema is exported from)"],
    ),
    "a source without evidence": (
        lambda t: _manifest(t, source={"commit": SOURCE["commit"]}),
        [
            f"{LEAF}/manifest.json: source is not an object with exactly commit and "
            "evidence"
        ],
    ),
    "a source with a short commit": (
        lambda t: _manifest(t, source={**SOURCE, "commit": "a" * 12}),
        [
            f"{LEAF}/manifest.json: source commit 'aaaaaaaaaaaa' is not a full "
            "40-character SHA"
        ],
    ),
    "a source with a commit in capitals": (
        lambda t: _manifest(t, source={**SOURCE, "commit": "A" * 40}),
        [
            f"{LEAF}/manifest.json: source commit '{'A' * 40}' is not a full "
            "40-character SHA"
        ],
    ),
    "a source with unknown evidence": (
        lambda t: _manifest(t, source={**SOURCE, "evidence": "tag"}),
        [
            f"{LEAF}/manifest.json: source evidence 'tag' is not one of "
            "wheel-commit-hash, release-build-run, wheel-build-time, "
            "sources-match-wheel"
        ],
    ),
}


@pytest.mark.parametrize(("change", "problems"), CHECKS.values(), ids=CHECKS)
def test_check_reports(tree: Tree, change, problems) -> None:
    change(tree)
    assert freezer.check() == problems


# ---------------------------------------------------------------------------
# Input-form supplements
# ---------------------------------------------------------------------------


def _forms(change) -> None:
    """Change the digests that ``input_forms/index.json`` records."""
    _edit(freezer.ARTEFACTS / FORMS_INDEX, change)


def _supplement(tree: Tree, *without: str, **sections) -> None:
    """Take fields out of the supplement and change others, its digest in step."""

    def change(forms: dict) -> None:
        for field in without:
            del forms[field]
        forms.update(sections)

    _edit(tree.root / FORMS, change)
    tree.index()


def _stebbs(schema: dict) -> dict:
    """The forms of a release that reads ``stebbs`` as ``schema``."""
    return {"ModelPhysics": {"stebbs": schema}}


def _without_errno(problems: list[str]) -> list[str]:
    """Cut the text of the operating system off."""
    return [problem.partition(": [Errno")[0] for problem in problems]


NO_SCHEMA_DIGEST = f"{FORMS}: missing or invalid schema.json digest in manifest.json"

# What is done to the tree -> every problem of its supplements.
SUPPLEMENTS = {
    "nothing": (lambda t: None, []),
    "no index": (
        lambda t: (t.root / FORMS_INDEX).unlink(),
        [f"{FORMS_INDEX} is missing"],
    ),
    "an index of other things than digests": (
        lambda t: _forms(lambda index: index.update({RELEASE: 1})),
        [f"{FORMS_INDEX} is not a JSON object of release digests"],
    ),
    "a supplement that is not listed": (
        lambda t: _forms(lambda index: index.pop(RELEASE)),
        [
            f"{FORMS_INDEX} has no entry for frozen release {RELEASE}",
            f"{FORMS} is not listed in {FORMS_INDEX}",
        ],
    ),
    "no supplement": (
        lambda t: (t.root / FORMS).unlink(),
        [f"{FORMS} is missing ({FORMS_INDEX} lists it)"],
    ),
    "another digest": (
        lambda t: _forms(lambda index: index.update({RELEASE: NO_DIGEST})),
        [f"{FORMS}: digest does not match {FORMS_INDEX}"],
    ),
    "no leaf": (
        lambda t: shutil.rmtree(t.leaf),
        [f"{FORMS}: {RELEASE} has no frozen artefact"],
    ),
    "a release in two lineages": (
        lambda t: shutil.copytree(t.leaf, t.root / NEW_LINEAGE / RELEASE),
        [f"duplicate release {RELEASE} in lineages {LINEAGE} and {NEW_LINEAGE}"],
    ),
    "no manifest": (
        lambda t: (t.leaf / "manifest.json").unlink(),
        [f"{FORMS}: cannot verify manifest.json schema digest"],
    ),
    "a manifest that is no JSON": (
        lambda t: (t.leaf / "manifest.json").write_bytes(b"{"),
        [NO_SCHEMA_DIGEST],
    ),
    "a manifest without the digest": (
        lambda t: _manifest(t, files={}),
        [NO_SCHEMA_DIGEST],
    ),
    "a manifest without digests": (
        lambda t: _manifest_without(t, "files"),
        [NO_SCHEMA_DIGEST],
    ),
    "a schema edited after freezing": (
        lambda t: (t.leaf / "schema.json").write_bytes(b"{}\n"),
        [NO_SCHEMA_DIGEST],
    ),
    "the supplement of another freeze": (
        lambda t: _supplement(
            t, release=NEW_RELEASE, package=None, schema_sha256=NO_DIGEST
        ),
        [
            f"{FORMS}: release is '{NEW_RELEASE}', not {RELEASE}",
            f"{FORMS}: package does not match the frozen wheel",
            f"{FORMS}: schema_sha256 does not match {LEAF}/manifest.json",
        ],
    ),
    "a supplement that does not say what it belongs to": (
        lambda t: _supplement(t, "release", "package", "schema_sha256"),
        [
            f"{FORMS}: release is None, not {RELEASE}",
            f"{FORMS}: package does not match the frozen wheel",
            f"{FORMS}: schema_sha256 does not match {LEAF}/manifest.json",
        ],
    ),
    "a manifest that does not name the wheel": (
        lambda t: _manifest_without(t, "package"),
        [f"{FORMS}: package does not match the frozen wheel"],
    ),
    "a bad section": (
        lambda t: _supplement(t, exclusive=[]),
        [f"{FORMS}: exclusive must be an object"],
    ),
    "a form that is no JSON Schema": (
        lambda t: _supplement(t, properties=_stebbs({"type": "invalid-type"})),
        [
            f"{FORMS}: invalid input schema: 'invalid-type' is not valid under any "
            "of the given schemas"
        ],
    ),
    "a form with a reference to nothing": (
        lambda t: _supplement(t, properties=_stebbs({"$ref": "#/$defs/Absent"})),
        [f"{FORMS}: unresolved local $ref '#/$defs/Absent'"],
    ),
    "a reference to nothing that a form hides": (
        lambda t: (
            t.freeze(
                schema={
                    **SCHEMA,
                    "$defs": {
                        "ModelPhysics": {
                            **CLOSED,
                            "properties": {"stebbs": {"$ref": "#/$defs/Absent"}},
                        }
                    },
                }
            ),
            _supplement(t, properties=_stebbs({})),
        ),
        [f"{FORMS}: unresolved local $ref '#/$defs/Absent'"],
    ),
}


@pytest.mark.parametrize(("change", "problems"), SUPPLEMENTS.values(), ids=SUPPLEMENTS)
def test_supplements_are_checked(tree: Tree, change, problems) -> None:
    change(tree)
    assert _without_errno(freezer.input_forms_problems()) == problems


MISSING = object()  # Stands for a section that the supplement does not have.
SPELLING_PAIRS = "must be a list of distinct spelling pairs"
FIELD_SCHEMAS = "must map field names to schema objects"


@pytest.mark.parametrize(
    ("sections", "error"),
    [
        *[
            ({section: MISSING}, f"{section} must be an object")
            for section in ("properties", "exclusive", "alternatives", "bookkeeping")
        ],
        ({"extra": {}}, "unknown input section ['extra']"),
        ({"package": {"wheel_sha256": "0"}}, "invalid wheel digest"),
        *[
            ({section: {"ModelPhysics": value}}, f"{section}.ModelPhysics {reason}")
            for section, value, reason in (
                ("properties", None, FIELD_SCHEMAS),
                ("properties", {"stebbs": []}, FIELD_SCHEMAS),
                ("exclusive", None, SPELLING_PAIRS),
                ("exclusive", [["stebbs"]], SPELLING_PAIRS),
                ("exclusive", [["stebbs", 1]], SPELLING_PAIRS),
                ("exclusive", [["stebbs", "stebbs"]], SPELLING_PAIRS),
                ("exclusive", [["stebbs", "other"]], "names an unknown spelling"),
                ("alternatives", [], "must be a schema object"),
                ("bookkeeping", None, "must be a schema object"),
            )
        ],
        (
            {"properties": {"Absent": {}}},
            "properties.Absent names an unknown definition",
        ),
        *[
            ({"rules": {**SUPPLEMENT["rules"], **rule}}, error)
            for rule, error in (
                ({"unknown": {}}, "invalid measured rules or unknown operation"),
                ({"version": True}, "unsupported input rules version"),
                (
                    {"inventory": {"ModelPhysics.unknown": "aliases"}},
                    "unknown before operation ModelPhysics.unknown: aliases",
                ),
                (
                    {"enums": {"absent": ["int"]}},
                    "enum rules must cover exactly the frozen enums",
                ),
                (
                    {"profiles": {"absent": {"bool": True}}},
                    "profile rules do not match the inventory",
                ),
                (
                    {"nonnull": {"ModelPhysics": ["absent"]}},
                    "invalid nonnull path in ModelPhysics",
                ),
                ({"folds": {"unknown": True}}, "missing or unknown fold operation"),
            )
        ],
    ],
)
def test_sections_of_a_supplement_are_checked(sections, error) -> None:
    forms = {**SUPPLEMENT, **sections}
    forms = {name: value for name, value in forms.items() if value is not MISSING}
    assert list(frozen_schema.input_section_errors(forms, SCHEMA["$defs"])) == [error]


def test_the_reader_refuses_the_supplement_that_the_check_reports(
    tree: Tree, monkeypatch
) -> None:
    monkeypatch.setattr(frozen_schema, "_artefacts_root", lambda: tree.root)
    assert frozen_schema.input_schema(RELEASE)
    _supplement(tree, rules={**SUPPLEMENT["rules"], "version": 2})
    assert freezer.input_forms_problems() == [
        f"{FORMS}: unsupported input rules version"
    ]
    with pytest.raises(frozen_schema.FrozenSchemaError):
        frozen_schema.input_schema(RELEASE)


# ---------------------------------------------------------------------------
# The command line, --check and --mark-pending
# ---------------------------------------------------------------------------


def test_main_check_reports_the_leaves_and_the_supplements(tree: Tree, capsys) -> None:
    assert freezer.main(["--check"]) == 0
    assert capsys.readouterr().out == (
        "frozen configuration schemas and input-form supplements: OK\n"
    )
    (tree.leaf / "notes.txt").write_bytes(b"")
    (tree.root / FORMS).unlink()
    assert freezer.main(["--check"]) == 1
    assert capsys.readouterr().err == (
        f"FAIL {LEAF}: holds files other than schema.json, manifest.json: notes.txt\n"
        f"FAIL {FORMS} is missing ({FORMS_INDEX} lists it)\n"
    )


@pytest.mark.parametrize(
    ("argv", "message"),
    [
        ([], "give one of --release, --check, "),
        (["--check", "--release", RELEASE], "give one of --release, --check, "),
        (["--check", "--force"], "--force applies to --release only"),
        (
            [
                "--release",
                RELEASE,
                "--release",
                NEW_RELEASE,
                "--source-commit",
                "a" * 40,
            ],
            "--source-commit applies to one --release only",
        ),
        (
            ["--check", "--source-commit", "a" * 40],
            "--source-commit applies to one --release only",
        ),
        (
            ["--check", "--base-ref", "upstream/master"],
            "--base-ref applies to --reexport and --release only",
        ),
    ],
)
def test_options_that_do_not_go_together_are_a_usage_error(
    capsys, argv, message
) -> None:
    with pytest.raises(SystemExit) as caught:
        freezer.main(argv)
    assert caught.value.code == 2
    assert message in capsys.readouterr().err


@pytest.mark.parametrize(
    "text",
    ["versions: [{tag\n", "versions:\n  - released: 2026\n"],
    ids=["yaml", "no tag"],
)
def test_an_unreadable_registry_is_one_fail_line(
    tmp_path: Path, monkeypatch, capsys, text
) -> None:
    registry = tmp_path / "registry.yaml"
    registry.write_text(text, encoding="utf-8")
    monkeypatch.setattr(freezer, "REGISTRY", registry)
    assert freezer.main(["--check"]) == 1
    (line,) = capsys.readouterr().err.splitlines()
    assert line.startswith("FAIL registry.yaml is not readable: ")


def test_a_missing_yaml_module_is_one_fail_line(monkeypatch, capsys) -> None:
    # A None entry in sys.modules makes `import yaml` raise ImportError.
    monkeypatch.setitem(sys.modules, "yaml", None)
    assert freezer.main(["--check"]) == 1
    assert capsys.readouterr().err == (
        "FAIL registry.yaml cannot be read: PyYAML is not installed\n"
    )


def test_mark_pending_adds_the_tag_to_the_canonical_index(tree: Tree, capsys) -> None:
    tree.announce()
    assert freezer.main(["--mark-pending", NEW_RELEASE]) == 0
    out = capsys.readouterr().out
    assert f"marked {NEW_RELEASE} pending" in out
    assert "frozen configuration schemas: OK" in out
    assert freezer.INDEX.read_bytes() == freezer.dump_json(
        freezer.build_index([NEW_RELEASE])
    )
    marked = tree.snapshot()
    assert freezer.main(["--mark-pending", NEW_RELEASE]) == 0
    assert "already pending" in capsys.readouterr().out
    assert tree.snapshot() == marked


def test_mark_pending_reports_what_the_pull_request_still_lacks(
    tree: Tree, capsys
) -> None:
    tree.registry[NEW_RELEASE] = NEW_LINEAGE
    assert freezer.main(["--mark-pending", NEW_RELEASE]) == 1
    assert freezer.read_pending() == [NEW_RELEASE]
    assert (
        f"FAIL pending release {NEW_RELEASE} is not in CURRENT_SCHEMA_VERSIONS"
        in capsys.readouterr().err
    )


@pytest.mark.parametrize(
    ("change", "tag", "message"),
    [
        (lambda t: None, RELEASE, f"{RELEASE} already has an artefact ({LEAF})"),
        (lambda t: None, "2026.12", "'2026.12' is not a release tag"),
        (lambda t: _pin(NO_DIGEST), NEW_RELEASE, f"{OUT_OF_STEP}; fix it first"),
        (
            lambda t: _edit(
                freezer.INDEX, lambda index: index.update(pending=["no-tag"])
            ),
            NEW_RELEASE,
            "pending holds entries that are not release tags: ['no-tag']",
        ),
        (lambda t: freezer.INDEX.unlink(), NEW_RELEASE, "index.json is missing or not"),
    ],
    ids=["frozen", "no tag", "index out of step", "malformed index", "no index"],
)
def test_mark_pending_refuses(tree: Tree, capsys, change, tag, message) -> None:
    tree.announce()
    change(tree)
    assert message in _refuses(tree, capsys, "--mark-pending", tag)


# ---------------------------------------------------------------------------
# The commit that a release was built from
# ---------------------------------------------------------------------------

# When the clone's first commit was made, and when the wheels were built.
COMMITTED = "2026-01-01T00:00:00Z"
BUILT = (2026, 1, 1, 12, 0, 0)

SOURCES = {
    "supy/data_model/model.py": b"X = 1\n",
    "supy/a.json": b"{}\n",
    "supy/b.yml": b"b: 1\n",
    "supy/c.yaml": b"c: 1\n",
}
IN_WHEEL = {
    **SOURCES,
    # What the build writes is not compared with the commit.
    "supy/supy_driver.py": b"generated\n",
    "supy/_vendor/f90wrap/runtime.py": b"vendored\n",
    "supy/knowledge/pack/current/manifest.json": b"{}\n",
    "supy/_supy_driver.so": b"binary",
}


def _git(*args: str, date: str = COMMITTED) -> str:
    """Run git in the clone; a commit that it makes has ``date``."""
    env = {**os.environ, "GIT_AUTHOR_DATE": date, "GIT_COMMITTER_DATE": date}
    command = ["git", "-C", str(freezer.REPO), *args]
    done = subprocess.run(command, check=True, capture_output=True, text=True, env=env)
    return done.stdout.strip()


def _commit(date: str = COMMITTED) -> str:
    """Commit all that the clone holds; return the commit."""
    _git("add", "-A")
    _git("commit", "-q", "--allow-empty", "-m", "a change", date=date)
    return _git("rev-parse", "HEAD")


@pytest.fixture
def base_commit(tree: Tree, monkeypatch: pytest.MonkeyPatch) -> str:
    """Commit the tree, with a pending release, and a package; return the commit."""
    for name in ("GIT_DIR", "GIT_WORK_TREE", "GIT_INDEX_FILE"):
        monkeypatch.delenv(name, raising=False)
    monkeypatch.setenv("GIT_CONFIG_GLOBAL", os.devnull)
    monkeypatch.setenv("GIT_CONFIG_NOSYSTEM", "1")
    for person in ("AUTHOR", "COMMITTER"):
        monkeypatch.setenv(f"GIT_{person}_NAME", "t")
        monkeypatch.setenv(f"GIT_{person}_EMAIL", "t@t")
    tree.announce()
    tree.index(NEW_RELEASE)
    for name, data in SOURCES.items():
        path = freezer.REPO / "src" / name
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_bytes(data)
    _git("init", "-q")
    _git("commit", "-q", "--allow-empty", "-m", "before the first artefact")
    return _commit()


def _wheel(path: Path, files=IN_WHEEL, *, commit=None, scm="", built=BUILT) -> Path:
    """Write a wheel that names ``commit``, if any, in its _version_scm.py.

    ``built`` is the time that each file carries, or a time for each file.
    """
    if commit is not None:
        scm = f"__version__ = '1'\n__commit_hash__ = commit_hash = {commit!r}\n"
    path.parent.mkdir(parents=True, exist_ok=True)
    with zipfile.ZipFile(path, "w") as wheel:
        for name, data in {"supy/_version_scm.py": scm, **files}.items():
            time = built.get(name, BUILT) if isinstance(built, dict) else built
            wheel.writestr(zipfile.ZipInfo(name, date_time=time), data)
    return path


def test_the_source_is_the_commit_that_the_wheel_names(
    base_commit: str, tmp_path: Path
) -> None:
    wheel = _wheel(tmp_path / "w.whl", files={}, commit=base_commit[:7])
    record = {"commit": base_commit, "evidence": "wheel-commit-hash"}
    assert freezer.release_source(wheel) == record
    assert freezer.release_source(wheel, base_commit) == record


@pytest.mark.parametrize("named", [None, "unknown"], ids=["nothing", "no commit"])
def test_the_source_is_inferred_from_the_build_time(
    base_commit: str, tmp_path: Path, capsys, named
) -> None:
    """The newest commit of the main line that is no later than the wheel."""
    main = _git("rev-parse", "--abbrev-ref", "HEAD")
    _git("checkout", "-q", "-b", "side")
    _commit("2026-01-01T06:00:00Z")
    _git("checkout", "-q", main)
    midnight = "2026-01-02T00:00:00Z"
    _git("merge", "-q", "--no-ff", "-m", "a merge", "side", date=midnight)
    wheel = _wheel(tmp_path / "w.whl", commit=named)
    assert freezer.wheel_build_time(wheel) == datetime(*BUILT, tzinfo=UTC)
    assert freezer.release_source(wheel, base_ref="HEAD") == {
        "commit": base_commit,
        "evidence": "wheel-build-time",
    }
    assert not capsys.readouterr().err

    # A commit of the same second is taken, and the base may be stale.
    later = _wheel(tmp_path / "later.whl", built=(2026, 1, 2, 0, 0, 0))
    assert freezer.wheel_build_commit(later, "HEAD") == _git("rev-parse", "HEAD")
    assert capsys.readouterr().err == (
        "warning: the build commit inferred for later.whl is the tip of HEAD; "
        "fetch HEAD if it may be stale\n"
    )


def test_a_given_source_needs_the_files_of_the_wheel(
    base_commit: str, tmp_path: Path
) -> None:
    later = _commit("2026-01-02T00:00:00Z")
    wheel = _wheel(tmp_path / "w.whl")
    for commit, evidence in (
        (base_commit, "wheel-build-time"),
        (later, "sources-match-wheel"),
    ):
        record = freezer.release_source(wheel, commit, base_ref="HEAD")
        assert record == {"commit": commit, "evidence": evidence}


OTHER_COMMIT = "b" * 40


@pytest.mark.parametrize(
    ("wheel", "options", "message"),
    [
        (
            {"scm": "__commit_hash__ = compute()\n"},
            {},
            "supy/_version_scm.py does not give __commit_hash__ as a literal",
        ),
        (
            {"commit": "abcdef0"},
            {},
            "abcdef0, which git cannot resolve to one commit in this clone",
        ),
        (
            {"commit": "{commit:.7}"},
            {"source_commit": OTHER_COMMIT},
            f"--source-commit {OTHER_COMMIT} is not the commit {{commit}} that w.whl",
        ),
        (
            {},
            {"source_commit": "{commit:.12}"},
            "is not a full 40-character commit SHA",
        ),
        (
            {},
            {"source_commit": OTHER_COMMIT},
            f"commit {OTHER_COMMIT} is not in this clone; fetch the history of HEAD",
        ),
        (
            {"files": {**IN_WHEEL, **dict.fromkeys(SOURCES, b"other\n")}},
            {"source_commit": "{commit}"},
            "the sources in w.whl do not match commit {commit}: 4 files differ, first "
            "supy/a.json, supy/b.yml, supy/c.yaml, supy/data_model/model.py",
        ),
        (
            {"files": {**IN_WHEEL, "supy/extra.py": b""}},
            {},
            "do not match commit {commit}: 1 files differ, first supy/extra.py "
            "(absent at the commit)",
        ),
        (
            # The first file has another time, and so has the last one.
            {
                "built": {
                    "supy/_version_scm.py": (2026, 1, 1, 12, 0, 2),
                    "supy/_supy_driver.so": (2026, 1, 1, 12, 0, 4),
                }
            },
            {},
            "w.whl: its files carry 3 different timestamps",
        ),
        (
            {"built": (2025, 12, 31, 23, 59, 58)},
            {},
            "no first-parent commit of HEAD was made at or before "
            "2025-12-31T23:59:58Z, when w.whl was built",
        ),
        (
            {},
            {"base_ref": "no-such-ref"},
            "base ref no-such-ref is not a commit in this clone",
        ),
    ],
    ids=[
        "hash is no literal",
        "wheel names an unknown commit",
        "wheel names another commit",
        "abbreviated",
        "not in the clone",
        "a file differs",
        "a file is not in the commit",
        "three build times",
        "built before the first commit",
        "unknown base",
    ],
)
def test_a_source_that_the_wheel_does_not_show_is_refused(
    base_commit: str, tmp_path: Path, wheel, options, message
) -> None:
    def fill(values: dict) -> dict:
        return {
            key: value.format(commit=base_commit) if isinstance(value, str) else value
            for key, value in values.items()
        }

    made = _wheel(tmp_path / "w.whl", **fill(wheel))
    with pytest.raises(
        freezer.FreezeFailure, match=re.escape(message.format(commit=base_commit))
    ):
        freezer.release_source(made, **{"base_ref": "HEAD", **fill(options)})


def test_a_committed_source_changes_only_with_force(
    base_commit: str, tmp_path: Path
) -> None:
    committed = {"commit": "c" * 40, "evidence": "release-build-run"}
    wheel = _wheel(tmp_path / "w.whl")
    assert freezer.release_source(wheel, committed=committed) == committed
    assert freezer.release_source(wheel, "c" * 40, committed=committed) == committed
    named = _wheel(tmp_path / "named.whl", commit=base_commit[:7])
    for made, given, name in (
        (wheel, base_commit, "--source-commit"),
        (named, None, "named.whl"),
    ):
        with pytest.raises(
            freezer.FreezeFailure, match=f"^{name} names commit {base_commit}, but"
        ):
            freezer.release_source(made, given, committed=committed)
    for made, evidence in ((named, "wheel-commit-hash"), (wheel, "wheel-build-time")):
        forced = freezer.release_source(
            made, committed=committed, force=True, base_ref="HEAD"
        )
        assert forced == {"commit": base_commit, "evidence": evidence}


LINUX = "manylinux2014_x86_64.manylinux_2_17_x86_64"


@pytest.mark.parametrize(
    ("tags", "chosen"),
    [
        (
            [
                "cp312-cp312-macosx_11_0_arm64",
                "cp312-cp312-manylinux2014_aarch64",
                f"cp311-cp311-{LINUX}",
                f"cp312-cp312-{LINUX}",
                f"cp39-abi3-{LINUX}",
            ],
            f"cp312-cp312-{LINUX}",
        ),
        (["cp39-abi3-macosx_11_0_arm64", f"cp39-abi3-{LINUX}"], f"cp39-abi3-{LINUX}"),
        (["cp312-cp312-macosx_11_0_arm64", f"cp311-cp311-{LINUX}"], None),
    ],
    ids=["cp312", "abi3", "none"],
)
def test_the_build_time_is_read_from_a_linux_wheel(tags, chosen) -> None:
    names = ["supy-1.tar.gz", *(f"supy-1-{tag}.whl" for tag in tags)]
    release = {"files": [{"filename": name} for name in names]}
    if chosen is None:
        with pytest.raises(
            freezer.FreezeFailure, match="has no cp312 or abi3 manylinux"
        ):
            freezer.reference_wheel_file("1", release)
    else:
        file = freezer.reference_wheel_file("1", release)
        assert file == {"filename": f"supy-1-{chosen}.whl"}


# ---------------------------------------------------------------------------
# --release
# ---------------------------------------------------------------------------

# What the export of a release returns: the closed schema and a record of the
# environment and the package that wrote it.
RECORD = {
    **{key: MANIFEST[key] for key in ("bases", "opened_before_closing")},
    **{key: MANIFEST[key] for key in ("python", "pydantic", "pydantic_core")},
    "package_version": NEW_RELEASE,
    "current_schema_version": NEW_LINEAGE,
}
EXPORT = (inner.canonical_bytes(SCHEMA), RECORD)
REAL_EXPORT, REAL_SOURCE = freezer.export, freezer.release_source


def _install(
    monkeypatch,
    python=None,
    *,
    wheel="supy.whl",
    files=(),
    cutoff="2026-02-01T00:00:00Z",
):
    """Take ``python`` for the environment of the release instead of installing one."""
    release = {"files": files, "exclude_newer": cutoff}
    monkeypatch.setattr(freezer, "pypi_release", lambda version: release)
    monkeypatch.setattr(
        freezer,
        "install_release",
        lambda version, work, release: (
            python,
            {"filename": wheel, "sha256": hashlib.sha256(wheel.encode()).hexdigest()},
        ),
    )


@pytest.fixture
def pending(tree: Tree, monkeypatch: pytest.MonkeyPatch) -> Tree:
    """A tree with a release that is ready to be frozen, and what it exports."""
    tree.announce()
    tree.index(NEW_RELEASE)
    _install(monkeypatch)
    monkeypatch.setattr(freezer, "export", lambda python: EXPORT)
    monkeypatch.setattr(
        freezer,
        "release_source",
        lambda wheel, source_commit=None, committed=None, **_: dict(
            committed or SOURCE
        ),
    )
    return tree


# The package of a release that exports what its export.json holds.
PACKAGE = {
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


def _package(folder: Path, loose: dict) -> Path:
    """Write the package with ``loose`` as the definition of ``Loose``."""
    export = {
        "type": "object",
        "properties": {"loose": {"$ref": "#/$defs/Loose"}},
        "$defs": {"Loose": loose},
    }
    files = {**PACKAGE, "supy/data_model/export.json": json.dumps(export)}
    for name, text in files.items():
        path = folder / name
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text, encoding="utf-8")
    return folder


def _interpreter(folder: Path, *search: Path) -> Path:
    """Write an interpreter that finds ``search`` before the site directories.

    It runs with ``-S``, so no ``.pth`` file is read and an editable install of
    the real supy cannot take the place of the package.
    """
    paths = sysconfig.get_paths()
    found = dict.fromkeys([*map(str, search), paths["purelib"], paths["platlib"]])
    python = folder / "python"
    python.write_text(
        f"#!/bin/sh\nPYTHONPATH='{':'.join(found)}' exec '{sys.executable}' -S \"$@\"\n",
        encoding="utf-8",
    )
    python.chmod(0o755)
    return python


@posix_only
@pytest.mark.os_compat
def test_release_writes_the_leaf_and_drops_the_tag_from_pending(
    pending: Tree, tmp_path: Path, monkeypatch
) -> None:
    """Here the export itself runs, on the package above."""
    _install(monkeypatch, _interpreter(tmp_path, _package(tmp_path / "package", OPEN)))
    monkeypatch.setattr(freezer, "export", REAL_EXPORT)
    assert freezer.main(["--release", NEW_RELEASE]) == 0
    leaf = pending.root / NEW_LEAF
    schema = _read(leaf / "schema.json")
    assert schema["additionalProperties"] is False
    assert schema["$defs"] == {"Loose": CLOSED}
    manifest = _read(leaf / "manifest.json")
    assert manifest["opened_before_closing"] == ["#", "Loose"]
    # Reached through Optional and list annotations; Plain has no base model
    # other than BaseModel, so it is left out.
    assert manifest["bases"] == {"Loose": ["Section"], "SUEWSConfig": ["Section"]}
    assert manifest["source"] == SOURCE
    assert freezer.read_pending() == []
    assert freezer.check() == []


def test_the_manifest_records_how_the_leaf_was_made(pending: Tree) -> None:
    assert freezer.main(["--release", NEW_RELEASE]) == 0
    assert _read(pending.root / NEW_LEAF / "manifest.json") == {
        "label": NEW_LINEAGE,
        "release": NEW_RELEASE,
        "current_schema_version": NEW_LINEAGE,
        "files": {"schema.json": freezer.digest_bytes(EXPORT[0])},
        "export": (
            "SUEWSConfig.model_json_schema(), closed by "
            "freeze_configuration_schema_inner.close_schema"
        ),
        "bases": {"ModelPhysics": ["Section"]},
        "opened_before_closing": ["#"],
        "python": "3.12.0",
        "pydantic": "2.0.0",
        "pydantic_core": "2.1.0",
        "package": {
            "name": "supy",
            "version": NEW_RELEASE,
            "wheel": "supy.whl",
            "wheel_sha256": hashlib.sha256(b"supy.whl").hexdigest(),
            "exclude_newer": "2026-02-01T00:00:00Z",
        },
        "generator": "scripts/data_model/freeze_configuration_schema.py",
        "source": SOURCE,
    }


@posix_only
@pytest.mark.os_compat
def test_release_refuses_an_export_that_stays_open(
    pending: Tree, tmp_path: Path, monkeypatch, capsys
) -> None:
    untyped = {"properties": {"x": {"type": "number"}}}
    _install(
        monkeypatch, _interpreter(tmp_path, _package(tmp_path / "package", untyped))
    )
    monkeypatch.setattr(freezer, "export", REAL_EXPORT)
    assert "still open to other keys after closing: #/$defs/Loose" in _refuses(
        pending, capsys, "--release", NEW_RELEASE
    )


@posix_only
@pytest.mark.os_compat
def test_export_reads_a_source_tree_without_running_its_init(tmp_path: Path) -> None:
    """The interpreter finds pydantic but no supy; the tree has the package.

    It is laid out as in older releases, with the class and the version elsewhere.
    """
    package = _package(tmp_path / "tree", OPEN) / "supy"
    (package / "__init__.py").write_text("raise ImportError\n", encoding="utf-8")
    data_model = package / "data_model"
    (data_model / "__init__.py").rename(data_model / "core.py")
    (data_model / "__init__.py").touch()
    (data_model / "configuration").rename(data_model / "schema")
    schema, record = freezer.export(
        _interpreter(tmp_path), source=(package, NEW_RELEASE)
    )
    assert json.loads(schema)["$defs"]["Loose"] == CLOSED
    assert record["package_version"] == NEW_RELEASE
    assert record["current_schema_version"] == NEW_LINEAGE
    assert record["supy_file"] == str(package / "__init__.py")
    assert [record[key] for key in ("python", "pydantic", "pydantic_core")] == [
        ".".join(map(str, sys.version_info[:3])),
        pydantic.VERSION,
        pydantic_core.__version__,
    ]


@pytest.mark.parametrize("differ", ["bytes", "bases"])
def test_export_refuses_two_runs_that_differ(
    tmp_path: Path, monkeypatch, differ
) -> None:
    runs = []

    def run(command, **kwargs):
        runs.append(command)
        number = {"bytes": 0, "bases": 0, differ: len(runs)}
        schema, out = (
            Path(command[command.index(option) + 1]) for option in ("--schema", "--out")
        )
        schema.write_text(str(number["bytes"]), encoding="utf-8")
        bases = {"A": [f"B{number['bases']}"]}
        out.write_text(json.dumps({"bases": bases}), encoding="utf-8")
        return subprocess.CompletedProcess(command, 0, stdout="", stderr="")

    monkeypatch.setattr(subprocess, "run", run)
    with pytest.raises(freezer.FreezeFailure, match=f"gave different {differ}"):
        freezer.export(tmp_path / "python")
    assert len(runs) == 2


def test_release_checks_the_tree_before_it_installs_anything(
    pending: Tree, monkeypatch, capsys
) -> None:
    index = freezer.build_index([NEW_RELEASE])
    index["lineages"][LINEAGE][RELEASE] = NO_DIGEST
    freezer.INDEX.write_bytes(freezer.dump_json(index))
    monkeypatch.setattr(
        freezer, "pypi_release", lambda version: pytest.fail("nothing may be fetched")
    )
    assert OUT_OF_STEP in _refuses(pending, capsys, "--release", NEW_RELEASE)


@pytest.mark.parametrize("case", ["a file cannot be written", "the check fails"])
def test_a_freeze_that_fails_is_left_to_git_to_undo(
    pending: Tree, monkeypatch, capsys, case
) -> None:
    if case == "the check fails":
        schema, record = EXPORT
        monkeypatch.setattr(freezer, "export", lambda python: (schema + b"\n", record))
        message = f"{NEW_LEAF}/schema.json is not canonical"
    else:
        (pending.root / NEW_LINEAGE).write_text("in the way", encoding="utf-8")
        message = "writing stopped at "
    assert freezer.main(["--release", NEW_RELEASE]) == 1
    (line,) = capsys.readouterr().err.splitlines()
    assert line.startswith("FAIL ")
    assert message in line
    assert freezer.UNDO in line


def test_release_keeps_a_frozen_leaf_that_only_another_machine_would_change(
    pending: Tree, monkeypatch, capsys
) -> None:
    assert freezer.main(["--release", NEW_RELEASE]) == 0
    frozen = pending.snapshot()
    schema, record = EXPORT
    kept = f"unchanged {NEW_RELEASE} as {NEW_LEAF}: {len(schema)} bytes"
    capsys.readouterr()
    assert freezer.main(["--release", NEW_RELEASE]) == 0
    assert capsys.readouterr().out == f"{kept}\n"

    # The same schema from another interpreter, wheel and dependency cut-off.
    versions = dict.fromkeys(("python", "pydantic", "pydantic_core"), "9.9.9")
    _install(monkeypatch, wheel="other.whl", cutoff="2026-03-01T00:00:00Z")
    monkeypatch.setattr(
        freezer, "export", lambda python: (schema, {**record, **versions})
    )
    for option in ([], ["--force"]):
        assert freezer.main(["--release", NEW_RELEASE, *option]) == 0
        assert capsys.readouterr().out == (
            f"{kept}; the environment record in manifest.json differs and the "
            "committed one was kept\n"
        )
        assert pending.snapshot() == frozen


@pytest.mark.parametrize(
    ("schema", "record", "differs"),
    [
        ({**SCHEMA, "title": "changed"}, {}, "schema.json, manifest.json (files);"),
        (SCHEMA, {"bases": {"Loose": ["Other"]}}, "manifest.json (bases);"),
    ],
    ids=["schema", "bases"],
)
def test_release_changes_a_frozen_leaf_only_with_force(
    pending: Tree, monkeypatch, capsys, schema, record, differs
) -> None:
    assert freezer.main(["--release", NEW_RELEASE]) == 0
    export = (inner.canonical_bytes(schema), {**RECORD, **record})
    monkeypatch.setattr(freezer, "export", lambda python: export)
    line = _refuses(pending, capsys, "--release", NEW_RELEASE)
    assert f"is already frozen and the new export differs in {differs}" in line
    assert freezer.main(["--release", NEW_RELEASE, "--force"]) == 0
    leaf = pending.root / NEW_LEAF
    assert (leaf / "schema.json").read_bytes() == export[0]
    assert _read(leaf / "manifest.json")["bases"] == export[1]["bases"]
    assert freezer.check() == []


def test_release_carries_the_committed_source_forward(
    pending: Tree, tmp_path: Path, monkeypatch, capsys
) -> None:
    """The wheel names no commit and none is given: the committed record stays."""
    assert freezer.main(["--release", NEW_RELEASE]) == 0
    committed = {"commit": "c" * 40, "evidence": "release-build-run"}
    manifest = pending.root / NEW_LEAF / "manifest.json"
    _edit(manifest, lambda data: data.update(source=committed))
    pending.index()
    frozen = pending.snapshot()
    monkeypatch.setattr(freezer, "release_source", REAL_SOURCE)
    _wheel(tmp_path / "work" / "wheels" / "supy.whl", files={})
    argv = ["--release", NEW_RELEASE, "--work-dir", str(tmp_path / "work")]
    capsys.readouterr()
    assert freezer.main(argv) == 0
    assert capsys.readouterr().out.startswith(f"unchanged {NEW_RELEASE} as ")
    assert pending.snapshot() == frozen
    line = _refuses(pending, capsys, *argv, "--source-commit", "d" * 40)
    assert "give --force only to fix it" in line


def test_release_infers_the_source_from_the_linux_wheel(
    tree: Tree, base_commit: str, tmp_path: Path, monkeypatch
) -> None:
    """Not from the installed wheel: on macOS its files carry several times."""
    pypi, work = tmp_path / "pypi", tmp_path / "work"
    installed = f"supy-{NEW_RELEASE}-cp312-cp312-macosx_11_0_arm64.whl"
    linux = f"supy-{NEW_RELEASE}-cp312-cp312-{LINUX}.whl"
    _wheel(work / "wheels" / installed, built={"supy/a.json": (2026, 1, 1, 12, 0, 2)})
    file = {
        "filename": linux,
        "sha256": hashlib.sha256(_wheel(pypi / linux).read_bytes()).hexdigest(),
        "url": f"https://pypi.invalid/{linux}",
    }
    _install(monkeypatch, wheel=installed, files=[file])
    monkeypatch.setattr(
        freezer,
        "_fetch",
        lambda url, what, timeout: (pypi / url.rsplit("/", 1)[1]).read_bytes(),
    )
    monkeypatch.setattr(freezer, "export", lambda python: EXPORT)
    argv = ["--release", NEW_RELEASE, "--base-ref", "HEAD", "--work-dir", str(work)]
    assert freezer.main(argv) == 0
    manifest = tree.root / NEW_LEAF / "manifest.json"
    inferred = {"commit": base_commit, "evidence": "wheel-build-time"}
    assert _read(manifest)["source"] == inferred

    # With --force it also takes the place of another record.
    _edit(manifest, lambda data: data.update(source={**inferred, "commit": "c" * 40}))
    tree.index()
    assert freezer.main([*argv, "--force"]) == 0
    assert _read(manifest)["source"] == inferred


def test_release_hands_its_options_on(monkeypatch) -> None:
    seen = {}
    monkeypatch.setattr(
        freezer, "freeze_releases", lambda versions, work, **kw: seen.update(kw)
    )
    argv = ["--release", RELEASE, "--force", "--base-ref", "upstream/master"]
    assert freezer.main([*argv, "--source-commit", "a" * 40]) == 0
    assert seen == {
        "force": True,
        "base_ref": "upstream/master",
        "source_commit": "a" * 40,
    }


@pytest.mark.parametrize(
    ("record", "message"),
    [
        ({"package_version": "2026.2.0"}, "environment has supy 2026.2.0"),
        (
            {"current_schema_version": "0.1"},
            f"supy {NEW_RELEASE} carries CURRENT_SCHEMA_VERSION '0.1', "
            f"expected '{NEW_LINEAGE}'",
        ),
    ],
    ids=["package version", "schema version"],
)
def test_release_refuses_an_environment_that_is_not_the_release(
    pending: Tree, monkeypatch, capsys, record, message
) -> None:
    export = (EXPORT[0], {**RECORD, **record})
    monkeypatch.setattr(freezer, "export", lambda python: export)
    assert _refuses(pending, capsys, "--release", NEW_RELEASE) == f"FAIL {message}"


@pytest.mark.parametrize(
    ("change", "message"),
    [
        (
            lambda t: None,
            "is not a formal release with a schema_version in registry.yaml",
        ),
        (
            lambda t: t.announce(lineage=DEV_LINEAGE),
            "development labels are not frozen",
        ),
        (
            lambda t: t.registry.update({NEW_RELEASE: NEW_LINEAGE}),
            "is not a release in CURRENT_SCHEMA_VERSIONS",
        ),
        (lambda t: t.announce(lineage="2026.9"), "is not in SCHEMA_VERSIONS"),
    ],
    ids=["unknown", "development label", "no constant", "unknown lineage"],
)
def test_a_release_that_the_maps_do_not_hold_has_no_lineage(
    tree: Tree, change, message
) -> None:
    change(tree)
    with pytest.raises(freezer.FreezeFailure, match=message):
        freezer.release_lineage(NEW_RELEASE)


def test_the_newest_release_is_found_by_number(monkeypatch) -> None:
    names = ["2026.6.5", "2025.11.20", "2026.10.2", "2026.9.30"]
    releases = dict.fromkeys(names, "a lineage")
    monkeypatch.setattr(freezer, "release_lineages", lambda: dict(releases))
    assert freezer.newest_release() == "2026.10.2"
    releases["2026.10.2.1"] = "a lineage"
    assert freezer.newest_release() == "2026.10.2.1"


# ---------------------------------------------------------------------------
# PyPI, uv and the wheel
# ---------------------------------------------------------------------------


def test_a_release_that_pypi_does_not_have_yet_is_refused(monkeypatch) -> None:
    def not_found(url, timeout):
        raise freezer.urllib.error.HTTPError(url, 404, "Not Found", None, None)

    monkeypatch.setattr(freezer.urllib.request, "urlopen", not_found)
    with pytest.raises(freezer.FreezeFailure) as caught:
        freezer.pypi_release(NEW_RELEASE)
    assert str(caught.value).startswith(f"supy {NEW_RELEASE} on PyPI")
    assert "answered HTTP 404" in str(caught.value)


@pytest.mark.parametrize(
    ("command", "message"),
    [
        (["no-such-program", "venv"], "no-such-program is not on PATH"),
        (
            [sys.executable, "-c", "raise SystemExit(2)", "x"],
            f"{sys.executable} -c raise SystemExit(2) ... failed with exit status 2",
        ),
    ],
    ids=["missing", "fails"],
)
def test_a_program_that_fails_is_refused_by_name(command, message) -> None:
    with pytest.raises(freezer.FreezeFailure, match=re.escape(message)):
        freezer._run(command)


WHEEL = f"supy-{NEW_RELEASE}-cp312-abi3-manylinux_2_28_x86_64.whl"


@pytest.fixture
def commands(monkeypatch: pytest.MonkeyPatch) -> list[list[str]]:
    """Stand in for PyPI and for every program; return the commands that are run."""
    files = [
        {
            "filename": name,
            "digests": {"sha256": hashlib.sha256(b"the wheel").hexdigest()},
            "upload_time_iso_8601": uploaded,
            "url": f"https://files.example/{name}",
        }
        # Not in the order of the uploads.
        for name, uploaded in (
            ("supy.zip", "2026-02-01T08:00:00.000000Z"),
            ("supy.tar.gz", "2026-02-01T09:30:15.123456Z"),
            (WHEEL, "2026-02-01T09:00:00.000000Z"),
        )
    ]
    answers = {
        f"https://pypi.org/pypi/supy/{NEW_RELEASE}/json": json.dumps({"urls": files}),
        f"https://files.example/{WHEEL}": "the wheel",
    }
    commands = []

    def run(command, **_):
        commands.append(command)
        tags = "cp312-abi3-manylinux_2_28_x86_64\n"
        return subprocess.CompletedProcess(command, 0, stdout=tags)

    monkeypatch.setattr(freezer, "_run", run)
    monkeypatch.setattr(
        freezer.urllib.request,
        "urlopen",
        lambda url, timeout: io.BytesIO(answers[url].encode()),
    )
    return commands


def test_a_reexport_has_the_dependencies_of_the_first_export(
    commands: list[list[str]], tmp_path: Path
) -> None:
    """They are as of the hour after the last upload; supy itself is taken out."""
    release = freezer.pypi_release(NEW_RELEASE)
    assert release["exclude_newer"] == "2026-02-01T10:30:15Z"

    recorded = {"package": {"exclude_newer": "2026-01-01T00:00:00Z"}}
    python = freezer.reexport_environment(NEW_RELEASE, recorded, tmp_path)
    assert commands.pop(2)[:2] == [str(python), "-I"]  # Which wheels fit?
    install = ["uv", "pip", "install", "--quiet", "--python", str(python)]
    install += ["--exclude-newer", "2026-01-01T00:00:00Z"]
    wheel = str(tmp_path / "wheels" / WHEEL)
    assert commands == [
        ["uv", "venv", "--quiet", "--python", "3.12", str(python.parents[1])],
        [*install, "packaging"],
        [*install, "--reinstall-package", "supy", wheel, "jsonschema", "pyyaml"],
        ["uv", "pip", "uninstall", "--quiet", "--python", str(python), "supy"],
    ]


def test_a_wheel_with_another_digest_than_pypi_is_not_installed(
    commands: list[list[str]], tmp_path: Path
) -> None:
    release = freezer.pypi_release(NEW_RELEASE)
    release["files"].reverse()  # The wheel is found as the first file too.
    for file in release["files"]:
        file["sha256"] = "0" * 64
    with pytest.raises(freezer.FreezeFailure, match="sha256 does not match PyPI"):
        freezer.install_release(NEW_RELEASE, tmp_path, release)
    assert not [part for command in commands for part in command if WHEEL in part]


# ---------------------------------------------------------------------------
# --reexport
# ---------------------------------------------------------------------------


def _reexports(monkeypatch, tree: Tree, commit: str, export=None) -> list:
    """Record ``commit`` as the source of the leaf; stand in for its re-export.

    It gives ``export``, or what the leaf holds. The list returned grows with every
    environment and package that is asked for.
    """
    _manifest(tree, source={"commit": commit, "evidence": "wheel-commit-hash"})
    schema, manifest = tree.leaf / "schema.json", tree.leaf / "manifest.json"
    export = export or (schema.read_bytes(), _read(manifest))
    asked = []
    monkeypatch.setattr(
        freezer, "reexport_environment", lambda release, *_: asked.append(release)
    )
    versions = {key: MANIFEST[key] for key in ("pydantic", "pydantic_core")}
    monkeypatch.setattr(freezer, "environment_versions", lambda python: versions)

    def read(python, source):
        root, release = source
        asked.append((release, (root / "data_model" / "model.py").read_bytes()))
        return export

    monkeypatch.setattr(freezer, "export", read)
    return asked


def test_reexport_reads_the_package_at_the_commit_of_the_leaf(
    tree: Tree, base_commit: str, monkeypatch, capsys
) -> None:
    """Not what a later commit, or the working tree, makes of it."""
    asked = _reexports(monkeypatch, tree, base_commit)
    (freezer.REPO / "src" / "supy" / "data_model" / "model.py").write_bytes(b"X = 2\n")
    _commit()
    assert freezer.main(["--reexport", "--base-ref", base_commit]) == 0
    assert asked == [RELEASE, (RELEASE, SOURCES["supy/data_model/model.py"])]
    assert f"re-export of {LEAF} reproduces schema.json" in capsys.readouterr().out


@pytest.mark.parametrize(
    ("commit", "shallow", "message"),
    [
        ("later", False, "is not an ancestor of {base}"),
        (
            "later",
            True,
            "is not an ancestor of {base}; this clone is shallow, and the check "
            "needs the full history of {base}",
        ),
        (
            OTHER_COMMIT,
            False,
            "is not in this clone; fetch the history of {base} and retry (the "
            "freezer never fetches a commit by its SHA)",
        ),
    ],
    ids=["not an ancestor", "shallow", "not in the clone"],
)
def test_reexport_runs_no_code_of_a_commit_that_the_base_does_not_hold(
    tree: Tree, base_commit: str, monkeypatch, capsys, commit, shallow, message
) -> None:
    commit = _commit() if commit == "later" else commit
    asked = _reexports(monkeypatch, tree, commit)
    git, calls = freezer._git, []
    monkeypatch.setattr(
        freezer, "_git", lambda *args, **kw: calls.append(args[0]) or git(*args, **kw)
    )
    monkeypatch.setattr(freezer, "is_shallow", lambda: shallow)
    line = _refuses(tree, capsys, "--reexport", RELEASE, "--base-ref", base_commit)
    assert line == f"FAIL {LEAF}: commit {commit} {message.format(base=base_commit)}"
    assert asked == []
    assert "fetch" not in calls


def test_reexport_reports_every_difference(
    tree: Tree, base_commit: str, monkeypatch, capsys
) -> None:
    frozen = _read(tree.leaf / "manifest.json")["files"]["schema.json"]
    exported = b'{"type":"object"}\n'
    record = {"bases": {}, "opened_before_closing": [], "current_schema_version": "0.1"}
    _reexports(monkeypatch, tree, base_commit, (exported, record))
    _manifest(tree, pydantic="1.0.0", pydantic_core="1.1.0")
    (tree.leaf / "schema.json").write_bytes(b"{}\n")
    assert freezer.main(["--reexport", RELEASE, "--base-ref", base_commit]) == 1
    assert capsys.readouterr().err.splitlines() == [
        f"FAIL {LEAF}/schema.json on disk does not match the manifest's digest {frozen}",
        f"FAIL {LEAF}: the environment has pydantic 2.0.0, the manifest records 1.0.0",
        f"FAIL {LEAF}: the environment has pydantic_core 2.1.0, the manifest records "
        "1.1.0",
        f"FAIL {LEAF}: schema.json digest mismatch: the re-export from {base_commit} gives "
        f"{freezer.digest_bytes(exported)}, the manifest records {frozen}",
        *[
            f"FAIL {LEAF}: {key} of the re-export from {base_commit} differs from the manifest"
            for key in ("current_schema_version", "bases", "opened_before_closing")
        ],
    ]


@pytest.mark.parametrize(
    ("change", "problems"),
    [
        (
            lambda t: (t.leaf / "manifest.json").write_bytes(b"{}\n"),
            [
                f"{LEAF}/manifest.json: no source (the commit the schema is exported "
                "from)",
                *[
                    f"{LEAF}/manifest.json: {name} is missing or not a string"
                    for name in (
                        "files.schema.json",
                        "package.exclude_newer",
                        "pydantic",
                        "pydantic_core",
                    )
                ],
                "2099.1.1 has no frozen artefact",
            ],
        ),
        (
            lambda t: (t.leaf / "manifest.json").write_bytes(b"[]\n"),
            [
                f"{LEAF}/manifest.json is not a JSON object",
                "2099.1.1 has no frozen artefact",
            ],
        ),
        # In the last of all folders.
        (
            lambda t: shutil.copytree(t.leaf, t.root / "z" / RELEASE),
            [f"duplicate release {RELEASE} in lineages {LINEAGE} and z"],
        ),
    ],
    ids=["empty manifest", "manifest is no object", "release in two lineages"],
)
def test_reexport_reports_what_it_cannot_compare(
    tree: Tree, monkeypatch, capsys, change, problems
) -> None:
    monkeypatch.setattr(
        freezer, "reexport_environment", lambda *_: pytest.fail("nothing to install")
    )
    change(tree)
    assert freezer.main(["--reexport", RELEASE, "2099.1.1"]) == 1
    err = capsys.readouterr().err.splitlines()
    assert err == [f"FAIL {problem}" for problem in problems]


# ---------------------------------------------------------------------------
# --append-only
# ---------------------------------------------------------------------------

RENAMED = "2025.11"
RENAMED_LEAF = f"{RENAMED}/{RELEASE}"


def _freeze_new(tree: Tree) -> None:
    """Add the pending release, as the pull request that freezes it does."""
    tree.freeze(NEW_LINEAGE, NEW_RELEASE)
    tree.index()


def _rename(tree: Tree, change=lambda path: None) -> None:
    """Rename the lineage, then change the files that ``change`` is given."""
    tree.rename(RENAMED)
    change(tree.root / RENAMED_LEAF)
    tree.index(NEW_RELEASE)


# What is done to the tree -> every problem of --append-only against {base}.
APPEND_ONLY = {
    "nothing": (lambda t: None, []),
    "the pending release is frozen": (_freeze_new, []),
    "another release is pending": (lambda t: t.index(NEW_RELEASE, "2026.3.1"), []),
    "the leaf is frozen again": (
        lambda t: (t.freeze(schema=CLOSED), t.index(NEW_RELEASE)),
        [
            f"{LEAF}/manifest.json differs from {{base}}; a released artefact never "
            "changes",
            f"{LEAF}/schema.json differs from {{base}}; a released artefact never "
            "changes",
            f"{FORMS} differs from {{base}}; a released artefact never changes",
            f"{FORMS_INDEX} changes the digest of {RELEASE} recorded at {{base}}; a "
            "released supplement never changes",
        ],
    ),
    "the leaf is removed": (
        lambda t: (
            shutil.rmtree(t.leaf.parent),
            (t.root / FORMS).unlink(),
            t.index(NEW_RELEASE),
        ),
        [
            f"{LEAF}/manifest.json is at {{base}} but is gone",
            f"{LEAF}/schema.json is at {{base}} but is gone",
            f"index.json no longer lists {LEAF}, which it lists at {{base}}",
            f"{FORMS} is at {{base}} but is gone",
            f"{FORMS_INDEX} no longer lists {RELEASE}, which it lists at {{base}}",
        ],
    ),
    "a release is no longer pending": (
        lambda t: t.index(),
        [
            f"index.json drops {NEW_RELEASE} from pending, but no leaf for "
            f"{NEW_RELEASE} is added"
        ],
    ),
    "no indexes": (
        lambda t: (freezer.INDEX.unlink(), (t.root / FORMS_INDEX).unlink()),
        [
            f"{FORMS_INDEX} is missing",
            "index.json is missing or not a JSON object (it is one at {base})",
            f"{FORMS_INDEX} is missing or not a JSON object (it is one at {{base}})",
        ],
    ),
    "a new leaf without its supplement": (
        lambda t: (
            _freeze_new(t),
            (t.root / f"input_forms/{NEW_RELEASE}.json").unlink(),
        ),
        [f"input_forms/{NEW_RELEASE}.json is missing ({FORMS_INDEX} lists it)"],
    ),
    "the lineage is renamed": (_rename, []),
    "a renamed schema differs": (
        lambda t: _rename(t, lambda leaf: (leaf / "schema.json").write_bytes(b"{}\n")),
        [
            NO_SCHEMA_DIGEST,
            f"{RENAMED_LEAF}/schema.json differs from {{base}}:{LEAF}/schema.json; a "
            "renamed artefact must keep identical bytes",
        ],
    ),
    "a renamed schema is gone": (
        lambda t: _rename(t, lambda leaf: (leaf / "schema.json").unlink()),
        [
            f"{FORMS}: cannot verify manifest.json schema digest",
            f"{LEAF}/schema.json is at {{base}} (renamed to {RENAMED_LEAF}/schema.json) "
            f"but {RENAMED_LEAF}/schema.json is missing",
        ],
    ),
    "a renamed manifest has the old label": (
        lambda t: _rename(
            t,
            lambda leaf: _edit(
                leaf / "manifest.json", lambda data: data.update(label=LINEAGE)
            ),
        ),
        [f"{RENAMED_LEAF}/manifest.json label is '{LINEAGE}', expected '{RENAMED}'"],
    ),
    "a renamed manifest differs elsewhere": (
        lambda t: _rename(
            t,
            lambda leaf: _edit(
                leaf / "manifest.json", lambda data: data.update(python="3.13.0")
            ),
        ),
        [
            f"{RENAMED_LEAF}/manifest.json changes fields other than 'label' relative "
            f"to {{base}}:{LEAF}/manifest.json; a lineage rename may only update "
            "manifest.label"
        ],
    ),
    "a renamed manifest is written in another form": (
        lambda t: _rename(
            t,
            lambda leaf: (leaf / "manifest.json").write_text(
                json.dumps(_read(leaf / "manifest.json"), indent=2), encoding="utf-8"
            ),
        ),
        [
            f"{RENAMED_LEAF}/manifest.json is not canonical JSON after rename from "
            f"{{base}}:{LEAF}/manifest.json"
        ],
    ),
    "a renamed leaf has another digest in the index": (
        lambda t: (
            _rename(t),
            _edit(
                freezer.INDEX,
                lambda index: index["lineages"][RENAMED].update({RELEASE: NO_DIGEST}),
            ),
        ),
        [
            f"index.json digest for renamed {RENAMED_LEAF} ('{NO_DIGEST}') does not "
            f"match {RENAMED_LEAF}/manifest.json ({{renamed}})"
        ],
    ),
    "the old lineage is left behind": (
        lambda t: (_rename(t), (t.root / LINEAGE).mkdir()),
        [f"{LINEAGE} still exists alongside renamed {RENAMED}"],
    ),
}


@pytest.mark.parametrize(("change", "problems"), APPEND_ONLY.values(), ids=APPEND_ONLY)
def test_append_only_reports(tree: Tree, base_commit: str, change, problems) -> None:
    change(tree)
    manifest = {**_read_at(base_commit, f"{LEAF}/manifest.json"), "label": RENAMED}
    renamed = freezer.digest_bytes(freezer.dump_json(manifest))
    assert _without_errno(freezer.append_only_problems(base_commit)) == [
        problem.format(base=base_commit, renamed=renamed) for problem in problems
    ]


def test_append_only_looks_for_each_release_of_a_lineage(tree: Tree) -> None:
    lost = ["2026.1.2", "2026.1.3"]
    index = _read(freezer.INDEX)
    index["lineages"][LINEAGE].update(dict.fromkeys(lost, NO_DIGEST))
    assert freezer.index_append_problems(freezer.dump_json(index), "the base") == [
        f"index.json no longer lists {LINEAGE}/{release}, which it lists at the base"
        for release in lost
    ]


def test_append_only_lets_the_first_ones_in(tree: Tree, base_commit: str) -> None:
    """The first release, and later the first supplement; the index is compared."""
    assert freezer.append_only_problems(f"{base_commit}~1") == []

    shutil.rmtree(tree.root / "input_forms")
    without_supplements = _commit()
    tree.supplement()
    tree.index()
    assert freezer.append_only_problems(without_supplements) == [
        f"index.json drops {NEW_RELEASE} from pending, but no leaf for {NEW_RELEASE} "
        "is added"
    ]


def _read_at(commit: str, name: str):
    """Return the JSON value that ``commit`` holds in an artefact."""
    return json.loads(_git("show", f"{commit}:artefacts/{name}"))


@pytest.mark.parametrize(
    ("old", "new", "renames"),
    [
        ({"a": "1"}, {"b": "1"}, {("a", "1"): "b"}),
        ({"a": "12"}, {"b": "12"}, {("a", "1"): "b", ("a", "2"): "b"}),
        (
            {"a": "1", "b": "2"},
            {"c": "1", "d": "2"},
            {("a", "1"): "c", ("b", "2"): "d"},
        ),
        ({"a": "1", "b": "2"}, {"b": "12"}, {}),
        ({"a": "1", "b": "2"}, {"c": "12"}, {}),
        ({"a": "12"}, {"b": "1", "c": "2"}, {}),
        ({"a": "12"}, {"b": "1"}, {}),
        ({"a": "1"}, {"b": "13"}, {}),
        ({"a": "1"}, {"b": "1", "c": "1"}, {}),
        ({"a": "1", "b": "2"}, {"b": "12", "c": "1"}, {}),
        *[
            ({"a": "1"}, {name: "1"}, {})
            for name in (" ", ".", "..", "x/y", "x\\y", "x\0")
        ],
    ],
    ids=[
        "one release",
        "two releases",
        "two lineages",
        "into another lineage",
        "two into one",
        "split",
        "a release is lost",
        "a release is added",
        "twice",
        "also in another lineage",
        *[f"unsafe name {number}" for number in range(6)],
    ],
)
def test_only_a_whole_lineage_is_renamed(old, new, renames) -> None:
    """Each lineage is given as the string of its releases, one letter each."""

    def index(lineages: dict[str, str]) -> dict:
        return {
            "lineages": {
                name: dict.fromkeys(releases, NO_DIGEST)
                for name, releases in lineages.items()
            }
        }

    assert freezer._lineage_renames(index(old), index(new)) == renames


def test_main_append_only_names_its_base(base_commit: str, capsys) -> None:
    assert freezer.main(["--append-only", base_commit]) == 0
    assert capsys.readouterr().out == (
        f"released configuration schemas unchanged since {base_commit}: OK\n"
    )
    assert freezer.main(["--append-only", "no-such-ref"]) == 1
    assert capsys.readouterr().err == (
        "FAIL base ref no-such-ref is not a commit in this clone\n"
    )
