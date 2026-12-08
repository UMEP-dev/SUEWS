"""The configuration-schema freezer (gh#2733)."""

from __future__ import annotations

import importlib.util
from pathlib import Path
import re
import sys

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
    assert opened == ["#"]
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
