"""Inner half of the configuration-schema freezer (gh#2733).

Runs inside the Python environment of the release being frozen. At import
it needs only the standard library, so the outer script can load it too; at
run time it imports that release's own ``supy`` and ``pydantic``, and it
tolerates the module layout of every release since 2025.10.15
(``supy.data_model.schema`` before the 2026.6 cycle,
``supy.data_model.configuration`` after it).

It closes the release's schema to unknown keys, refuses to write it if any
object schema with named properties is left open, writes it as canonical
bytes to ``--schema`` and writes a small JSON record to ``--out``: the
package's ``CURRENT_SCHEMA_VERSION``, the defs the export left open before
closing, and the versions the export was made with.

Usage (normally driven by ``freeze_configuration_schema.py``)::

    python -P -s freeze_configuration_schema_inner.py \\
        --schema SCHEMA.json --out RECORD.json
"""

from __future__ import annotations

import argparse
import copy
import importlib
import json
import logging
from pathlib import Path
import sys
from typing import Any
import warnings

ROOT = "#"

# Keywords whose value is a schema, a list of schemas, or a map of name ->
# schema (JSON Schema 2020-12 plus the draft-07 spellings pydantic may emit).
# Nothing else is walked, so literal data (default, examples, const, enum)
# is never read as a schema.
SCHEMA_KEYWORDS = (
    "additionalItems",
    "additionalProperties",
    "contains",
    "else",
    "if",
    "items",
    "not",
    "propertyNames",
    "then",
    "unevaluatedItems",
    "unevaluatedProperties",
)
SCHEMA_LIST_KEYWORDS = ("allOf", "anyOf", "oneOf", "prefixItems")
SCHEMA_MAP_KEYWORDS = (
    "$defs",
    "definitions",
    "dependentSchemas",
    "patternProperties",
    "properties",
)


def canonical_bytes(obj: Any) -> bytes:
    """Return compact canonical JSON: sorted keys, no spaces, ASCII, newline."""
    text = json.dumps(obj, sort_keys=True, separators=(",", ":"), ensure_ascii=True)
    return (text + "\n").encode("ascii")


def _walk(node: Any, path: str):
    """Yield ``(schema, pointer)`` for ``node`` and every schema below it."""
    if not isinstance(node, dict):
        return
    yield node, path
    for key in SCHEMA_KEYWORDS:
        if key in node:
            yield from _walk(node[key], f"{path}/{key}")
    for key in SCHEMA_LIST_KEYWORDS:
        for i, item in enumerate(node.get(key) or ()):
            yield from _walk(item, f"{path}/{key}/{i}")
    for key in SCHEMA_MAP_KEYWORDS:
        for name, sub in (node.get(key) or {}).items():
            yield from _walk(sub, f"{path}/{key}/{name}")


def _def_name(pointer: str) -> str:
    """The def a pointer lies in (``#`` for the root)."""
    parts = pointer.split("/")
    for i in range(len(parts) - 2, 0, -1):
        if parts[i] in ("$defs", "definitions"):
            return parts[i + 1]
    return ROOT


def close_schema(schema_doc: dict[str, Any]) -> tuple[dict[str, Any], list[str]]:
    """Return a copy with unknown keys closed, and the defs that were open.

    Every schema with ``type: "object"`` that names ``properties`` gets
    ``additionalProperties: false``, whatever it had before; a map schema
    (no ``properties``) keeps its value schema. ``opened`` lists the defs
    (``#`` for the root) holding such an object that the export left open:
    with no ``additionalProperties`` (open by default in JSON Schema),
    ``additionalProperties: true`` or a value schema.
    """
    closed = copy.deepcopy(schema_doc)
    opened: set[str] = set()
    for node, pointer in list(_walk(closed, ROOT)):
        if node.get("type") == "object" and "properties" in node:
            if node.get("additionalProperties", True) is not False:
                opened.add(_def_name(pointer))
            node["additionalProperties"] = False
    return closed, sorted(opened)


def _object_applicable(node: dict[str, Any]) -> bool:
    kind = node.get("type")
    if kind is None:
        return True
    if isinstance(kind, list):
        return "object" in kind
    return kind == "object"


def unclosed_objects(schema_doc: dict[str, Any]) -> list[str]:
    """Return pointers to schemas that name properties yet accept other keys.

    That is any schema with ``properties`` that can apply to an object (no
    ``type``, ``type: "object"``, or a type list containing ``"object"``)
    and whose ``additionalProperties`` is not ``false``.
    """
    return [
        pointer
        for node, pointer in _walk(schema_doc, ROOT)
        if "properties" in node
        and _object_applicable(node)
        and node.get("additionalProperties", True) is not False
    ]


def require_closed(schema_doc: dict[str, Any]) -> None:
    """Raise ``ValueError`` naming every object schema left open."""
    left_open = unclosed_objects(schema_doc)
    if left_open:
        raise ValueError(
            "object schemas with named properties are still open to other "
            "keys after closing: " + ", ".join(left_open)
        )


def import_config_class():
    """Return ``SUEWSConfig`` from the package under freeze."""
    for name in ("supy.data_model.core", "supy.data_model"):
        try:
            module = importlib.import_module(name)
        except ImportError:
            continue
        cls = getattr(module, "SUEWSConfig", None)
        if cls is not None:
            return cls
    raise SystemExit("SUEWSConfig is not importable from supy.data_model")


def package_schema_version() -> str:
    """Return the package's own ``CURRENT_SCHEMA_VERSION`` constant."""
    for name in (
        "supy.data_model.configuration.version",
        "supy.data_model.schema.version",
    ):
        try:
            module = importlib.import_module(name)
        except ImportError:
            continue
        version = getattr(module, "CURRENT_SCHEMA_VERSION", None)
        if version is not None:
            return str(version)
    raise SystemExit("CURRENT_SCHEMA_VERSION is not importable")


def main(argv=None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--schema", type=Path, required=True)
    parser.add_argument("--out", type=Path, required=True)
    args = parser.parse_args(argv)
    logging.disable(logging.CRITICAL)
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        config_cls = import_config_class()
        schema, opened = close_schema(config_cls.model_json_schema())
    try:
        require_closed(schema)
    except ValueError as exc:
        raise SystemExit(str(exc)) from exc
    args.schema.write_bytes(canonical_bytes(schema))

    import pydantic
    import pydantic_core

    import supy

    record = {
        "current_schema_version": package_schema_version(),
        "opened_before_closing": opened,
        "package_version": getattr(supy, "__version__", None),
        "supy_file": getattr(supy, "__file__", None),
        "python": ".".join(map(str, sys.version_info[:3])),
        "pydantic": pydantic.VERSION,
        "pydantic_core": pydantic_core.__version__,
    }
    args.out.write_text(json.dumps(record, sort_keys=True), encoding="utf-8")
    return 0


if __name__ == "__main__":
    sys.exit(main())
