"""Inner half of the configuration-schema freezer (gh#2733).

Runs inside the Python environment of the release being frozen. At import
it needs only the standard library, so the outer script can load it too; at
run time it imports that release's own ``supy`` and ``pydantic``, and it
tolerates the module layout of every release since 2025.10.15
(``supy.data_model.schema`` before the 2026.6 cycle,
``supy.data_model.configuration`` after it).

It closes the release's schema to unknown keys, refuses to write it if any
object schema with named properties is left open, lies below a keyword
where closing would change what the schema accepts (``NOT_CLOSABLE_UNDER``),
or if a schema keyword holds a form the walker does not handle
(``SCHEMA_FORMS``), writes it as canonical
bytes to ``--schema`` and writes a small JSON record to ``--out``: the
package's ``CURRENT_SCHEMA_VERSION``, the defs the export left open before
closing, the base models of each configuration model (``model_bases``) and
the versions the export was made with.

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

# Every JSON Schema keyword whose value holds schemas, in draft-07 and
# 2020-12 (with 2019-09's contentSchema), and the forms its value may take:
#   schema       one schema (an object or a boolean);
#   list         an array of schemas;
#   map          an object of name -> schema;
#   schema|list  items: one schema, or draft-07's array of schemas;
#   dependencies draft-07: name -> a schema, or an array of property names.
# The walker follows these keywords only, so literal data (default,
# examples, const, enum) and the exports' own annotations (unit,
# display_name, ...) are never read as schemas. A keyword of this table
# whose value takes any other form is refused, not skipped.
SCHEMA_FORMS: dict[str, str] = {
    "additionalItems": "schema",
    "additionalProperties": "schema",
    "allOf": "list",
    "anyOf": "list",
    "contains": "schema",
    "contentSchema": "schema",
    "definitions": "map",
    "$defs": "map",
    "dependencies": "dependencies",
    "dependentSchemas": "map",
    "else": "schema",
    "if": "schema",
    "items": "schema|list",
    "not": "schema",
    "oneOf": "list",
    "patternProperties": "map",
    "prefixItems": "list",
    "properties": "map",
    "propertyNames": "schema",
    "then": "schema",
    "unevaluatedItems": "schema",
    "unevaluatedProperties": "schema",
}


class UnhandledSchemaForm(ValueError):
    """A schema keyword holds a value of a form the walker does not handle."""


def canonical_bytes(obj: Any) -> bytes:
    """Return compact canonical JSON: sorted keys, no spaces, ASCII, newline."""
    text = json.dumps(obj, sort_keys=True, separators=(",", ":"), ensure_ascii=True)
    return (text + "\n").encode("ascii")


def _is_schema(value: Any) -> bool:
    return isinstance(value, (dict, bool))


def _children(node: dict[str, Any], path: str):
    """Yield ``(subschema, pointer)`` for the schemas directly under ``node``."""
    for key, form in SCHEMA_FORMS.items():
        if key not in node:
            continue
        value, where = node[key], f"{path}/{key}"
        if _is_schema(value) and form in {"schema", "schema|list"}:
            yield value, where
        elif isinstance(value, list) and form in {"list", "schema|list"}:
            if not all(_is_schema(item) for item in value):
                raise UnhandledSchemaForm(
                    f"{where} holds an array item that is not a schema"
                )
            yield from ((item, f"{where}/{i}") for i, item in enumerate(value))
        elif isinstance(value, dict) and form == "map":
            for name, sub in value.items():
                if not _is_schema(sub):
                    raise UnhandledSchemaForm(f"{where}/{name} is not a schema")
                yield sub, f"{where}/{name}"
        elif isinstance(value, dict) and form == "dependencies":
            for name, sub in value.items():
                if _is_schema(sub):
                    yield sub, f"{where}/{name}"
                elif not (
                    isinstance(sub, list) and all(isinstance(n, str) for n in sub)
                ):
                    raise UnhandledSchemaForm(
                        f"{where}/{name} is neither a schema nor a list of names"
                    )
        else:
            raise UnhandledSchemaForm(
                f"{where} has a form the walker does not handle "
                f"({type(value).__name__}; expected {form})"
            )


def _walk(node: Any, path: str):
    """Yield ``(schema, pointer)`` for ``node`` and every schema below it.

    Raises ``UnhandledSchemaForm`` for a keyword of ``SCHEMA_FORMS`` whose
    value is not of a form listed there.
    """
    if not isinstance(node, dict):
        return
    yield node, path
    for child, pointer in list(_children(node, path)):
        yield from _walk(child, pointer)


def _def_name(pointer: str) -> str:
    """The def a pointer lies in (``#`` for the root)."""
    parts = pointer.split("/")
    for i in range(len(parts) - 2, 0, -1):
        if parts[i] in ("$defs", "definitions"):
            return parts[i + 1]
    return ROOT


# Keywords whose subschemas test an instance rather than constrain it to a
# shape: closing an object below ``not`` makes the outer schema accept more,
# and below ``if``, ``contains`` or ``propertyNames`` it changes what the test
# selects. Schema dependencies constrain the same instance as their parent:
# closing them independently can reject the trigger key or parent properties.
# close_schema refuses named-property objects anywhere below these keywords.
NOT_CLOSABLE_UNDER = (
    "contains",
    "if",
    "not",
    "propertyNames",
    "dependencies",
    "dependentSchemas",
)


def _local_ref(schema_doc: dict[str, Any], ref: Any, path: str):
    """Resolve a local JSON Pointer, refusing references we cannot inspect."""
    if not isinstance(ref, str) or not (ref == "#" or ref.startswith("#/")):
        raise UnhandledSchemaForm(f"{path}: unsupported $ref {ref!r}")
    target: Any = schema_doc
    try:
        for encoded in ref[2:].split("/") if ref != "#" else []:
            token = encoded.replace("~1", "/").replace("~0", "~")
            target = target[int(token)] if isinstance(target, list) else target[token]
    except (KeyError, IndexError, TypeError, ValueError) as exc:
        raise UnhandledSchemaForm(f"{path}: unresolved $ref {ref!r}") from exc
    if not _is_schema(target):
        raise UnhandledSchemaForm(f"{path}: $ref {ref!r} is not a schema")
    return target


def validate_structure(schema_doc: dict[str, Any]) -> None:
    """Refuse forms whose closure safety is unknown, including through refs.

    Testing context follows references as well as structural children. The
    visited key includes that context: a definition checked outside ``not``
    must still be checked when reached inside it. Composition inspection
    follows only same-instance applicators, never nested property values.
    Multiple property-bearing conjuncts are conservatively refused, even
    when already closed; independent additionalProperties constraints do
    not recognise properties declared in another conjunct. The same applies
    to parent/branch splits. Objects anywhere below oneOf are refused:
    narrowing its branches can turn a rejected multi-match into a single match.
    Named-property objects below schema-valued dependencies or dependentSchemas
    are also refused, including through reference chains; they constrain the
    parent instance and cannot be closed independently. Property-name lists
    in draft-07 dependencies are not schemas and remain unaffected.
    """
    seen: set[tuple[int, str | None]] = set()

    def has_properties(node: Any, active: set[int]) -> bool:
        if not isinstance(node, dict) or id(node) in active:
            return False
        active = {*active, id(node)}
        if "properties" in node and _object_applicable(node):
            return True
        if "$ref" in node and has_properties(
            _local_ref(schema_doc, node["$ref"], ROOT), active
        ):
            return True
        return (
            any(
                has_properties(child, active)
                for keyword in ("allOf", "anyOf", "oneOf")
                for child in node.get(keyword, [])
            )
            or any(has_properties(node.get(key), active) for key in ("then", "else"))
            or any(
                has_properties(child, active)
                for keyword in ("dependencies", "dependentSchemas")
                for child in node.get(keyword, {}).values()
                if _is_schema(child)
            )
        )

    def visit(node: Any, path: str, under: str | None = None) -> None:
        if not isinstance(node, dict) or (id(node), under) in seen:
            return
        seen.add((id(node), under))
        children = list(_children(node, path))
        if under is not None and "properties" in node and _object_applicable(node):
            raise UnhandledSchemaForm(
                f"{path} is an object schema with named properties under "
                f"{under}, where closing it would change what the schema "
                "accepts; the freezer does not close it"
            )
        # Validate child forms before inspecting their composition structure.
        for child, pointer in children:
            keyword = pointer[len(path) + 1 :].split("/", 1)[0]
            context = under or (
                keyword if keyword in {*NOT_CLOSABLE_UNDER, "oneOf"} else None
            )
            visit(child, pointer, context)
        target = None
        if "$ref" in node:
            target = _local_ref(schema_doc, node["$ref"], path)
            visit(target, f"{path}/$ref", under)
        conjuncts = [*node.get("allOf", [])]
        if target is not None:
            conjuncts.append(target)
        own_properties = "properties" in node and _object_applicable(node)
        if int(own_properties) + sum(has_properties(c, set()) for c in conjuncts) > 1:
            raise UnhandledSchemaForm(
                f"{path}: unsafe object composition ($ref/allOf): named properties "
                "in separate conjuncts cannot be closed independently"
            )
        if own_properties or any(has_properties(c, set()) for c in conjuncts):
            for keyword in ("anyOf", "then", "else"):
                branches = (
                    node.get(keyword, []) if keyword == "anyOf" else [node.get(keyword)]
                )
                if any(has_properties(branch, set()) for branch in branches):
                    raise UnhandledSchemaForm(
                        f"{path}: unsafe object composition ({keyword}): named "
                        "properties in parent and branch cannot be closed independently"
                    )

    visit(schema_doc, ROOT)


def close_schema(schema_doc: dict[str, Any]) -> tuple[dict[str, Any], list[str]]:
    """Return a copy with unknown keys closed, and the defs that were open.

    Every schema with ``type: "object"`` that names ``properties`` gets
    ``additionalProperties: false``, whatever it had before; a map schema
    (no ``properties``) keeps its value schema. ``opened`` lists the defs
    (``#`` for the root) holding such an object that the export left open:
    with no ``additionalProperties`` (open by default in JSON Schema),
    ``additionalProperties: true`` or a value schema.

    Such an object anywhere below a ``NOT_CLOSABLE_UNDER`` keyword raises
    ``UnhandledSchemaForm`` naming the keyword, closed already or not. This
    includes schema-valued ``dependencies`` and ``dependentSchemas`` (also
    through references), but not draft-07 property-name list dependencies.
    """
    validate_structure(schema_doc)
    closed = copy.deepcopy(schema_doc)
    opened: set[str] = set()
    for node, pointer in _walk(closed, ROOT):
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
    validate_structure(schema_doc)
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


def model_bases(config_cls) -> dict[str, list[str]]:
    """Return ``{model name: [base model names]}`` for the models of the release.

    The models are ``config_cls`` and every pydantic model reachable from it
    through field annotations (``typing.get_args`` followed recursively).
    Each model's bases are the pydantic models in its MRO after itself,
    ``BaseModel`` excluded, in MRO order; a model with no such base is left
    out. Models are keyed by class ``__name__`` (a generic parametrisation
    is its own model, such as ``RefValue[float]``), not by ``$defs`` key;
    two different reachable classes with the same name raise ``ValueError``,
    because one would silently replace the other in the map.
    """
    import typing

    from pydantic import BaseModel

    seen: dict[type, None] = {}

    def held(annotation: Any) -> list[Any]:
        found = [annotation]
        for arg in typing.get_args(annotation):
            found += held(arg)
        return found

    def walk(cls: type) -> None:
        if cls in seen:
            return
        seen[cls] = None
        for field in cls.model_fields.values():
            for item in held(field.annotation):
                if isinstance(item, type) and issubclass(item, BaseModel):
                    walk(item)

    walk(config_cls)
    by_name: dict[str, list[str]] = {}
    for cls in seen:
        by_name.setdefault(cls.__name__, []).append(
            f"{cls.__module__}.{cls.__qualname__}"
        )
    clashes = {name: where for name, where in by_name.items() if len(where) > 1}
    if clashes:
        raise ValueError(
            "configuration models share a class name, so bases cannot key them "
            f"by name: {dict(sorted(clashes.items()))}"
        )
    lineage = {
        cls.__name__: [
            base.__name__
            for base in cls.__mro__
            if isinstance(base, type)
            and issubclass(base, BaseModel)
            and base is not BaseModel
        ]
        for cls in seen
    }
    return {name: mro[1:] for name, mro in sorted(lineage.items()) if mro[1:]}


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
        export = config_cls.model_json_schema()
        bases = model_bases(config_cls)
    try:
        schema, opened = close_schema(export)
        require_closed(schema)
    except ValueError as exc:
        raise SystemExit(str(exc)) from exc
    args.schema.write_bytes(canonical_bytes(schema))

    import pydantic
    import pydantic_core

    import supy

    record = {
        "bases": bases,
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
