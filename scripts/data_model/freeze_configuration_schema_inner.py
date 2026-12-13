"""Inner half of the configuration-schema freezer (gh#2733).

Runs inside the Python environment of the release being frozen. It shares the
checkout's JSON Schema helpers with the outer script. At run time it imports that release's own ``supy`` and ``pydantic``, and it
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
import runpy
import sys
from typing import Any
import warnings

# Load the checkout's pointer walker without importing the current SuPy
# models into the isolated release interpreter (which runs with -P).
_helpers = runpy.run_path(str(
    Path(__file__).resolve().parents[2] / "src/supy/data_model/configuration/frozen_schema.py"
))
ROOT = _helpers["ROOT"]
SCHEMA_FORMS = _helpers["SCHEMA_FORMS"]
UnhandledSchemaForm = _helpers["UnhandledSchemaForm"]
_is_schema = _helpers["_is_schema"]
_children = _helpers["_children"]
pointer_tokens = _helpers["pointer_tokens"]
pointer = _helpers["pointer"]
resolve_pointer = _helpers["resolve_pointer"]
schema_locations = _helpers["schema_locations"]


def canonical_bytes(obj: Any) -> bytes:
    """Return compact canonical JSON: sorted keys, no spaces, ASCII, newline."""
    text = json.dumps(obj, sort_keys=True, separators=(",", ":"), ensure_ascii=True)
    return (text + "\n").encode("ascii")


def definition_name(ref: str) -> str:
    """Require a direct reference to one definition in the input generator."""
    tokens = pointer_tokens(ref)
    if len(tokens) != 2 or tokens[0] != "$defs":
        raise ValueError(f"expected a direct definition reference, got {ref!r}")
    return tokens[1]


def _walk(node: Any, path: str):
    """Closure edits only object-valued schemas."""
    for child, child_path in schema_locations(node, path):
        if isinstance(child, dict):
            yield child, child_path


def _def_name(pointer: str) -> str:
    """The def a pointer lies in (``#`` for the root)."""
    parts = pointer_tokens(pointer)
    for i in range(len(parts) - 2, -1, -1):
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


def _local_ref(schema_doc, ref, path, locations):
    """Keep the closure diagnostic tied to the referring schema."""
    try:
        return resolve_pointer(schema_doc, ref, locations)
    except ValueError as exc:
        raise UnhandledSchemaForm(f"{path}: {exc}") from exc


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
    locations = {path for _, path in schema_locations(schema_doc)}
    seen: set[tuple[int, str | None]] = set()

    def has_properties(node: Any, active: set[int]) -> bool:
        if not isinstance(node, dict) or id(node) in active:
            return False
        active = {*active, id(node)}
        if "properties" in node and _object_applicable(node):
            return True
        if "$ref" in node and has_properties(
            _local_ref(schema_doc, node["$ref"], ROOT, locations), active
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
            target = _local_ref(schema_doc, node["$ref"], path, locations)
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
