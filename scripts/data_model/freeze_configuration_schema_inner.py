"""Inner half of the configuration-schema freezer (gh#2733).

This file runs inside the Python environment of the package being frozen:
a release installed from PyPI, or the source tree. It imports only the
standard library, PyYAML and that package's own ``supy`` and ``pydantic``,
and tolerates the module layout of every release since 2025.10.15
(``supy.data_model.schema`` before the 2026.6 cycle,
``supy.data_model.configuration`` after it).

It produces, as one JSON document:

* ``schema`` -- ``SUEWSConfig.model_json_schema()`` with unknown keys
  closed: ``additionalProperties: false`` on every object schema that lists
  ``properties``. Map schemas (no ``properties``) keep their value schema.
* ``functions`` -- the complete inventory of input-widening functions,
  found by walking the validation side of ``SUEWSConfig``'s core schema
  for ``function-before``, ``function-wrap`` and ``function-plain`` nodes
  and enum ``missing`` hooks. Each is looked up by qualified name and the
  sha256 of its source in the disposition policy; an unmapped function is
  an error (the completeness gate).
* ``forms`` -- the value and key forms those functions accept beyond the
  export, generated from the package's own code: key aliases by probing
  each model-level before function, physics tokens from the package's
  physics-name tables, and the declared forms the policy names.
* ``exercise`` -- the freeze-time check: each form is substituted into the
  package's own sample and loaded with the package's own loader; it counts
  as checked only when the load succeeds and ``model_dump(mode="json")``
  equals the load of the canonical equivalent.

Usage (normally driven by ``freeze_configuration_schema.py``)::

    python -I freeze_configuration_schema_inner.py --policy POLICY.json \
        --sample SAMPLE.yml --out RESULT.json [--no-exercise]
"""

from __future__ import annotations

import argparse
import copy
import hashlib
import importlib
import inspect
import json
import logging
import os
from pathlib import Path
import re
import sys
import tempfile
import warnings

import yaml

KIND_KEY_ALIASES = "key-aliases"
KIND_PHYSICS_TOKENS = "physics-tokens"
KIND_DECLARED = "declared"
KIND_NO_INPUT_FORM = "no-input-form"
DISPOSITION_KINDS = (
    KIND_KEY_ALIASES,
    KIND_PHYSICS_TOKENS,
    KIND_DECLARED,
    KIND_NO_INPUT_FORM,
)
ROOT = "#"
FUNCTION_NODES = ("function-before", "function-wrap", "function-plain")
SKIPPED_KEYS = ("serialization", "serialization_schema")
PROBE_PREFIX = "__freeze_probe__"


class FreezeError(RuntimeError):
    """Raised when the package cannot be frozen as the policy requires."""


# ---------------------------------------------------------------------------
# Package access (layout tolerant)
# ---------------------------------------------------------------------------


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
    raise FreezeError("SUEWSConfig is not importable from supy.data_model")


def package_schema_version() -> str:
    """Return the package's own ``CURRENT_SCHEMA_VERSION``."""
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
    raise FreezeError("CURRENT_SCHEMA_VERSION is not importable")


def core_module(name: str):
    """Import ``supy.data_model.core.<name>``, or return None if absent."""
    try:
        return importlib.import_module(f"supy.data_model.core.{name}")
    except ImportError:
        return None


def source_sha256(obj) -> str:
    """Return the sha256 of an object's source text (empty when unavailable)."""
    try:
        text = inspect.getsource(obj)
    except (OSError, TypeError):
        text = ""
    return hashlib.sha256(text.encode("utf-8")).hexdigest()


def module_sha256(module) -> str | None:
    """Return the sha256 of a module file's bytes."""
    path = getattr(module, "__file__", None)
    if not path:
        return None
    return hashlib.sha256(Path(path).read_bytes()).hexdigest()


# ---------------------------------------------------------------------------
# Export with unknown keys closed
# ---------------------------------------------------------------------------


def closed_export(config_cls) -> tuple[dict, list[str]]:
    """Return the exported schema with unknown keys closed, and what was opened.

    ``opened`` lists the schema locations the export left explicitly open
    (``additionalProperties: true``) before they were closed.
    """
    schema = config_cls.model_json_schema()
    opened: list[str] = []

    def close(node, where: str) -> None:
        if isinstance(node, dict):
            if node.get("type") == "object" and "properties" in node:
                current = node.get("additionalProperties")
                if current is True:
                    opened.append(where)
                if current is None or current is True:
                    node["additionalProperties"] = False
            for key, value in node.items():
                if key == "$defs":
                    for name, sub in value.items():
                        close(sub, name)
                else:
                    close(value, where)
        elif isinstance(node, list):
            for value in node:
                close(value, where)

    close(schema, ROOT)
    return schema, sorted(set(opened))


# ---------------------------------------------------------------------------
# Enumeration of input-widening functions
# ---------------------------------------------------------------------------


def _unwrap_callable(fn):
    return getattr(fn, "__func__", fn)


def enumerate_functions(config_cls) -> dict[tuple[str, str, str], dict]:
    """Walk the validation side of the core schema for widening functions.

    Returns a mapping ``(module, qualname, sha256) -> record``; each record
    carries the node kinds, the sites ``(owner class, field or None)``, the
    callable, whether it takes a validation-info argument, and the owner
    classes keyed by name.
    """
    found: dict[tuple[str, str, str], dict] = {}
    seen: set[tuple[int, str, str | None]] = set()

    def note(fn, node_kind: str, owner, field, info_arg: bool) -> None:
        target = _unwrap_callable(fn)
        module = getattr(target, "__module__", None) or "?"
        qualname = getattr(target, "__qualname__", None) or repr(target)
        key = (module, qualname, source_sha256(target))
        record = found.setdefault(
            key,
            {
                "module": module,
                "qualname": qualname,
                "sha256": key[2],
                "nodes": set(),
                "sites": set(),
                "callable": fn,
                "info_arg": info_arg,
                "classes": {},
            },
        )
        record["nodes"].add(node_kind)
        record["sites"].add((owner.__name__, field))
        record["classes"][owner.__name__] = owner

    def walk(node, owner, field) -> None:
        if isinstance(node, dict):
            marker = (id(node), getattr(owner, "__qualname__", ""), field)
            if marker in seen:
                return
            seen.add(marker)
            node_type = node.get("type")
            if node_type == "model":
                owner, field = node.get("cls", owner), None
            if node_type in FUNCTION_NODES:
                spec = node.get("function")
                fn = spec.get("function") if isinstance(spec, dict) else spec
                info_arg = isinstance(spec, dict) and spec.get("type") == "with-info"
                if fn is not None:
                    note(fn, node_type, owner, field, info_arg)
            if node_type == "enum" and node.get("missing") is not None:
                note(node["missing"], "enum-missing", owner, field, False)
            for key, value in node.items():
                if key in SKIPPED_KEYS:
                    continue
                if key == "fields" and node_type in ("model-fields", "typed-dict"):
                    for field_name, field_schema in value.items():
                        walk(field_schema, owner, field_name)
                    continue
                walk(value, owner, field)
        elif isinstance(node, (list, tuple)):
            for value in node:
                walk(value, owner, field)

    walk(config_cls.__pydantic_core_schema__, config_cls, None)
    return found


def function_entry(record: dict) -> dict:
    """Return the JSON inventory entry for one enumerated function."""
    sites = sorted(record["sites"], key=lambda s: (s[0], s[1] or ""))
    return {
        "module": record["module"],
        "qualname": record["qualname"],
        "sha256": record["sha256"],
        "nodes": sorted(record["nodes"]),
        "sites": [[owner, field] for owner, field in sites],
    }


def load_policy(path: Path) -> dict[tuple[str, str], dict]:
    """Load the disposition policy keyed by ``(qualname, sha256)``."""
    data = json.loads(path.read_text(encoding="utf-8"))
    table: dict[tuple[str, str], dict] = {}
    for entry in data["functions"]:
        key = (entry["qualname"], entry["sha256"])
        if key in table:
            raise FreezeError(f"duplicate policy entry for {key}")
        if entry["kind"] not in DISPOSITION_KINDS:
            raise FreezeError(f"policy entry {key} has unknown kind {entry['kind']!r}")
        table[key] = entry
    return table


# ---------------------------------------------------------------------------
# Schema helpers
# ---------------------------------------------------------------------------


class SchemaIndex:
    """Lookups over the closed export: defs, owner classes, properties."""

    def __init__(self, schema: dict):
        self.schema = schema
        self.defs = schema.get("$defs", {})

    def node(self, def_name: str) -> dict:
        if def_name == ROOT:
            return self.schema
        return self.defs[def_name]

    def def_for_class(self, cls) -> str | None:
        name = cls.__name__
        if self.schema.get("title") == name and name == "SUEWSConfig":
            return ROOT
        if name in self.defs:
            return name
        titled = [d for d, s in self.defs.items() if s.get("title") == name]
        return titled[0] if len(titled) == 1 else None

    def properties(self, def_name: str) -> dict:
        return self.node(def_name).get("properties", {})

    def resolve(self, node: dict) -> list[str]:
        """Return the def names a property schema may resolve to."""
        names: list[str] = []
        if not isinstance(node, dict):
            return names
        ref = node.get("$ref")
        if isinstance(ref, str) and ref.startswith("#/$defs/"):
            names.append(ref.split("/")[-1])
        for key in ("anyOf", "oneOf", "allOf"):
            for branch in node.get(key, []):
                names.extend(self.resolve(branch))
        return names


def find_instances(index: SchemaIndex, document) -> dict[str, list[tuple]]:
    """Map each def name to the document paths that hold an instance of it."""
    found: dict[str, list[tuple]] = {}

    def visit(node, value, path, depth=0) -> None:
        if depth > 60 or not isinstance(node, dict):
            return
        ref = node.get("$ref")
        if isinstance(ref, str) and ref.startswith("#/$defs/"):
            name = ref.split("/")[-1]
            if isinstance(value, dict):
                found.setdefault(name, []).append(path)
            visit(index.defs.get(name, {}), value, path, depth + 1)
            return
        for key in ("anyOf", "oneOf", "allOf"):
            for branch in node.get(key, []):
                visit(branch, value, path, depth + 1)
        if isinstance(value, dict):
            props = node.get("properties", {})
            for key, item in value.items():
                if key in props:
                    visit(props[key], item, path + (key,), depth + 1)
                elif isinstance(node.get("additionalProperties"), dict):
                    visit(node["additionalProperties"], item, path + (key,), depth + 1)
        elif isinstance(value, list) and isinstance(node.get("items"), dict):
            for position, item in enumerate(value):
                visit(node["items"], item, path + (position,), depth + 1)

    found[ROOT] = [()]
    visit(index.schema, document, ())
    for name, paths in found.items():
        unique: list[tuple] = []
        for path in paths:
            if path not in unique:
                unique.append(path)
        found[name] = unique
    return found


def get_path(document, path):
    node = document
    for part in path:
        node = node[part]
    return node


def ci_pattern(names) -> str:
    """Return an ASCII pattern matching any name case-insensitively.

    ``resolve_scalar_name`` strips surrounding whitespace and lower-cases
    the input, so the pattern allows both. JSON Schema patterns are
    ECMA-262, which has no inline case-insensitive flag, so each letter is
    written as a two-character class.
    """
    alternatives = []
    for name in sorted(set(names)):
        parts = []
        for char in name:
            if char.isalpha() and char.isascii():
                parts.append(f"[{char.lower()}{char.upper()}]")
            else:
                parts.append(re.escape(char))
        alternatives.append("".join(parts))
    return r"^\s*(?:" + "|".join(alternatives) + r")\s*$"


# ---------------------------------------------------------------------------
# Forms
# ---------------------------------------------------------------------------


def new_form(
    form_id: str,
    function: dict,
    kind: str,
    target: dict,
    schema,
    description: str,
    *,
    key: str | None = None,
    partial: str | None = None,
    condition: str | None = None,
    example: dict | None = None,
    unexercised: str | None = None,
    merge: bool = True,
) -> dict:
    """Return one form record (``example`` drives the freeze-time check)."""
    record = {
        "merge": bool(merge and schema is not None),
        "id": form_id,
        "function": f"{function['module']}:{function['qualname']}",
        "kind": kind,
        "target": target,
        "schema": schema,
        "description": description,
        "partial": partial is not None,
        "partial_reason": partial,
        "condition": condition,
    }
    if key is not None:
        record["key"] = key
    record["_example"] = example
    record["_unexercised"] = unexercised
    return record


def str_dict_candidates() -> list[str]:
    """Return every key and value of every str->str dict in supy.data_model."""
    for name in (
        "config",
        "model",
        "site",
        "state",
        "surface",
        "profile",
        "human_activity",
        "hydro",
        "field_renames",
        "physics_families",
        "physics_orthogonal",
        "df_column_renames",
    ):
        core_module(name)
    candidates: set[str] = set()
    for module_name, module in list(sys.modules.items()):
        if not module_name.startswith("supy.data_model") or module is None:
            continue
        for value in list(vars(module).values()):
            if (
                isinstance(value, dict)
                and value
                and all(type(k) is str and type(v) is str for k, v in value.items())
            ):
                candidates.update(value)
                candidates.update(value.values())
    return sorted(candidates)


class InfoStub:
    """Minimal ``ValidationInfo`` stand-in for probing before validators."""

    def __init__(self, field_name=None):
        self.field_name = field_name
        self.data = {}
        self.mode = "python"
        self.context = None
        self.config = None


def _find_sentinel(value, sentinel, path=()):
    if value == sentinel:
        return path
    if isinstance(value, dict):
        for key, item in value.items():
            hit = _find_sentinel(item, sentinel, path + (key,))
            if hit is not None:
                return hit
    elif isinstance(value, list):
        for position, item in enumerate(value):
            hit = _find_sentinel(item, sentinel, path + (position,))
            if hit is not None:
                return hit
    return None


def probe_key_aliases(
    record: dict, index: SchemaIndex, candidates, notes
) -> list[dict]:
    """Probe one model-level before function for keys it moves onto properties.

    Each candidate key is given alone, with a unique sentinel value; when
    the function returns it under a property of the owner (or under a
    property of a nested block), the candidate is a key form whose schema
    is that property's schema.
    """
    moves: list[dict] = []
    dropped: dict[str, list[str]] = {}
    fn = record["callable"]
    for owner_name, field in sorted(record["sites"], key=lambda s: (s[0], s[1] or "")):
        if field is not None:
            continue
        owner = record["classes"][owner_name]
        def_name = index.def_for_class(owner)
        if def_name is None:
            notes.append(f"{record['qualname']}: no schema def for class {owner_name}")
            continue
        props = index.properties(def_name)
        for candidate in candidates:
            if candidate in props:
                continue
            sentinel = PROBE_PREFIX + candidate
            located = None
            for value in (sentinel, {"value": sentinel}):
                payload = {candidate: copy.deepcopy(value)}
                try:
                    with warnings.catch_warnings():
                        warnings.simplefilter("ignore")
                        if record["info_arg"]:
                            out = fn(payload, InfoStub())
                        else:
                            out = fn(payload)
                except Exception:  # noqa: BLE001 - a refusal is not a move
                    continue
                if not isinstance(out, dict):
                    continue
                hit = _find_sentinel(out, sentinel)
                if hit is None or hit[:1] == (candidate,):
                    continue
                located = (hit, value)
                break
            if located is None:
                continue
            hit, given = located
            if isinstance(given, dict) and hit and hit[-1] == "value":
                hit = hit[:-1]
            target = _resolve_move(index, def_name, hit)
            if target is None:
                # A shared rename table can name a field this class does not
                # have: the key is renamed and then refused as unknown, so it
                # is not an accepted form.
                dropped.setdefault(def_name, []).append(candidate)
                continue
            moves.append({
                "def": def_name,
                "owner": owner_name,
                "key": candidate,
                "path": list(hit),
                "target": target,
            })
    for def_name, keys in sorted(dropped.items()):
        notes.append(
            f"{record['qualname']} on {def_name}: {len(keys)} key(s) renamed to a name "
            "that is not a property of this class, so they are still refused "
            f"({', '.join(sorted(keys))})"
        )
    return moves


def _resolve_move(index: SchemaIndex, def_name: str, path):
    """Return (def, property) for a moved key's destination, or None."""
    current = def_name
    for position, part in enumerate(path):
        props = index.properties(current)
        if not isinstance(part, str) or part not in props:
            return None
        if position == len(path) - 1:
            return current, part
        nested = [d for d in index.resolve(props[part]) if not d.startswith("RefValue")]
        if len(nested) != 1:
            return None
        current = nested[0]
    return None


def key_alias_forms(record, entry, moves, index) -> list[dict]:
    forms = []
    for move in moves:
        dest_def, dest_prop = move["target"]
        schema = copy.deepcopy(index.properties(dest_def)[dest_prop])
        path = move["path"]
        where = ".".join(str(p) for p in path)
        forms.append(
            new_form(
                f"key:{move['def']}:{move['key']}",
                record,
                "key",
                {"def": move["def"], "property": move["key"]},
                schema,
                f"key {move['key']!r} on {move['def']} is moved to {where!r}",
                key=move["key"],
                condition=(
                    f"probed with {path[0]!r} absent; the key is exercised only "
                    f"with no {path[0]!r} block given"
                    if len(path) > 1
                    else None
                ),
                example={"generated": "key", "move": move},
            )
        )
        forms[-1]["moves_to"] = {"def": dest_def, "property": dest_prop}
    return forms


def physics_token_forms(record, index, notes) -> list[dict]:
    """Readable physics names, RefValue-wrapped names and family-tag forms."""
    families_module = core_module("physics_families")
    if families_module is None:
        raise FreezeError(
            f"{record['qualname']} is a physics-tokens function but the package has "
            "no physics_families module"
        )
    accepted = families_module.accepted_physics_names
    resolve = families_module.resolve_scalar_name
    families = getattr(families_module, "PHYSICS_FAMILIES", {})
    forms = []
    for owner_name, field in sorted(record["sites"], key=lambda s: (s[0], s[1] or "")):
        if field is None:
            continue
        def_name = index.def_for_class(record["classes"][owner_name])
        props = index.properties(def_name)
        if field not in props:
            notes.append(f"{record['qualname']}: {def_name}.{field} is not a property")
            continue
        names = accepted(field)
        if names:
            pattern = ci_pattern(names)
            codes = {name: resolve(field, name) for name in names}
            forms.append(
                new_form(
                    f"token:{def_name}:{field}",
                    record,
                    "value",
                    {"def": def_name, "property": field},
                    {"type": "string", "pattern": pattern},
                    f"readable name for {field}, case-insensitive, surrounding "
                    "whitespace stripped",
                    example={
                        "generated": "token",
                        "def": def_name,
                        "property": field,
                        "cases": [
                            [name, {"value": code}] for name, code in codes.items()
                        ],
                    },
                )
            )
            ref_schema = {}
            for ref_def in index.resolve(props[field]):
                if ref_def.startswith("RefValue"):
                    ref_schema = copy.deepcopy(
                        index.defs[ref_def].get("properties", {}).get("ref", {})
                    )
                    break
            forms.append(
                new_form(
                    f"token-refvalue:{def_name}:{field}",
                    record,
                    "value",
                    {"def": def_name, "property": field},
                    {
                        "type": "object",
                        "properties": {
                            "value": {"type": "string", "pattern": pattern},
                            "ref": ref_schema,
                        },
                        "required": ["value"],
                        "additionalProperties": False,
                    },
                    f"readable name for {field} inside the value form",
                    example={
                        "generated": "token",
                        "def": def_name,
                        "property": field,
                        "cases": [
                            [{"value": name}, {"value": code}]
                            for name, code in codes.items()
                        ],
                    },
                )
            )
        if field in families:
            table = families[field]
            branches = []
            cases = []
            for family in sorted(table):
                codes_in = sorted(int(c) for c in table[family])
                branches.append({
                    "type": "object",
                    "properties": {
                        family: {
                            "type": "object",
                            "properties": {"value": {"enum": codes_in}, "ref": {}},
                            "required": ["value"],
                            "additionalProperties": False,
                        },
                        "ref": {},
                    },
                    "required": [family],
                    "additionalProperties": False,
                })
                cases.append([{family: {"value": codes_in[0]}}, {"value": codes_in[0]}])
            forms.append(
                new_form(
                    f"family-tag:{def_name}:{field}",
                    record,
                    "value",
                    {"def": def_name, "property": field},
                    {"oneOf": branches},
                    f"family-tag mapping for {field}, one key from PHYSICS_FAMILIES",
                    partial=(
                        "records only what the family table states: the family key "
                        "and its codes; the inner value also accepts booleans and "
                        "integral floats, and neither 'ref' is constrained"
                    ),
                    example={
                        "generated": "token",
                        "def": def_name,
                        "property": field,
                        "cases": cases,
                    },
                )
            )
    return forms


# ---------------------------------------------------------------------------
# Declared forms (read from the code; each builder names its source)
# ---------------------------------------------------------------------------


def _number_or_numeric_string():
    return {
        "anyOf": [
            {"type": "number"},
            {"type": "string"},
            {"type": "boolean"},
            {"type": "null"},
        ]
    }


def build_hdd_list_release(ctx):
    """convert_legacy_hdd_formats up to 2026.6.5: any list of 12 or more, or shorter."""
    index = ctx["index"]
    hdd_def = [d for d in index.resolve(index.properties("InitialStates")["hdd_id"])][0]
    names = list(index.properties(hdd_def))
    long_items = [copy.deepcopy(index.properties(hdd_def)[n]) for n in names[:12]]
    sample_values = list(range(1, 13))
    return [
        new_form(
            "hdd-id-list",
            ctx["function"],
            "value",
            {"def": "InitialStates", "property": "hdd_id"},
            {"type": "array", "minItems": 12, "prefixItems": long_items},
            "a list of 12 or more values; the first 12 fill the HDD_ID slots in "
            "order and the rest are ignored",
            example={
                "def": "InitialStates",
                "form": [["set", ["hdd_id"], [float(v) for v in sample_values]]],
                "canonical": [
                    [
                        "set",
                        ["hdd_id"],
                        dict(zip(names[:12], [float(v) for v in sample_values])),
                    ]
                ],
            },
        ),
        new_form(
            "hdd-id-short-list",
            ctx["function"],
            "value",
            {"def": "InitialStates", "property": "hdd_id"},
            {"type": "array", "maxItems": 11},
            "a list shorter than 12 is replaced by an empty HDD_ID (all defaults)",
            example={
                "def": "InitialStates",
                "form": [["set", ["hdd_id"], [1.0, 2.0, 3.0]]],
                "canonical": [["set", ["hdd_id"], {}]],
            },
        ),
    ]


def build_hdd_list_master(ctx):
    """convert_legacy_hdd_formats after gh#2309: only lists of 12 or more."""
    index = ctx["index"]
    hdd_def = index.resolve(index.properties("InitialStates")["hdd_id"])[0]
    names = list(index.properties(hdd_def))
    items = [copy.deepcopy(index.properties(hdd_def)[n]) for n in names[:12]]
    values = [float(v) for v in range(1, 13)]
    return [
        new_form(
            "hdd-id-list",
            ctx["function"],
            "value",
            {"def": "InitialStates", "property": "hdd_id"},
            {"type": "array", "minItems": 12, "prefixItems": items},
            "a list of 12 or more values; the first 12 fill the HDD_ID slots in "
            "order and the rest are ignored (shorter lists are refused)",
            example={
                "def": "InitialStates",
                "form": [["set", ["hdd_id"], values + [99.0]]],
                "canonical": [["set", ["hdd_id"], dict(zip(names[:12], values))]],
            },
        )
    ]


def build_hdd_from_legacy_list(ctx):
    """HDD_ID._from_legacy_list: the HDD_ID model itself takes a 12+ list."""
    index = ctx["index"]
    names = list(index.properties("HDD_ID"))
    items = [copy.deepcopy(index.properties("HDD_ID")[n]) for n in names[:12]]
    values = [float(v) for v in range(1, 13)]
    return [
        new_form(
            "hdd-id-model-list",
            ctx["function"],
            "value",
            {"def": "HDD_ID"},
            {"type": "array", "minItems": 12, "prefixItems": items},
            "HDD_ID accepts a list of 12 or more values wherever it is used; the "
            "first 12 fill the slots in field order",
            example={
                "def": "InitialStates",
                "form": [["set", ["hdd_id"], values]],
                "canonical": [["set", ["hdd_id"], dict(zip(names[:12], values))]],
            },
        )
    ]


def _timezone_members():
    module = core_module("timezone_enum")
    return sorted(float(m.value) for m in module.TimezoneOffset)


def _timezone_schema():
    return {
        "type": "number",
        "anyOf": [
            {
                "exclusiveMinimum": round(v - 0.001, 6),
                "exclusiveMaximum": round(v + 0.001, 6),
            }
            for v in _timezone_members()
        ],
    }


def build_timezone_numeric(ctx):
    """SiteProperties.validate_timezone: a number within 0.001 of an offset."""
    near = 5.5 + 0.0004
    return [
        new_form(
            "timezone-numeric",
            ctx["function"],
            "value",
            {"def": "SiteProperties", "property": "timezone"},
            {
                "anyOf": [
                    _timezone_schema(),
                    {
                        "type": "object",
                        "properties": {"value": _timezone_schema(), "ref": {}},
                        "required": ["value"],
                    },
                ]
            },
            "a number within 0.001 of a TimezoneOffset member, bare or as the "
            "value of the value form, snaps to that member",
            partial="the value-form branch does not constrain 'ref' or other keys",
            example={
                "def": "SiteProperties",
                "form": [["set", ["timezone"], near]],
                "canonical": [["set", ["timezone"], 5.5]],
            },
        )
    ]


def build_timezone_enum_missing(ctx):
    """TimezoneOffset._missing_: the enum accepts numbers within 0.001."""
    return [
        new_form(
            "timezone-enum-near",
            ctx["function"],
            "value",
            {"def": "TimezoneOffset"},
            _timezone_schema(),
            "the TimezoneOffset enum accepts a number within 0.001 of a member",
            example={
                "def": "SiteProperties",
                "form": [["set", ["timezone"], {"value": 5.5 + 0.0004}]],
                "canonical": [["set", ["timezone"], {"value": 5.5}]],
            },
        )
    ]


def _profile_instance(ctx, def_names):
    for name in def_names:
        paths = ctx["instances"].get(name)
        if paths:
            return name, paths[0]
    return None, None


def _string_values(day):
    return {k: (None if v is None else str(v)) for k, v in day.items()}


def _int_keys(day):
    out = {}
    for k, v in day.items():
        try:
            out[int(k)] = v
        except (TypeError, ValueError):
            out[k] = v
    return out


def build_profile_coercion(ctx):
    """convert_keys_to_str (and the day/night bounds check): str() keys, float() values."""
    function = ctx["function"]
    owners = sorted({owner for owner, _ in function["sites"]})
    index = ctx["index"]
    forms = []
    for owner in owners:
        def_name = index.def_for_class(ctx["record"]["classes"][owner])
        if def_name is None:
            continue
        _, path = _profile_instance(ctx, [def_name])
        for day_key in ("working_day", "holiday"):
            example = None
            unexercised = None
            if path is None:
                unexercised = f"no {def_name} instance in the sample"
            else:
                day = get_path(ctx["sample"], path).get(day_key)
                if not isinstance(day, dict) or not day:
                    unexercised = f"the sample's {def_name} has no {day_key} mapping"
                else:
                    example = {
                        "path": list(path),
                        "form": [["set", [day_key], _int_keys(_string_values(day))]],
                        "canonical": [
                            ["set", [day_key], {str(k): v for k, v in day.items()}]
                        ],
                    }
            forms.append(
                new_form(
                    f"profile-day:{def_name}:{day_key}:{function['qualname'].split('.')[-1]}",
                    function,
                    "value",
                    {"def": def_name, "property": day_key},
                    {
                        "type": "object",
                        "additionalProperties": _number_or_numeric_string(),
                    },
                    "slot keys are converted to strings and slot values through float()",
                    partial=(
                        "string slot values must parse with float(), booleans become "
                        "1.0/0.0 where the function does not refuse them, and the slot "
                        "keys accepted are those the function normalises"
                    ),
                    example=example,
                    unexercised=unexercised,
                )
            )
    return forms


def build_doy_input(ctx):
    """_validate_integer_doy_input: integer strings, whole floats, {} and {ref}."""
    function = ctx["function"]
    forms = []
    for owner, field in function["sites"]:
        def_name = ctx["index"].def_for_class(ctx["record"]["classes"][owner])
        path_def, path = _profile_instance(ctx, [def_name])
        example = None
        unexercised = None
        if path is None:
            unexercised = f"no {def_name} instance in the sample"
        else:
            instance = get_path(ctx["sample"], path)
            current = instance.get(field)
            raw = current.get("value") if isinstance(current, dict) else current
            if isinstance(raw, (int, float)) and not isinstance(raw, bool):
                example = {
                    "path": list(path),
                    "form": [["set", [field], {"value": f" {int(raw)} "}]],
                    "canonical": [["set", [field], {"value": int(raw)}]],
                }
            else:
                unexercised = f"the sample gives no numeric {def_name}.{field}"
        forms.append(
            new_form(
                f"doy:{def_name}:{field}",
                function,
                "value",
                {"def": def_name, "property": field},
                {
                    "anyOf": [
                        {"type": "string", "pattern": r"^\s*-?[0-9]+\s*$"},
                        {
                            "type": "object",
                            "properties": {
                                "value": {
                                    "type": "string",
                                    "pattern": r"^\s*-?[0-9]+\s*$",
                                },
                                "ref": {},
                            },
                            "required": ["value"],
                        },
                        {
                            "type": "object",
                            "properties": {"ref": {}},
                            "additionalProperties": False,
                        },
                    ]
                },
                "a day of year as a base-10 integer string (bare or in the value "
                "form); an empty mapping means null and a ref-only mapping a null value",
                partial=(
                    "str.isdigit() also accepts non-ASCII digits, which the pattern "
                    "does not; 'ref' is not constrained"
                ),
                example=example,
                unexercised=unexercised,
            )
        )
    return forms


def build_legacy_forcing_file(ctx):
    """ModelControl._coerce_legacy_forcing_file: forcing_file -> forcing.file."""
    index = ctx["index"]
    forcing_def = [
        d
        for d in index.resolve(index.properties("ModelControl")["forcing"])
        if not d.startswith("RefValue")
    ][0]
    schema = copy.deepcopy(index.properties(forcing_def)["file"])
    path = ctx["instances"].get("ModelControl", [None])[0]
    example = None
    unexercised = None
    if path is None:
        unexercised = "no ModelControl instance in the sample"
    else:
        control = get_path(ctx["sample"], path)
        current = (control.get("forcing") or {}).get("file")
        if current is None:
            unexercised = "the sample gives no forcing.file"
        else:
            example = {
                "path": list(path),
                "form": [
                    ["del", ["forcing", "file"]],
                    ["set", ["forcing_file"], current],
                ],
                "canonical": [],
            }
    return [
        new_form(
            "key:ModelControl:forcing_file",
            ctx["function"],
            "key",
            {"def": "ModelControl", "property": "forcing_file"},
            schema,
            "legacy forcing_file is moved under forcing.file (forcing.file wins if both)",
            key="forcing_file",
            example=example,
            unexercised=unexercised,
        )
    ]


def build_legacy_output_file(ctx):
    """ModelControl._coerce_legacy_output_file: output_file mapping or string."""
    index = ctx["index"]
    path = ctx["instances"].get("ModelControl", [None])[0]
    example = None
    unexercised = None
    if path is None:
        unexercised = "no ModelControl instance in the sample"
    else:
        control = get_path(ctx["sample"], path)
        if "output" in control:
            unexercised = None
            example = {
                "path": list(path),
                "form": [["set", ["output_file"], "legacy_output.txt"]],
                "canonical": [],
            }
        else:
            unexercised = "the sample has no output block"
    output_def = [
        d
        for d in index.resolve(index.properties("ModelControl")["output"])
        if not d.startswith("RefValue")
    ]
    mapping_schema = {"type": "object"}
    if output_def:
        mapping_schema = {
            "type": "object",
            "properties": {
                "path": {},
                **copy.deepcopy(index.properties(output_def[0])),
            },
        }
    return [
        new_form(
            "key:ModelControl:output_file",
            ctx["function"],
            "key",
            {"def": "ModelControl", "property": "output_file"},
            {"anyOf": [{"type": "string"}, mapping_schema]},
            "legacy output_file: a mapping is lifted to output (path -> dir); a "
            "string is ignored; output wins if both are present",
            key="output_file",
            partial="the mapping branch does not record that 'path' and 'dir' are exclusive",
            example=example,
            unexercised=unexercised,
        )
    ]


def build_storage_heat_ohm_block(ctx):
    """fold_storage_heat_ohm_inc_qf: storage_heat.ohm.include_qf and siblings."""
    function = ctx["function"]
    path = ctx["instances"].get("ModelPhysics", [None])[0]
    example = None
    unexercised = None
    if path is None:
        unexercised = "no ModelPhysics instance in the sample"
    else:
        example = {
            "path": list(path),
            "remove_aliases": ["storage_heat", "ohm_inc_qf"],
            "form": [["set", ["storage_heat"], {"ohm": {"include_qf": True}}]],
            "canonical": [
                ["set", ["storage_heat"], {"value": 1}],
                ["set", ["ohm_inc_qf"], {"value": 1}],
            ],
        }
    return [
        new_form(
            "storage-heat-ohm-block",
            function,
            "value",
            {"def": "ModelPhysics", "property": "storage_heat"},
            {
                "type": "object",
                "properties": {
                    "ohm": {"type": "object"},
                    "scheme": {},
                    "value": {},
                    "ref": {},
                    "ohm_inc_qf": {},
                    "ohmincqf": {},
                    "observed": {},
                    "anohm": {},
                    "estm": {},
                    "ehc": {},
                    "dyohm": {},
                    "dyohm_building": {},
                    "stebbs": {},
                },
                "additionalProperties": False,
            },
            "storage_heat carries the OHMIncQF choice: ohm: {include_qf: ...}, or "
            "ohm_inc_qf beside scheme, value or a family tag; it is moved to the flat "
            "ohm_inc_qf field",
            partial=(
                "records only the keys physics_orthogonal names; the combinations it "
                "refuses and the include_qf tokens are not recorded"
            ),
            example=example,
            unexercised=unexercised,
        )
    ]


def build_orthogonal_physics(ctx):
    """coerce_orthogonal_to_flat: net_radiation and emissions decompositions."""
    function = ctx["function"]
    orthogonal = core_module("physics_orthogonal")
    families = getattr(core_module("physics_families"), "PHYSICS_FAMILIES", {})
    forms = []
    path = ctx["instances"].get("ModelPhysics", [None])[0]
    if orthogonal is None:
        return forms
    net_keys = sorted(
        set(families.get("net_radiation", {})) | {"scheme", "ldown", "variant", "ref"}
    )
    cases_net = [
        [{"narp": {"ldown": "air"}}, {"value": 3}],
        [{"scheme": "narp", "ldown": "cloud", "variant": "surface"}, {"value": 12}],
    ]
    forms.append(
        new_form(
            "orthogonal:ModelPhysics:net_radiation",
            function,
            "value",
            {"def": "ModelPhysics", "property": "net_radiation"},
            {
                "type": "object",
                "properties": {k: {} for k in net_keys},
                "additionalProperties": False,
            },
            "net_radiation as scheme/ldown/variant, or <scheme>: {ldown, variant}",
            partial=(
                "records only the keys physics_orthogonal and the family table name; "
                "the token values and the combinations it refuses are not recorded"
            ),
            example=None
            if path is None
            else {
                "generated": "token",
                "def": "ModelPhysics",
                "property": "net_radiation",
                "cases": cases_net,
            },
            unexercised=None if path else "no ModelPhysics instance in the sample",
        )
    )
    forms.append(
        new_form(
            "orthogonal:ModelPhysics:emissions",
            function,
            "value",
            {"def": "ModelPhysics", "property": "emissions"},
            {
                "type": "object",
                "properties": {
                    "heat": {"type": "string"},
                    "co2": {
                        "type": "object",
                        "properties": {
                            "anthropogenic": {"type": "string"},
                            "biogenic": {"type": "string"},
                        },
                        "additionalProperties": False,
                    },
                    "ref": {},
                },
                "required": ["heat"],
                "additionalProperties": False,
            },
            "emissions as heat plus an optional co2 {anthropogenic, biogenic}",
            partial="the token values and the combinations it refuses are not recorded",
            example=None
            if path is None
            else {
                "generated": "token",
                "def": "ModelPhysics",
                "property": "emissions",
                "cases": [
                    [{"heat": "J11"}, {"value": 2}],
                    [
                        {
                            "heat": "l11",
                            "co2": {
                                "anthropogenic": "detailed",
                                "biogenic": "rectangular",
                            },
                        },
                        {"value": 14},
                    ],
                ],
            },
            unexercised=None if path else "no ModelPhysics instance in the sample",
        )
    )
    return forms


def build_kdown_constant_block(ctx):
    """fold_kdown_split_constant_direct_fraction: kdown_split_method.constant block."""
    path = ctx["instances"].get("ModelPhysics", [None])[0]
    return [
        new_form(
            "kdown-constant-block",
            ctx["function"],
            "value",
            {"def": "ModelPhysics", "property": "kdown_split_method"},
            {
                "type": "object",
                "properties": {
                    "constant": {
                        "type": "object",
                        "properties": {
                            "sw_dn_direct_frac": copy.deepcopy(
                                ctx["index"]
                                .properties("ModelPhysics")
                                .get("sw_dn_direct_frac", {})
                            ),
                            "ref": {},
                        },
                        "required": ["sw_dn_direct_frac"],
                        "additionalProperties": False,
                    },
                    "ref": {},
                },
                "required": ["constant"],
                "additionalProperties": False,
            },
            "kdown_split_method: {constant: {sw_dn_direct_frac: x}} selects the constant "
            "split and moves the fraction to the flat sw_dn_direct_frac field",
            partial="'ref' is not constrained",
            example=None
            if path is None
            else {
                "path": list(path),
                "remove_aliases": ["kdown_split_method", "sw_dn_direct_frac"],
                "form": [
                    [
                        "set",
                        ["kdown_split_method"],
                        {"constant": {"sw_dn_direct_frac": 0.3}},
                    ]
                ],
                "canonical": [
                    ["set", ["kdown_split_method"], {"value": 2}],
                    ["set", ["sw_dn_direct_frac"], 0.3],
                ],
            },
            unexercised=None if path else "no ModelPhysics instance in the sample",
        )
    ]


def build_spartacus_kdown_migration(ctx):
    """SUEWSConfig._migrate_legacy_spartacus_kdown_direct_fraction."""
    sp_paths = ctx["instances"].get("SPARTACUSParams", [])
    example = None
    unexercised = None
    if not sp_paths:
        unexercised = "no SPARTACUSParams instance in the sample"
    else:
        example = {
            "path": list(sp_paths[0]),
            "root_remove": [
                ["model", "physics", "kdown_split_method"],
                ["model", "physics", "sw_dn_direct_frac"],
            ],
            "form": [["set", ["sw_dn_direct_frac"], 0.3]],
            "canonical": [["set", ["sw_dn_direct_frac"], 0.3]],
            "root_canonical": [["set", ["model", "physics", "sw_dn_direct_frac"], 0.3]],
        }
    return [
        new_form(
            "spartacus-direct-fraction-copy",
            ctx["function"],
            "value",
            {"def": "SPARTACUSParams", "property": "sw_dn_direct_frac"},
            None,
            "sites[].properties.spartacus.sw_dn_direct_frac (already a SPARTACUSParams "
            "property) is copied to model.physics.sw_dn_direct_frac when model.physics "
            "gives no direct fraction; distinct values across sites are refused",
            partial="adds no input shape; the form records the copy only",
            example=example,
            unexercised=unexercised,
        )
    ]


def build_collapse_null_ref_value(ctx):
    """ForcingControl._collapse_null_ref_value: {value: null} means null."""
    return [
        new_form(
            "forcing-file-null-value",
            ctx["function"],
            "value",
            {"def": "ForcingControl", "property": "file"},
            {
                "type": "object",
                "properties": {"value": {"type": "null"}, "ref": {}},
                "required": ["value"],
            },
            "the value form with a null value is read as a bare null",
            partial="'ref' and other keys are not constrained",
            example={
                "def": "ForcingControl",
                "form": [["set", ["file"], {"value": None}]],
                "canonical": [["set", ["file"], None]],
            },
        )
    ]


def _real_zero():
    return {"type": "number", "const": 0}


def build_label_gated_migration(threshold: str, fields_source: str):
    """Placeholders dropped by an upgrade migration below ``threshold``.

    The schemas are the placeholder values the migration accepts
    (``_drop_legacy_*`` in yaml_upgrade); any other value is refused. The
    forms are not merged: a document declaring a label below the threshold
    is judged against that label's own artefact.
    """

    def builder(ctx):
        before = {
            "continuation": "2026.6.dev13",
            "radiation": "2026.6.dev12",
        }[fields_source]
        if fields_source == "continuation":
            state = core_module("state")
            retired = list(getattr(state, "RETIRED_CONTINUATION_STATE_FIELDS", ()))
            schemas = {name: _real_zero() for name in retired}
            schemas["tair_av"] = {"enum": [0, 273.15]}
            given = {name: 0 for name in schemas}
            given["tair_av"] = 273.15
            partials = {}
            if "tstep_prev" in schemas:
                schemas["tstep_prev"] = {"type": "number"}
                partials["tstep_prev"] = (
                    "the value must be 0 or equal model.control.tstep"
                )
            what = "continuation-state placeholders"
        else:
            zeros = {
                "type": "array",
                "minItems": 7,
                "maxItems": 7,
                "items": _real_zero(),
            }
            schemas = {"qn_surfs": zeros, "dqndt_surf": copy.deepcopy(zeros)}
            partials = {}
            given = {"qn_surfs": [0] * 7, "dqndt_surf": [0] * 7}
            what = "radiation-memory zero placeholders"
        paths = ctx["instances"].get("InitialStates", [])
        forms = []
        for key, schema in sorted(schemas.items()):
            example = None
            unexercised = None
            if not paths:
                unexercised = "no InitialStates instance in the sample"
            else:
                example = {
                    "def": "InitialStates",
                    "form": [["set", [key], given[key]]],
                    "canonical": [],
                    "root_form": [["set", ["schema_version"], before]],
                    "root_canonical": [["set", ["schema_version"], before]],
                }
            forms.append(
                new_form(
                    f"label-gated:{fields_source}:{key}",
                    ctx["function"],
                    "key",
                    {"def": "InitialStates", "property": key},
                    schema,
                    f"initial_states.{key}: one of the {what} that the upgrade "
                    f"migration removes when schema_version is below {threshold}",
                    key=key,
                    condition=f"schema_version < {threshold}",
                    partial=partials.get(key),
                    merge=False,
                    example=example,
                    unexercised=unexercised,
                )
            )
        return forms

    return builder


def build_conditional_relaxation(ctx):
    """Wrap validators that relax checks while a scheme is inactive."""
    function = ctx["function"]
    entry = ctx["entry"]
    class_name = function["qualname"].split(".")[0]
    def_name = ctx["index"].def_for_class(
        ctx["record"]["classes"].get(class_name, type(class_name, (), {}))
    )
    return [
        new_form(
            f"inactive-scheme:{function['qualname']}",
            function,
            "value",
            {"def": def_name or class_name},
            None,
            entry.get("form_description", "relaxed values while a scheme is inactive"),
            condition=entry.get("condition", "the owning scheme is inactive"),
            partial="the relaxed values are described, not recorded as a schema",
            unexercised=(
                "a context-gated relaxation: it widens input only while the scheme "
                "named in the condition is inactive, so exercising it needs a "
                "configuration built for that state rather than a substitution into "
                "the sample"
            ),
        )
    ]


def build_underscore_top_level(ctx):
    """_reject_unknown_top_level_keys lets underscore-prefixed keys through."""
    return [
        new_form(
            "root-underscore-keys",
            ctx["function"],
            "key",
            {"def": ROOT, "pattern": "^_"},
            {},
            "top-level keys starting with an underscore are the reserved internal "
            "namespace and are accepted",
            example={
                "path": [],
                "form": [["set", ["_freeze_note"], "x"]],
                "canonical": [],
            },
        )
    ]


BUILDERS = {
    "hdd-list-release": build_hdd_list_release,
    "hdd-list-master": build_hdd_list_master,
    "hdd-from-legacy-list": build_hdd_from_legacy_list,
    "timezone-numeric": build_timezone_numeric,
    "timezone-enum-missing": build_timezone_enum_missing,
    "profile-coercion": build_profile_coercion,
    "doy-input": build_doy_input,
    "legacy-forcing-file": build_legacy_forcing_file,
    "legacy-output-file": build_legacy_output_file,
    "storage-heat-ohm-block": build_storage_heat_ohm_block,
    "orthogonal-physics": build_orthogonal_physics,
    "kdown-constant-block": build_kdown_constant_block,
    "spartacus-kdown-migration": build_spartacus_kdown_migration,
    "continuation-migration": build_label_gated_migration(
        "2026.6.dev14", "continuation"
    ),
    "radiation-memory-migration": build_label_gated_migration(
        "2026.6.dev13", "radiation"
    ),
    "conditional-relaxation": build_conditional_relaxation,
    "collapse-null-ref-value": build_collapse_null_ref_value,
    "underscore-top-level": build_underscore_top_level,
}


# ---------------------------------------------------------------------------
# Freeze-time check
# ---------------------------------------------------------------------------


class Loader:
    """Load documents with the package's own ``SUEWSConfig.from_yaml``."""

    def __init__(self, config_cls):
        self.config_cls = config_cls
        self.workdir = Path(tempfile.mkdtemp(prefix="freeze-"))
        self.path = self.workdir / "config.yml"
        self.cache: dict[str, tuple] = {}
        self.loads = 0

    def load(self, document) -> tuple[object, str | None]:
        text = yaml.safe_dump(document, sort_keys=False)
        key = hashlib.sha256(text.encode("utf-8")).hexdigest()
        if key in self.cache:
            return self.cache[key]
        self.path.write_text(text, encoding="utf-8")
        self.loads += 1
        cwd = os.getcwd()
        os.chdir(self.workdir)
        try:
            with warnings.catch_warnings():
                warnings.simplefilter("ignore")
                config = self.config_cls.from_yaml(str(self.path))
                dump = config.model_dump(mode="json")
                # Underscore-prefixed top-level keys are the loader's own
                # bookkeeping (``_yaml_raw`` holds the input text), not part
                # of the loaded value.
                result = (
                    {k: v for k, v in dump.items() if not str(k).startswith("_")},
                    None,
                )
        except Exception as exc:  # noqa: BLE001 - recorded as the reason
            message = " ".join(str(exc).split())
            result = (None, f"{type(exc).__name__}: {message[:300]}")
        finally:
            os.chdir(cwd)
        self.cache[key] = result
        return result


def _apply(document, base_path, ops):
    for op in ops:
        if op[0] == "set":
            _, rel, value = op
            node = get_path(document, base_path)
            for part in rel[:-1]:
                node = node.setdefault(part, {})
            node[rel[-1]] = copy.deepcopy(value)
        elif op[0] == "del":
            _, rel = op
            node = get_path(document, base_path)
            for part in rel[:-1]:
                node = node.get(part, {})
            if isinstance(node, dict):
                node.pop(rel[-1], None)
        else:  # pragma: no cover - builder bug
            raise FreezeError(f"unknown example op {op!r}")


def _release_storage_heat_block(instance, prop):
    """Flatten a nested storage_heat OHMIncQF block before exercising ohm_inc_qf.

    The flat ``ohm_inc_qf`` is refused while ``storage_heat`` carries the
    nested ``ohm: {include_qf: ...}`` choice, so the block is replaced by
    its flat code (from the package's own family table) first.
    """
    if prop not in ("ohm_inc_qf", "ohmincqf"):
        return
    block = instance.get("storage_heat")
    if not isinstance(block, dict):
        return
    families = getattr(core_module("physics_families"), "PHYSICS_FAMILIES", {})
    table = families.get("storage_heat", {})
    for family, codes in table.items():
        if family in block:
            instance["storage_heat"] = {"value": min(int(c) for c in codes)}
            return


def _strip_aliases(document, path, properties, aliases):
    instance = get_path(document, path)
    for prop in properties:
        for alias in aliases.get(prop, ()):
            instance.pop(alias, None)
        instance.pop(prop, None)


def exercise_forms(forms, sample, config_cls, instances, aliases, index) -> dict:
    """Run the freeze-time check for every form with an example."""
    loader = Loader(config_cls)
    baseline, baseline_error = loader.load(sample)
    if baseline_error:
        raise FreezeError(f"the package's own sample does not load: {baseline_error}")
    results: dict[str, dict] = {}
    failures: list[str] = []
    for form in forms:
        example = form.get("_example")
        if example is None:
            results[form["id"]] = {
                "status": "unexercised",
                "reason": form.get("_unexercised") or "no example",
            }
            continue
        cases = _cases(form, example, sample, instances, aliases, index, loader)
        checked = 0
        skipped: list[str] = []
        for label, form_doc, canonical_doc in cases:
            if form_doc is None:
                skipped.append(f"{label}: {canonical_doc}")
                continue
            canonical, canonical_error = loader.load(canonical_doc)
            if canonical_error:
                skipped.append(
                    f"{label}: canonical equivalent does not load ({canonical_error})"
                )
                continue
            loaded, error = loader.load(form_doc)
            if error:
                failures.append(f"{form['id']} [{label}]: form does not load: {error}")
                continue
            if loaded != canonical:
                failures.append(
                    f"{form['id']} [{label}]: loads, but model_dump differs from the "
                    "canonical equivalent"
                )
                continue
            checked += 1
        if checked:
            results[form["id"]] = {"status": "checked", "cases": checked}
            if skipped:
                results[form["id"]]["skipped"] = skipped
        else:
            results[form["id"]] = {
                "status": "unexercised",
                "reason": "; ".join(skipped) or "no case could be built",
            }
    if failures:
        raise FreezeError(
            "forms failed the freeze-time check:\n  " + "\n  ".join(failures)
        )
    return {"loads": loader.loads, "results": results}


def _cases(form, example, sample, instances, aliases, index, loader):
    """Yield (label, form document, canonical document) for one form."""
    out = []
    generated = example.get("generated")
    if generated == "key":
        move = example["move"]
        paths = instances.get(move["def"], [])
        if not paths:
            return [("key", None, f"no {move['def']} instance in the sample")]
        path = paths[0]
        dest_def, dest_prop = move["target"]
        rel = move["path"]
        base = copy.deepcopy(sample)
        instance = get_path(base, path)
        _release_storage_heat_block(instance, rel[0])
        value = _current_value(instance, rel, aliases.get(move["def"], {}))
        if value is _ABSENT:
            canonical_dump, _ = loader.load(sample)
            value = _dump_value(canonical_dump, path + tuple(rel))
            if value is _ABSENT:
                return [
                    ("key", None, f"{'.'.join(map(str, rel))} absent from the sample")
                ]
        if len(rel) > 1:
            # A key folded into a nested block: give the block with only that
            # leaf as the canonical form, and no block at all with the key.
            instance.pop(rel[0], None)
            canonical_doc = copy.deepcopy(base)
            _set_rel(get_path(canonical_doc, path), rel, value)
            form_doc = copy.deepcopy(base)
            get_path(form_doc, path)[move["key"]] = copy.deepcopy(value)
            out.append(("key", form_doc, canonical_doc))
            return out
        _strip_moved(instance, rel, aliases.get(move["def"], {}))
        canonical_doc = copy.deepcopy(base)
        _set_rel(get_path(canonical_doc, path), rel, value)
        form_doc = copy.deepcopy(base)
        get_path(form_doc, path)[move["key"]] = copy.deepcopy(value)
        out.append(("key", form_doc, canonical_doc))
        return out
    if generated == "token":
        def_name = example["def"]
        prop = example["property"]
        paths = instances.get(def_name, [])
        if not paths:
            return [("token", None, f"no {def_name} instance in the sample")]
        path = paths[0]
        for given, canonical in example["cases"]:
            base = copy.deepcopy(sample)
            _release_storage_heat_block(get_path(base, path), prop)
            _strip_aliases(base, path, [prop], aliases.get(def_name, {}))
            form_doc = copy.deepcopy(base)
            get_path(form_doc, path)[prop] = copy.deepcopy(given)
            canonical_doc = copy.deepcopy(base)
            get_path(canonical_doc, path)[prop] = copy.deepcopy(canonical)
            out.append((json.dumps(given, sort_keys=True), form_doc, canonical_doc))
        return out
    if "def" in example:
        paths = instances.get(example["def"], [])
        if not paths:
            return [("declared", None, f"no {example['def']} instance in the sample")]
        path = paths[0]
    else:
        path = tuple(example["path"])
    base = copy.deepcopy(sample)
    def_aliases = {}
    for name, def_paths in instances.items():
        if path in def_paths:
            def_aliases = aliases.get(name, {})
    if example.get("remove_aliases"):
        _strip_aliases(base, path, example["remove_aliases"], def_aliases)
    for root_path in example.get("root_remove", []):
        _apply(base, (), [["del", root_path]])
    form_doc = copy.deepcopy(base)
    _apply(form_doc, path, example["form"])
    _apply(form_doc, (), example.get("root_form", []))
    canonical_doc = copy.deepcopy(base)
    _apply(canonical_doc, path, example["canonical"])
    _apply(canonical_doc, (), example.get("root_canonical", []))
    out.append(("declared", form_doc, canonical_doc))
    return out


_ABSENT = object()


def _current_value(instance, rel, def_aliases):
    node = instance
    for position, part in enumerate(rel):
        if not isinstance(node, dict):
            return _ABSENT
        if part in node:
            node = node[part]
            continue
        if position == 0:
            for alias in def_aliases.get(part, ()):
                if alias in node:
                    node = node[alias]
                    break
            else:
                return _ABSENT
        else:
            return _ABSENT
    return copy.deepcopy(node)


def _dump_value(dump, path):
    node = dump
    for part in path:
        if isinstance(node, dict) and part in node:
            node = node[part]
        elif isinstance(node, list) and isinstance(part, int) and part < len(node):
            node = node[part]
        else:
            return _ABSENT
    # Some serialisers return enum members even in JSON mode; give the
    # plain value so the default can be written back as YAML input.
    return json.loads(json.dumps(node, default=lambda o: getattr(o, "value", str(o))))


def _strip_moved(instance, rel, def_aliases):
    first = rel[0]
    for alias in def_aliases.get(first, ()):
        if len(rel) == 1:
            instance.pop(alias, None)
    if len(rel) == 1:
        instance.pop(first, None)
        return
    node = instance.get(first)
    for part in rel[1:-1]:
        if not isinstance(node, dict):
            return
        node = node.get(part)
    if isinstance(node, dict):
        node.pop(rel[-1], None)


def _set_rel(instance, rel, value):
    node = instance
    for part in rel[:-1]:
        node = node.setdefault(part, {})
    node[rel[-1]] = copy.deepcopy(value)


# ---------------------------------------------------------------------------
# Driver
# ---------------------------------------------------------------------------


def freeze(policy_path: Path, sample_path: Path, *, exercise: bool = True) -> dict:
    """Return the frozen artefact content for the package in this environment."""
    logging.disable(logging.CRITICAL)
    config_cls = import_config_class()
    policy = load_policy(policy_path)
    schema, opened = closed_export(config_cls)
    index = SchemaIndex(schema)
    records = enumerate_functions(config_cls)
    sample = yaml.safe_load(sample_path.read_text(encoding="utf-8"))

    inventory = []
    unmapped = []
    for key in sorted(records, key=lambda k: (k[0], k[1], k[2])):
        record = records[key]
        entry = policy.get((record["qualname"], record["sha256"]))
        item = function_entry(record)
        if entry is None:
            unmapped.append(item)
            continue
        if entry.get("module") not in (None, record["module"]):
            raise FreezeError(
                f"policy entry for {record['qualname']} names module {entry['module']}, "
                f"found {record['module']}"
            )
        item["disposition"] = entry["kind"]
        item["reason"] = entry["reason"]
        inventory.append((item, record, entry))
    if unmapped:
        return {"unmapped": unmapped, "functions": [i for i, _, _ in inventory]}

    notes: list[str] = []
    forms: list[dict] = []
    candidates = str_dict_candidates()
    aliases: dict[str, dict[str, list[str]]] = {}
    for item, record, entry in inventory:
        if entry["kind"] == KIND_KEY_ALIASES:
            moves = probe_key_aliases(record, index, candidates, notes)
            for move in moves:
                if len(move["path"]) == 1:
                    aliases.setdefault(move["def"], {}).setdefault(
                        move["path"][0], []
                    ).append(move["key"])
            forms.extend(key_alias_forms(item, entry, moves, index))
        elif entry["kind"] == KIND_PHYSICS_TOKENS:
            forms.extend(physics_token_forms(record, index, notes))

    instances = find_instances(index, sample)
    for item, record, entry in inventory:
        for builder_name in entry.get("builders", []):
            builder = BUILDERS.get(builder_name)
            if builder is None:
                raise FreezeError(f"policy names unknown builder {builder_name!r}")
            ctx = {
                "function": item,
                "record": record,
                "entry": entry,
                "index": index,
                "instances": instances,
                "sample": sample,
            }
            for form in builder(ctx):
                form["function"] = f"{item['module']}:{item['qualname']}"
                forms.append(form)
    _check_unique(forms)
    forms.sort(key=lambda f: f["id"])

    exercise_result = None
    if exercise:
        exercise_result = exercise_forms(
            forms, sample, config_cls, instances, aliases, index
        )

    public_forms = [
        {k: v for k, v in f.items() if not k.startswith("_")} for f in forms
    ]
    helpers = {}
    for name in (
        "physics_families",
        "physics_orthogonal",
        "field_renames",
        "timezone_enum",
    ):
        module = core_module(name)
        if module is not None:
            helpers[module.__name__] = module_sha256(module)
    import pydantic

    import supy

    return {
        "label": package_schema_version(),
        "package_version": getattr(supy, "__version__", None),
        "pydantic": pydantic.VERSION,
        "python": ".".join(map(str, sys.version_info[:3])),
        "schema": schema,
        "opened": opened,
        "functions": [i for i, _, _ in inventory],
        "forms": public_forms,
        "notes": sorted(set(notes)),
        "helpers": helpers,
        "exercise": exercise_result,
    }


def _check_unique(forms):
    seen = set()
    for form in forms:
        if form["id"] in seen:
            raise FreezeError(f"duplicate form id {form['id']!r}")
        seen.add(form["id"])


def main(argv=None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--policy", type=Path, required=True)
    parser.add_argument("--sample", type=Path, required=True)
    parser.add_argument("--out", type=Path, required=True)
    parser.add_argument("--no-exercise", action="store_true")
    parser.add_argument(
        "--sources",
        type=Path,
        help="write the source of every enumerated function here (policy authoring aid)",
    )
    args = parser.parse_args(argv)
    try:
        result = freeze(args.policy, args.sample, exercise=not args.no_exercise)
    except FreezeError as exc:
        print(f"freeze failed: {exc}", file=sys.stderr)
        return 1
    if args.sources:
        config_cls = import_config_class()
        chunks = []
        for record in enumerate_functions(config_cls).values():
            target = _unwrap_callable(record["callable"])
            try:
                text = inspect.getsource(target)
            except (OSError, TypeError):
                text = ""
            chunks.append(
                f"##### {record['module']}:{record['qualname']} {record['sha256']}\n{text}"
            )
        args.sources.write_text("\n".join(sorted(chunks)), encoding="utf-8")
    args.out.write_text(
        json.dumps(result, indent=1, sort_keys=True, ensure_ascii=True) + "\n",
        encoding="utf-8",
    )
    if "unmapped" in result:
        print(
            f"freeze failed: {len(result['unmapped'])} function(s) have no disposition",
            file=sys.stderr,
        )
        for item in result["unmapped"]:
            print(
                f"  {item['module']}:{item['qualname']} {item['sha256']}",
                file=sys.stderr,
            )
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
