"""Field-by-field diff of the configuration schema across releases (#2718).

The field-name ledger (``src/supy/data_model/core/field_names.tsv``) joins two
spellings as one field through its unguarded ``rename``, ``alias``,
``accept`` and ``fold`` events (``field_names._same_quantity``). This script
asks the released schemas themselves whether each such edge joins the same
quantity, so that the answer does not rest on reading the history by hand.

The release schemas are the frozen ones of #2733
(``src/supy/data_model/configuration/artefacts/``), read through
``supy.data_model.configuration.frozen_schema.schema(release)``, which
checks each against its recorded digest. Each release stands at the lineage
label its artefact is filed under (2025.10.15: ``2025.10``; 2025.11.20:
``2025.12``; 2026.1.28: ``2026.1``; 2026.4.3: ``2026.4``; 2026.6.5:
``2026.5``). The source tree stands at its current label and is exported.

Three subcommands:

``export OUT.json``
    Run with a build of the source tree (or a release's own Python
    environment). Writes ``SUEWSConfig.model_json_schema()`` with
    ``additionalProperties: false`` set on every object schema that has
    ``properties`` (maps keep their value schema), the schema label the
    package declares, the supy and pydantic versions, and the model-class
    lineage (MRO) of every model reachable from ``SUEWSConfig``, which
    resolves a ledger owner to the defs that inherit its fields.

``lineage --export RELEASE=EXPORT.json ... --out LINEAGE.json``
    A JSON Schema does not say which model inherits from which, so the
    frozen artefacts cannot resolve a ledger owner to its heirs. This
    writes ``scripts/data_model/release_model_lineage.json``: for each
    release, the base models of every model that has any, taken from that
    release's own export, with the digest of the frozen schema it belongs
    to. An export whose schema is not the frozen schema of its release is
    refused. Run it once per newly frozen release (a release's own
    environment is the one ``freeze_configuration_schema.py`` builds).

``build --source EXPORT.json --out VERDICTS.json``
    Run from the repository root. Reads every frozen release in lineage
    order, then the source export last. Builds the field table and the
    edge verdicts and writes them, with the snapshots, their schema digests,
    PyPI cutoffs and commits, and the recipe, to
    ``test/fixtures/field_names/quantity_verdicts.json``, which
    ``test/unit/test_field_name_quantities.py`` reads. Only the standard
    library is needed: ``supy.units`` and the frozen-schema reader are
    loaded from this tree without importing the package.

Field table
-----------
Every property of every model def (the root ``SUEWSConfig`` included; the
``RefValue_*`` wrappers excluded) is summarised as one normalised value
type: ``$ref`` followed, ``anyOf`` with ``null`` read as optional, a
``RefValue`` wrapper ``{value, ref}`` unwrapped to its value type, a scalar
as its JSON kind, an array with its item type, an object with its def name,
a map with its value type, an enumeration as ``enum`` with its set of values
kept apart. The unit is the ``unit`` (else ``conditional_unit``) the field's
metadata carries, and the default is the schema default. For each pair of
consecutive snapshots and each (def, field) the table records ``added``,
``removed``, ``type``, ``enum``, ``unit`` and ``default`` changes. Input
forms (values a ``before`` validator widens) come from the frozen-schema
``before_forms.json`` of #2733; until those exist every pair records them as
not available.

Edge verdicts
-------------
For every ``rename``, ``alias``, ``accept`` and ``fold`` row, ``old`` is
looked up in the defs of its owner (the owner and every class inheriting
from it) in each snapshot before the row's ``at``, and ``new`` (a dotted
fold target through the block's def) in the first snapshot at or after it.
Two choices go beyond a literal lookup:

- A spelling that no snapshot holds (most ``2026.5.devN`` and
  ``2026.6.devN`` intermediates) is followed along the owner's chain of
  unguarded renames, aliases, accepted spellings and folds: forward from
  ``new`` to the first spelling a snapshot holds, backward from ``old`` to
  the last one. The chain is recorded with the verdict.
- ``old`` is compared in every snapshot that holds it, not only the last:
  a spelling whose own type changed while it kept its name (an hourly
  profile in 2026.1.28, a scalar from 2026.4.3) joins two quantities.

Units are compared after a notation rewrite (``kg m^-3`` and ``kg m-3``,
``dimensionless`` and ``1``, ``degC*day`` and ``K d`` are one unit), parsed
with ``supy.units`` where its vocabulary allows. ``SAME`` when every
comparison agrees on type and enumeration set and no two recorded units
differ (but see Limits for ``NOT DETECTABLE FROM THE SCHEMA``);
``NEEDS GUARD`` otherwise, with both snapshots, both summaries and whether
the difference holds at the event itself (``differs_at_the_event``: the
last snapshot with ``old`` against the first with ``new``) or only in an
earlier snapshot of ``old``; ``NOT FOUND`` when either side, chain
included, is in no snapshot, with the owners' defs and snapshots searched.
A ``NEEDS GUARD`` row listed in ``scripts/data_model/quantity_accepted.json``
(judged one quantity by the maintainer, with evidence from the Fortran
consumer or the metadata history) becomes ``SAME (accepted)``; the computed
verdict and evidence stay with it, and an entry that no longer matches an
unguarded ``NEEDS GUARD`` row is recorded as stale.
A unit absent on one side is "not recorded", not a difference.

Limits
------
- A change of meaning with the same type, unit and enumeration set (a code
  renumbered, a unit the metadata does not record, a value rescaled by
  handler code) is not detectable from the schema. An edge the schemas
  find no difference in, but whose spellings the converter
  (``src/supy/util/converter/yaml_upgrade.py``) names as a string inside a
  function, gets the verdict ``NOT DETECTABLE FROM THE SCHEMA`` with those
  functions, never ``SAME``: the handler code is the only evidence. That
  list is a lower bound: a function that reaches a spelling through a
  module-level table or constant (``_PROFILE_RENAME_PAIRS``) is not seen.
- Unit metadata is absent in places, so ``SAME`` can rest on type and
  enumeration alone; the table counts those edges
  (``same_with_a_unit_unrecorded``).
- Events older than the lineage root (2025.10.15, label ``2025.10``) have
  no snapshot pair; their ``old`` spellings are in no snapshot and come out
  ``NOT FOUND``.
- An old spelling that only a ``before`` validator accepts never appears
  in an export and comes out ``NOT FOUND`` as well.
- From 2026.6.5 on the export describes the internal form only: readable
  tokens, nested physics-family forms and public key aliases enter through
  ``before`` validators, so input-form comparisons are not available here.
"""

import argparse
import ast
from collections.abc import Iterator
import contextlib
import csv
import hashlib
import importlib
from itertools import pairwise
import json
from pathlib import Path
import re
import sys
import types

LEDGER = Path("src/supy/data_model/core/field_names.tsv")
UNITS = Path("src/supy/units.py")
VERSIONS = Path("src/supy/data_model/configuration/version.py")
CONVERTER = Path("src/supy/util/converter/yaml_upgrade.py")
JOINS = ("rename", "alias", "accept", "fold")
NOT_DETECTABLE = "NOT DETECTABLE FROM THE SCHEMA"
ACCEPTED = Path("scripts/data_model/quantity_accepted.json")
SAME_ACCEPTED = "SAME (accepted)"
ROOT_DEF = "SUEWSConfig"
ARTEFACTS = Path("src/supy/data_model/configuration/artefacts")
MODEL_LINEAGE = Path("scripts/data_model/release_model_lineage.json")
SOURCE = "source"

RECIPE = (
    "Releases: the frozen schemas under "
    "src/supy/data_model/configuration/artefacts/, read with "
    "frozen_schema.schema(release); their model lineage from "
    "scripts/data_model/release_model_lineage.json (written by the lineage "
    "subcommand from each release's own export, refused unless that export "
    "equals the frozen schema). Source: a build of this tree, exported with "
    "python -I scripts/data_model/diff_configuration_schemas.py export "
    "source.json (SUEWSConfig.model_json_schema() with additionalProperties "
    "false on every object schema with properties). Then: python "
    "scripts/data_model/diff_configuration_schemas.py build --source "
    "source.json --commit RELEASE=SHA ... --out "
    "test/fixtures/field_names/quantity_verdicts.json"
)


# -- export ---------------------------------------------------------------------


def export(out: str) -> None:
    """Write the closed schema export of the installed ``supy`` to *out*."""
    import typing  # noqa: PLC0415

    import pydantic  # noqa: PLC0415
    from pydantic import BaseModel  # noqa: PLC0415

    try:
        from supy.data_model.core import SUEWSConfig  # noqa: PLC0415
    except ImportError:
        from supy.data_model import SUEWSConfig  # noqa: PLC0415
    import supy  # noqa: PLC0415

    label = None
    for module in (
        "supy.data_model.configuration.version",
        "supy.data_model.schema.version",
        "supy.data_model.schema",
    ):
        try:
            label = getattr(
                __import__(module, fromlist=["_"]), "CURRENT_SCHEMA_VERSION", None
            )
        except ImportError:
            continue
        if label:
            break

    schema = SUEWSConfig.model_json_schema()

    def close(node: object) -> None:
        if isinstance(node, dict):
            if (
                node.get("type") == "object"
                and "properties" in node
                and node.get("additionalProperties") in {None, True}
            ):
                node["additionalProperties"] = False
            for value in node.values():
                close(value)
        elif isinstance(node, list):
            for value in node:
                close(value)

    close(schema)

    seen: dict[type, None] = {}

    def held(annotation: object) -> list[object]:
        out = [annotation]
        for arg in typing.get_args(annotation):
            out += held(arg)
        return out

    def walk(cls: type) -> None:
        if cls in seen:
            return
        seen[cls] = None
        for field in cls.model_fields.values():
            for item in held(field.annotation):
                if isinstance(item, type) and issubclass(item, BaseModel):
                    walk(item)

    walk(SUEWSConfig)
    classes = {
        cls.__name__: [
            base.__name__
            for base in cls.__mro__
            if isinstance(base, type)
            and issubclass(base, BaseModel)
            and base is not BaseModel
        ]
        for cls in seen
    }
    document = {
        "schema": schema,
        "classes": classes,
        "label": label,
        "supy": getattr(supy, "__version__", None),
        "pydantic": pydantic.VERSION,
    }
    Path(out).write_text(
        json.dumps(document, indent=1, sort_keys=True) + "\n", encoding="utf-8"
    )
    print(out, len(schema.get("$defs", {})), "defs, label", label)


# -- normalised field summaries -------------------------------------------------


class Snapshot:
    """One closed schema: its defs, model lineage and field summaries.

    *data* holds ``schema``, ``classes``, ``label``, ``supy`` and
    ``pydantic``; *sha256* is the digest of the schema's source (the frozen
    ``schema.json``, or the export file of the source tree).
    """

    def __init__(
        self,
        release: str,
        point: str,
        data: dict,
        sha256: str,
        units: types.ModuleType,
        cutoff: str | None = None,
    ) -> None:
        self.release = release
        self.point = point
        self.sha256 = sha256
        self.cutoff = cutoff
        self.label = data["label"]
        self.supy = data["supy"]
        self.pydantic = data["pydantic"]
        self.classes: dict[str, list[str]] = data["classes"]
        schema = data["schema"]
        self.defs: dict[str, dict] = dict(schema.get("$defs", {}))
        self.defs[ROOT_DEF] = {k: v for k, v in schema.items() if k != "$defs"}
        self.models = {
            name: node
            for name, node in self.defs.items()
            if "properties" in node and not name.startswith("RefValue")
        }
        self.fields = {
            (owner, name): summarise(self, prop, units)
            for owner, node in self.models.items()
            for name, prop in node["properties"].items()
        }

    def owner_defs(self, owner: str) -> list[str]:
        """Return the model defs holding *owner*'s fields (it and its heirs)."""
        found = [
            name
            for name in self.models
            if owner == name or owner in self.classes.get(name, ())
        ]
        return sorted(found)

    def lookup(self, owner: str, spelling: str) -> dict[str, dict]:
        """Return ``{def: summary}`` for *spelling* (dotted = through a block)."""
        head, _, rest = spelling.partition(".")
        out = {}
        for name in self.owner_defs(owner):
            summary = self.fields.get((name, head))
            if summary is None:
                continue
            if not rest:
                out[name] = summary
                continue
            block = summary["type"]
            target = block[len("object:") :] if block.startswith("object:") else None
            if target in self.models:
                inner = self.lookup(target, rest)
                for inner_def, inner_summary in inner.items():
                    out[f"{name}.{head}->{inner_def}"] = inner_summary
        return out


def _ref_name(ref: str) -> str:
    return ref.rsplit("/", 1)[-1]


def _kind(snapshot: Snapshot, node: dict, enums: set, depth: int = 0) -> str:  # noqa: PLR0911, PLR0912 -- one branch per JSON Schema form
    """Return the normalised value type of *node*; collect enum values."""
    if depth > 20:
        return "recursive"
    if "$ref" in node:
        name = _ref_name(node["$ref"])
        target = snapshot.defs.get(name, {})
        if name.startswith("RefValue"):
            value = target.get("properties", {}).get("value", {})
            return _kind(snapshot, value, enums, depth + 1)
        if "enum" in target:
            enums.update(map(json.dumps, target["enum"]))
            return "enum:" + _scalar(target.get("type"), target["enum"])
        if "properties" in target:
            return "object:" + name
        return _kind(snapshot, target, enums, depth + 1)
    for key in ("anyOf", "oneOf"):
        if key in node:
            kinds = {_kind(snapshot, sub, enums, depth + 1) for sub in node[key]}
            kinds.discard("null")
            return (
                next(iter(kinds))
                if len(kinds) == 1
                else "union[" + "|".join(sorted(kinds)) + "]"
            )
    if "allOf" in node and len(node["allOf"]) == 1:
        return _kind(snapshot, node["allOf"][0], enums, depth + 1)
    if "enum" in node:
        enums.update(map(json.dumps, node["enum"]))
        return "enum:" + _scalar(node.get("type"), node["enum"])
    if "const" in node:
        enums.add(json.dumps(node["const"]))
        return "enum:" + _scalar(node.get("type"), [node["const"]])
    kind = node.get("type")
    if isinstance(kind, list):
        kinds = sorted(k for k in kind if k != "null")
        return kinds[0] if len(kinds) == 1 else "union[" + "|".join(kinds) + "]"
    if kind == "array":
        if "prefixItems" in node:
            items = [
                _kind(snapshot, sub, enums, depth + 1) for sub in node["prefixItems"]
            ]
            return "tuple[" + ",".join(items) + "]"
        return "array[" + _kind(snapshot, node.get("items", {}), enums, depth + 1) + "]"
    if kind == "object":
        extra = node.get("additionalProperties")
        if isinstance(extra, dict):
            return "map[" + _kind(snapshot, extra, enums, depth + 1) + "]"
        if "properties" in node:
            return "object:" + node.get("title", "inline")
        return "map[any]"
    if kind in {"number", "integer", "string", "boolean", "null"}:
        return kind
    return "any"


def _scalar(kind: object, values: list) -> str:
    if isinstance(kind, str):
        return kind
    kinds = sorted({type(v).__name__ for v in values})
    return "/".join(kinds)


def summarise(snapshot: Snapshot, prop: dict, units: types.ModuleType) -> dict:
    """Return the normalised summary of one property schema."""
    enums: set[str] = set()
    kind = _kind(snapshot, prop, enums)
    unit = prop.get("unit")
    if unit is None and "conditional_unit" in prop:
        unit = json.dumps(prop["conditional_unit"], sort_keys=True)
    return {
        "type": kind,
        "enum": sorted(enums),
        "unit": unit,
        "unit_key": unit_key(unit, units),
        "default": json.dumps(prop["default"], sort_keys=True)
        if "default" in prop
        else None,
    }


# -- units ----------------------------------------------------------------------

# Notation only: the unit metadata moved to the strict CF subset of
# ``supy.units`` during the 2026.6 cycle (``kg m^-3`` -> ``kg m-3``,
# ``dimensionless`` -> ``1``). These rewrites change spelling, never scale.
_NOTATION = (
    (re.compile(r"\^"), ""),
    (re.compile(r"\*"), " "),
    (re.compile(r"\u00b2"), "2"),
    (re.compile(r"\u00b3"), "3"),
    (re.compile(r"^(dimensionless|-)$"), "1"),
    (re.compile(r"\bdays?\b"), "d"),
    (re.compile(r"\bhours?\b"), "h"),
    (re.compile(r"\bdegC d\b"), "K d"),
    (re.compile(r"\s+"), " "),
)


@contextlib.contextmanager
def _tree_packages() -> Iterator[None]:
    """Stand in for ``supy`` with bare packages over this tree's sources.

    Nothing of the package is imported: a module asked for inside the block
    is found by path, and the stand-ins are removed on the way out.
    """
    saved = {
        k: sys.modules.pop(k)
        for k in list(sys.modules)
        if k == "supy" or k.startswith("supy.")
    }
    root = UNITS.parent
    for name, path in (
        ("supy", root),
        ("supy.data_model", root / "data_model"),
        ("supy.data_model.configuration", ARTEFACTS.parent),
    ):
        package = types.ModuleType(name)
        package.__path__ = [str(path)]
        sys.modules[name] = package
    try:
        yield
    finally:
        for key in [k for k in sys.modules if k == "supy" or k.startswith("supy.")]:
            del sys.modules[key]
        sys.modules.update(saved)


def _units_module() -> types.ModuleType:
    """Load ``supy.units`` from this tree without importing the package."""
    with _tree_packages():
        return importlib.import_module("supy.units")


def _release_order(lineage: tuple[str, ...]) -> list[tuple[str, str]]:
    """Return ``(lineage label, release)`` for every frozen release, in order."""
    index = json.loads((ARTEFACTS / "index.json").read_text(encoding="utf-8"))
    pairs = [
        (label, release)
        for label, releases in index["lineages"].items()
        for release in releases
    ]
    for label, release in pairs:
        if label not in lineage:
            raise SystemExit(f"{release}: {label!r} is not a SCHEMA_VERSIONS key")
    return sorted(
        pairs,
        key=lambda pair: (
            lineage.index(pair[0]),
            tuple(int(part) for part in pair[1].split(".")),
        ),
    )


def _manifest(label: str, release: str) -> dict:
    path = ARTEFACTS / label / release / "manifest.json"
    return json.loads(path.read_text(encoding="utf-8"))


def frozen_schemas(releases: list[str]) -> dict[str, dict]:
    """Return the frozen schema of each release, digest-checked by the reader."""
    with _tree_packages():
        reader = importlib.import_module("supy.data_model.configuration.frozen_schema")
        return {release: reader.schema(release) for release in releases}


def release_snapshots(
    lineage: tuple[str, ...], units: types.ModuleType
) -> list[Snapshot]:
    """Return one snapshot per frozen release, in lineage order."""
    order = _release_order(lineage)
    schemas = frozen_schemas([release for _, release in order])
    recorded = json.loads(MODEL_LINEAGE.read_text(encoding="utf-8"))["releases"]
    snapshots = []
    for label, release in order:
        manifest = _manifest(label, release)
        digest = manifest["files"]["schema.json"]
        entry = recorded.get(release)
        if entry is None or entry["schema"] != digest:
            raise SystemExit(
                f"{MODEL_LINEAGE}: no model lineage for the frozen schema of "
                f"{release} ({digest}); run the lineage subcommand"
            )
        data = {
            "schema": schemas[release],
            "classes": {name: [name, *bases] for name, bases in entry["bases"].items()},
            "label": manifest["current_schema_version"],
            "supy": manifest["package"]["version"],
            "pydantic": manifest["pydantic"],
        }
        snapshots.append(
            Snapshot(
                release,
                label,
                data,
                digest.removeprefix("sha256:"),
                units,
                manifest["package"]["exclude_newer"],
            )
        )
    return snapshots


def source_snapshot(
    path: Path, lineage: tuple[str, ...], units: types.ModuleType
) -> Snapshot:
    """Return the snapshot of the source tree from its export at *path*."""
    raw = path.read_bytes()
    data = json.loads(raw)
    if data["label"] not in lineage:
        raise SystemExit(f"{path}: {data['label']!r} is not a SCHEMA_VERSIONS key")
    return Snapshot(SOURCE, data["label"], data, hashlib.sha256(raw).hexdigest(), units)


def write_lineage(pairs: list[str], out: Path) -> None:
    """Write the base models of each release's models to *out*."""
    lineage = read_lineage(VERSIONS)
    order = {release: label for label, release in _release_order(lineage)}
    exports = dict(pair.split("=", 1) for pair in pairs)
    missing = sorted(set(order) - set(exports))
    if missing or set(exports) - set(order):
        raise SystemExit(
            f"one export per frozen release is needed; missing {missing}, "
            f"not frozen {sorted(set(exports) - set(order))}"
        )
    schemas = frozen_schemas(list(order))
    lines = [
        "{",
        ' "about": "Written by scripts/data_model/diff_configuration_schemas.py '
        "lineage; read by its build subcommand. The base models of each "
        "model, from each release's own export, beside the digest of the "
        'frozen schema that export equals. Do not edit by hand.",',
        ' "releases": {',
    ]
    for number, (release, label) in enumerate(order.items()):
        data = json.loads(Path(exports[release]).read_text(encoding="utf-8"))
        if data["schema"] != schemas[release]:
            raise SystemExit(
                f"{exports[release]}: not the frozen schema of {release}; "
                "export it from the environment the freeze used"
            )
        bases = {
            name: mro[1:] for name, mro in sorted(data["classes"].items()) if mro[1:]
        }
        lines += [
            f"  {json.dumps(release)}: {{",
            f'   "schema": {json.dumps(_manifest(label, release)["files"]["schema.json"])},',
            '   "bases": {',
            *(
                f"    {json.dumps(name)}: {json.dumps(mro)}"
                + ("," if position < len(bases) - 1 else "")
                for position, (name, mro) in enumerate(bases.items())
            ),
            "   }",
            "  }" + ("," if number < len(order) - 1 else ""),
        ]
    lines += [" }", "}"]
    out.write_text("\n".join(lines) + "\n", encoding="ascii")
    json.loads(out.read_text(encoding="ascii"))
    print(out, {release: len(schemas[release].get("$defs", {})) for release in order})


def unit_key(unit: str | None, units: types.ModuleType) -> str | None:
    """Return a notation-independent key for *unit*; ``None`` when unrecorded.

    The notation is rewritten (:data:`_NOTATION`) and parsed with the source
    tree's ``supy.units``; two units that parse compare by scale, offset and
    dimension. A unit outside that vocabulary (``umol CO2 / umol photons``,
    selector-dependent units) compares as its rewritten text.
    """
    if unit is None:
        return None
    text = unit.strip()
    if text.startswith("{"):
        return "text:" + text
    for pattern, replacement in _NOTATION:
        text = pattern.sub(replacement, text).strip()
    try:
        parsed = units.parse_unit(text)
    except ValueError:
        return "text:" + text
    return f"si:{parsed.dimension}:{parsed.scale:.12g}:{parsed.offset:.12g}"


# -- field table ----------------------------------------------------------------


def field_changes(older: Snapshot, newer: Snapshot) -> list[list[str]]:
    """Return ``[def, field, change, detail]`` rows between two snapshots."""
    rows = []
    for key in sorted(set(older.fields) | set(newer.fields)):
        before, after = older.fields.get(key), newer.fields.get(key)
        if before is None:
            rows.append([*key, "added", after["type"]])
            continue
        if after is None:
            rows.append([*key, "removed", before["type"]])
            continue
        for part in ("type", "enum", "unit_key", "default"):
            if before[part] != after[part]:
                shown = "unit" if part == "unit_key" else part
                field = "unit" if part == "unit_key" else part
                rows.append([
                    *key,
                    shown,
                    f"{_show(before[field])} -> {_show(after[field])}",
                ])
        if before["unit_key"] == after["unit_key"] and before["unit"] != after["unit"]:
            rows.append([
                *key,
                "unit notation",
                f"{_show(before['unit'])} -> {_show(after['unit'])}",
            ])
    return rows


def _show(value: object) -> str:
    if isinstance(value, list):
        return "{" + ", ".join(value) + "}"
    return "none" if value is None else str(value)


# -- ledger edges ---------------------------------------------------------------


def read_lineage(path: Path) -> tuple[str, ...]:
    """Return the keys of ``SCHEMA_VERSIONS`` in lineage order, read statically."""
    for node in ast.parse(path.read_text(encoding="utf-8")).body:
        target = getattr(node, "target", None) or (
            node.targets[0] if isinstance(node, ast.Assign) else None
        )
        if getattr(target, "id", None) == "SCHEMA_VERSIONS":
            return tuple(key.value for key in node.value.keys)
    raise SystemExit(f"{path}: SCHEMA_VERSIONS not found")


def read_ledger(path: Path) -> list[dict]:
    """Return the ledger rows in file (lineage) order, with their line number."""
    with path.open(encoding="utf-8", newline="") as handle:
        rows = list(csv.DictReader(handle, delimiter="\t", quoting=csv.QUOTE_NONE))
    for line, row in enumerate(rows, start=2):
        row["line"] = line
    return rows


def _forward(rows: list[dict], owner: str, spelling: str, after: int) -> list[str]:
    """Follow unguarded joins of *owner* from *spelling* after row *after*."""
    chain, line = [], after
    while True:
        step = next(
            (
                r
                for r in rows
                if r["line"] > line
                and r["owner"] == owner
                and r["kind"] in JOINS
                and not r["guard"]
                and r["old"] == spelling
            ),
            None,
        )
        if step is None:
            return chain
        spelling, line = step["new"], step["line"]
        chain.append(spelling)


def _backward(rows: list[dict], owner: str, spelling: str, before: int) -> list[str]:
    """Follow unguarded joins of *owner* back to *spelling* before row *before*."""
    chain, line = [], before
    while True:
        step = next(
            (
                r
                for r in reversed(rows)
                if r["line"] < line
                and r["owner"] == owner
                and r["kind"] in JOINS
                and not r["guard"]
                and r["new"] == spelling
            ),
            None,
        )
        if step is None:
            return chain
        spelling, line = step["old"], step["line"]
        chain.append(spelling)


def _holders(snapshots, owner, spelling):
    return [
        (snap, found) for snap in snapshots if (found := snap.lookup(owner, spelling))
    ]


def _summary_text(found: dict[str, dict]) -> dict[str, dict]:
    return {name: dict(summary) for name, summary in sorted(found.items())}


def converter_mentions(path: Path) -> dict[str, list[str]]:
    """Map each string literal used inside a converter function to its functions."""
    tree = ast.parse(path.read_text(encoding="utf-8"))
    out: dict[str, set[str]] = {}
    for node in ast.walk(tree):
        if isinstance(node, ast.FunctionDef):
            for inner in ast.walk(node):
                if isinstance(inner, ast.Constant) and isinstance(inner.value, str):
                    out.setdefault(inner.value, set()).add(node.name)
    return {key: sorted(value) for key, value in out.items()}


def verdict(rows, row, snapshots, mentions, lineage) -> dict:  # noqa: PLR0912, PLR0914, PLR0915 -- one pass per edge
    """Return the verdict for one ledger join *row*.

    ``old`` is looked for in the snapshots whose lineage point precedes the
    event's ``at``, ``new`` in those at or after it.
    """
    owner, old, new = row["owner"], row["old"], row["new"]
    at = lineage.index(row["at"])
    before = [s for s in snapshots if lineage.index(s.point) < at]
    after = [s for s in snapshots if lineage.index(s.point) >= at]
    edge = {
        "line": row["line"],
        "owner": owner,
        "at": row["at"],
        "kind": row["kind"],
        "old": old,
        "new": new,
        "guard": row["guard"] or None,
    }
    old_side, old_chain = old, []
    old_found = _holders(before, owner, old)
    if not old_found:
        for spelling in _backward(rows, owner, old, row["line"]):
            old_chain.append(spelling)
            if found := _holders(before, owner, spelling):
                old_side, old_found = spelling, found
                break
    new_side, new_chain = new, []
    new_found = _holders(after, owner, new)
    if not new_found:
        for spelling in _forward(rows, owner, new, row["line"]):
            new_chain.append(spelling)
            if found := _holders(after, owner, spelling):
                new_side, new_found = spelling, found
                break
    edge["old_resolved"] = old_side if old_chain else None
    edge["new_resolved"] = new_side if new_chain else None
    if not old_found or not new_found:
        searched = sorted({d for s in snapshots for d in s.owner_defs(owner)})
        missing = [
            side
            for side, found, chain in (
                ("old", old_found, old_chain),
                ("new", new_found, new_chain),
            )
            if not found
        ]
        edge["verdict"] = "NOT FOUND"
        edge["evidence"] = {
            "missing": missing,
            "followed": {"old": old_chain, "new": new_chain},
            "defs_searched": searched,
            "old_searched_in": [s.release for s in before],
            "new_searched_in": [s.release for s in after],
        }
        return edge
    first_new, new_summary = new_found[0]
    reference = next(iter(new_summary.values()))
    differences = []
    for snap, found in old_found:
        for name, summary in found.items():
            parts = [
                part for part in ("type", "enum") if summary[part] != reference[part]
            ]
            if (
                summary["unit_key"]
                and reference["unit_key"]
                and summary["unit_key"] != reference["unit_key"]
            ):
                parts.append("unit")
            if parts:
                differences.append({
                    "old_snapshot": snap.release,
                    "old_def": name,
                    "old_summary": summary,
                    "differs_in": parts,
                })
    for name, summary in new_summary.items():
        if summary != reference and (summary["type"], summary["enum"]) != (
            reference["type"],
            reference["enum"],
        ):
            differences.append({
                "new_def": name,
                "new_summary": summary,
                "differs_in": ["heirs disagree"],
            })
    last_old, last_found = old_found[-1]
    edge["evidence"] = {
        "old_snapshots": [s.release for s, _ in old_found],
        "old_last": {
            "snapshot": last_old.release,
            "summary": _summary_text(last_found),
        },
        "new_first": {
            "snapshot": first_new.release,
            "summary": _summary_text(new_summary),
        },
    }
    unrecorded = [
        s.release
        for s, found in old_found
        for summary in found.values()
        if not summary["unit"] or not reference["unit"]
    ]
    if unrecorded:
        edge["evidence"]["unit_not_recorded_in"] = sorted(set(unrecorded))
    if differences:
        edge["verdict"] = "NEEDS GUARD"
        edge["evidence"]["differences"] = differences
        edge["evidence"]["differs_at_the_event"] = any(
            item.get("old_snapshot") == last_old.release for item in differences
        )
        return edge
    handlers = sorted({
        f
        for spelling in {old, new, old_side, new_side}
        for f in mentions.get(spelling, ())
    })
    if handlers:
        edge["verdict"] = NOT_DETECTABLE
        edge["evidence"]["converter_functions"] = handlers
        return edge
    edge["verdict"] = "SAME"
    return edge


def _edge_key(item: dict) -> tuple:
    return (item["owner"], item["at"], item["kind"], item["old"], item["new"])


def accept(edges: list[dict], path: Path) -> list[dict]:
    """Mark the accepted ``NEEDS GUARD`` edges; return the stale entries.

    An entry of *path* (``quantity_accepted.json``) names an unguarded join
    the maintainer judged to be one quantity despite the schemas. Its edge
    keeps the computed evidence, takes the verdict ``SAME (accepted)`` and
    carries the entry. An entry is stale, and returned, when its row is gone,
    carries a guard, or no longer computes ``NEEDS GUARD``.
    """
    entries = json.loads(path.read_text(encoding="ascii"))["entries"]
    by_key = {_edge_key(edge): edge for edge in edges}
    stale = []
    for entry in entries:
        edge = by_key.get(_edge_key(entry))
        problem = None
        if edge is None:
            problem = "no such join in the ledger"
        elif edge["guard"]:
            problem = f"the row carries the guard {edge['guard']!r}"
        elif edge["verdict"] != "NEEDS GUARD":
            problem = f"the row computes {edge['verdict']}"
        if problem:
            stale.append({"entry": list(_edge_key(entry)), "problem": problem})
            continue
        edge["computed"] = edge["verdict"]
        edge["verdict"] = SAME_ACCEPTED
        edge["accepted"] = {
            k: entry[k] for k in ("line", "disposition", "reason", "evidence", "notes")
        }
    return stale


# -- build ----------------------------------------------------------------------


def build(source: Path, out: Path, commits: list[str]) -> None:
    """Write the field table and the edge verdicts to *out*."""
    units = _units_module()
    lineage = read_lineage(VERSIONS)
    snapshots = [
        *release_snapshots(lineage, units),
        source_snapshot(source, lineage, units),
    ]
    commit = dict(item.split("=", 1) for item in commits)
    rows = read_ledger(LEDGER)
    mentions = converter_mentions(CONVERTER)
    table = []
    for older, newer in pairwise(snapshots):
        changes = field_changes(older, newer)
        counts: dict[str, int] = {}
        for change in changes:
            counts[change[2]] = counts.get(change[2], 0) + 1
        table.append({
            "from": older.release,
            "to": newer.release,
            "counts": dict(sorted(counts.items())),
            "input_forms": "not available",
            "changes": changes,
        })
    edges = [
        verdict(rows, row, snapshots, mentions, lineage)
        for row in rows
        if row["kind"] in JOINS
    ]
    stale = accept(edges, ACCEPTED)
    tally: dict[str, int] = {}
    for edge in edges:
        tally[edge["verdict"]] = tally.get(edge["verdict"], 0) + 1
    document = {
        "about": (
            "Generated by scripts/data_model/diff_configuration_schemas.py "
            "build; read by test/unit/test_field_name_quantities.py. Do not "
            "edit by hand."
        ),
        "recipe": RECIPE,
        "snapshots": [
            {
                "release": s.release,
                "lineage_point": s.point,
                "commit": commit.get(s.release),
                "label": s.label,
                "supy": s.supy,
                "pydantic": s.pydantic,
                "pypi_cutoff": s.cutoff,
                "schema_from": ("export" if s.release == SOURCE else "frozen artefact"),
                "schema_sha256": s.sha256,
                "models": len(s.models),
                "fields": len(s.fields),
            }
            for s in snapshots
        ],
        "verdict_counts": dict(sorted(tally.items())),
        "same_with_a_unit_unrecorded": sum(
            1
            for edge in edges
            if edge["verdict"] == "SAME" and "unit_not_recorded_in" in edge["evidence"]
        ),
        "accepted": {
            "file": ACCEPTED.as_posix(),
            "sha256": hashlib.sha256(ACCEPTED.read_bytes()).hexdigest(),
            "stale": stale,
        },
        "field_table": table,
        "edges": edges,
    }
    text = json.dumps(document, indent=1, sort_keys=False, ensure_ascii=True)
    out.write_text(text + "\n", encoding="ascii")
    print("fields per snapshot:", {s.release: len(s.fields) for s in snapshots})
    print("verdicts:", document["verdict_counts"])
    if stale:
        print("stale accepted entries:", stale)


def main(argv: list[str] | None = None) -> int:
    """Run the ``export`` or ``build`` subcommand."""
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    sub = parser.add_subparsers(dest="command", required=True)
    one = sub.add_parser("export", help="export the installed supy's schema")
    one.add_argument("out")
    three = sub.add_parser("lineage", help="record each release's model lineage")
    three.add_argument(
        "--export", action="append", required=True, metavar="RELEASE=PATH"
    )
    three.add_argument("--out", type=Path, default=MODEL_LINEAGE)
    two = sub.add_parser("build", help="build the field table and verdicts")
    two.add_argument("--source", type=Path, required=True, metavar="EXPORT")
    two.add_argument("--commit", action="append", default=[], metavar="RELEASE=SHA")
    two.add_argument("--out", type=Path, required=True)
    args = parser.parse_args(argv)
    if args.command == "export":
        export(args.out)
    elif args.command == "lineage":
        write_lineage(args.export, args.out)
    else:
        build(args.source, args.out, args.commit)
    return 0


if __name__ == "__main__":
    sys.exit(main())
