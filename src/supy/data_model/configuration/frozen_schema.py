"""Frozen configuration schemas, one per release (gh#2733).

Each formal release has a frozen copy of its configuration schema under
``artefacts/<lineage>/<release>/``, exported from that release's own wheel
by ``scripts/data_model/freeze_configuration_schema.py``. Leaves are keyed
by the lineage label in ``version.SCHEMA_VERSIONS`` (one label, one shape):
2025.10.15 is ``2025.10``, 2025.11.20 ``2025.12``, 2026.1.28 ``2026.1``,
2026.4.3 ``2026.4`` and 2026.6.5 ``2026.5``. The tree's own schema is not
stored: for the current label it is exported on the fly (release
``LIVE``) until a release freezes it.

A release also assigned labels of its own when it wrote ``schema_version``
into a YAML file: its own ``CURRENT_SCHEMA_VERSION`` (``written_label`` in
the manifest) and, on some save paths, the default of its
``schema_version`` field (both kept as ``written_labels``). Those are
ambiguous: ``0.1`` was assigned by every release from 2025.10.15 to
2026.4.3, ``2025.12`` by 2026.1.28 and 2026.4.3. ``candidates(label)``
returns every release that assigns ``label``. A release also kept a label
already in the file it loaded and wrote it back on save, so a file can
carry a label its release never assigned (a 2026.4.3 save of a file
labelled ``2026.5`` says ``2026.5``); such pass-through labels are not
indexed.

Each leaf holds:

* ``schema.json`` -- ``SUEWSConfig.model_json_schema()`` with unknown keys
  closed (``additionalProperties: false`` on every object schema that lists
  properties, the root included; map schemas keep their value schema),
  written as canonical compact JSON (``canonical_bytes``);
* ``manifest.json`` -- provenance (wheel, its sha256, the interpreter and
  pydantic versions it was exported with), the digest of ``schema.json``,
  and the underscore-prefixed top-level keys the release wrote when it
  saved its own sample (``underscore_keys_written``, per save path).

``artefacts/index.json`` holds ``lineages`` (``lineage -> {release:
digest}``, the digest being the sha256 of the leaf's ``manifest.json``) and
``written`` (``written label -> [lineage, ...]``).

What this checks, and what it does not: the schemas are the exports alone.
A release's loader accepted more than its export describes: key aliases,
physics-name tokens, list forms of some fields, legacy blocks, and the
underscore-prefixed bookkeeping keys (``_yaml_path``,
``_auto_generate_annotated``) that releases up to 2026.4.3 write on save
(listed per release in ``underscore_keys_written``). The root stays closed
to them. Without those input forms, ``fits()`` and ``validate()`` may
refuse an old file that its own release loaded, including every file those
releases saved themselves. gh#2734 adds the forms.
"""

from __future__ import annotations

import copy
import hashlib
import importlib
import importlib.resources
import json
from pathlib import Path
import sys
from typing import Any

INDEX_FILENAME = "index.json"
SCHEMA_FILENAME = "schema.json"
MANIFEST_FILENAME = "manifest.json"
LIVE = "live"
ROOT = "#"


class FrozenSchemaError(ValueError):
    """Raised when a frozen artefact is missing, unknown or does not verify."""


# ---------------------------------------------------------------------------
# Canonical form (shared with the generator, which loads this file by path)
# ---------------------------------------------------------------------------


def canonical_bytes(obj: Any) -> bytes:
    """Return compact canonical JSON: sorted keys, no spaces, ASCII, newline."""
    text = json.dumps(obj, sort_keys=True, separators=(",", ":"), ensure_ascii=True)
    return (text + "\n").encode("ascii")


def digest_bytes(data: bytes) -> str:
    """Return the ``sha256:<hex>`` digest used by the index and manifests."""
    return "sha256:" + hashlib.sha256(data).hexdigest()


# Keywords whose value is a schema, a list of schemas, or a map of name ->
# schema (JSON Schema 2020-12 plus the draft-07 spellings pydantic may emit).
_SCHEMA_KEYWORDS = (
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
_SCHEMA_LIST_KEYWORDS = ("allOf", "anyOf", "oneOf", "prefixItems")
_SCHEMA_MAP_KEYWORDS = (
    "$defs",
    "definitions",
    "dependentSchemas",
    "patternProperties",
    "properties",
)


def close_schema(schema_doc: dict[str, Any]) -> tuple[dict[str, Any], list[str]]:
    """Return a copy of ``schema_doc`` with unknown keys closed, and what was opened.

    Every object schema that names ``properties`` gets
    ``additionalProperties: false``, whatever it had before; a map schema
    (no ``properties``) keeps its value schema. Only schema-bearing keywords
    are walked, so literal data (``default``, ``examples``, ``const``,
    ``enum``) is never rewritten. ``opened`` lists the defs (``#`` for the
    root) whose objects the export left open to extra keys, either with
    ``additionalProperties: true`` or with a value schema.
    """
    closed = copy.deepcopy(schema_doc)
    opened: set[str] = set()

    def close(node: Any, where: str) -> None:
        if not isinstance(node, dict):
            return
        if node.get("type") == "object" and "properties" in node:
            if node.get("additionalProperties", False) is not False:
                opened.add(where)
            node["additionalProperties"] = False
        for key in _SCHEMA_KEYWORDS:
            if key in node:
                close(node[key], where)
        for key in _SCHEMA_LIST_KEYWORDS:
            for item in node.get(key) or ():
                close(item, where)
        for key in _SCHEMA_MAP_KEYWORDS:
            for name, sub in (node.get(key) or {}).items():
                close(sub, name if key in ("$defs", "definitions") else where)

    close(closed, ROOT)
    return closed, sorted(opened)


# ---------------------------------------------------------------------------
# Artefacts
# ---------------------------------------------------------------------------


def _artefacts_root():
    """Return the packaged ``artefacts`` directory (resource or path)."""
    package = __package__ or "supy.data_model.configuration"
    pkg = sys.modules.get(package)
    if pkg is not None and getattr(pkg, "__spec__", None) is None:
        paths = list(getattr(pkg, "__path__", ()))
        if paths:
            return Path(paths[0]) / "artefacts"
    return importlib.resources.files(package).joinpath("artefacts")


def load_index() -> dict[str, Any]:
    """Return the artefact index (``lineages`` and ``written``)."""
    resource = _artefacts_root().joinpath(INDEX_FILENAME)
    if not resource.is_file():
        raise FrozenSchemaError("the frozen configuration-schema index is missing")
    return json.loads(resource.read_text(encoding="utf-8"))


def labels() -> list[str]:
    """Return every lineage label with a frozen artefact, oldest first."""
    return sorted(load_index()["lineages"], key=_version_key)


def releases(lineage: str) -> list[str]:
    """Return the frozen releases under ``lineage``, oldest first."""
    lineages = load_index()["lineages"]
    if lineage not in lineages:
        raise FrozenSchemaError(
            f"no frozen configuration schema for lineage label {lineage!r}; "
            f"known labels: {', '.join(labels())}"
        )
    return sorted(lineages[lineage], key=_version_key)


def _current_label() -> str:
    from .version import CURRENT_SCHEMA_VERSION

    return CURRENT_SCHEMA_VERSION


def candidates(label: str) -> list[tuple[str, str]]:
    """Return every ``(lineage, release)`` a file labelled ``label`` may fit.

    That is the releases of each lineage that wrote ``label``, plus the
    releases of ``label`` itself when it is a lineage label (a file the
    upgrader stamped), plus ``(label, LIVE)`` when ``label`` is the tree's
    current label and no release of it is frozen. Raises when ``label``
    matches nothing.
    """
    index = load_index()
    lineages = list(index["written"].get(label, []))
    if label in index["lineages"] and label not in lineages:
        lineages.append(label)
    lineages.sort(key=_version_key)
    found = [
        (lineage, release) for lineage in lineages for release in releases(lineage)
    ]
    if label == _current_label() and label not in index["lineages"]:
        found.append((label, LIVE))
    if not found:
        raise FrozenSchemaError(
            f"no frozen configuration schema for schema_version {label!r}; "
            f"known lineage labels: {', '.join(labels())}; written labels: "
            f"{', '.join(sorted(index['written'], key=_version_key))}"
        )
    return found


def _version_key(text: str) -> tuple:
    parts: list[tuple[int, Any]] = []
    for piece in text.replace("dev", ".dev.").split("."):
        if piece.isdigit():
            parts.append((1, int(piece)))
        elif piece:
            parts.append((0, piece))
    return tuple(parts)


def _read(lineage: str, release: str, filename: str) -> bytes:
    resource = _artefacts_root().joinpath(lineage, release, filename)
    if not resource.is_file():
        raise FrozenSchemaError(
            f"frozen artefact file missing: {lineage}/{release}/{filename}"
        )
    return resource.read_bytes()


def load_leaf(lineage: str, release: str) -> dict[str, Any]:
    """Return one leaf's ``schema`` and ``manifest``, verifying the digest chain.

    The index pins the manifest's digest and the manifest pins the schema's.
    """
    known = releases(lineage)
    if release not in known:
        raise FrozenSchemaError(
            f"lineage {lineage!r} has no artefact for release {release!r}; "
            f"releases: {', '.join(known)}"
        )
    manifest_bytes = _read(lineage, release, MANIFEST_FILENAME)
    if digest_bytes(manifest_bytes) != load_index()["lineages"][lineage][release]:
        raise FrozenSchemaError(
            f"{lineage}/{release}: manifest digest does not match the index"
        )
    manifest = json.loads(manifest_bytes.decode("utf-8"))
    data = _read(lineage, release, SCHEMA_FILENAME)
    if digest_bytes(data) != manifest["files"][SCHEMA_FILENAME]:
        raise FrozenSchemaError(
            f"{lineage}/{release}/{SCHEMA_FILENAME}: digest does not match the manifest"
        )
    return {"schema": json.loads(data.decode("utf-8")), "manifest": manifest}


_LIVE_SCHEMA: dict[str, Any] | None = None


def _live_schema() -> dict[str, Any]:
    """The cached live schema; never handed to callers (see ``live_schema``)."""
    global _LIVE_SCHEMA
    if _LIVE_SCHEMA is None:
        config_cls = importlib.import_module("supy.data_model.core").SUEWSConfig
        _LIVE_SCHEMA = close_schema(config_cls.model_json_schema())[0]
    return _LIVE_SCHEMA


def live_schema() -> dict[str, Any]:
    """Return the tree's own schema, exported now and closed like the artefacts.

    The export is cached for the process; each call returns a fresh copy,
    so a caller that changes it cannot change what later validation uses.
    """
    return copy.deepcopy(_live_schema())


def schema(lineage: str, release: str | None = None) -> dict[str, Any]:
    """Return the closed schema of one release (or ``LIVE`` for the tree).

    ``release`` may be omitted when the lineage holds a single release. The
    result is the caller's own copy.
    """
    return copy.deepcopy(_schema(lineage, release))


def _schema(lineage: str, release: str | None) -> dict[str, Any]:
    if release == LIVE:
        if lineage != _current_label():
            raise FrozenSchemaError(
                f"only the current label {_current_label()!r} has a live schema"
            )
        return _live_schema()
    if release is None:
        known = releases(lineage)
        if len(known) != 1:
            raise FrozenSchemaError(
                f"lineage {lineage!r} holds {', '.join(known)}; name the release"
            )
        release = known[0]
    return load_leaf(lineage, release)["schema"]


# ---------------------------------------------------------------------------
# Validation
# ---------------------------------------------------------------------------


def as_json_document(document: Any) -> Any:
    """Return the JSON form of a loaded YAML document.

    JSON Schema describes JSON, where every mapping key is a string, so
    non-string keys (YAML integers, booleans, null) are written as JSON
    would write them, and values JSON has no type for (dates, for example)
    become strings. Raises ``FrozenSchemaError`` naming the path when two
    keys of one mapping become the same string (``1`` and ``"1"``), since
    one would silently hide the other.
    """
    return _as_json(document, ())


def _as_json(node: Any, path: tuple) -> Any:
    if isinstance(node, dict):
        out: dict[str, Any] = {}
        for key, value in node.items():
            name = _json_key(key)
            if name in out:
                where = ".".join(map(str, path)) or "<root>"
                raise FrozenSchemaError(
                    f"{where}: key {name!r} appears more than once once keys are "
                    "read as strings (for example 1 and '1')"
                )
            out[name] = _as_json(value, (*path, name))
        return out
    if isinstance(node, (list, tuple)):
        return [_as_json(item, (*path, i)) for i, item in enumerate(node)]
    if node is None or isinstance(node, (str, bool, int, float)):
        return node
    return str(node)


def _json_key(key: Any) -> str:
    if isinstance(key, str):
        return key
    if isinstance(key, (bool, int, float)) or key is None:
        return json.dumps(key)
    return str(key)


def _check(
    schema_doc: dict[str, Any], document: Any, limit: int
) -> tuple[int, list[str]]:
    """Return (number of errors, the first ``limit`` messages, ordered by path)."""
    from jsonschema import Draft202012Validator

    errors = sorted(
        Draft202012Validator(schema_doc).iter_errors(document),
        key=lambda e: list(map(str, e.absolute_path)),
    )
    messages = []
    for error in errors[:limit]:
        where = ".".join(str(part) for part in error.absolute_path) or "<root>"
        messages.append(f"{where}: {error.message[:300]}")
    return len(errors), messages


def validate(
    document: Any,
    label: str,
    release: str | None = None,
    *,
    limit: int = 50,
) -> list[str]:
    """Validate a loaded YAML document against frozen schemas.

    With ``release`` given, ``label`` is a lineage label and the document is
    checked against that one release (``LIVE`` for the tree). Without it,
    ``label`` is the document's ``schema_version`` and the document fits
    when it fits any of ``candidates(label)``; the errors returned are then
    those of the candidate with the fewest errors in all, each prefixed
    ``[lineage/release]``. An empty list means it fits; ``limit`` (at least
    1) caps the messages returned, never whether there are any. A document
    whose keys collide once read as strings gets that one error. Without
    the input forms gh#2734 adds, this may refuse an old file its own
    release loaded.
    """
    if limit < 1:
        raise ValueError(f"limit must be at least 1, not {limit!r}")
    try:
        data = as_json_document(document)
    except FrozenSchemaError as exc:
        return [str(exc)]
    if release is not None:
        return _check(_schema(label, release), data, limit)[1]
    best: tuple[int, list[str]] | None = None
    for lineage, name in candidates(label):
        count, messages = _check(_schema(lineage, name), data, limit)
        if count == 0:
            return []
        if best is None or count < best[0]:
            best = (count, [f"[{lineage}/{name}] {message}" for message in messages])
    return best[1] if best else []


def fits(document: Any, label: str) -> list[tuple[str, str]]:
    """Return the ``(lineage, release)`` candidates of ``label`` the document fits.

    Raises ``FrozenSchemaError`` naming the path when the document's keys
    collide once read as strings. Without the input forms gh#2734 adds, this
    may leave out a release whose own loader accepted the document, such as
    any file a release up to 2026.4.3 saved itself (its underscore keys).
    """
    data = as_json_document(document)
    return [
        (lineage, name)
        for lineage, name in candidates(label)
        if _check(_schema(lineage, name), data, 1)[0] == 0
    ]


__all__ = [
    "LIVE",
    "FrozenSchemaError",
    "as_json_document",
    "candidates",
    "canonical_bytes",
    "close_schema",
    "digest_bytes",
    "fits",
    "labels",
    "live_schema",
    "load_index",
    "load_leaf",
    "releases",
    "schema",
    "validate",
]
