"""Frozen configuration schemas, one per release (gh#2733).

Each formal release has a frozen copy of its configuration schema under
``artefacts/<lineage>/<release>/``, exported from that release's own wheel
by ``scripts/data_model/freeze_configuration_schema.py``. Leaves are keyed
by the lineage label in ``version.SCHEMA_VERSIONS`` (one label, one shape):
2025.10.15 is ``2025.10``, 2025.11.20 ``2025.12``, 2026.1.28 ``2026.1``,
2026.4.3 ``2026.4`` and 2026.6.5 ``2026.5``. The tree's own schema is not
stored: for the current label it is exported on the fly (release
``LIVE``) until a release freezes it.

A release also wrote labels of its own into its YAML: its own
``CURRENT_SCHEMA_VERSION`` (``written_label`` in the manifest) and, on some
save paths, the default of its ``schema_version`` field (both kept as
``written_labels``). Those are ambiguous: ``0.1`` was written by every
release from 2025.10.15 to 2026.4.3, ``2025.12`` by 2026.1.28 and 2026.4.3.
``candidates(label)`` returns every release a file carrying ``label`` may
have been written for.

Each leaf holds:

* ``schema.json`` -- ``SUEWSConfig.model_json_schema()`` with unknown keys
  closed (``additionalProperties: false`` on every object schema that lists
  properties, the root included; map schemas keep their value schema),
  written as canonical compact JSON (``canonical_bytes``);
* ``manifest.json`` -- provenance (wheel, its sha256, the interpreter and
  pydantic versions it was exported with) and the digest of ``schema.json``.

``artefacts/index.json`` holds ``lineages`` (``lineage -> {release:
digest}``, the digest being the sha256 of the leaf's ``manifest.json``) and
``written`` (``written label -> [lineage, ...]``).

What this checks, and what it does not: the schemas are the exports alone.
A release's loader accepted more than its export describes: key aliases,
physics-name tokens, list forms of some fields, legacy blocks, and the
underscore-prefixed bookkeeping keys (``_yaml_path``,
``_auto_generate_annotated``) that releases up to 2026.4.3 write on save.
Without those input forms, ``fits()`` and ``validate()`` may refuse an old
file that its own release loaded. gh#2734 adds the forms.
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


def close_schema(schema_doc: dict[str, Any]) -> tuple[dict[str, Any], list[str]]:
    """Return a copy of ``schema_doc`` with unknown keys closed, and what was opened.

    Every object schema that lists ``properties`` gets
    ``additionalProperties: false`` unless it already constrains extra keys
    with a schema. ``opened`` lists the defs (``#`` for the root) the export
    left explicitly open with ``additionalProperties: true``.
    """
    closed = copy.deepcopy(schema_doc)
    opened: set[str] = set()

    def close(node: Any, where: str) -> None:
        if isinstance(node, dict):
            if node.get("type") == "object" and "properties" in node:
                current = node.get("additionalProperties")
                if current is True:
                    opened.add(where)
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


def live_schema() -> dict[str, Any]:
    """Return the tree's own schema, exported now and closed like the artefacts."""
    global _LIVE_SCHEMA
    if _LIVE_SCHEMA is None:
        config_cls = importlib.import_module("supy.data_model.core").SUEWSConfig
        _LIVE_SCHEMA = close_schema(config_cls.model_json_schema())[0]
    return _LIVE_SCHEMA


def schema(lineage: str, release: str | None = None) -> dict[str, Any]:
    """Return the closed schema of one release (or ``LIVE`` for the tree).

    ``release`` may be omitted when the lineage holds a single release.
    """
    if release == LIVE:
        if lineage != _current_label():
            raise FrozenSchemaError(
                f"only the current label {_current_label()!r} has a live schema"
            )
        return live_schema()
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
    become strings.
    """
    if isinstance(document, dict):
        return {
            _json_key(key): as_json_document(value) for key, value in document.items()
        }
    if isinstance(document, (list, tuple)):
        return [as_json_document(item) for item in document]
    if document is None or isinstance(document, (str, bool, int, float)):
        return document
    return str(document)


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
        Draft202012Validator(schema_doc).iter_errors(as_json_document(document)),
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
    ``[lineage/release]``. An empty list means it fits. Without the input
    forms gh#2734 adds, this may refuse an old file its own release loaded.
    """
    if release is not None:
        return _check(schema(label, release), document, limit)[1]
    best: tuple[int, list[str]] | None = None
    for lineage, name in candidates(label):
        count, messages = _check(schema(lineage, name), document, limit)
        if count == 0:
            return []
        if best is None or count < best[0]:
            best = (count, [f"[{lineage}/{name}] {message}" for message in messages])
    return best[1] if best else []


def fits(document: Any, label: str) -> list[tuple[str, str]]:
    """Return the ``(lineage, release)`` candidates of ``label`` the document fits.

    Without the input forms gh#2734 adds, this may leave out a release whose
    own loader accepted the document.
    """
    return [
        (lineage, name)
        for lineage, name in candidates(label)
        if _check(schema(lineage, name), document, 1)[0] == 0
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
