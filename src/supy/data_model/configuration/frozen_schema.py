"""Frozen configuration schemas, one per release (gh#2733).

Each release and the current schema label has a frozen artefact under
``artefacts/<lineage>/<release>/``, generated from that release's own
package by ``scripts/data_model/freeze_configuration_schema.py``. Leaves
are keyed by the lineage label in ``version.SCHEMA_VERSIONS`` (one label,
one shape): 2025.10.15 is ``2025.10``, 2025.11.20 ``2025.12``, 2026.1.28
``2026.1``, 2026.4.3 ``2026.4`` and 2026.6.5 ``2026.5``. The current label's
leaf is ``source/``, exported from the tree and replaced at each schema bump
until a release freezes it.

A release also wrote a label of its own into its YAML (its own
``CURRENT_SCHEMA_VERSION``, kept as ``written_label`` in the manifest), and
those are ambiguous: ``0.1`` was written by 2025.10.15 and 2025.11.20,
``2025.12`` by 2026.1.28 and 2026.4.3. ``candidates(label)`` returns every
leaf a file carrying ``label`` may have been written for.

Each leaf holds three files:

* ``schema.json`` -- ``SUEWSConfig.model_json_schema()`` with unknown keys
  closed (``additionalProperties: false`` on every object schema that lists
  properties; map schemas keep their value schema);
* ``before_forms.json`` -- the input-widening functions of that release
  with their disposition, and the value and key forms they accept beyond
  the export;
* ``manifest.json`` -- provenance and the digests of the other two files.

``artefacts/index.json`` holds ``lineages`` (``lineage -> {release:
digest}``, the digest being the sha256 of the leaf's ``manifest.json``) and
``written`` (``written label -> [lineage, ...]``).

The merged schema of a leaf is the export with every mergeable form added
as an alternative at its target, so a document fits a release when it
validates against that release's merged schema.
"""

from __future__ import annotations

import copy
import hashlib
import importlib.resources
import json
import sys
from typing import Any

INDEX_FILENAME = "index.json"
SCHEMA_FILENAME = "schema.json"
FORMS_FILENAME = "before_forms.json"
MANIFEST_FILENAME = "manifest.json"
SOURCE_RELEASE = "source"
ROOT_DEF = "#"


class FrozenSchemaError(ValueError):
    """Raised when a frozen artefact is missing, unknown or does not verify."""


def _artefacts_root():
    """Return the packaged ``artefacts`` directory (resource or path)."""
    package = __package__ or "supy.data_model.configuration"
    pkg = sys.modules.get(package)
    if pkg is not None and getattr(pkg, "__spec__", None) is None:
        paths = list(getattr(pkg, "__path__", ()))
        if paths:
            from pathlib import Path

            return Path(paths[0]) / "artefacts"
    return importlib.resources.files(package).joinpath("artefacts")


def digest_bytes(data: bytes) -> str:
    """Return the ``sha256:<hex>`` digest used by the index and manifests."""
    return "sha256:" + hashlib.sha256(data).hexdigest()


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
    """Return the leaves under ``lineage``, oldest first, ``source`` last."""
    lineages = load_index()["lineages"]
    if lineage not in lineages:
        raise FrozenSchemaError(
            f"no frozen configuration schema for lineage label {lineage!r}; "
            f"known labels: {', '.join(labels())}"
        )
    return sorted(lineages[lineage], key=_release_key)


def candidates(label: str) -> list[tuple[str, str]]:
    """Return every ``(lineage, release)`` leaf a file labelled ``label`` may fit.

    That is the leaves of each lineage whose release wrote ``label``, plus
    the leaves of ``label`` itself when it is a lineage label (a file the
    upgrader stamped). Raises when ``label`` matches nothing.
    """
    index = load_index()
    lineages = list(index["written"].get(label, []))
    if label in index["lineages"] and label not in lineages:
        lineages.append(label)
    if not lineages:
        raise FrozenSchemaError(
            f"no frozen configuration schema for schema_version {label!r}; "
            f"known lineage labels: {', '.join(labels())}; written labels: "
            f"{', '.join(sorted(index['written'], key=_version_key))}"
        )
    lineages.sort(key=_version_key)
    return [(lineage, release) for lineage in lineages for release in releases(lineage)]


def _version_key(text: str) -> tuple:
    parts: list[tuple[int, Any]] = []
    for piece in text.replace("dev", ".dev.").split("."):
        if piece.isdigit():
            parts.append((1, int(piece)))
        elif piece:
            parts.append((0, piece))
    return tuple(parts)


def _release_key(release: str) -> tuple:
    if release == SOURCE_RELEASE:
        return (1, ())
    return (0, _version_key(release))


def _read(label: str, release: str, filename: str) -> bytes:
    resource = _artefacts_root().joinpath(label, release, filename)
    if not resource.is_file():
        raise FrozenSchemaError(
            f"frozen artefact file missing: {label}/{release}/{filename}"
        )
    return resource.read_bytes()


def load_leaf(label: str, release: str) -> dict[str, Any]:
    """Load the leaf ``label/release`` (``label`` a lineage label) and verify it.

    Returns a mapping with ``schema``, ``forms`` (the ``before_forms.json``
    content) and ``manifest``.
    """
    known = releases(label)
    if release not in known:
        raise FrozenSchemaError(
            f"lineage {label!r} has no artefact for release {release!r}; "
            f"leaves: {', '.join(known)}"
        )
    manifest_bytes = _read(label, release, MANIFEST_FILENAME)
    expected = load_index()["lineages"][label][release]
    if digest_bytes(manifest_bytes) != expected:
        raise FrozenSchemaError(
            f"{label}/{release}: manifest digest does not match the index"
        )
    manifest = json.loads(manifest_bytes.decode("utf-8"))
    loaded: dict[str, Any] = {"manifest": manifest}
    for key, filename in (("schema", SCHEMA_FILENAME), ("forms", FORMS_FILENAME)):
        data = _read(label, release, filename)
        if digest_bytes(data) != manifest["files"][filename]:
            raise FrozenSchemaError(
                f"{label}/{release}/{filename}: digest does not match the manifest"
            )
        loaded[key] = json.loads(data.decode("utf-8"))
    return loaded


def merge_forms(schema: dict[str, Any], forms: list[dict[str, Any]]) -> dict[str, Any]:
    """Return ``schema`` with every mergeable form added at its target.

    * a value form with a property widens that property to
      ``anyOf: [export, form]``;
    * a key form adds its key to the target object's ``properties`` (or a
      ``patternProperties`` entry when the target gives a pattern); a key
      that the release moves to another property (``moves_to``) takes that
      property's schema after the value forms have widened it, so an alias
      key accepts every value form its destination accepts;
    * a value form on a whole def widens the def the same way, after all
      property-level forms, so the def's own properties stay reachable.

    Forms with ``merge: false`` (label-gated migrations) or no schema (a
    described, context-gated relaxation) are recorded but not merged.
    """
    merged = copy.deepcopy(schema)
    defs = merged.setdefault("$defs", {})

    def node_for(def_name: str) -> dict[str, Any]:
        if def_name == ROOT_DEF:
            return merged
        if def_name not in defs:
            raise FrozenSchemaError(f"form targets unknown def {def_name!r}")
        return defs[def_name]

    def add_property(def_name: str, name: str, alternative: dict[str, Any]) -> None:
        properties = node_for(def_name).setdefault("properties", {})
        if name in properties:
            properties[name] = {"anyOf": [properties[name], alternative]}
        else:
            properties[name] = alternative

    mergeable = [f for f in forms if f.get("merge") and f.get("schema") is not None]
    whole_def = [
        f
        for f in mergeable
        if f["kind"] == "value" and f["target"].get("property") is None
    ]
    for form in mergeable:
        if form["kind"] == "value" and form["target"].get("property") is not None:
            target = form["target"]
            add_property(
                target["def"], target["property"], copy.deepcopy(form["schema"])
            )
    for form in mergeable:
        if form["kind"] != "key":
            continue
        target = form["target"]
        alternative = copy.deepcopy(form["schema"])
        destination = form.get("moves_to")
        if destination is not None:
            widened = (
                node_for(destination["def"])
                .get("properties", {})
                .get(destination["property"])
            )
            if widened is not None:
                alternative = copy.deepcopy(widened)
        if "pattern" in target:
            node_for(target["def"]).setdefault("patternProperties", {})[
                target["pattern"]
            ] = alternative
        else:
            add_property(target["def"], target["property"], alternative)
    for form in whole_def:
        name = form["target"]["def"]
        if name == ROOT_DEF:
            raise FrozenSchemaError("a value form cannot widen the root schema")
        defs[name] = {"anyOf": [defs[name], copy.deepcopy(form["schema"])]}
    return merged


def merged_schema(label: str, release: str | None = None) -> dict[str, Any]:
    """Return the merged schema (export plus forms) of one leaf.

    ``label`` is a lineage label; ``release`` may be omitted when it holds
    a single leaf.
    """
    if release is None:
        known = releases(label)
        if len(known) != 1:
            raise FrozenSchemaError(
                f"lineage {label!r} holds {', '.join(known)}; name the release"
            )
        release = known[0]
    leaf = load_leaf(label, release)
    return merge_forms(leaf["schema"], leaf["forms"]["forms"])


def _errors(schema: dict[str, Any], document: Any, limit: int) -> list[str]:
    from jsonschema import Draft202012Validator

    validator = Draft202012Validator(schema)
    messages = []
    for error in sorted(
        validator.iter_errors(document), key=lambda e: list(map(str, e.absolute_path))
    ):
        where = ".".join(str(part) for part in error.absolute_path) or "<root>"
        messages.append(f"{where}: {error.message[:300]}")
        if len(messages) >= limit:
            break
    return messages


def validate(
    document: Any,
    label: str,
    release: str | None = None,
    *,
    limit: int = 50,
) -> list[str]:
    """Validate a loaded YAML document against frozen artefacts.

    With ``release`` given, ``label`` is a lineage label and the document is
    checked against that one leaf. Without it, ``label`` is the document's
    ``schema_version`` and the document fits when it fits any of
    ``candidates(label)``; the errors returned are then those of the
    candidate with the fewest, each prefixed ``[lineage/release]``. An empty
    list means it fits.
    """
    if release is not None:
        return _errors(merged_schema(label, release), document, limit)
    best: list[str] | None = None
    for lineage, name in candidates(label):
        errors = _errors(merged_schema(lineage, name), document, limit)
        if not errors:
            return []
        errors = [f"[{lineage}/{name}] {message}" for message in errors]
        if best is None or len(errors) < len(best):
            best = errors
    return best or []


def fits(document: Any, label: str) -> list[tuple[str, str]]:
    """Return the ``(lineage, release)`` candidates of ``label`` the document fits."""
    return [
        (lineage, name)
        for lineage, name in candidates(label)
        if not _errors(merged_schema(lineage, name), document, 1)
    ]


__all__ = [
    "FrozenSchemaError",
    "candidates",
    "digest_bytes",
    "fits",
    "labels",
    "load_index",
    "load_leaf",
    "merge_forms",
    "merged_schema",
    "releases",
    "validate",
]
