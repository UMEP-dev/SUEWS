"""Frozen configuration schemas, one per release (gh#2733).

Each formal release has a frozen copy of its configuration schema under
``artefacts/<lineage>/<release>/``, exported from that release's own wheel
by ``scripts/data_model/freeze_configuration_schema.py``. Leaves are keyed
by the release's lineage label, its ``schema_version`` in the model-version
registry (``supy/_model_registry/registry.yaml``), which is a key of
``version.SCHEMA_VERSIONS``. A lineage may hold several releases,
such as a hotfix that keeps its release's schema. Only formal releases are
frozen; the tree's own schema is not stored.

Each leaf holds:

* ``schema.json`` -- the release's ``SUEWSConfig.model_json_schema()`` with
  unknown keys closed (``additionalProperties: false`` on every object
  schema that names properties, the root included), as canonical compact
  JSON;
* ``manifest.json`` -- the digest of ``schema.json`` and provenance: the
  wheel and its sha256, the interpreter and pydantic versions of the
  export, the release's ``CURRENT_SCHEMA_VERSION`` constant, and
  ``bases``, the base models of every configuration model of the release
  that has a pydantic base other than ``BaseModel`` (``{model name: [base
  model names]}``, from the release's own package); a model absent from
  the map has none.

``artefacts/index.json`` maps each lineage to ``{release: digest}``, the
digest being the sha256 of the leaf's ``manifest.json``, and lists in
``pending`` the newest release when it is tagged but not frozen yet; a
pending release has no schema here until the follow-up PR freezes it.

``schema(label)`` returns one release's schema, verifying the digest chain
(index, then manifest, then schema). A lineage label that holds several
releases returns their schema when every one of them has the same
``schema.json`` digest, and is refused, naming the releases, when they
differ. It does not say which release a YAML
file belongs to, and the schemas are the exports alone, without the input
forms each release's loader also accepted; gh#2734 adds both. A file's own
``schema_version`` is not a safe key either: releases 2026.1.28 and
2026.4.3 themselves carried ``CURRENT_SCHEMA_VERSION`` ``"2025.12"``, but
``schema("2025.12")`` is the 2025.11.20 shape.

Nothing user-facing reads these files yet: ``suews schema --version``,
``suews schema export`` and ``suews schema validate``, and the MCP
``suews://schema/{version}`` resource, still build the schema from the
current models, whatever version they are asked for.
"""

from __future__ import annotations

import hashlib
import json
from typing import Any

INDEX_FILENAME = "index.json"
SCHEMA_FILENAME = "schema.json"
MANIFEST_FILENAME = "manifest.json"


class FrozenSchemaError(LookupError):
    """Raised for an unknown label, or an artefact that is missing or does not verify."""


def _artefacts_root():
    """Return the packaged ``artefacts`` directory (resource or path)."""
    # Imported here, not at module level, so that importing this module does
    # not load the forcing and output registries that the contracts module
    # imports; the first schema lookup does load them.
    from ..contracts import _package_resource_root

    package = __package__ or "supy.data_model.configuration"
    return _package_resource_root(package).joinpath("artefacts")


def _read(*parts: str) -> bytes:
    resource = _artefacts_root().joinpath(*parts)
    if not resource.is_file():
        raise FrozenSchemaError(f"frozen artefact missing: {'/'.join(parts)}")
    return resource.read_bytes()


def _digest(data: bytes) -> str:
    return "sha256:" + hashlib.sha256(data).hexdigest()


def _release_key(tag: str) -> tuple[tuple[int, ...], str]:
    """Order release tags by their numbers (``2026.9.30`` before ``2026.10.2``).

    A tag that is not all numbers sorts first, by its text, rather than
    raising.
    """
    parts = tag.split(".")
    numbers = tuple(int(p) for p in parts) if all(p.isdigit() for p in parts) else ()
    return numbers, tag


def _read_index() -> tuple[dict[str, dict[str, str]], list[str]]:
    """Return the index's ``lineages`` map and ``pending`` tags.

    An index whose ``lineages`` is not a ``{lineage: {release: digest}}`` map,
    or whose ``pending`` is not a list of strings, is refused.
    """
    try:
        index = json.loads(_read(INDEX_FILENAME).decode("utf-8"))
    except (UnicodeDecodeError, json.JSONDecodeError) as exc:
        raise FrozenSchemaError(
            f"{INDEX_FILENAME} is not readable JSON: {exc}"
        ) from exc
    lineages = index.get("lineages") if isinstance(index, dict) else None
    pending = index.get("pending", []) if isinstance(index, dict) else None
    if not isinstance(lineages, dict) or not all(
        isinstance(releases, dict)
        and all(
            isinstance(release, str) and isinstance(digest, str)
            for release, digest in releases.items()
        )
        for releases in lineages.values()
    ):
        raise FrozenSchemaError(
            f"{INDEX_FILENAME} does not map each lineage to {{release: digest}}"
        )
    if not isinstance(pending, list) or not all(isinstance(t, str) for t in pending):
        raise FrozenSchemaError(f"{INDEX_FILENAME}: pending is not a list of tags")
    return lineages, pending


def _manifest(
    lineages: dict[str, dict[str, str]], lineage: str, release: str
) -> dict[str, Any]:
    """Return a leaf's manifest, verified against the index.

    A manifest that is not a JSON object with a ``schema.json`` digest under
    ``files`` is refused.
    """
    manifest_bytes = _read(lineage, release, MANIFEST_FILENAME)
    if _digest(manifest_bytes) != lineages[lineage][release]:
        raise FrozenSchemaError(
            f"{lineage}/{release}: manifest digest does not match the index"
        )
    try:
        manifest = json.loads(manifest_bytes.decode("utf-8"))
    except (UnicodeDecodeError, json.JSONDecodeError) as exc:
        raise FrozenSchemaError(
            f"{lineage}/{release}/{MANIFEST_FILENAME} is not readable JSON: {exc}"
        ) from exc
    files = manifest.get("files") if isinstance(manifest, dict) else None
    if not isinstance(files, dict) or not isinstance(files.get(SCHEMA_FILENAME), str):
        raise FrozenSchemaError(
            f"{lineage}/{release}/{MANIFEST_FILENAME} has no {SCHEMA_FILENAME} "
            "digest under files"
        )
    return manifest


def _resolve(
    label: str, lineages: dict[str, dict[str, str]], pending: list[str]
) -> tuple[str, str, dict[str, Any]]:
    """Return ``(lineage, release, manifest)`` for a lineage label or a release tag."""
    if label in lineages:
        manifests = {
            release: _manifest(lineages, label, release) for release in lineages[label]
        }
        digests = {m["files"][SCHEMA_FILENAME] for m in manifests.values()}
        if len(digests) != 1:
            raise FrozenSchemaError(
                f"lineage {label!r} holds releases with different schemas "
                f"({', '.join(sorted(manifests, key=_release_key))}); name the release"
            )
        release = min(manifests, key=_release_key)
        return label, release, manifests[release]
    for lineage, releases in lineages.items():
        if label in releases:
            return lineage, label, _manifest(lineages, lineage, label)
    if label in pending:
        raise FrozenSchemaError(
            f"release {label!r} is tagged but its configuration schema is not "
            f"frozen yet (pending in {INDEX_FILENAME})"
        )
    known = [f"{lineage} ({', '.join(r)})" for lineage, r in lineages.items()]
    raise FrozenSchemaError(
        f"no frozen configuration schema for {label!r}; known lineage labels "
        f"(releases): {'; '.join(known)}"
    )


def schema(label: str) -> dict[str, Any]:
    """Return the frozen schema of one release, as the caller's own copy.

    ``label`` is a lineage label (``"2025.12"``) or a release tag
    (``"2025.11.20"``). A lineage label that holds several releases with
    different schemas is refused; name the release instead. Raises
    ``FrozenSchemaError`` for a release that is tagged but not frozen yet
    (pending), for any other label, including a release's
    ``CURRENT_SCHEMA_VERSION`` when it is not a lineage label (such as
    ``"0.1"``), and when the artefact does not verify against its digests.

    Do not pass a YAML file's own ``schema_version`` as ``label``: releases
    2026.1.28 and 2026.4.3 carried ``CURRENT_SCHEMA_VERSION`` ``"2025.12"``,
    yet ``schema("2025.12")`` is the 2025.11.20 shape.
    """
    if not isinstance(label, str):
        raise FrozenSchemaError("frozen schema label must be a string")
    lineages, pending = _read_index()
    lineage, release, manifest = _resolve(label, lineages, pending)
    data = _read(lineage, release, SCHEMA_FILENAME)
    if _digest(data) != manifest["files"][SCHEMA_FILENAME]:
        raise FrozenSchemaError(
            f"{lineage}/{release}/{SCHEMA_FILENAME}: digest does not match the manifest"
        )
    try:
        document = json.loads(data.decode("utf-8"))
    except (UnicodeDecodeError, json.JSONDecodeError) as exc:
        raise FrozenSchemaError(
            f"{lineage}/{release}/{SCHEMA_FILENAME} is not readable JSON: {exc}"
        ) from exc
    if not isinstance(document, dict):
        raise FrozenSchemaError(
            f"{lineage}/{release}/{SCHEMA_FILENAME} is not a JSON object"
        )
    return document


__all__ = ["FrozenSchemaError", "schema"]
