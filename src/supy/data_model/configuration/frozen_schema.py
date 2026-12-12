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
differ. These schemas are the exports alone. ``input_schema`` extends a
copy with separately measured input forms; ``matching_releases`` tests a
document against those shapes for content-based resolution. A file's own
``schema_version`` is not a safe key either: releases 2026.1.28 and
2026.4.3 themselves carried ``CURRENT_SCHEMA_VERSION`` ``"2025.12"``, but
``schema("2025.12")`` is the 2025.11.20 shape.

The converter and loader use these files for content-based resolution.
``suews schema --version``,
``suews schema export`` and ``suews schema validate``, and the MCP
``suews://schema/{version}`` resource, still build the schema from the
current models, whatever version they are asked for.
"""

from __future__ import annotations

from collections.abc import Mapping
import hashlib
import json
from typing import Any

from jsonschema import Draft202012Validator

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


__all__ = ["FrozenSchemaError", "candidate_releases", "input_schema", "matching_releases", "schema"]


def input_schema(release: str) -> dict[str, Any]:
    """Return a frozen shape extended by measured release input forms.

    Supplements have their own digest index and pin the untouched schema digest.
    No current model or current before validator participates in matching.
    """
    document = schema(release)
    index = json.loads(_read("input_forms", "index.json"))
    data = _read("input_forms", f"{release}.json")
    if _digest(data) != index.get(release):
        raise FrozenSchemaError(f"{release}: input-form digest does not match its index")
    forms = json.loads(data)
    lineages, pending = _read_index()
    _, _, manifest = _resolve(release, lineages, pending)
    if forms["schema_sha256"] != manifest["files"][SCHEMA_FILENAME]:
        raise FrozenSchemaError(f"{release}: input forms belong to a different schema")
    return assemble_input_schema(document, forms)


def assemble_input_schema(document: dict, forms: dict) -> dict:
    """Apply measured forms to a freshly decoded frozen schema in place."""
    for name, properties in forms["properties"].items():
        document["$defs"][name]["properties"].update(properties)
    # Spellings of one field that the release refused together.
    for name, pairs in forms["exclusive"].items():
        document["$defs"][name]["allOf"] = [
            {"not": {"required": pair}} for pair in pairs
        ]
    for name, alternative in forms["alternatives"].items():
        definition = document["$defs"][name]
        document["$defs"][name] = {"anyOf": [definition, alternative]}
    if forms["bookkeeping"]:
        document.setdefault("properties", {}).update(forms["bookkeeping"])
    return document


def candidate_releases(label: str | None) -> dict[str, str]:
    """Return candidate release tags and lineages for an ambiguous file label."""
    lineages, _ = _read_index()
    return {
        release: lineage
        for lineage, releases in lineages.items()
        for release in releases
        if label is None or label == lineage
        or _manifest(lineages, lineage, release)["current_schema_version"] == label
    }


_ALIAS_EXPANSION_LIMIT = 1_000_000
# Leave headroom for downstream validators and migration steps using deepcopy.
_MAX_CONTAINER_DEPTH = 128
_CONTAINERS = (Mapping, list, tuple)


def _plain_copy(value: Any, *, json_keys: bool = False) -> Any:
    """Expand each edge independently after preflight, including frozen arrays."""
    result = [None]
    pending = [(result, 0, value)]
    while pending:
        target, key, node = pending.pop()
        if isinstance(node, Mapping):
            copy = {}
            for raw_name, child in node.items():
                # YAML profile maps can use integer keys. Release validators
                # stringify them, but a collision would silently lose a value.
                name = str(raw_name) if json_keys else raw_name
                if json_keys and name in copy:
                    raise FrozenSchemaError("configuration contains colliding mapping keys")
                copy[name] = None
                pending.append((copy, name, child))
        elif isinstance(node, (list, tuple)):
            copy = [None] * len(node)
            pending.extend((copy, i, child) for i, child in enumerate(node))
        else:
            copy = node
        target[key] = copy
    return result[0]


def plain_mapping_data(value: Any, *, detach: bool = False) -> Any:
    """Bound expanded depth and alias cost before copying a configuration graph."""
    if not isinstance(value, _CONTAINERS):
        return value

    # Record the running count on entry so a completed subtree can be
    # charged again in full without visiting its children twice.
    total = 0

    def charge(count):
        nonlocal total
        total += count
        if total > _ALIAS_EXPANSION_LIMIT:
            raise ValueError(
                "The YAML's aliases expand to more than "
                f"{_ALIAS_EXPANSION_LIMIT:,} entries, including repeated entries."
            )

    def frame(node):
        start = total
        if isinstance(node, Mapping):
            charge(1 + len(node))  # Each scalar key is an entry too.
            if any(key is not None and not isinstance(key, (str, int, float)) for key in node):
                raise ValueError("Configuration mapping keys must be scalar values.")
            return (node, iter(node.values()), start, 1)
        charge(1)
        return (node, iter(node), start, 1)

    measured: dict[int, tuple[int, int]] = {}
    active = {id(value)}
    stack = [frame(value)]
    needs_copy = detach
    while stack:
        node, children, start, depth = stack[-1]
        try:
            child = next(children)
        except StopIteration:
            needs_copy |= type(node) not in {dict, list}
            measured[id(node)] = total - start, depth
            active.remove(id(node))
            stack.pop()
            if stack:
                node, children, start, height = stack[-1]
                stack[-1] = node, children, start, max(height, depth + 1)
            continue

        if not isinstance(child, _CONTAINERS):
            charge(1)
            continue
        key = id(child)
        if key in active:
            raise ValueError("The YAML holds a recursive alias (a container containing itself).")
        if key not in measured:
            active.add(key)
            stack.append(frame(child))
            continue
        child_size, child_depth = measured[key]
        charge(child_size)
        stack[-1] = node, children, start, max(depth, child_depth + 1)

    # As in _expanded_size, expansion takes precedence over nesting.
    if depth > _MAX_CONTAINER_DEPTH:
        raise ValueError(f"Configuration nesting is too deep (limit {_MAX_CONTAINER_DEPTH}).")
    return _plain_copy(value) if needs_copy else value


def matching_releases(document: dict, label: str | None = None) -> list[str]:
    """Test content against each candidate's frozen shape and input forms."""
    document = plain_mapping_data(document)
    if not isinstance(document, dict):
        return []
    content = _plain_copy(document, json_keys=True)
    for key in ("schema_version", "version", "config_version"):
        content.pop(key, None)
    return [
        release for release in candidate_releases(label)
        if Draft202012Validator(input_schema(release)).is_valid(content)
    ]
