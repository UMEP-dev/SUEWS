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
2026.4.3 both carried ``CURRENT_SCHEMA_VERSION`` ``"2025.12"``, which is a
historical ambiguous file label rather than a lineage label.

Release matching combines the closed frozen schema, measured model and
field validators in before mode and the bookkeeping keys written on save.
The target validation engine owns subsequent scientific and whole-model
checks, including ge/le bounds outside the schema, profile completeness
and output group names.
``suews schema --version``,
``suews schema export`` and ``suews schema validate``, and the MCP
``suews://schema/{version}`` resource, still build the schema from the
current models, whatever version they are asked for.
"""

from collections import deque
from collections.abc import Iterable, Mapping
from copy import Error as CopyError, deepcopy
from dataclasses import dataclass, field
from functools import lru_cache, partial
import hashlib
from itertools import chain
import json
import math
import re
from typing import Any
from urllib.parse import quote, unquote

from jsonschema import Draft202012Validator, SchemaError, ValidationError, validators
import numpy as np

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


def _check_index_name(name: object) -> None:
    """Require a single path component before looking up any resource."""
    if (
        not isinstance(name, str) or not name.strip() or name == "."
        or any(part in name for part in ("/", "\\", "..", "\0"))
    ):
        raise FrozenSchemaError(f"{INDEX_FILENAME}: invalid lineage or tag {name!r}")


def _valid_digest(value: object) -> bool:
    return isinstance(value, str) and re.fullmatch(r"sha256:[0-9a-f]{64}", value) is not None


def _unique_object_pairs(pairs):
    obj = {}
    for key, value in pairs:
        if key in obj:
            raise ValueError(f"duplicate JSON key {key!r}")
        obj[key] = value
    return obj


def _loads_unique_json(raw: bytes, label: str) -> Any:
    """Reject duplicate members at every level before interpreting any pins."""
    try:
        return json.loads(raw.decode("utf-8"), object_pairs_hook=_unique_object_pairs)
    except (ValueError, RecursionError, UnicodeDecodeError) as exc:
        raise FrozenSchemaError(f"{label} is not readable JSON: {exc}") from exc


def _read_index() -> tuple[dict[str, dict[str, str]], list[str]]:
    """Verify all pins and the shared namespace of lineages, releases and pending tags."""
    index = _loads_unique_json(_read(INDEX_FILENAME), INDEX_FILENAME)
    lineages = index.get("lineages") if isinstance(index, dict) else None
    pending = index.get("pending", []) if isinstance(index, dict) else None
    if not isinstance(lineages, dict) or not lineages or not all(
        isinstance(releases, dict) and releases for releases in lineages.values()
    ):
        raise FrozenSchemaError(
            f"{INDEX_FILENAME} does not map each lineage to a non-empty {{release: digest}}"
        )
    if not isinstance(pending, list):
        raise FrozenSchemaError(f"{INDEX_FILENAME}: pending is not a list of tags")
    owners = {}
    for lineage, releases in lineages.items():
        _check_index_name(lineage)
        for release, digest in releases.items():
            _check_index_name(release)
            if release in lineages:
                raise FrozenSchemaError(f"{INDEX_FILENAME}: release {release} is also a lineage")
            if release in owners:
                raise FrozenSchemaError(
                    f"{INDEX_FILENAME}: duplicate release {release} in lineages "
                    f"{owners[release]} and {lineage}"
                )
            if not _valid_digest(digest):
                raise FrozenSchemaError(f"{INDEX_FILENAME}: invalid manifest digest for {release}")
            owners[release] = lineage
    used = lineages.keys() | owners.keys()
    for tag in pending:
        _check_index_name(tag)
        if tag in used:
            raise FrozenSchemaError(f"{INDEX_FILENAME}: conflicting pending tag {tag}")
        used.add(tag)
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
    manifest = _loads_unique_json(manifest_bytes, f"{lineage}/{release}/{MANIFEST_FILENAME}")
    files = manifest.get("files") if isinstance(manifest, dict) else None
    if not isinstance(files, dict) or not isinstance(files.get(SCHEMA_FILENAME), str):
        raise FrozenSchemaError(
            f"{lineage}/{release}/{MANIFEST_FILENAME} has no {SCHEMA_FILENAME} "
            "digest under files"
        )
    writer = manifest.get("current_schema_version")
    if not isinstance(writer, str) or not writer.strip():
        raise FrozenSchemaError(
            f"{lineage}/{release}/{MANIFEST_FILENAME}: invalid current_schema_version"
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

    ``label`` is a lineage label (``"2025.11"``) or a release tag
    (``"2025.11.20"``). A lineage label that holds several releases with
    different schemas is refused; name the release instead. Raises
    ``FrozenSchemaError`` for a release that is tagged but not frozen yet
    (pending), for any other label, including a release's
    ``CURRENT_SCHEMA_VERSION`` when it is not a lineage label (such as
    ``"0.1"`` or ``"2025.12"``), and when the artefact does not verify against its digests.

    Do not pass a YAML file's own ``schema_version`` as ``label``: releases
    2026.1.28 and 2026.4.3 carried ``CURRENT_SCHEMA_VERSION`` ``"2025.12"``,
    and 2025.10.15 and 2025.11.20 both carried ``"0.1"``.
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
    document = _loads_unique_json(data, f"{lineage}/{release}/{SCHEMA_FILENAME}")
    if not isinstance(document, dict):
        raise FrozenSchemaError(
            f"{lineage}/{release}/{SCHEMA_FILENAME} is not a JSON object"
        )
    return document


__all__ = ["FrozenSchemaError", "candidate_releases", "input_schema", "matching_releases", "schema"]


def input_schema(release: str) -> dict[str, Any]:
    """Return a detached structural JSON Schema projection of release inputs.

    JSON Schema cannot distinguish 1 from 1.0 or reproduce Python float
    parsing and cross-level folds. Use matching_releases() for the
    authoritative typed acceptance decision.

    Supplements have their own digest index and pin the untouched schema digest.
    No current model or current before validator participates in matching.
    """
    return deepcopy(_compiled_input_validator(_verified_inputs(release)).schema)


@dataclass(frozen=True)
class _VerifiedInputs:
    """Hash and compare by release and verified digests, retaining bytes for a cache miss."""

    release: str
    schema_digest: str
    supplement_digest: str
    schema_bytes: bytes = field(compare=False, repr=False)
    supplement_bytes: bytes = field(compare=False, repr=False)
    package_json: str = "null"

    def assemble(self) -> tuple[dict, dict]:
        try:
            return self._assemble()
        except (ValueError, TypeError, AttributeError, KeyError, RecursionError) as exc:
            raise FrozenSchemaError(f"{self.release}: invalid input forms: {exc}") from exc

    def _assemble(self) -> tuple[dict, dict]:
        forms = _loads_unique_json(self.supplement_bytes, f"input_forms/{self.release}.json")
        if not isinstance(forms, dict) or forms.get("release") != self.release:
            raise FrozenSchemaError(f"{self.release}: invalid input forms release")
        if self.package_json != json.dumps(forms.get("package"), sort_keys=True):
            raise FrozenSchemaError(f"{self.release}: input forms belong to a different wheel")
        if forms.get("schema_sha256") != self.schema_digest:
            raise FrozenSchemaError("input forms belong to a different schema")
        document = _loads_unique_json(self.schema_bytes, f"{self.release}/{SCHEMA_FILENAME}")
        check_local_refs(document)
        error = next(input_section_errors(forms, document.get("$defs", {})), None)
        if error:
            raise FrozenSchemaError(f"{self.release}: {error}")
        return assemble_input_schema(document, forms), forms["rules"]


def _read_supplement_index(lineages: dict[str, dict[str, str]]) -> dict[str, str]:
    """Require one input-form pin per frozen release before discovering writers."""
    index = _loads_unique_json(_read("input_forms", INDEX_FILENAME), "input_forms/index.json")
    expected = {key for releases in lineages.values() for key in releases}
    if not isinstance(index, dict) or index.keys() != expected or not all(
        _valid_digest(value) for value in index.values()
    ):
        raise FrozenSchemaError(
            "input_forms/index.json must map exactly the frozen releases to SHA-256 digests"
        )
    return index


def _verified_inputs(release: str) -> _VerifiedInputs:
    lineages, pending = _read_index()
    index = _read_supplement_index(lineages)
    lineage, tag, manifest = _resolve(release, lineages, pending)
    raw = _read(lineage, tag, SCHEMA_FILENAME)
    digest = _digest(raw)
    if digest != manifest["files"][SCHEMA_FILENAME]:
        raise FrozenSchemaError(f"{release}: schema digest does not match the manifest")
    data = _read("input_forms", f"{tag}.json")
    supplement = _digest(data)
    if supplement != index[tag]:
        raise FrozenSchemaError(f"{tag}: input-form digest does not match its index")
    package = json.dumps(manifest.get("package"), sort_keys=True)
    return _VerifiedInputs(tag, digest, supplement, raw, data, package)


# Only these named operations can run. The supplements contain data, never
# Python expressions or references to importable release code.
TIMEZONE_TOLERANCE = 0.001
_BEFORE_CLASSES = {
    "convert_legacy_hdd_formats": "hdd",
    "_coerce_legacy_forcing_file": "control",
    "_coerce_legacy_output_file": "control",
    "_rename_physics_fields": "physics",
    "_coerce_nested_physics": "physics",
    "_coerce_readable_stebbs_physics": "physics",
    "validate_timezone": "timezone",
    "convert_keys_to_str": "profile",
    "validate_temperature": "length",
    # YAML produces native Python scalars. This hook only converts NumPy objects.
    "_convert_numpy_scalar": "excluded_numpy",
    **dict.fromkeys((
        "_coerce_public_key_aliases", "_rename_stebbs_fields",
        "_rename_archetype_fields", "_rename_snow_fields", "_rename_surface_fields",
        "_rename_vegetation_fields", "_rename_evetr_fields", "_rename_lai_fields",
        "_rename_dectr_fields", "_rename_building_layer_fields",
    ), "aliases"),
}


def _rule_errors(forms, definitions):
    rules = forms.get("rules")
    if not isinstance(rules, dict) or set(rules) != {
        "version", "inventory", "enums", "profiles", "timezone", "nonnull", "folds"
    }:
        yield "invalid measured rules or unknown operation"
        return
    if type(rules["version"]) is not int or rules["version"] != 1:
        yield "unsupported input rules version"
    inventory = rules["inventory"]
    if not isinstance(inventory, dict):
        yield "invalid before validator inventory"
        return
    titles = {
        v.get("title") for key, v in definitions.items()
        if key.startswith("RefValue_") and isinstance(v, dict)
    }
    for key, op in inventory.items():
        owner, _, method = key.rpartition(".")
        if not owner or method not in _BEFORE_CLASSES or op != _BEFORE_CLASSES[method]:
            yield f"unknown before operation {key}: {op}"
        elif owner not in definitions and owner != "SUEWSConfig" and not (
            op == "excluded_numpy" and owner in titles
        ):
            yield f"unknown before validator model {owner}"

    yield from _enum_errors(rules, definitions)
    yield from _profile_errors(rules, definitions)
    yield from _fold_errors(rules, definitions, forms.get("properties"))
    yield from _nonnull_errors(rules, definitions)


def _enum_errors(rules, definitions):
    enums = rules["enums"]
    # Only scalar enum definitions are selectors. An object-valued enum
    # inside a schema can describe arbitrary literal data.
    expected = {
        k for k, v in definitions.items()
        if isinstance(v, dict) and "enum" in v and isinstance(v.get("type"), str) and v["type"] in {"integer", "number", "string"}
    }
    if not isinstance(enums, dict) or enums.keys() != expected:
        yield "enum rules must cover exactly the frozen enums"
    else:
        for name, kinds in enums.items():
            if definitions[name].get("type") == "string":
                if kinds != ["str"]:
                    yield f"invalid string enum policy for {name}"
            elif kinds not in (["int"], ["int", "float"], ["bool", "int"], ["bool", "int", "float"]):
                yield f"invalid numeric enum policy for {name}"


def _profile_errors(rules, definitions):
    inventory = rules["inventory"]
    profiles = rules["profiles"]
    names = {key.rpartition(".")[0] for key, op in inventory.items() if op == "profile"}
    expected = definitions.keys() & {
        "HourlyProfile", "TenMinuteProfile", "HeatingSetpointProfile", "CoolingSetpointProfile"
    }
    if names != expected or not isinstance(profiles, dict) or profiles.keys() != names:
        yield "profile rules do not match the inventory"
    else:
        for name, flags in profiles.items():
            if not isinstance(flags, dict) or set(flags) != {"null", "bool", "nonfinite"} or not all(
                type(flag) is bool for flag in flags.values()
            ) or not {"working_day", "holiday"} <= definitions.get(name, {}).get("properties", {}).keys():
                yield f"invalid profile rule for {name}"
    if "TimezoneOffset" in definitions:
        if (rules["timezone"] != TIMEZONE_TOLERANCE or "timezone" not in
                definitions.get("SiteProperties", {}).get("properties", {})
                or inventory.get("SiteProperties.validate_timezone") != "timezone"):
            yield "invalid timezone rule"
    elif rules["timezone"] is not None:
        yield "timezone rule has no TimezoneOffset definition"


def _control_errors(aliases, properties, definitions):
    if not isinstance(aliases, dict) or aliases.keys() != {"forcing", "output", "dir"} or not all(
        isinstance(value, str) and value for value in aliases.values()
    ):
        yield "invalid control aliases"
        return
    if not isinstance(properties, dict) or not isinstance(properties.get("ModelControl"), dict):
        yield "missing control properties"
        return
    control = properties["ModelControl"]
    if control.get(aliases["forcing"]) != {"$ref": "#/$defs/ForcingControl/properties/file"}:
        yield "invalid forcing alias"
    output = control.get(aliases["output"])
    options = output.get("anyOf") if isinstance(output, dict) else None
    canonical = definitions.get("OutputControl", {}).get("properties", {})
    if not isinstance(options, list) or aliases["dir"] in canonical or "dir" not in canonical or not any(
        isinstance(opt, dict) and isinstance(opt.get("properties"), dict)
        and opt["properties"].get(aliases["dir"]) == canonical["dir"]
        for opt in options
    ):
        yield "invalid output alias"


def _fold_errors(rules, definitions, properties):
    inventory = rules["inventory"]
    folds = []
    if "StebbsPhysics" in definitions:
        folds.append("physics")
    if "ForcingControl" in definitions:
        folds.append("control")
    if not isinstance(rules["folds"], dict) or rules["folds"].keys() != set(folds):
        yield "missing or unknown fold operation"
        return
    if "physics" in folds and rules["folds"]["physics"] is not True:
        yield "invalid physics operation"
    if "control" in folds:
        yield from _control_errors(rules["folds"]["control"], properties, definitions)
    for op, name, fields in (
        ("physics", "ModelPhysics", {"storage_heat", "ohm_inc_qf", "stebbs", "net_radiation", "emissions"}),
        ("control", "ModelControl", {"forcing", "output"}),
    ):
        if op in folds and (op not in inventory.values() or not fields <=
                            definitions.get(name, {}).get("properties", {}).keys()):
            yield f"invalid {op} fold target"


def _nonnull_errors(rules, definitions):
    nonnull = rules["nonnull"]
    if not isinstance(nonnull, dict):
        yield "invalid nonnull rules"
        return
    for owner, fields in nonnull.items():
        props = definitions.get(owner, {}).get("properties", {})
        if not isinstance(fields, list) or not fields or not all(
            isinstance(key, str) and key in props and "RefValue_" in str(props[key])
            for key in fields
        ) or fields != sorted(set(fields)):
            yield f"invalid nonnull path in {owner}"


def _extension_errors(node):
    if isinstance(node, list):
        for item in node:
            yield from _extension_errors(item)
    if not isinstance(node, dict):
        return
    for key, value in node.items():
        if key == "x-supy-token":
            if not isinstance(value, str) or not value or value != value.strip().lower() or (
                node.get("type") != "string" or node.get("pattern") != token_pattern(value)
            ):
                yield "invalid selector token rule"
        elif key == "x-supy-int-only":
            if value is not True or type(node.get("const")) is not int:
                yield "invalid integer token rule"
        elif key.startswith("x-supy-"):
            yield f"unknown input operation {key}"
        yield from _extension_errors(value)


def token_pattern(value):
    """Project a measured selector string into a case-insensitive pattern."""
    pattern = "".join(
        f"[{c.lower()}{c.upper()}]" if c.isalpha() else re.escape(c) for c in value
    )
    return rf"^\s*{pattern}\s*$"


def input_section_errors(forms: dict, definitions: dict):
    """Check the objects, property schemas and spelling pairs used by input_schema."""
    unknown = forms.keys() - {
        "release", "schema_sha256", "package", "pydantic", "rules", "alternatives",
        "properties", "bookkeeping", "exclusive", "ignored_extra_transforms",
    }
    if unknown:
        yield f"unknown input section {sorted(unknown)}"
    package = forms.get("package")
    if package is not None and (
        not isinstance(package, dict) or not _valid_digest("sha256:" + str(package.get("wheel_sha256")))
    ):
        yield "invalid wheel digest"
    yield from _rule_errors(forms, definitions)
    yield from _extension_errors(forms)
    for section in ("properties", "exclusive", "alternatives", "bookkeeping"):
        entries = forms.get(section)
        if not isinstance(entries, dict):
            yield f"{section} must be an object"
            continue
        for key, value in entries.items():
            location = f"{section}.{key}"
            if section != "bookkeeping" and not isinstance(definitions.get(key), dict):
                yield f"{location} names an unknown definition"
                continue
            if section == "exclusive":
                if not isinstance(value, list) or not all(
                    isinstance(pair, list)
                    and len(pair) == 2
                    and all(isinstance(field, str) for field in pair)
                    and pair[0] != pair[1]
                    for pair in value
                ):
                    yield f"{location} must be a list of distinct spelling pairs"
                elif isinstance(forms.get("properties"), dict):
                    added = forms["properties"].get(key, {})
                    if isinstance(added, dict) and any(
                        field not in definitions[key].get("properties", {}) and field not in added
                        for pair in value for field in pair
                    ):
                        yield f"{location} names an unknown spelling"
            elif section == "properties":
                if not isinstance(definitions[key].get("properties"), dict):
                    yield f"{location} has no frozen properties"
                if not isinstance(value, dict) or not all(
                    isinstance(schema, dict) for schema in value.values()
                ):
                    yield f"{location} must map field names to schema objects"
            elif not isinstance(value, dict):
                yield f"{location} must be a schema object"


def _canonicalise_pointer_refs(node):
    """Expose the leading slash before referencing classifies URI fragments."""
    if isinstance(node, dict):
        ref = node.get("$ref")
        if isinstance(ref, str) and ref.startswith(("#%2F", "#%2f")):
            # Leave the remaining URI escapes and RFC 6901 tokens untouched.
            node["$ref"] = "#/" + ref[4:]
        for child in node.values():
            _canonicalise_pointer_refs(child)
    elif isinstance(node, list):
        for child in node:
            _canonicalise_pointer_refs(child)


def assemble_input_schema(document: dict, forms: dict) -> dict:
    """Apply measured forms to a freshly decoded frozen schema in place."""
    for name, properties in forms["properties"].items():
        document["$defs"][name]["properties"].update(properties)
    rules = forms.get("rules", {})
    for name, kinds in rules.get("enums", {}).items():
        node = document["$defs"][name]
        if "bool" in kinds:
            node["type"] = [node["type"], "boolean"]
            node["enum"].extend(flag for flag in (False, True) if int(flag) in node["enum"])
    for name, flags in rules.get("profiles", {}).items():
        for day in ("working_day", "holiday"):
            prop = document["$defs"][name]["properties"][day]
            for option in prop.get("anyOf", [prop]):
                if "additionalProperties" in option:
                    kinds = ["number", "string"]
                    if flags["bool"]:
                        kinds.append("boolean")
                    if flags["null"]:
                        kinds.append("null")
                    option["additionalProperties"] = {"type": kinds}
    for name, fields in rules.get("nonnull", {}).items():
        for key in fields:
            prop = document["$defs"][name]["properties"][key]
            prop.setdefault("allOf", []).append({
                "not": {"type": "object", "properties": {"value": {"type": "null"}}, "required": ["value"]}
            })
    # Spellings of one field that the release refused together.
    for name, pairs in forms["exclusive"].items():
        # Only test conflicts whose first spelling is actually present.
        dependencies = {}
        for left, right in pairs:
            dependencies.setdefault(left, {"allOf": []})["allOf"].append(
                {"not": {"required": [right]}}
            )
        document["$defs"][name].setdefault("allOf", []).append(
            {"dependentSchemas": dependencies}
        )
    for name, alternative in forms["alternatives"].items():
        definition = document["$defs"][name]
        document["$defs"][name] = {"anyOf": [definition, alternative]}
    if forms["bookkeeping"]:
        document.setdefault("properties", {}).update(forms["bookkeeping"])
    _canonicalise_pointer_refs(document)
    return document


def _is_unquoted_number(label: Any) -> bool:
    """Return True when a ``schema_version`` value was read by YAML as a number."""
    return isinstance(label, (int, float)) and not isinstance(label, bool)


def _schema_label_value(label: Any) -> Any:
    """Read numeric YAML labels as strings, without treating booleans as numbers."""
    return str(label) if _is_unquoted_number(label) else label


def candidate_releases(label: str | None) -> dict[str, str]:
    """List the releases that wrote this label, or all releases for unlabelled input."""
    lineages, _ = _read_index()
    _read_supplement_index(lineages)
    candidates = {}
    for lineage, releases in lineages.items():
        for release in releases:
            if label is None:
                candidates[release] = lineage
                continue
            writer = _manifest(lineages, lineage, release)["current_schema_version"]
            if writer == label:
                candidates[release] = lineage
    return candidates


def release_file_labels(*, required_releases: Iterable[str] = ()) -> frozenset[str]:
    """Labels written by candidate releases, including the latest single writer.

    Read lazily so importing the model does not load the artefact registry.
    Retrospective lineage names alone do not trigger content matching.
    """
    lineages, pending = _read_index()
    index = _read_supplement_index(lineages)
    labels = frozenset(
        _manifest(lineages, lineage, release)["current_schema_version"]
        for lineage, releases in lineages.items()
        for release in releases
    )
    # Both indexes could omit the same writer. Only pending tags may lack pins.
    missing = set(required_releases).difference(pending, index)
    if missing:
        raise FrozenSchemaError(f"{INDEX_FILENAME} missing releases: {', '.join(sorted(missing))}")
    return labels


def matching_writer_labels(document: dict, lineage: str) -> set[str]:
    """Collect verified writer labels only for content matches in the target lineage."""
    lineages, _ = _read_index()
    _read_supplement_index(lineages)
    return {
        _manifest(lineages, lineage, release)["current_schema_version"]
        for release in matching_releases(document, None)
        if release in lineages.get(lineage, {})
    }


_ALIAS_EXPANSION_LIMIT = 1_000_000
# Leave headroom for downstream validators and migration steps using deepcopy.
_MAX_CONTAINER_DEPTH = 128
_CONTAINERS = (dict, list, tuple, set, frozenset, slice, deque, np.ndarray, Mapping)
# Most edges in configuration graphs are scalars. Exact types avoid an ABC
# lookup on every leaf without excluding custom Mapping implementations.
_SCALARS = frozenset({str, int, float, bool, bytes, type(None)})


def _detach_leaf(node: Any) -> Any:
    """Copy non-JSON values, including buffers that deepcopy cannot pickle."""
    try:
        if isinstance(node, bytearray):
            return bytearray(node)
        if isinstance(node, memoryview):
            return memoryview(bytes(node))
        return deepcopy(node)
    except (RecursionError, TypeError, CopyError) as exc:
        raise ValueError(
            f"Cannot detach configuration value of type {type(node).__name__}: {exc}"
        ) from exc


def _object_arrays(array: np.ndarray) -> Iterable[np.ndarray]:
    """Yield object slots, including those inside structured NumPy records."""
    if array.dtype.hasobject:
        if array.dtype.names:
            for name in array.dtype.names:
                yield from _object_arrays(array[name])
        else:
            yield array


def _plain_copy(value: Any, *, json_keys: bool = False) -> Any:
    """Expand each edge independently after preflight, including frozen arrays."""
    result = [None]
    pending = [(result, 0, value)]
    while pending:
        target, key, node = pending.pop()
        if type(node) in _SCALARS:
            copy = node
        elif isinstance(node, Mapping):
            copy = {}
            for raw_name, child in node.items():
                # YAML profile maps can use integer keys. Release validators
                # stringify them, but a collision would silently lose a value.
                # Immutable tuple keys stay hashable. Only sequence *values*
                # become lists. The graph walk has bounded both sides.
                name = str(raw_name) if json_keys else raw_name
                if type(name) not in _SCALARS:
                    name = _detach_leaf(name)
                if json_keys and name in copy:
                    raise FrozenSchemaError("configuration contains colliding mapping keys")
                copy[name] = None
                pending.append((copy, name, child))
        elif isinstance(node, (set, frozenset)):
            # Preserve hashable tuples here, just as for mapping keys.
            build = frozenset if isinstance(node, frozenset) else set
            copy = build(_detach_leaf(item) for item in node)
        elif isinstance(node, slice):
            copy = slice(*(_plain_copy(part) for part in (node.start, node.stop, node.step)))
        elif isinstance(node, deque):
            copy = deque((_plain_copy(item) for item in node), maxlen=node.maxlen)
        elif isinstance(node, np.ndarray):
            copy = node.copy()
            for field_array in _object_arrays(copy):
                slots = field_array.flat
                pending.extend((slots, i, child) for i, child in enumerate(slots))
        elif isinstance(node, (list, tuple)):
            copy = [None] * len(node)
            pending.extend((copy, i, child) for i, child in enumerate(node))
        else:
            copy = _detach_leaf(node)
        target[key] = copy
    return result[0]


def _plain_tree(root: dict | list) -> bool:
    """Recognise ordinary trees. Leave shared nodes and diagnostics to the graph walk."""
    seen = set()
    level = [root]
    for _ in range(_MAX_CONTAINER_DEPTH):
        pending = []
        for node in level:
            identity = id(node)
            if identity in seen:
                return False
            seen.add(identity)
            if type(node) is dict:
                for key in node:
                    if type(key) is not str and type(key) not in _SCALARS:
                        return False
                values = node.values()
            else:
                values = node
            for child in values:
                kind = type(child)
                if kind is dict or kind is list:
                    pending.append(child)
                elif kind not in _SCALARS:
                    return False
        if not pending:
            return True
        level = pending
    return False


def _graph_children(node):
    """Count both edges of each pair, including descendants of container keys."""
    if isinstance(node, Mapping):
        return chain.from_iterable(node.items()), 1
    if isinstance(node, np.ndarray):
        return chain.from_iterable(array.flat for array in _object_arrays(node)), 1
    if isinstance(node, slice):
        return iter((node.start, node.stop, node.step)), 1
    return iter(node), 1


def plain_mapping_data(value: Any, *, detach: bool = False) -> Any:
    """Bound expanded depth and alias cost before copying a configuration graph."""
    if not isinstance(value, _CONTAINERS):
        return _detach_leaf(value) if detach and type(value) not in _SCALARS else value

    if (type(value) is dict or type(value) is list) and _plain_tree(value):
        return _plain_copy(value) if detach else value

    # None marks a container on the current path. Completed entries hold
    # the expanded size and height, including any shared descendants.
    measured: dict[int, tuple[int, int] | None] = {id(value): None}
    stack = []
    repeats = 0
    node = value
    children, size = _graph_children(node)
    depth = 1
    while True:
        for child in children:
            if type(child) in _SCALARS:
                size += 1
                continue
            if not isinstance(child, _CONTAINERS):
                # Current and unlabelled loaders reuse ordinary YAML trees.
                # A mutable Python value needs an owned tree on those routes too.
                detach = True
                size += 1
                continue
            identity = id(child)
            if identity not in measured:
                measured[identity] = None
                stack.append((node, children, size, depth))
                node = child
                children, size = _graph_children(node)
                depth = 1
                break
            entry = measured[identity]
            if entry is None:
                raise ValueError(
                    "The YAML holds a recursive alias (a container containing itself)."
                )
            child_size, child_depth = entry
            repeats += child_size
            if repeats > _ALIAS_EXPANSION_LIMIT:
                raise ValueError(
                    "The YAML's aliases expand to more than "
                    f"{_ALIAS_EXPANSION_LIMIT:,} repeated entries."
                )
            size += child_size
            depth = max(depth, child_depth + 1)
        else:
            detach |= type(node) not in {dict, list}
            measured[id(node)] = size, depth
            if not stack:
                break
            node, children, parent_size, height = stack.pop()
            size += parent_size
            depth = max(height, depth + 1)

    # Expansion takes precedence over nesting, as for loaded YAML.
    if depth > _MAX_CONTAINER_DEPTH:
        raise ValueError(f"Configuration nesting is too deep (limit {_MAX_CONTAINER_DEPTH}).")
    return _plain_copy(value) if detach else value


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


def _is_schema(value: Any) -> bool:
    return isinstance(value, (dict, bool))


def pointer_tokens(ref: str) -> tuple[str, ...]:
    """Decode a local RFC 6901 section 6 fragment once, before splitting."""
    if not isinstance(ref, str) or not ref.startswith("#"):
        raise ValueError(f"unsupported $ref {ref!r}: expected a local JSON Pointer")
    if re.search(r"%(?![0-9A-Fa-f]{2})", ref):
        raise ValueError(f"malformed percent escape in $ref {ref!r}")
    try:
        pointer = unquote(ref[1:], errors="strict")
    except UnicodeDecodeError as exc:
        raise ValueError(f"invalid UTF-8 in $ref {ref!r}") from exc
    if not pointer:
        return ()
    if not pointer.startswith("/"):
        raise ValueError(f"unsupported $ref {ref!r}: expected a local JSON Pointer")
    tokens = pointer[1:].split("/")
    if any(re.search(r"~(?![01])", token) for token in tokens):
        raise ValueError(f"malformed JSON Pointer escape in $ref {ref!r}")
    return tuple(token.replace("~1", "/").replace("~0", "~") for token in tokens)


def pointer_token(name: str | int) -> str:
    """Escape a JSON Pointer token, then encode it for a URI fragment."""
    return quote(str(name).replace("~", "~0").replace("/", "~1"), safe="$")


def pointer(path: str, *tokens: str | int) -> str:
    """Append unescaped names or array indices to a fragment."""
    return path + "".join("/" + pointer_token(token) for token in tokens)


def resolve_pointer(document, ref, locations):
    """Resolve a fragment through typed containers to a known schema location."""
    tokens = pointer_tokens(ref)
    target = document
    for key in tokens:
        if isinstance(target, dict) and key in target:
            target = target[key]
        elif (
            isinstance(target, list)
            and re.fullmatch(r"0|[1-9][0-9]*", key)
            and int(key) < len(target)
        ):
            target = target[int(key)]
        else:
            raise ValueError(f"unresolved local $ref {ref!r}")
    if pointer(ROOT, *tokens) not in locations:
        raise ValueError(f"local $ref {ref!r} does not target a schema location")
    return target


def _children(node: dict[str, Any], path: str):
    """Yield ``(subschema, pointer)`` for the schemas directly under ``node``."""
    for key, form in SCHEMA_FORMS.items():
        if key not in node:
            continue
        value, where = node[key], pointer(path, key)
        if _is_schema(value) and form in {"schema", "schema|list"}:
            yield value, where
        elif isinstance(value, list) and form in {"list", "schema|list"}:
            if not all(_is_schema(item) for item in value):
                raise UnhandledSchemaForm(
                    f"{where} holds an array item that is not a schema"
                )
            yield from ((item, pointer(where, i)) for i, item in enumerate(value))
        elif isinstance(value, dict) and form == "map":
            for name, sub in value.items():
                if not _is_schema(sub):
                    raise UnhandledSchemaForm(f"{pointer(where, name)} is not a schema")
                yield sub, pointer(where, name)
        elif isinstance(value, dict) and form == "dependencies":
            for name, sub in value.items():
                if _is_schema(sub):
                    yield sub, pointer(where, name)
                elif not (
                    isinstance(sub, list) and all(isinstance(n, str) for n in sub)
                ):
                    raise UnhandledSchemaForm(
                        f"{pointer(where, name)} is neither a schema nor a list of names"
                    )
        else:
            raise UnhandledSchemaForm(
                f"{where} has a form the walker does not handle "
                f"({type(value).__name__}; expected {form})"
            )


def schema_locations(node: Any, path: str = ROOT):
    """Yield ``(schema, pointer)`` for ``node`` and every schema below it.

    Raises ``UnhandledSchemaForm`` for a keyword of ``SCHEMA_FORMS`` whose
    value is not of a form listed there.
    """
    if _is_schema(node):
        yield node, path
    if isinstance(node, dict):
        for child, child_path in list(_children(node, path)):
            yield from schema_locations(child, child_path)


_UNSUPPORTED_RESOURCE_KEYWORDS = frozenset(
    {"$id", "$anchor", "$dynamicAnchor", "$dynamicRef", "$recursiveRef", "$recursiveAnchor"}
)


def check_local_refs(document: dict) -> None:
    """Require a single schema resource with root-relative JSON Pointers."""
    pending = [(document, ())]
    refs = []
    while pending:
        node, path = pending.pop()
        if isinstance(node, list):
            pending.extend((item, (*path, i)) for i, item in enumerate(node))
        if not isinstance(node, dict):
            continue
        # A nested resource can change the root even for a fragment-only $ref.
        for keyword in sorted(node.keys() & _UNSUPPORTED_RESOURCE_KEYWORDS):
            raise ValueError(f"unsupported {keyword} in input schema")
        pending.extend((item, (*path, key)) for key, item in node.items())
        if "$ref" in node:
            refs.append((path, node["$ref"]))

    # Report forbidden keywords before the metaschema can obscure their names.
    Draft202012Validator.check_schema(document)
    locations = {path for _, path in schema_locations(document)}
    # The root metaschema already checks every direct $defs entry. Other
    # targets may sit beneath legacy keywords that it does not visit.
    checked = {id(value) for value in document.get("$defs", {}).values()}
    for path, ref in refs:
        if pointer(ROOT, *path) not in locations:
            raise ValueError(f"$ref {ref!r} outside a schema location")
        target = resolve_pointer(document, ref, locations)
        # Legacy forms such as additionalItems can escape the 2020-12 metaschema.
        if isinstance(target, dict) and id(target) not in checked:
            Draft202012Validator.check_schema(target)
            checked.add(id(target))


class _InputError(ValueError):
    """A value the release refused, with its path below the block checked."""

    def __init__(self, message, value, *path):
        super().__init__(message)
        self.value = value
        self.path = path


class _NotANumber(_InputError):
    """A value that the release could not read as a number."""

    def __init__(self, value, *path):
        super().__init__("expected a number", value, *path)


def _without(block, path):
    """Copy a block without the value at *path*."""
    first, *rest = path
    copy = block.copy()
    if rest:
        copy[first] = _without(copy[first], rest)
    else:
        del copy[first]
    return copy


def _profile_input(days, flags):
    converted = days.copy()
    for name in ("working_day", "holiday"):
        day = days.get(name)
        if not isinstance(day, dict):
            continue
        bins = {}
        for key, value in day.items():
            if value is None and flags["null"]:
                bins[key] = None
                continue
            if isinstance(value, bool) and not flags["bool"]:
                raise _NotANumber(value, name, key)
            try:
                number = float(value)
            except (ValueError, TypeError, OverflowError) as exc:
                raise _NotANumber(value, name, key) from exc
            if not flags["nonfinite"] and not math.isfinite(number):
                raise _InputError("expected a finite number", value, name, key)
            bins[key] = number
        converted[name] = bins
    return converted


def _timezone_input(site, offsets, tolerance):
    if "timezone" not in site:
        return site
    zone = site["timezone"]
    wrapped = isinstance(zone, dict)
    raw = zone.get("value") if wrapped else zone
    if raw is None:
        return site
    path = ("timezone", "value") if wrapped else ("timezone",)
    if type(raw) not in {bool, int, float, str}:
        raise _NotANumber(raw, *path)
    try:
        number = float(raw)
    except (ValueError, OverflowError) as exc:
        raise _NotANumber(raw, *path) from exc
    # The before validator checks numeric values only. Numeric strings go
    # straight to the field's float branch, without the offset restriction.
    if not isinstance(raw, str) and not any(abs(offset - number) < tolerance for offset in offsets):
        raise _InputError("expected a known timezone offset", raw, *path)
    return {**site, "timezone": {**zone, "value": number} if wrapped else number}


def _control_input(control, aliases):
    result = control.copy()
    if aliases["forcing"] in result:
        legacy = result.pop(aliases["forcing"])
        forcing = result.get("forcing")
        result["forcing"] = {"file": legacy, **(forcing if isinstance(forcing, dict) else {})}
    output = result.pop(aliases["output"], None)
    if "output" not in result and isinstance(output, dict):
        output = output.copy()
        if aliases["dir"] in output:
            output.setdefault("dir", output.pop(aliases["dir"]))
        result["output"] = output
    return result


def _inner_reference_wins(field, family, inner, predicates):
    # A QF selector has its own reference, independent of the heat method.
    if family in predicates or "ref" not in inner:
        return False
    if "value" in inner:
        return inner["ref"] is not None
    return field == "storage_heat" and family == "ohm"


def folded_family(field, block):
    """Return the family of a radiation block that is read as {scheme: family, ...}."""
    if field != "net_radiation" or not isinstance(block, dict):
        return None
    for family in ("forcing", "narp", "spartacus"):
        inner = block.get(family)
        if isinstance(inner, dict) and "value" not in inner and block.keys() <= {family, "ref"}:
            return family
    return None


def _physics_input(physics, aliases, switches, predicates):
    # Keep the original spelling in the result. The schema still enforces
    # all same-level exclusions and rejects unknown keys.
    result = physics.copy()
    flat_qf = predicates.intersection(physics)
    for key, block in physics.items():
        if not isinstance(block, dict):
            continue
        field = aliases.get(key, key)
        beside = sorted(switches.intersection(physics))
        if field == "stebbs" and "value" not in block and beside:
            raise ValueError(
                f"STEBBS switches are given both inside {key!r} and beside it: {', '.join(beside)}"
            )
        if field == "storage_heat":
            ohm = block.get("ohm")
            if flat_qf and (predicates.intersection(block) or (
                isinstance(ohm, dict) and (predicates | {"include_qf"}).intersection(ohm)
            )):
                raise ValueError(f"the QF option of OHM is given both inside {key!r} and beside it")
        if field not in {"net_radiation", "storage_heat", "emissions"}:
            continue
        for family, inner in block.items():
            if family == "ref" or not isinstance(inner, dict):
                continue
            if family == folded_family(field, block):
                folded = {"scheme": family, **inner}
                if "ref" in block:
                    folded.setdefault("ref", block["ref"])
                result[key] = folded
            elif _inner_reference_wins(field, family, inner, predicates):
                # Family values prefer a non-null inner reference. The OHM
                # family block uses presence, even for an explicit null.
                result[key] = {k: v for k, v in block.items() if k != "ref"}
    return result


def _physics_aliases(props):
    """Map each other spelling of a physics field to the field."""
    return {
        key: pointer_tokens(prop["$ref"])[-1] for key, prop in props.items()
        if prop.get("$ref", "").startswith("#/$defs/ModelPhysics/properties/")
    }


def _compile_operations(schema, rules):
    definitions = schema.get("$defs", {})
    # jsonschema follows local references to the same schema objects.
    # Key by identity so equally shaped siblings retain different policies.
    operations = {}
    for name, flags in rules["profiles"].items():
        node = definitions[name]
        if "anyOf" in node:
            node = node["anyOf"][0]
        operations[id(node["properties"])] = partial(_profile_input, flags=flags)
    if rules["timezone"] is not None:
        operations[id(definitions["SiteProperties"]["properties"])] = partial(
            _timezone_input, offsets=definitions["TimezoneOffset"]["enum"], tolerance=rules["timezone"]
        )
    if "control" in rules["folds"]:
        operations[id(definitions["ModelControl"]["properties"])] = partial(
            _control_input, aliases=rules["folds"]["control"]
        )
    if "physics" in rules["folds"]:
        props = definitions["ModelPhysics"]["properties"]
        aliases = _physics_aliases(props)
        switches = {
            key for key, prop in props.items()
            if prop.get("$ref", "").startswith("#/$defs/StebbsPhysics/properties/")
        }
        predicates = {key for key in props if aliases.get(key, key) == "ohm_inc_qf"}
        operations[id(props)] = partial(
            _physics_input, aliases=aliases, switches=switches, predicates=predicates
        )
    return operations


class _ReleaseMatcher:
    """Dispatch measured folds at their schema locations, including through $ref."""

    def __init__(self, schema, rules):
        self.schema = schema
        self.control_aliases = rules["folds"].get("control", {})
        # None for a release that reads the physics block as written.
        self.physics_aliases = (
            _physics_aliases(schema["$defs"]["ModelPhysics"]["properties"])
            if "physics" in rules["folds"] else None
        )
        operations = _compile_operations(schema, rules)
        standard = Draft202012Validator.VALIDATORS

        def properties(validator, props, instance, node):
            operation = operations.get(id(props))
            if operation and isinstance(instance, dict):
                while True:
                    try:
                        instance = operation(instance)
                        break
                    except _InputError as exc:
                        # Set the refused value aside and check the others.
                        rule = {}
                        if isinstance(exc, _NotANumber):
                            rule = {"validator": "type", "validator_value": "number"}
                        yield ValidationError(
                            str(exc), path=exc.path, instance=exc.value, **rule
                        )
                        instance = _without(instance, exc.path)
                    except (ValueError, TypeError, OverflowError) as exc:
                        yield ValidationError(str(exc))
                        break
            yield from standard["properties"](validator, props, instance, node)

        def pattern(validator, regex, instance, node):
            if "x-supy-token" in node and isinstance(instance, str):
                if instance.strip().lower() != node["x-supy-token"]:
                    yield ValidationError("unknown selector token")
                return
            yield from standard["pattern"](validator, regex, instance, node)

        policies = {id(schema["$defs"][name]["enum"]): kinds for name, kinds in rules["enums"].items()}

        def enum(validator, choices, instance, node):
            kinds = policies.get(id(choices))
            if kinds and type(instance).__name__ not in kinds:
                yield ValidationError("wrong enum scalar type")
                return
            yield from standard["enum"](validator, choices, instance, node)

        def const(validator, value, instance, node):
            if node.get("x-supy-int-only") and type(instance) is not int:
                yield ValidationError("integer token required")
                return
            yield from standard["const"](validator, value, instance, node)

        typed = validators.extend(Draft202012Validator, {
            "properties": properties, "pattern": pattern, "enum": enum, "const": const,
        })
        self._validator = typed(schema)

    @staticmethod
    def _content(document):
        content = _plain_copy(document, json_keys=True)
        content.pop("schema_version", None)
        return content

    def matches(self, document):
        return self._validator.is_valid(self._content(document))

    def errors(self, document):
        """Return the content compared, and its errors against this release."""
        content = self._content(document)
        return content, self._validator.iter_errors(content)


@lru_cache(maxsize=32)
def _compiled_input_validator(inputs: _VerifiedInputs) -> _ReleaseMatcher:
    """Reuse the schema pin check only for the same release and digest pair."""
    try:
        assembled, rules = inputs.assemble()
        check_local_refs(assembled)
        return _ReleaseMatcher(assembled, rules)
    except (
        SchemaError, ValueError, TypeError, AttributeError,
        KeyError, IndexError, RecursionError,
    ) as exc:
        raise FrozenSchemaError(f"{inputs.release}: invalid input schema: {exc}") from exc


_UNSET = object()


def matching_releases(document: dict, label: object = _UNSET) -> list[str]:
    """Use the document's writer label by default, or all writers for explicit None."""
    document = plain_mapping_data(document)
    if not isinstance(document, dict):
        return []
    if label is _UNSET:
        label = _schema_label_value(document.get("schema_version"))
    if label is not None and not isinstance(label, str):
        return []
    return [
        release for release in candidate_releases(label)
        if _compiled_input_validator(_verified_inputs(release)).matches(document)
    ]
