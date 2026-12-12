"""Measure accepted input forms in an installed release, without changing its schema.

Run with the release environment's Python, outside its source checkout, passing
its frozen schema, an output supplement and a directory for sample/save evidence.
The release's own before validators and serialiser supply the measurements.
"""

from __future__ import annotations

import argparse
import ast
from copy import deepcopy
import hashlib
import importlib
from importlib.metadata import distribution
from importlib.resources import as_file, files
import inspect
import itertools
import json
from pathlib import Path
import re
import sys
import typing
from urllib.parse import unquote, urlparse
import warnings

from freeze_configuration_schema_inner import import_config_class
from jsonschema import Draft202012Validator
import pydantic
import yaml

import supy


def object_form(properties, required=None):
    """Build a closed object input form."""
    return {
        "type": "object",
        "properties": properties,
        "required": list(properties) if required is None else required,
        "additionalProperties": False,
    }


def token_form(value):
    """Describe a measured token, preserving case/whitespace acceptance."""
    if isinstance(value, str):
        pattern = "".join(
            f"[{c.lower()}{c.upper()}]" if c.isalpha() else re.escape(c) for c in value
        )
        return {"type": "string", "pattern": rf"^\s*{pattern}\s*$"}
    if isinstance(value, dict):
        return object_form({k: token_form(v) for k, v in value.items()})
    return {"const": value}


def validator_tokens(function):
    """Find candidate tokens in release-owned validator branches, not just tables."""
    return sorted({
        node.value
        for node in ast.walk(ast.parse(inspect.getsource(function)))
        if isinstance(node, ast.Constant)
        and isinstance(node.value, str)
        and re.fullmatch(r"[a-z0-9_]+", node.value)
    })


def accepted_input(model, value):
    """Ask the installed release whether it accepts a candidate input."""
    try:
        model.model_validate(deepcopy(value))
    except ValueError:
        return False
    return True


def measured_token_form(model, field, value, reference):
    """Probe optional references at every object in a readable input form."""
    form = token_form(value)

    def walk(node, path):
        candidate = deepcopy(value)
        target = candidate
        for key in path:
            target = target[key]
        target["ref"] = {"desc": "measured"}
        if accepted_input(model, {field: candidate}):
            node["properties"]["ref"] = reference
        for key, child in list(node["properties"].items()):
            if key != "ref" and child.get("type") == "object":
                walk(child, [*path, key])

    if isinstance(value, dict):
        walk(form, [])
    return form


def models(root):
    """Walk the release's reachable configuration model classes."""
    found = {}

    def walk(annotation):
        if isinstance(annotation, type) and issubclass(annotation, pydantic.BaseModel):
            if annotation.__name__ in found:
                return
            found[annotation.__name__] = annotation
            for field in annotation.model_fields.values():
                walk(field.annotation)
        for item in typing.get_args(annotation):
            walk(item)

    walk(root)
    return found


def before(cls, value):
    """Run the model's actual before validators in Pydantic order."""
    for decorator in reversed(
        list(cls.__pydantic_decorators__.model_validators.values())
    ):
        if decorator.info.mode == "before":
            value = decorator.func(value)
    return value


def _measure_hdd(cls, definitions, add):
    # The root before validator accepts the legacy twelve-position HDD list.
    probe = {"sites": [{"initial_states": {"hdd_id": list(range(12))}}]}
    converted = before(cls, deepcopy(probe))["sites"][0]["initial_states"]["hdd_id"]
    if isinstance(converted, dict):
        keys = [next(k for k, v in converted.items() if v == i) for i in range(12)]
        hdd = definitions["HDD_ID"]["properties"]
        short = before(cls, {"sites": [{"initial_states": {"hdd_id": []}}]})
        assert short["sites"][0]["initial_states"]["hdd_id"] == {}
        add(
            "InitialStates",
            "hdd_id",
            {
                "anyOf": [
                    {"type": "array", "maxItems": 11},
                    {
                        "type": "array",
                        "minItems": 12,
                        "prefixItems": [hdd[k] for k in keys],
                    },
                ]
            },
        )


def _measure_profiles(reachable, definitions, alternatives, add):
    # Profile before validators turn numeric strings into floats as well as
    # stringifying integer YAML keys. Measure the conversion in each release.
    profile_bases = tuple(
        reachable[name]
        for name in ("HourlyProfile", "TenMinuteProfile")
        if name in reachable
    )
    for name, model in reachable.items():
        if not issubclass(model, profile_bases):
            continue
        # Only the empty mapping triggers constructor defaults. Keep both
        # day keys required on the ordinary, closed profile definition.
        if accepted_input(model, {}):
            alternatives[name] = {"const": {}}
        measured = model.convert_keys_to_str({1: " 1.25e2 "})
        if measured != {"1": 125.0}:
            raise ValueError(f"Unrecognised numeric profile conversion: {name}")
        for day in ("working_day", "holiday"):
            form = deepcopy(definitions[name]["properties"][day])
            if "anyOf" in form:
                form = next(
                    option
                    for option in form["anyOf"]
                    if "additionalProperties" in option
                )
            form["additionalProperties"] = {
                "anyOf": [
                    form["additionalProperties"],
                    {
                        "type": "string",
                        "pattern": r"^\s*[+-]?(?:\d+(?:\.\d*)?|\.\d+)(?:[eE][+-]?\d+)?\s*$",
                    },
                ]
            }
            add(name, day, form)


def _measure_families(families, reachable, definitions, reference, add):
    for name in ("ModelPhysics", "StebbsPhysics"):
        if name not in definitions:
            continue
        model = reachable[name]
        for field in model.model_fields:
            names = families.accepted_physics_names(field)
            if names:
                for token in names:
                    model.model_validate({field: token})
                    model.model_validate(
                        {field: {"value": token, "ref": {"desc": "measured"}}}
                    )
                strings = {"anyOf": [token_form(token) for token in names]}
                add(name, field, strings)
                add(
                    name,
                    field,
                    object_form({"value": strings, "ref": reference}, ["value"]),
                )
            for family, codes in families.PHYSICS_FAMILIES.get(field, {}).items():
                for code in codes:
                    model.model_validate({field: {family: {"value": code}}})
                    model.model_validate({
                        field: {
                            family: {"value": code, "ref": {"desc": "measured"}},
                            "ref": {"desc": "measured"},
                        }
                    })
                accepted_codes = sorted(codes) + [
                    boolean
                    for boolean in (False, True)
                    if accepted_input(model, {field: {family: {"value": boolean}}})
                ]
                inner = object_form(
                    {"value": {"enum": accepted_codes}, "ref": reference}, ["value"]
                )
                add(
                    name,
                    field,
                    object_form({family: inner, "ref": reference}, [family]),
                )


def _measure_orthogonal(physics, families, orthogonal, reference, add):
    probes = {
        "net_radiation": [{"scheme": "forcing"}, {"forcing": {}}],
        "emissions": [],
    }
    for ldown, variant in orthogonal._NARP_CODES:
        options = {"ldown": ldown, "variant": variant}
        probes["net_radiation"] += [
            {"scheme": "narp", **options},
            {"narp": options},
        ]
        if variant == "standard":
            probes["net_radiation"] += [
                {"scheme": "narp", "ldown": ldown},
                {"narp": {"ldown": ldown}},
            ]
    for ldown in orthogonal._SPARTACUS_CODES:
        probes["net_radiation"] += [
            {"scheme": "spartacus", "ldown": ldown},
            {"spartacus": {"ldown": ldown}},
        ]
    for heat, anthro, bio in itertools.product(
        sorted(
            set(orthogonal._EMISSIONS_HEAT_CODES)
            | set(families.accepted_physics_names("emissions"))
            | set(validator_tokens(orthogonal._emissions_code))
        ),
        [None, *orthogonal._EMISSIONS_ANTHROPOGENIC_OFFSETS],
        [None, *orthogonal._EMISSIONS_BIOGENIC_OFFSETS],
    ):
        co2 = {
            k: v
            for k, v in (("anthropogenic", anthro), ("biogenic", bio))
            if v is not None
        }
        probes["emissions"].append({"heat": heat, "co2": co2})
        if not co2:
            probes["emissions"].append({"heat": heat})
    for field, values in probes.items():
        for value in values:
            try:
                physics.model_validate({field: value})
            except ValueError:
                continue
            form = measured_token_form(physics, field, value, reference)
            add("ModelPhysics", field, form)


def _measure_qf(physics, families, orthogonal, reference, add):
    qf_values = [
        False,
        True,
        0,
        1,
        *validator_tokens(orthogonal._normalise_include_qf),
    ]
    qf_values += [{"value": value} for value in qf_values]
    for family in sorted(orthogonal._STORAGE_HEAT_FAMILIES):
        for key in (None, *orthogonal._STORAGE_HEAT_QF_KEYS):
            for enabled in qf_values:
                options = {} if key is None else {key: enabled}
                value = {family: options}
                try:
                    physics.model_validate({"storage_heat": value})
                except ValueError:
                    continue
                form = measured_token_form(
                    physics, "storage_heat", value, reference
                )
                add("ModelPhysics", "storage_heat", form)

    # The release also folds a QF selector beside a scheme, flat value or
    # family tag. These older forms are distinct from the OHM predicate.
    methods = list(families.accepted_physics_names("storage_heat"))
    shapes = [{"scheme": method} for method in methods]
    # Both selector keys can carry a readable name or a numeric code.
    mixed = [{"value": method} for method in methods]
    for method, codes in families.PHYSICS_FAMILIES["storage_heat"].items():
        for code in sorted(codes):
            shapes += [{"value": code}, {method: {"value": code}}]
            mixed.append({"scheme": code})
    for key, selector, shape in itertools.product(
        ("ohm_inc_qf", "ohmincqf"), qf_values, shapes + mixed
    ):
        value = {**shape, key: selector}
        if not accepted_input(physics, {"storage_heat": value}):
            continue
        form = measured_token_form(physics, "storage_heat", value, reference)
        add("ModelPhysics", "storage_heat", form)


ALIAS_SENTINEL = 12345.6789


def alias_candidates():
    """Return the keys found in the release's model tables, to probe as aliases."""
    candidates = {"forcing_file", "output_file"}
    for module_name, module in list(sys.modules.items()):
        if module_name.startswith("supy.data_model.core."):
            for value in vars(module).values():
                if isinstance(value, dict):
                    candidates.update(k for k in value if isinstance(k, str))
    return candidates


def destination_form(definitions, changes, node, moved, pointer):
    """Return a reference to the field an alias moves the sentinel into."""
    sentinel = ALIAS_SENTINEL
    if moved == sentinel:
        return {"$ref": pointer}
    if "$ref" in node:
        pointer = node["$ref"]
        key = node["$ref"].rsplit("/", 1)[1]
        node = changes.get(key, definitions[key])
    if "anyOf" in node:
        for index, option in enumerate(node["anyOf"]):
            found = destination_form(
                definitions, changes, option, moved, f"{pointer}/anyOf/{index}"
            )
            if found is not None:
                return found
    if isinstance(moved, dict) and len(moved) == 1:
        key, value = next(iter(moved.items()))
        if key in node.get("properties", {}):
            return destination_form(
                definitions,
                changes,
                node["properties"][key],
                value,
                f"{pointer}/properties/{key}",
            )
    return None


def _measure_aliases(reachable, definitions, changes):
    by_title = {m.model_config.get("title", m.__name__): m for m in reachable.values()}
    # Discover spelling aliases by feeding keys found in the model module's
    # tables through its before validators. Only direct field-to-field moves
    # are represented here; unsupported transformations are recorded below.
    sentinel = ALIAS_SENTINEL
    excluded = []

    def destination(node, moved, pointer):
        return destination_form(definitions, changes, node, moved, pointer)

    for name, definition in definitions.items():
        model = by_title.get(definition.get("title"))
        if model is None or "properties" not in definition:
            continue
        candidates = alias_candidates()
        node = changes.get(name, definition)
        for key in sorted(candidates - node["properties"].keys()):
            try:
                moved = before(model, {key: sentinel})
            except (ValueError, TypeError, KeyError):
                continue
            if moved == {key: sentinel}:
                continue
            form = destination(node, moved, f"#/$defs/{name}")
            if form is not None:
                node = changes.setdefault(name, deepcopy(node))
                node["properties"][key] = deepcopy(form)
            else:
                excluded.append([name, key, moved])
    return excluded


def held_models(annotation):
    """Yield the pydantic models a field annotation holds, however wrapped."""
    if isinstance(annotation, type) and issubclass(annotation, pydantic.BaseModel):
        yield annotation
    for item in typing.get_args(annotation):
        yield from held_models(item)


_NESTED_PROBE_ERRORS = (ValueError, TypeError, KeyError, AttributeError)


def _has_before_validator(model):
    """Return whether ``model`` declares any before model validator."""
    return any(
        decorator.info.mode == "before"
        for decorator in model.__pydantic_decorators__.model_validators.values()
    )


def _unchanged_by_itself(model, key):
    """Return whether ``model``'s own before validators leave ``key`` alone.

    A key the nested model renames itself is the direct probe's business.
    """
    try:
        return before(model, {key: ALIAS_SENTINEL}) == {key: ALIAS_SENTINEL}
    except _NESTED_PROBE_ERRORS:
        return False


def _moved_into_nested(parent, field_name, key):
    """Return the nested block after ``parent`` folds ``key`` into it, or None."""
    try:
        moved = before(parent, {field_name: {key: ALIAS_SENTINEL}})
    except _NESTED_PROBE_ERRORS:
        return None
    if not isinstance(moved, dict) or set(moved) != {field_name}:
        return None
    inner = moved[field_name]
    if not isinstance(inner, dict) or inner == {key: ALIAS_SENTINEL}:
        return None
    return inner


def _probe_nested_field(parent, field_name, nested, name, definitions, changes):
    """Record aliases ``parent`` folds into ``nested``; group them by destination."""
    groups = {}
    node = changes.get(name, definitions[name])
    for key in sorted(alias_candidates() - node["properties"].keys()):
        if not _unchanged_by_itself(nested, key):
            continue
        inner = _moved_into_nested(parent, field_name, key)
        if inner is None:
            continue
        form = destination_form(definitions, changes, node, inner, f"#/$defs/{name}")
        if form is None:
            continue
        node = changes.setdefault(name, deepcopy(node))
        node["properties"][key] = deepcopy(form)
        groups.setdefault(next(iter(inner)), []).append(key)
    return groups


def _direct_alias_groups(nested):
    """Group the spellings ``nested``'s own before validators move, by destination.

    The direct probe records these as properties of ``nested`` before the
    nested probe runs, so the nested probe never sees them; their pairs with
    the destination, and with parent-folded spellings, are measured here.
    """
    groups = {}
    for key in sorted(alias_candidates()):
        try:
            moved = before(nested, {key: ALIAS_SENTINEL})
        except _NESTED_PROBE_ERRORS:
            continue
        if not isinstance(moved, dict) or len(moved) != 1:
            continue
        destination = next(iter(moved))
        if destination != key and destination in nested.model_fields:
            groups.setdefault(destination, []).append(key)
    return groups


def _combined_groups(*group_maps):
    """Merge spelling groups that land on the same destination field."""
    combined = {}
    for groups in group_maps:
        for destination, aliases in groups.items():
            combined.setdefault(destination, set()).update(aliases)
    return {destination: sorted(aliases) for destination, aliases in combined.items()}


def _refused_pairs(parent, field_name, nested, groups):
    """Return spelling pairs of one destination that the release refuses together."""
    refused = []
    for destination, aliases in sorted(groups.items()):
        for pair in itertools.combinations(sorted({destination, *aliases}), 2):
            block = dict.fromkeys(pair, ALIAS_SENTINEL)
            try:
                folded = before(parent, {field_name: block})
                before(nested, folded[field_name])
            except ValueError:
                refused.append(list(pair))
            except (TypeError, KeyError, AttributeError):
                continue
    return refused


def _measure_nested_aliases(reachable, definitions, changes):
    """Measure aliases a parent's before validators fold inside a nested model.

    A spelling such as ``stebbs.outer_cap_fraction`` is accepted by the
    release only because ``ModelPhysics`` renames it before ``StebbsPhysics``
    sees the block, so probing ``StebbsPhysics`` alone misses it. Each
    candidate key is put inside each nested field of each model and passed
    through the parent's own before validators. A key moved to exactly one
    field of the nested model becomes a property of that model, referring to
    the destination. Spellings that land on the same field are then probed
    in pairs, through the parent's and the nested model's before validators,
    together with the spellings the nested model renames itself (which the
    direct probe has already recorded); a pair the release refuses is
    recorded as mutually exclusive.
    """
    by_title = {m.model_config.get("title", m.__name__): m for m in reachable.values()}
    names = {
        id(by_title[definition["title"]]): name
        for name, definition in definitions.items()
        if definition.get("title") in by_title and "properties" in definition
    }
    exclusive = {}
    for parent in reachable.values():
        if not _has_before_validator(parent):
            continue
        for field_name, field in parent.model_fields.items():
            for nested in held_models(field.annotation):
                name = names.get(id(nested))
                if name is None:
                    continue
                groups = _combined_groups(
                    _probe_nested_field(
                        parent, field_name, nested, name, definitions, changes
                    ),
                    _direct_alias_groups(nested),
                )
                refused = _refused_pairs(parent, field_name, nested, groups)
                exclusive.setdefault(name, set()).update(map(tuple, refused))
    return {
        name: [list(pair) for pair in sorted(pairs)]
        for name, pairs in sorted(exclusive.items())
        if pairs
    }


def _measure_control(reachable, definitions, changes):
    control = reachable["ModelControl"]
    if before(control, {"output_file": "legacy.txt"}) == {}:
        node = changes.setdefault("ModelControl", deepcopy(definitions["ModelControl"]))
        target_ref = definitions["ModelControl"]["properties"]["output"]["$ref"]
        target = definitions[target_ref.rsplit("/", 1)[1]]
        legacy_output = deepcopy(target)
        if "dir" in legacy_output["properties"]:
            legacy_output["properties"]["path"] = legacy_output["properties"]["dir"]
        node["properties"]["output_file"] = {
            "anyOf": [{"type": "string"}, legacy_output]
        }


def _same_types(left, right):
    """Return whether two inputs are equal in value and in JSON type.

    Python equates ``True`` with ``1``; a release that turns a boolean into
    its integer code has moved the input, although ``==`` says it has not.
    """
    if isinstance(left, dict) and isinstance(right, dict):
        return left.keys() == right.keys() and all(
            _same_types(left[k], right[k]) for k in left
        )
    return type(left) is type(right) and left == right


def _stebbs_master_candidates():
    """Yield candidate master-toggle inputs: codes, numeric strings, booleans.

    JSON Schema tells boolean ``false`` from integer ``0``, so the booleans
    are probed as inputs of their own, bare and wrapped.
    """
    for code in range(-1, 9):
        yield from (code, str(code), {"value": code}, {"value": str(code)})
    for flag in (False, True):
        yield from (flag, {"value": flag})


_MASTER_SPELLINGS = ("stebbs", "stebbsmethod", "stebbs_method")


def _measure_master_pairs(physics, properties, exclusive):
    """Only a refusal with two valid singleton controls establishes a clash."""
    for left, right in itertools.combinations(sorted(_MASTER_SPELLINGS), 2):
        try:
            physics.model_validate({left: True})
            physics.model_validate({right: False})
        except ValueError:
            continue
        if left not in properties or right not in properties:
            continue
        try:
            physics.model_validate({left: True, right: False})
        except ValueError:
            exclusive.setdefault("ModelPhysics", []).append([left, right])


def _measure_stebbs(physics, definitions, changes, reference, add):
    for key in _MASTER_SPELLINGS:
        accepted = []
        for value in _stebbs_master_candidates():
            try:
                moved = before(physics, {key: deepcopy(value)})
                if moved == {key: value} and _same_types(moved[key], value):
                    continue
                physics.model_validate({key: deepcopy(value)})
            except (ValueError, TypeError):
                continue
            accepted.append(measured_token_form(physics, key, value, reference))
        if accepted:
            node = changes.setdefault(
                "ModelPhysics", deepcopy(definitions["ModelPhysics"])
            )
            if key in node["properties"]:
                add("ModelPhysics", key, {"anyOf": accepted})
            else:
                node["properties"][key] = {"anyOf": accepted}


def _verify_samples(cls, evidence, schema, changes, alternatives, exclusive):
    evidence.mkdir(parents=True, exist_ok=True)
    with as_file(files("supy").joinpath("sample_data")) as sample_dir:
        sample = sample_dir / "sample_config.yml"
        document = yaml.safe_load(sample.read_text(encoding="utf-8"))
        config = cls.from_yaml(str(sample))
        saved_path = evidence / "saved.yml"
        config.to_yaml(str(saved_path))
        saved = yaml.safe_load(saved_path.read_text(encoding="utf-8"))
    bookkeeping = {
        k: {"type": "boolean" if isinstance(v, bool) else "string"}
        for k, v in saved.items()
        if k.startswith("_")
    }
    # Machine-local paths are evidence of key/type, never public artefacts.
    for key in bookkeeping:
        if isinstance(saved[key], str):
            saved[key] = "sample_config.yml"
    saved_path.write_text(yaml.safe_dump(saved, sort_keys=False), encoding="utf-8")
    (evidence / "sample.yml").write_text(
        yaml.safe_dump(document, sort_keys=False), encoding="utf-8"
    )

    accepted_schema = deepcopy(schema)
    accepted_schema["$defs"].update(deepcopy(changes))
    for name, pairs in exclusive.items():
        accepted_schema["$defs"][name]["allOf"] = [
            {"not": {"required": pair}} for pair in pairs
        ]
    for name, alternative in alternatives.items():
        accepted_schema["$defs"][name] = {"anyOf": [changes[name], alternative]}
    accepted_schema["properties"].update(bookkeeping)
    for name, sample_data in (("sample", document), ("saved", saved)):
        # The releases' profile validators stringify integer YAML map keys.
        value = json.loads(json.dumps(sample_data))
        value.pop("schema_version", None)
        errors = list(Draft202012Validator(accepted_schema).iter_errors(value))
        if errors:
            raise ValueError(f"{name} does not fit its release: {errors[0].message}")
    return bookkeeping


def _measure_inputs(cls, definitions):
    reachable = models(cls)
    changes = {}
    alternatives = {}
    measured_forms = set()
    reference = {"anyOf": [{"$ref": "#/$defs/Reference"}, {"type": "null"}]}

    def add(name, field, form):
        # Python equates True with 1 (and False with 0); JSON Schema does not.
        key = (name, field, json.dumps(form, sort_keys=True))
        if key in measured_forms:
            return
        measured_forms.add(key)
        node = changes.setdefault(name, deepcopy(definitions[name]))
        old = node["properties"][field]
        if set(old) == {"anyOf"}:
            old["anyOf"].append(form)
        else:
            node["properties"][field] = {"anyOf": [old, form]}

    _measure_hdd(cls, definitions, add)
    _measure_profiles(reachable, definitions, alternatives, add)
    # Probe every registered readable physics token and family against this
    # release's actual model, rather than assuming today's registry applies.
    try:
        families = importlib.import_module("supy.data_model.core.physics_families")
        orthogonal = importlib.import_module("supy.data_model.core.physics_orthogonal")
    except ModuleNotFoundError:
        families = None
    if families is not None:
        physics = reachable["ModelPhysics"]
        _measure_families(families, reachable, definitions, reference, add)
        _measure_orthogonal(physics, families, orthogonal, reference, add)
        _measure_qf(physics, families, orthogonal, reference, add)

    excluded = _measure_aliases(reachable, definitions, changes)
    exclusive = _measure_nested_aliases(reachable, definitions, changes)
    _measure_control(reachable, definitions, changes)
    if families is not None:
        _measure_stebbs(physics, definitions, changes, reference, add)
    if "ModelPhysics" in reachable:
        node = changes.get("ModelPhysics", definitions["ModelPhysics"])
        _measure_master_pairs(reachable["ModelPhysics"], node["properties"], exclusive)
    return changes, alternatives, excluded, exclusive


def _audit_singletons(reachable, definitions, exclusive):
    """Check each recorded spelling alone on every applicable parent path."""
    checks = 0
    for name, pairs in exclusive.items():
        if name == "ModelPhysics":
            # The master probe uses full validation, with opposing booleans.
            for left, right in pairs:
                reachable[name].model_validate({left: True})
                reachable[name].model_validate({right: False})
                checks += 2
            continue
        paths = [
            (parent, key, child)
            for parent in reachable.values()
            if _has_before_validator(parent)
            for key, field in parent.model_fields.items()
            for child in held_models(field.annotation)
            if child.model_config.get("title", child.__name__) == definitions[name]["title"]
        ]
        if not paths:
            raise ValueError(f"No parent path for {name} singleton controls")
        for parent, field, child in paths:
            for pair in pairs:
                for spelling in pair:
                    block = {spelling: ALIAS_SENTINEL}
                    folded = before(parent, {field: block})
                    before(child, folded[field])
                    checks += 1
    total = sum(map(len, exclusive.values()))
    print(f"{supy.__version__}: {total} refused pairs, 0/{checks} singleton refusals")


def measure(schema_path, output, evidence, *, audit_singletons=False):
    """Measure release inputs and verify them against loaded and saved samples."""
    cls = import_config_class()
    raw = schema_path.read_bytes()
    schema = json.loads(raw)
    manifest = json.loads(
        schema_path.with_name("manifest.json").read_text(encoding="utf-8")
    )
    installed_dist = distribution("supy")
    direct_entry = next(
        (
            entry
            for entry in installed_dist.files or ()
            if entry.name == "direct_url.json"
        ),
        None,
    )
    if direct_entry is None:
        raise ValueError("Installed release records no direct_url.json provenance")
    installed = json.loads(Path(installed_dist.locate_file(direct_entry)).read_bytes())
    wheel = Path(unquote(urlparse(installed["url"]).path))
    if (
        supy.__version__ != manifest["release"]
        or hashlib.sha256(wheel.read_bytes()).hexdigest()
        != manifest["package"]["wheel_sha256"]
    ):
        raise ValueError("Installed release wheel does not match the frozen provenance")
    definitions = schema["$defs"]
    changes, alternatives, excluded, exclusive = _measure_inputs(cls, definitions)
    if audit_singletons:
        _audit_singletons(models(cls), definitions, exclusive)
    bookkeeping = _verify_samples(
        cls, evidence, schema, changes, alternatives, exclusive
    )
    record = {
        "release": supy.__version__,
        "pydantic": pydantic.__version__,
        "schema_sha256": "sha256:" + hashlib.sha256(raw).hexdigest(),
        "alternatives": alternatives,
        "properties": {
            name: {
                key: value
                for key, value in node["properties"].items()
                if value != definitions[name]["properties"].get(key)
            }
            for name, node in changes.items()
        },
        "bookkeeping": bookkeeping,
        "exclusive": exclusive,
        "ignored_extra_transforms": excluded,
        "package": manifest["package"],
    }
    output.write_text(
        json.dumps(record, sort_keys=True, indent=1) + "\n", encoding="utf-8"
    )


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--schema", type=Path, required=True)
    parser.add_argument("--out", type=Path, required=True)
    parser.add_argument("--evidence", type=Path, required=True)
    parser.add_argument(
        "--audit-singletons", action="store_true",
        help="Require each spelling in every refused pair to pass alone on every parent path",
    )
    args = parser.parse_args()
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        measure(args.schema, args.out, args.evidence, audit_singletons=args.audit_singletons)
