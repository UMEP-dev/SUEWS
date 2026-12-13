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
import math
from pathlib import Path
import re
import sys
import typing
from urllib.parse import unquote, urlparse
import warnings

from freeze_configuration_schema import frozen_schema
from freeze_configuration_schema_inner import (
    definition_name,
    import_config_class,
    pointer as schema_pointer,
)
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
        return {"type": "string", "x-supy-token": value, "pattern": frozen_schema.token_pattern(value)}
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
        if type(target) is int or isinstance(target, str):
            # Draft 2020-12 const treats 1.0 as 1. Probe the exact nested
            # position before deciding whether this equivalence is valid.
            probe = float(target) if type(target) is int else f" {target.upper()} "
            if path:
                parent = candidate
                for key in path[:-1]:
                    parent = parent[key]
                parent[path[-1]] = probe
            else:
                candidate = probe
            if not accepted_input(model, {field: candidate}):
                if isinstance(target, str):
                    raise ValueError(f"Unrecognised case/space policy for {field}.{path}")
                node["x-supy-int-only"] = True
            return
        if not isinstance(target, dict):
            return
        target["ref"] = {"desc": "measured"}
        if accepted_input(model, {field: candidate}):
            node["properties"]["ref"] = reference
        for key, child in list(node["properties"].items()):
            if key != "ref":
                walk(child, [*path, key])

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


def _fixed_length(model, field, default, *, wrapped):
    """Test the default length against empty and neighbouring lengths."""
    size = len(default)
    accepted = set()
    for length in (0, size - 1, size, size + 1):
        values = [default[0]] * length
        if accepted_input(model, {field: {"value": values} if wrapped else values}):
            accepted.add(length)
    return accepted == {size}


def _measure_array_lengths(reachable, definitions, changes, reference):
    """Constrain only the array forms whose release validator fixes their size."""
    for name, model in reachable.items():
        properties = definitions.get(name, {}).get("properties", {})
        for field in model.model_fields:
            prop = properties.get(field, {})
            default = prop.get("default")
            if field == "hdd_id" or not isinstance(default, list) or not default:
                continue
            measured = deepcopy(prop)
            options = measured.get("anyOf", [measured])
            array = next((opt for opt in options if opt.get("type") == "array"), None)
            if array is None:
                continue
            size = len(default)
            bounds = {"minItems": size, "maxItems": size}
            if _fixed_length(model, field, default, wrapped=False):
                array.update(bounds)
            for index, option in enumerate(options):
                if not option.get("$ref", "").startswith("#/$defs/RefValue_List_"):
                    continue
                if _fixed_length(model, field, default, wrapped=True):
                    fields = {"value": {**array, **bounds}}
                    probe = {"value": [default[0]] * size, "ref": {"desc": "measured"}}
                    if accepted_input(model, {field: probe}):
                        fields["ref"] = reference
                    options[index] = object_form(fields, ["value"])
            if measured != prop:
                node = changes.setdefault(name, deepcopy(definitions[name]))
                node["properties"][field] = measured


def _inventory(reachable):
    inventory = {}
    for name, model in reachable.items():
        decorators = model.__pydantic_decorators__
        for group in (decorators.model_validators, decorators.field_validators):
            for method, decorator in group.items():
                if decorator.info.mode != "before":
                    continue
                op = frozen_schema._BEFORE_CLASSES.get(method)
                if op is None:
                    raise ValueError(f"Unclassified before validator: {name}.{method}")
                inventory[f"{name}.{method}"] = op
    return inventory


def _accepts_field(model, field, value):
    """Probe the owner, ignoring only errors confined to other fields."""
    try:
        model.model_validate({field: deepcopy(value)})
    except pydantic.ValidationError as exc:
        return all(error["loc"] and error["loc"][0] != field for error in exc.errors())
    except (ValueError, TypeError, KeyError, OverflowError):
        return False
    return True


def _enum_policy(model, field, choices):
    if isinstance(choices[0], str):
        for choice in choices:
            if not _accepts_field(model, field, choice):
                raise ValueError(f"Unrecognised string enum: {field}")
        return ["str"]
    kinds = []
    for kind in (bool, int, float):
        probes = [False, True] if kind is bool else [kind(c) for c in choices if kind(c) == c]
        accepted = [p for p in probes if _accepts_field(model, field, p)]
        if accepted:
            kinds.append(kind.__name__)
        if accepted != [p for p in probes if p in choices]:
            raise ValueError(f"Non-uniform {kind} policy for {field}")
        if field != "timezone":
            for probe in probes:
                if _accepts_field(model, field, {"value": probe}) != (probe in accepted):
                    raise ValueError(f"Different wrapped {kind} policy for {field}")
    if field != "timezone":
        for probe in (0.5, "0", "1", " 1 "):
            if any(_accepts_field(model, field, item) for item in (probe, {"value": probe})):
                raise ValueError(f"Unexpected {field} input: {probe!r}")
    return kinds


def _measure_fields(reachable, definitions, rules):
    for owner, model in reachable.items():
        props = definitions.get(owner, {}).get("properties", {})
        for field, prop in props.items():
            options = prop.get("anyOf", [prop])
            refs = [definition_name(opt["$ref"]) for opt in options if "$ref" in opt]
            for ref in refs:
                if "enum" in definitions[ref]:
                    kinds = _enum_policy(model, field, definitions[ref]["enum"])
                    if rules["enums"].setdefault(ref, kinds) != kinds:
                        raise ValueError(f"Inconsistent enum acceptance for {ref}")
            if any(ref.startswith("RefValue_") for ref in refs) and not _accepts_field(
                model, field, {"value": None}
            ):
                rules["nonnull"].setdefault(owner, []).append(field)

    tolerance = frozen_schema.TIMEZONE_TOLERANCE
    for offset in definitions["TimezoneOffset"]["enum"]:
        for delta in (0, -0.0005, 0.0005, 0.001, -0.001, 0.0015):
            value = offset + delta
            for probe in (value, {"value": value}):
                if _accepts_field(reachable["SiteProperties"], "timezone", probe) != (
                    abs(value - offset) < tolerance
                ):
                    raise ValueError(f"Unknown timezone policy at {probe}")
    rules["timezone"] = tolerance


def _measure_profiles(reachable, alternatives, rules):
    for name, model in reachable.items():
        if rules["inventory"].get(f"{name}.convert_keys_to_str") != "profile":
            continue
        if accepted_input(model, {}):
            alternatives[name] = {"const": {}}
        flags = {}
        for value in ("0.5_7", "1_000", "1e1_0", " 1.25e2 ", True, False, None,
                      "nan", "inf", "-Infinity", float("inf"), "not numeric"):
            try:
                result = model.convert_keys_to_str({1: value})
                accepted = True
            except (ValueError, TypeError):
                accepted = False
            if value is None:
                flag = "null"
            elif isinstance(value, bool):
                flag = "bool"
            elif value == "not numeric":
                if accepted:
                    raise ValueError(f"Unexpected nonnumeric input for {name}")
                continue
            elif not math.isfinite(float(value)):
                flag = "nonfinite"
            else:
                if not accepted or result != {"1": float(value)}:
                    raise ValueError(f"Unknown profile conversion for {name}")
                continue
            if flags.setdefault(flag, accepted) != accepted:
                raise ValueError(f"Non-uniform {flag} policy for {name}")
        rules["profiles"][name] = flags


def _measure_folds(reachable, rules, properties):
    physics = reachable["ModelPhysics"]
    if "StebbsPhysics" in reachable:
        def check(values, expected):
            if accepted_input(physics, values) != expected:
                raise ValueError(f"Unknown physics fold: {values}")

        for field in ("storage_heat", "storage_heat_method", "storageheatmethod"):
            for key in ("include_qf", "ohm_inc_qf", "ohmincqf"):
                for scalar in (True, False, 1, 0, 1.0, 0.0, 1.5):
                    valid = scalar in {0, 1} and not (key == "include_qf" and type(scalar) is float)
                    check({field: {"ohm": {key: scalar}}}, valid)
                for flat in ("ohm_inc_qf", "ohmincqf"):
                    check({field: {"ohm": {key: 1}}, flat: 0}, False)
                    if key != "include_qf":
                        check({field: {"value": 1, key: 1}, flat: 0}, False)
        for key, prop in properties.items():
            if not prop.get("$ref", "").startswith("#/$defs/StebbsPhysics/properties/"):
                continue
            for master in _MASTER_SPELLINGS:
                check({key: 1}, True)
                check({master: {"enabled": True}, key: 1}, False)
                for value in (1, True, 1.0, {"value": 1}):
                    check({master: value, key: 1}, True)
        for scheme in ("narp", "forcing", "spartacus"):
            for inner in ({"scheme": "forcing"}, {"scheme": "narp", "ldown": "invalid"}):
                check({"net_radiation": {scheme: inner}}, inner["scheme"] == "forcing")
        ref = {"desc": "measured"}
        check({"net_radiation": {"forcing": {"ref": ref}, "ref": 42}}, True)
        check({"net_radiation": {"forcing": {"ref": 42}, "ref": ref}}, False)
        check({"emissions": {"heat": "observed", "ref": ref}}, True)
        check({"emissions": {"heat": "observed", "co2": {"ref": ref}}}, False)
        rules["folds"]["physics"] = True

    control = reachable["ModelControl"]
    if "ForcingControl" in reachable:
        aliases = {"forcing": "forcing_file", "output": "output_file", "dir": "path"}
        for values in (
            {"forcing_file": 42, "forcing": {"file": "ok"}},
            {"forcing_file": "ok", "forcing": 42},
            {"forcing_file": "ok", "forcing": {}},
            {"output_file": 42}, {"output_file": "legacy.txt"},
            {"output": {}, "output_file": {"dir": 42}},
            {"output_file": {"path": "old"}},
            {"output_file": {"dir": "ok", "path": 42}},
        ):
            if before(control, deepcopy(values)) != frozen_schema._control_input(values, aliases):
                raise ValueError(f"Unknown control precedence: {values}")
        rules["folds"]["control"] = aliases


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
                    model.model_validate({field: f" {token.upper()} "})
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
            groups = families.PHYSICS_FAMILIES.get(field, {})
            if not groups:
                continue
            # A flat code can also be bare or wrapped without a family tag.
            for value in (False, True, {"value": False}, {"value": True}):
                if accepted_input(model, {field: value}):
                    add(name, field, measured_token_form(model, field, value, reference))
            for family, codes in groups.items():
                for code in codes:
                    for scalar in (code, float(code)):
                        model.model_validate({field: {family: {"value": scalar}}})
                    if accepted_input(model, {field: {family: {"value": code + 0.5}}}):
                        raise ValueError(f"Unexpected fractional family code for {field}")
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
    # A wrapped null is distinct from a bare null. The release's final
    # scientific checks may reject it even when the selector accepts it.
    qf_values += [{"value": value} for value in [*qf_values, None]]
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
    shapes.extend([{"value": None}, {"scheme": None}])
    # Both selector keys can carry a readable name or a numeric code.
    mixed = [{"value": method} for method in methods]
    for method, codes in families.PHYSICS_FAMILIES["storage_heat"].items():
        # Probe booleans separately even when the family contains 0 or 1.
        for code in (*sorted(codes), False, True):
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
        key = definition_name(pointer)
        node = changes.get(key, definitions[key])
    if "anyOf" in node:
        for index, option in enumerate(node["anyOf"]):
            found = destination_form(
                definitions, changes, option, moved, schema_pointer(pointer, "anyOf", index)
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
                schema_pointer(pointer, "properties", key),
            )
    return None


def _verify_readable_alias(model, key, moved, families):
    """Check that a direct alias inherits the destination's readable forms."""
    for field, value in moved.items():
        if value == ALIAS_SENTINEL:
            for token in families.accepted_physics_names(field) or ():
                model.model_validate({key: token})
                model.model_validate({key: {"value": token}})


def _measure_aliases(reachable, definitions, changes, families=None):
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
            form = destination(node, moved, schema_pointer("#", "$defs", name))
            if form is not None:
                if families is not None and name in {"ModelPhysics", "StebbsPhysics"}:
                    _verify_readable_alias(model, key, moved, families)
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
        form = destination_form(definitions, changes, node, inner, schema_pointer("#", "$defs", name))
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
            for key in pair:
                single = before(parent, {field_name: {key: ALIAS_SENTINEL}})
                before(nested, single[field_name])
            block = dict.fromkeys(pair, ALIAS_SENTINEL)
            try:
                folded = before(parent, {field_name: block})
                before(nested, folded[field_name])
            except ValueError:
                refused.append(list(pair))
            except (TypeError, KeyError, AttributeError):
                continue
    return refused


def _direct_conflicts(model, properties, groups):
    """Test direct aliases even when the parent has no before validator.

    A flat key can move into one leaf of a larger block. Group such keys
    by leaf, since the block itself can also be a compatible master toggle.
    """
    defaults = model().model_dump(mode="json")
    for destination, aliases in groups.items():
        by_leaf = {}
        for key in aliases:
            if key not in properties:
                continue
            moved = before(model, {key: ALIAS_SENTINEL})[destination]
            if moved == ALIAS_SENTINEL:
                by_leaf.setdefault(None, [destination]).append(key)
            elif isinstance(moved, dict) and len(moved) == 1:
                by_leaf.setdefault(next(iter(moved)), []).append(key)
        for leaf, keys in by_leaf.items():
            if len(keys) < 2:
                continue
            value = defaults[destination]
            if leaf is not None:
                value = value[leaf]
            for key in keys:
                model.model_validate({key: deepcopy(value)})
            for pair in itertools.combinations(sorted(keys), 2):
                if not accepted_input(model, dict.fromkeys(pair, value)):
                    yield pair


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
    for model in reachable.values():
        name = names.get(id(model))
        if name not in changes or not _has_before_validator(model):
            continue
        groups = _direct_alias_groups(model)
        if groups:
            exclusive[name] = set(
                _direct_conflicts(model, changes[name]["properties"], groups)
            )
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
        target = definitions[definition_name(target_ref)]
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


def _stebbs_master_candidates(names):
    """Yield candidate master-toggle inputs: codes, strings, booleans and names.

    JSON Schema tells boolean ``false`` from integer ``0``, so the booleans
    are probed as inputs of their own, bare and wrapped.
    """
    for code in range(-1, 9):
        yield from (code, str(code), {"value": code}, {"value": str(code)})
    for token in (False, True, *names):
        yield from (token, {"value": token})


_MASTER_SPELLINGS = ("stebbs", "stebbsmethod", "stebbs_method")


def _master_conflicts(physics, properties):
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
            yield left, right


def _measure_stebbs(physics, definitions, changes, reference, add, families):
    # The enabled leaf also accepts Pydantic's boolean strings. Unlike
    # readable selector tokens, they are not stripped before parsing.
    for token in (0, 1, 0.0, 1.0, "0", "1", "no", "yes", "on", "off",
                  "true", "false", "f", "t", "n", "y"):
        for value in (token, {"value": token, "ref": {"desc": "probe"}}):
            physics.model_validate({"stebbs": {"enabled": value}})
    for token in (" true ", 0.5, 2, "enabled"):
        if accepted_input(physics, {"stebbs": {"enabled": token}}):
            raise ValueError(f"Unknown enabled input: {token!r}")
    enabled = {"anyOf": [
        {"enum": [0, 1]},
        {"type": "string", "pattern": r"(?i)^(?:[01yntf]|yes|no|on|off|true|false)\Z"},
    ]}
    add("StebbsPhysics", "enabled", enabled)
    add("StebbsPhysics", "enabled", object_form({"value": enabled, "ref": reference}, ["value"]))
    names = families.accepted_physics_names("stebbs") or ()
    with as_file(files("supy").joinpath("sample_data", "sample_config.yml")) as sample:
        block = yaml.safe_load(sample.read_text(encoding="utf-8"))["model"]["physics"]["stebbs"]
    canonical = None
    for key in _MASTER_SPELLINGS:
        accepted = []
        for value in _stebbs_master_candidates(names):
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
            if key == "stebbs":
                canonical = accepted
                add("ModelPhysics", key, {"anyOf": accepted})
            elif accepted_input(physics, {key: block}):
                # Refer to the complete canonical form only after checking
                # both the nested and scalar policies of this spelling.
                for probe in (block, {}, {"ref": {"desc": "x"}}):
                    if accepted_input(physics, {key: probe}) != accepted_input(
                        physics, {"stebbs": probe}
                    ):
                        raise ValueError(f"Different nested STEBBS policy for {key}")
                if accepted != canonical:
                    raise ValueError(f"Different master toggle policy for {key}")
                node["properties"][key] = {"$ref": "#/$defs/ModelPhysics/properties/stebbs"}
            else:
                node["properties"][key] = {"anyOf": accepted}


def _verify_samples(cls, evidence, raw, record):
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

    record["bookkeeping"] = bookkeeping
    data = (json.dumps(record, sort_keys=True, indent=1) + "\n").encode("utf-8")
    inputs = frozen_schema._VerifiedInputs(
        record["release"], record["schema_sha256"], frozen_schema._digest(data), raw, data,
        json.dumps(record["package"], sort_keys=True),
    )
    matcher = frozen_schema._compiled_input_validator(inputs)
    for name, sample_data in (("sample", document), ("saved", saved)):
        if not matcher.matches(sample_data):
            raise ValueError(f"{name} does not fit its release")
    return data


def _factor_object_forms(forms):
    """Combine measured objects only when all but one property agree."""
    fields = sorted({key for form in forms for key in form.get("required", [])})
    for field in fields:
        groups = {}
        result = []
        for form in forms:
            if field not in form.get("required", []):
                result.append(form)
                continue
            skeleton = deepcopy(form)
            choice = skeleton["properties"].pop(field)
            key = json.dumps(skeleton, sort_keys=True)
            if key not in groups:
                groups[key] = []
                skeleton["properties"][field] = {"anyOf": groups[key]}
                result.append(skeleton)
            groups[key].append(choice)
        forms = result
    return forms


def _measure_stebbs_block(physics, properties):
    """Probe the parent even when the nested model supplies defaults."""
    probes = ({}, {"ref": {"desc": "x"}})
    refused = [not accepted_input(physics, {"stebbs": block}) for block in probes]
    if all(refused):
        # A closed object containing only the optional ref also matches {}.
        properties["stebbs"]["not"] = object_form({"ref": {}}, required=[])
    elif any(refused):
        raise ValueError("Different empty and reference-only STEBBS policies")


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
    _measure_array_lengths(reachable, definitions, changes, reference)
    rules = {
        "version": 1, "inventory": _inventory(reachable), "profiles": {},
        "enums": {}, "nonnull": {}, "folds": {},
    }
    _measure_fields(reachable, definitions, rules)
    _measure_profiles(reachable, alternatives, rules)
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

    excluded = _measure_aliases(reachable, definitions, changes, families)
    exclusive = _measure_nested_aliases(reachable, definitions, changes)
    _measure_control(reachable, definitions, changes)
    if families is not None:
        _measure_stebbs(physics, definitions, changes, reference, add, families)
        properties = changes["ModelPhysics"]["properties"]
        _measure_stebbs_block(physics, properties)
        for field in ("storage_heat", "emissions", "net_radiation"):
            forms = properties[field]["anyOf"]
            properties[field]["anyOf"] = _factor_object_forms(forms)
    node = changes.get("ModelPhysics", definitions["ModelPhysics"])
    for pair in _master_conflicts(reachable["ModelPhysics"], node["properties"]):
        exclusive.setdefault("ModelPhysics", []).append(list(pair))
    _measure_folds(reachable, rules, node["properties"])
    return changes, alternatives, excluded, exclusive, rules


def _audit_singletons(reachable, definitions, exclusive):
    """Check each recorded spelling alone on every applicable parent path."""
    checks = 0
    for name, pairs in exclusive.items():
        paths = [
            (parent, key, child)
            for parent in reachable.values()
            if _has_before_validator(parent)
            for key, field in parent.model_fields.items()
            for child in held_models(field.annotation)
            if child.model_config.get("title", child.__name__) == definitions[name]["title"]
        ]
        if not paths:
            # With no folding parent, reproduce the refusals and both
            # singleton controls directly on the release model.
            model = reachable[name]
            properties = definitions[name]["properties"]
            verified = set(_direct_conflicts(model, properties, _direct_alias_groups(model)))
            if name == "ModelPhysics":
                verified.update(_master_conflicts(model, properties))
            if verified != set(map(tuple, pairs)):
                raise ValueError(f"Unverified direct spelling conflict in {name}")
            checks += 2 * len(verified)
            continue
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
    schema = frozen_schema._loads_unique_json(raw, str(schema_path))
    manifest = frozen_schema._loads_unique_json(
        schema_path.with_name("manifest.json").read_bytes(), "manifest.json"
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
        or pydantic.__version__ != manifest["pydantic"]
        or frozen_schema._digest(raw) != manifest["files"]["schema.json"]
        or hashlib.sha256(wheel.read_bytes()).hexdigest()
        != manifest["package"]["wheel_sha256"]
    ):
        raise ValueError("Installed release wheel does not match the frozen provenance")
    definitions = schema["$defs"]
    changes, alternatives, excluded, exclusive, rules = _measure_inputs(cls, definitions)
    if audit_singletons:
        _audit_singletons(models(cls), definitions | changes, exclusive)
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
        "rules": rules,
        "exclusive": exclusive,
        "ignored_extra_transforms": excluded,
        "package": manifest["package"],
    }
    output.write_bytes(_verify_samples(cls, evidence, raw, record))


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
