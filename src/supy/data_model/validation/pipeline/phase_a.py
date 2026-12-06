from copy import deepcopy
from functools import cache, lru_cache
import hashlib
import io
import os
from pathlib import Path
import re
from typing import Annotated, Any, Optional
import pandas as pd
import yaml

from .report_writer import REPORT_WRITER
from ...core._yaml_io import safe_dump_yaml, safe_load_yaml
from ...core.field_renames import (
    RAW_YAML_FIELD_RENAMES,
    STEBBS_PHYSICS_LEAF_RENAMES,
    normalise_vertical_layer_optical_keys_in_raw_config,
)
from ...core.model import REQUIRED_PHYSICS_OPTIONS, REQUIRED_STEBBS_SWITCHES
from ...core.type import (
    NULL_REJECTED_FIELDS,
    is_anthropogenic_emissions_active,
    is_biogenic_co2_active,
    is_lambda_c_active,
    is_narp_trans_site_active,
    is_ohm_active_for_storage_heat,
    is_roughness_in_active,
    is_spartacus_active_for_net_radiation,
    is_vertical_layers_active,
    resolve_ehc_coupling_code,
    resolve_emissions_code,
    resolve_net_radiation_code,
    resolve_roughness_mom_code,
    resolve_rsl_code,
    resolve_snow_use_code,
    resolve_soil_moisture_code,
    resolve_stebbs_method_code,
    resolve_stebbs_shared_temp_fields,
    resolve_storage_heat_code,
    site_any_veg_active,
    site_non_water_active,
    site_rsl_may_run,
    site_runoff_to_water_active,
)
from ...core.physics_families import (
    STEBBS_PUBLIC_KEY_ALIASES,
    coerce_nested_to_flat,
    flatten_physics_in_config,
)
from ...core.profile import (
    HOURLY_PROFILE_FIELD_NAMES,
    TEN_MINUTE_PROFILE_ALIAS_GROUPS,
    normalise_hourly_profile_keys_in_raw_config,
    normalise_ten_minute_profile_keys_in_raw_config,
    normalise_ten_minute_profile_mapping,
)

RENAMED_PARAMS = {
    "cp": "rho_cp",
    "diagmethod": "roughness_sublayer",
    "localclimatemethod": "roughness_sublayer_level",
    # Phase 2 + 3 renames: fused -> snake_case -> final (#1256, #1321)
    **RAW_YAML_FIELD_RENAMES,
}
PHYSICS_OPTIONS = {
    *REQUIRED_PHYSICS_OPTIONS,
    # gh#1456: the STEBBS switches now live under model.physics.stebbs.*; the
    # nested leaf names are listed so is_physics_option() matches the new paths.
    "stebbs",
    "enabled",
    "parameters",
    *REQUIRED_STEBBS_SWITCHES,
}

_PUBLIC_PHYSICS_DISPLAY_NAMES = {
    "snow_use": "snow",
    "ohm_inc_qf": "storage_heat.ohm.include_qf",
    "laimethod": "leaf_area_index",
}


def _display_physics_param_name(param_name: str) -> str:
    """Map internal flattened physics keys to their public YAML names for diagnostics."""
    return _PUBLIC_PHYSICS_DISPLAY_NAMES.get(param_name, param_name)

ALLOWED_REF_KEYS = {"desc", "DOI", "ID"}

_MISSING = object()


def _is_nullish_tree(value: object) -> bool:
    """Return True when a generated placeholder carries no user value."""
    if value is None:
        return True
    if isinstance(value, dict):
        return all(_is_nullish_tree(item) for item in value.values())
    if isinstance(value, list):
        return all(_is_nullish_tree(item) for item in value)
    return False


def _is_generated_null_placeholder(value: object) -> bool:
    """Return True for non-empty containers that only contain null placeholders."""
    if value is None:
        return True
    if isinstance(value, dict):
        return bool(value) and all(
            _is_generated_null_placeholder(item) for item in value.values()
        )
    if isinstance(value, list):
        return bool(value) and all(
            _is_generated_null_placeholder(item) for item in value
        )
    return False


# Exact paths whose omission Phase A must not flag, because Pydantic backs
# them with a safe default. gh#1456 adds the relocated STEBBS master toggle
# (``enabled`` default false, ``parameters`` default DEFAULT) so that omitting
# it is not treated as a missing critical physics parameter -- consistent with
# Phase B (physics_rules.py), which deliberately requires only the relocated
# leaves (capacitance / setpoint / same_*), not the toggle.
_DEFAULT_BACKED_CONTROL_PATHS = frozenset(
    {
        "model.control.forcing",
        "model.control.forcing.file",
        "model.control.output",
        "model.physics.stebbs.enabled",
        "model.physics.stebbs.parameters",
    }
)


def _is_default_backed_control_path(param_path: str) -> bool:
    """Phase A should not materialise nulls for Pydantic-defaulted controls.

    The STEBBS master toggle (``model.physics.stebbs.enabled`` /
    ``.parameters``) stays recognised by ``is_physics_option()`` but is treated
    as default-backed here, so its absence is not flagged critical (gh#1456).
    """
    return param_path in _DEFAULT_BACKED_CONTROL_PATHS or param_path.startswith(
        "model.control.output."
    )


def _normalise_model_control_subobjects(
    config_data: object,
) -> tuple[object, list[tuple[str, str]]]:
    """Normalise legacy model.control sub-objects before Phase A comparison.

    The Pydantic layer already accepts ``forcing_file`` and ``output_file``.
    Phase A must mirror that compatibility before comparing a user YAML
    against the current sample config; otherwise it inserts all-null current
    sub-objects that later take precedence over the valid legacy blocks.

    The returned ``replacements`` list records every legacy key that has
    been consumed so the report writer can surface the migration in
    ``renamed_replacements``. The note is recorded both when legacy values
    are migrated into the modern block and when a current modern block
    already exists and the legacy duplicate is dropped — mirroring the
    ``DeprecationWarning`` that ``ModelControl._coerce_legacy_*`` emits at
    runtime, so the user sees the same migration breadcrumb in
    ``report_config.txt``.
    """
    if not isinstance(config_data, dict):
        return config_data, []

    model = config_data.get("model")
    if not isinstance(model, dict):
        return dict(config_data), []
    control = model.get("control")
    if not isinstance(control, dict):
        return dict(config_data), []
    if "forcing_file" not in control and "output_file" not in control:
        return dict(config_data), []

    normalised = dict(config_data)
    normalised_model = dict(model)
    control = deepcopy(control)
    normalised_model["control"] = control
    normalised["model"] = normalised_model

    replacements: list[tuple[str, str]] = []

    legacy_forcing = control.pop("forcing_file", _MISSING)
    if legacy_forcing is not _MISSING:
        forcing = control.get("forcing")
        if not isinstance(forcing, dict) or (
            "file" not in forcing and _is_nullish_tree(forcing)
        ):
            control["forcing"] = {"file": legacy_forcing}
        elif "file" not in forcing or (
            forcing["file"] is not None and _is_nullish_tree(forcing["file"])
        ):
            forcing["file"] = legacy_forcing
        # else: current forcing.file is set -- a real path, or an explicit
        # null meaning forcing is supplied at runtime (gh#1722) -- and wins,
        # matching ModelControl._coerce_legacy_forcing_file. The legacy value
        # is dropped, but we still record the key migration so the user sees it.
        replacements.append(("forcing_file", "forcing.file"))

    legacy_output = control.pop("output_file", _MISSING)
    if legacy_output is not _MISSING:
        output = control.get("output")
        output_is_placeholder = output is None or (
            isinstance(output, dict) and _is_generated_null_placeholder(output)
        )
        if output_is_placeholder:
            if isinstance(legacy_output, dict):
                migrated = {
                    key: value
                    for key, value in legacy_output.items()
                    if key != "path"
                }
                if "path" in legacy_output and "dir" not in migrated:
                    migrated["dir"] = legacy_output["path"]
                control["output"] = migrated
            else:
                control.pop("output", None)
        # Always record the migration: either we lifted legacy values into
        # the modern block, or a real current `output` block already exists
        # and the legacy duplicate has been dropped (current wins, matching
        # ModelControl._coerce_legacy_output_file).
        replacements.append(("output_file", "output"))

    return normalised, replacements


_STEBBS_REFVALUE_KEYS = frozenset({"value", "ref"})
_STEBBS_NESTED_KEYS = frozenset(
    {
        "enabled",
        "parameters",
        *STEBBS_PUBLIC_KEY_ALIASES,
        *STEBBS_PHYSICS_LEAF_RENAMES.keys(),
        *STEBBS_PHYSICS_LEAF_RENAMES.values(),
    }
)


def _is_stebbs_master_scalar(entry: object) -> bool:
    """Return True when ``stebbs`` is the legacy RefValue master toggle."""
    return (
        isinstance(entry, dict)
        and "value" in entry
        and set(entry) <= _STEBBS_REFVALUE_KEYS
    )


def _wrapped_stebbs_value(value: object, ref: object = None) -> dict:
    wrapped = {"value": value}
    if ref is not None:
        wrapped["ref"] = ref
    return wrapped


def _decompose_stebbs_master_for_phase_a(
    entry: object,
) -> Optional[tuple[dict, dict]]:
    """Split legacy ``stebbs`` 0/1/2 into nested enabled/parameters values."""
    try:
        entry = coerce_nested_to_flat("stebbs", entry)
    except (TypeError, ValueError):
        return None

    ref = entry.get("ref") if isinstance(entry, dict) else None
    raw = (
        entry.get("value")
        if isinstance(entry, dict) and "value" in entry
        else entry
    )

    if isinstance(raw, bool):
        code = int(raw)
    elif isinstance(raw, int):
        code = raw
    elif isinstance(raw, float) and raw.is_integer():
        code = int(raw)
    else:
        return None

    if code == 0:
        return _wrapped_stebbs_value(False, ref), _wrapped_stebbs_value(1)
    if code == 1:
        return _wrapped_stebbs_value(True, ref), _wrapped_stebbs_value(1)
    if code == 2:
        return _wrapped_stebbs_value(True, ref), _wrapped_stebbs_value(2)
    return None


def _set_if_missing_or_nullish(target: dict, key: str, value: object) -> bool:
    """Set ``target[key]`` only when absent or carrying a null placeholder."""
    if key not in target or _is_nullish_tree(target.get(key)):
        target[key] = value
        return True
    return False


def _normalise_model_physics_stebbs(
    config_data: object,
) -> tuple[object, list[tuple[str, str]]]:
    """Fold legacy flat STEBBS physics switches before Phase A comparison.

    Phase A writes the user-facing updated YAML from parsed data. Mirror the
    runtime STEBBS fold here so old flat siblings are migrated into the nested
    ``model.physics.stebbs`` block instead of being reported as extras while
    null nested placeholders are inserted.
    """
    if not isinstance(config_data, dict):
        return config_data, []

    model = config_data.get("model")
    if not isinstance(model, dict):
        return dict(config_data), []
    physics = model.get("physics")
    if not isinstance(physics, dict):
        return dict(config_data), []

    normalised = dict(config_data)
    normalised_model = dict(model)
    physics = deepcopy(physics)
    normalised_model["physics"] = physics
    normalised["model"] = normalised_model

    replacements: list[tuple[str, str]] = []
    existing = physics.get("stebbs")
    flat_stebbs_keys_present = [
        key for key in STEBBS_PHYSICS_LEAF_RENAMES if key in physics
    ]
    nested_already = (
        isinstance(existing, dict)
        and not _is_stebbs_master_scalar(existing)
        and any(key in existing for key in _STEBBS_NESTED_KEYS)
    )

    stebbs_block: dict = (
        dict(existing) if isinstance(existing, dict) and nested_already else {}
    )

    if isinstance(existing, dict) and "value" in existing:
        decomposed = _decompose_stebbs_master_for_phase_a(existing)
        if decomposed is not None:
            enabled, parameters = decomposed
            stebbs_block.pop("value", None)
            # A RefValue-style ``ref`` belongs to the legacy master toggle and
            # is carried onto ``enabled`` by ``_decompose_stebbs_master...``.
            stebbs_block.pop("ref", None)
            _set_if_missing_or_nullish(stebbs_block, "enabled", enabled)
            _set_if_missing_or_nullish(stebbs_block, "parameters", parameters)
            replacements.append(("stebbs.value", "stebbs.enabled/parameters"))
        elif nested_already and _is_nullish_tree(existing.get("value")):
            stebbs_block.pop("value", None)
            stebbs_block.pop("ref", None)
            replacements.append(("stebbs.value", "stebbs.enabled/parameters"))
        elif (
            flat_stebbs_keys_present
            and not nested_already
            and not _is_nullish_tree(existing)
        ):
            stebbs_block = dict(existing)
    elif "stebbs" in physics and not nested_already:
        decomposed = _decompose_stebbs_master_for_phase_a(existing)
        if decomposed is not None:
            enabled, parameters = decomposed
            stebbs_block["enabled"] = enabled
            stebbs_block["parameters"] = parameters
            replacements.append(("stebbs", "stebbs.enabled/parameters"))
        elif flat_stebbs_keys_present:
            if isinstance(existing, dict):
                if not _is_nullish_tree(existing):
                    stebbs_block = dict(existing)
            elif existing is not None:
                stebbs_block = {"value": existing}

    for public_key, canonical_key in STEBBS_PUBLIC_KEY_ALIASES.items():
        # The public spelling (``stebbs.parameter_source``) is current, not
        # legacy: keep it as the user wrote it, as Phase A already does for
        # ``leaf_area_index`` and ``snow``. The comparison sees it folded
        # through ``flatten_physics_in_config``. Fold here only when a legacy
        # switch above has already written the internal key, so the two
        # spellings never both reach the updated YAML.
        if public_key not in stebbs_block or canonical_key not in stebbs_block:
            continue
        public_value = stebbs_block.pop(public_key)
        _set_if_missing_or_nullish(stebbs_block, canonical_key, public_value)
        replacements.append((f"stebbs.{public_key}", f"stebbs.{canonical_key}"))

    for old_key, nested_leaf in STEBBS_PHYSICS_LEAF_RENAMES.items():
        if old_key == nested_leaf or old_key not in stebbs_block:
            continue
        old_value = stebbs_block.pop(old_key)
        _set_if_missing_or_nullish(stebbs_block, nested_leaf, old_value)
        replacements.append((f"stebbs.{old_key}", f"stebbs.{nested_leaf}"))

    for flat_key, nested_leaf in STEBBS_PHYSICS_LEAF_RENAMES.items():
        if flat_key not in physics:
            continue
        flat_value = physics.pop(flat_key)
        _set_if_missing_or_nullish(stebbs_block, nested_leaf, flat_value)
        replacements.append((flat_key, f"stebbs.{nested_leaf}"))

    if stebbs_block:
        physics["stebbs"] = stebbs_block

    return normalised, replacements


def _pad_sparse_ten_minute_profiles_in_raw_config(config_data: object) -> object:
    """Fill missing canonical slots ``"1"``..``"144"`` with ``None`` in authored partial 10-min profiles.

    Preserves missing-slot handling for sparse 10-minute profiles so downstream
    ``ArchetypeProperties.from_df_state`` does not fall back to uniform defaults
    when a single slot is omitted. Leaves completely omitted, empty, or
    malformed-key profiles untouched so strict validation still rejects bad keys.
    """
    if not isinstance(config_data, dict):
        return config_data
    sites = config_data.get("sites")
    if not isinstance(sites, list):
        return config_data

    changed = False
    result = config_data
    for site_idx, site in enumerate(sites):
        if not isinstance(site, dict):
            continue
        props = site.get("properties")
        if not isinstance(props, dict):
            continue
        for section_name, _canonical, aliases in TEN_MINUTE_PROFILE_ALIAS_GROUPS:
            section = props.get(section_name)
            if not isinstance(section, dict):
                continue
            for field_name in aliases:
                profile = section.get(field_name)
                if not isinstance(profile, dict):
                    continue
                for day_type in ("working_day", "holiday"):
                    day_map = profile.get(day_type)
                    if not isinstance(day_map, dict) or not day_map or len(day_map) >= 144:
                        continue
                    try:
                        normalised = normalise_ten_minute_profile_mapping(day_map)
                    except ValueError:
                        continue
                    if len(normalised) >= 144:
                        continue
                    if not changed:
                        result = deepcopy(config_data)
                        changed = True
                    target_map = (
                        result["sites"][site_idx]["properties"][section_name][field_name][
                            day_type
                        ]
                    )
                    for step in range(1, 145):
                        key = str(step)
                        if key not in target_map:
                            target_map[key] = None
    return result


def _normalise_phase_a_compatibility(
    config_data: object,
) -> tuple[object, list[tuple[str, str]]]:
    """Apply compatibility folds Phase A must share with the runtime loader."""
    normalised, replacements = _normalise_model_control_subobjects(config_data)
    normalised, stebbs_replacements = _normalise_model_physics_stebbs(normalised)
    replacements.extend(stebbs_replacements)
    normalised, _ = normalise_hourly_profile_keys_in_raw_config(normalised)
    normalised, _ = normalise_ten_minute_profile_keys_in_raw_config(normalised)
    normalised = _pad_sparse_ten_minute_profiles_in_raw_config(normalised)
    normalised, _ = normalise_vertical_layer_optical_keys_in_raw_config(normalised)
    return normalised, replacements


def _strip_ref_blocks(obj):
    """
    Recursively transform the config tree for structural checks.

    This function processes the configuration tree to handle 'ref' sections and their keys
    according to the following rules:

    - 'ref' sections are allowed anywhere in the tree.
    - Inside a 'ref' section, keys listed in ALLOWED_REF_KEYS are ignored (not compared).
    - Any other key under 'ref' is kept so it can be flagged as extra.

    Parameters
    ----------
    obj : Any
        The configuration object (dict, list, or other) to process.

    Returns
    -------
    Any
        The processed configuration object with allowed 'ref' keys removed, 
        so they can pass structural checks against sample config.
    """
    if isinstance(obj, dict):
        new = {}
        for k, v in obj.items():
            if k == "ref":
                if isinstance(v, dict):
                    invalid = {}
                    for subk, subv in v.items():
                        if subk in ALLOWED_REF_KEYS:
                            continue
                        invalid[subk] = _strip_ref_blocks(subv)
                    if invalid:
                        new["ref"] = invalid
                else:
                    new["ref"] = _strip_ref_blocks(v)
            else:
                new[k] = _strip_ref_blocks(v)
        return new

    if isinstance(obj, list):
        return [_strip_ref_blocks(v) for v in obj]

    return obj



_YAML_MERGE_TAG = "tag:yaml.org,2002:merge"


def _mapping_key_nodes(node: yaml.MappingNode, _visiting=None) -> list:
    """Scalar key nodes of *node*, including keys merged in with ``<<``.

    Merge sources are followed transitively. A merge that refers back to a
    mapping already being expanded (``<<: *self``) is skipped rather than
    followed, so a self-referencing document cannot recurse without bound.
    """
    if _visiting is None:
        _visiting = set()
    if id(node) in _visiting:
        return []
    _visiting.add(id(node))
    keys = []
    for key_node, value_node in node.value:
        if key_node.tag == _YAML_MERGE_TAG:
            merged = (
                value_node.value
                if isinstance(value_node, yaml.SequenceNode)
                else [value_node]
            )
            for source in merged:
                if isinstance(source, yaml.MappingNode):
                    keys.extend(_mapping_key_nodes(source, _visiting))
        elif isinstance(key_node, yaml.ScalarNode):
            keys.append(key_node)
    _visiting.discard(id(node))
    return keys


def _rename_collision_lines(yaml_content: str) -> set:
    """Lines (0-based) of legacy keys whose current name is already present.

    Judged on the parsed YAML, so quoting, escapes and merged mappings are
    read as YAML reads them: a legacy key counts as colliding when its
    current name is a key of a mapping that holds the legacy key, either
    directly or through a ``<<`` merge. The legacy key's own line is
    marked even when it sits in a merge source, because the line renamer
    rewrites that source text. Returns an empty set when the text does not
    parse (the checks report that separately).
    """
    try:
        root = yaml.compose(yaml_content, Loader=yaml.SafeLoader)
    except yaml.YAMLError:
        return set()
    lines = set()
    seen = set()
    stack = [root]
    while stack:
        node = stack.pop()
        if node is None or id(node) in seen:
            continue
        seen.add(id(node))
        if isinstance(node, yaml.MappingNode):
            key_nodes = _mapping_key_nodes(node)
            names = {key_node.value for key_node in key_nodes}
            for key_node in key_nodes:
                new_key = RENAMED_PARAMS.get(key_node.value)
                if new_key is not None and new_key in names:
                    lines.add(key_node.start_mark.line)
            stack.extend(value_node for _, value_node in node.value)
        elif isinstance(node, yaml.SequenceNode):
            stack.extend(node.value)
    return lines


def handle_renamed_parameters(yaml_content: str, skip=()):
    lines = yaml_content.split("\n")
    replacements = []
    skip_set = frozenset(skip) if skip else ()
    # Both spellings in one mapping: leave the legacy line alone so the
    # document keeps the user's two values (the conflict itself is reported
    # by the checks) instead of gaining a duplicate key.
    collisions = _rename_collision_lines(yaml_content)
    for i, line in enumerate(lines):
        if ":" not in line:
            continue
        stripped = line.strip()
        old_key, sep, rest = stripped.partition(":")
        if not sep or old_key in skip_set:
            continue
        new_key = RENAMED_PARAMS.get(old_key)
        if new_key is not None:
            if i in collisions:
                continue
            indent = line[: len(line) - len(stripped)]
            value = rest.strip()
            lines[i] = (
                f'{indent}{new_key}: {value}  #RENAMED IN STANDARD - Found "{old_key}" and changed into "{new_key}"'
            )
            replacements.append((old_key, new_key))
    return "\n".join(lines), replacements


def handle_renamed_parameters_in_parsed_yaml(obj, skip=()):
    """Rename deprecated keys in parsed YAML structures where line matching misses."""
    replacements = []
    skip_set = frozenset(skip) if skip else ()

    def _walk(node):
        if isinstance(node, dict):
            if node and (node.keys() & RENAMED_PARAMS.keys()):
                for old_key, new_key in RENAMED_PARAMS.items():
                    if old_key in skip_set:
                        continue
                    if old_key in node and new_key not in node:
                        node[new_key] = node.pop(old_key)
                        replacements.append((old_key, new_key))
            for value in node.values():
                if isinstance(value, (dict, list)):
                    _walk(value)
        elif isinstance(node, list):
            for item in node:
                if isinstance(item, (dict, list)):
                    _walk(item)

    _walk(obj)
    return replacements


def detect_site_nlayer(site: object, default: int = 3) -> int:
    """Extract one site's ``nlayer`` (RefValue or bare), falling back to ``default``."""
    if not isinstance(site, dict):
        return default
    properties = site.get("properties")
    vertical_layers = (
        properties.get("vertical_layers") if isinstance(properties, dict) else None
    )
    if not isinstance(vertical_layers, dict):
        return default
    nlayer = vertical_layers.get("nlayer", {})
    nlayer_value = (
        nlayer.get("value", default) if isinstance(nlayer, dict) else nlayer
    )
    if nlayer_value is None:
        return default
    try:
        return int(nlayer_value)
    except Exception:
        return default


def detect_nlayer_from_yaml_data(user_data: object) -> int:
    """Extract ``nlayer`` of the first site from parsed user YAML, defaulting to 3.

    Each site may set its own ``nlayer``; ``validate_nlayer_dimensions`` with
    ``per_site=True`` reads them individually via ``detect_site_nlayer``.
    """
    if not isinstance(user_data, dict):
        return 3
    sites = user_data.get("sites")
    if not sites or not isinstance(sites, list):
        return 3
    return detect_site_nlayer(sites[0])


def _snapshot_forcing_user_data(raw_user_data: object) -> object:
    """Capture the unmutated ``model.control`` subtree for forcing checks."""
    if not isinstance(raw_user_data, dict):
        return raw_user_data
    if "model" not in raw_user_data:
        return {}
    raw_model = raw_user_data["model"]
    if not isinstance(raw_model, dict):
        return {"model": raw_model}
    snapshot = {}
    if "control" in raw_model:
        snapshot["control"] = deepcopy(raw_model["control"])
    return {"model": snapshot}


def is_physics_option(param_path):
    param_name = param_path.split(".")[-1]
    return "model.physics" in param_path and param_name in PHYSICS_OPTIONS


@lru_cache(maxsize=1)
def _cached_allowed_nested_sections() -> tuple[str, ...]:
    """Walk the ``SUEWSConfig`` model graph once to find extra-allowing child sections."""
    from ...core.config import SUEWSConfig

    visited: set[type] = set()
    allowed: set[str] = set()

    def _walk(model_cls) -> None:
        if model_cls is None or model_cls in visited:
            return
        visited.add(model_cls)
        config = getattr(model_cls, "model_config", None)
        extra_setting = (
            config.get("extra")
            if isinstance(config, dict)
            else getattr(config, "extra", None)
        )
        for field_name, field_info in getattr(model_cls, "model_fields", {}).items():
            nested_model = _extract_nested_model_type(field_info.annotation)
            if nested_model is not None:
                if extra_setting == "forbid" and _allows_extra_parameters(nested_model):
                    allowed.add(field_name)
                _walk(nested_model)

    _walk(SUEWSConfig)
    return tuple(sorted(allowed))


def get_allowed_nested_sections_in_properties():
    """Return sorted nested BaseModel field names inside extra-forbidding models
    that themselves permit extra parameters.
    """
    return list(_cached_allowed_nested_sections())


def _extract_nested_model_type(annotation):
    """Extract the nested BaseModel type from a field annotation."""
    from pydantic import BaseModel
    from typing import get_origin, get_args
    import types

    # Handle direct BaseModel subclasses
    if isinstance(annotation, type) and issubclass(annotation, BaseModel):
        return annotation

    # Handle generic types like Dict, List, Union, Optional
    origin = get_origin(annotation)
    if origin is not None:
        args = get_args(annotation)
        for arg in args:
            if isinstance(arg, type) and issubclass(arg, BaseModel):
                return arg
            # Handle nested generic types
            nested = _extract_nested_model_type(arg)
            if nested:
                return nested

    # Handle special cases like ForwardRef
    if hasattr(annotation, "__forward_arg__"):
        # This is a forward reference, we can't easily resolve it here
        return None

    return None


def _allows_extra_parameters(model_class):
    """Check if a model class allows extra parameters."""
    if not hasattr(model_class, "model_config"):
        return True  # Default Pydantic behavior allows extra parameters

    config = model_class.model_config
    # Handle both ConfigDict and dict cases
    if isinstance(config, dict):
        extra_setting = config.get("extra", None)
    else:
        extra_setting = getattr(config, "extra", None)
    return extra_setting != "forbid"


def is_path_in_forbidden_location(field_path: str) -> bool:
    """Check if field path is in a location that forbids extra parameters."""
    # Check if path contains properties under sites
    if "properties" in field_path and "sites" in field_path:
        # Make sure it's directly under properties, not in a nested allowed section
        path_parts = field_path.split(".")

        try:
            properties_index = path_parts.index("properties")
            if properties_index + 1 < len(path_parts):
                next_part = path_parts[properties_index + 1]
                allowed_nested_sections = get_allowed_nested_sections_in_properties()
                if next_part in allowed_nested_sections:
                    return False
            return True
        except ValueError:
            pass

    return False


_UNDECLARED = object()


def _declared_schema_model(param_path: str):
    """Resolve ``param_path`` against the data model.

    Returns the nested model class of the declared field (``None`` for a leaf
    or non-model field), or ``_UNDECLARED`` if any part is not a declared
    field.
    """
    from ...core.config import SUEWSConfig

    model = SUEWSConfig
    for part in param_path.split("."):
        name = re.sub(r"\[\d+\]$", "", part)
        fields = getattr(model, "model_fields", None)
        if not name or fields is None or name not in fields:
            return _UNDECLARED
        model = _extract_nested_model_type(fields[name].annotation)
    return model


def is_declared_schema_field(param_path: str) -> bool:
    """Whether ``param_path`` names a field declared by the current data model.

    The standard YAML is the sample configuration, which omits optional
    fields (for example ``soil_observation`` or ``soil_field_capacity``). A
    declared field is part of the schema and must not be reported as an extra
    parameter merely because the sample does not set it.
    """
    return _declared_schema_model(param_path) is not _UNDECLARED


def _undeclared_schema_paths(value, model, path: str) -> list:
    """Paths inside a user mapping/list that the Pydantic data model does not declare.

    Walks a user subtree against the declared model rather than ``sample_config.yml``,
    so a valid optional block is accepted while a misspelt child in it is
    still reported. Leaves and non-model fields are not descended into.
    """
    if isinstance(value, list):
        paths = []
        for index, item in enumerate(value):
            paths.extend(_undeclared_schema_paths(item, model, f"{path}[{index}]"))
        return paths
    fields = getattr(model, "model_fields", None)
    if not isinstance(value, dict) or fields is None:
        return []
    paths = []
    for key, child in value.items():
        child_path = f"{path}.{key}" if path else str(key)
        if key not in fields:
            paths.append(child_path)
        else:
            paths.extend(
                _undeclared_schema_paths(
                    child, _extract_nested_model_type(fields[key].annotation), child_path
                )
            )
    return paths


# Optional fields declared with ``default=None`` on ``SUEWSConfig`` that are
# mode-gated or diagnostic-only and must not be reported as omitted when absent.
_SCHEMA_SKIP_OPTIONAL_FIELDS = frozenset(
    {
        "kdownzen",
        "soil_observation",
        "soil_field_capacity",
        "soil_density",
    }
)

# Structural root containers that Phase A flags when absent from an empty or
# incomplete top-level YAML document (even though Pydantic supplies factories).
_REQUIRED_STRUCTURAL_ROOT_KEYS = frozenset({"model", "sites"})


def _is_refvalue_model(model_cls) -> bool:
    """Return True when *model_cls* is ``RefValue`` or a parametrised ``RefValue[T]``."""
    if model_cls is None:
        return False
    name = getattr(model_cls, "__name__", "")
    fields = getattr(model_cls, "model_fields", None)
    return name.startswith("RefValue") or (
        fields is not None and set(fields.keys()) == {"value", "ref"}
    )


def _field_has_non_none_default(field_info) -> bool:
    """Return True when *field_info* resolves to a non-None default value."""
    import inspect

    from pydantic_core import PydanticUndefined

    from ...core.type import RefValue

    if field_info.is_required():
        return False
    if field_info.default is not PydanticUndefined:
        val = field_info.default
    elif callable(field_info.default_factory):
        factory = field_info.default_factory
        try:
            sig = inspect.signature(factory)
            needs_args = any(
                param.default is inspect.Parameter.empty
                and param.kind
                in (
                    inspect.Parameter.POSITIONAL_ONLY,
                    inspect.Parameter.POSITIONAL_OR_KEYWORD,
                    inspect.Parameter.KEYWORD_ONLY,
                )
                for param in sig.parameters.values()
            )
        except (TypeError, ValueError):
            needs_args = False
        if needs_args:
            return False
        val = factory()
    else:
        return False
    if isinstance(val, RefValue):
        return val.value is not None
    return val is not None


def _critical_physics_placeholder(field_info):
    """Build the null placeholder structure written for a missing critical physics key."""
    nested = _extract_nested_model_type(field_info.annotation)
    if _is_refvalue_model(nested):
        return {"value": None}
    return None


def find_extra_parameters_from_schema(user_data, *, _normalised: bool = False) -> list:
    """Find parameters present in *user_data* that are undeclared in ``SUEWSConfig``."""
    from ...core.config import SUEWSConfig

    if not _normalised:
        user_data = deepcopy(user_data)
        user_data = _strip_ref_blocks(user_data)
        user_data, _ = _normalise_phase_a_compatibility(user_data)
        flatten_physics_in_config(user_data)
    if not isinstance(user_data, dict):
        return []
    return _undeclared_schema_paths(user_data, SUEWSConfig, "")


def _safe_resolve_selector(resolver, value, *, default=None):
    """Invoke a physics selector resolver safely, mapping malformed/overflowing scalars to *default*."""
    try:
        return resolver(value)
    except (OverflowError, TypeError, ValueError):
        return default


def _resolve_phase_a_physics_context(user_data: object) -> dict:
    """Resolve scheme-activity flags from ``model.physics`` for Phase A gating."""
    physics = (
        user_data.get("model", {}).get("physics")
        if isinstance(user_data, dict) and isinstance(user_data.get("model"), dict)
        else None
    )
    if not isinstance(physics, dict):
        physics = {}
    sh_code = _safe_resolve_selector(resolve_storage_heat_code, physics)
    ehc_coupling_code = _safe_resolve_selector(resolve_ehc_coupling_code, physics)
    nrad_code = _safe_resolve_selector(resolve_net_radiation_code, physics)
    em_code = _safe_resolve_selector(resolve_emissions_code, physics)
    mom_code = _safe_resolve_selector(resolve_roughness_mom_code, physics)
    rsl_code = _safe_resolve_selector(resolve_rsl_code, physics)
    snow_code = _safe_resolve_selector(resolve_snow_use_code, physics.get("snow_use"))
    smd_code = _safe_resolve_selector(
        resolve_soil_moisture_code, physics.get("soil_moisture")
    )
    stebbs_code = _safe_resolve_selector(resolve_stebbs_method_code, physics)
    shared_stebbs_temps = _safe_resolve_selector(
        resolve_stebbs_shared_temp_fields, physics, default=frozenset()
    )
    sites = user_data.get("sites") if isinstance(user_data, dict) else None
    return {
        "physics": physics,
        "sh_code": sh_code,
        "ehc_coupling_code": ehc_coupling_code,
        "nrad_code": nrad_code,
        "em_code": em_code,
        "mom_code": mom_code,
        "rsl_code": rsl_code,
        "snow_code": snow_code,
        "smd_code": smd_code,
        "stebbs_code": stebbs_code,
        "shared_stebbs_temps": shared_stebbs_temps,
        "ohm_active": is_ohm_active_for_storage_heat(sh_code),
        "spartacus_active": is_spartacus_active_for_net_radiation(nrad_code),
        "vl_active": is_vertical_layers_active(sh_code, nrad_code),
        "roughness_in_active": is_roughness_in_active(mom_code, rsl_code),
        "lambda_c_active": is_lambda_c_active(sh_code),
        "bioco2_active": is_biogenic_co2_active(em_code),
        "narp_active": is_narp_trans_site_active(nrad_code),
        "sites": sites if isinstance(sites, list) else [],
    }


def _surface_thermal_layer_contract(
    sh_code: int | None, surface_type: str
) -> tuple[bool, bool]:
    """Mirror ``SUEWSConfig._surface_thermal_layer_contract(sh_code, surface_type)``."""
    if (
        sh_code is None
        or sh_code in (5, 6)
        or (sh_code == 7 and surface_type != "bldgs")
        or (sh_code == 8 and surface_type == "bldgs")
    ):
        return (True, True)
    if (sh_code == 7 and surface_type == "bldgs") or (
        sh_code == 8 and surface_type != "bldgs"
    ):
        return (False, False)
    return (False, True)


def _vertical_layers_active_in_phase_a(user_data: object) -> bool:
    """Return True when ``vertical_layers`` dimension/limit checks apply in Phase A.

    Partial site-only mappings that omit ``model.physics`` altogether default to
    active so standalone unit calls to :func:`validate_nlayer_dimensions` and
    :func:`validate_nlayer_limit` keep checking their sites; full configs with
    ``model.physics`` honour ``is_vertical_layers_active`` (gh#2363).
    """
    if not isinstance(user_data, dict):
        return True
    model = user_data.get("model")
    physics = model.get("physics") if isinstance(model, dict) else None
    if not isinstance(physics, dict) or not physics:
        return True
    return _resolve_phase_a_physics_context(user_data)["vl_active"]


def _spartacus_active_in_phase_a(user_data: object) -> bool:
    """Return True when SPARTACUS-only ``vertical_layers`` arrays apply in Phase A.

    Partial site-only mappings without ``model.physics`` default to active for
    standalone unit calls; full configs follow ``is_spartacus_active_for_net_radiation``
    so EHC-only configs (``storage_heat == 5`` with non-SPARTACUS radiation) gate
    only geometry arrays (``height``, ``building_frac``, ``building_scale``) and
    skip unused vegetation/facet arrays (gh#2363).
    """
    if not isinstance(user_data, dict):
        return True
    model = user_data.get("model")
    physics = model.get("physics") if isinstance(model, dict) else None
    if not isinstance(physics, dict) or not physics:
        return True
    return _resolve_phase_a_physics_context(user_data)["spartacus_active"]


# Lists of models indexed by layer: the model reads positions below the
# site's ``nlayer`` only (a known limit of the read conditions, which carry no
# index bound), so the pre-check asks only about those positions.
_NLAYER_MODEL_LIST_RE = re.compile(
    r"^sites\[(\d+)\]\.(?:properties\.vertical_layers|initial_states)\.(?:roofs|walls)$"
)
_NO_DEFAULT = object()


def _schema_default(owner, name: str) -> object:
    """Return the value the model fills in for an omitted field, or ``_NO_DEFAULT``."""
    from pydantic_core import PydanticUndefined  # ruff: ignore[import-outside-top-level]

    from ...core.type import RefValue  # ruff: ignore[import-outside-top-level]

    info = owner.model_fields[name]
    if info.default is not PydanticUndefined:
        value = info.default
    elif info.default_factory is not None:
        try:
            value = info.default_factory()
        except TypeError:
            return _NO_DEFAULT
    else:
        return _NO_DEFAULT
    if isinstance(value, RefValue):
        value = value.value
    return _NO_DEFAULT if value is None else value


def _fill_default(node: object, segments: list[str], default: object) -> object:
    """Return *node* with *default* set at *segments* where the key is absent.

    Containers on the way are copied, never changed in place; an absent
    container is created, as the model builds an omitted block from its
    defaults. A value that is present (null and malformed values included) is
    left as it is, and so is a block written as a scalar.
    """
    head, rest = segments[0], segments[1:]
    if head == "*":
        if not isinstance(node, list):
            return node
        return [_fill_default(item, rest, default) for item in node]
    if not isinstance(node, dict):
        return node
    out = dict(node)
    if not rest:
        out.setdefault(head, default)
        return out
    if head not in out:
        out[head] = {}
    elif _is_value_wrapper(out[head]):
        # A scalar where a block belongs (a legacy ``stebbs: {value: 99}``
        # the normaliser could not read) is malformed: filling a default
        # into it would answer a switch the document never gave.
        return node
    out[head] = _fill_default(out[head], rest, default)
    return out


def _is_value_wrapper(node: object) -> bool:
    """Return True when *node* is a ``{"value": ...}`` scalar wrapper."""
    return isinstance(node, dict) and "value" in node and set(node) <= {"value", "ref"}


def _phase_a_read_view(user_data: object) -> object:
    """Return *user_data* as the model would see its read-condition sources.

    Every source a read condition depends on (a physics switch, a land-cover
    fraction, an irrigation day) that the document omits takes the value the
    model fills in for it, so an omitted switch is answered as its default and
    not as unknown. A source the document gives in a spelling the model
    accepts but the read conditions do not compare as such (``0`` for
    ``false``, ``"0.0"`` for ``0.0``) is first read as the model reads it.
    Nothing else is filled in, and *user_data* is not changed.
    """
    from ...core.config import SUEWSConfig  # ruff: ignore[import-outside-top-level]
    from ..read_conditions import (  # ruff: ignore[import-outside-top-level]
        _leaf_kind,
        _schema_leaf,
        compile_activation_graph,
    )

    graph = compile_activation_graph()
    view = user_data
    for source in sorted(graph.sources):
        node = graph.nodes[source]
        segments = source.split(".")
        kind, _ = _leaf_kind(_schema_leaf(SUEWSConfig, source))

        def convert(value, kind=kind, node=node):
            return _source_as_model_reads(kind, node.owner, node.name, value)

        view = _coerce_present(view, segments, convert)
        default = _schema_default(node.owner, node.name)
        if default is not _NO_DEFAULT:
            view = _fill_default(view, segments, default)
    return view


def _source_as_model_reads(kind: str, owner: type, name: str, value: object) -> object:
    """Return a source value in the type the model gives it, or None.

    The model accepts spellings the read conditions do not compare as such:
    ``stebbs.enabled`` written as ``0`` or ``"true"``, an irrigation day
    written as ``false`` or ``"0.0"``, a fraction written as ``"0.0"``. They
    are read here as the model reads them: ``stebbs.enabled`` and land-cover
    fractions with the converters the model's own checks use (which refuse a
    boolean fraction), any other number with the field's own type. Switch
    names and codes need nothing: the read conditions resolve them
    themselves. None leaves the value as written, so a malformed one still
    answers unknown.
    """
    from ...core.type import resolve_stebbs_enabled_bool  # ruff: ignore[import-outside-top-level]
    from ..rules.hard_invariants import coerce_land_cover_fraction  # ruff: ignore[import-outside-top-level]

    if kind == "bool":
        # ``model.physics.stebbs.enabled`` is the one boolean source.
        return resolve_stebbs_enabled_bool(value)
    if kind != "number":
        return None
    if name == "sfr":
        return coerce_land_cover_fraction(value)
    return _as_field_type(owner, name, value)


def _as_field_type(owner: type, name: str, value: object) -> object:
    """Return *value* parsed by the type of field *name* on *owner*, or None.

    The field's own annotation and bounds decide, so this answers what the
    model would hold; a value the model refuses gives None.
    """
    from pydantic import ValidationError  # ruff: ignore[import-outside-top-level]

    from ...core.type import RefValue  # ruff: ignore[import-outside-top-level]

    try:
        parsed = _field_adapter(owner, name).validate_python(value)
    except ValidationError:
        return None
    return parsed.value if isinstance(parsed, RefValue) else parsed


@cache
def _field_adapter(owner: type, name: str):
    from pydantic import TypeAdapter  # ruff: ignore[import-outside-top-level]

    info = owner.model_fields[name]
    if not info.metadata:
        return TypeAdapter(info.annotation)
    return TypeAdapter(Annotated[info.annotation, *info.metadata])


def _coerce_present(node: object, segments: list[str], convert) -> object:
    """Return *node* with the value present at *segments* in the model's type.

    Copy-on-write, as :func:`_fill_default`; an absent value stays absent and a
    value that cannot be converted stays as written.
    """
    head, rest = segments[0], segments[1:]
    if head == "*":
        if not isinstance(node, list):
            return node
        return [_coerce_present(item, rest, convert) for item in node]
    if not isinstance(node, dict) or head not in node:
        return node
    child = node[head]
    if rest:
        new_child = _coerce_present(child, rest, convert)
    elif isinstance(child, dict) and "value" in child:
        value = convert(child["value"])
        new_child = child if value is None else {**child, "value": value}
    else:
        value = convert(child)
        new_child = child if value is None else value
    if new_child is child:
        return node
    return {**node, head: new_child}


def _phase_a_field_unread(view: object, full_path: str) -> bool:
    """Return True when the schema says the model does not read *full_path*.

    *view* is the document from :func:`_phase_a_read_view`. Only a definite
    "not read" skips a field: when a switch it depends on is malformed, the
    answer is unknown and the field is treated as read.
    """
    from ..read_conditions import compile_activation_graph, pattern_of  # ruff: ignore[import-outside-top-level]

    graph = compile_activation_graph()
    if pattern_of(full_path) not in graph.nodes:
        return False  # not a field position (a ``value`` leaf, an unknown key)
    return graph.is_read(view, full_path) is False


def _read_positions(full_path: str, user_data: object, length: int) -> int:
    """Return how many leading positions of the list at *full_path* the model reads."""
    match = _NLAYER_MODEL_LIST_RE.match(full_path)
    if not match or not isinstance(user_data, dict):
        return length
    sites = user_data.get("sites")
    idx = int(match.group(1))
    if not isinstance(sites, list) or idx >= len(sites):
        return length
    nlayer = _site_nlayer_as_model_reads(sites[idx])
    return length if nlayer is None else min(length, nlayer)


def _site_nlayer_as_model_reads(site: object) -> int | None:
    """Return the ``nlayer`` the model gives *site*, or None when it refuses it.

    An omitted count takes the model's default. A count the model refuses
    (``2.5``, ``0``, ``-1``, null) gives None, so no position is skipped on
    its account and the refusal is reported where it is checked.
    """
    from ...core.surface import VerticalLayers  # ruff: ignore[import-outside-top-level]

    properties = site.get("properties") if isinstance(site, dict) else None
    layers = properties.get("vertical_layers") if isinstance(properties, dict) else None
    if not isinstance(layers, dict) or "nlayer" not in layers:
        return _schema_default(VerticalLayers, "nlayer")
    return _as_field_type(VerticalLayers, "nlayer", layers["nlayer"])


def find_missing_parameters_from_schema(
    user_data, *, _normalised: bool = False
) -> list:
    """Find missing critical physics and non-defaulted optional fields via ``SUEWSConfig``.

    Replaces template-diffing against ``sample_config.yml`` with direct Pydantic
    schema introspection so Phase A never relies on the sample fixture as a
    schema oracle. Inactive physical-scheme parameters are skipped across all
    profiles (gh#2363).
    """
    from ...core.config import SUEWSConfig
    from ..required_fields import WATER_DISTRIBUTION_REQUIRED

    if not _normalised:
        user_data = deepcopy(user_data)
        user_data = _strip_ref_blocks(user_data)
        user_data, _ = _normalise_phase_a_compatibility(user_data)
        flatten_physics_in_config(user_data)

    if not isinstance(user_data, dict):
        return [
            ("model", None, False),
            ("sites", None, False),
        ]

    read_view = _phase_a_read_view(user_data)
    missing: list = []

    def _walk(node: dict, model_cls, path: str) -> None:
        if model_cls is None or _is_refvalue_model(model_cls):
            return
        fields = getattr(model_cls, "model_fields", None)
        if not fields:
            return
        for field_name, field_info in fields.items():
            if field_name.startswith("_") or field_name == "ref":
                continue
            full_path = f"{path}.{field_name}" if path else field_name
            if _is_default_backed_control_path(full_path):
                continue
            if _phase_a_field_unread(read_view, full_path):
                continue
            is_physics = is_physics_option(full_path)
            if not is_physics and (
                field_name in NULL_REJECTED_FIELDS
                or field_name in _SCHEMA_SKIP_OPTIONAL_FIELDS
            ):
                continue
            # Water surface has no waterdist; per-surface waterdist omits
            # structurally inapplicable destinations (e.g. paved -> paved).
            if not is_physics and field_name == "waterdist" and path.endswith(".water"):
                continue
            if not is_physics and path.endswith(".waterdist"):
                surface_name = path.rsplit(".", 2)[-2]
                allowed_dests = WATER_DISTRIBUTION_REQUIRED.get(surface_name)
                if allowed_dests is not None and field_name not in allowed_dests:
                    continue

            nested_model = _extract_nested_model_type(field_info.annotation)
            nested_is_model = nested_model is not None and not _is_refvalue_model(
                nested_model
            )

            if field_name not in node:
                if full_path == "model" and nested_is_model:
                    missing.append((full_path, None, False))
                    _walk({}, nested_model, full_path)
                    continue
                if (
                    full_path in ("model.physics", "model.physics.stebbs")
                    and nested_is_model
                ):
                    # The model builds an omitted block from its defaults, so
                    # each field in it is judged on its own: the STEBBS block
                    # is reported only through a field it holds that is read.
                    _walk({}, nested_model, full_path)
                    continue
                is_structural_root = (
                    path == "" and field_name in _REQUIRED_STRUCTURAL_ROOT_KEYS
                )
                if is_physics:
                    missing.append(
                        (
                            full_path,
                            _critical_physics_placeholder(field_info),
                            True,
                        )
                    )
                elif is_structural_root or not _field_has_non_none_default(field_info):
                    missing.append((full_path, None, False))
                continue

            child = node[field_name]
            if isinstance(child, list) and nested_is_model:
                read = _read_positions(full_path, user_data, len(child))
                for index, item in enumerate(child[:read]):
                    if isinstance(item, dict):
                        _walk(item, nested_model, f"{full_path}[{index}]")
            elif isinstance(child, dict) and nested_is_model:
                _walk(child, nested_model, full_path)

    _walk(user_data, SUEWSConfig, "")
    return missing


LEGACY_SOIL_SELECTORS = ("soil_moisture_deficit", "smdmethod", "smd_method")
LEGACY_SOIL_OBSERVATION_KEYS = ("depth", "smcap", "obs_sm_depth", "obs_sm_smcap")
LEGACY_OBSERVED_SOIL_MESSAGE = (
    "Legacy observed soil moisture: this YAML selects observed soil moisture "
    "the legacy way (soil_moisture_deficit/smdmethod with legacy "
    "soil_observation depth/smcap). It is not a rename: the YAML and its xsmd "
    "forcing must be converted together, and the converted YAML needs "
    "land_cover.<surface>.soil_field_capacity. The soil-moisture fields are "
    "left unchanged in the updated YAML."
)


def is_legacy_soil_path(param_path: str) -> bool:
    """Paths owned by the coordinated soil-moisture conversion."""
    parts = [re.sub(r"\[\d+\]$", "", part) for part in param_path.split(".")]
    if parts[-1] in LEGACY_SOIL_SELECTORS or parts[-1] == "soil_moisture":
        return "physics" in parts
    return (
        len(parts) >= 2
        and parts[-2] == "soil_observation"
        and parts[-1] in LEGACY_SOIL_OBSERVATION_KEYS
    )


def categorise_extra_parameters(extra_params: list) -> dict:
    """Categorise extra parameters into ACTION_NEEDED vs NO_ACTION_NEEDED based on locations."""
    categorised = {"ACTION_NEEDED": [], "NO_ACTION_NEEDED": []}

    for param_path in extra_params:
        if is_path_in_forbidden_location(param_path):
            categorised["ACTION_NEEDED"].append(param_path)
        else:
            categorised["NO_ACTION_NEEDED"].append(param_path)

    return categorised


def find_extra_parameters(
    user_data, standard_data, current_path="", *, _normalised: bool = False
):
    """Find parameters that exist in user data but not in standard data."""
    extra_params = []
    if current_path == "" and not _normalised:
        user_data, _ = _normalise_phase_a_compatibility(user_data)
        standard_data, _ = _normalise_phase_a_compatibility(standard_data)
        flatten_physics_in_config(user_data)
        flatten_physics_in_config(standard_data)

    if isinstance(user_data, dict) and isinstance(standard_data, dict):
        for key, user_value in user_data.items():
            full_path = f"{current_path}.{key}" if current_path else key
            if key not in standard_data:
                # The sample omits optional fields: a declared one is not extra,
                # but its contents are still checked against the data model.
                model = _declared_schema_model(full_path)
                if model is _UNDECLARED:
                    extra_params.append(full_path)
                else:
                    extra_params.extend(
                        _undeclared_schema_paths(user_value, model, full_path)
                    )
            elif isinstance(user_value, dict) and isinstance(
                standard_data.get(key), dict
            ):
                nested_extra = find_extra_parameters(
                    user_value, standard_data[key], full_path
                )
                extra_params.extend(nested_extra)
            elif isinstance(user_value, list) and isinstance(
                standard_data.get(key), list
            ):
                nested_extra = find_extra_parameters_in_lists(
                    user_value, standard_data[key], full_path
                )
                extra_params.extend(nested_extra)
    elif isinstance(user_data, list) and isinstance(standard_data, list):
        nested_extra = find_extra_parameters_in_lists(
            user_data, standard_data, current_path
        )
        extra_params.extend(nested_extra)
    return extra_params


_NO_STANDARD_ITEM = object()

# The sample config carries a single site, which is the template for every
# user site.
_SITES_LIST_PATH = "sites"

# Arrays whose length follows each site's nlayer, for any site index (bare or RefValue).
_NLAYER_DEPENDENT_ARRAY_RE = re.compile(
    r"^sites\[\d+\]\.(?:"
    r"properties\.vertical_layers\."
    r"(?:height|veg_frac|veg_scale|veg_ext|building_frac|building_scale)(?:\.value)?$"
    r"|properties\.vertical_layers\.(?:roofs|walls)(?:$|\.|\[)"
    r"|initial_states\.(?:roofs|walls)(?:$|\.|\[)"
    r")"
)


def _standard_list_item(standard_list, index, current_path):
    """Return the sample item a user list item is compared against.

    Items pair up by index, except that every user site is compared against
    the sample's single site template.
    """
    if index < len(standard_list):
        return standard_list[index]
    if current_path == _SITES_LIST_PATH and standard_list:
        return standard_list[0]
    return _NO_STANDARD_ITEM


def find_extra_parameters_in_lists(user_list, standard_list, current_path=""):
    """Find extra parameters in list structures."""
    extra_params = []
    for i, user_item in enumerate(user_list):
        item_path = f"{current_path}[{i}]" if current_path else f"[{i}]"
        standard_item = _standard_list_item(standard_list, i, current_path)
        if standard_item is not _NO_STANDARD_ITEM:
            # Compare with corresponding standard item
            nested_extra = find_extra_parameters(user_item, standard_item, item_path)
            extra_params.extend(nested_extra)
        # Note: We don't flag entire array items as "extra" if they exceed standard length
        # as this might be valid (user has more array items than standard)
    return extra_params


def _has_placeholder_leaves(value: object) -> bool:
    """Return True if a missing block has at least one non-null-rejected leaf."""
    if not isinstance(value, dict):
        return True
    for key, subval in value.items():
        if key in NULL_REJECTED_FIELDS:
            continue
        if isinstance(subval, dict):
            if _has_placeholder_leaves(subval):
                return True
        else:
            return True
    return False


def find_missing_parameters(
    user_data,
    standard_data,
    current_path="",
    *,
    _normalised: bool = False,
    _read_view: object = None,
):
    missing_params = []
    if current_path == "" and not _normalised:
        user_data, _ = _normalise_phase_a_compatibility(user_data)
        standard_data, _ = _normalise_phase_a_compatibility(standard_data)
        flatten_physics_in_config(user_data)
        flatten_physics_in_config(standard_data)
    if current_path == "" and _read_view is None and isinstance(user_data, dict):
        _read_view = _phase_a_read_view(user_data)

    if isinstance(standard_data, dict):
        user_dict = user_data if isinstance(user_data, dict) else {}
        for key, standard_value in standard_data.items():
            full_path = f"{current_path}.{key}" if current_path else key
            if _is_default_backed_control_path(full_path):
                continue
            if _read_view is not None and _phase_a_field_unread(_read_view, full_path):
                continue
            is_physics = is_physics_option(full_path)
            # Omitting a defaulted null-rejecting field gives its model default,
            # so it is not missing and a null placeholder would fail Phase C
            # (gh#2001, gh#2087). Critical physics options remain reported.
            if not is_physics and key in NULL_REJECTED_FIELDS:
                continue
            if key not in user_dict:
                if (
                    not is_physics
                    and isinstance(standard_value, dict)
                    and not _has_placeholder_leaves(standard_value)
                ):
                    continue
                missing_params.append((full_path, standard_value, is_physics))
            elif isinstance(standard_value, dict) and isinstance(
                user_dict.get(key), dict
            ):
                if (
                    key in {"ie_start", "ie_end", "startdls", "enddls"}
                    and "value" not in user_dict[key]
                    and all(k == "ref" for k in user_dict[key])
                ):
                    continue
                nested_missing = find_missing_parameters(
                    user_dict[key],
                    standard_value,
                    full_path,
                    _read_view=_read_view,
                )
                missing_params.extend(nested_missing)
            elif isinstance(standard_value, list) and isinstance(
                user_dict.get(key), list
            ):
                nested_missing = find_missing_parameters_in_lists(
                    user_dict[key],
                    standard_value,
                    full_path,
                    _read_view=_read_view,
                )
                missing_params.extend(nested_missing)
    elif isinstance(standard_data, list):
        user_list = user_data if isinstance(user_data, list) else []
        nested_missing = find_missing_parameters_in_lists(
            user_list, standard_data, current_path, _read_view=_read_view
        )
        missing_params.extend(nested_missing)
    return missing_params


def find_missing_parameters_in_lists(
    user_list, standard_list, current_path="", *, _read_view: object = None
):
    missing_params = []

    # Arrays whose length follows the user's nlayer: compare only elements
    # present in both, never the lengths (any site index).
    if _NLAYER_DEPENDENT_ARRAY_RE.match(current_path):
        read = _read_positions(current_path, _read_view, len(user_list))
        for i, standard_item in enumerate(standard_list):
            if i < read:
                item_path = f"{current_path}[{i}]" if current_path else f"[{i}]"
                user_item = user_list[i]
                nested_missing = find_missing_parameters(
                    user_item,
                    standard_item,
                    item_path,
                    _read_view=_read_view,
                )
                missing_params.extend(nested_missing)
        return missing_params

    # For non-nlayer-dependent arrays, do normal comparison
    for i, standard_item in enumerate(standard_list):
        item_path = f"{current_path}[{i}]" if current_path else f"[{i}]"
        if i < len(user_list):
            user_item = user_list[i]
            nested_missing = find_missing_parameters(
                user_item, standard_item, item_path, _read_view=_read_view
            )
            missing_params.extend(nested_missing)
        else:
            if isinstance(standard_item, dict):
                flattened_missing = flatten_missing_dict(standard_item, item_path)
                missing_params.extend(flattened_missing)
            else:
                is_physics = is_physics_option(item_path)
                missing_params.append((item_path, standard_item, is_physics))

    # Sites beyond the sample's single site are checked against that template.
    for i in range(len(standard_list), len(user_list)):
        standard_item = _standard_list_item(standard_list, i, current_path)
        if standard_item is _NO_STANDARD_ITEM:
            break
        item_path = f"{current_path}[{i}]" if current_path else f"[{i}]"
        missing_params.extend(
            find_missing_parameters(
                user_list[i], standard_item, item_path, _read_view=_read_view
            )
        )
    return missing_params


def flatten_missing_dict(data, current_path=""):
    missing_params = []
    if isinstance(data, dict):
        for key, value in data.items():
            full_path = f"{current_path}.{key}" if current_path else key
            is_physics = is_physics_option(full_path)
            if not is_physics and key in NULL_REJECTED_FIELDS:
                continue
            if isinstance(value, dict):
                nested_missing = flatten_missing_dict(value, full_path)
                missing_params.extend(nested_missing)
            else:
                missing_params.append((full_path, value, is_physics))
    else:
        is_physics = is_physics_option(current_path)
        missing_params.append((current_path, data, is_physics))
    return missing_params


def find_section_position(lines, section_name, start_pos=0):
    """Find the position of a section in the YAML lines, starting from start_pos."""
    for i, line in enumerate(lines[start_pos:], start_pos):
        stripped = line.strip()
        if stripped == f"{section_name}:" or stripped.endswith(f":{section_name}:"):
            return i
    return None


def find_array_section_position(lines, array_name, array_index, start_pos=0):
    """Find the position of a specific array item, starting from start_pos."""
    array_section_start = None
    array_indent = None

    # Find the array section
    for i, line in enumerate(lines[start_pos:], start_pos):
        stripped = line.strip()
        if stripped == f"{array_name}:" or stripped.endswith(f":{array_name}:"):
            array_section_start = i
            array_indent = len(line) - len(line.lstrip())
            break

    if array_section_start is None:
        return None

    # Find the specific array item
    current_item = -1
    for i in range(array_section_start + 1, len(lines)):
        line = lines[i]
        if not line.strip():
            continue
        line_indent = len(line) - len(line.lstrip())

        if line.strip().startswith("-") and line_indent == array_indent and ":" in line:
            current_item += 1
            if current_item == array_index:
                return i

        elif (
            line_indent <= array_indent
            and line.strip()
            and not line.strip().startswith("-")
        ):
            break

    return None


def find_insertion_point(lines, path_parts):
    if len(path_parts) < 2:
        return None

    parent_section = path_parts[-2]

    if "[" in parent_section and "]" in parent_section:
        array_name = parent_section.split("[")[0]
        array_index = int(parent_section.split("[")[1].split("]")[0])
        return find_array_item_insertion_point(
            lines, path_parts, array_name, array_index
        )

    # Find the correct parent section by following the full path
    section_indent = None
    section_start = None
    current_position = 0

    # Navigate through the path parts to find the exact section
    for path_part in path_parts[:-2]:  # Exclude the parameter name and immediate parent
        if "[" in path_part and "]" in path_part:
            array_name = path_part.split("[")[0]
            array_index = int(path_part.split("[")[1].split("]")[0])
            current_position = find_array_section_position(
                lines, array_name, array_index, current_position
            )
        else:
            current_position = find_section_position(lines, path_part, current_position)

        if current_position is None:
            return None

    # Now find the immediate parent section from the current position
    for i, line in enumerate(lines[current_position:], current_position):
        stripped = line.strip()
        if stripped == f"{parent_section}:" or stripped.endswith(f":{parent_section}:"):
            section_indent = len(line) - len(line.lstrip())
            section_start = i
            break
    if section_start is None:
        return None
    child_indent = section_indent + 2
    last_parameter_end = section_start

    for i in range(section_start + 1, len(lines)):
        line = lines[i]
        if not line.strip():
            continue
        line_indent = len(line) - len(line.lstrip())

        if line_indent <= section_indent and line.strip():
            break

        if line_indent == child_indent and not line.strip().startswith("#"):
            last_parameter_end = i

            for j in range(i + 1, len(lines)):
                next_line = lines[j]
                if not next_line.strip():
                    continue
                next_indent = len(next_line) - len(next_line.lstrip())

                if next_indent <= child_indent and next_line.strip():
                    if next_indent == child_indent and not next_line.strip().startswith(
                        "#"
                    ):
                        break
                    elif next_indent <= section_indent:
                        break
                else:
                    last_parameter_end = j

    return last_parameter_end + 1


def find_array_item_insertion_point(lines, path_parts, array_name, array_index):
    """Find insertion point for a parameter within a specific array item."""
    array_section_start = None
    for i, line in enumerate(lines):
        stripped = line.strip()
        if stripped == f"{array_name}:" or stripped.endswith(f":{array_name}:"):
            array_section_start = i
            array_indent = len(line) - len(line.lstrip())
            break

    if array_section_start is None:
        return None

    current_item = -1
    item_start = None
    item_indent = None

    for i in range(array_section_start + 1, len(lines)):
        line = lines[i]
        if not line.strip():
            continue
        line_indent = len(line) - len(line.lstrip())

        if line.strip().startswith("-") and line_indent == array_indent and ":" in line:
            current_item += 1
            if current_item == array_index:
                item_start = i
                item_indent = line_indent
                break

        elif (
            line_indent <= array_indent
            and line.strip()
            and not line.strip().startswith("-")
        ):
            break

    if item_start is None:
        return None

    last_parameter_end = item_start
    for i in range(item_start + 1, len(lines)):
        line = lines[i]
        if not line.strip():
            continue
        line_indent = len(line) - len(line.lstrip())

        if line_indent <= item_indent and line.strip():
            if line.strip().startswith("-") or line_indent <= array_indent:
                break

        if line_indent > item_indent:
            last_parameter_end = i

    return last_parameter_end + 1


def get_section_indent(lines, position, target_indent_level=None):
    if target_indent_level is not None:
        return " " * target_indent_level

    for i in range(position - 1, -1, -1):
        line = lines[i]
        if line.strip() and not line.strip().startswith("#"):
            return line[: len(line) - len(line.lstrip())]
    return ""


def calculate_array_item_indent(lines, insert_position, array_name):
    """Calculate the correct indentation for a parameter within an array item."""
    for i in range(insert_position - 1, -1, -1):
        line = lines[i]
        if "#wetthresh:" in line:
            return line[: len(line) - len(line.lstrip())]

    for i in range(insert_position - 1, -1, -1):
        line = lines[i]
        stripped = line.strip()

        if not stripped or stripped.startswith("#"):
            continue

        if stripped.startswith("-"):
            continue

        line_indent = len(line) - len(line.lstrip())

        if stripped.endswith(":") and not stripped.startswith("value:"):
            for j in range(i + 1, min(len(lines), i + 5)):
                if (
                    j < len(lines)
                    and lines[j].strip()
                    and not lines[j].strip().startswith("#")
                ):
                    next_indent = len(lines[j]) - len(lines[j].lstrip())
                    if next_indent > line_indent:
                        return " " * line_indent
                    break

    for i, line in enumerate(lines):
        stripped = line.strip()
        if stripped == f"{array_name}:" or stripped.endswith(f":{array_name}:"):
            array_indent = len(line) - len(line.lstrip())
            return " " * (array_indent + 2)

    return ""


def format_yaml_key(key):
    """Format a key for YAML output, ensuring numeric strings are properly quoted."""
    if isinstance(key, str) and key.isdigit():
        return f"'{key}'"
    elif isinstance(key, int):
        return f"'{key}'"
    else:
        return str(key)


def create_uptodate_yaml_header():
    header = """# ==============================================================================
# Updated YAML
# ==============================================================================
#
# This file has been updated by the SUEWS processor and is the updated version of the user provided YAML.
# Details of changes are in the generated report.
#
# ==============================================================================

"""
    return header


def _format_missing_mapping_lines(
    mapping: dict,
    indent_level: int = 1,
    *,
    skip_null_rejected: bool = True,
) -> list[str]:
    """Recursively render null placeholders while skipping null-rejected fields."""
    indent = "  " * indent_level
    child_lines: list[str] = []
    for key, value in mapping.items():
        # A missing parent block gets no null placeholder for a field
        # that rejects null; its default applies instead (gh#2001, gh#2087).
        if skip_null_rejected and key in NULL_REJECTED_FIELDS:
            continue
        formatted_key = format_yaml_key(key)
        if isinstance(value, dict):
            nested = _format_missing_mapping_lines(
                value,
                indent_level + 1,
                skip_null_rejected=skip_null_rejected,
            )
            if nested:
                child_lines.append(f"{indent}{formatted_key}:")
                child_lines.extend(nested)
        else:
            default_value = get_null_placeholder()
            child_lines.append(f"{indent}{formatted_key}: {default_value}")
    return child_lines


def create_clean_missing_param_annotation(
    param_name,
    standard_value,
    *,
    skip_null_rejected: bool = True,
):
    """Create missing parameter annotation without inline comments for clean YAML."""
    if isinstance(standard_value, dict):
        child_lines = _format_missing_mapping_lines(
            standard_value,
            indent_level=1,
            skip_null_rejected=skip_null_rejected,
        )
        if not child_lines:
            return []
        return [f"{param_name}:", *child_lines]

    default_value = get_null_placeholder()
    return [f"{param_name}: {default_value}"]


def get_null_placeholder():
    """Return null placeholder for missing parameters."""
    return "null"


def create_null_roof_wall_template(reference_element: object) -> dict | None:
    """Create a null template for roof/wall element based on reference structure.

    Args:
        reference_element: A roof or wall element to use as structural template

    Returns:
        A new element with same structure but all values set to null, or None
        when *reference_element* is not a mapping.
    """
    if not isinstance(reference_element, dict):
        return None
    template = {}

    for key, value in reference_element.items():
        if isinstance(value, list):
            # Bare per-layer array (gh#2297): keep its length, null its items.
            template[key] = [None] * len(value)
            continue
        if isinstance(value, dict):
            if "value" in value:
                # RefValue format
                ref_value = value["value"]
                if isinstance(ref_value, list):
                    # Array - create list of nulls with same length
                    template[key] = {"value": [None] * len(ref_value)}
                else:
                    # Single value
                    template[key] = {"value": None}
            elif key == "thermal_layers":
                # Special handling for thermal_layers nested structure
                thermal_template = {}
                for thermal_key, thermal_value in value.items():
                    if isinstance(thermal_value, dict) and "value" in thermal_value:
                        thermal_ref_value = thermal_value["value"]
                        if isinstance(thermal_ref_value, list):
                            thermal_template[thermal_key] = {
                                "value": [None] * len(thermal_ref_value)
                            }
                        else:
                            thermal_template[thermal_key] = {"value": None}
                    elif isinstance(thermal_value, list):
                        thermal_template[thermal_key] = [None] * len(thermal_value)
                    else:
                        thermal_template[thermal_key] = None
                template[key] = thermal_template
            else:
                # Nested dict without 'value' key
                template[key] = None
        else:
            # Direct value
            template[key] = None

    return template


def validate_nlayer_dimensions(
    user_data: dict, nlayer: int, *, per_site: bool = False
) -> tuple:
    """
    Validate that vertical layer array dimensions match the specified nlayer value.

    This function checks that certain arrays in the user_data dictionary have the correct
    length according to the nlayer parameter. If arrays are too short, they are padded
    with null values (None), and if they are too long, an error is recorded but the array
    is not modified. For nested arrays (e.g., roofs, walls), missing elements are padded
    with a null template matching the structure of the first element if available.

    Parameters
    ----------
    user_data : dict
        The user YAML data as a dictionary.
    nlayer : int
        The expected number of vertical layers.
    per_site : bool, default False
        When True, each site is checked against its own ``nlayer`` value
        (the model default of 3 where a site does not set one) and the
        ``nlayer`` argument is ignored.

    Returns
    -------
    tuple
        A tuple (modified_user_data, dimension_errors), where:
        - modified_user_data : dict
            The user_data dictionary with arrays padded as needed.
        - dimension_errors : list of tuple
            Each tuple is (path, expected_length, actual_length, nulls_added), describing
            the location and nature of any dimension mismatch. The user must replace any
            null values with actual values.
    """
    dimension_errors = []

    if not user_data or "sites" not in user_data:
        return user_data, dimension_errors

    # gh#2363: skip inactive vertical_layers dimensions when neither EHC nor SPARTACUS is active.
    if not _vertical_layers_active_in_phase_a(user_data):
        return user_data, dimension_errors

    spartacus_active = _spartacus_active_in_phase_a(user_data)

    # Geometry arrays (active under both EHC and SPARTACUS) vs vegetation arrays
    # (SPARTACUS-only, mirroring VerticalLayers._VL_GEOMETRY_LIST_FIELDS vs
    # _VL_VEG_LIST_FIELDS).
    nlayer_arrays = ["building_frac", "building_scale"]
    if spartacus_active:
        nlayer_arrays = ["veg_frac", "veg_scale", "veg_ext", *nlayer_arrays]
    # Array that should have nlayer + 1 elements (geometry)
    nlayer_plus_one_arrays = ["height"]
    # Nested arrays (roofs/walls) are only consumed by SPARTACUS (net_radiation > 1000)
    nested_nlayer_arrays = ["roofs", "walls"] if spartacus_active else []

    sites = user_data.get("sites", [])
    if not isinstance(sites, list):
        return user_data, dimension_errors

    default_nlayer = nlayer
    for site_idx, site in enumerate(sites):
        if not isinstance(site, dict):
            continue
        # A site without its own nlayer takes the model default, not site 0's.
        nlayer = detect_site_nlayer(site) if per_site else default_nlayer
        # Defer out-of-range nlayer values (e.g. nlayer > 15 or <= 0) to
        # validate_nlayer_limit instead of attempting unbounded array padding.
        if isinstance(nlayer, bool) or not isinstance(nlayer, int) or not (1 <= nlayer <= 15):
            continue

        # Check vertical_layers arrays in properties
        properties = site.get("properties", {})
        if not isinstance(properties, dict):
            continue

        vertical_layers = properties.get("vertical_layers", {})
        if not isinstance(vertical_layers, dict):
            continue

        # Validate nlayer arrays
        for array_name in nlayer_arrays:
            if array_name in vertical_layers:
                arr = vertical_layers[array_name]
                # Handle RefValue format
                if isinstance(arr, dict) and "value" in arr:
                    actual_arr = arr["value"]
                    is_refvalue = True
                else:
                    actual_arr = arr
                    is_refvalue = False

                if isinstance(actual_arr, list):
                    actual_len = len(actual_arr)
                    expected_len = nlayer
                    if actual_len < expected_len:
                        # Pad with null and record error
                        nulls_added = expected_len - actual_len
                        padding = [None] * nulls_added
                        actual_arr.extend(padding)
                        if is_refvalue:
                            vertical_layers[array_name]["value"] = actual_arr
                        else:
                            vertical_layers[array_name] = actual_arr
                        path = (
                            f"sites[{site_idx}].properties.vertical_layers.{array_name}"
                        )
                        dimension_errors.append((
                            path,
                            expected_len,
                            actual_len,
                            nulls_added,
                        ))
                    elif actual_len > expected_len:
                        # Too many elements - record error but don't modify
                        path = (
                            f"sites[{site_idx}].properties.vertical_layers.{array_name}"
                        )
                        dimension_errors.append((path, expected_len, actual_len, 0))

        # Validate nlayer+1 arrays (height)
        for array_name in nlayer_plus_one_arrays:
            if array_name in vertical_layers:
                arr = vertical_layers[array_name]
                # Handle RefValue format
                if isinstance(arr, dict) and "value" in arr:
                    actual_arr = arr["value"]
                    is_refvalue = True
                else:
                    actual_arr = arr
                    is_refvalue = False

                if isinstance(actual_arr, list):
                    actual_len = len(actual_arr)
                    expected_len = nlayer + 1
                    if actual_len < expected_len:
                        # Pad with null and record error
                        nulls_added = expected_len - actual_len
                        padding = [None] * nulls_added
                        actual_arr.extend(padding)
                        if is_refvalue:
                            vertical_layers[array_name]["value"] = actual_arr
                        else:
                            vertical_layers[array_name] = actual_arr
                        path = (
                            f"sites[{site_idx}].properties.vertical_layers.{array_name}"
                        )
                        dimension_errors.append((
                            path,
                            expected_len,
                            actual_len,
                            nulls_added,
                        ))
                    elif actual_len > expected_len:
                        # Too many elements - record error but don't modify
                        path = (
                            f"sites[{site_idx}].properties.vertical_layers.{array_name}"
                        )
                        dimension_errors.append((path, expected_len, actual_len, 0))

        # Validate nested nlayer arrays (roofs/walls) - these need structural templates
        for array_name in nested_nlayer_arrays:
            if array_name in vertical_layers:
                arr = vertical_layers[array_name]
                # Handle RefValue format
                if isinstance(arr, dict) and "value" in arr:
                    actual_arr = arr["value"]
                    is_refvalue = True
                else:
                    actual_arr = arr
                    is_refvalue = False

                if isinstance(actual_arr, list):
                    actual_len = len(actual_arr)
                    expected_len = nlayer
                    if actual_len < expected_len:
                        # Pad with null template structures and record error
                        nulls_added = expected_len - actual_len
                        # Use first dict element as template for structure
                        reference_element = next(
                            (item for item in actual_arr if isinstance(item, dict)),
                            None,
                        )
                        if reference_element is not None:
                            for _ in range(nulls_added):
                                null_template = create_null_roof_wall_template(
                                    reference_element
                                )
                                actual_arr.append(null_template)
                        else:
                            # No dict elements to use as reference - just add None
                            padding = [None] * nulls_added
                            actual_arr.extend(padding)

                        if is_refvalue:
                            vertical_layers[array_name]["value"] = actual_arr
                        else:
                            vertical_layers[array_name] = actual_arr
                        path = (
                            f"sites[{site_idx}].properties.vertical_layers.{array_name}"
                        )
                        dimension_errors.append((
                            path,
                            expected_len,
                            actual_len,
                            nulls_added,
                        ))
                    elif actual_len > expected_len:
                        # Too many elements - record error but don't modify
                        path = (
                            f"sites[{site_idx}].properties.vertical_layers.{array_name}"
                        )
                        dimension_errors.append((path, expected_len, actual_len, 0))

        # Check initial_states roofs/walls - these also need structural templates
        initial_states = site.get("initial_states", {})
        if isinstance(initial_states, dict):
            for array_name in nested_nlayer_arrays:
                if array_name in initial_states:
                    arr = initial_states[array_name]
                    # Handle RefValue format
                    if isinstance(arr, dict) and "value" in arr:
                        actual_arr = arr["value"]
                        is_refvalue = True
                    else:
                        actual_arr = arr
                        is_refvalue = False

                    if isinstance(actual_arr, list):
                        actual_len = len(actual_arr)
                        expected_len = nlayer
                        if actual_len < expected_len:
                            # Pad with null template structures and record error
                            nulls_added = expected_len - actual_len
                            # Use first dict element as template for structure
                            reference_element = next(
                                (item for item in actual_arr if isinstance(item, dict)),
                                None,
                            )
                            if reference_element is not None:
                                for _ in range(nulls_added):
                                    null_template = create_null_roof_wall_template(
                                        reference_element
                                    )
                                    actual_arr.append(null_template)
                            else:
                                # No dict elements to use as reference - just add None
                                padding = [None] * nulls_added
                                actual_arr.extend(padding)

                            if is_refvalue:
                                initial_states[array_name]["value"] = actual_arr
                            else:
                                initial_states[array_name] = actual_arr
                            path = f"sites[{site_idx}].initial_states.{array_name}"
                            dimension_errors.append((
                                path,
                                expected_len,
                                actual_len,
                                nulls_added,
                            ))
                        elif actual_len > expected_len:
                            # Too many elements - record error but don't modify
                            path = f"sites[{site_idx}].initial_states.{array_name}"
                            dimension_errors.append((path, expected_len, actual_len, 0))

    return user_data, dimension_errors

def validate_nlayer_limit(user_data: dict) -> list:
    """
    Validate that the 'nlayer' parameter is an integer within the supported range [1, 15] for each site.

    Parameters
    ----------
    user_data : dict
        The user YAML data as a dictionary.

    Returns
    -------
    errors : list of tuple
        Each tuple is (path, nlayer_value, error_message) for each site where nlayer is outside [1, 15] or not an integer.
    """
    errors = []
    if not user_data or "sites" not in user_data:
        return errors

    # gh#2363: skip inactive vertical_layers nlayer limit checks when neither EHC nor SPARTACUS is active.
    if not _vertical_layers_active_in_phase_a(user_data):
        return errors

    sites = user_data.get("sites", [])
    if not isinstance(sites, list):
        return errors

    for site_idx, site in enumerate(sites):
        nlayer = None
        try:
            nlayer = site.get("properties", {}).get("vertical_layers", {}).get("nlayer", None)
            # Handle RefValue wrapper
            if isinstance(nlayer, dict) and "value" in nlayer:
                nlayer = nlayer["value"]
        except Exception:
            pass
        if nlayer is not None:
            path = f"sites[{site_idx}].properties.vertical_layers.nlayer"
            if isinstance(nlayer, bool):
                errors.append((
                    path,
                    nlayer,
                    f"nlayer={nlayer!r} must be an integer within the supported range [1, 15].",
                ))
                continue
            if isinstance(nlayer, float):
                if not nlayer.is_integer():
                    errors.append((
                        path,
                        nlayer,
                        f"nlayer={nlayer!r} must be an integer within the supported range [1, 15].",
                    ))
                    continue
                nlayer_int = int(nlayer)
            elif isinstance(nlayer, int):
                nlayer_int = nlayer
            else:
                try:
                    nlayer_int = int(str(nlayer).strip())
                except Exception:
                    errors.append((
                        path,
                        nlayer,
                        f"nlayer={nlayer!r} must be an integer within the supported range [1, 15].",
                    ))
                    continue
            if not (1 <= nlayer_int <= 15):
                errors.append((
                    path,
                    nlayer_int,
                    f"nlayer={nlayer_int} is outside the supported range [1, 15]. The SPARTACUS radiation scheme supports 1 to 15 vertical layers.",
                ))
    return errors

def _validate_single_forcing_file(
    forcing_path: Path, yaml_dir: Path, physics: dict = None,
) -> list:
    """
    Validate a single forcing data file.

    Parameters
    ----------
    forcing_path : Path
        Path to the forcing file (can be relative or absolute).
    yaml_dir : Path
        Directory containing the YAML configuration file (used to resolve relative paths).
    physics : dict, optional
        Physics configuration dictionary for physics-specific validation (default is None).

    Returns
    -------
    list of str
        List of error messages. Returns an empty list if the file is valid.

    Notes
    -----
    - This function attempts to resolve the forcing file path relative to the YAML directory if not absolute.
    - It loads the forcing data and runs validation using SuPy's `check_forcing` function.
    - Error messages are cleaned and contextualized with file information.
    """
    import re
    import logging

    forcing_errors = []

    # Resolve relative path from YAML location
    if not forcing_path.is_absolute():
        forcing_path = yaml_dir / forcing_path

    # Check if forcing file exists
    if not forcing_path.exists():
        forcing_errors.append(f"Forcing file not found: {forcing_path}")
        return forcing_errors

    # Import check_forcing and loader from supy
    try:
        from supy._check import check_forcing
        from supy._load import load_SUEWS_Forcing_met_df_yaml
    except ImportError as e:
        forcing_errors.append(f"Cannot import required functions from supy: {str(e)}")
        return forcing_errors

    # Load forcing data using the proper loader
    try:
        df_forcing = load_SUEWS_Forcing_met_df_yaml(str(forcing_path))
    except Exception as e:
        forcing_errors.append(
            f"In '{forcing_path.name}': Failed to read forcing file: {str(e)}"
        )
        return forcing_errors

    # Run check_forcing validation (suppress logger output)
    try:
        # Temporarily disable SuPy logger
        logger_supy = logging.getLogger("SuPy")
        original_level = logger_supy.level
        logger_supy.setLevel(logging.CRITICAL + 1)  # Disable all logging

        try:
            issues = check_forcing(df_forcing, fix=False, physics=physics)
            if issues:
                # Clean up error messages: remove extra whitespace and newlines, clarify indices
                cleaned_issues = []

                for issue in issues:
                    # Replace newlines with space and collapse multiple spaces
                    cleaned = " ".join(issue.split())

                    # Convert row indices to line numbers in .txt file
                    # Format: "found at: [0, 5, 10]" -> "found at line(s): [2, 7, 12]"
                    if "found at:" in cleaned:
                        # Find the list of indices in brackets
                        match = re.search(r"found at:\s*\[([^\]]+)\]", cleaned)
                        if match:
                            indices_str = match.group(1)
                            # Parse indices and convert to line numbers (add 2: +1 for header, +1 for 1-based)
                            indices = [int(x.strip()) for x in indices_str.split(",")]
                            line_numbers = [idx + 2 for idx in indices]
                            # Format back to string
                            line_numbers_str = ", ".join(map(str, line_numbers))
                            # Replace in the message
                            cleaned = re.sub(
                                r"found at:\s*\[[^\]]+\]",
                                f"found at line(s): [{line_numbers_str}]",
                                cleaned,
                            )

                    # Add file path context to error message
                    cleaned_with_context = f"In '{forcing_path.name}': {cleaned}"
                    cleaned_issues.append(cleaned_with_context)

                forcing_errors.extend(cleaned_issues)
        finally:
            # Restore logger level
            logger_supy.setLevel(original_level)
    except Exception as e:
        forcing_errors.append(
            f"In '{forcing_path.name}': Forcing validation failed: {str(e)}"
        )

    return forcing_errors


RUNTIME_FORCING_WARNING = (
    "model.control.forcing.file is null: forcing-file checks were skipped. "
    "Supply forcing with SUEWSSimulation.update_forcing() before run()."
)


def _resolve_forcing_file_entry(control: object) -> tuple[bool, object]:
    """Return ``(present, value)`` for the effective forcing-file entry.

    Prefers the ``forcing.file`` shape (schema 2026.5.dev7+) and falls back to
    legacy ``forcing_file``. An explicit ``forcing.file`` key wins even when it
    is null, mirroring ``ModelControl._coerce_legacy_forcing_file`` and the Rust
    raw-YAML reader (``yaml_config.rs::forcing_file_entry``). ``present`` is
    False only when neither key exists, so callers can tell an explicit null
    (forcing supplied at runtime, gh#1722) from an omitted entry.
    """
    if not isinstance(control, dict):
        return False, None
    forcing_block = control.get("forcing")
    if isinstance(forcing_block, dict) and "file" in forcing_block:
        entry = forcing_block["file"]
    elif "forcing_file" in control:
        entry = control["forcing_file"]
    else:
        return False, None
    # A RefValue whose value is null is the same null (ForcingControl does
    # the same collapse).
    if isinstance(entry, dict) and "value" in entry and entry["value"] is None:
        entry = None
    return True, entry


def forcing_file_is_runtime(config_data: object) -> bool:
    """Return True when the forcing file is explicitly null in a raw config.

    An explicit null declares that forcing is supplied at runtime through
    ``SUEWSSimulation.update_forcing()``; a missing entry does not.
    """
    if not isinstance(config_data, dict):
        return False
    model = config_data.get("model")
    control = model.get("control") if isinstance(model, dict) else None
    present, value = _resolve_forcing_file_entry(control)
    return present and value is None


def _unwrap_ref(value):
    """Return the bare value of a ``{"value": ...}`` RefValue mapping."""
    if isinstance(value, dict) and "value" in value:
        return value["value"]
    return value


def _control_tstep(control: dict) -> int:
    """Return ``model.control.tstep`` as an int, defaulting to 300 s."""
    try:
        return int(_unwrap_ref(control.get("tstep", 300)))
    except (TypeError, ValueError):
        return 300


def _load_forcing_index(forcing_file_path, yaml_dir: Path, tstep: int):
    """Load the forcing as ``SUEWSSimulation`` does and return its time index.

    ``forcing_file_path`` is one path or a list of paths, already unwrapped
    from any RefValue; relative paths resolve against ``yaml_dir``.
    """
    from supy.suews_sim import SUEWSSimulation

    def _resolve(item) -> Path:
        path = Path(item).expanduser()
        return path if path.is_absolute() else yaml_dir / path

    if isinstance(forcing_file_path, list):
        df_forcing = SUEWSSimulation._load_forcing_from_list(
            [_resolve(item) for item in forcing_file_path], tstep_mod=tstep
        )
    else:
        df_forcing = SUEWSSimulation._load_forcing_file(
            _resolve(forcing_file_path), tstep_mod=tstep
        )
    return df_forcing.index


def forcing_date_bounds(
    config_data: object, yaml_dir: Path
) -> tuple[str | None, str | None]:
    """Return the first and last forcing days as ``YYYY-MM-DD`` strings.

    A run with no ``start_time``/``end_time`` covers the forcing it is given,
    so the validators take the missing bound from the forcing file named in
    ``model.control``. Returns ``(None, None)`` when the forcing is supplied
    at runtime, is not named, or cannot be read.
    """
    if not isinstance(config_data, dict):
        return None, None
    model = config_data.get("model")
    control = model.get("control") if isinstance(model, dict) else None
    present, forcing_file_path = _resolve_forcing_file_entry(control)
    forcing_file_path = _unwrap_ref(forcing_file_path)
    if not present or forcing_file_path in (None, "", []):
        return None, None
    try:
        index = _load_forcing_index(
            forcing_file_path, yaml_dir, _control_tstep(control)
        )
    except Exception:  # any read failure means the bounds are unknown
        return None, None
    if len(index) == 0:
        return None, None
    return index[0].strftime("%Y-%m-%d"), index[-1].strftime("%Y-%m-%d")


def check_forcing_period(control: dict, forcing_file_path, yaml_dir: Path) -> list:
    """
    Check that the forcing covers ``model.control.start_time`` / ``end_time``.

    Loads the forcing the way ``SUEWSSimulation`` does (resampled to the model
    timestep, several files merged) and applies the same coverage rule as
    ``SUEWSSimulation.run`` (``supy._run_period.coverage_problem``), so
    ``suews validate`` reports a period the run would reject.

    Parameters
    ----------
    control : dict
        The raw ``model.control`` mapping from the user YAML.
    forcing_file_path : str or list
        The forcing file entry, already unwrapped from any RefValue.
    yaml_dir : Path
        Directory used to resolve relative forcing paths.

    Returns
    -------
    list of str
        One error message when the forcing does not cover the period, an empty
        list otherwise (including when neither bound is set).
    """
    start_time = _unwrap_ref(control.get("start_time"))
    end_time = _unwrap_ref(control.get("end_time"))
    if start_time is None and end_time is None:
        return []

    tstep = _control_tstep(control)

    try:
        from supy._run_period import coverage_problem, resolve_run_period

        index = _load_forcing_index(forcing_file_path, yaml_dir, tstep)
        period = resolve_run_period(start_time, end_time, index)
        problem = coverage_problem(period, index, tstep)
    except Exception as e:
        return [
            "Could not check the forcing against "
            f"model.control.start_time/end_time: {str(e)}"
        ]

    if problem is None:
        return []
    return [
        "Forcing does not cover model.control.start_time/end_time: "
        f"{problem}. Supply forcing covering the period or change start_time/end_time."
    ]


def _drop_repeated_convert_hint(migration_errors: list, forcing_errors: list) -> list:
    """Keep the soil convert hint once per report.

    A legacy observed-soil YAML is reported with the coordinated convert
    command, and reading its xsmd forcing fails with a message that ends with
    the same command; the forcing line keeps its cause and drops the repeat.
    """
    from ....util._forcing import SOIL_CONVERT_HINT

    if not any(SOIL_CONVERT_HINT in message for message in migration_errors):
        return forcing_errors
    return [
        message.replace(f" {SOIL_CONVERT_HINT}", "").replace(SOIL_CONVERT_HINT, "")
        for message in forcing_errors
    ]


def validate_forcing_data(
    user_yaml_file: str,
    physics: dict = None,
    *,
    _preloaded_user_data=_MISSING,
) -> tuple:
    """
    Validate forcing data file(s) referenced in the user YAML configuration.

    Parameters
    ----------
    user_yaml_file : str
        Path to the user YAML configuration file.
    physics : dict, optional
        Physics configuration dictionary for physics-specific validation (default is None).

    Returns
    -------
    tuple
        A tuple (forcing_errors, forcing_file_paths) where:
        - forcing_errors : list of str
            List of error messages encountered during validation. Empty if no errors.
        - forcing_file_paths : str or list or None
            The path(s) to the forcing file(s) as specified in the YAML, or None if not found.

    Notes
    -----
    This function loads the user YAML file, extracts the forcing file(s) path(s) from
    `model.control.forcing.file` (or legacy `model.control.forcing_file`), and
    validates each file using SuPy's forcing checker.
    It supports both single file and list of files. Error messages are contextualized
    and cleaned for user readability. When the files themselves pass, the
    forcing is also checked against ``model.control.start_time`` /
    ``end_time`` (see :func:`check_forcing_period`). An explicit null entry means forcing is
    supplied at runtime: no file is checked and no error is returned (the caller
    reports it as a warning; see :func:`forcing_file_is_runtime`).
    """
    forcing_errors = []
    forcing_file_paths = None

    try:
        # Load user YAML to extract forcing file path
        if _preloaded_user_data is _MISSING:
            with open(user_yaml_file, "r", encoding="utf-8") as f:
                user_data = safe_load_yaml(f)
        else:
            user_data = _preloaded_user_data

        # Navigate to model.control.forcing_file
        if not user_data or "model" not in user_data:
            return forcing_errors, forcing_file_paths

        model = user_data.get("model", {})
        if not isinstance(model, dict):
            return forcing_errors, forcing_file_paths

        control = model.get("control", {})
        if not isinstance(control, dict):
            return forcing_errors, forcing_file_paths

        present, forcing_file = _resolve_forcing_file_entry(control)
        if present and forcing_file is None:
            # Explicit null: forcing is supplied at runtime (gh#1722). The
            # caller reports this as a warning, not an error.
            return forcing_errors, forcing_file_paths
        if forcing_file is None:
            forcing_errors.append(
                "Forcing file path not found in model.control.forcing.file "
                "(also accepts legacy model.control.forcing_file)"
            )
            return forcing_errors, forcing_file_paths

        # Handle RefValue format
        if isinstance(forcing_file, dict) and "value" in forcing_file:
            forcing_file_path = forcing_file["value"]
        else:
            forcing_file_path = forcing_file

        # Handle list of forcing files - validate ALL files
        if isinstance(forcing_file_path, list):
            if len(forcing_file_path) == 0:
                forcing_errors.append("Forcing file list is empty")
                return forcing_errors, None

            forcing_file_paths = forcing_file_path
            yaml_dir = Path(user_yaml_file).parent

            # Validate all files in the list
            for fpath in forcing_file_path:
                file_errors = _validate_single_forcing_file(
                    Path(fpath), yaml_dir, physics=physics
                )
                forcing_errors.extend(file_errors)

            if not forcing_errors:
                forcing_errors.extend(
                    check_forcing_period(control, forcing_file_path, yaml_dir)
                )
            return forcing_errors, forcing_file_paths

        # Single file case
        forcing_file_paths = forcing_file_path
        yaml_dir = Path(user_yaml_file).parent
        file_errors = _validate_single_forcing_file(
            Path(forcing_file_path), yaml_dir, physics=physics
        )
        forcing_errors.extend(file_errors)

        if not forcing_errors:
            forcing_errors.extend(
                check_forcing_period(control, forcing_file_path, yaml_dir)
            )
        return forcing_errors, forcing_file_paths

    except Exception as e:
        forcing_errors.append(f"Error during forcing validation: {str(e)}")
        return forcing_errors, forcing_file_paths


def cleanup_renamed_comments(yaml_content):
    """Remove renamed in standard comments from YAML content for clean output."""
    lines = yaml_content.split("\n")
    cleaned_lines = []

    for line in lines:
        if "#RENAMED IN STANDARD" in line:
            clean_line = line.split("#RENAMED IN STANDARD")[0].rstrip()
            cleaned_lines.append(clean_line)
        else:
            cleaned_lines.append(line)

    return "\n".join(cleaned_lines)


def remove_extra_parameters_from_yaml(yaml_content, extra_params):
    """Remove extra parameters from YAML content for public mode."""
    if not extra_params:
        return yaml_content

    lines = yaml_content.split("\n")
    lines_to_remove = set()

    # Convert extra_params paths to line numbers to remove
    for param_path in extra_params:
        param_name = param_path.split(".")[-1]

        for i, line in enumerate(lines):
            stripped = line.strip()
            if stripped.startswith(f"{param_name}:"):
                lines_to_remove.add(i)
                break

    for line_num in sorted(lines_to_remove, reverse=True):
        lines.pop(line_num)

    return "\n".join(lines)


def _is_hourly_profile_member_path(param_path: str) -> bool:
    """Return True for missing hour slots or day types inside an existing 24-hour profile."""
    parts = param_path.split(".")
    if (
        len(parts) >= 3
        and parts[-2] in ("working_day", "holiday")
        and parts[-3] in HOURLY_PROFILE_FIELD_NAMES
    ):
        return True
    return (
        len(parts) >= 2
        and parts[-1] in ("working_day", "holiday")
        and parts[-2] in HOURLY_PROFILE_FIELD_NAMES
    )


def create_uptodate_yaml_with_missing_params(
    yaml_content, missing_params, extra_params=None, mode="public"
):
    """Create clean YAML with missing parameters added but no inline comments."""
    clean_yaml_content = cleanup_renamed_comments(yaml_content)
    # Note: Extra parameters are now preserved in both public and dev mode
    # In public mode, they will be reported as ACTION NEEDED items in the report

    if not missing_params:
        header = create_uptodate_yaml_header()
        return header + clean_yaml_content

    lines = clean_yaml_content.split("\n")
    missing_params.sort(key=lambda x: x[0].count("."), reverse=True)

    for param_path, standard_value, is_physics in missing_params:
        # Never pad omitted optional/defaulted fields with speculative `null`
        # placeholders: Pydantic supplies their defaults, and padding pollutes
        # updated YAMLs. Only critical missing physics options receive a null
        # placeholder so the user sees where to declare an explicit choice.
        if not is_physics:
            continue
        # Never pad missing 24-hour profile hour slots or day-type blocks with
        # `null` placeholders: doing so would mask incomplete profiles from
        # downstream strict completeness validation across Phase A -> C.
        if _is_hourly_profile_member_path(param_path):
            continue
        path_parts = param_path.split(".")
        param_name = path_parts[-1]
        insert_position = find_insertion_point(lines, path_parts)
        if insert_position is not None:
            parent_section = path_parts[-2] if len(path_parts) >= 2 else None
            if parent_section:
                if "[" in parent_section and "]" in parent_section:
                    array_name = parent_section.split("[")[0]
                    indent = calculate_array_item_indent(
                        lines, insert_position, array_name
                    )
                else:
                    for i, line in enumerate(lines):
                        stripped = line.strip()
                        if stripped == f"{parent_section}:" or stripped.endswith(
                            f":{parent_section}:"
                        ):
                            parent_indent = len(line) - len(line.lstrip())
                            child_indent_level = parent_indent + 2
                            indent = get_section_indent(
                                lines, insert_position, child_indent_level
                            )
                            break
                    else:
                        indent = get_section_indent(lines, insert_position)
            else:
                indent = get_section_indent(lines, insert_position)

            annotation_lines = create_clean_missing_param_annotation(
                param_name,
                standard_value,
                skip_null_rejected=not is_physics,
            )
            indented_lines = []
            for line in annotation_lines:
                if line.strip():
                    indented_lines.append(indent + line)
                else:
                    indented_lines.append(line)

            for i, annotation_line in enumerate(reversed(indented_lines)):
                lines.insert(insert_position, annotation_line)

    header = create_uptodate_yaml_header()
    content_with_lines = "\n".join(lines)

    clean_content = header + content_with_lines
    return clean_content


def create_analysis_report(
    missing_params,
    renamed_replacements,
    extra_params=None,
    uptodate_filename=None,
    mode="public",
    phase="A",
    dimension_errors=None,
    forcing_errors=None,
    nlayer_limit_errors=None,
    forcing_warnings=None,
    migration_errors=None,
):
    """Create analysis report with summary of changes."""
    report_lines = []

    # Generate phase-specific title
    # Use unified report title for all validation phases
    title = "SUEWS Validation Report"

    report_lines.append(f"# {title}")
    report_lines.append("# " + "=" * 50)
    report_lines.append(
        f"# Mode: {'Public' if mode.lower() == 'public' else mode.title()}"
    )
    report_lines.append("# " + "=" * 50)
    report_lines.append("")

    # Count parameters by type
    urgent_count = sum(1 for _, _, is_physics in missing_params if is_physics)
    optional_count = len(missing_params) - urgent_count
    renamed_count = len(renamed_replacements)
    extra_count = len(extra_params) if extra_params else 0
    dimension_errors_count = len(dimension_errors) if dimension_errors else 0
    forcing_errors_count = len(forcing_errors) if forcing_errors else 0
    nlayer_limit_errors_count = len(nlayer_limit_errors) if nlayer_limit_errors else 0
    forcing_warnings_count = len(forcing_warnings) if forcing_warnings else 0

    # ACTION NEEDED section - critical/urgent parameters, dimension errors, forcing errors, AND forbidden extra parameters
    # Categorise extra parameters to find forbidden ones
    forbidden_extras = []
    if extra_count > 0 and mode != "public":  # Only show forbidden extras in dev mode
        categorised = categorise_extra_parameters(extra_params)
        forbidden_extras = categorised["ACTION_NEEDED"]

    migration_errors = migration_errors or []
    total_action_needed = (
        urgent_count
        + len(forbidden_extras)
        + dimension_errors_count
        + nlayer_limit_errors_count
        + forcing_errors_count
        + len(migration_errors)
    )
    has_action_items = total_action_needed > 0

    if has_action_items:
        report_lines.append("## ACTION NEEDED")

        for error_msg in migration_errors:
            report_lines.append(f"- {error_msg}")
            report_lines.append("")

        if nlayer_limit_errors_count > 0:
            report_lines.append(
                f"- Found ({nlayer_limit_errors_count}) nlayer range error(s):"
            )
            for path, nlayer_value, message in nlayer_limit_errors:
                value_display = f" (value={nlayer_value})" if nlayer_value is not None else ""
                report_lines.append(f"-- {path}{value_display}: {message}")
            report_lines.append("")

        # Dimension mismatch errors - MOST CRITICAL
        if dimension_errors_count > 0:
            report_lines.append(
                f"- Found ({dimension_errors_count}) vertical layer array dimension mismatch error(s):"
            )
            for path, expected_len, actual_len, nulls_added in dimension_errors:
                array_name = path.split(".")[-1]

                # Determine the level (vertical_layers or initial_states) for roofs/walls
                level_name = None
                if array_name in ["roofs", "walls"]:
                    if "vertical_layers" in path:
                        level_name = "vertical_layers"
                    elif "initial_states" in path:
                        level_name = "initial_states"

                # Build display name
                if level_name:
                    display_name = f"{array_name} at level {level_name}"
                else:
                    display_name = array_name

                if nulls_added > 0:
                    report_lines.append(
                        f"-- {display_name}: has {actual_len} element(s), expected {expected_len}. Added nulls."
                    )
                    # For complex nested structures (roofs/walls), simplify the message
                    if array_name in ["roofs", "walls"]:
                        report_lines.append(f"   Suggested fix: Replace null values.")
                    elif "height" in array_name.lower():
                        report_lines.append(
                            f"   Suggested fix: Replace {nulls_added} null value(s) to match nlayer+1={expected_len}"
                        )
                    else:
                        report_lines.append(
                            f"   Suggested fix: Replace {nulls_added} null value(s) to match nlayer={expected_len}"
                        )
                else:
                    # Array was too long
                    report_lines.append(
                        f"-- {display_name}: has {actual_len} element(s), expected {expected_len}"
                    )
                    # For complex nested structures (roofs/walls), specify the substructure type
                    if array_name in ["roofs", "walls"]:
                        # Determine substructure type based on level
                        if level_name == "vertical_layers":
                            substructure = "alb substructure"
                        elif level_name == "initial_states":
                            substructure = "state substructure"
                        else:
                            substructure = "substructure"

                        count = actual_len - expected_len
                        plural_suffix = "" if count == 1 else "s"
                        report_lines.append(
                            f"   Suggested fix: Remove {count} {substructure}{plural_suffix} to match nlayer={expected_len}"
                        )
                    elif "height" in array_name.lower():
                        report_lines.append(
                            f"   Suggested fix: Remove {actual_len - expected_len} value(s) to match nlayer+1={expected_len}"
                        )
                    else:
                        report_lines.append(
                            f"   Suggested fix: Remove {actual_len - expected_len} value(s) to match nlayer={expected_len}"
                        )
            report_lines.append("")

        # Forcing data errors - CRITICAL
        if forcing_errors_count > 0:
            report_lines.append(
                f"- Found ({forcing_errors_count}) forcing data validation error(s):"
            )
            for error_msg in forcing_errors:
                report_lines.append(f"-- {error_msg}")
            report_lines.append(
                "   Required fix: Review and correct forcing data file."
            )
            report_lines.append(
                "   Suggestion: You may want to plot the time series of your input data."
            )
            report_lines.append("")


        # Critical missing parameters
        if urgent_count > 0:
            report_lines.append(
                f"- Found ({urgent_count}) critical missing parameter(s):"
            )
            for param_path, standard_value, is_physics in missing_params:
                if is_physics:
                    param_name = _display_physics_param_name(param_path.split(".")[-1])
                    report_lines.append(
                        f"-- {param_name} has been added to the updated YAML and set to null"
                    )
                    report_lines.append(
                        f"   Suggested fix: Set appropriate value based on SUEWS documentation -- https://docs.suews.io/latest/"
                    )
            if forbidden_extras:
                report_lines.append("")  # Add spacing if both sections present

        # Forbidden extra parameters
        if forbidden_extras:
            report_lines.append(
                f"- Found ({len(forbidden_extras)}) parameter(s) in forbidden locations:"
            )
            allowed_sections = ", ".join(get_allowed_nested_sections_in_properties())
            for param_path in forbidden_extras:
                param_name = param_path.split(".")[-1]
                report_lines.append(f"-- {param_name} at level {param_path}")
                report_lines.append(
                    f"   Reason: Extra parameters not allowed in SiteProperties"
                )

                # Add mode-specific messaging
                if mode.lower() == "public":
                    report_lines.append(
                        f"   Suggested fix: This param name is not allowed in Phase C and will raise a validation error."
                    )
                    report_lines.append(
                        f"   You selected --mode public. Consider to either remove these names or switch to --mode dev"
                    )
                else:
                    report_lines.append(
                        f"   Suggested fix: Remove parameter, change code in data_model to allow extra parameters in this location, \n or move to an allowed nested section ({allowed_sections})"
                    )

        report_lines.append("")

    # Handle extra parameters in ACTION NEEDED section for public mode
    if mode == "public" and extra_count > 0:
        # In public mode, show ALL extra parameters as ACTION NEEDED items
        if not has_action_items:
            report_lines.append("## ACTION NEEDED")
            has_action_items = True

        report_lines.append(
            f"- Found ({extra_count}) not allowed extra parameter name(s):"
        )
        for param_path in extra_params:
            param_name = param_path.split(".")[-1]
            report_lines.append(f"-- {param_name} at level {param_path}")
            report_lines.append(
                f"   Suggested fix: You are in Public mode. Consider switching to Dev mode, or remove this extra parameter as it is not in the standard yaml."
            )
        report_lines.append("")

    # NO ACTION NEEDED section - optional and informational items
    # Calculate allowed extra parameters (those not in forbidden locations)
    # In public mode, extra parameters are now handled as ACTION NEEDED items
    # In dev mode, only allowed extra parameters are counted
    if mode == "public":  # Public mode
        allowed_extras_count = (
            0  # No extra parameters in NO ACTION NEEDED for public mode
        )
    else:  # Dev mode
        allowed_extras_count = (
            extra_count - len(forbidden_extras) if extra_count > 0 else 0
        )

    has_no_action_items = (
        optional_count > 0
        or allowed_extras_count > 0
        or renamed_count > 0
        or forcing_warnings_count > 0
    )

    if has_no_action_items:
        report_lines.append("## NO ACTION NEEDED")

        # Forcing supplied at runtime (explicit null forcing.file, gh#1722)
        if forcing_warnings_count > 0:
            report_lines.append(
                f"- Found ({forcing_warnings_count}) forcing data warning(s):"
            )
            for warning_msg in forcing_warnings:
                report_lines.append(f"-- {warning_msg}")
            report_lines.append("")

        # Optional omitted parameters (left omitted so model defaults apply)
        if optional_count > 0:
            report_lines.append(
                f"- Found ({optional_count}) optional missing parameter(s) (left omitted in updated YAML):"
            )
            for param_path, standard_value, is_physics in missing_params:
                if not is_physics:
                    # Show full path instead of just the last component
                    report_lines.append(
                        f"-- {param_path} omitted (left omitted in updated YAML)"
                    )
            report_lines.append("")

        # Renamed parameters
        if renamed_count > 0:
            report_lines.append(f"- Updated ({renamed_count}) renamed parameter(s):")
            for old_name, new_name in renamed_replacements:
                report_lines.append(f"-- {old_name} changed to {new_name}")
            report_lines.append("")

        # NOT IN STANDARD parameters - Dev mode handling only
        if extra_count > 0 and mode != "public":
            # In public mode, extra parameters are handled in ACTION NEEDED section above
            # In dev mode, show found parameters (current behavior)
            categorised = categorise_extra_parameters(extra_params)
            no_action_extras = categorised["NO_ACTION_NEEDED"]

            # Show allowed location extra parameters first (NO ACTION NEEDED)
            if no_action_extras:
                report_lines.append(
                    f"- Found ({len(no_action_extras)}) parameter(s) not in standard:"
                )
                for param_path in no_action_extras:
                    param_name = param_path.split(".")[-1]
                    report_lines.append(f"-- {param_name} at level {param_path}")

    # If neither ACTION NEEDED nor NO ACTION NEEDED sections were added,
    # indicate that Phase A passed without issues
    if not has_action_items and not has_no_action_items:
        if phase == "A":
            report_lines.append("Configuration structure check passed")
        elif "A" in phase:  # Multi-phase like "AB", "AC", "ABC"
            report_lines.append("Configuration structure check passed")
        report_lines.append("")

    # Footer separator
    report_lines.append("# " + "=" * 50)

    return "\n".join(report_lines)


_STANDARD_DATA_CACHE: dict[tuple[bytes, int], object] = {}


def _load_normalised_standard_data(standard_file: str):
    """Load and normalise *standard_file*, reusing digest-validated parsed trees.

    Keyed on ``(sha256(file_bytes), id(safe_load_yaml))`` so any content change
    (including same-length edits with preserved timestamps or malformed YAML)
    or monkeypatched loader never returns stale data. Returns a deep copy so
    callers never share mutable state.
    """
    raw_bytes = Path(standard_file).read_bytes()
    cache_key = (hashlib.sha256(raw_bytes).digest(), id(safe_load_yaml))
    cached = _STANDARD_DATA_CACHE.get(cache_key)
    if cached is not None:
        return deepcopy(cached)

    stream = io.StringIO(raw_bytes.decode("utf-8"))
    stream.name = str(standard_file)
    standard_data = safe_load_yaml(stream)
    flatten_physics_in_config(standard_data)
    standard_data_no_ref = _strip_ref_blocks(standard_data)
    standard_data_no_ref, _ = _normalise_phase_a_compatibility(standard_data_no_ref)
    flatten_physics_in_config(standard_data_no_ref)

    if len(_STANDARD_DATA_CACHE) >= 4:
        _STANDARD_DATA_CACHE.clear()
    _STANDARD_DATA_CACHE[cache_key] = standard_data_no_ref
    return deepcopy(standard_data_no_ref)


def prepare_structure_document(
    original_yaml_content: str,
    raw_user_data: Any,
    *,
    rename_skip=(),
) -> tuple[str, Any, list[tuple[str, str]]]:
    """Return the text the updated YAML is built from, with its parsed data.

    Legacy spellings are renamed in the text first, so that comments and
    layout survive; renames and compatibility folds that only the parsed
    data can express are then applied, and the text is re-serialised when
    any of them changed the data.

    Parameters
    ----------
    original_yaml_content : str
        The configuration as written by the user.
    raw_user_data : Any
        The same configuration, already parsed.
    rename_skip : collection of str, optional
        Legacy names to leave untouched (legacy observed soil selectors).

    Returns
    -------
    tuple
        ``(text, data, replacements)``: the document text, its parsed data
        (readable physics names not yet collapsed) and every rename applied.

    Raises
    ------
    yaml.YAMLError
        If the renamed text no longer parses.
    ValueError
        If a compatibility fold is ambiguous.
    """
    text, replacements = handle_renamed_parameters(
        original_yaml_content, skip=rename_skip
    )
    if replacements:
        try:
            user_data = safe_load_yaml(text)
        except ValueError as e:
            raise yaml.YAMLError(str(e)) from e
    else:
        user_data = raw_user_data
    parsed_renames = handle_renamed_parameters_in_parsed_yaml(
        user_data, skip=rename_skip
    )
    normalised_user_data, compatibility_replacements = (
        _normalise_phase_a_compatibility(user_data)
    )
    compatibility_normalised = normalised_user_data != user_data
    user_data = normalised_user_data
    parsed_renames.extend(compatibility_replacements)
    if parsed_renames or compatibility_normalised:
        seen_replacements = set(replacements)
        for replacement in parsed_renames:
            if replacement not in seen_replacements:
                replacements.append(replacement)
                seen_replacements.add(replacement)
        text = _dump_yaml_text(user_data)
    return text, user_data, replacements


def render_structure_document(
    text: str,
    user_data: Any,
    *,
    has_findings: bool,
    dimension_errors,
    missing_params,
    extra_params,
    mode: str,
) -> str:
    """Render the updated YAML that the structure check publishes.

    Parameters
    ----------
    text : str
        Document text from :func:`prepare_structure_document`.
    user_data : Any
        The checked data; serialised instead of *text* when vertical-layer
        arrays were padded with nulls.
    has_findings : bool
        Whether the structure check found anything to report.
    dimension_errors, missing_params, extra_params : list
        The structure check's findings.
    mode : str
        Validation mode (``"public"`` or ``"dev"``).

    Returns
    -------
    str
        The complete updated YAML, header included.
    """
    if not has_findings:
        return create_uptodate_yaml_header() + text
    if dimension_errors:
        # Arrays padded with nulls exist only in the data.
        text = _dump_yaml_text(user_data)
    return create_uptodate_yaml_with_missing_params(
        text, missing_params, extra_params, mode
    )


def _dump_yaml_text(data: Any) -> str:
    """Serialise *data* the way the structure check writes YAML."""
    stream = io.StringIO()
    safe_dump_yaml(
        data,
        stream,
        default_flow_style=False,
        sort_keys=False,
        allow_unicode=True,
    )
    return stream.getvalue()


def annotate_missing_parameters(
    user_file,
    standard_file=None,
    uptodate_file=None,
    report_file=None,
    mode="public",
    phase="A",
    nlayer=None,
    forcing="on",
    *,
    detect_nlayer: bool = False,
    _preloaded_user_data=_MISSING,
):
    del standard_file  # Retained for signature compatibility; schema introspection is canonical.
    nlayer_per_site = False
    try:
        with open(user_file, "r", encoding="utf-8") as f:
            original_yaml_content = f.read()
        from ...core.config import (
            _soil_contract_conflict_message,
            _soil_contract_conflicts,
            _uses_legacy_observed_soil,
        )

        # Legacy observed soil moisture is migrated by the coordinated converter,
        # not renamed here: keep its selector and sensor metadata untouched.
        # A mix of legacy and canonical inputs is kept as given and reported.
        if _preloaded_user_data is _MISSING:
            try:
                raw_user_data = safe_load_yaml(original_yaml_content)
            except ValueError as e:
                raise yaml.YAMLError(str(e)) from e
        else:
            raw_user_data = _preloaded_user_data
        if nlayer is None and detect_nlayer:
            nlayer = detect_nlayer_from_yaml_data(raw_user_data)
            # A detected nlayer is per site; an explicit one applies to all.
            nlayer_per_site = True
        forcing_user_data = (
            _snapshot_forcing_user_data(raw_user_data)
            if forcing == "on"
            else _MISSING
        )
        legacy_soil = _uses_legacy_observed_soil(raw_user_data)
        soil_conflicts = _soil_contract_conflicts(raw_user_data)
        rename_skip = LEGACY_SOIL_SELECTORS if legacy_soil else ()
        original_yaml_content, user_data, renamed_replacements = (
            prepare_structure_document(
                original_yaml_content, raw_user_data, rename_skip=rename_skip
            )
        )
        # Collapse readable physics names before schema checks.
        flatten_physics_in_config(user_data)
    except FileNotFoundError as e:
        print(f"Error: File not found - {e}")
        return _phase_a_failure_report(
            user_file=user_file,
            uptodate_file=uptodate_file,
            report_file=report_file,
            code="A.PIPELINE.FILE_NOT_FOUND",
            message=f"File not found: {e}",
        )
    except yaml.YAMLError as e:
        print(f"Error: Invalid YAML - {e}")
        return _phase_a_failure_report(
            user_file=user_file,
            uptodate_file=uptodate_file,
            report_file=report_file,
            code="A.PIPELINE.YAML_PARSE_ERROR",
            message=f"Invalid YAML: {e}",
        )

    # Validate nlayer limit first so oversized nlayer values are reported cleanly
    # instead of triggering unbounded array padding.
    nlayer_limit_errors = validate_nlayer_limit(user_data)

    # Validate nlayer dimensions if nlayer is provided
    dimension_errors = []
    if nlayer is not None:
        user_data, dimension_errors = validate_nlayer_dimensions(
            user_data, nlayer, per_site=nlayer_per_site
        )
        # user_data now contains padded arrays with nulls - we'll write this back

    # Validate forcing data if enabled
    forcing_errors = []
    if forcing == "on":
        # Extract physics configuration if available
        physics_config = None
        if user_data and "model" in user_data and "physics" in user_data["model"]:
            physics_config = user_data["model"]["physics"]
        forcing_errors, _ = validate_forcing_data(
            user_file,
            physics=physics_config,
            _preloaded_user_data=forcing_user_data,
        )
    forcing_warnings = []
    if forcing == "on" and forcing_file_is_runtime(user_data):
        forcing_warnings.append(RUNTIME_FORCING_WARNING)

    user_data_no_ref = _strip_ref_blocks(user_data)

    missing_params = find_missing_parameters_from_schema(
        user_data_no_ref, _normalised=True
    )
    extra_params = find_extra_parameters_from_schema(
        user_data_no_ref, _normalised=True
    )
    migration_errors = []
    if legacy_soil:
        from ....util._forcing import SOIL_CONVERT_HINT

        missing_params = [
            entry for entry in missing_params if not is_legacy_soil_path(entry[0])
        ]
        extra_params = [path for path in extra_params if not is_legacy_soil_path(path)]
        if soil_conflicts:
            # The convert command alone would refuse a mix of contracts.
            migration_errors.append(_soil_contract_conflict_message(soil_conflicts))
        else:
            migration_errors.append(f"{LEGACY_OBSERVED_SOIL_MESSAGE} {SOIL_CONVERT_HINT}")
    forcing_errors = _drop_repeated_convert_hint(migration_errors, forcing_errors)

    has_findings = bool(
        missing_params
        or renamed_replacements
        or extra_params
        or dimension_errors
        or forcing_errors
        or nlayer_limit_errors
        or forcing_warnings
        or migration_errors
    )
    uptodate_content = render_structure_document(
        original_yaml_content,
        user_data,
        has_findings=has_findings,
        dimension_errors=dimension_errors,
        missing_params=missing_params,
        extra_params=extra_params,
        mode=mode,
    )
    # Generate the report content
    if has_findings:
        uptodate_filename = os.path.basename(uptodate_file) if uptodate_file else None
        report_content = create_analysis_report(
            missing_params,
            renamed_replacements,
            extra_params,
            uptodate_filename,
            mode,
            phase,
            dimension_errors,
            forcing_errors,
            nlayer_limit_errors,
            forcing_warnings,
            migration_errors,
        )
    else:
        print("No missing in standard or renamed in standard parameters found!")
        uptodate_filename = os.path.basename(uptodate_file) if uptodate_file else None
        report_content = create_analysis_report(
            [], [], [], uptodate_filename, mode, phase, [], forcing_errors, [], []
        )

    # Print clean terminal output based on critical parameters, dimension errors, and forcing errors
    critical_params = [
        (path, val, is_phys) for path, val, is_phys in missing_params if is_phys
    ]

    has_action_needed = bool(
        critical_params
        or dimension_errors
        or nlayer_limit_errors
        or forcing_errors
        or migration_errors
    )
    if has_action_needed:
        if migration_errors:
            print("Action needed: LEGACY SOIL-MOISTURE migration:")
            for error_msg in migration_errors:
                print(f"  - {error_msg}")
        if nlayer_limit_errors:
            print("Action needed: NLAYER range errors:")
            for path, nlayer_value, message in nlayer_limit_errors:
                value_display = f" (value={nlayer_value})" if nlayer_value is not None else ""
                print(f"  - {path}{value_display}: {message}")
        if critical_params:
            print("Action needed: CRITICAL parameters missing:")
            for param_path, standard_value, _ in critical_params:
                param_name = _display_physics_param_name(param_path.split(".")[-1])
                print(f"  - {param_name}")
        if dimension_errors:
            print("Action needed: DIMENSION MISMATCH errors:")
            for path, expected, actual, nulls_added in dimension_errors:
                array_name = path.split(".")[-1]
                if nulls_added > 0:
                    print(
                        f"  - {array_name}: has {actual} elements, expected {expected}. Added {nulls_added} null(s)."
                    )
                else:
                    print(
                        f"  - {array_name}: has {actual} elements, expected {expected}"
                    )
        if forcing_errors:
            print("Action needed: FORCING DATA validation errors:")
            for error_msg in forcing_errors[:3]:  # Show first 3 errors
                print(f"  - {error_msg}")
            if len(forcing_errors) > 3:
                print(f"  ... and {len(forcing_errors) - 3} more error(s)")
        print("")
        report_filename = (
            os.path.basename(report_file) if report_file else "report file"
        )
        report_location = (
            os.path.dirname(report_file) if report_file else "current directory"
        )
        print(
            f"Next step: Check {report_filename} report file located {report_location} on what to do to resolve this"
        )
    else:
        print("PHASE A -- PASSED")

    if forcing_warnings:
        print("Warning: forcing data supplied at runtime:")
        for warning_msg in forcing_warnings:
            print(f"  - {warning_msg}")
        print("")

    # Write output files
    if uptodate_file:
        with open(uptodate_file, "w", encoding="utf-8", newline="\n") as f:
            f.write(uptodate_content)
        # print(f"\n Clean YAML written to: {uptodate_file}")

    if report_file:
        import sys
        debug = os.environ.get("SUEWS_DEBUG", "").lower() in ("1", "true", "yes")
        if debug:
            print(f"[DEBUG] Phase A: Writing report ({len(report_content)} chars) to {report_file}", file=sys.stderr)
        REPORT_WRITER.write(report_file, report_content)
        if debug:
            actual_size = os.path.getsize(report_file) if os.path.exists(report_file) else -1
            print(f"[DEBUG] Phase A: After write, file size: {actual_size} bytes", file=sys.stderr)
        # print(f" Analysis report written to: {report_file}")

    from .report_schema import PhaseReport

    issues = _issues_from_phase_a_state(
        missing_params=missing_params,
        renamed_replacements=renamed_replacements,
        extra_params=extra_params,
        dimension_errors=dimension_errors,
        forcing_errors=forcing_errors,
        nlayer_limit_errors=nlayer_limit_errors,
        forcing_warnings=forcing_warnings,
        migration_errors=migration_errors,
    )
    vl_active = _vertical_layers_active_in_phase_a(user_data)
    forcing_deferred = forcing == "on" and forcing_file_is_runtime(user_data)
    rule_evals = _build_phase_a_rule_evaluations(
        vl_active=vl_active,
        nlayer_limit_errors=nlayer_limit_errors,
        dimension_errors=dimension_errors,
        forcing_ran=(forcing == "on"),
        forcing_deferred=forcing_deferred,
        forcing_errors=forcing_errors,
        forcing_warnings=forcing_warnings,
        schema_ran=True,
        missing_params=missing_params,
        extra_params=extra_params,
        migration_errors=migration_errors,
    )
    return PhaseReport(
        phase="A",
        issues=issues,
        yaml_in=user_file,
        yaml_out=uptodate_file,
        text_report_path=report_file,
        extra={"rule_evaluations": rule_evals},
    )


def _build_phase_a_rule_evaluations(
    *,
    vl_active: bool = False,
    nlayer_limit_errors=None,
    dimension_errors=None,
    dimension_error_exc: BaseException | None = None,
    forcing_ran: bool = False,
    forcing_deferred: bool = False,
    forcing_errors=None,
    forcing_warnings=None,
    schema_ran: bool = False,
    missing_params=None,
    extra_params=None,
    migration_errors=None,
) -> list[dict]:
    """Build ``RuleEvaluationRecord`` dicts for Phase A's static catalogue rules."""
    from .phase_b_rules.rules_core import (  # ruff: ignore[import-outside-top-level]
        RuleEvaluationRecord,
        compute_rule_verdict,
    )

    records: list[RuleEvaluationRecord] = []

    # 1. schema_completeness
    if not schema_ran:
        records.append(
            RuleEvaluationRecord(
                rule_id="schema_completeness",
                status="skipped",
                verdict=None,
                blocks=False,
                issue_count=0,
            )
        )
    else:
        missing_list = list(missing_params or ())
        extra_list = list(extra_params or ())
        mig_list = list(migration_errors or ())
        total_schema = len(missing_list) + len(extra_list) + len(mig_list)
        has_blocking_schema = any(is_phys for _, _, is_phys in missing_list) or bool(
            mig_list
        )
        records.append(
            RuleEvaluationRecord(
                rule_id="schema_completeness",
                status="completed",
                verdict=compute_rule_verdict(
                    status="completed",
                    has_issue=bool(total_schema),
                    fix="none",
                    blocks=has_blocking_schema,
                ),
                blocks=has_blocking_schema,
                issue_count=total_schema,
            )
        )

    # 2. vertical_layer_dimensions
    if dimension_error_exc is not None:
        records.append(
            RuleEvaluationRecord(
                rule_id="vertical_layer_dimensions",
                status="incomplete",
                verdict="incomplete",
                blocks=True,
                issue_count=1,
                error=f"{type(dimension_error_exc).__name__}: {dimension_error_exc}",
            )
        )
    elif not vl_active:
        records.append(
            RuleEvaluationRecord(
                rule_id="vertical_layer_dimensions",
                status="skipped",
                verdict=None,
                blocks=False,
                issue_count=0,
            )
        )
    else:
        vl_count = len(nlayer_limit_errors or ()) + len(dimension_errors or ())
        vl_blocks = bool(vl_count)
        records.append(
            RuleEvaluationRecord(
                rule_id="vertical_layer_dimensions",
                status="completed",
                verdict=compute_rule_verdict(
                    status="completed",
                    has_issue=vl_blocks,
                    fix="none",
                    blocks=vl_blocks,
                ),
                blocks=vl_blocks,
                issue_count=vl_count,
            )
        )

    # 3. forcing_data
    f_errs = list(forcing_errors or ())
    f_warns = list(forcing_warnings or ())
    if not forcing_ran or (forcing_deferred and not f_errs):
        records.append(
            RuleEvaluationRecord(
                rule_id="forcing_data",
                status="skipped",
                verdict=None,
                blocks=False,
                issue_count=len(f_warns) if forcing_deferred else 0,
            )
        )
    else:
        f_count = len(f_errs) + len(f_warns)
        f_blocks = bool(f_errs)
        records.append(
            RuleEvaluationRecord(
                rule_id="forcing_data",
                status="completed",
                verdict=compute_rule_verdict(
                    status="completed",
                    has_issue=bool(f_count),
                    fix="none",
                    blocks=f_blocks,
                ),
                blocks=f_blocks,
                issue_count=f_count,
            )
        )

    return [rec.to_dict() for rec in records]


def _phase_a_failure_report(
    *,
    user_file,
    uptodate_file,
    report_file,
    code: str,
    message: str,
):
    """Build a single-error ``PhaseReport`` for Phase A I/O failures."""
    from .report_schema import Issue, PhaseReport, SEVERITY_ERROR

    return PhaseReport(
        phase="A",
        issues=[Issue(
            phase="A",
            severity=SEVERITY_ERROR,
            code=code,
            message=message,
            category="PIPELINE",
            verdict="needs_input",
        )],
        yaml_in=user_file,
        yaml_out=uptodate_file,
        text_report_path=report_file,
        extra={"rule_evaluations": _build_phase_a_rule_evaluations()},
    )


def _issues_from_phase_a_state(
    *,
    missing_params,
    renamed_replacements,
    extra_params,
    dimension_errors,
    forcing_errors,
    nlayer_limit_errors,
    forcing_warnings=None,
    migration_errors=None,
):
    """Translate Phase A's accumulated lists into ``Issue`` objects.

    Producer shapes (do not deviate — these are the contracts of the
    upstream finder/validator helpers):

    - ``missing_params``: list of ``(full_path, standard_value, is_physics)``.
      ``is_physics`` flags the entry as a CRITICAL parameter.
    - ``renamed_replacements``: list of ``(old_key, new_key)``.
    - ``extra_params``: list of ``full_path`` strings.
    - ``dimension_errors``: list of ``(path, expected_len, actual_len, nulls_added)``.
    - ``nlayer_limit_errors``: list of ``(path, nlayer_value, error_message)``.
    - ``forcing_errors``: list of plain message strings.
    - ``forcing_warnings``: list of plain message strings (non-blocking).
    """
    from .report_schema import (
        Issue,
        SEVERITY_APPLIED_FIX,
        SEVERITY_ERROR,
        SEVERITY_WARNING,
    )

    issues = []

    for entry in missing_params or []:
        full_path, _standard_value, is_physics = entry
        severity = SEVERITY_ERROR if is_physics else SEVERITY_WARNING
        issues.append(Issue(
            phase="A",
            severity=severity,
            code="A.MISSING_PARAM.CRITICAL" if is_physics else "A.MISSING_PARAM",
            message=f"Missing parameter: {full_path}",
            yaml_path=str(full_path),
            category="STRUCTURE",
            verdict="needs_input" if is_physics else "notice",
            rule_id="schema_completeness",
        ))

    for old_key, new_key in renamed_replacements or []:
        issues.append(Issue(
            phase="A",
            severity=SEVERITY_APPLIED_FIX,
            code="A.RENAMED_PARAM",
            message=f"Renamed {old_key} -> {new_key}",
            yaml_path=str(new_key),
            category="STRUCTURE",
            applied_fix=True,
            verdict="auto_fix",
            rule_id="schema_completeness",
        ))

    for full_path in extra_params or []:
        issues.append(Issue(
            phase="A",
            severity=SEVERITY_WARNING,
            code="A.EXTRA_PARAM",
            message=f"Parameter not in standard schema: {full_path}",
            yaml_path=str(full_path),
            category="STRUCTURE",
            verdict="notice",
            rule_id="schema_completeness",
        ))

    for entry in dimension_errors or []:
        path, expected, actual, nulls_added = entry
        message = (
            f"{path}: has {actual} elements, expected {expected}"
        )
        if nulls_added:
            message += f" (added {nulls_added} null(s))"
        issues.append(Issue(
            phase="A",
            severity=SEVERITY_ERROR,
            code="A.DIMENSION_MISMATCH",
            message=message,
            yaml_path=str(path),
            category="STRUCTURE",
            verdict="needs_input",
            rule_id="vertical_layer_dimensions",
        ))

    for entry in nlayer_limit_errors or []:
        path, _value, err_message = entry
        issues.append(Issue(
            phase="A",
            severity=SEVERITY_ERROR,
            code="A.NLAYER_LIMIT",
            message=err_message,
            yaml_path=str(path),
            category="STRUCTURE",
            verdict="needs_input",
            rule_id="vertical_layer_dimensions",
        ))

    for err_message in forcing_errors or []:
        issues.append(Issue(
            phase="A",
            severity=SEVERITY_ERROR,
            code="A.FORCING",
            message=str(err_message),
            category="FORCING",
            verdict="needs_input",
            rule_id="forcing_data",
        ))

    for err_message in migration_errors or []:
        issues.append(Issue(
            phase="A",
            severity=SEVERITY_ERROR,
            code="A.LEGACY_SOIL_MIGRATION",
            message=str(err_message),
            yaml_path="model.physics",
            category="STRUCTURE",
            verdict="needs_input",
            rule_id="schema_completeness",
        ))

    for warning_message in forcing_warnings or []:
        issues.append(Issue(
            phase="A",
            severity=SEVERITY_WARNING,
            code="A.FORCING.RUNTIME",
            message=str(warning_message),
            yaml_path="model.control.forcing.file",
            category="FORCING",
            verdict="notice",
            rule_id="forcing_data",
        ))

    return issues


def main():
    print(" SUEWS YAML Configuration Analysis")
    print("=" * 50)

    user_file = "src/supy/data_model/user.yml"
    print(f"User YAML file: {user_file}")
    print()

    basename = os.path.basename(user_file)
    dirname = os.path.dirname(user_file)
    name_without_ext = os.path.splitext(basename)[0]
    uptodate_file = os.path.join(dirname, f"uptodate_{basename}")
    report_file = os.path.join(dirname, f"report_{name_without_ext}.txt")

    annotate_missing_parameters(
        user_file=user_file,
        uptodate_file=uptodate_file,
        report_file=report_file,
        detect_nlayer=True,
    )


if __name__ == "__main__":
    main()
