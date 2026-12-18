from ...core.field_names import public_aliases
from ...core.field_names import (
    legacy_soil_observation_keys as _legacy_soil_observation_keys,
    legacy_soil_selectors as _legacy_soil_selectors,
)
from supy.data_model.core.field_names import fold_targets
from collections.abc import Mapping, Sequence
from copy import deepcopy
from dataclasses import replace
from functools import lru_cache
import hashlib
import io
import os
from pathlib import Path
import re
from typing import Any
import pandas as pd
from pydantic import BaseModel, ValidationError
from pydantic_core import PydanticUndefined
import yaml

from .report_writer import REPORT_WRITER
from .style_ledger import _extract_leading_comments
from ...core._yaml_io import load_user_yaml, safe_dump_yaml, safe_load_yaml
from ...core.model import (
    DEPRECATED_STEBBS_SWITCHES,
    REQUIRED_PHYSICS_OPTIONS,
    REQUIRED_STEBBS_SWITCHES,
)
from ...core.type import NULL_REJECTED_FIELDS, RefValue
from ..rules.spartacus_ehc_kernels import layer_count_code, valid_count
from ..rules.typed_view import model_integer
from ..problem_codes import FIELD_MISSING, LAYER_INPUT, LAYER_LENGTH, LAYER_LIMIT
from ..read_conditions import absent_field_code, compile_activation_graph, pattern_of
from ...core.surface import (
    normalise_vertical_layer_optical_keys_in_raw_config,
)
from ..applicability import flatten_valid_selectors
from ...core.profile import (
    HOURLY_PROFILE_FIELD_NAMES,
    TEN_MINUTE_PROFILE_ALIAS_GROUPS,
    normalise_hourly_profile_keys_in_raw_config,
    normalise_ten_minute_profile_keys_in_raw_config,
    normalise_ten_minute_profile_mapping,
)

PHYSICS_OPTIONS = {
    *REQUIRED_PHYSICS_OPTIONS,
    # gh#1456: the STEBBS switches now live under model.physics.stebbs.*; the
    # nested leaf names are listed so is_physics_option() matches the new paths.
    "stebbs",
    "enabled",
    *REQUIRED_STEBBS_SWITCHES,
    *DEPRECATED_STEBBS_SWITCHES,
}

_PUBLIC_PHYSICS_DISPLAY_NAMES = {
    **{
        internal: public
        for public, internal in public_aliases(
            "ModelPhysics", own_only=True
        ).items()
    },
    "ohm_inc_qf": "storage_heat.ohm.include_qf",
}


def _display_physics_param_name(param_name: str) -> str:
    """Map internal flattened physics keys to their public YAML names for diagnostics."""
    return _PUBLIC_PHYSICS_DISPLAY_NAMES.get(param_name, param_name)

ALLOWED_REF_KEYS = {"desc", "DOI", "ID"}

_MISSING = object()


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
# (``enabled`` default false) so that omitting it is not treated as a missing
# critical physics parameter -- consistent with Phase B (physics_rules.py),
# which deliberately requires only the relocated leaves
# (capacitance / setpoint / same_*), not the toggle.
_DEFAULT_BACKED_CONTROL_PATHS = frozenset(
    {
        "model.control.forcing",
        "model.control.forcing.file",
        "model.control.output",
        "model.physics.stebbs.enabled",
    }
)


def _is_default_backed_control_path(param_path: str) -> bool:
    """Phase A should not materialise nulls for Pydantic-defaulted controls.

    The STEBBS master toggle (``model.physics.stebbs.enabled``) stays
    recognised by ``is_physics_option()`` but is treated as default-backed
    here, so its absence is not flagged critical (gh#1456).
    """
    return param_path in _DEFAULT_BACKED_CONTROL_PATHS or param_path.startswith(
        "model.control.output."
    )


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


def _normalise_phase_a_compatibility(config_data: object) -> object:
    """Apply the current readable forms the loader's validators also accept.

    Older field spellings and older shapes are not repaired here: a document
    reaches the checks only after the converter has brought an older label to
    the current schema, and the loader refuses them in a current document, so
    the checks report them as the loader does (gh#2671).

    The result is always a new object: callers fold readable physics families
    into it in place, and the caller's document must stay as given.
    """
    normalised, _ = normalise_hourly_profile_keys_in_raw_config(deepcopy(config_data))
    normalised, _ = normalise_ten_minute_profile_keys_in_raw_config(normalised)
    normalised = _pad_sparse_ten_minute_profiles_in_raw_config(normalised)
    normalised, _ = normalise_vertical_layer_optical_keys_in_raw_config(normalised)
    return normalised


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
    raw = vertical_layers.get("nlayer")
    value = raw.get("value") if isinstance(raw, dict) else raw
    # Size repairs as the loaded model does, even though the limit check
    # independently flags a boolean as an invalid layer count.
    count = int(value) if isinstance(value, bool) else model_integer(raw)
    return default if count is None else count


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


def _is_refvalue_model(model_cls) -> bool:
    """Return True when *model_cls* is ``RefValue`` or a parametrised ``RefValue[T]``."""
    if model_cls is None:
        return False
    name = getattr(model_cls, "__name__", "")
    fields = getattr(model_cls, "model_fields", None)
    return name.startswith("RefValue") or (
        fields is not None and set(fields.keys()) == {"value", "ref"}
    )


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
        user_data = _normalise_phase_a_compatibility(user_data)
        flatten_valid_selectors(user_data)
    if not isinstance(user_data, dict):
        return []
    return _undeclared_schema_paths(user_data, SUEWSConfig, "")


def _phase_a_physics_read_view(user_data: object) -> object | None:
    """Return a source view of *user_data*'s ``model.physics``, or None when absent/empty."""
    if not isinstance(user_data, dict):
        return None
    model = user_data.get("model")
    physics = model.get("physics") if isinstance(model, dict) else None
    if not isinstance(physics, dict) or not physics:
        return None
    probe = {"model": {"physics": _strip_ref_blocks(deepcopy(physics))}}
    flatten_valid_selectors(probe)
    return _phase_a_read_view(probe)


def _vertical_layers_applicability_in_phase_a(
    user_data: object,
    *,
    written_paths: Mapping[str, str] | None = None,
):
    """Decide three-valued applicability for ``vertical_layer_dimensions``.

    Partial site-only mappings that omit ``model.physics`` altogether default to
    ``"applies"`` so standalone unit calls to :func:`validate_nlayer_dimensions`
    and :func:`validate_nlayer_limit` keep checking their sites; full configs
    consult the compiled schema ``read_when`` graph via
    :func:`~..applicability.decide_rule_applicability`.
    """
    from ..applicability import RuleApplicability, decide_rule_applicability
    from ..catalogue.rules_core import STATIC_RULE_CATALOGUE

    if not isinstance(user_data, Mapping):
        return RuleApplicability("applies"), {}
    model = user_data.get("model")
    physics = model.get("physics") if isinstance(model, Mapping) else None
    if not isinstance(physics, Mapping) or not physics:
        return RuleApplicability("applies"), {}

    invalid: dict[str, Any] = {}
    decision = decide_rule_applicability(
        STATIC_RULE_CATALOGUE["vertical_layer_dimensions"],
        user_data,
        written_paths=written_paths,
        invalid_out=invalid,
    )
    return decision, invalid


def _vertical_layers_active_in_phase_a(user_data: object) -> bool:
    """Return True when ``vertical_layers`` dimension/limit checks apply in the pre-check.

    Partial site-only mappings that omit ``model.physics`` altogether default to
    active so standalone unit calls to :func:`validate_nlayer_dimensions` and
    :func:`validate_nlayer_limit` keep checking their sites; full configs with
    ``model.physics`` consult the compiled schema ``read_when`` graph (gh#2687).
    """
    decision, _ = _vertical_layers_applicability_in_phase_a(user_data)
    return decision.value == "applies"


_DEFAULT_VERTICAL_LAYERS_ACTIVE_IN_PHASE_A = _vertical_layers_active_in_phase_a


def _spartacus_active_in_phase_a(user_data: object) -> bool:
    """Return True when SPARTACUS-only ``vertical_layers`` arrays apply in the pre-check.

    Partial site-only mappings without ``model.physics`` default to active for
    standalone unit calls; full configs consult the compiled schema ``read_when``
    graph so EHC-only configs (``storage_heat == 5`` with non-SPARTACUS
    radiation) gate only geometry arrays (``height``, ``building_frac``,
    ``building_scale``) and skip unused vegetation/facet arrays (gh#2687).
    """
    view = _phase_a_physics_read_view(user_data)
    if view is None:
        return True
    return not _phase_a_field_unread(view, "sites[0].properties.spartacus")


# Lists of models indexed by layer: the model reads positions below the
# site's ``nlayer`` only (a known limit of the read conditions, which carry no
# index bound), so the pre-check asks only about those positions.
_NLAYER_MODEL_LIST_RE = re.compile(
    r"^sites\[(\d+)\]\.(?:properties\.vertical_layers|initial_states)\.(?:roofs|walls)$"
)


def _phase_a_read_view(user_data: object) -> object:
    """Return *user_data* with every read-condition source as the model reads it.

    The sources (physics switches, ``stebbs.enabled``, land-cover fractions,
    irrigation days, soil stores) and each site's ``nlayer`` take one of
    three states, decided by the model: its default where omitted, its value
    where accepted, unknown where refused (:mod:`..source_values`). Nothing
    else is changed, and *user_data* is not changed in place.
    """
    from ..source_values import source_view  # ruff: ignore[import-outside-top-level]

    return source_view(user_data)


def _phase_a_field_unread(view: object, full_path: str) -> bool:
    """Return True when the schema says the model does not read *full_path*.

    *view* is the document from :func:`_phase_a_read_view`. Only a definite
    "not read" skips a field: when a switch it depends on is malformed, the
    answer is unknown and the field is treated as read.
    """
    graph = compile_activation_graph()
    if pattern_of(full_path) not in graph.nodes:
        return False  # not a field position (a ``value`` leaf, an unknown key)
    return graph.is_read(view, full_path) is False


def _read_positions(full_path: str, view: object, length: int) -> int:
    """Return how many leading positions of the list at *full_path* the model reads.

    *view* is the document from :func:`_phase_a_read_view`, where each site's
    ``nlayer`` is the model's value. A count the model refuses bounds nothing,
    so no position is skipped on its account and the refusal is reported
    where it is checked.
    """
    match = _NLAYER_MODEL_LIST_RE.match(full_path)
    if not match or not isinstance(view, dict):
        return length
    sites = view.get("sites")
    idx = int(match.group(1))
    if not isinstance(sites, list) or idx >= len(sites):
        return length
    site = sites[idx]
    properties = site.get("properties") if isinstance(site, dict) else None
    layers = properties.get("vertical_layers") if isinstance(properties, dict) else None
    nlayer = layers.get("nlayer") if isinstance(layers, dict) else None
    if not isinstance(nlayer, int) or isinstance(nlayer, bool):
        return length
    return min(length, nlayer)


def _presence_value_missing(value: object) -> bool:
    """Recognise an omitted or null value, including RefValue wrappers."""
    if isinstance(value, RefValue):
        value = value.value
    elif isinstance(value, dict) and "value" in value:
        value = value["value"]
    return value is PydanticUndefined or value is None


def find_missing_parameters_from_schema(
    user_data, *, _normalised: bool = False
) -> list:
    """Report read, schema-required values missing after model defaults.

    The compiled presence condition includes ``read_when`` and any narrower
    ``required_when`` declarations. A malformed activation source is unknown,
    not True; its invalid value is reported by the type/physics checks.
    Model validation supplies derived defaults when the document is accepted.
    For an incomplete document, the owning field's defaults remain available
    without replacing explicit nulls or accepting invalid user values.
    """
    from ...core.config import SUEWSConfig

    if not _normalised:
        user_data = _strip_ref_blocks(deepcopy(user_data))
        user_data = _normalise_phase_a_compatibility(user_data)
        flatten_valid_selectors(user_data)
    graph = compile_activation_graph()
    if not isinstance(user_data, dict):
        # Empty/non-mapping documents still lack the schema's authored roots.
        # Their invalid shape is handled by the type checks, without inventing sites.
        return [
            (name, None, False) for name in SUEWSConfig.model_fields
            if graph.is_authored_required({}, name) is True
        ]

    read_view = _phase_a_read_view(user_data)
    try:
        values = SUEWSConfig.model_validate(deepcopy(user_data))
    except (ValidationError, TypeError, ValueError, ArithmeticError):
        # Malformed input remains available to the later type checks.
        values = user_data
    missing: list = []

    def _walk(node, authored, model_cls, path: str) -> None:
        if model_cls is None or _is_refvalue_model(model_cls):
            return
        for name, info in model_cls.model_fields.items():
            if name.startswith("_") or name == "ref":
                continue
            full_path = f"{path}.{name}" if path else name
            authored_required = graph.is_authored_required(read_view, full_path) is True
            if not authored_required and graph.is_required(read_view, full_path) is not True:
                continue
            if isinstance(node, BaseModel):
                child = getattr(node, name, PydanticUndefined)
            elif name in node:
                child = node[name]
            else:
                child = info.get_default(call_default_factory=True, validated_data=node)
            raw_child = authored.get(name, PydanticUndefined) if isinstance(authored, dict) else PydanticUndefined
            nested = _extract_nested_model_type(info.annotation)
            if authored_required and (
                nested is None or _is_refvalue_model(nested)
                or _presence_value_missing(raw_child)
            ):
                child = raw_child
            if _presence_value_missing(child):
                is_physics = is_physics_option(full_path)
                placeholder = _critical_physics_placeholder(info) if is_physics else None
                missing.append((full_path, placeholder, is_physics))
                if nested is not None and pattern_of(full_path) in graph.authored_containers:
                    _walk({}, {}, nested, full_path)
                continue
            if isinstance(child, list) and nested is not None:
                read = _read_positions(full_path, read_view, len(child))
                for index, item in enumerate(child[:read]):
                    if isinstance(item, (dict, BaseModel)):
                        raw_item = raw_child[index] if isinstance(raw_child, list) and index < len(raw_child) else {}
                        _walk(item, raw_item, nested, f"{full_path}[{index}]")
            elif full_path != "sites" and isinstance(child, (dict, BaseModel)) and nested is not None:
                _walk(child, raw_child, nested, full_path)

    _walk(values, user_data, SUEWSConfig, "")
    return missing


LEGACY_SOIL_SELECTORS = _legacy_soil_selectors()
LEGACY_SOIL_OBSERVATION_KEYS = _legacy_soil_observation_keys()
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
        user_data = _normalise_phase_a_compatibility(user_data)
        standard_data = _normalise_phase_a_compatibility(standard_data)
        flatten_valid_selectors(user_data)
        flatten_valid_selectors(standard_data)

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
        user_data = _normalise_phase_a_compatibility(user_data)
        standard_data = _normalise_phase_a_compatibility(standard_data)
        flatten_valid_selectors(user_data)
        flatten_valid_selectors(standard_data)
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


def combine_vertical_checks(structure, science) -> None:
    """Keep one evaluation and prefer repair details for repeated length errors."""
    rule = "vertical_layer_dimensions"

    def record(report):
        return next((r for r in report.rule_evaluations if r["rule_id"] == rule), None)

    first, second = record(structure), record(science)
    if first is None or second is None:
        return
    # Matched on the private ``_layer_check`` marks, never on ``code``.
    repaired = {
        issue.yaml_path
        for issue in structure.issues
        if issue._layer_check == LAYER_LENGTH
    }
    limits = {
        issue.yaml_path
        for issue in structure.issues
        if issue._layer_check == LAYER_LIMIT
    }
    science.issues = [
        issue
        for issue in science.issues
        if not (
            (issue._layer_check == LAYER_LENGTH and issue.yaml_path in repaired)
            or (issue._layer_check == LAYER_INPUT and issue.yaml_path in limits)
        )
    ]

    # Preserve incomplete and blocked evidence even when the other pass succeeded.
    def priority(entry):
        return (
            entry["status"] == "incomplete",
            entry["status"] == "blocked",
            bool(entry.get("blocked_by")),
            entry["blocks"],
        )

    keep, drop = (
        (structure, science)
        if priority(first) >= priority(second)
        else (science, structure)
    )
    kept_rec = record(keep)
    if first["status"] == "blocked" and second["status"] == "blocked":
        merged_blocked_by = list(
            dict.fromkeys([
                *(first.get("blocked_by") or ()),
                *(second.get("blocked_by") or ()),
            ])
        )
        if merged_blocked_by:
            kept_rec["blocked_by"] = merged_blocked_by
    retained = [
        issue
        for report in (structure, science)
        for issue in report.issues
        if issue.rule_id == rule
    ]
    kept_rec["issue_count"] = len(retained)
    if kept_rec["status"] != "incomplete":
        has_blocking = any(
            issue.severity == "ERROR" or issue.verdict == "needs_input"
            for issue in retained
        )
        kept_rec["blocks"] = has_blocking
        if has_blocking:
            kept_rec["verdict"] = "needs_input"
        elif retained:
            kept_rec["verdict"] = kept_rec.get("verdict") or "notice"
        else:
            kept_rec["verdict"] = None
    drop.extra["rule_evaluations"] = [
        r for r in drop.rule_evaluations if r["rule_id"] != rule
    ]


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
        if isinstance(nlayer, bool) or not isinstance(nlayer, int) or not valid_count(nlayer):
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
            nlayer_int = model_integer(nlayer)
            if nlayer_int is None:
                errors.append((
                    path,
                    nlayer,
                    f"nlayer={nlayer!r} must be an integer within the supported range [1, 15].",
                ))
            elif not valid_count(nlayer_int):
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
    "model.control.forcing.file is null: forcing-file checks were deferred. "
    "Supply forcing with SUEWSSimulation.update_forcing() before run()."
)


def _resolve_forcing_file_entry(control: object) -> tuple[bool, object]:
    """Return ``(present, value)`` for the effective forcing-file entry.

    Prefers the ``forcing.file`` shape (schema 2026.5.dev7+) and falls back to
    legacy ``forcing_file``. An explicit ``forcing.file`` key wins even when it
    is null, as the converter's dev24 -> dev25 step does, and as the Rust
    raw-YAML reader (``yaml_config.rs::forcing_file_entry``). ``present`` is
    False only when neither key exists, so callers can tell an explicit null
    (forcing supplied at runtime, gh#1722) from an omitted entry.
    """
    old, (container, leaf) = next(iter(fold_targets("ModelControl").items()))
    if not isinstance(control, dict):
        return False, None
    forcing_block = control.get(container)
    if isinstance(forcing_block, dict) and leaf in forcing_block:
        entry = forcing_block[leaf]
    elif old in control:
        entry = control[old]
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
                user_data = load_user_yaml(f)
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
    clean_yaml_content = yaml_content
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
    extra_params=None,
    uptodate_filename=None,
    mode="public",
    phase="A",
    dimension_errors=None,
    forcing_errors=None,
    nlayer_limit_errors=None,
    forcing_warnings=None,
    migration_errors=None,
    gridiv_issues=None,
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
    gridiv_issues = list(gridiv_issues or ())
    total_action_needed = (
        urgent_count
        + len(forbidden_extras)
        + dimension_errors_count
        + nlayer_limit_errors_count
        + forcing_errors_count
        + len(migration_errors)
        + len(gridiv_issues)
    )
    has_action_items = total_action_needed > 0

    if has_action_items:
        report_lines.append("## ACTION NEEDED")

        if gridiv_issues:
            report_lines.append(
                f"- Found ({len(gridiv_issues)}) duplicate site gridiv error(s):"
            )
            for issue in gridiv_issues:
                report_lines.append(f"-- {issue.message}")
            report_lines.append("")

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
                        f"   Suggested fix: This parameter name is not accepted by the configuration model and will raise a validation error."
                    )
                    report_lines.append(
                        f"   You selected --mode public. Consider to either remove these names or switch to --mode dev"
                    )
                elif allowed_sections:
                    report_lines.append(
                        f"   Suggested fix: Remove parameter, change code in data_model to allow extra parameters in this location, \n or move to an allowed nested section ({allowed_sections})"
                    )
                else:
                    # Every configuration block refuses undeclared keys.
                    report_lines.append(
                        "   Suggested fix: Remove parameter, or change code in data_model to allow extra parameters in this location"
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
    flatten_valid_selectors(standard_data)
    standard_data_no_ref = _strip_ref_blocks(standard_data)
    standard_data_no_ref = _normalise_phase_a_compatibility(standard_data_no_ref)
    flatten_valid_selectors(standard_data_no_ref)

    if len(_STANDARD_DATA_CACHE) >= 4:
        _STANDARD_DATA_CACHE.clear()
    _STANDARD_DATA_CACHE[cache_key] = standard_data_no_ref
    return deepcopy(standard_data_no_ref)


def prepare_structure_document(
    original_yaml_content: str,
    raw_user_data: Any,
) -> tuple[str, Any]:
    """Return the text the updated YAML is built from, with its parsed data.

    The text is the user's own; it is re-serialised only when a current
    readable form the loader also accepts (profile keys, vertical-layer
    optical keys) changed the parsed data. Older field spellings are not
    renamed: they reach the checks as written and are reported as the loader
    reports them (gh#2671).

    Parameters
    ----------
    original_yaml_content : str
        The configuration as written by the user.
    raw_user_data : Any
        The same configuration, already parsed.

    Returns
    -------
    tuple
        ``(text, data)``: the document text and its parsed data (readable
        physics names not yet collapsed).
    """
    user_data = _normalise_phase_a_compatibility(raw_user_data)
    if user_data != raw_user_data:
        return _dump_yaml_text(user_data, source_text=original_yaml_content), user_data
    return original_yaml_content, user_data


_DIM_REPAIR_PATH_RE = re.compile(
    r"^sites\[(\d+)\]\.(properties\.vertical_layers|initial_states)\.([^.\[\]]+)$"
)


def _apply_dimension_repairs(
    publication_data: Any,
    repaired_data: Any,
    dimension_errors: Sequence[Any],
) -> Any:
    """Append only the padded array tails from *repaired_data* onto *publication_data*.

    Transferring only padded tails (rather than replacing whole ``vertical_layers``
    blocks) keeps authored readable physics spellings, untouched sibling arrays,
    and nested competing spellings such as ``cp`` / ``rho_cp`` inside existing
    ``roofs`` or ``walls`` elements intact (gh#2690).
    """
    if not isinstance(publication_data, dict) or not isinstance(repaired_data, dict):
        return repaired_data
    result = deepcopy(publication_data)
    pub_sites = result.get("sites")
    rep_sites = repaired_data.get("sites")
    if not isinstance(pub_sites, list) or not isinstance(rep_sites, list):
        return result

    for entry in dimension_errors:
        if not isinstance(entry, (tuple, list)) or len(entry) < 4:
            continue
        path, _expected, _actual, nulls_added = entry[:4]
        if not nulls_added or nulls_added <= 0 or not isinstance(path, str):
            continue
        match = _DIM_REPAIR_PATH_RE.match(path)
        if not match:
            continue
        site_idx = int(match.group(1))
        section = match.group(2)
        field = match.group(3)
        if site_idx >= len(pub_sites) or site_idx >= len(rep_sites):
            continue
        pub_site = pub_sites[site_idx]
        rep_site = rep_sites[site_idx]
        if not isinstance(pub_site, dict) or not isinstance(rep_site, dict):
            continue
        if section == "properties.vertical_layers":
            pub_props = pub_site.get("properties")
            rep_props = rep_site.get("properties")
            pub_container = (
                pub_props.get("vertical_layers")
                if isinstance(pub_props, dict)
                else None
            )
            rep_container = (
                rep_props.get("vertical_layers")
                if isinstance(rep_props, dict)
                else None
            )
        else:
            pub_container = pub_site.get("initial_states")
            rep_container = rep_site.get("initial_states")
        if not isinstance(pub_container, dict) or not isinstance(rep_container, dict):
            continue
        if field not in pub_container or field not in rep_container:
            continue

        pub_val = pub_container[field]
        rep_val = rep_container[field]
        pub_list = (
            pub_val["value"]
            if isinstance(pub_val, dict) and "value" in pub_val
            else pub_val
        )
        rep_list = (
            rep_val["value"]
            if isinstance(rep_val, dict) and "value" in rep_val
            else rep_val
        )
        if isinstance(pub_list, list) and isinstance(rep_list, list):
            if len(rep_list) > len(pub_list):
                pub_list.extend(deepcopy(rep_list[len(pub_list) :]))
    return result


def render_structure_document(
    text: str,
    user_data: Any,
    *,
    has_findings: bool,
    dimension_errors,
    missing_params,
    extra_params,
    mode: str,
    publication_data: Any = None,
) -> str:
    """Render the updated YAML that the structure check publishes.

    Parameters
    ----------
    text : str
        Document text from :func:`prepare_structure_document`.
    user_data : Any
        The checked data; padded vertical-layer arrays are taken from here when
        ``dimension_errors`` is non-empty.
    has_findings : bool
        Whether the structure check found anything to report.
    dimension_errors, missing_params, extra_params : list
        The structure check's findings.
    mode : str
        Validation mode (``"public"`` or ``"dev"``).
    publication_data : Any, optional
        Pre-flattened document preserving authored readable physics spellings
        and competing clash spellings when ``dimension_errors`` requires
        re-serialisation (gh#2690).

    Returns
    -------
    str
        The complete updated YAML, header included.
    """
    if not has_findings:
        return create_uptodate_yaml_header() + text
    if dimension_errors and any(
        isinstance(e, (tuple, list)) and len(e) >= 4 and e[3] > 0
        for e in dimension_errors
    ):
        # Arrays padded with nulls exist only in the data; append only the
        # padded tails onto pre-flattened publication_data so authored physics
        # spellings and nested clash keys survive re-serialisation.
        dump_target = (
            _apply_dimension_repairs(publication_data, user_data, dimension_errors)
            if publication_data is not None
            else user_data
        )
        text = _dump_yaml_text(dump_target, source_text=text)
    return create_uptodate_yaml_with_missing_params(
        text, missing_params, extra_params, mode
    )


def _scalar_lines(text: str) -> dict[tuple[tuple[str | int, ...], str], tuple[int, str]]:
    """Index single-line values by their full YAML path and scalar text."""
    lines = text.splitlines()
    unique = {}
    repeated = set()
    seen = set()
    pending = [((), yaml.compose(text, Loader=yaml.SafeLoader))]
    while pending:
        path, node = pending.pop()
        # An alias points back to the anchor's marks. Visit the authored node once.
        if node in seen:
            continue
        seen.add(node)
        if isinstance(node, yaml.MappingNode):
            pending.extend(
                ((*path, key.value), child)
                for key, child in reversed(node.value) if isinstance(key, yaml.ScalarNode)
            )
        elif isinstance(node, yaml.SequenceNode):
            pending.extend(((*path, i), node.value[i]) for i in reversed(range(len(node.value))))
        elif isinstance(node, yaml.ScalarNode) and node.start_mark.line == node.end_mark.line:
            index, column = node.end_mark.line, node.end_mark.column
            key = (path, node.value)
            if key in unique:
                repeated.add(key)
            unique[key] = (index, lines[index][column:])
    return {key: item for key, item in unique.items() if key not in repeated}


def _retain_migration_comments(source: str, rendered: str) -> str:
    """Keep the preamble and notes on unambiguous, unchanged scalar paths."""
    leading = _extract_leading_comments(source)
    lines = rendered.split("\n")
    try:
        notes = {
            key: tail for key, (_, tail) in _scalar_lines(source).items()
            if tail.lstrip().startswith("#")
        }
        targets = _scalar_lines(rendered) if notes else {}
    except yaml.YAMLError:
        return "\n".join((*leading, rendered))
    annotated = set()
    for key, (index, tail) in targets.items():
        if key not in notes or tail.strip() or index in annotated:
            continue
        # A quoted scalar may lose its quotes. Keep the hash out of the value.
        note = notes[key]
        lines[index] += " " + note if note.startswith("#") else note
        annotated.add(index)
    return "\n".join((*leading, *lines))


def _dump_yaml_text(data: Any, *, source_text: str | None = None) -> str:
    """Serialise *data* the way the structure check writes YAML."""
    stream = io.StringIO()
    safe_dump_yaml(
        data,
        stream,
        default_flow_style=False,
        sort_keys=False,
        allow_unicode=True,
    )
    rendered = stream.getvalue()
    if source_text and "#" in source_text:
        return _retain_migration_comments(source_text, rendered)
    return rendered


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
    _preloaded_user_text=_MISSING,
    _publication_data=_MISSING,
    _publication_text=_MISSING,
    _invalid_fields_out: dict[str, Any] | None = None,
    _written_switch_paths: Mapping[str, str] | None = None,
):
    del standard_file  # Retained for signature compatibility; schema introspection is canonical.
    nlayer_per_site = False
    try:
        if _preloaded_user_text is _MISSING:
            with open(user_file, "r", encoding="utf-8") as f:
                original_yaml_content = f.read()
        else:
            # The staged pipeline converted an older label at its entry; the
            # converted text stands in for the file (gh#2671).
            original_yaml_content = _preloaded_user_text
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
                raw_user_data = load_user_yaml(original_yaml_content)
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
        # Check duplicate site gridiv values before normalisation and forcing checks (gh#2885).
        gridiv_applies, gridiv_issues = _evaluate_site_gridiv_unique(raw_user_data)
        legacy_soil = _uses_legacy_observed_soil(raw_user_data)
        soil_conflicts = _soil_contract_conflicts(raw_user_data)
        from ..applicability import capture_written_switch_paths

        written_switch_paths = (
            dict(_written_switch_paths)
            if _written_switch_paths is not None
            else capture_written_switch_paths(raw_user_data)
        )
        if _publication_data is _MISSING and _publication_text is _MISSING:
            publication_text, user_data = prepare_structure_document(
                original_yaml_content, raw_user_data
            )
            publication_data = deepcopy(user_data)
        else:
            pub_text_in = (
                original_yaml_content
                if _publication_text is _MISSING
                else _publication_text
            )
            pub_raw_in = (
                raw_user_data
                if _publication_data is _MISSING
                else deepcopy(_publication_data)
            )
            publication_text, publication_data = prepare_structure_document(
                pub_text_in, pub_raw_in
            )
            _, user_data = prepare_structure_document(
                original_yaml_content, raw_user_data
            )
        # Collapse readable physics names before schema checks.
        flatten_valid_selectors(user_data)
    except FileNotFoundError as e:
        print(f"Error: File not found - {e}")
        return _phase_a_failure_report(
            user_file=user_file,
            uptodate_file=uptodate_file,
            report_file=report_file,
            code="document.not_found",
            message=f"File not found: {e}",
            rule_id="file_not_found",
        )
    except yaml.YAMLError as e:
        print(f"Error: Invalid YAML - {e}")
        return _phase_a_failure_report(
            user_file=user_file,
            uptodate_file=uptodate_file,
            report_file=report_file,
            code="document.yaml_syntax",
            message=f"Invalid YAML: {e}",
            rule_id="yaml_parse_error",
        )

    # Decide vertical_layer_dimensions applicability before running nlayer checks.
    vl_decision, vl_invalid = _vertical_layers_applicability_in_phase_a(
        user_data, written_paths=written_switch_paths
    )
    if _invalid_fields_out is not None:
        for path, exc in vl_invalid.items():
            _invalid_fields_out.setdefault(path, exc)
    vl_active = vl_decision.value == "applies"
    vl_blocked_by = vl_decision.blocked_by

    # Validate nlayer limit first so oversized nlayer values are reported cleanly
    # instead of triggering unbounded array padding.
    nlayer_limit_errors = validate_nlayer_limit(user_data) if vl_active else []

    # Validate nlayer dimensions if nlayer is provided
    dimension_errors = []
    if vl_active and nlayer is not None:
        user_data, dimension_errors = validate_nlayer_dimensions(
            user_data, nlayer, per_site=nlayer_per_site
        )
        # user_data now contains padded arrays with nulls - we'll write this back

    # Validate forcing data if enabled
    forcing_errors = []
    forcing_paths = None
    if forcing == "on":
        # Extract physics configuration if available
        physics_config = None
        if (
            isinstance(user_data, Mapping)
            and isinstance(user_data.get("model"), Mapping)
            and "physics" in user_data["model"]
        ):
            physics_config = user_data["model"]["physics"]
        forcing_errors, forcing_paths = validate_forcing_data(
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
        or extra_params
        or dimension_errors
        or forcing_errors
        or nlayer_limit_errors
        or forcing_warnings
        or migration_errors
        or gridiv_issues
    )
    uptodate_content = render_structure_document(
        publication_text,
        user_data,
        has_findings=has_findings,
        dimension_errors=dimension_errors,
        missing_params=missing_params,
        extra_params=extra_params,
        mode=mode,
        publication_data=publication_data,
    )
    # Generate the report content
    if has_findings:
        uptodate_filename = os.path.basename(uptodate_file) if uptodate_file else None
        report_content = create_analysis_report(
            missing_params,
            extra_params,
            uptodate_filename,
            mode,
            phase,
            dimension_errors,
            forcing_errors,
            nlayer_limit_errors,
            forcing_warnings,
            migration_errors,
            gridiv_issues=gridiv_issues,
        )
    else:
        print("No missing in standard parameters found!")
        uptodate_filename = os.path.basename(uptodate_file) if uptodate_file else None
        report_content = create_analysis_report(
            [], [], uptodate_filename, mode, phase, [], forcing_errors, [], []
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
        or gridiv_issues
    )
    if has_action_needed:
        if gridiv_issues:
            print("Action needed: DUPLICATE SITE GRIDIV errors:")
            for issue in gridiv_issues:
                print(f"  - {issue.message}")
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
        extra_params=extra_params,
        dimension_errors=dimension_errors,
        forcing_errors=forcing_errors,
        nlayer_limit_errors=nlayer_limit_errors,
        forcing_warnings=forcing_warnings,
        migration_errors=migration_errors,
        gridiv_issues=gridiv_issues,
    )
    if vl_blocked_by and _invalid_fields_out is None:
        from ..catalogue.rules_core import invalid_field_result

        for exc in vl_invalid.values():
            issues.append(
                replace(invalid_field_result(exc).to_issue(), phase="A")
            )
    forcing_deferred = forcing == "on" and forcing_file_is_runtime(user_data)
    forcing_blocked = (
        forcing == "on"
        and not forcing_deferred
        and not forcing_errors
        and forcing_paths is None
    )
    rule_evals = _build_phase_a_rule_evaluations(
        vl_checked=True,
        vl_active=vl_active,
        vl_blocked_by=vl_blocked_by,
        nlayer_limit_errors=nlayer_limit_errors,
        dimension_errors=dimension_errors,
        forcing_ran=(forcing == "on"),
        forcing_enabled=(forcing == "on"),
        forcing_deferred=forcing_deferred,
        forcing_blocked=forcing_blocked,
        forcing_errors=forcing_errors,
        forcing_warnings=forcing_warnings,
        schema_ran=True,
        missing_params=missing_params,
        extra_params=extra_params,
        migration_errors=migration_errors,
        gridiv_checked=True,
        gridiv_applies=gridiv_applies,
        gridiv_issues=gridiv_issues,
    )
    return PhaseReport(
        phase="A",
        issues=issues,
        yaml_in=user_file,
        yaml_out=uptodate_file,
        text_report_path=report_file,
        extra={"rule_evaluations": rule_evals},
    )


def _evaluate_site_gridiv_unique(raw_data) -> tuple[bool, list]:
    """Evaluate ``site_gridiv_unique`` before forcing checks (gh#2885)."""
    from ..rules.site_kernels import (  # ruff: ignore[import-outside-top-level]
        find_duplicate_site_gridids,
    )
    from .report_schema import (  # ruff: ignore[import-outside-top-level]
        SEVERITY_ERROR,
        Issue,
    )

    applies, duplicates = find_duplicate_site_gridids(raw_data)
    issues = []
    for gridiv, indices in duplicates:
        site_refs = ", ".join(f"sites[{idx}]" for idx in indices)
        issues.append(
            Issue(
                phase="A",
                severity=SEVERITY_ERROR,
                code="site.duplicate_gridiv",
                message=(
                    f"Duplicate gridiv {gridiv} is shared by {site_refs}. "
                    "Assign a distinct integer gridiv to each site."
                ),
                yaml_path="sites",
                category="SITE",
                verdict="needs_input",
                rule_id="site_gridiv_unique",
            )
        )
    return applies, issues


def _build_phase_a_rule_evaluations(
    *,
    vl_checked: bool = False,
    vl_active: bool = False,
    vl_blocked_by: Sequence[str] = (),
    nlayer_limit_errors=None,
    dimension_errors=None,
    dimension_error_exc: BaseException | None = None,
    forcing_ran: bool = False,
    forcing_enabled: bool = False,
    forcing_deferred: bool = False,
    forcing_blocked: bool = False,
    forcing_errors=None,
    forcing_warnings=None,
    schema_ran: bool = False,
    missing_params=None,
    extra_params=None,
    migration_errors=None,
    gridiv_checked: bool = False,
    gridiv_applies: bool = False,
    gridiv_issues=None,
    stop_reason: str = "upstream_failed",
) -> list[dict]:
    """Build ``RuleEvaluationRecord`` dicts for Phase A's static catalogue rules."""
    from ..catalogue.rules_core import (  # ruff: ignore[import-outside-top-level]
        RuleEvaluationRecord,
        compute_rule_verdict,
    )

    records: list[RuleEvaluationRecord] = []

    # 1. schema_completeness
    if not schema_ran:
        records.append(
            RuleEvaluationRecord(
                rule_id="schema_completeness",
                status="blocked",
                reason=stop_reason,  # type: ignore[arg-type]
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
    elif vl_blocked_by:
        records.append(
            RuleEvaluationRecord(
                rule_id="vertical_layer_dimensions",
                status="blocked",
                reason="invalid_input",
                issue_count=0,
                blocked_by=tuple(vl_blocked_by),
            )
        )
    elif not vl_checked:
        records.append(
            RuleEvaluationRecord(
                rule_id="vertical_layer_dimensions",
                status="blocked",
                reason=stop_reason,  # type: ignore[arg-type]
                verdict=None,
                blocks=False,
                issue_count=0,
            )
        )
    elif not vl_active:
        records.append(
            RuleEvaluationRecord(
                rule_id="vertical_layer_dimensions",
                status="not_applicable",
                reason="inapplicable_physics",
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

    # 3. site_gridiv_unique (evaluated before forcing checks; gh#2885)
    dup_list = list(gridiv_issues or ())
    if not gridiv_checked:
        records.append(
            RuleEvaluationRecord(
                rule_id="site_gridiv_unique",
                status="blocked",
                reason=stop_reason,  # type: ignore[arg-type]
                verdict=None,
                blocks=False,
                issue_count=0,
            )
        )
    elif not gridiv_applies:
        records.append(
            RuleEvaluationRecord(
                rule_id="site_gridiv_unique",
                status="not_applicable",
                reason="inapplicable_physics",
                verdict=None,
                blocks=False,
                issue_count=0,
            )
        )
    else:
        dup_blocks = bool(dup_list)
        records.append(
            RuleEvaluationRecord(
                rule_id="site_gridiv_unique",
                status="completed",
                verdict=compute_rule_verdict(
                    status="completed",
                    has_issue=dup_blocks,
                    fix="none",
                    blocks=dup_blocks,
                ),
                blocks=dup_blocks,
                issue_count=len(dup_list),
            )
        )

    # 4. forcing_data
    f_errs = list(forcing_errors or ())
    f_warns = list(forcing_warnings or ())
    if forcing_deferred and not f_errs:
        records.append(
            RuleEvaluationRecord(
                rule_id="forcing_data",
                status="blocked",
                reason="deferred_input",
                verdict=None,
                blocks=False,
                issue_count=len(f_warns),
            )
        )
    elif not forcing_ran:
        if stop_reason == "parse_failed":
            f_status = "blocked"
            f_reason = "parse_failed"
        elif forcing_enabled:
            f_status = "blocked"
            f_reason = "deferred_input"
        else:
            f_status = "not_applicable"
            f_reason = "disabled"
        records.append(
            RuleEvaluationRecord(
                rule_id="forcing_data",
                status=f_status,  # type: ignore[arg-type]
                reason=f_reason,  # type: ignore[arg-type]
                verdict=None,
                blocks=False,
                issue_count=0,
            )
        )
    elif forcing_ran and not f_errs and forcing_blocked:
        records.append(
            RuleEvaluationRecord(
                rule_id="forcing_data",
                status="blocked",
                reason="upstream_failed",
                verdict=None,
                blocks=False,
                issue_count=0,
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
    rule_id: str,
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
            rule_id=rule_id,
        )],
        yaml_in=user_file,
        yaml_out=uptodate_file,
        text_report_path=report_file,
        extra={
            "rule_evaluations": _build_phase_a_rule_evaluations(
                stop_reason="parse_failed"
            )
        },
    )


def _issues_from_phase_a_state(
    *,
    missing_params,
    extra_params,
    dimension_errors,
    forcing_errors,
    nlayer_limit_errors,
    forcing_warnings=None,
    migration_errors=None,
    gridiv_issues=None,
):
    """Translate Phase A's accumulated lists into ``Issue`` objects.

    Producer shapes (do not deviate — these are the contracts of the
    upstream finder/validator helpers):

    - ``missing_params``: list of ``(full_path, standard_value, is_physics)``.
      ``is_physics`` flags the entry as a CRITICAL parameter.
    - ``extra_params``: list of ``full_path`` strings.
    - ``dimension_errors``: list of ``(path, expected_len, actual_len, nulls_added)``.
    - ``nlayer_limit_errors``: list of ``(path, nlayer_value, error_message)``.
    - ``forcing_errors``: list of plain message strings.
    - ``forcing_warnings``: list of plain message strings (non-blocking).
    """
    from .report_schema import (
        Issue,
        SEVERITY_ERROR,
        SEVERITY_WARNING,
    )

    issues = list(gridiv_issues or ())

    for entry in missing_params or []:
        full_path, _standard_value, is_physics = entry
        severity = SEVERITY_ERROR if is_physics else SEVERITY_WARNING
        issues.append(Issue(
            phase="A",
            severity=severity,
            code=absent_field_code(str(full_path), unresolved=FIELD_MISSING),
            _envelope_error="MISSING_REQUIRED_FIELD" if is_physics else None,
            message=f"Missing parameter: {full_path}",
            yaml_path=str(full_path),
            category="STRUCTURE",
            verdict="needs_input" if is_physics else "notice",
            rule_id="schema_completeness",
        ))

    for full_path in extra_params or []:
        issues.append(Issue(
            phase="A",
            severity=SEVERITY_WARNING,
            code="field.unknown",
            message=f"Parameter not in standard schema: {full_path}",
            yaml_path=str(full_path),
            category="STRUCTURE",
            verdict="notice",
            rule_id="schema_completeness",
            # Walked from the document root; the key is as the user wrote it.
            _rooted=True,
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
            code="vertical_layers.dimension_mismatch",
            message=message,
            yaml_path=str(path),
            category="STRUCTURE",
            verdict="needs_input",
            rule_id="vertical_layer_dimensions",
            _layer_check=LAYER_LENGTH,
        ))

    for entry in nlayer_limit_errors or []:
        path, value, err_message = entry
        issues.append(Issue(
            phase="A",
            severity=SEVERITY_ERROR,
            code=layer_count_code(value),
            message=err_message,
            yaml_path=str(path),
            category="STRUCTURE",
            verdict="needs_input",
            rule_id="vertical_layer_dimensions",
            _layer_check=LAYER_LIMIT,
        ))

    for err_message in forcing_errors or []:
        issues.append(Issue(
            phase="A",
            severity=SEVERITY_ERROR,
            code="forcing.invalid",
            message=str(err_message),
            category="FORCING",
            verdict="needs_input",
            rule_id="forcing_data",
        ))

    for err_message in migration_errors or []:
        issues.append(Issue(
            phase="A",
            severity=SEVERITY_ERROR,
            code="field.legacy_name",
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
            code="forcing.runtime_warning",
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
