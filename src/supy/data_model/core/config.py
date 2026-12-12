from .field_names import (
    legacy_soil_observation_keys as _derive_legacy_soil_observation_keys,
    legacy_soil_selectors as _derive_legacy_soil_selectors,
    spellings_of,
)
from .field_names import unguarded_renames
from contextlib import contextmanager
import math
from collections.abc import Iterable, Mapping
from typing import (
    Dict,
    List,
    Optional,
    Union,
    Literal,
    Tuple,
    Type,
    Generic,
    TypeVar,
    ClassVar,
    Any,
)
from pydantic import (
    ConfigDict,
    BaseModel,
    Field,
    model_validator,
    field_validator,
    PrivateAttr,
    conlist,
    ValidationError,
)
import numpy as np
import pandas as pd
import yaml
import ast

import calendar
import csv
import os
from pathlib import Path
import warnings

from ..configuration import CURRENT_SCHEMA_VERSION
from ._yaml_io import (
    GraphError, check_graph, check_renderable_int_values, copy_admitted_data, detached_copy, load_user_yaml,
)
from .model import (
    DEPRECATED_STEBBS_SWITCHES,
    FAIMethod,
    LAIMethod,
    Model,
    ModelPhysics,
    OutputTimestampReference,
    REQUIRED_PHYSICS_OPTIONS,
    REQUIRED_STEBBS_SWITCHES,
    SetpointMethod,
    StebbsPhysics,
)
from .profile import (
    _CANONICAL_HOUR_KEY_SET,
    CANONICAL_TEN_MINUTE_KEYS,
    DAY_NIGHT_HOURLY_PROFILE_NAMES,
    DayNightHourlyProfile,
    HourlyProfile,
    TenMinuteProfile,
    normalise_hourly_profile_mapping,
    normalise_ten_minute_profile_mapping,
    validate_day_night_hourly_profile,
)
from .human_activity import (
    AnthropogenicEmissions,
    AnthropogenicHeat,
    CO2Params,
    IrrigationParams,
)
from .site import (
    ArchetypeProperties,
    InitialStates,
    LAIParams,
    LandCover,
    SPARTACUSParams,
    Site,
    SiteProperties,
    SnowParams,
    SoilObservationConfig,
    StebbsProperties,
)
from .surface import (
    BuildingLayer,
    RoofLayer,
    VerticalLayers,
    WallLayer,
)
from . import exit_gate
from .type import (
    DataModelBase,
    RefValue,
    SurfaceType,
    _EHC_ACTIVE_CONTEXT,
    _EHC_IMPLICIT_CONTEXT,
    _EMISSIONS_ACTIVE_CONTEXT,
    _LAMBDA_C_ACTIVE_CONTEXT,
    _OHM_ACTIVE_CONTEXT,
    _ROUGHNESS_IN_ACTIVE_CONTEXT,
    _RSL_METHOD_CONTEXT,
    _SNOW_ACTIVE_CONTEXT,
    _SOIL_OBSERVED_CONTEXT,
    _SPARTACUS_ACTIVE_CONTEXT,
    _STEBBS_ACTIVE_CONTEXT,
    _STEBBS_SETPOINT_PROFILE_ACTIVE_CONTEXT,
    _STEBBS_SHARED_ACTIVE_FIELDS,
    _VERTICAL_LAYERS_ACTIVE_CONTEXT,
    _coerce_inactive_stebbs_scalar,
    df_from_cols,
    is_biogenic_co2_active,
    is_finite_real_number,
    is_lambda_c_active,
    is_non_finite_value,
    is_ohm_active_for_storage_heat,
    is_roughness_in_active,
    is_spartacus_active_for_net_radiation,
    is_vertical_layers_active,
    merge_df_state_cols,
    normalise_inactive_stebbs_scalar,
    resolve_ehc_coupling_code,
    is_anthropogenic_emissions_active,
    resolve_emissions_code,
    resolve_net_radiation_code,
    storage_heat_code_context,
    surface_thermal_layer_contract,
    resolve_roughness_mom_code,
    resolve_rsl_code,
    resolve_snow_use_code,
    resolve_soil_moisture_code,
    resolve_stebbs_method_code,
    resolve_stebbs_shared_temp_fields,
    resolve_storage_heat_code,
    site_non_water_active,
    site_rsl_may_run,
    site_runoff_to_water_active,
)
from .state import SOILSTORE_DRY_START_MM, validate_sdd_id

from ..validation.core.yaml_helpers import unwrap_value as _unwrap_value
from ..validation.required_fields import (
    ANOHM_FIELDS,
    ANOHM_STORAGE_HEAT_METHODS,
    BIOGENIC_CO2_ENH_FAMILIES,
    BIOGENIC_CO2_ENH_FIELDS,
    BIOGENIC_CO2_ENH_SURFACE,
    BIOGENIC_CO2_NON_NULL_FAMILIES,
    BIOGENIC_CO2_REQUIRED,
    BIOGENIC_CO2_REQUIRED_FAMILIES,
    BIOGENIC_CO2_SURFACES,
    BIOGENIC_RESPIRATION_FIELDS,
    BIOGENIC_RESPIRATION_SFR_MIN,
    BIOGENIC_RESPIRATION_VEG_SUM_MIN,
    BUILDING_PRESENT_SFR_TOL,
    BUILDING_REQUIRED,
    BUILDING_REQUIRED_PROVIDED_FAI,
    CO2_ANTHROPOGENIC_MIN_METHOD,
    CO2_ONLY_SCALARS,
    CO2_POINT_SOURCE_METHOD_DIGITS,
    CO2_POINT_SOURCE_METHOD_FAMILIES,
    CO2_POINT_SOURCE_REQUIRED,
    CO2_VEHICLE_ENERGY_SCALAR,
    CONDUCTANCE_REQUIRED,
    DECIDUOUS_REQUIRED,
    DECIDUOUS_REQUIRED_PROVIDED_FAI,
    DAY_PROFILE_CO2_DIGITS,
    DAY_PROFILE_CO2_MIN_METHOD,
    DAY_PROFILE_DAYS,
    DAY_PROFILE_HEAT_ALWAYS,
    DAY_PROFILE_HEAT_DIGITS,
    DAY_PROFILE_HEAT_EMISSIONS_ON,
    HOURLY_PROFILE_NULL_SLOT_DIGITS,
    DYOHM_BUILDING_LAYERS_REQUIRED,
    DYOHM_BUILDING_METHODS,
    EHC_STORAGE_HEAT_METHOD,
    EVERGREEN_REQUIRED,
    FACET_SOIL_REQUIRED,
    EVERGREEN_REQUIRED_PROVIDED_FAI,
    HEAT_METABOLISM_SCALARS,
    IRRIGATION_MODELLED_REQUIRED_FIELDS,
    IRRIGATION_WATER_USE_REQUIRED_FIELDS,
    LAI_CALCULATED_ONLY_REQUIRED,
    LAI_POWER_REQUIRED,
    LAI_REQUIRED,
    LAND_COVER_SURFACES,
    NON_WATER_SURFACES,
    OHM_COEF_SEASONS,
    OHM_COEF_STORAGE_HEAT_METHODS,
    OHM_COEF_TERMS,
    OHM_WET_DRY_SURFACES,
    QF_STATISTICAL_HEAT_DIGITS,
    RSL_VARIABLE_BLDGS_REQUIRED,
    SNOW_ACTIVE_REQUIRED_FIELDS,
    SNOW_OHM_COEFFICIENTS,
    SNOW_OHM_SEASON,
    SNOW_OHM_STORAGE_HEAT_METHODS,
    SOIL_REQUIRED,
    SPARTACUS_BUILDING_STORAGE_METHODS,
    SPARTACUS_OBSERVED_STORAGE_METHOD,
    STEBBS_PARAMETERISED_WALL_BULK_REQUIRED,
    STEBBS_SHADING_REQUIRED_MODES,
    THERMAL_LAYER_COUNT,
    THERMAL_LAYER_DIAGNOSTIC_FIELDS,
    THERMAL_LAYER_FIELDS,
    WATER_USE_MODELLED,
    WATER_USE_OBSERVED,
    stebbs_shading_requirements,
)
from ..validation.rules.hard_invariants import check_land_cover_fraction_sum

from datetime import datetime
import pytz

from types import SimpleNamespace

# Optional import of logger - use standalone if supy not available
try:
    from ..._env import logger_supy
except ImportError:
    import logging

    logger_supy = logging.getLogger("supy.data_model")
    if not logger_supy.handlers:
        handler = logging.StreamHandler()
        handler.setFormatter(
            logging.Formatter("%(asctime)s - %(name)s - %(levelname)s - %(message)s")
        )
        logger_supy.addHandler(handler)
        logger_supy.setLevel(logging.INFO)

from ..validation.pipeline.yaml_annotator import YAMLAnnotator

_validation_available = False
enhanced_from_yaml_validation = None
enhanced_to_df_state_validation = None

import os
import warnings

SAME_SURFACE_TOL = 1e-6  # Tolerance for same-surface-property checks

_LAND_COVER_SURFACE_TYPES: tuple[tuple[str, SurfaceType], ...] = (
    ("paved", SurfaceType.PAVED),
    ("bldgs", SurfaceType.BLDGS),
    ("dectr", SurfaceType.DECTR),
    ("evetr", SurfaceType.EVETR),
    ("grass", SurfaceType.GRASS),
    ("bsoil", SurfaceType.BSOIL),
    ("water", SurfaceType.WATER),
)

class ConditionalValidationWarning(UserWarning):
    """Warning issued when conditional validation is requested but not available.

    This warning indicates that the enhanced validation feature has been requested
    via use_conditional_validation=True, but the validation module is not loaded.
    The conversion will proceed without additional validation checks.

    To suppress this warning, either:
    - Set use_conditional_validation=False when calling to_df_state()
    - Filter with: warnings.filterwarnings('ignore', category=ConditionalValidationWarning)
    """

    pass


def _is_valid_layer_array(field) -> bool:
    return (
        hasattr(field, "value")
        and isinstance(field.value, list)
        and len(field.value) > 0
    )


def _get_basemodel_type(annotation):
    """Extract BaseModel subclass from a type annotation, unwrapping Optional/Union/List."""
    from typing import get_origin, get_args

    # Direct class check
    if isinstance(annotation, type) and issubclass(annotation, BaseModel):
        return annotation

    origin = get_origin(annotation)
    args = get_args(annotation)

    # Union (includes Optional)
    if origin is Union:
        for arg in args:
            if arg is type(None):
                continue
            result = _get_basemodel_type(arg)
            if result is not None:
                return result
        return None

    # List
    if origin is list:
        if args:
            return _get_basemodel_type(args[0])
        return None

    # Generic BaseModel subclass (e.g. RefValue[int])
    if isinstance(origin, type) and issubclass(origin, BaseModel):
        return origin

    return None


def _assign_trusted(model_obj, field, value):
    """Assign a field without triggering validate_assignment.

    Named validation bypass for the legacy df_state -> config
    reconstruction (``from_df_state``): that path predates validation and
    must keep accepting raw values that cross-field validators would
    reject (users mutate df_state directly in the deprecated DataFrame
    workflow). Keeps ``model_fields_set`` accurate so ``exclude_unset``
    dumps still include the assigned fields.
    """
    object.__setattr__(model_obj, field, value)
    model_obj.__pydantic_fields_set__.add(field)


_MISSING = object()


def _unlabelled_yaml_to_current(config_data: dict) -> dict:
    """Decide what an unlabelled mapping is: here, current, and loaded strictly.

    Kept as one function so another policy (for example, reading the schema
    from the content, gh#2734) can replace it. An older spelling is then
    refused, and the refusal suggests ``suews-convert -f <release-tag>``.
    """
    return config_data


def _conversion_refusal(where: str, config_data: dict, exc: Exception) -> str:
    """Say why a labelled document cannot be converted on load, and what to do.

    Observed soil moisture is converted together with its forcing, which a
    load cannot do: name a mix of legacy and canonical soil inputs, or give
    the coordinated command, instead of the converter's file-oriented wording.
    """
    from ...util.converter.yaml_upgrade import (
        SOIL_MIGRATION_MESSAGE,
        YamlSpellingClashError,
    )

    label = config_data.get("schema_version")
    conflicts = _soil_contract_conflicts(config_data)
    if conflicts:
        clash = isinstance(exc, YamlSpellingClashError) or getattr(exc, "fold_clashes", ())
        return (
            f"{where} is labelled schema {label} and cannot be converted on load. "
            + _soil_contract_conflict_message(conflicts)
            + (f" {exc}" if clash else "")
        )
    if str(exc) == SOIL_MIGRATION_MESSAGE:
        from ...util._forcing import SOIL_CONVERT_HINT

        return (
            f"{where} is labelled schema {label} and uses legacy observed soil "
            "moisture, which is converted together with its xsmd forcing, not on "
            f"load. {SOIL_CONVERT_HINT}"
        )
    return f"{where}: {exc}"


def _check_live_label(config):
    """A deleted field on a live model is distinct from an omitted YAML key."""
    label = getattr(config, "schema_version", _MISSING)
    if label is _MISSING:
        raise ValueError("schema_version is missing from the live configuration")
    _check_snapshot_label(label)


def _check_snapshot_label(label):
    """A typed or already converted snapshot must describe current content."""
    if label is None or (isinstance(label, str) and label == CURRENT_SCHEMA_VERSION):
        return
    # This check precedes admission. Never expand an arbitrary graph here.
    rendered = (
        repr(label)
        if type(label) in {str, int, float, bool, bytes}
        else f"<{type(label).__name__}>"
    )
    if not isinstance(label, str):
        raise ValueError(f"schema_version\n  Input should be a valid string, got {rendered}")
    raise ValueError(f"Expected current schema_version {CURRENT_SCHEMA_VERSION}, got {rendered}")


def convert_to_current_schema(
    config_data: Any, where: str = "configuration"
) -> tuple[Any, Optional[str], Optional[str]]:
    """Bring a configuration mapping to the current schema, as every reader must.

    The one decision on what a mapping means, shared by the loader and the
    validator (gh#2671). The converter decides (``to_current_schema``): a
    mapping labelled with an older ``schema_version`` is converted, and the
    returned notice names the label, with any converter advice that needs
    the user's attention; an unlabelled one is left to
    ``_unlabelled_yaml_to_current``; a current one is returned unchanged.

    Parameters
    ----------
    config_data : Any
        A configuration as parsed from YAML. A non-mapping is returned as is.
    where : str, default "configuration"
        How messages name the input, for example its path.

    Returns
    -------
    tuple
        ``(document, source_label, notice)``: the current-schema document,
        the label it was converted from (``None`` when nothing was
        converted) and the notice to show the user (``None`` likewise).

    Raises
    ------
    ValueError
        If the label is one the converter cannot read (newer or unknown), or
        the document cannot be converted on its own (observed soil moisture).
    """
    from ...util.converter.yaml_upgrade import to_current_schema

    return _convert_mapping(config_data, where, to_current_schema, capture=True)


def _convert_ranked_to_current(config_data, where):
    from ...util.converter.yaml_upgrade import _to_current_schema_unchecked  # ruff: ignore[import-outside-top-level]

    return _convert_mapping(config_data, where, _to_current_schema_unchecked)


def _convert_mapping(config_data, where, convert, *, capture: bool = False):
    from ...util.converter.yaml_upgrade import (  # ruff: ignore[import-outside-top-level]
        _ALIAS_EXPANSION_LIMIT,
        YamlGraphError,
        YamlUpgradeError,
    )

    if capture:
        try:
            if isinstance(config_data, Mapping):
                config_data = detached_copy(config_data, limit=_ALIAS_EXPANSION_LIMIT)
            elif not isinstance(config_data, BaseModel) or isinstance(config_data, SUEWSConfig):
                check_graph(config_data, _ALIAS_EXPANSION_LIMIT)
        except GraphError as exc:
            raise YamlGraphError(str(exc)) from exc

    if not isinstance(config_data, Mapping):
        return config_data, None, None
    try:
        result = convert(config_data)
    except GraphError:
        raise
    except YamlUpgradeError as exc:
        raise ValueError(_conversion_refusal(where, config_data, exc)) from exc
    if "schema_version" not in result.document:
        return _unlabelled_yaml_to_current(result.document), None, None
    if result.source_label is None:
        return result.document, None, None

    notice = (
        f"{where} is labelled schema {result.source_label}; converted in memory "
        f"to {CURRENT_SCHEMA_VERSION}. Run `suews convert` to save the converted file."
    )
    if result.advisories:
        notice += "\n  " + "\n  ".join(result.advisories)
    return result.document, result.source_label, notice


def _mapping_to_current_schema(config_data: Any, yaml_path: Optional[str]) -> Any:
    """Bring a configuration mapping to the current schema before the strict load.

    Converts the captured document and logs its notice. A
    converted mapping keeps the label it had in a private key, so a later
    refusal can name it.
    """
    from ...util.converter.yaml_upgrade import to_current_schema  # ruff: ignore[import-outside-top-level]

    check_renderable_int_values(config_data)
    converted, source_label, notice = _convert_mapping(
        config_data, yaml_path or "configuration", to_current_schema
    )
    if source_label is None:
        return converted
    # Private bookkeeping: lets a later refusal name the label the input had.
    converted["_source_schema_version"] = source_label
    logger_supy.warning(notice)
    return converted


def _legacy_yaml_key_suggestion(key: object) -> Optional[str]:
    """Return an unambiguous current name for a legacy YAML key."""

    matches = {
        current
        for legacy, current in unguarded_renames(None).items()
        if legacy.casefold() == str(key).casefold()
    }
    return matches.pop() if len(matches) == 1 else None


def _moved_input_location(loc: tuple) -> Optional[str]:
    """Say where an input refused at ``loc`` is written now, if it moved."""
    if tuple(loc[-3:]) == ("properties", "spartacus", "sw_dn_direct_frac"):
        return (
            "the direct shortwave fraction is set once for the whole run, in "
            "model.physics.kdown_split_method.constant.sw_dn_direct_frac "
            "(files labelled 2026.6.dev24 or older are converted automatically)"
        )
    return None


_LEGACY_SOIL_SELECTORS: tuple[str, ...] = _derive_legacy_soil_selectors()
_LEGACY_SOIL_OBSERVATION_KEYS: tuple[str, ...] = _derive_legacy_soil_observation_keys()


_SOIL_SELECTOR_NAMES = {
    "modelled": 0,
    "observed": 1,
    "observed_volumetric": 1,
    "observed_gravimetric": 2,
}


def _soil_selector_code(value) -> Optional[int]:
    """Resolve a raw soil-moisture selector to 0, 1 or 2; ``None`` if unknown.

    Numbers (``1``, ``1.0``, ``"2.0"``) are compared by value; only textual
    enum names have a qualified prefix (``SMDMethod.OBSERVED``) stripped.
    """
    seen: set[int] = set()
    while isinstance(value, Mapping) and "value" in value:
        if id(value) in seen:
            return None
        seen.add(id(value))
        value = value["value"]
    if isinstance(value, bool):
        return None
    if isinstance(value, str):
        text = value.strip().lower()
        try:
            value = float(text)
        except ValueError:
            return _SOIL_SELECTOR_NAMES.get(text.rsplit(".", 1)[-1])
    if isinstance(value, (int, float)) and value in (0, 1, 2):
        return int(value)
    return None


_CANONICAL_SOIL_OBSERVATION_KEYS = ("layer_top", "layer_depth")
# First schema with explicit observed-soil layer bounds and canonical sm forcing.
_OBSERVED_SOIL_LAYER_SCHEMA = "2026.6.dev9"


def _predates_observed_soil_layers(schema_version) -> bool:
    """Whether a declared schema version predates canonical observed soil."""
    from packaging.version import InvalidVersion, Version

    try:
        return Version(str(schema_version)) < Version(_OBSERVED_SOIL_LAYER_SCHEMA)
    except InvalidVersion:
        return True


def _observed_soil_selectors(config_data) -> dict:
    """Map each raw soil-moisture selector key that selects observed soil to its code."""
    if not isinstance(config_data, Mapping):
        return {}
    model = config_data.get("model")
    physics = model.get("physics") if isinstance(model, Mapping) else None
    if not isinstance(physics, Mapping):
        return {}
    codes = {
        key: _soil_selector_code(physics[key])
        for key in (*_LEGACY_SOIL_SELECTORS, "soil_moisture")
        if key in physics
    }
    return {key: code for key, code in codes.items() if code in (1, 2)}


def _soil_observation_blocks(config_data) -> list:
    """``(site index, raw soil_observation mapping)`` for every site that has one."""
    blocks = []
    sites = config_data.get("sites") if isinstance(config_data, Mapping) else None
    if isinstance(sites, Iterable) and not isinstance(sites, (str, bytes, Mapping)):
        for index, site in enumerate(sites):
            props = site.get("properties") if isinstance(site, Mapping) else None
            obs = props.get("soil_observation") if isinstance(props, Mapping) else None
            if isinstance(obs, Mapping):
                blocks.append((index, obs))
    return blocks


def _uses_legacy_observed_soil(config_data) -> bool:
    """Whether a raw YAML mapping selects observed soil moisture the legacy way.

    Such a YAML cannot be upgraded on its own: its xsmd forcing must be
    converted with it (``suews convert --forcing``). A modelled YAML with a
    stale legacy sensor block is not one; the plain upgrade drops that block.

    The selector spelling alone does not decide it, because the legacy names
    are also accepted aliases of ``soil_moisture``. With an observed selector
    (any spelling), in order:

    1. legacy evidence anywhere -- a site ``soil_observation`` with legacy
       keys (``depth``, ``smcap``) or the legacy-only method 2
       (gravimetric) -> legacy, even when another site (or the same block)
       also has canonical keys; see :func:`_soil_contract_conflicts`;
    2. canonical layer bounds (``layer_top``/``layer_depth``) at a site
       -> current, not legacy;
    3. otherwise a declared ``schema_version`` decides (older than the
       first schema with layer bounds -> legacy); without one, a legacy
       selector spelling -> legacy.
    """
    observed = _observed_soil_selectors(config_data)
    if not observed:
        return False
    blocks = [obs for _, obs in _soil_observation_blocks(config_data)]
    if 2 in observed.values():
        return True
    if any(k in obs for obs in blocks for k in _LEGACY_SOIL_OBSERVATION_KEYS):
        return True
    if any(k in obs for obs in blocks for k in _CANONICAL_SOIL_OBSERVATION_KEYS):
        return False
    if "schema_version" in config_data:
        return _predates_observed_soil_layers(config_data["schema_version"])
    return any(key in _LEGACY_SOIL_SELECTORS for key in observed)


def _soil_contract_conflicts(config_data) -> list[str]:
    """Name where an observed-soil YAML mixes the legacy and canonical contracts.

    A conflict is an observed selector with canonical layer bounds at some
    site together with legacy evidence (legacy ``soil_observation`` keys at
    any site, or method 2). Neither the loader nor the coordinated converter
    accepts such a YAML. Returns one entry per offending place; empty when
    the contracts are not mixed.
    """
    observed = _observed_soil_selectors(config_data)
    if not observed:
        return []
    found = []
    for index, obs in _soil_observation_blocks(config_data):
        legacy = [k for k in _LEGACY_SOIL_OBSERVATION_KEYS if k in obs]
        canonical = [k for k in _CANONICAL_SOIL_OBSERVATION_KEYS if k in obs]
        parts = [
            f"{label} {', '.join(keys)}"
            for label, keys in (("legacy", legacy), ("canonical", canonical))
            if keys
        ]
        if parts:
            found.append(
                (
                    bool(legacy),
                    bool(canonical),
                    f"sites[{index}].properties.soil_observation: " + "; ".join(parts),
                )
            )
    method2 = [key for key, code in observed.items() if code == 2]
    has_legacy = bool(method2) or any(legacy for legacy, _, _ in found)
    has_canonical = any(canonical for _, canonical, _ in found)
    if not (has_legacy and has_canonical):
        return []
    entries = [
        f"model.physics.{key}: legacy method 2 (gravimetric)" for key in method2
    ]
    return entries + [text for _, _, text in found]


def _soil_contract_conflict_message(conflicts) -> str:
    """User message for a YAML that mixes the legacy and canonical soil contracts."""
    from ...util._forcing import SOIL_CONTRACT_CONFLICT, SOIL_CONVERT_HINT

    return (
        f"{SOIL_CONTRACT_CONFLICT} Found: {' | '.join(conflicts)}. "
        "For legacy xsmd forcing, remove layer_top/layer_depth from every site "
        f"and then: {SOIL_CONVERT_HINT}. For canonical sm forcing, remove the "
        "legacy depth/smcap keys from every site and select soil_moisture: "
        "observed (method 1)."
    )


def _prefixed_line_errors(error: ValidationError, prefix: tuple) -> list[dict]:
    """Return Pydantic line errors with a root configuration path prefix."""
    line_errors = []
    for item in error.errors(include_url=False):
        line_error = {
            key: value for key, value in item.items() if key not in {"msg", "url"}
        }
        line_error["loc"] = (*prefix, *item["loc"])
        line_errors.append(line_error)
    return line_errors


_ANTHRO_HEAT_COMMON_DAY_PROFILES: tuple[str, ...] = (
    "popdensdaytime",
    "qf0_beu",
)

# Active AnthropogenicHeat DayProfile fields keyed by emissions method % 10
# (matching src/suews/src/suews_phys_anthro.f95 and suews_phys_dailystate.f95).
_ANTHRO_HEAT_ACTIVE_DAY_PROFILES: dict[int, tuple[str, ...]] = {
    1: (*_ANTHRO_HEAT_COMMON_DAY_PROFILES, "ah_min", "ah_slope_heating", "baset_heating"),
    2: (
        *_ANTHRO_HEAT_COMMON_DAY_PROFILES,
        "qf_a",
        "qf_b",
        "qf_c",
        "baset_heating",
        "baset_cooling",
    ),
    3: (
        *_ANTHRO_HEAT_COMMON_DAY_PROFILES,
        "ah_min",
        "ah_slope_heating",
        "ah_slope_cooling",
        "baset_heating",
        "baset_cooling",
    ),
    4: (*_ANTHRO_HEAT_COMMON_DAY_PROFILES, "ah_min", "ah_slope_heating", "baset_heating"),
    5: (
        *_ANTHRO_HEAT_COMMON_DAY_PROFILES,
        "qf_a",
        "qf_b",
        "qf_c",
        "baset_heating",
        "baset_cooling",
    ),
    6: (
        *_ANTHRO_HEAT_COMMON_DAY_PROFILES,
        "ah_min",
        "ah_slope_heating",
        "ah_slope_cooling",
        "baset_heating",
        "baset_cooling",
    ),
}

_DAY_PROFILE_KEY_DEFAULTS: tuple[tuple[str, float], ...] = (
    ("working_day", 1.0),
    ("holiday", 0.0),
)


def _warn_deprecated_strict_false(method_name: str, *, stacklevel: int) -> None:
    """Emit a deprecation warning when ``strict=False`` is passed to a config loader."""
    warnings.warn(
        f"Passing strict=False to {method_name}() is deprecated and ignored; "
        "strict Pydantic validation always applies and the strict parameter "
        "will be removed in a future release. Omit strict (or pass strict=True) "
        "for validated loading, or pass use_conditional_validation=False when "
        "unchecked construction is explicitly required.",
        DeprecationWarning,
        stacklevel=stacklevel,
    )


def _warn_anthropogenic_heat_defaults(
    config: "SUEWSConfig",
    raw_config: object,
    *,
    stacklevel: int,
) -> None:
    """Warn when an active emissions config omits AnthropogenicHeat defaults.

    Emits a single ``UserWarning`` when ``model.physics.emissions`` selects a
    modelled emissions method (non-zero) and user-supplied YAML/dict input
    relies on compatibility placeholder defaults (``popdensnighttime=10.0`` or
    ``DayProfile(working_day=1.0, holiday=0.0)``) for active heat fields.
    """
    if not isinstance(raw_config, Mapping) or not getattr(config, "sites", None):
        return

    physics = getattr(getattr(config, "model", None), "physics", None)
    method = getattr(physics, "emissions", None)
    method = getattr(method, "value", method)
    method = getattr(method, "value", method)
    if not isinstance(method, int) or method == 0:
        return

    active_day_profiles = _ANTHRO_HEAT_ACTIVE_DAY_PROFILES.get(method % 10)
    if active_day_profiles is None:
        return

    raw_sites = raw_config.get("sites")
    if not isinstance(raw_sites, list):
        raw_sites = []

    site_notes: list[str] = []
    for idx, site in enumerate(config.sites):
        raw_site = raw_sites[idx] if idx < len(raw_sites) else None
        raw_props = (
            raw_site.get("properties") if isinstance(raw_site, Mapping) else None
        )
        raw_anthro = (
            raw_props.get("anthropogenic_emissions")
            if isinstance(raw_props, Mapping)
            else None
        )
        raw_heat = (
            raw_anthro.get("heat") if isinstance(raw_anthro, Mapping) else None
        )
        if not isinstance(raw_heat, Mapping):
            raw_heat = {}

        omitted: list[str] = []
        if "popdensnighttime" not in raw_heat:
            omitted.append("popdensnighttime (default 10.0 ha-1)")

        for field_name in active_day_profiles:
            if field_name not in raw_heat:
                omitted.append(
                    f"{field_name} (DayProfile default working_day=1.0, holiday=0.0)"
                )
                continue
            raw_profile = raw_heat[field_name]
            if isinstance(raw_profile, Mapping):
                for key, default_val in _DAY_PROFILE_KEY_DEFAULTS:
                    if key not in raw_profile:
                        omitted.append(
                            f"{field_name}.{key} (DayProfile default {default_val})"
                        )

        if omitted:
            site_name = getattr(site, "name", f"site[{idx}]")
            site_notes.append(f"sites[{idx}] ({site_name}): {', '.join(omitted)}")

    if site_notes:
        warnings.warn(
            f"Active anthropogenic emissions method ({method}) is using "
            "compatibility placeholder default(s) for omitted "
            "anthropogenic_emissions.heat field(s): "
            + "; ".join(site_notes)
            + ". These defaults are not calibrated site values; specify "
            "site-specific values explicitly in YAML.",
            UserWarning,
            stacklevel=stacklevel,
        )


def _strip_internal_fields(data, model_cls):
    """Recursively remove fields marked with internal_only=True from a model_dump dict.

    Modifies data in-place.

    Parameters
    ----------
    data : dict
        Dictionary from model_dump() to strip internal fields from.
    model_cls : type
        The Pydantic model class corresponding to data.
    """
    if not isinstance(data, dict) or not hasattr(model_cls, "model_fields"):
        return

    keys_to_remove = []

    for field_name, field_info in model_cls.model_fields.items():
        extra = field_info.json_schema_extra
        if isinstance(extra, dict) and extra.get("internal_only"):
            keys_to_remove.append(field_name)
            continue

        if field_name not in data:
            continue

        inner_cls = _get_basemodel_type(field_info.annotation)
        if inner_cls is None:
            continue

        value = data[field_name]
        if isinstance(value, list):
            for item in value:
                if isinstance(item, dict):
                    _strip_internal_fields(item, inner_cls)
        elif isinstance(value, dict):
            _strip_internal_fields(value, inner_cls)

    for key in keys_to_remove:
        data.pop(key, None)


class SUEWSConfig(DataModelBase):
    """Main SUEWS configuration."""

    # extra="allow" exists solely for the private bookkeeping keys below;
    # user-facing unknown keys are rejected by _reject_unknown_top_level_keys.
    model_config = ConfigDict(
        title="SUEWS Configuration",
        extra="allow",
        validate_assignment=True,
    )

    # How this configuration was admitted: "validated" (default), or the named
    # bypass that built it ("unchecked", "legacy_df_state"); see ``exit_gate``.
    # Only the configuration carries it, because only its exits are checked.
    _admission: str = PrivateAttr(default=exit_gate.ADMISSION_VALIDATED)

    @classmethod
    def model_construct(cls, _fields_set: set[str] | None = None, **values: Any):
        """Build without validation and record the configuration as ``unchecked``.

        Exports do not re-validate an ``unchecked`` configuration (see
        ``exit_gate``), so code that builds one on purpose keeps today's
        behaviour.
        """
        instance = super().model_construct(_fields_set, **values)
        exit_gate.set_admission(instance, exit_gate.ADMISSION_UNCHECKED)
        return instance

    @staticmethod
    def _resolve_water_use_modelled_for_context(data: Any) -> bool:
        """Return False iff *data* cleanly declares non-modelled ``water_use`` (e.g. observed=1)."""
        from ..validation.rules.hard_invariants import resolve_water_use_code

        if isinstance(data, SUEWSConfig):
            wu = getattr(getattr(data.model, "physics", None), "water_use", None)
            code = resolve_water_use_code(wu)
            return code is None or code == 0
        if not isinstance(data, Mapping):
            return True

        model_raw = data.get("model")
        physics_raw = (
            model_raw.get("physics")
            if isinstance(model_raw, Mapping)
            else getattr(model_raw, "physics", None)
        )
        raw_wu: Any = None
        found_wu = False
        if isinstance(physics_raw, Mapping):
            for key in spellings_of("ModelPhysics", "water_use"):
                if key in physics_raw:
                    raw_wu = physics_raw[key]
                    found_wu = True
                    break
            if not found_wu:
                for family_key in ("water", "hydrology"):
                    fam = physics_raw.get(family_key)
                    if isinstance(fam, Mapping):
                        for key in spellings_of("ModelPhysics", "water_use"):
                            if key in fam:
                                raw_wu = fam[key]
                                found_wu = True
                                break
                    if found_wu:
                        break
        elif physics_raw is not None:
            raw_wu = getattr(physics_raw, "water_use", None)
            found_wu = raw_wu is not None

        if found_wu:
            code = resolve_water_use_code(raw_wu)
            # Only relax child DOY validation when water_use cleanly resolves
            # to non-modelled (1 / observed); invalid selectors still fail on
            # ModelPhysics.water_use without masking.
            if code is not None and code != 0:
                return False
        return True

    @staticmethod
    def _resolve_snow_active_for_context(data: Any) -> bool:
        """Return False iff *data* resolves ``snow_use`` cleanly to 0 (disabled).

        ``ModelPhysics.snow_use`` defaults to ``SnowUse.DISABLED`` (0), so an
        omitted selector resolves to inactive (``False``). Unparseable/invalid
        selectors return ``True`` so downstream ``ModelPhysics`` validation
        still surfaces the error without masking.
        """
        if isinstance(data, SUEWSConfig):
            raw_snow = getattr(getattr(data.model, "physics", None), "snow_use", None)
            code = resolve_snow_use_code(raw_snow)
            return code is None or code != 0
        if not isinstance(data, Mapping):
            return True

        model_raw = data.get("model")
        physics_raw = (
            model_raw.get("physics")
            if isinstance(model_raw, Mapping)
            else getattr(model_raw, "physics", None)
        )
        raw_snow: Any = None
        found_snow = False
        if isinstance(physics_raw, Mapping):
            for key in spellings_of("ModelPhysics", "snow_use"):
                if key in physics_raw:
                    raw_snow = physics_raw[key]
                    found_snow = True
                    break
        elif physics_raw is not None:
            raw_snow = getattr(physics_raw, "snow_use", None)
            found_snow = raw_snow is not None

        if not found_snow:
            return False
        code = resolve_snow_use_code(raw_snow)
        return not (code is not None and code == 0)

    @staticmethod
    def _resolve_soil_moisture_observed_for_context(data: Any) -> bool:
        """Return False iff *data* resolves ``soil_moisture`` cleanly to 0 (modelled).

        ``ModelPhysics.soil_moisture`` defaults to ``SMDMethod.MODELLED`` (0),
        so an omitted selector resolves to inactive (``False``). Method 1,
        legacy method 2, or unparseable selectors return ``True`` so strict
        checks remain active.
        """
        if isinstance(data, SUEWSConfig):
            raw_sm = getattr(getattr(data.model, "physics", None), "soil_moisture", None)
            code = resolve_soil_moisture_code(raw_sm)
            return code is None or code != 0
        if not isinstance(data, Mapping):
            return True

        model_raw = data.get("model")
        physics_raw = (
            model_raw.get("physics")
            if isinstance(model_raw, Mapping)
            else getattr(model_raw, "physics", None)
        )
        raw_sm: Any = None
        found_sm = False
        if isinstance(physics_raw, Mapping):
            for key in ("soil_moisture", *_LEGACY_SOIL_SELECTORS):
                if key in physics_raw:
                    raw_sm = physics_raw[key]
                    found_sm = True
                    break
        elif physics_raw is not None:
            raw_sm = getattr(physics_raw, "soil_moisture", None)
            found_sm = raw_sm is not None

        if not found_sm:
            return False
        code = resolve_soil_moisture_code(raw_sm)
        return not (code is not None and code == 0)

    @staticmethod
    def _resolve_stebbs_active_for_context(data: Any) -> bool:
        """Return False iff *data* resolves STEBBS cleanly to disabled (``stebbsmethod == 0``).

        ``StebbsPhysics.enabled`` defaults to ``False``, so an omitted STEBBS
        selector resolves to inactive (``False``). Enabled STEBBS (1 or 2) or
        malformed/ambiguous master selectors return ``True`` so strict checks
        remain active.
        """
        if isinstance(data, SUEWSConfig):
            code = resolve_stebbs_method_code(
                getattr(getattr(data, "model", None), "physics", None)
            )
            return code is None or code != 0
        if not isinstance(data, Mapping):
            return True

        model_raw = data.get("model")
        physics_raw = (
            model_raw.get("physics")
            if isinstance(model_raw, Mapping)
            else getattr(model_raw, "physics", None)
        )
        code = resolve_stebbs_method_code(physics_raw)
        return code is None or code != 0

    @staticmethod
    def _extract_physics_from_config_data(data: Any) -> Any:
        """Return ``model.physics`` from a ``SUEWSConfig`` or raw mapping, else ``None``."""
        if isinstance(data, SUEWSConfig):
            return getattr(getattr(data, "model", None), "physics", None)
        if not isinstance(data, Mapping):
            return None
        model_raw = data.get("model")
        return (
            model_raw.get("physics")
            if isinstance(model_raw, Mapping)
            else getattr(model_raw, "physics", None)
        )

    @staticmethod
    def _resolve_stebbs_shared_temp_fields_for_context(data: Any) -> frozenset[str]:
        """Return ``properties.stebbs`` temperature fields actively consumed by EHC/DyOHM."""
        if not isinstance(data, (SUEWSConfig, Mapping)):
            return frozenset()
        return resolve_stebbs_shared_temp_fields(
            SUEWSConfig._extract_physics_from_config_data(data)
        )

    @classmethod
    def _resolve_scheme_context_kwargs(
        cls,
        data: Any,
        *,
        stebbs_setpoint_profile_active: bool | None = None,
    ) -> dict[str, Any]:
        """Resolve all scheme-activation context flags from a config or raw mapping."""
        if not isinstance(data, (SUEWSConfig, Mapping)):
            return {
                "water_use_modelled": True,
                "snow_active": True,
                "soil_observed": True,
                "stebbs_active": True,
                "stebbs_shared_active_fields": frozenset(),
                "stebbs_setpoint_profile_active": stebbs_setpoint_profile_active,
                "ehc_active": True,
                "ehc_implicit_active": True,
                "ohm_active": True,
                "spartacus_active": True,
                "vertical_layers_active": True,
                "emissions_active": True,
                "roughness_in_active": True,
                "lambda_c_active": True,
                "rsl_method_code": None,
            }
        phys = cls._extract_physics_from_config_data(data)
        sh_code = resolve_storage_heat_code(phys)
        ehc_coupling = resolve_ehc_coupling_code(phys)
        nrad_code = resolve_net_radiation_code(phys)
        em_code = resolve_emissions_code(phys)
        mom_code = resolve_roughness_mom_code(phys)
        rsl_code = resolve_rsl_code(phys)
        ehc_active = sh_code is None or sh_code == 5
        ehc_implicit_active = ehc_active and (
            ehc_coupling is None or ehc_coupling != 0
        )
        return {
            "water_use_modelled": cls._resolve_water_use_modelled_for_context(data),
            "snow_active": cls._resolve_snow_active_for_context(data),
            "soil_observed": cls._resolve_soil_moisture_observed_for_context(data),
            "stebbs_active": cls._resolve_stebbs_active_for_context(data),
            "stebbs_shared_active_fields": cls._resolve_stebbs_shared_temp_fields_for_context(
                data
            ),
            "stebbs_setpoint_profile_active": stebbs_setpoint_profile_active,
            "ehc_active": ehc_active,
            "ehc_implicit_active": ehc_implicit_active,
            "ohm_active": is_ohm_active_for_storage_heat(sh_code),
            "spartacus_active": is_spartacus_active_for_net_radiation(nrad_code),
            "vertical_layers_active": is_vertical_layers_active(sh_code, nrad_code),
            "emissions_active": is_anthropogenic_emissions_active(em_code),
            "roughness_in_active": is_roughness_in_active(mom_code, rsl_code),
            "lambda_c_active": is_lambda_c_active(sh_code),
            "rsl_method_code": rsl_code,
        }

    @classmethod
    @contextmanager
    def _scheme_validation_context(
        cls,
        *,
        water_use_modelled: bool,
        snow_active: bool,
        soil_observed: bool,
        stebbs_active: bool = True,
        stebbs_shared_active_fields: frozenset[str] = frozenset(),
        stebbs_setpoint_profile_active: bool | None = None,
        ehc_active: bool = True,
        ehc_implicit_active: bool = True,
        ohm_active: bool = True,
        spartacus_active: bool = True,
        vertical_layers_active: bool = True,
        emissions_active: bool = True,
        roughness_in_active: bool = True,
        lambda_c_active: bool = True,
        rsl_method_code: int | None = None,
    ):
        """Propagate scheme activation flags into nested model/site/surface/state validators."""
        from .human_activity import _IRRIGATION_MODELLED_CONTEXT
        from .model import _MODEL_PHYSICS_INACTIVE_STASH
        from .surface import _BUILDING_LAYER_INACTIVE_STASH

        tok_phys_stash = _MODEL_PHYSICS_INACTIVE_STASH.set(None)
        tok_bl_stash = _BUILDING_LAYER_INACTIVE_STASH.set(None)
        tok_irr = _IRRIGATION_MODELLED_CONTEXT.set(water_use_modelled)
        tok_snow = _SNOW_ACTIVE_CONTEXT.set(snow_active)
        tok_soil = _SOIL_OBSERVED_CONTEXT.set(soil_observed)
        tok_stebbs = _STEBBS_ACTIVE_CONTEXT.set(stebbs_active)
        tok_stebbs_setpoint = _STEBBS_SETPOINT_PROFILE_ACTIVE_CONTEXT.set(
            stebbs_setpoint_profile_active
        )
        tok_stebbs_shared = _STEBBS_SHARED_ACTIVE_FIELDS.set(
            stebbs_shared_active_fields
        )
        tok_ehc = _EHC_ACTIVE_CONTEXT.set(ehc_active)
        tok_ehc_imp = _EHC_IMPLICIT_CONTEXT.set(ehc_implicit_active)
        tok_ohm = _OHM_ACTIVE_CONTEXT.set(ohm_active)
        tok_spartacus = _SPARTACUS_ACTIVE_CONTEXT.set(spartacus_active)
        tok_vl = _VERTICAL_LAYERS_ACTIVE_CONTEXT.set(vertical_layers_active)
        tok_em = _EMISSIONS_ACTIVE_CONTEXT.set(emissions_active)
        tok_rough = _ROUGHNESS_IN_ACTIVE_CONTEXT.set(roughness_in_active)
        tok_lambda = _LAMBDA_C_ACTIVE_CONTEXT.set(lambda_c_active)
        tok_rsl = _RSL_METHOD_CONTEXT.set(rsl_method_code)
        try:
            yield
        finally:
            _RSL_METHOD_CONTEXT.reset(tok_rsl)
            _LAMBDA_C_ACTIVE_CONTEXT.reset(tok_lambda)
            _ROUGHNESS_IN_ACTIVE_CONTEXT.reset(tok_rough)
            _EMISSIONS_ACTIVE_CONTEXT.reset(tok_em)
            _VERTICAL_LAYERS_ACTIVE_CONTEXT.reset(tok_vl)
            _SPARTACUS_ACTIVE_CONTEXT.reset(tok_spartacus)
            _OHM_ACTIVE_CONTEXT.reset(tok_ohm)
            _EHC_IMPLICIT_CONTEXT.reset(tok_ehc_imp)
            _EHC_ACTIVE_CONTEXT.reset(tok_ehc)
            _STEBBS_SHARED_ACTIVE_FIELDS.reset(tok_stebbs_shared)
            _STEBBS_SETPOINT_PROFILE_ACTIVE_CONTEXT.reset(tok_stebbs_setpoint)
            _STEBBS_ACTIVE_CONTEXT.reset(tok_stebbs)
            _SOIL_OBSERVED_CONTEXT.reset(tok_soil)
            _SNOW_ACTIVE_CONTEXT.reset(tok_snow)
            _IRRIGATION_MODELLED_CONTEXT.reset(tok_irr)
            _BUILDING_LAYER_INACTIVE_STASH.reset(tok_bl_stash)
            _MODEL_PHYSICS_INACTIVE_STASH.reset(tok_phys_stash)

    @model_validator(mode="wrap")
    @classmethod
    def _contextualise_irrigation_validation(
        cls, data: Any, handler: Any
    ) -> "SUEWSConfig":
        """Propagate model.physics scheme switches into nested model/site/surface/state validation."""
        with cls._scheme_validation_context(**cls._resolve_scheme_context_kwargs(data)):
            return handler(data)

    @model_validator(mode="before")
    @classmethod
    def _reject_unknown_top_level_keys(cls, values):
        """Reject unknown top-level keys instead of silently retaining them.

        gh#1530 follow-up: with ``extra="allow"`` a typo such as ``site:``
        would be kept as an inert extra attribute and the user's data
        silently ignored. Underscore-prefixed keys are the reserved internal
        bookkeeping namespace (``_yaml_path``, ``_auto_generate_annotated``,
        ``_yaml_raw``, ``_validation_summary``, ``_source_schema_version``)
        and round-trip freely.
        """
        if isinstance(values, dict):
            unknown = [
                key
                for key in values
                if key not in cls.model_fields
                and not str(key).startswith("_")
            ]
            if unknown:
                valid = ", ".join(sorted(cls.model_fields))
                raise ValueError(
                    f"Unknown top-level configuration key(s): "
                    f"{', '.join(map(repr, unknown))}. Valid keys: {valid}"
                )
        return values

    @classmethod
    def _older_file_refusal(cls, values: dict, exc: ValueError) -> ValueError:
        """Add the conversion hint to a refusal when the file is not labelled current.

        Radiation memory and continuation-state placeholders are what older
        releases wrote, so in an unlabelled or older-labelled mapping the
        refusal also says how to convert the file.
        """
        from ..configuration import CURRENT_SCHEMA_VERSION

        # A mapping converted on load carries the label it was written with.
        label = values.get("_source_schema_version", values.get("schema_version"))
        if label is not None and str(label) == CURRENT_SCHEMA_VERSION:
            return exc
        hint = cls._drift_hint(values, had_signature=label is not None)
        return ValueError(f"{exc}\n\n{hint}")

    @model_validator(mode="before")
    @classmethod
    def _prepare_radiation_memory_input(cls, values):
        """Refuse fresh-run radiation memory; older labels are converted first."""
        if not isinstance(values, dict):
            return values
        sites = values.get("sites")
        if not isinstance(sites, list):
            return values
        for site in sites:
            if isinstance(site, dict):
                try:
                    InitialStates.reject_radiation_memory_input(site.get("initial_states"))
                except ValueError as exc:
                    raise cls._older_file_refusal(values, exc) from exc
        return values

    @model_validator(mode="before")
    @classmethod
    def _prepare_continuation_state_input(cls, values):
        """Refuse fresh-run continuation state; older labels are converted first."""
        if not isinstance(values, dict):
            return values
        sites = values.get("sites")
        if not isinstance(sites, list):
            return values
        for site in sites:
            if isinstance(site, dict):
                try:
                    InitialStates.reject_continuation_state_input(site.get("initial_states"))
                except ValueError as exc:
                    raise cls._older_file_refusal(values, exc) from exc
        return values

    name: str = Field(
        default="sample config",
        description="Name of the SUEWS configuration",
        json_schema_extra={"display_name": "Configuration Name"},
    )
    schema_version: Optional[str] = Field(
        default=None,
        description="Configuration schema version (for example, '2025.12'). Only changes when configuration structure changes.",
        json_schema_extra={"display_name": "Schema Version"},
    )
    description: str = Field(
        default="this is a sample config for testing purposes ONLY - values are not realistic",
        description="Description of this SUEWS configuration",
        json_schema_extra={"display_name": "Configuration Description"},
    )
    strict_initial_state_bounds: bool = Field(
        default=True,
        description=(
            "Enforce that initial-state values (e.g. initial albedo) lie within "
            "their seasonal parameter ranges. Set to False by suews-convert for "
            "legacy table sets whose source data carries faithful out-of-range "
            "initial conditions the legacy Fortran never enforced; relaxing the "
            "check then logs a warning instead of failing validation."
        ),
        json_schema_extra={"display_name": "Strict Initial-State Bounds"},
    )
    model: Model = Field(
        default_factory=Model,
        description="Model control and physics parameters",
        json_schema_extra={"display_name": "Model Parameters", "authored_when": {"any_of": [[]]}},
    )
    sites: List[Site] = Field(
        default_factory=list,
        description="List of sites to simulate",
        min_length=1,
        json_schema_extra={"display_name": "Sites", "authored_when": {"any_of": [[]]}},
    )

    def _iter_drainage_coefficient_issues(
        self, *, for_execution: bool = False
    ) -> list[dict[str, str]]:
        """Check current inputs; sparse construction is not an execution contract."""
        issues = []

        def add_issue(path, field, message):
            issues.append({
                "error_text": f"{path}.{field}: {message}",
                "path": path.replace(".", "/"),
                "param": field,
                "message": message,
                "fix": "Supply the identified input; no drainage equation or coefficient is inferred",
            })

        for i, site in enumerate(self.sites):
            for name in NON_WATER_SURFACES:
                surface = getattr(site.properties.land_cover, name)
                if _unwrap_value(surface.sfr) <= 0:
                    continue
                path = f"sites[{i}].properties.land_cover.{name}"
                params = surface.storage_drain_params
                absent = params is None or params.is_placeholder()
                if absent:
                    # Construction and annotation accept an omitted block even
                    # when area is explicit. Only an engine handoff requires it.
                    if for_execution:
                        add_issue(
                            path, "storage_drain_params",
                            "Missing drainage block for an active non-water surface",
                        )
                    continue
                path += ".storage_drain_params"
                equation = _unwrap_value(params.drain_eq)
                if not (
                    isinstance(equation, (int, float))
                    and not isinstance(equation, bool)
                    and -(2**31) <= equation <= 2**31 - 1
                    and equation == int(equation)
                ):
                    add_issue(
                        path, "drain_eq",
                        "Drainage selector must be an exact 32-bit integer",
                    )
                    continue
                if equation not in (1, 2, 3):
                    # Existing integer selectors outside 1-3 retain their prior
                    # transport. Their scientific meaning is not defined here.
                    continue
                for field in ("drain_coef_1", "drain_coef_2"):
                    value = _unwrap_value(getattr(params, field))
                    if (
                        isinstance(value, (int, float))
                        and not isinstance(value, bool)
                        and math.isfinite(value)
                    ):
                        continue
                    add_issue(
                        path, field,
                        "A finite drainage coefficient is required for an active "
                        "non-water surface using drain_eq 1, 2 or 3; explicit zero is allowed",
                    )
        return issues

    @model_validator(mode="after")
    def _validate_soil_observation(self) -> "SUEWSConfig":
        """Observed content must represent every contributing whole soil store.

        This scientific guard is unconditional when ``soil_moisture == 1``,
        including when optional input checks are disabled. Zero-area surfaces
        do not contribute. When ``soil_moisture != 1``, observed-soil
        parameters are inactive and not enforced.
        """
        sm_code = resolve_soil_moisture_code(
            getattr(getattr(self.model, "physics", None), "soil_moisture", None)
        )
        if sm_code != 1:
            return self
        signatures = []
        for site in self.sites:
            obs = site.properties.soil_observation
            if obs is None:
                raise ValueError("Observed soil moisture requires soil_observation layer bounds")
            raw_depth = _unwrap_value(obs.layer_depth)
            if not is_finite_real_number(raw_depth) or float(raw_depth) <= 0:
                raise ValueError(
                    "Observed soil moisture requires finite positive soil_observation.layer_depth"
                )
            depth = float(raw_depth)
            raw_top = _unwrap_value(obs.layer_top)
            if not is_finite_real_number(raw_top) or float(raw_top) < 0:
                raise ValueError(
                    "Observed soil moisture requires finite non-negative soil_observation.layer_top"
                )
            top = float(raw_top)
            if abs(top) > 1e-6:
                raise ValueError("Observed soil moisture requires a whole-store layer with layer_top zero")
            raw_snr = _unwrap_value(obs.soil_not_rocks)
            if not is_finite_real_number(raw_snr) or not (0.0 < float(raw_snr) <= 1.0):
                raise ValueError(
                    "Observed soil moisture requires soil_observation.soil_not_rocks in (0, 1]"
                )
            raw_bd = _unwrap_value(obs.bulk_density)
            if raw_bd is not None and (
                not is_finite_real_number(raw_bd) or float(raw_bd) <= 0
            ):
                raise ValueError(
                    "Observed soil moisture requires finite positive soil_observation.bulk_density"
                )
            area = capacity = field_content = 0.0
            fc_problems = []
            for name in ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil"):
                surface = getattr(site.properties.land_cover, name)
                fraction = float(_unwrap_value(surface.sfr))
                if fraction <= 0:
                    continue
                d = _unwrap_value(surface.soil_depth)
                c = _unwrap_value(surface.soil_store_capacity)
                fc = _unwrap_value(surface.soil_field_capacity)
                if d is None or not is_finite_real_number(d) or float(d) <= 0:
                    raise ValueError(f"{name}: observed soil moisture requires finite positive soil_depth")
                if abs(depth - d / 1000.0) > 1e-6:
                    raise ValueError(
                        f"Observed soil moisture layer_depth {depth:g} m must match the "
                        "soil_depth of every non-water surface with positive fraction: "
                        f"{name}.soil_depth is {d:g} mm ({d / 1000.0:g} m). Set "
                        f"soil_observation.layer_depth (suews convert --layer-depth) to "
                        f"{d / 1000.0:g}, or correct soil_depth."
                    )
                if c is None or not is_finite_real_number(c) or float(c) <= 0:
                    raise ValueError(f"{name}: observed soil moisture requires finite positive soil_store_capacity")
                if (
                    fc is None
                    or not is_finite_real_number(fc)
                    or not 0 < float(fc) <= 1
                    or float(fc) * float(d) < float(c)
                ):
                    # rho_w theta_fc d >= C with d in mm and C in kg m-2 is fc * d >= C.
                    minimum = math.ceil(c / d * 1e4) / 1e4
                    state = (
                        "missing"
                        if fc is None
                        else f"{fc:g}"
                        if isinstance(fc, (int, float)) and not isinstance(fc, bool)
                        else repr(fc)
                    )
                    fc_problems.append(
                        f"{name} ({state}; soil_depth {d:g} mm, soil_store_capacity "
                        f"{c:g} kg m-2, needs at least {minimum:g})"
                    )
                    continue
                area += fraction
                capacity += fraction * c
                field_content += fraction * fc * d
            if fc_problems:
                raise ValueError(
                    "Observed soil moisture requires land_cover.<surface>.soil_field_capacity "
                    "(volumetric liquid-water content at field capacity, m3 m-3) in (0, 1] on "
                    "every non-water surface with positive fraction, such that 1000 kg m-3 x "
                    "soil_field_capacity x soil_depth >= soil_store_capacity. Add or correct it "
                    "for: " + "; ".join(fc_problems)
                )
            if area <= 0:
                raise ValueError("Observed soil moisture requires positive non-water area")
            signatures.append((top, depth, capacity / area, field_content / area))
        if signatures and any(not np.allclose(signatures[0], item, rtol=0, atol=1e-6) for item in signatures[1:]):
            raise ValueError("Shared forcing requires matching soil-observation bounds and bulk soil-store capacity; run incompatible grids separately.")
        return self

    # Class-level constant for STEBBS validation parameters
    STEBBS_REQUIRED_PARAMS: ClassVar[List[str]] = [
        "convection_coefficient_wall_internal",
        "convection_coefficient_roof_internal",
        "convection_coefficient_internal_mass",
        "convection_coefficient_ground_floor_internal",
        "convection_coefficient_window_internal",
        "convection_coefficient_wall_external",
        "convection_coefficient_roof_external",
        "convection_coefficient_window_external",
        "depth_ground",
        "thermal_conductivity_ground",
        "threshold_metabolism",
        "ratio_latent_sensible",
        "daylight_control",
        "threshold_lighting_illuminance",
        "internal_shading",
        *STEBBS_SHADING_REQUIRED_MODES,
        "profile_appliance",
        "power_density_lighting",
        "efficiency_heating_system_air",
        "destination_waste_heat",
        "fraction_convective_heating",
        "max_power_cooling_system_air",
        "efficiency_cooling_system_air",
        "rate_ventilation",
        "temperature_air_outdoor_initial",
        "temperature_air_indoor_initial",
        "temperature_air_annual_mean",
        "temperature_air_month_mean_diffmax",
        "thickness_hot_water_tank_wall",
        "temperature_mains_water",
        "surface_area_hot_water_tank",
        "setpoint_temperature_heating_water",
        "emissivity_hot_water_tank_wall",
        "thickness_hot_water_vessel_wall",
        "volume_hot_water",
        "surface_area_hot_water",
        "rate_flow_hot_water",
        "profile_flow_hot_water",
        "specific_heat_capacity_hot_water",
        "specific_heat_capacity_hot_water_tank_wall",
        "specific_heat_capacity_hot_water_vessel_wall",
        "density_hot_water",
        "density_hot_water_tank_wall",
        "density_hot_water_vessel_wall",
        "conductivity_hot_water_tank_wall",
        "convection_coefficient_hot_water_tank_wall_internal",
        "convection_coefficient_hot_water_tank_wall_external",
        "conductivity_hot_water_vessel_wall",
        "convection_coefficient_hot_water_tank_vessel_internal",
        "convection_coefficient_hot_water_tank_vessel_external",
        "emissivity_hot_water_vessel_wall",
        "efficiency_heating_system_water",
    ]

    ARCHETYPE_REQUIRED_PARAMS: ClassVar[List[str]] = [
        "archetype_name",
        "archetype_building_count",
        "occupants",
        "profile_metabolism",
        "archetype_height",
        "area_footprint",
        "area_wall_external",
        "ratio_internal_mass_volume",
        "area_internal_mass",
        "ratio_window_to_wall",
        "thickness_wall",
        "conductivity_wall",
        "density_wall",
        "specific_heat_capacity_wall",
        "fraction_heat_capacity_wall_external",
        "emissivity_wall_external",
        "emissivity_wall_internal",
        "transmissivity_wall_external",
        "absorptivity_wall_external",
        "reflectivity_wall_external",
        "thickness_roof",
        "conductivity_roof",
        "density_roof",
        "specific_heat_capacity_roof",
        "emissivity_roof_external",
        "emissivity_roof_internal",
        "transmissivity_roof_external",
        "absorptivity_roof_external",
        "reflectivity_roof_external",
        "thickness_ground_floor",
        "conductivity_ground_floor",
        "density_ground_floor",
        "specific_heat_capacity_ground_floor",
        "thickness_window",
        "conductivity_window",
        "density_window",
        "specific_heat_capacity_window",
        "emissivity_window_external",
        "emissivity_window_internal",
        "transmissivity_window_external",
        "absorptivity_window_external",
        "reflectivity_window_external",
        "density_internal_mass",
        "specific_heat_capacity_internal_mass",
        "emissivity_internal_mass",
        "max_power_heating_system_air",
        "volume_hot_water_tank",
        "max_power_heating_system_water",
        "setpoint_temperature_heating_air",
        "setpoint_temperature_cooling_air",
        "profile_setpoint_temperature_heating_air",
        "profile_setpoint_temperature_cooling_air",
    ]

    # Sort the filtered columns numerically
    @staticmethod
    def sort_key(col):
        try:
            return (col[0], ast.literal_eval(col[1]))
        except ValueError:
            return (col[0], col[1])

    @model_validator(mode="after")
    def validate_parameter_completeness(self) -> "SUEWSConfig":
        """
        Validate all parameters after full construction.

        This method is called after all values have been populated from YAML or other sources.
        It performs comprehensive validation of the configuration, including:
            - Summarizing validation issues
            - Running standard site-by-site checks
            - Running conditional validations (e.g., STEBBS, RSL, StorageHeat, SPARTACUS)
            - Checking for critical null physics parameters
            - Displaying a summary of warnings if present

        Returns
        -------
        SUEWSConfig
            The validated SUEWSConfig instance.

        Raises
        ------
        ValueError
            If any critical validation errors are found (e.g., missing required parameters).
        """
        ### 1) Initialize the summary of validation issues
        self._validation_summary = {
            "total_warnings": 0,
            "sites_with_issues": [],
            "issue_types": set(),
            "yaml_path": getattr(self, "_yaml_path", None),
            "detailed_messages": [],
            "info_messages": [],
        }

        ### 2) Run the standard site-by-site checks
        for i, site in enumerate(self.sites):
            self._validate_site_parameters(site, site_index=i)

        ### 3) Run any conditional validations (e.g. STEBBS when stebbs_method==1)
        cond_issues = self._validate_conditional_parameters()

        ### 4) Check for critical null physics parameters (top-level ModelPhysics switches)
        critical_nulls = self._check_critical_null_physics_params()

        ### 4b) Check for critical null site-level parameters (gh#1333)
        critical_site_nulls = self._check_critical_null_site_params()

        # 4c) Check for explicit zero soil_depth on active positive-capacity surfaces
        zero_soil_depth_issues = self._check_zero_soil_depth_params()

        # 4d) Check for non-positive or non-finite lai_max on active vegetated surfaces
        active_veg_lai_max_issues = self._check_active_veg_lai_max_params()

        ### 5) If we have either conditional issues or critical nulls, raise validation error
        all_critical_issues = []
        if cond_issues:
            all_critical_issues.extend(cond_issues)
        if critical_nulls:
            all_critical_issues.extend(critical_nulls)
        if critical_site_nulls:
            all_critical_issues.extend(critical_site_nulls)
        if zero_soil_depth_issues:
            all_critical_issues.extend(zero_soil_depth_issues)
        if active_veg_lai_max_issues:
            all_critical_issues.extend(active_veg_lai_max_issues)
        # Collect declared drainage defects here, after the existing checks,
        # so one new contract cannot hide other actionable errors or prevent
        # auto-generated annotated YAML on the failure path.
        all_critical_issues.extend(
            issue["error_text"] for issue in self._iter_drainage_coefficient_issues()
        )
        # Irrigation weekday flags are checked against this configuration's
        # water-use method on every construction, not only on user-shaped
        # input: the rule is about values, not about which keys were given.
        all_critical_issues.extend(
            issue["error_text"] for issue in self._iter_daywat_flag_issues()
        )

        if all_critical_issues:
            # Preserve the annotated-YAML UX on the failure path: if the caller
            # asked for auto-generation, emit it before raising so users get a
            # template alongside the error message (gh#1333).
            yaml_path = getattr(self, "_yaml_path", None)
            auto_generate = getattr(self, "_auto_generate_annotated", False)
            if (
                auto_generate
                and yaml_path
                and Path(yaml_path).exists()
                and not exit_gate.REVALIDATING.get()
            ):
                try:
                    generated_path = self.generate_annotated_yaml(yaml_path)
                    logger_supy.info(
                        f"Annotated YAML file generated: {generated_path}"
                    )
                except Exception as exc:  # pragma: no cover - best-effort UX
                    logger_supy.warning(
                        f"Annotated YAML generation failed: {exc}"
                    )

            # Put each critical issue on its own line for readability
            error_message = "\n".join(all_critical_issues)
            raise ValueError(f"Critical validation failed:\n{error_message}")

        ### 4) If there were any warnings, show the summary (only for non-conditional issues)
        if (
            self._validation_summary["total_warnings"] > 0
            and not exit_gate.REVALIDATING.get()
        ):
            self._show_validation_summary()

        return self

    @model_validator(mode="after")
    def validate_schema_compatibility(self) -> "SUEWSConfig":
        """
        Check if the configuration schema version is compatible.

        Issues a warning if the schema version used in the configuration
        does not match the current supported schema version.

        Notes
        -----
        - If `schema_version` is not specified, it will be set to the current schema version.
        - Compatibility is checked using `validate_schema_version` from the schema module.
        - Any mismatch or compatibility concern will be logged as a warning.

        Returns
        -------
        SUEWSConfig
            The validated SUEWSConfig instance (self).
        """
        from ..configuration import validate_schema_version, CURRENT_SCHEMA_VERSION

        # If no schema version specified, set to current
        if self.schema_version is None:
            self.schema_version = CURRENT_SCHEMA_VERSION

        # Validate compatibility (will warn if incompatible)
        validate_schema_version(self.schema_version, strict=False)

        # Log to detailed messages for validation summary if needed
        if (
            hasattr(self, "_validation_summary")
            and self.schema_version != CURRENT_SCHEMA_VERSION
        ):
            self._validation_summary["detailed_messages"].append(
                f"Schema version: Config uses {self.schema_version}, current is {CURRENT_SCHEMA_VERSION}"
            )

        return self

    @model_validator(mode="after")
    def validate_model_output_config(self) -> "SUEWSConfig":
        """Validate output configuration, especially frequency vs timestep.

        Ensures the output frequency specified on
        :class:`~supy.data_model.core.model.OutputControl` is positive
        and an integer multiple of the model timestep.

        Returns
        -------
        SUEWSConfig
            The validated SUEWSConfig instance.

        Raises
        ------
        ValueError
            If output frequency is not positive or not a multiple of
            timestep.
        """
        output_control = self.model.control.output
        if output_control.freq is not None:
            if output_control.freq <= 0:
                raise ValueError(
                    f"Output frequency must be positive, got {output_control.freq}s"
                )

            # tstep is FlexibleRefValue: unwrap a RefValue form before the
            # modulo check (gh#1530 follow-up)
            tstep = self.model.control.tstep
            tstep = getattr(tstep, "value", tstep)
            if output_control.freq % tstep != 0:
                raise ValueError(
                    f"Output frequency ({output_control.freq}s) must be a multiple of timestep ({tstep}s)"
                )
        return self

    @model_validator(mode="after")
    def validate_model_output_timestamp_reference(self) -> "SUEWSConfig":
        """Validate output timestamp reference against site timezone fields."""
        timestamp_reference = self.model.control.output.timestamp_reference
        if timestamp_reference == OutputTimestampReference.FOLLOW:
            return self

        errors = []
        for site_index, site in enumerate(self.sites):
            site_name = getattr(site, "name", f"Site {site_index + 1}")
            if not site.properties:
                continue

            timezone_val = _unwrap_value(site.properties.timezone)
            is_zero_offset = False
            try:
                is_zero_offset = float(timezone_val) == 0.0
            except (TypeError, ValueError):
                pass

            if timestamp_reference in {
                OutputTimestampReference.LOCAL_STANDARD_TIME,
                OutputTimestampReference.DAYLIGHT,
            } and is_zero_offset:
                warnings.warn(
                    f"{site_name}: output.timestamp_reference={timestamp_reference.value!r} "
                    "uses a zero UTC offset, so labels will match UTC except "
                    "for any daylight-saving adjustment.",
                    UserWarning,
                    stacklevel=2,
                )

            if timestamp_reference != OutputTimestampReference.DAYLIGHT:
                continue

            anthro = site.properties.anthropogenic_emissions
            startdls_val = _unwrap_value(anthro.startdls)
            enddls_val = _unwrap_value(anthro.enddls)
            if startdls_val is None or enddls_val is None:
                errors.append(
                    f"{site_name}: output.timestamp_reference='daylight' requires "
                    "both anthropogenic_emissions.startdls and "
                    "anthropogenic_emissions.enddls."
                )

        if errors:
            raise ValueError(
                "Output timestamp reference validation failed: " + "; ".join(errors)
            )
        return self

    @model_validator(mode="after")
    def validate_model_radiation_method(self) -> "SUEWSConfig":
        """
        Validate radiation method configuration compatibility with forcing file.

        This validator checks that the selected net radiation method is compatible
        with the provided forcing file. Specifically, it warns if
        `net_radiation_method=1` (which requires observed Ldown) is used with a
        sample forcing file that typically lacks Ldown data.

        Returns
        -------
        SUEWSConfig
            The validated SUEWSConfig instance.

        Warns
        -----
        UserWarning
            If net_radiation_method=1 is used with a sample forcing file.
        """
        # Use the helper for consistent unwrapping
        net_radiation_method_val = _unwrap_value(self.model.physics.net_radiation)
        forcing_file_val = _unwrap_value(self.model.control.forcing.file)

        # Check for the sample forcing file - this is still based on filename
        # TODO: Future improvement - add a flag to indicate sample forcing or check actual column presence
        # For now, we check both common sample forcing filenames
        sample_forcing_names = ["forcing.txt", "sample_forcing.txt", "test_forcing.txt"]

        if net_radiation_method_val == 1 and any(
            name in str(forcing_file_val).lower() for name in sample_forcing_names
        ):
            import warnings

            warnings.warn(
                f"NetRadiationMethod is set to 1 (using observed Ldown) with what appears to be a sample forcing file '{forcing_file_val}'. "
                "Sample forcing files typically lack observed Ldown data. "
                "If this is sample data, use net_radiation_method = 3. "
                "If this is real data with Ldown, consider renaming the file to avoid this warning.",
                UserWarning,
                stacklevel=2,
            )
        return self

    @model_validator(mode="after")
    def warn_initial_soilstore_against_capacity(self) -> "SUEWSConfig":
        """Warn when an explicit initial ``soilstore`` sits oddly against capacity.

        Any initial ``soilstore`` from zero to ``soil_store_capacity`` loads
        (gh#2697). For each active (``sfr > 0``) non-water surface whose
        ``soilstore`` was supplied explicitly, this warns that the soil
        starts dry when the capacity is positive and the store is below
        :data:`SOILSTORE_DRY_START_MM`, and that the store is inconsistent
        when the capacity is zero and the store is positive (zero is then
        the only consistent value). The supplied value is kept in both
        cases; omitted values (default 150 mm) are left to the validator's
        ``soilstore_initialisation`` and ``land_cover`` rules.

        Returns
        -------
        SUEWSConfig
            The unchanged instance.

        Warns
        -----
        UserWarning
            For each surface that starts dry or holds soil water it has no
            capacity for.
        """
        for i, site in enumerate(self.sites or []):
            if not isinstance(site, Site):
                continue
            land_cover = getattr(site.properties, "land_cover", None)
            initial_states = site.initial_states
            if land_cover is None or initial_states is None:
                continue
            site_label = self._format_site_label(site, i)
            for surface_name in NON_WATER_SURFACES:
                surface = getattr(land_cover, surface_name, None)
                state = getattr(initial_states, surface_name, None)
                if surface is None or state is None:
                    continue
                if "soilstore" not in state.model_fields_set:
                    continue
                sfr = self._extract_numeric_scalar(getattr(surface, "sfr", None))
                cap = self._extract_numeric_scalar(
                    getattr(surface, "soil_store_capacity", None)
                )
                store = self._extract_numeric_scalar(state.soilstore)
                if (
                    sfr is None
                    or cap is None
                    or store is None
                    or not (
                        math.isfinite(sfr)
                        and math.isfinite(cap)
                        and math.isfinite(store)
                    )
                    or not (sfr > 0)
                ):
                    continue
                path = f"{site_label}, initial_states.{surface_name}.soilstore"
                if (
                    cap > 0
                    and 0.0 <= store <= cap
                    and store < SOILSTORE_DRY_START_MM
                ):
                    warnings.warn(
                        f"{path} = {store:g} mm is below "
                        f"{SOILSTORE_DRY_START_MM:g} mm, so the {surface_name} "
                        f"soil starts dry (soil_store_capacity = {cap:g} mm). "
                        "The supplied value is kept.",
                        UserWarning,
                        stacklevel=2,
                    )
                elif cap == 0 and store > 0:
                    warnings.warn(
                        f"{path} = {store:g} mm exceeds soil_store_capacity = 0 "
                        f"on {surface_name}; 0 is the only initial soilstore "
                        "consistent with a zero capacity. The supplied value "
                        "is kept.",
                        UserWarning,
                        stacklevel=2,
                    )
        return self

    @model_validator(mode="after")
    def validate_site_required_fields(self) -> "SUEWSConfig":
        """
        Validate that all sites have required fields with valid values.

        This validator ensures that each site in the configuration has all critical
        required fields present and valid. It checks for the presence of essential
        site properties, validates RefValue wrappers, and enforces physical constraints.

        Parameters
        ----------
        self : SUEWSConfig
            The SUEWSConfig instance being validated.

        Returns
        -------
        SUEWSConfig
            The validated SUEWSConfig instance.

        Raises
        ------
        ValueError
            If any required field is missing or invalid, or if physical constraints are violated.

        Notes
        -----
        - Required fields include: lat, lng, alt, timezone, surfacearea, z, z0m_in, zdm_in,
          pipecapacity, runofftowater, lumps, spartacus, conductance,
          irrigation, anthropogenic_emissions, snow, land_cover, vertical_layers.
        - RefValue wrappers are unwrapped to check for None values.
        - Enforces z0m_in < zdm_in physical constraint.
        """
        from .type import RefValue  # Import here to avoid circular import

        errors = []

        physics = getattr(getattr(self, "model", None), "physics", None)
        snow_code = resolve_snow_use_code(getattr(physics, "snow_use", None))
        sh_code = resolve_storage_heat_code(physics)
        nrad_code = resolve_net_radiation_code(physics)
        mom_code = resolve_roughness_mom_code(physics)
        rsl_code = resolve_rsl_code(physics)

        spartacus_active = is_spartacus_active_for_net_radiation(nrad_code)
        vertical_layers_active = is_vertical_layers_active(sh_code, nrad_code)
        roughness_in_active = is_roughness_in_active(mom_code, rsl_code)

        # Always-required site fields plus model-level scheme-gated fields.
        # `conductance` stays unconditionally required because Fortran
        # `update_debug_info` (`suews_ctrl_driver.f95`) and `SurfaceResistance`
        # (`suews_phys_resist.f95`) as well as Rust `apply_conductance_overrides`
        # (`yaml_config.rs`) read it regardless of vegetation fraction.
        base_required_fields = [
            "lat",
            "lng",
            "alt",
            "timezone",
            "surfacearea",
            "z",
            "lumps",
            "conductance",
            "irrigation",
            "anthropogenic_emissions",
            "land_cover",
        ]
        if roughness_in_active:
            base_required_fields.extend(["z0m_in", "zdm_in"])
        if spartacus_active:
            base_required_fields.append("spartacus")
        if vertical_layers_active:
            base_required_fields.append("vertical_layers")
        if snow_code is None or snow_code != 0:
            base_required_fields.append("snow")

        for i, site in enumerate(self.sites):
            if not site.properties:
                errors.append(
                    f"Site {i} ({getattr(site, 'name', 'unnamed')}) is missing properties"
                )
                continue

            site_name = getattr(site, "name", f"Site {i}")
            lc = getattr(site.properties, "land_cover", None)

            site_required_fields = list(base_required_fields)
            if site_non_water_active(lc):
                site_required_fields.append("pipecapacity")
            if site_runoff_to_water_active(lc):
                site_required_fields.append("runofftowater")

            # Check required fields
            for field in site_required_fields:
                value = getattr(site.properties, field, None)
                if value is None:
                    errors.append(f"{site_name}: Required field '{field}' is missing")
                elif isinstance(value, RefValue) and value.value is None:
                    errors.append(f"{site_name}: Required field '{field}' has no value")

            # Additional physical constraint validation (only when z0m_in/zdm_in are consumed)
            if (
                roughness_in_active
                and site.properties.z0m_in is not None
                and site.properties.zdm_in is not None
            ):
                z0m_val = _unwrap_value(site.properties.z0m_in)
                zdm_val = _unwrap_value(site.properties.zdm_in)
                if (
                    is_finite_real_number(z0m_val)
                    and is_finite_real_number(zdm_val)
                    and float(z0m_val) >= float(zdm_val)
                ):
                    errors.append(
                        f"{site_name}: z0m_in ({z0m_val}) must be less than zdm_in ({zdm_val})"
                    )

        if errors:
            raise ValueError("; ".join(errors))

        return self

    @model_validator(mode="after")
    def validate_snow_parameters(self) -> "SUEWSConfig":
        """
        Validate snow parameters and initial snow states when ``snow_use != 0``.

        When ``model.physics.snow_use == 0`` (disabled), snow-scheme parameter
        and snow-state constraints are skipped so inactive configurations are
        never blocked by unused snow parameters. When ``snow_use != 0``, all
        physical bounds and cross-field constraints are strictly enforced across
        construction, live mutations, and engine handoff.
        """
        snow_code = resolve_snow_use_code(
            getattr(getattr(self.model, "physics", None), "snow_use", None)
        )
        ground_surfaces = (
            "paved",
            "bldgs",
            "evetr",
            "dectr",
            "grass",
            "bsoil",
            "water",
        )
        if snow_code == 0:
            non_finite_errors = []
            for i, site in enumerate(self.sites):
                site_name = getattr(site, "name", f"Site {i}")
                snow_params = (
                    getattr(site.properties, "snow", None)
                    if getattr(site, "properties", None) is not None
                    else None
                )
                if snow_params is not None:
                    for field_name in SnowParams._SNOW_ALL_SCALAR_FIELDS:
                        val = _unwrap_value(getattr(snow_params, field_name, None))
                        if (
                            isinstance(val, (int, float, np.number))
                            and not isinstance(val, (bool, np.bool_))
                            and not math.isfinite(float(val))
                        ):
                            non_finite_errors.append(
                                f"{site_name}: snow.{field_name} ({val!r}) must be finite"
                            )
                init_states = getattr(site, "initial_states", None)
                if init_states is not None:
                    snowalb_val = _unwrap_value(getattr(init_states, "snowalb", None))
                    if (
                        isinstance(snowalb_val, (int, float, np.number))
                        and not isinstance(snowalb_val, (bool, np.bool_))
                        and not math.isfinite(float(snowalb_val))
                    ):
                        non_finite_errors.append(
                            f"{site_name}: initial_states.snowalb ({snowalb_val!r}) must be finite"
                        )
                    for surf_name in ground_surfaces:
                        surf_state = getattr(init_states, surf_name, None)
                        if surf_state is None:
                            continue
                        for state_field in (
                            "snowfrac",
                            "icefrac",
                            "snowpack",
                            "snowwater",
                            "snowdens",
                        ):
                            val = _unwrap_value(getattr(surf_state, state_field, None))
                            if (
                                isinstance(val, (int, float, np.number))
                                and not isinstance(val, (bool, np.bool_))
                                and not math.isfinite(float(val))
                            ):
                                non_finite_errors.append(
                                    f"{site_name}: initial_states.{surf_name}.{state_field} "
                                    f"({val!r}) must be finite"
                                )
            if non_finite_errors:
                raise ValueError("; ".join(non_finite_errors))
            return self

        errors = []

        for i, site in enumerate(self.sites):
            site_name = getattr(site, "name", f"Site {i}")
            if not site.properties or site.properties.snow is None:
                errors.append(
                    f"{site_name}: Required field 'snow' is missing when snow_use is enabled"
                )
            else:
                snow_params = site.properties.snow

                for field_name in SnowParams._SNOW_NON_OPTIONAL_SCALAR_FIELDS:
                    val = _unwrap_value(getattr(snow_params, field_name, None))
                    if not is_finite_real_number(val):
                        errors.append(
                            f"{site_name}: snow.{field_name} ({val!r}) must be a finite number "
                            "when snow_use is enabled"
                        )

                # Extract values using helper for consistent unwrapping
                crwmin_val = _unwrap_value(snow_params.water_holding_capacity_min)
                crwmax_val = _unwrap_value(snow_params.water_holding_capacity_max)
                snowalbmin_val = _unwrap_value(snow_params.snow_albedo_min)
                snowalbmax_val = _unwrap_value(snow_params.snow_albedo_max)
                narp_emis_val = _unwrap_value(snow_params.narp_emissivity_snow)
                precip_alb_val = _unwrap_value(
                    snow_params.precipitation_threshold_albedo_reset
                )

                if is_finite_real_number(crwmin_val) and is_finite_real_number(
                    crwmax_val
                ):
                    if crwmin_val >= crwmax_val:
                        errors.append(
                            f"{site_name}: crwmin ({crwmin_val}) must be less than crwmax ({crwmax_val})"
                        )
                if is_finite_real_number(crwmin_val) and not (0 <= crwmin_val <= 1):
                    errors.append(
                        f"{site_name}: crwmin ({crwmin_val}) must be in range [0, 1]"
                    )
                if is_finite_real_number(crwmax_val) and not (0 <= crwmax_val <= 1):
                    errors.append(
                        f"{site_name}: crwmax ({crwmax_val}) must be in range [0, 1]"
                    )

                if is_finite_real_number(snowalbmin_val) and not (
                    0 <= snowalbmin_val <= 1
                ):
                    errors.append(
                        f"{site_name}: snowalbmin ({snowalbmin_val}) must be in range [0, 1]"
                    )
                if is_finite_real_number(snowalbmax_val) and not (
                    0 <= snowalbmax_val <= 1
                ):
                    errors.append(
                        f"{site_name}: snowalbmax ({snowalbmax_val}) must be in range [0, 1]"
                    )
                if is_finite_real_number(snowalbmin_val) and is_finite_real_number(
                    snowalbmax_val
                ):
                    if snowalbmin_val >= snowalbmax_val:
                        errors.append(
                            f"{site_name}: snowalbmin ({snowalbmin_val}) must be less than snowalbmax ({snowalbmax_val})"
                        )

                if is_finite_real_number(narp_emis_val) and not (
                    0.0 <= float(narp_emis_val) <= 1.0
                ):
                    errors.append(
                        f"{site_name}: narp_emissivity_snow ({narp_emis_val}) must be in range [0, 1]"
                    )
                if is_finite_real_number(precip_alb_val) and float(precip_alb_val) < 0.0:
                    errors.append(
                        f"{site_name}: precipitation_threshold_albedo_reset ({precip_alb_val}) "
                        "must be greater than or equal to 0"
                    )
                if snow_params.snow_profile_24hr is None and site_non_water_active(
                    getattr(site.properties, "land_cover", None)
                ):
                    errors.append(
                        f"{site_name}: snow.snow_profile_24hr is missing when snow_use is enabled"
                    )

            init_states = getattr(site, "initial_states", None)
            if init_states is not None:
                snowalb_val = _unwrap_value(getattr(init_states, "snowalb", None))
                if not is_finite_real_number(snowalb_val) or not (
                    0.0 <= float(snowalb_val) <= 1.0
                ):
                    errors.append(
                        f"{site_name}: initial_states.snowalb ({snowalb_val!r}) must be finite and in range [0, 1]"
                    )
                for surf_name in ground_surfaces:
                    surf_state = getattr(init_states, surf_name, None)
                    if surf_state is None:
                        continue
                    for frac_field in ("snowfrac", "icefrac"):
                        raw = _unwrap_value(getattr(surf_state, frac_field, None))
                        if not is_finite_real_number(raw) or not (
                            0.0 <= float(raw) <= 1.0
                        ):
                            errors.append(
                                f"{site_name}: initial_states.{surf_name}.{frac_field} "
                                f"({raw!r}) must be finite and in range [0, 1] when snow_use is enabled"
                            )
                    for nonneg_field in ("snowpack", "snowwater", "snowdens"):
                        raw = _unwrap_value(getattr(surf_state, nonneg_field, None))
                        if not is_finite_real_number(raw) or float(raw) < 0.0:
                            errors.append(
                                f"{site_name}: initial_states.{surf_name}.{nonneg_field} "
                                f"({raw!r}) must be finite and greater than or equal to 0 when snow_use is enabled"
                            )

        if errors:
            raise ValueError("; ".join(errors))

        return self

    @staticmethod
    def _unwrap_ref_for_strict_validation(value: Any) -> Any:
        """Convert a ``RefValue`` into a plain mapping so Pydantic re-validates its inner type."""
        if isinstance(value, RefValue):
            out: dict[str, Any] = {"value": value.value}
            if value.ref is not None:
                out["ref"] = value.ref
            return out
        return value

    @model_validator(mode="after")
    def validate_stebbs_parameters(self) -> "SUEWSConfig":
        """Enforce STEBBS switch, property, and building-archetype constraints when STEBBS is active.

        When STEBBS is disabled (composed ``stebbsmethod == 0``), subordinate
        switches and ``properties.stebbs`` / ``properties.building_archetype``
        constraints are relaxed (only non-finite numeric scalars remain rejected).
        When STEBBS is enabled (``stebbsmethod != 0``) or the master switch is
        malformed, all subordinate switch, ``StebbsProperties``, and
        ``ArchetypeProperties`` contracts are strictly re-validated, catching
        live ``False -> True`` activations and ``model_construct`` bypasses.
        """
        physics = getattr(getattr(self, "model", None), "physics", None)
        stebbs_phys = getattr(physics, "stebbs", None) if physics is not None else None
        stebbs_code = resolve_stebbs_method_code(physics)

        # Always validate the STEBBS master switch (enabled) strictly,
        # even when STEBBS is disabled, matching Rust field_renames.rs.
        if stebbs_phys is not None:
            master_tok = _STEBBS_ACTIVE_CONTEXT.set(True)
            try:
                validated_master = StebbsPhysics.model_validate(
                    {
                        "enabled": self._unwrap_ref_for_strict_validation(
                            getattr(stebbs_phys, "enabled", None)
                        ),
                    }
                )
            except (ValidationError, ValueError) as exc:
                raise ValueError(f"model.physics.stebbs: {exc}") from exc
            finally:
                _STEBBS_ACTIVE_CONTEXT.reset(master_tok)
            for master_name in ("enabled",):
                orig_m = getattr(stebbs_phys, master_name, None)
                coerced_m = getattr(validated_master, master_name)
                coerced_inner = (
                    coerced_m.value if isinstance(coerced_m, RefValue) else coerced_m
                )
                if isinstance(orig_m, RefValue):
                    synced_m = RefValue(value=coerced_inner, ref=orig_m.ref)
                    expected_kind = StebbsPhysics._non_optional_ref_fields.get(
                        master_name, "value"
                    )
                    synced_m._bind_non_optional(master_name, expected_kind)
                    object.__setattr__(stebbs_phys, master_name, synced_m)
                else:
                    object.__setattr__(stebbs_phys, master_name, coerced_m)
            stebbs_code = resolve_stebbs_method_code(physics)

        if stebbs_code == 0:
            shared_active = resolve_stebbs_shared_temp_fields(physics)
            non_finite_errors: list[str] = []
            if stebbs_phys is not None:
                for switch_name in REQUIRED_STEBBS_SWITCHES + DEPRECATED_STEBBS_SWITCHES:
                    raw_switch = getattr(stebbs_phys, switch_name, None)
                    ok, _ = normalise_inactive_stebbs_scalar(
                        raw_switch,
                        allow_null=True,
                        allow_string=True,
                        int_preferred=True,
                    )
                    if not ok:
                        val = _unwrap_value(raw_switch)
                        non_finite_errors.append(
                            f"model.physics.stebbs.{switch_name} ({val!r}) must be a finite value or placeholder string"
                        )
            for i, site in enumerate(self.sites):
                site_name = getattr(site, "name", f"Site {i}")
                props = getattr(site, "properties", None)
                if props is None:
                    continue
                stebbs_props = getattr(props, "stebbs", None)
                if stebbs_props is None:
                    if shared_active:
                        shared_list = ", ".join(sorted(shared_active))
                        non_finite_errors.append(
                            f"{site_name}: properties.stebbs cannot be null when active "
                            f"storage-heat scheme consumes {shared_list}"
                        )
                else:
                    if shared_active:
                        shared_payload: dict[str, Any] = {}
                        for shared_field in sorted(shared_active):
                            raw_shared = getattr(stebbs_props, shared_field, None)
                            val_shared = _unwrap_value(raw_shared)
                            if val_shared is None or isinstance(
                                val_shared, (bool, np.bool_)
                            ):
                                non_finite_errors.append(
                                    f"{site_name}: stebbs.{shared_field} ({val_shared!r}) "
                                    "must be a finite number for active EHC/DyOHM boundary temperature"
                                )
                            else:
                                shared_payload[shared_field] = (
                                    self._unwrap_ref_for_strict_validation(raw_shared)
                                )
                        if shared_payload:
                            shared_tok = _STEBBS_ACTIVE_CONTEXT.set(True)
                            try:
                                validated_shared = StebbsProperties.model_validate(
                                    shared_payload
                                )
                            except (ValidationError, ValueError) as exc:
                                non_finite_errors.append(
                                    f"{site_name}: properties.stebbs: {exc}"
                                )
                            else:
                                for shared_field in shared_payload:
                                    orig_s = getattr(stebbs_props, shared_field, None)
                                    coerced_s = getattr(validated_shared, shared_field)
                                    coerced_inner = (
                                        coerced_s.value
                                        if isinstance(coerced_s, RefValue)
                                        else coerced_s
                                    )
                                    if isinstance(orig_s, RefValue):
                                        object.__setattr__(
                                            stebbs_props,
                                            shared_field,
                                            RefValue(
                                                value=coerced_inner, ref=orig_s.ref
                                            ),
                                        )
                                    else:
                                        object.__setattr__(
                                            stebbs_props, shared_field, coerced_s
                                        )
                            finally:
                                _STEBBS_ACTIVE_CONTEXT.reset(shared_tok)
                    for field_name in StebbsProperties.model_fields:
                        if field_name in StebbsProperties._STEBBS_PROFILE_FIELDS:
                            prof = getattr(stebbs_props, field_name, None)
                            if isinstance(prof, TenMinuteProfile):
                                for day_key in ("working_day", "holiday"):
                                    day_map = getattr(prof, day_key, None)
                                    if isinstance(day_map, Mapping):
                                        for step_k, step_v in day_map.items():
                                            ok, _ = _coerce_inactive_stebbs_scalar(
                                                step_v,
                                                allow_null=True,
                                                allow_string=True,
                                                int_preferred=False,
                                            )
                                            if not ok:
                                                non_finite_errors.append(
                                                    f"{site_name}: stebbs.{field_name}.{day_key}.{step_k} ({step_v!r}) must be a finite number or placeholder string"
                                                )
                            continue
                        if (
                            field_name in StebbsProperties._STEBBS_NON_SCALAR_FIELDS
                            or field_name in shared_active
                        ):
                            continue
                        raw_field = getattr(stebbs_props, field_name, None)
                        ok, _ = normalise_inactive_stebbs_scalar(
                            raw_field,
                            allow_null=True,
                            allow_string=True,
                            int_preferred=(field_name in StebbsProperties._STEBBS_INT_FIELDS),
                        )
                        if not ok:
                            val = _unwrap_value(raw_field)
                            non_finite_errors.append(
                                f"{site_name}: stebbs.{field_name} ({val!r}) must be a finite number or placeholder string"
                            )
                arch_props = getattr(props, "building_archetype", None)
                if arch_props is not None:
                    for field_name in ArchetypeProperties.model_fields:
                        if field_name in ArchetypeProperties._ARCHETYPE_PROFILE_FIELDS:
                            prof = getattr(arch_props, field_name, None)
                            if isinstance(prof, TenMinuteProfile):
                                for day_key in ("working_day", "holiday"):
                                    day_map = getattr(prof, day_key, None)
                                    if isinstance(day_map, Mapping):
                                        for step_k, step_v in day_map.items():
                                            ok, _ = _coerce_inactive_stebbs_scalar(
                                                step_v,
                                                allow_null=True,
                                                allow_string=True,
                                                int_preferred=False,
                                            )
                                            if not ok:
                                                non_finite_errors.append(
                                                    f"{site_name}: building_archetype.{field_name}.{day_key}.{step_k} ({step_v!r}) must be a finite number or placeholder string"
                                                )
                            continue
                        if field_name in ArchetypeProperties._ARCHETYPE_NON_SCALAR_FIELDS:
                            continue
                        raw_field = getattr(arch_props, field_name, None)
                        ok, _ = normalise_inactive_stebbs_scalar(
                            raw_field,
                            allow_null=True,
                            allow_string=True,
                            int_preferred=(field_name in ArchetypeProperties._ARCHETYPE_INT_FIELDS),
                        )
                        if not ok:
                            val = _unwrap_value(raw_field)
                            non_finite_errors.append(
                                f"{site_name}: building_archetype.{field_name} ({val!r}) must be a finite number or placeholder string"
                            )
            if non_finite_errors:
                raise ValueError("; ".join(non_finite_errors))
            return self

        errors: list[str] = []
        setpoint_profiles_active = False
        setpoint_profile_fields = frozenset({
            "profile_setpoint_temperature_heating_air",
            "profile_setpoint_temperature_cooling_air",
        })
        tok = _STEBBS_ACTIVE_CONTEXT.set(True)
        try:
            stebbs_phys = getattr(physics, "stebbs", None) if physics is not None else None
            if stebbs_phys is None:
                errors.append("model.physics.stebbs is missing when STEBBS is enabled")
            else:
                phys_payload = {
                    field_name: self._unwrap_ref_for_strict_validation(
                        getattr(stebbs_phys, field_name, None)
                    )
                    for field_name in StebbsPhysics.model_fields
                }
                try:
                    validated_phys = StebbsPhysics.model_validate(phys_payload)
                except (ValidationError, ValueError) as exc:
                    errors.append(f"model.physics.stebbs: {exc}")
                else:
                    setpoint_val = _unwrap_value(
                        getattr(validated_phys, "setpoint", None)
                    )
                    setpoint_profiles_active = setpoint_val in (
                        SetpointMethod.SCHEDULED,
                        SetpointMethod.SCHEDULED.value,
                    )
                    guard = stebbs_phys._make_stebbs_guard()
                    for switch_name in StebbsPhysics._STEBBS_SUBORDINATE_SWITCH_ENUMS:
                        orig_val = getattr(stebbs_phys, switch_name, None)
                        coerced_val = getattr(validated_phys, switch_name, None)
                        coerced_inner = (
                            coerced_val.value
                            if isinstance(coerced_val, RefValue)
                            else coerced_val
                        )
                        if isinstance(orig_val, RefValue):
                            synced = RefValue(value=coerced_inner, ref=orig_val.ref)
                            if switch_name not in DEPRECATED_STEBBS_SWITCHES:
                                expected_kind = StebbsPhysics._non_optional_ref_fields.get(
                                    switch_name, "value"
                                )
                                synced._bind_non_optional(
                                    switch_name, expected_kind, guard=guard
                                )
                            object.__setattr__(stebbs_phys, switch_name, synced)
                        elif orig_val is not None:
                            object.__setattr__(stebbs_phys, switch_name, coerced_val)

            def _profile_payload(prof: Any) -> Any:
                if isinstance(prof, TenMinuteProfile):
                    payload: dict[str, Any] = {
                        "working_day": prof.working_day,
                        "holiday": prof.holiday,
                    }
                    if prof.ref is not None:
                        payload["ref"] = prof.ref
                    return payload
                return prof

            def _sync_validated_fields(
                target: Any,
                validated: Any,
                payload_keys: Iterable[str],
                non_scalar_fields: frozenset[str],
                guard: Any | None = None,
            ) -> None:
                non_opt_fields = getattr(type(target), "_non_optional_ref_fields", {})
                for field_name in payload_keys:
                    orig_val = getattr(target, field_name, None)
                    coerced_val = getattr(validated, field_name, None)
                    if field_name in non_scalar_fields:
                        object.__setattr__(target, field_name, coerced_val)
                        continue
                    coerced_inner = (
                        coerced_val.value
                        if isinstance(coerced_val, RefValue)
                        else coerced_val
                    )
                    if isinstance(orig_val, RefValue):
                        synced = (
                            RefValue.model_construct(value=None, ref=orig_val.ref)
                            if coerced_inner is None
                            else RefValue(value=coerced_inner, ref=orig_val.ref)
                        )
                        if guard is not None and field_name in non_opt_fields:
                            synced._bind_non_optional(
                                field_name,
                                non_opt_fields.get(field_name, "number"),
                                guard=guard,
                            )
                        object.__setattr__(target, field_name, synced)
                    else:
                        object.__setattr__(target, field_name, coerced_val)

            def _check_active_ten_minute_profile(
                prof: Any, label: str
            ) -> list[str]:
                if not isinstance(prof, TenMinuteProfile):
                    return []
                bad: list[str] = []
                for day_key in ("working_day", "holiday"):
                    day_map = getattr(prof, day_key, None)
                    if not isinstance(day_map, Mapping):
                        bad.append(f"{label}.{day_key} must be a 10-minute mapping when STEBBS is enabled")
                        continue
                    missing_steps = [
                        step_k
                        for step_k in CANONICAL_TEN_MINUTE_KEYS
                        if step_k not in day_map
                    ]
                    if missing_steps:
                        bad.append(
                            f"{label}.{day_key}.{missing_steps[0]} is missing "
                            f"({len(missing_steps)} of 144 ten-minute slots missing when STEBBS is enabled)"
                        )
                        continue
                    for step_k, step_v in day_map.items():
                        if (
                            step_v is None
                            or isinstance(step_v, (bool, np.bool_))
                            or not isinstance(step_v, (int, float, np.number))
                            or not math.isfinite(float(step_v))
                        ):
                            bad.append(
                                f"{label}.{day_key}.{step_k} ({step_v!r}) must be a finite number when STEBBS is enabled"
                            )
                            break
                return bad

            for i, site in enumerate(self.sites):
                site_name = getattr(site, "name", f"Site {i}")
                props = getattr(site, "properties", None)
                if props is None:
                    continue

                stebbs_props = getattr(props, "stebbs", None)
                if stebbs_props is None:
                    errors.append(
                        f"{site_name}: Required field 'stebbs' is missing when STEBBS is enabled"
                    )
                else:
                    stebbs_fields_set = getattr(stebbs_props, "model_fields_set", set())
                    stebbs_payload: dict[str, Any] = {}
                    for field_name, field_info in StebbsProperties.model_fields.items():
                        cur = getattr(stebbs_props, field_name, None)
                        if field_name in StebbsProperties._STEBBS_PROFILE_FIELDS:
                            if field_name in stebbs_fields_set or cur is not None:
                                stebbs_payload[field_name] = _profile_payload(cur)
                        elif field_name in stebbs_fields_set:
                            stebbs_payload[field_name] = (
                                self._unwrap_ref_for_strict_validation(cur)
                                if field_name not in StebbsProperties._STEBBS_NON_SCALAR_FIELDS
                                else cur
                            )
                        elif field_name not in StebbsProperties._STEBBS_NON_SCALAR_FIELDS:
                            unwrapped = cur.value if isinstance(cur, RefValue) else cur
                            if unwrapped != field_info.default:
                                stebbs_payload[field_name] = (
                                    self._unwrap_ref_for_strict_validation(cur)
                                )
                    try:
                        validated_stebbs = StebbsProperties.model_validate(stebbs_payload)
                    except (ValidationError, ValueError) as exc:
                        errors.append(f"{site_name}: properties.stebbs: {exc}")
                    else:
                        _sync_validated_fields(
                            stebbs_props,
                            validated_stebbs,
                            stebbs_payload.keys(),
                            StebbsProperties._STEBBS_NON_SCALAR_FIELDS,
                            guard=None,
                        )
                        for p_name in StebbsProperties._STEBBS_PROFILE_FIELDS:
                            errors.extend(
                                _check_active_ten_minute_profile(
                                    getattr(stebbs_props, p_name, None),
                                    f"{site_name}: properties.stebbs.{p_name}",
                                )
                            )

                arch_props = getattr(props, "building_archetype", None)
                if arch_props is None:
                    errors.append(
                        f"{site_name}: Required field 'building_archetype' is missing when STEBBS is enabled"
                    )
                else:
                    arch_fields_set = getattr(arch_props, "model_fields_set", set())
                    arch_payload: dict[str, Any] = {}
                    for field_name, field_info in ArchetypeProperties.model_fields.items():
                        cur = getattr(arch_props, field_name, None)
                        if field_name in ArchetypeProperties._ARCHETYPE_PROFILE_FIELDS:
                            if field_name in arch_fields_set or cur is not None:
                                arch_payload[field_name] = _profile_payload(cur)
                        elif (
                            field_name in arch_fields_set
                            or field_name in ArchetypeProperties._BRIDGE_ONLY_FIELDS
                        ):
                            arch_payload[field_name] = (
                                self._unwrap_ref_for_strict_validation(cur)
                                if field_name not in ArchetypeProperties._ARCHETYPE_NON_SCALAR_FIELDS
                                else cur
                            )
                        elif field_name not in ArchetypeProperties._ARCHETYPE_NON_SCALAR_FIELDS:
                            unwrapped = cur.value if isinstance(cur, RefValue) else cur
                            if unwrapped != field_info.default:
                                arch_payload[field_name] = (
                                    self._unwrap_ref_for_strict_validation(cur)
                                )
                    try:
                        validated_arch = ArchetypeProperties.model_validate(arch_payload)
                    except (ValidationError, ValueError) as exc:
                        errors.append(
                            f"{site_name}: properties.building_archetype: {exc}"
                        )
                    else:
                        _sync_validated_fields(
                            arch_props,
                            validated_arch,
                            arch_payload.keys(),
                            ArchetypeProperties._ARCHETYPE_NON_SCALAR_FIELDS,
                            arch_props._make_stebbs_guard(),
                        )
                        for p_name in ArchetypeProperties._ARCHETYPE_PROFILE_FIELDS:
                            prof = getattr(arch_props, p_name, None)
                            if (
                                p_name in setpoint_profile_fields
                                and not setpoint_profiles_active
                            ):
                                # Setpoint profiles are not consumed when setpoint != 2
                                # (CONSTANT/DEPENDENT), and Phase B science fixes
                                # explicitly nullify their entries. Keep rejecting
                                # non-finite slot values.
                                if isinstance(prof, TenMinuteProfile):
                                    for day_key in ("working_day", "holiday"):
                                        day_map = getattr(prof, day_key, None)
                                        if isinstance(day_map, Mapping):
                                            for step_k, step_v in day_map.items():
                                                if is_non_finite_value(step_v):
                                                    errors.append(
                                                        f"{site_name}: properties.building_archetype.{p_name}.{day_key}.{step_k} ({step_v!r}) must be finite"
                                                    )
                                continue
                            errors.extend(
                                _check_active_ten_minute_profile(
                                    prof,
                                    f"{site_name}: properties.building_archetype.{p_name}",
                                )
                            )
        finally:
            _STEBBS_ACTIVE_CONTEXT.reset(tok)

        if errors:
            raise ValueError("; ".join(errors))

        return self

    @model_validator(mode="after")
    def validate_scheme_gated_parameters(self) -> "SUEWSConfig":
        """Enforce EHC, OHM, SPARTACUS, vertical-layer, profile, and site-scalar contracts.

        Inactive scheme parameters are skipped (while still rejecting non-finite
        numeric scalars or list elements); active scheme parameters are strictly
        re-validated so live post-construction activations and ``model_construct``
        bypasses cannot carry invalid values into YAML export, ``df_state``, or
        the native engine (#2363).
        """
        from ..validation.rules.hard_invariants import is_modelled_irrigation_active

        physics = getattr(getattr(self, "model", None), "physics", None)
        sh_code = resolve_storage_heat_code(physics)
        ehc_coupling = resolve_ehc_coupling_code(physics)
        nrad_code = resolve_net_radiation_code(physics)
        em_code = resolve_emissions_code(physics)
        mom_code = resolve_roughness_mom_code(physics)
        rsl_code = resolve_rsl_code(physics)
        snow_code = resolve_snow_use_code(getattr(physics, "snow_use", None))
        water_use = getattr(physics, "water_use", None) if physics is not None else None

        ehc_active = sh_code is None or sh_code == 5
        ehc_implicit_active = ehc_active and (
            ehc_coupling is None or ehc_coupling != 0
        )
        ohm_active = is_ohm_active_for_storage_heat(sh_code)
        spartacus_active = is_spartacus_active_for_net_radiation(nrad_code)
        vl_active = is_vertical_layers_active(sh_code, nrad_code)
        emissions_active = is_anthropogenic_emissions_active(em_code)
        roughness_in_active = is_roughness_in_active(mom_code, rsl_code)
        lambda_c_active = is_lambda_c_active(sh_code)
        snow_active = snow_code is None or snow_code != 0

        errors: list[str] = []

        # 1. ModelPhysics scheme-gated fields (ohm_inc_qf + EHC controls/resistances)
        if isinstance(physics, ModelPhysics):
            phys_active_map = {
                "ohm_inc_qf": ohm_active,
                "ehc_surface_coupling": ehc_active,
                "control_ehc_stability": ehc_implicit_active,
                "control_ehc_initial_profile": ehc_implicit_active,
                "resistance_ehc_indoor_roof": ehc_implicit_active,
                "resistance_ehc_indoor_wall": ehc_implicit_active,
            }
            for field_name in ModelPhysics._SCHEME_GATED_PHYSICS_FIELDS:
                raw = getattr(physics, field_name, None)
                inner = _unwrap_value(raw)
                if not phys_active_map[field_name]:
                    if is_non_finite_value(inner):
                        errors.append(
                            f"model.physics.{field_name} ({inner!r}) must be finite"
                        )
                    continue
                if inner is None:
                    errors.append(
                        f"model.physics.{field_name} cannot be null when its owning scheme is active"
                    )
                    continue
                t_ohm = _OHM_ACTIVE_CONTEXT.set(True)
                t_ehc = _EHC_ACTIVE_CONTEXT.set(True)
                t_imp = _EHC_IMPLICIT_CONTEXT.set(True)
                try:
                    validated_phys = ModelPhysics.model_validate(
                        {field_name: self._unwrap_ref_for_strict_validation(raw)}
                    )
                except (ValidationError, ValueError) as exc:
                    errors.append(f"model.physics.{field_name}: {exc}")
                else:
                    coerced = getattr(validated_phys, field_name)
                    coerced_inner = (
                        coerced.value if isinstance(coerced, RefValue) else coerced
                    )
                    if isinstance(raw, RefValue):
                        synced = RefValue(value=coerced_inner, ref=raw.ref)
                        synced._bind_non_optional(
                            field_name,
                            ModelPhysics._non_optional_ref_fields.get(
                                field_name, "value"
                            ),
                            guard=physics._make_physics_field_guard(field_name),
                        )
                        object.__setattr__(physics, field_name, synced)
                    else:
                        object.__setattr__(physics, field_name, coerced)
                finally:
                    _EHC_IMPLICIT_CONTEXT.reset(t_imp)
                    _EHC_ACTIVE_CONTEXT.reset(t_ehc)
                    _OHM_ACTIVE_CONTEXT.reset(t_ohm)

        def _check_finite_list(
            raw_list: Any, label: str, *, require_complete: bool, exact_len: int | None = None
        ) -> None:
            inner = _unwrap_value(raw_list)
            if not require_complete:
                if isinstance(inner, (list, tuple)):
                    for idx_el, el in enumerate(inner):
                        if is_non_finite_value(el):
                            errors.append(
                                f"{label}[{idx_el}] ({el!r}) must be finite"
                            )
                elif is_non_finite_value(inner):
                    errors.append(f"{label} ({inner!r}) must be finite")
                return
            if not isinstance(inner, (list, tuple)):
                errors.append(f"{label} must be a list of finite numbers, got {inner!r}")
                return
            if exact_len is not None and len(inner) != exact_len:
                errors.append(
                    f"{label} must have exactly {exact_len} items (got {len(inner)})"
                )
                return
            for idx_el, el in enumerate(inner):
                if not is_finite_real_number(el):
                    errors.append(
                        f"{label}[{idx_el}] ({el!r}) must be a finite number"
                    )
                    break

        def _check_profile_non_finite(prof: Any, label: str) -> None:
            if prof is None:
                return
            for day_key in ("working_day", "holiday"):
                day_map = getattr(prof, day_key, None)
                if isinstance(day_map, Mapping):
                    for hk, hv in day_map.items():
                        if is_non_finite_value(hv):
                            errors.append(
                                f"{label}.{day_key}.{hk} ({hv!r}) must be finite"
                            )
                            break

        def _check_active_hourly_profile(
            prof: Any, label: str, *, day_night: bool = False
        ) -> None:
            # Key normalisation, missing-hour diagnostics ("missing hours: [...]"),
            # and day-night bounds are enforced by ``validate_hourly_profile_hours``;
            # here we check only non-finite values so we never shadow its error format.
            _check_profile_non_finite(prof, label)

        def _check_exact_int(val: Any) -> int | None:
            if isinstance(val, (bool, np.bool_)):
                return None
            if isinstance(val, (int, np.integer)):
                return int(val)
            if isinstance(val, (float, np.floating)):
                fval = float(val)
                if math.isfinite(fval) and fval.is_integer():
                    return int(fval)
            return None

        ground_surfaces = (
            "paved",
            "bldgs",
            "evetr",
            "dectr",
            "grass",
            "bsoil",
            "water",
        )

        for i, site in enumerate(self.sites):
            site_name = getattr(site, "name", f"Site {i}")
            props = getattr(site, "properties", None)
            init_states = getattr(site, "initial_states", None)

            # 2. SurfaceInitialState.temperature (EHC)
            if init_states is not None:
                for surf_name in ground_surfaces:
                    surf_state = getattr(init_states, surf_name, None)
                    if surf_state is not None:
                        _check_finite_list(
                            getattr(surf_state, "temperature", None),
                            f"{site_name}: initial_states.{surf_name}.temperature",
                            require_complete=ehc_active,
                            exact_len=5 if ehc_active else None,
                        )
                for facet_attr in ("roofs", "walls"):
                    facet_states = getattr(init_states, facet_attr, None)
                    if isinstance(facet_states, list):
                        for f_idx, f_state in enumerate(facet_states):
                            raw_ft = getattr(f_state, "temperature", None)
                            inner_ft = _unwrap_value(raw_ft)
                            must_be_complete = ehc_active and (
                                spartacus_active or inner_ft is not None
                            )
                            _check_finite_list(
                                raw_ft,
                                f"{site_name}: initial_states.{facet_attr}[{f_idx}].temperature",
                                require_complete=must_be_complete,
                                exact_len=5 if must_be_complete else None,
                            )

            if props is None:
                continue

            lc = getattr(props, "land_cover", None)

            # 3. SPARTACUSParams
            sp = getattr(props, "spartacus", None)
            if spartacus_active:
                if sp is None:
                    errors.append(
                        f"{site_name}: properties.spartacus is required when SPARTACUS is active"
                    )
                elif isinstance(sp, SPARTACUSParams):
                    sp_payload = {
                        fname: self._unwrap_ref_for_strict_validation(
                            getattr(sp, fname, None)
                        )
                        for fname in (
                            *SPARTACUSParams._SPARTACUS_INT_FIELDS,
                            *SPARTACUSParams._SPARTACUS_FLOAT_FIELDS,
                        )
                    }
                    t_sp = _SPARTACUS_ACTIVE_CONTEXT.set(True)
                    try:
                        validated_sp = SPARTACUSParams.model_validate(sp_payload)
                    except (ValidationError, ValueError) as exc:
                        errors.append(f"{site_name}: properties.spartacus: {exc}")
                    else:
                        guard = sp._make_spartacus_guard()
                        for fname in sp_payload:
                            orig = getattr(sp, fname, None)
                            coerced = getattr(validated_sp, fname)
                            coerced_inner = (
                                coerced.value
                                if isinstance(coerced, RefValue)
                                else coerced
                            )
                            if isinstance(orig, RefValue):
                                synced = RefValue(value=coerced_inner, ref=orig.ref)
                                synced._bind_non_optional(fname, "number", guard=guard)
                                object.__setattr__(sp, fname, synced)
                            else:
                                object.__setattr__(sp, fname, coerced)
                    finally:
                        _SPARTACUS_ACTIVE_CONTEXT.reset(t_sp)
            elif isinstance(sp, SPARTACUSParams):
                for fname in (
                    *SPARTACUSParams._SPARTACUS_INT_FIELDS,
                    *SPARTACUSParams._SPARTACUS_FLOAT_FIELDS,
                ):
                    val = _unwrap_value(getattr(sp, fname, None))
                    if is_non_finite_value(val):
                        errors.append(
                            f"{site_name}: properties.spartacus.{fname} ({val!r}) must be finite"
                        )

            # 4. VerticalLayers & RoofLayer/WallLayer
            vl = getattr(props, "vertical_layers", None)
            if vl_active:
                if vl is None:
                    errors.append(
                        f"{site_name}: properties.vertical_layers is required when EHC or SPARTACUS is active"
                    )
                elif isinstance(vl, VerticalLayers):
                    nl_raw = _unwrap_value(vl.nlayer)
                    nl_int = _check_exact_int(nl_raw)
                    if nl_int is None or not (1 <= nl_int <= 15):
                        errors.append(
                            f"{site_name}: vertical_layers.nlayer ({nl_raw!r}) must be an integer in [1, 15]"
                        )
                    nd_raw = _unwrap_value(vl.ndepth)
                    nd_int = _check_exact_int(nd_raw)
                    if nd_int != 5:
                        errors.append(
                            f"{site_name}: vertical_layers.ndepth ({nd_raw!r}) must be 5"
                        )
                    for g_field in VerticalLayers._VL_GEOMETRY_LIST_FIELDS:
                        _check_finite_list(
                            getattr(vl, g_field, None),
                            f"{site_name}: vertical_layers.{g_field}",
                            require_complete=True,
                        )
                    for v_field in VerticalLayers._VL_VEG_LIST_FIELDS:
                        _check_finite_list(
                            getattr(vl, v_field, None),
                            f"{site_name}: vertical_layers.{v_field}",
                            require_complete=spartacus_active,
                        )
                    if spartacus_active:
                        for f_attr, f_cls in (("roofs", RoofLayer), ("walls", WallLayer)):
                            facets = getattr(vl, f_attr, None)
                            if not isinstance(facets, list):
                                errors.append(
                                    f"{site_name}: vertical_layers.{f_attr} must be a list when SPARTACUS is active"
                                )
                                continue
                            for f_idx, facet in enumerate(facets):
                                if not isinstance(facet, BuildingLayer):
                                    continue
                                f_payload: dict[str, Any] = {}
                                for f_name in f_cls._FACET_SPARTACUS_SCALAR_FIELDS:
                                    if f_name in f_cls.model_fields:
                                        f_payload[f_name] = (
                                            self._unwrap_ref_for_strict_validation(
                                                getattr(facet, f_name, None)
                                            )
                                        )
                                if ehc_active and facet.thermal_layers is None:
                                    errors.append(
                                        f"{site_name}: vertical_layers.{f_attr}[{f_idx}].thermal_layers "
                                        "is required when both EHC and SPARTACUS are active"
                                    )
                                t_sp = _SPARTACUS_ACTIVE_CONTEXT.set(True)
                                t_ehc = _EHC_ACTIVE_CONTEXT.set(ehc_active)
                                try:
                                    f_cls.model_validate(f_payload)
                                except (ValidationError, ValueError) as exc:
                                    errors.append(
                                        f"{site_name}: vertical_layers.{f_attr}[{f_idx}]: {exc}"
                                    )
                                finally:
                                    _EHC_ACTIVE_CONTEXT.reset(t_ehc)
                                    _SPARTACUS_ACTIVE_CONTEXT.reset(t_sp)
            elif isinstance(vl, VerticalLayers):
                for int_field in VerticalLayers._VL_INT_FIELDS:
                    val = _unwrap_value(getattr(vl, int_field, None))
                    if is_non_finite_value(val):
                        errors.append(
                            f"{site_name}: vertical_layers.{int_field} ({val!r}) must be finite"
                        )
                for list_field in (
                    *VerticalLayers._VL_GEOMETRY_LIST_FIELDS,
                    *VerticalLayers._VL_VEG_LIST_FIELDS,
                ):
                    _check_finite_list(
                        getattr(vl, list_field, None),
                        f"{site_name}: vertical_layers.{list_field}",
                        require_complete=False,
                    )

            # 5. SiteProperties scheme-gated scalars
            non_water_on = site_non_water_active(lc)
            runoff_on = site_runoff_to_water_active(lc)
            rsl_on = site_rsl_may_run(rsl_code, lc)
            scalar_specs: tuple[tuple[str, bool, str], ...] = (
                ("z0m_in", roughness_in_active, "gt0"),
                ("zdm_in", roughness_in_active, "gt0"),
                ("lambda_c", lambda_c_active, "ge0"),
                ("pipecapacity", non_water_on, "gt0"),
                ("runofftowater", runoff_on, "unit"),
                ("n_buildings", rsl_on, "int_ge0"),
                ("h_std", rsl_on, "ge0"),
            )
            for fname, is_active, rule in scalar_specs:
                val = _unwrap_value(getattr(props, fname, None))
                if not is_active:
                    if is_non_finite_value(val):
                        errors.append(
                            f"{site_name}: properties.{fname} ({val!r}) must be finite"
                        )
                    continue
                if rule == "int_ge0":
                    iv = _check_exact_int(val)
                    if iv is None or iv < 0:
                        errors.append(
                            f"{site_name}: properties.{fname} ({val!r}) must be a non-negative integer"
                        )
                elif not is_finite_real_number(val):
                    errors.append(
                        f"{site_name}: properties.{fname} ({val!r}) must be a finite number"
                    )
                else:
                    fval = float(val)
                    if rule == "gt0" and fval <= 0.0:
                        errors.append(
                            f"{site_name}: properties.{fname} ({val!r}) must be greater than 0"
                        )
                    elif rule == "ge0" and fval < 0.0:
                        errors.append(
                            f"{site_name}: properties.{fname} ({val!r}) must be greater than or equal to 0"
                        )
                    elif rule == "unit" and not (0.0 <= fval <= 1.0):
                        errors.append(
                            f"{site_name}: properties.{fname} ({val!r}) must be in range [0, 1]"
                        )

            # 6. IrrigationParams (faut + hourly profiles)
            irr = getattr(props, "irrigation", None)
            if isinstance(irr, IrrigationParams):
                irr_active = is_modelled_irrigation_active(water_use, irr)
                faut_val = _unwrap_value(irr.faut)
                if irr_active:
                    if not is_finite_real_number(faut_val) or not (
                        0.0 <= float(faut_val) <= 1.0
                    ):
                        errors.append(
                            f"{site_name}: irrigation.faut ({faut_val!r}) must be finite and in range [0, 1]"
                        )
                    _check_active_hourly_profile(
                        irr.wuprofa_24hr, f"{site_name}: irrigation.wuprofa_24hr"
                    )
                    _check_active_hourly_profile(
                        irr.wuprofm_24hr, f"{site_name}: irrigation.wuprofm_24hr"
                    )
                else:
                    if is_non_finite_value(faut_val):
                        errors.append(
                            f"{site_name}: irrigation.faut ({faut_val!r}) must be finite"
                        )
                    _check_profile_non_finite(
                        irr.wuprofa_24hr, f"{site_name}: irrigation.wuprofa_24hr"
                    )
                    _check_profile_non_finite(
                        irr.wuprofm_24hr, f"{site_name}: irrigation.wuprofm_24hr"
                    )

            # 7. AnthropogenicEmissions (heat & co2)
            anthro = getattr(props, "anthropogenic_emissions", None)
            if isinstance(anthro, AnthropogenicEmissions):
                heat = getattr(anthro, "heat", None)
                co2 = getattr(anthro, "co2", None)
                if emissions_active:
                    if isinstance(heat, AnthropogenicHeat):
                        pop_night = _unwrap_value(heat.popdensnighttime)
                        if not is_finite_real_number(pop_night) or float(pop_night) < 0.0:
                            errors.append(
                                f"{site_name}: anthropogenic_emissions.heat.popdensnighttime "
                                f"({pop_night!r}) must be finite and >= 0"
                            )
                        _check_active_hourly_profile(
                            heat.ahprof_24hr,
                            f"{site_name}: anthropogenic_emissions.heat.ahprof_24hr",
                        )
                        _check_active_hourly_profile(
                            heat.popprof_24hr,
                            f"{site_name}: anthropogenic_emissions.heat.popprof_24hr",
                            day_night=True,
                        )
                    if co2 is None:
                        errors.append(
                            f"{site_name}: anthropogenic_emissions.co2 is required when emissions is not 0 or 7"
                        )
                    elif isinstance(co2, CO2Params):
                        for f_name in (
                            "fraction_fossil_fuel_heating",
                            "fraction_fossil_fuel_non_heating",
                        ):
                            f_val = _unwrap_value(getattr(co2, f_name, None))
                            if f_val is not None and (
                                not is_finite_real_number(f_val)
                                or not (0.0 <= float(f_val) <= 1.0)
                            ):
                                errors.append(
                                    f"{site_name}: anthropogenic_emissions.co2.{f_name} "
                                    f"({f_val!r}) must be finite and in range [0, 1]"
                                )
                        _check_active_hourly_profile(
                            co2.profile_traffic_24hr,
                            f"{site_name}: anthropogenic_emissions.co2.profile_traffic_24hr",
                        )
                        _check_active_hourly_profile(
                            co2.profile_human_activity_24hr,
                            f"{site_name}: anthropogenic_emissions.co2.profile_human_activity_24hr",
                            day_night=True,
                        )
                else:
                    if isinstance(heat, AnthropogenicHeat):
                        pop_night = _unwrap_value(heat.popdensnighttime)
                        if is_non_finite_value(pop_night):
                            errors.append(
                                f"{site_name}: anthropogenic_emissions.heat.popdensnighttime "
                                f"({pop_night!r}) must be finite"
                            )
                        _check_profile_non_finite(
                            heat.ahprof_24hr,
                            f"{site_name}: anthropogenic_emissions.heat.ahprof_24hr",
                        )
                        _check_profile_non_finite(
                            heat.popprof_24hr,
                            f"{site_name}: anthropogenic_emissions.heat.popprof_24hr",
                        )
                    if isinstance(co2, CO2Params):
                        for f_name in (
                            "fraction_fossil_fuel_heating",
                            "fraction_fossil_fuel_non_heating",
                        ):
                            f_val = _unwrap_value(getattr(co2, f_name, None))
                            if is_non_finite_value(f_val):
                                errors.append(
                                    f"{site_name}: anthropogenic_emissions.co2.{f_name} "
                                    f"({f_val!r}) must be finite"
                                )
                        _check_profile_non_finite(
                            co2.profile_traffic_24hr,
                            f"{site_name}: anthropogenic_emissions.co2.profile_traffic_24hr",
                        )
                        _check_profile_non_finite(
                            co2.profile_human_activity_24hr,
                            f"{site_name}: anthropogenic_emissions.co2.profile_human_activity_24hr",
                        )

            # 8. SnowParams.snow_profile_24hr
            snow_obj = getattr(props, "snow", None)
            if isinstance(snow_obj, SnowParams):
                if snow_active and non_water_on:
                    _check_active_hourly_profile(
                        snow_obj.snow_profile_24hr,
                        f"{site_name}: snow.snow_profile_24hr",
                    )
                else:
                    _check_profile_non_finite(
                        snow_obj.snow_profile_24hr,
                        f"{site_name}: snow.snow_profile_24hr",
                    )

        if errors:
            raise ValueError("; ".join(errors))

        return self

    @model_validator(mode="after")
    def set_default_vegetation_albedo(self) -> "SUEWSConfig":
        """Auto-calculate initial vegetation albedo from LAI state when missing.

        A surface whose ``lai_max`` is not given is left as it is: there is no
        LAI range to scale by (gh#2575).

        The relationship between canopy albedo and LAI differs between vegetation
        types. As stated in Omidvar et al. (2022) Section 4.1: "For evergreen and
        deciduous trees, alpha_LAI,min (alpha_LAI,max) in Eq. (6) typically
        corresponds to alpha_min (alpha_max), while for grassland a reverse
        relation holds (i.e. alpha_LAI,min corresponds to alpha_max and vice versa)."

        **Trees (evetr, dectr) - Direct relationship (higher LAI -> higher albedo):**

        Tree canopies have dark bark and branches as the background surface.
        At low LAI (sparse canopy), dark woody elements are visible through gaps,
        reducing overall albedo. At high LAI (dense foliage), leaves with higher
        reflectance dominate the surface.

        Formula: alb_id = alb_min + (alb_max - alb_min) * lai_ratio

        **Grass - Reversed relationship (higher LAI -> lower albedo):**

        Grass surfaces have bright soil or litter as the background. At low LAI
        (sparse grass), exposed soil with higher reflectance increases overall
        albedo. At high LAI (dense grass), green blades with lower reflectance
        dominate. Empirical evidence from Mu et al. (2024) shows a significant
        negative correlation (r = -0.462, P < 0.01) between EVI and albedo in
        East Asian grasslands.

        Formula: alb_id = alb_max - (alb_max - alb_min) * lai_ratio

        References:
            - Omidvar et al. (2022). Geosci. Model Dev., 15, 3041-3078.
              https://doi.org/10.5194/gmd-15-3041-2022
            - Mu et al. (2024). Ecological Processes.
              https://doi.org/10.1186/s13717-024-00493-w
            - Cescatti et al. (2012). Remote Sens. Environ., 121, 323-334.
              https://doi.org/10.1016/j.rse.2012.02.019
            - Song (1999). Int. J. Biometeorol., 42(3), 153-157.
              https://doi.org/10.1007/s004840050099
        """
        for site in self.sites:
            if (
                not site.initial_states
                or not site.properties
                or not site.properties.land_cover
            ):
                continue

            land_cover = site.properties.land_cover
            initial_states = site.initial_states

            vegetated_surfaces = [
                (land_cover.evetr, initial_states.evetr, False),
                (land_cover.dectr, initial_states.dectr, False),
                (land_cover.grass, initial_states.grass, True),
            ]

            for surface_props, surface_state, is_grass in vegetated_surfaces:
                if surface_props is None or surface_state is None:
                    continue

                alb_val = _unwrap_value(getattr(surface_state, "alb_id", None))
                if alb_val is not None:
                    continue

                lai_val = _unwrap_value(getattr(surface_state, "lai_id", None))
                if lai_val is None:
                    continue

                lai_params = getattr(surface_props, "lai", None)
                if lai_params is None:
                    continue

                lai_min_val = _unwrap_value(getattr(lai_params, "lai_min", None))
                lai_max_val = _unwrap_value(getattr(lai_params, "lai_max", None))
                # lai_max has no default, so without it there is no LAI range
                # to scale by: leave alb_id unset rather than derive it from a
                # stand-in maximum (gh#2575). LAIParams.lai_min defaults to 0.1.
                if lai_max_val is None:
                    continue
                if lai_min_val is None:
                    lai_min_val = LAIParams.model_fields["lai_min"].default

                lai_range = lai_max_val - lai_min_val
                if lai_range <= 0:
                    lai_ratio = 0.0
                else:
                    lai_ratio = (lai_val - lai_min_val) / lai_range
                    lai_ratio = min(max(lai_ratio, 0.0), 1.0)

                alb_min_val = _unwrap_value(surface_props.alb_min)
                alb_max_val = _unwrap_value(surface_props.alb_max)
                if alb_min_val is None or alb_max_val is None:
                    continue

                alb_range = alb_max_val - alb_min_val
                if is_grass:
                    alb_calc = alb_max_val - alb_range * lai_ratio
                else:
                    alb_calc = alb_min_val + alb_range * lai_ratio

                # Intentional in-place mutation of the Pydantic model instance.
                # model_validator(mode='after') receives the fully-constructed
                # object, so attribute assignment is safe here. This runs before
                # validate_albedo_ranges (validators execute in definition order).
                surface_state.alb_id = alb_calc

        return self

    @model_validator(mode="after")
    def validate_albedo_ranges(self) -> "SUEWSConfig":
        """
        Validate albedo ranges for vegetated surfaces in all sites.

        This validator enforces that the minimum and maximum albedo values for
        all vegetated surfaces (evergreen trees, deciduous trees, grass) are
        within the physical range [0, 1] and that alb_min <= alb_max. It also
        checks that the initial albedo (alb_id) is within [alb_min, alb_max]
        when available.

        Notes
        -----
        - This validator depends on `set_default_vegetation_albedo` running first.
          (Pydantic v2 executes model_validators in definition order.)
        - Do not reorder these validators.

        Raises
        ------
        ValueError
            If any albedo parameter is out of bounds or inconsistent.
        """
        from .type import RefValue  # Import here to avoid circular import

        errors = []

        for i, site in enumerate(self.sites):
            if not site.properties or not site.properties.land_cover:
                continue

            site_name = getattr(site, "name", f"Site {i}")
            land_cover = site.properties.land_cover

            # Check all vegetated surface types
            vegetated_surfaces = [
                ("evetr", land_cover.evetr, "evergreen trees"),
                ("dectr", land_cover.dectr, "deciduous trees"),
                ("grass", land_cover.grass, "grass"),
            ]

            for surface_name, surface_props, surface_description in vegetated_surfaces:
                if not surface_props:
                    continue

                # Extract albedo values using helper for consistent unwrapping
                alb_min_val = _unwrap_value(surface_props.alb_min)
                alb_max_val = _unwrap_value(surface_props.alb_max)

                # Validate physical bounds for albedo values
                if not (0 <= alb_min_val <= 1):
                    errors.append(
                        f"{site_name} {surface_description}: alb_min ({alb_min_val}) must be in range [0, 1]"
                    )
                if not (0 <= alb_max_val <= 1):
                    errors.append(
                        f"{site_name} {surface_description}: alb_max ({alb_max_val}) must be in range [0, 1]"
                    )

                # Validate albedo range - allow equality for constant albedo
                if alb_min_val > alb_max_val:
                    errors.append(
                        f"{site_name} {surface_description}: alb_min ({alb_min_val}) must be less than or equal to alb_max ({alb_max_val})"
                    )

                # Only validate alb_id range when alb_min <= alb_max
                # (the inverted case is already reported above)
                if (
                    site.initial_states
                    and hasattr(site.initial_states, surface_name)
                    and alb_min_val <= alb_max_val
                ):
                    surface_state = getattr(site.initial_states, surface_name)
                    if surface_state and hasattr(surface_state, "alb_id"):
                        alb_id_val = _unwrap_value(surface_state.alb_id)
                        if alb_id_val is not None:
                            if not (alb_min_val <= alb_id_val <= alb_max_val):
                                msg = (
                                    f"{site_name} {surface_description}: alb_id ({alb_id_val}) must be in range [alb_min, alb_max] ([{alb_min_val}, {alb_max_val}] provided)"
                                )
                                if self.strict_initial_state_bounds:
                                    errors.append(msg)
                                else:
                                    logger_supy.warning(
                                        f"Relaxed initial-state bound (legacy): {msg}"
                                    )

        if errors:
            raise ValueError("; ".join(errors))

        return self

    @model_validator(mode="after")
    def validate_deciduous_porosity_ranges(self) -> "SUEWSConfig":
        """
        Validate porosity ranges for deciduous trees in all sites.

        Ensures that the minimum and maximum porosity parameters for deciduous trees
        are within the physical range [0, 1] and that pormin_dec < pormax_dec.

        Notes
        -----
        - pormin_dec: Minimum porosity for deciduous trees (should be >= 0 and <= 1)
        - pormax_dec: Maximum porosity for deciduous trees (should be >= 0 and <= 1)
        - pormin_dec must be strictly less than pormax_dec

        Raises
        ------
        ValueError
            If any porosity parameter is out of bounds or inconsistent.
        """
        from .type import RefValue  # Import here to avoid circular import

        errors = []

        for i, site in enumerate(self.sites):
            if (
                not site.properties
                or not site.properties.land_cover
                or not site.properties.land_cover.dectr
            ):
                continue

            site_name = getattr(site, "name", f"Site {i}")
            dectr_props = site.properties.land_cover.dectr

            # Extract porosity values using helper for consistent unwrapping
            pormin_dec_val = _unwrap_value(dectr_props.porosity_min_deciduous)
            pormax_dec_val = _unwrap_value(dectr_props.porosity_max_deciduous)

            # Validate physical bounds for porosity
            if not (0 <= pormin_dec_val <= 1):
                errors.append(
                    f"{site_name} deciduous trees: pormin_dec ({pormin_dec_val}) must be in range [0, 1]"
                )
            if not (0 <= pormax_dec_val <= 1):
                errors.append(
                    f"{site_name} deciduous trees: pormax_dec ({pormax_dec_val}) must be in range [0, 1]"
                )

            # Validate porosity range
            if pormin_dec_val >= pormax_dec_val:
                errors.append(
                    f"{site_name} deciduous trees: pormin_dec ({pormin_dec_val}) must be less than pormax_dec ({pormax_dec_val})"
                )

        if errors:
            raise ValueError("; ".join(errors))

        return self

    def _show_validation_summary(self) -> None:
        """Show a concise summary of validation issues."""
        ## Check if we have a yaml path stored
        yaml_path = getattr(self, "_yaml_path", None)

        if yaml_path:
            ## When loaded from YAML, we know the source file
            yaml_path_obj = Path(yaml_path)
            annotated_path = (
                yaml_path_obj.parent / f"{yaml_path_obj.stem}_annotated.yml"
            )
            auto_generate = getattr(self, "_auto_generate_annotated", False)

            if auto_generate:
                fix_instructions = (
                    f"To see detailed fixes for each parameter: please refer to inline guidance "
                    f"in '{annotated_path}' that will be generated"
                )
            else:
                fix_instructions = (
                    f"To see detailed fixes for each parameter:\n"
                    f"   Run: config.generate_annotated_yaml('{yaml_path}')\n"
                    f"   This will create: {annotated_path}\n"
                    f"   with inline guidance showing exactly where to add missing parameters"
                )
        else:
            fix_instructions = (
                f"To see detailed fixes for each parameter:\n"
                f"   1. Save your configuration to a YAML file\n"
                f"   2. Call config.generate_annotated_yaml('your_config.yml')\n"
                f"   3. An annotated file with inline guidance will be generated"
            )

        ## Build the summary message
        summary_message = (
            f"\n{'=' * 60}\n"
            f"VALIDATION SUMMARY\n"
            f"{'=' * 60}\n"
            f"Found {self._validation_summary['total_warnings']} parameter issue(s) across "
            f"{len(self._validation_summary['sites_with_issues'])} site(s).\n\n"
        )

        ## Add issue types
        summary_message += (
            f"Issue types:\n"
            f"  - "
            + "\n  - ".join(sorted(self._validation_summary["issue_types"]))
            + "\n\n"
        )

        ## Add detailed messages if available
        if self._validation_summary.get("detailed_messages"):
            summary_message += "Detailed issues:\n"
            for msg in self._validation_summary["detailed_messages"]:
                summary_message += f"  - {msg}\n"
            summary_message += "\n"

        ## Add fix instructions
        summary_message += f"{fix_instructions}\n{'=' * 60}"

        ## Log the complete summary
        logger_supy.warning(summary_message)

        ## Optionally generate the annotated YAML file automatically
        auto_generate = getattr(self, "_auto_generate_annotated", False)
        if auto_generate and yaml_path and Path(yaml_path).exists():
            try:
                generated_path = self.generate_annotated_yaml(yaml_path)
                logger_supy.info(f"Annotated YAML file generated: {generated_path}")
            except Exception as e:
                logger_supy.info(f"Could not generate annotated YAML: {e}")

    def _validate_site_parameters(self, site: Site, site_index: int) -> None:
        """
        Validate all parameters for a single site.

        Parameters
        ----------
        site : Site
            The site object to validate.
        site_index : int
            Index of the site in the configuration.

        Notes
        -----
        This method performs a series of checks on the provided site, including:
        - Conductance parameters
        - CO2 emission parameters
        - Land cover and surface parameters
        - LAI (Leaf Area Index) range parameters

        Any issues found are recorded in the validation summary for reporting.
        """

        if not site.properties:
            return

        site_name = getattr(site, "name", f"Site {site_index}")
        site_has_issues = False
        physics = getattr(getattr(self, "model", None), "physics", None)
        em_code = resolve_emissions_code(physics)
        emissions_active = is_anthropogenic_emissions_active(em_code)
        land_cover = getattr(site.properties, "land_cover", None)

        # Validate conductance parameters (always required by Fortran/Rust regardless of vegetation sfr)
        if hasattr(site.properties, "conductance") and site.properties.conductance:
            if self._check_conductance(site.properties.conductance, site_name):
                site_has_issues = True

        # Validate CO2 parameters (only when the anthropogenic calculation runs)
        if (
            emissions_active
            and hasattr(site.properties, "anthropogenic_emissions")
            and site.properties.anthropogenic_emissions
            and hasattr(site.properties.anthropogenic_emissions, "co2")
            and site.properties.anthropogenic_emissions.co2
        ):
            if self._check_co2_params(
                site.properties.anthropogenic_emissions.co2, site_name
            ):
                site_has_issues = True

        # Validate land cover parameters
        if land_cover:
            if self._check_land_cover(land_cover, site_name, site_index):
                site_has_issues = True

        # Validate LAI range parameters
        if land_cover:
            if self._check_lai_ranges(land_cover, site_name):
                site_has_issues = True

        # Track sites with issues
        if (
            site_has_issues
            and site_name not in self._validation_summary["sites_with_issues"]
        ):
            self._validation_summary["sites_with_issues"].append(site_name)

    def _check_conductance(self, conductance, site_name: str) -> bool:
        """
        Check for missing conductance parameters.

        Parameters
        ----------
        conductance : object
            The conductance object to validate.
        site_name : str
            Name of the site being validated.

        Returns
        -------
        bool
            True if any critical conductance parameters are missing, False otherwise.

        Notes
        -----
        This method checks for the presence of critical conductance parameters
        required for evapotranspiration calculations. If any are missing, a warning
        is recorded in the validation summary.
        """
        from ..validation.core.utils import check_missing_params

        critical_params = {
            "g_max": "Surface conductance scaling coefficient",
            "g_k": "Conductance parameter for solar radiation",
            "g_sm": "Conductance parameter for soil moisture",
            "s1": "Lower soil moisture threshold",
            "s2": "Soil moisture dependence parameter",
        }

        missing_params = check_missing_params(
            critical_params,
            conductance,
            "surface conductance",
            "evapotranspiration calculations",
        )

        if missing_params:
            self._validation_summary["total_warnings"] += len(missing_params)
            self._validation_summary["issue_types"].add(
                "Missing conductance parameters"
            )
            return True
        return False

    def _check_co2_params(self, co2, site_name: str) -> bool:
        """
        Check for missing CO2 emission parameters.

        This method checks for the presence of critical CO2 emission parameters
        required for accurate model calculations. If any are missing, a warning
        is recorded in the validation summary.

        Parameters
        ----------
        co2 : object
            The CO2 emissions object to validate.
        site_name : str
            Name of the site being validated.

        Returns
        -------
        bool
            True if any critical CO2 emission parameters are missing, otherwise False.

        Notes
        -----
        The following parameters are checked:
        - emission_factor_co2_fuel: CO2 emission factor per unit of fuel energy
        - fraction_fossil_fuel_heating: Fraction of heating energy from fossil fuels
        - fraction_fossil_fuel_non_heating: Fraction of non-heating energy from fossil fuels

        Any missing parameters are added to the validation summary.
        """
        from ..validation.core.utils import check_missing_params

        critical_params = {
            "emission_factor_co2_fuel": "CO2 emission factor per unit of fuel energy",
            "fraction_fossil_fuel_heating": "Fraction of heating energy from fossil fuels",
            "fraction_fossil_fuel_non_heating": "Fraction of non-heating energy from fossil fuels",
        }

        missing_params = check_missing_params(
            critical_params, co2, "CO2 emission", "model accuracy"
        )

        if missing_params:
            self._validation_summary["total_warnings"] += len(missing_params)
            self._validation_summary["issue_types"].add(
                "Missing CO2 emission parameters"
            )
            return True
        return False

    def _check_land_cover(self, land_cover, site_name: str, site_index: int) -> bool:
        """
        Check land cover parameters for all surface types.

        This method validates the parameters for each surface type within the land cover.
        It checks for missing or invalid parameters and records any issues found.

        Returns
        -------
        bool
            True if any issues are found, False otherwise.

        Notes
        -----
        - Iterates over all defined surface types (bldgs, grass, dectr, evetr, bsoil, paved, water).
        - For each surface type present in the land cover, checks for required parameters.
        - Delegates detailed surface parameter checks to `_check_surface_parameters`.
        - Accumulates and returns whether any issues were found.
        """
        # Check each surface type
        surface_types = ["bldgs", "grass", "dectr", "evetr", "bsoil", "paved", "water"]
        has_issues = False

        for surface_type in surface_types:
            if hasattr(land_cover, surface_type):
                surface = getattr(land_cover, surface_type)
                if surface:
                    if self._check_surface_parameters(
                        surface, surface_type, site_name, site_index=site_index
                    ):
                        has_issues = True

        return has_issues

    def _check_surface_parameters(
        self, surface, surface_type: str, site_name: str, *, site_index: int = 0
    ) -> bool:
        """
        Check parameters for a specific surface type.

        Parameters
        ----------
        surface : object
            The surface object to validate (e.g., bldgs, grass, dectr, etc.).
        surface_type : str
            The type of surface being checked (e.g., "bldgs", "grass").
        site_name : str
            The name of the site for reporting issues.
        site_index : int
            Position in the captured configuration.

        Returns
        -------
        bool
            True if any issues are found for the given surface, False otherwise.

        Notes
        -----
        - For building surfaces (bldgs) with sfr > 0.05, checks for required parameters
          such as building height and frontal area index.
        - For vegetated surfaces (grass, dectr, evetr), checks for required CO2 and
          respiration parameters.
        - For surfaces with thermal layers, checks for completeness of thermal properties.
        - Only surfaces with a positive surface fraction (sfr > 0) are validated.
        - Issues found are recorded in the validation summary for reporting.
        """
        from ..validation.core.utils import check_missing_params

        has_issues = False

        # Get surface fraction value
        sfr_value = 0
        if hasattr(surface, "sfr") and surface.sfr is not None:
            sfr_value = getattr(surface.sfr, "value", surface.sfr)

        # Only validate if surface fraction > 0
        if sfr_value > 0:
            # Check building-specific parameters
            if surface_type == "bldgs" and sfr_value > 0.05:
                missing_params = []

                if not hasattr(surface, "bldgh") or surface.bldgh is None:
                    missing_params.append("bldgh (Building height)")
                if not hasattr(surface, "faibldg") or surface.faibldg is None:
                    missing_params.append("faibldg (Frontal area index)")

                if missing_params:
                    self._validation_summary["total_warnings"] += len(missing_params)
                    self._validation_summary["issue_types"].add(
                        "Missing building parameters"
                    )
                    has_issues = True

            # Check vegetation parameters for grass, dectr, evetr (only when biogenic CO2 is active)
            physics = getattr(getattr(self, "model", None), "physics", None)
            em_code = resolve_emissions_code(physics)
            if surface_type in ["grass", "dectr", "evetr"] and is_biogenic_co2_active(
                em_code
            ):
                vegetation_params = {
                    "beta_bio_co2": "Biogenic CO2 exchange coefficient",
                    "alpha_bio_co2": "Biogenic CO2 exchange coefficient",
                    "resp_a": "Respiration coefficient",
                    "resp_b": "Respiration coefficient",
                }

                missing_params = check_missing_params(
                    vegetation_params, surface, "vegetation", "CO2 flux calculations"
                )

                if missing_params:
                    self._validation_summary["total_warnings"] += len(missing_params)
                    self._validation_summary["issue_types"].add(
                        "Missing vegetation parameters"
                    )
                    has_issues = True

            # Match native thermal-layer consumers (suews_ctrl_driver.f95 / yaml_config.rs):
            # - EHC=5, DyOHM=6, STEBBS=7 non-bldgs, DyOHM-bldg=8 bldgs: dz, k, rho_cp required.
            # - STEBBS=7 bldgs, DyOHM-bldg=8 non-bldgs: thermal_layers unused.
            # - Other methods (e.g. OHM=1, Observed=0, AnOHM=3, LUMPS=4): dz unused and
            #   k/rho_cp optional when absent, but explicitly supplied k/rho_cp arrays are
            #   still read by diagnostic suews_update_tsurf_dyohm and must be non-empty.
            sh_code = resolve_storage_heat_code(physics)
            require_all_thermal, check_supplied_k_cp = (
                self._surface_thermal_layer_contract(sh_code, surface_type)
            )
            if (
                (require_all_thermal or check_supplied_k_cp)
                and hasattr(surface, "thermal_layers")
                and surface.thermal_layers
            ):
                # Only validate if at least one thermal property is explicitly set
                thermal_layers = surface.thermal_layers
                has_thermal_data = (
                    (hasattr(thermal_layers, "dz") and thermal_layers.dz is not None)
                    or (hasattr(thermal_layers, "k") and thermal_layers.k is not None)
                    or (
                        hasattr(thermal_layers, "rho_cp")
                        and thermal_layers.rho_cp is not None
                    )
                )

                if has_thermal_data:
                    if self._check_thermal_layers(
                        surface.thermal_layers,
                        surface_type,
                        site_name,
                        site_index=site_index,
                        require_all=require_all_thermal,
                    ):
                        has_issues = True

        return has_issues

    @staticmethod
    def _surface_thermal_layer_contract(
        sh_code: int | None, surface_type: str
    ) -> tuple[bool, bool]:
        """Return ``(require_all, check_supplied_k_cp)`` for *surface_type* under *sh_code*."""
        return surface_thermal_layer_contract(sh_code, surface_type)

    def _check_thermal_layers(
        self,
        thermal_layers,
        surface_type: str,
        site_name: str,
        *,
        site_index: int,
        require_all: bool = True,
    ) -> bool:
        """
        Check thermal layer parameters for a specific surface type.

        This method validates the presence and completeness of thermal layer parameters
        (dz, k, rho_cp) for a given surface type (e.g., walls, roofs, etc.) in the
        configuration. It also detects common YAML naming issues (e.g., 'cp' instead of 'rho_cp').

        Parameters
        ----------
        thermal_layers : object
            The thermal_layers object to validate.
        surface_type : str
            The type of surface being checked (e.g., "walls", "roofs").
        site_name : str
            The name of the site for reporting issues.
        site_index : int
            Position in the captured configuration.
        require_all : bool, default True
            When True, require non-empty ``dz``, ``k``, and ``rho_cp``. When False
            (diagnostic layer-1 consumer only, e.g. OHM/AnOHM/LUMPS), skip ``dz``
            and accept absent ``k``/``rho_cp``, while still flagging explicitly
            supplied empty/malformed ``k`` or ``rho_cp`` arrays.

        Returns
        -------
        bool
            True if any issues are found for the given thermal layers, False otherwise.

        Notes
        -----
        - Checks that dz (layer thickness), k (thermal conductivity), and rho_cp (volumetric heat capacity)
          are present and non-empty lists (either as plain lists or RefValue wrappers).
        - If 'cp' is found instead of 'rho_cp' in the YAML, records a naming issue instead of a missing parameter.
        - Updates the validation summary with the type of issue found.
        """
        missing_params = []

        def _unwrap_layer_field(field):
            return field.value if hasattr(field, "value") else field

        def _is_valid_layer_array(field):
            val = _unwrap_layer_field(field)
            return isinstance(val, list) and len(val) > 0

        if require_all and (
            not hasattr(thermal_layers, "dz")
            or not _is_valid_layer_array(thermal_layers.dz)
        ):
            missing_params.append("dz (Layer thickness)")

        k_field = getattr(thermal_layers, "k", None)
        k_supplied = _unwrap_layer_field(k_field) is not None
        if (require_all or k_supplied) and not _is_valid_layer_array(k_field):
            missing_params.append("k (Thermal conductivity)")

        rho_cp_field = getattr(thermal_layers, "rho_cp", None)
        rho_cp_supplied = _unwrap_layer_field(rho_cp_field) is not None
        missing_rho_cp = (
            require_all or rho_cp_supplied
        ) and not _is_valid_layer_array(rho_cp_field)
        if missing_rho_cp:
            missing_params.append("rho_cp (Volumetric heat capacity)")

        yaml_path = getattr(self, "_yaml_path", None)
        surface_path = f"sites/{site_index}/properties/land_cover/{surface_type}"
        has_cp_naming_issue = bool(
            (missing_rho_cp or not rho_cp_supplied)
            and self._check_raw_yaml_for_cp_field(yaml_path, surface_path)
        )
        if has_cp_naming_issue:
            self._validation_summary["total_warnings"] += 1
            self._validation_summary["issue_types"].add(
                "Incorrect naming of thermal layer parameters"
            )
            return True

        if missing_params:
            self._validation_summary["total_warnings"] += len(missing_params)
            self._validation_summary["issue_types"].add(
                "Missing thermal layer parameters"
            )
            return True
        return False

    def _check_lai_ranges(self, land_cover, site_name: str) -> bool:
        """
        Check LAI (Leaf Area Index) range parameters for vegetation surfaces.

        This method validates the LAI parameters for all vegetated surface types
        (grass, dectr, evetr) within the provided land cover. It checks that:
        - lai_min <= lai_max
        - base_temperature <= gddfull

        Returns
        -------
        bool
            True if any issues are found, False otherwise.

        Notes
        -----
        - Issues found are recorded in the validation summary for reporting.
        - Uses consistent unwrapping of RefValue wrappers.
        """
        has_issues = False

        # Initialize validation summary if it doesn't exist (for testing)
        if not hasattr(self, "_validation_summary"):
            self._validation_summary = {
                "total_warnings": 0,
                "sites_with_issues": [],
                "issue_types": set(),
                "yaml_path": getattr(self, "_yaml_path", None),
                "detailed_messages": [],
                "info_messages": [],
            }

        # Return early if no land cover
        if land_cover is None:
            return False

        # Check vegetation surface types that have LAI parameters.
        # Keep lai_min <= lai_max active under observed LAI too because Fortran
        # update_Veg reads LAIMin/LAIMax regardless of laimethod; base_temperature
        # and gdd_full also remain required in Rust yaml_config.rs (#2002).
        vegetation_surfaces = ["grass", "dectr", "evetr"]

        for surface_type in vegetation_surfaces:
            if hasattr(land_cover, surface_type):
                surface = getattr(land_cover, surface_type)
                if surface and hasattr(surface, "lai"):
                    # Skip surfaces with explicit zero fraction; keep working for
                    # lightweight test doubles that omit sfr.
                    if hasattr(surface, "sfr") and surface.sfr is not None:
                        sfr_val = _unwrap_value(surface.sfr)
                        if is_finite_real_number(sfr_val) and float(sfr_val) <= 0.0:
                            continue
                    lai = surface.lai
                    if lai:
                        # Check lai_min vs lai_max
                        if (
                            hasattr(lai, "lai_min")
                            and lai.lai_min is not None
                            and hasattr(lai, "lai_max")
                            and lai.lai_max is not None
                        ):
                            lai_min_val = getattr(lai.lai_min, "value", lai.lai_min)
                            lai_max_val = getattr(lai.lai_max, "value", lai.lai_max)

                            # A null inside the wrapper ({value: null}) is not
                            # comparable; it is reported with its field path by
                            # the active-scheme checks (gh#2309).
                            if (
                                is_finite_real_number(lai_min_val)
                                and is_finite_real_number(lai_max_val)
                                and lai_min_val > lai_max_val
                            ):
                                self._validation_summary["total_warnings"] += 1
                                self._validation_summary["issue_types"].add(
                                    "LAI range validation"
                                )
                                self._validation_summary["detailed_messages"].append(
                                    f"{site_name} {surface_type}: lai_min ({lai_min_val}) must be <= lai_max ({lai_max_val})"
                                )
                                has_issues = True

                        # Check base_temperature vs gddfull
                        if (
                            hasattr(lai, "base_temperature")
                            and lai.base_temperature is not None
                            and hasattr(lai, "gdd_full")
                            and lai.gdd_full is not None
                        ):
                            baset_val = getattr(
                                lai.base_temperature, "value", lai.base_temperature
                            )
                            gddfull_val = getattr(lai.gdd_full, "value", lai.gdd_full)

                            if (
                                is_finite_real_number(baset_val)
                                and is_finite_real_number(gddfull_val)
                                and baset_val > gddfull_val
                            ):
                                self._validation_summary["total_warnings"] += 1
                                self._validation_summary["issue_types"].add(
                                    "LAI range validation"
                                )
                                self._validation_summary["detailed_messages"].append(
                                    f"{site_name} {surface_type}: base_temperature ({baset_val}) must be <= gddfull ({gddfull_val})"
                                )
                                has_issues = True

        return has_issues

    def _check_raw_yaml_for_cp_field(self, yaml_path: str | None, surface_path: str) -> bool:
        """Prefer the captured configuration even when the source file changes."""
        try:
            data = getattr(self, "_yaml_raw", None)
            if data is None:
                if not yaml_path:
                    return False
                with open(yaml_path, "r", encoding="utf-8") as f:
                    data = load_user_yaml(f)

            # Navigate to the surface using path like "sites[0]/properties/land_cover/paved"
            path_parts = surface_path.replace("[", "/").replace("]", "").split("/")

            current = data
            for part in path_parts:
                if part.isdigit():
                    current = current[int(part)]
                elif part in current:
                    current = current[part]
                else:
                    return False

            # Check if thermal_layers has 'cp' field
            if isinstance(current, dict) and "thermal_layers" in current:
                thermal_layers = current["thermal_layers"]
                if isinstance(thermal_layers, dict) and "cp" in thermal_layers:
                    return True

        except Exception:
            pass

        return False

    def _check_thermal_layers_naming_issue(
        self, thermal_layers, surface_type: str, site_name: str
    ) -> bool:
        """Check for thermal layer naming issues (cp vs rho_cp). Returns True if issues found."""
        self._validation_summary["total_warnings"] += 1
        self._validation_summary["issue_types"].add(
            "Incorrect naming of thermal layer parameters"
        )
        if site_name not in self._validation_summary["sites_with_issues"]:
            self._validation_summary["sites_with_issues"].append(site_name)
        return True

    def _composed_stebbsmethod(self):
        """
        Compose the legacy ``stebbsmethod`` integer from the nested STEBBS block.

        ``model.physics.stebbs.enabled`` maps to ``0`` when disabled and ``1``
        when enabled (gh#2694 retired ``stebbs.parameters``).

        Returns
        -------
        int or None
            The composed ``stebbsmethod`` code (0/1/2), or ``None`` when the
            STEBBS block / toggle is absent or unreadable.
        """
        physics = getattr(getattr(self, "model", None), "physics", None)
        if physics is None or not hasattr(physics, "stebbs"):
            return None
        return resolve_stebbs_method_code(physics)

    def _needs_stebbs_validation(self) -> bool:
        """
        Return True if STEBBS should be validated.

        i.e. STEBBS is enabled (composed ``stebbsmethod`` in ``(1, 2)``).
        """
        return self._composed_stebbsmethod() in (1, 2)

    def _validate_stebbs(self, site: Site, site_index: int) -> List[str]:
        """
        Validate required STEBBS and building archetype parameters when STEBBS is enabled.

        When STEBBS is enabled (composed ``stebbsmethod`` in ``(1, 2)``), this function
        enforces that both ``site.properties.stebbs`` and ``site.properties.building_archetype``
        contain all required parameters with non-null values. The required parameter lists
        are defined by ``STEBBS_REQUIRED_PARAMS`` and ``ARCHETYPE_REQUIRED_PARAMS``, with
        dynamic filtering based on the Window-to-Wall Ratio (WWR), setpoint method,
        daylight control, internal shading, and capacitance method.

        Parameters
        ----------
        site : Site
            The site object to validate.
        site_index : int
            Index of the site in the configuration.

        Returns
        -------
        issues : list of str
            List of issue messages describing any missing required parameters.

        Notes
        -----
        - If WWR is 0.0, window parameters are excluded from the required lists.
        - If WWR is 1.0, external wall parameters are excluded from the required lists.
        - All missing parameters are reported, regardless of count.
        """
        issues: List[str] = []

        ## First check if properties exists and is not None
        if not hasattr(site, "properties") or site.properties is None:
            issues.append(
                "Missing 'properties' section (required for STEBBS validation)"
            )
            return issues

        props = site.properties

        ## Must have a stebbs block
        if not hasattr(props, "stebbs") or props.stebbs is None:
            issues.append("Missing 'stebbs' section (required when STEBBS is enabled)")
            return issues

        ## Must have a building_archetype block
        if not hasattr(props, "building_archetype") or props.building_archetype is None:
            # Do not return early — create an empty container so we can list all
            # missing ARCHETYPE_REQUIRED_PARAMS alongside missing stebbs params.
            building_archetype = SimpleNamespace()
        else:
            building_archetype = props.building_archetype

        stebbs = props.stebbs

        missing_params: List[str] = []

        # helper to check and append missing params
        def _check_required(container, param_list):
            for param in param_list:
                # existence
                if not hasattr(container, param):
                    missing_params.append(param)
                    continue
                param_obj = getattr(container, param)
                # unwrap any RefValue/Enum wrappers
                val = _unwrap_value(param_obj) if param_obj is not None else None
                if val is None:
                    missing_params.append(param)

        # Check if ratio_window_to_wall is present and zero or one
        wwr = getattr(building_archetype, "ratio_window_to_wall", None)
        wwr_val = _unwrap_value(wwr) if wwr is not None else None

        # Window parameter lists
        window_params_stebbs = [
            "convection_coefficient_window_internal",
            "convection_coefficient_window_external",
        ]
        window_params_bldgarc = [
            "thickness_window",
            "conductivity_window",
            "density_window",
            "specific_heat_capacity_window",
            "emissivity_window_external",
            "emissivity_window_internal",
            "transmissivity_window_external",
            "absorptivity_window_external",
            "reflectivity_window_external",
        ]

        # Wall parameter lists for ratio_window_to_wall == 1.0
        wall_params_stebbs = [
            "convection_coefficient_wall_external",
            "convection_coefficient_wall_internal",
            ]
        wall_params_bldgarc = [
            "emissivity_wall_external",
            "emissivity_wall_internal",
            "transmissivity_wall_external",
            "absorptivity_wall_external",
            "reflectivity_wall_external",
            "thickness_wall",
            "conductivity_wall",
            "density_wall",
            "specific_heat_capacity_wall",
        ]

        # Check setpoint value
        # gh#1456: setpoint method moved to model.physics.stebbs.setpoint.
        stebbs_physics = getattr(self.model.physics, "stebbs", None)
        setpointmethod = getattr(stebbs_physics, "setpoint", None) if stebbs_physics is not None else None
        setpointmethod_val = _unwrap_value(setpointmethod) if setpointmethod is not None else None
        try:
            setpointmethod_val = int(setpointmethod_val)
        except (TypeError, ValueError):
            setpointmethod_val = None

        # Setpoint parameter groups
        setpoint_params_bldgarc = [
            "setpoint_temperature_heating_air",
            "setpoint_temperature_cooling_air",
        ]
        setpoint_profile_params_bldgarc = [
            "profile_setpoint_temperature_heating_air",
            "profile_setpoint_temperature_cooling_air",
        ]

        # Daylight control parameter groups
        daylightcontrol = getattr(stebbs, "daylight_control", None)
        daylightcontrol_val = _unwrap_value(daylightcontrol) if daylightcontrol is not None else None
        try:
            daylightcontrol_val = int(daylightcontrol_val)
        except (TypeError, ValueError):
            daylightcontrol_val = None

        daylightcontrol_params_stebbs = ["threshold_lighting_illuminance"]

        internal_shading = getattr(stebbs, "internal_shading", None)
        internal_shading_val = (
            _unwrap_value(internal_shading) if internal_shading is not None else None
        )
        try:
            internal_shading_val = int(internal_shading_val)
        except (TypeError, ValueError):
            internal_shading_val = None

        # Determine which params to require based on WWR
        if wwr_val == 0.0:
            # Exclude window params if WWR is zero
            stebbs_required = [p for p in self.STEBBS_REQUIRED_PARAMS if p not in window_params_stebbs]
            archetype_required = [p for p in self.ARCHETYPE_REQUIRED_PARAMS if p not in window_params_bldgarc]
        elif wwr_val == 1.0:
            # Exclude external wall params if WWR is one
            stebbs_required = [p for p in self.STEBBS_REQUIRED_PARAMS if p not in wall_params_stebbs]
            archetype_required = [p for p in self.ARCHETYPE_REQUIRED_PARAMS if p not in wall_params_bldgarc]
        else:
            stebbs_required = self.STEBBS_REQUIRED_PARAMS
            archetype_required = self.ARCHETYPE_REQUIRED_PARAMS

        # Exclude setpoint params based on setpointmethod
        if setpointmethod_val == 2:
            # Only require the profile params, not the scalar setpoint temps
            archetype_required = [
            p for p in archetype_required if p not in setpoint_params_bldgarc
            ]
        else:
            # Only require the scalar setpoint temps, not the profile params
            archetype_required = [
            p for p in archetype_required if p not in setpoint_profile_params_bldgarc
            ]

        # Exclude daylight control params based on daylightcontrol
        if daylightcontrol_val == 0:
            stebbs_required = [p for p in stebbs_required if p not in daylightcontrol_params_stebbs]

        if internal_shading_val in (0, 1, 2):
            shading_required = stebbs_shading_requirements(internal_shading_val)
            stebbs_required = [
                p for p in stebbs_required
                if p not in STEBBS_SHADING_REQUIRED_MODES or p in shading_required
            ]

        # Enforce capacitance-method (rcmethod) dependent outer-layer / fraction
        # parameters consumed by gen_building() (suews_phys_stebbs.f95:2687-2697).
        rcmethod = (
            getattr(stebbs_physics, "capacitance", None)
            if stebbs_physics is not None
            else None
        )
        rcmethod_val = _unwrap_value(rcmethod) if rcmethod is not None else None
        try:
            rcmethod_val = int(rcmethod_val)
        except (TypeError, ValueError):
            rcmethod_val = None
        if rcmethod_val == 1:
            archetype_required = [
                *archetype_required,
                "fraction_heat_capacity_roof_external",
            ]
        elif rcmethod_val == 2:
            # gen_building() calls calculate_x1 unconditionally for BOTH wall and
            # roof when rcmethod == 2 (suews_phys_stebbs.f95:2692-2697), even
            # when ratio_window_to_wall == 1.0.
            outer_params = [
                "thickness_roof_outer",
                "conductivity_roof_outer",
                "density_roof_outer",
                "specific_heat_capacity_roof_outer",
                "thickness_wall_outer",
                "conductivity_wall_outer",
                "density_wall_outer",
                "specific_heat_capacity_wall_outer",
                *STEBBS_PARAMETERISED_WALL_BULK_REQUIRED,
            ]
            archetype_required = [*archetype_required, *outer_params]

        # Validate stebbs required params
        _check_required(stebbs, stebbs_required)
        # Validate building_archetype required params
        _check_required(building_archetype, archetype_required)

        ## Always list all missing parameters, regardless of count
        if missing_params:
            param_list = ", ".join(missing_params)
            issues.append(
                f"Missing required STEBBS parameters: {param_list} (required when STEBBS is enabled)"
            )

        return issues

    def _needs_rsl_validation(self) -> bool:
        """
        Determine if the RSL method is explicitly enabled.

        Returns
        -------
        bool
            True if `rsl_method` is set to 2 and was explicitly configured by the user,
            False otherwise.

        Notes
        -----
        - Validation is only triggered if `rsl_method == 2` AND the value was explicitly set
          (not just the default value).
        - Uses Pydantic's `model_fields_set` to distinguish user-provided values from defaults.
        """
        if not hasattr(self.model, "physics") or not hasattr(
            self.model.physics, "roughness_sublayer"
        ):
            return False

        rm = self.model.physics.roughness_sublayer
        method = getattr(rm, "value", rm)
        try:
            method = int(method)
        except (TypeError, ValueError):
            pass

        # Only validate if method == 2 AND it was explicitly set
        if method == 2:
            return self._is_physics_explicitly_configured("roughness_sublayer")
        return False

    def _validate_rsl(self, site: Site, site_index: int) -> List[str]:
        """
        Validate RSL (Roughness Sublayer) method requirements for a site.

        If `rsl_method == 2`, then for any site where `bldgs.sfr > 0`,
        `bldgs.faibldg` must be set and non-null.

        Parameters
        ----------
        site : Site
            The site object to validate.
        site_index : int
            Index of the site in the configuration.

        Returns
        -------
        issues : list of str
            List of issue messages describing any missing required parameters.

        Notes
        -----
        - Only applies if `rsl_method == 2` is explicitly set.
        - Checks that for each site with buildings (`bldgs.sfr > 0`), the
          frontal area index (`bldgs.faibldg`) is provided.
        """
        issues: List[str] = []
        props = getattr(site, "properties", None)
        if not props or not hasattr(props, "land_cover") or not props.land_cover:
            return issues

        lc = props.land_cover
        bldgs = getattr(lc, "bldgs", None)
        if not bldgs or not hasattr(bldgs, "sfr") or bldgs.sfr is None:
            return issues

        sfr = getattr(bldgs.sfr, "value", bldgs.sfr)
        try:
            sfr = float(sfr)
        except (TypeError, ValueError):
            sfr = 0.0

        if sfr > 0:
            for field_name in RSL_VARIABLE_BLDGS_REQUIRED:
                field = getattr(bldgs, field_name, None)
                val = getattr(field, "value", field) if field is not None else None
                if val is None:
                    site_name = getattr(site, "name", f"Site {site_index}")
                    issues.append(
                        f"{site_name}: for rsl_method=2 and bldgs.sfr={sfr}, bldgs.{field_name} must be set"
                    )
        return issues

    def _needs_storage_validation(self) -> bool:
        """
        Determine if DyOHM storage-heat method is explicitly enabled.

        Returns
        -------
        bool
            True if `storage_heat_method` is set to 6, 7, or 8 and was explicitly configured by the user,
            False otherwise.

        Notes
        -----
        - Validation is only triggered if `storage_heat_method` is 6, 7, or 8 AND the value was explicitly set
          (not just the default value).
        - Uses Pydantic's `model_fields_set` to distinguish user-provided values from defaults.
        """
        if not hasattr(self.model, "physics") or not hasattr(
            self.model.physics, "storage_heat"
        ):
            return False

        shm = getattr(
            self.model.physics.storage_heat,
            "value",
            self.model.physics.storage_heat,
        )
        shm = getattr(shm, "value", shm)
        try:
            shm = int(shm)
        except (TypeError, ValueError):
            pass

        # Only validate if method == 6, 7, or 8 AND it was explicitly set
        if shm in {6, 7, 8}:
            return self._is_physics_explicitly_configured("storage_heat")
        return False
    
    def _needs_same_albedo_wall_validation(self) -> bool:
        """
        Check if the same_albedo_wall option is enabled.

        Returns
        -------
        bool
            True if the 'same_albedo_wall' option is set to 1, False otherwise.

        Notes
        -----
        This method determines whether the validation for identical wall albedo
        across all wall layers should be performed, based on the configuration
        of the 'same_albedo_wall' parameter in the model physics settings.
        """
        return self._needs_same_albedo_validation("same_albedo_wall")

    def _needs_same_albedo_roof_validation(self) -> bool:
        """
        Check if the same_albedo_roof option is enabled.

        Returns
        -------
        bool
            True if the 'same_albedo_roof' option is set to 1, False otherwise.

        Notes
        -----
        This method determines whether the validation for identical roof albedo
        across all roof layers should be performed, based on the configuration
        of the 'same_albedo_roof' parameter in the model physics settings.
        """
        return self._needs_same_albedo_validation("same_albedo_roof")

    def _needs_same_albedo_validation(self, attr: str) -> bool:
        """
        Helper for same_albedo_wall/roof validation.

        Parameters
        ----------
        attr : str
            Name of the physics attribute to check (e.g., "same_albedo_wall", "same_albedo_roof").

        Returns
        -------
        bool
            True if the specified attribute is set to 1 (enabled), False otherwise.

        Notes
        -----
        This method checks whether the given attribute in the model physics
        configuration is explicitly enabled (set to 1), which triggers
        validation for identical surface properties (e.g., albedo or emissivity)
        across all relevant layers.
        """
        # gh#1456 / #2363: same_albedo_* live under model.physics.stebbs and
        # apply only when STEBBS is active.
        if self._composed_stebbsmethod() == 0:
            return False
        physics = getattr(self.model, "physics", None)
        stebbs = getattr(physics, "stebbs", None) if physics else None
        if not stebbs or not hasattr(stebbs, attr):
            return False
        val = getattr(getattr(stebbs, attr), "value", getattr(stebbs, attr))
        try:
            return int(val) == 1
        except (TypeError, ValueError):
            return False

    def _needs_same_emissivity_wall_validation(self) -> bool:
        """
        Check if the same_emissivity_wall option is enabled.

        Returns
        -------
        bool
            True if the 'same_emissivity_wall' option is set to 1, False otherwise.

        Notes
        -----
        This method determines whether the validation for identical wall emissivity
        across all wall layers should be performed, based on the configuration
        of the 'same_emissivity_wall' parameter in the model physics settings.
        """
        return self._needs_same_emissivity_validation("same_emissivity_wall")

    def _needs_same_emissivity_roof_validation(self) -> bool:
        """
        Check if the same_emissivity_roof option is enabled.

        Returns
        -------
        bool
            True if the 'same_emissivity_roof' option is set to 1, False otherwise.

        Notes
        -----
        This method determines whether the validation for identical roof emissivity
        across all roof layers should be performed, based on the configuration
        of the 'same_emissivity_roof' parameter in the model physics settings.
        """
        return self._needs_same_emissivity_validation("same_emissivity_roof")

    def _needs_same_emissivity_validation(self, attr: str) -> bool:
        """
        Helper for same_emissivity_wall/roof validation.

        Parameters
        ----------
        attr : str
            Name of the physics attribute to check (e.g., "same_emissivity_wall", "same_emissivity_roof").

        Returns
        -------
        bool
            True if the specified attribute is set to 1 (enabled), False otherwise.

        Notes
        -----
        This method checks whether the given attribute in the model physics
        configuration is explicitly enabled (set to 1), which triggers
        validation for identical surface emissivity across all relevant layers.
        """
        # gh#1456 / #2363: same_emissivity_* live under model.physics.stebbs
        # and apply only when STEBBS is active.
        if self._composed_stebbsmethod() == 0:
            return False
        physics = getattr(self.model, "physics", None)
        stebbs = getattr(physics, "stebbs", None) if physics else None
        if not stebbs or not hasattr(stebbs, attr):
            return False
        val = getattr(getattr(stebbs, attr), "value", getattr(stebbs, attr))
        try:
            return int(val) == 1
        except (TypeError, ValueError):
            return False

    def _is_physics_explicitly_configured(self, option_name: str) -> bool:
        """Check whether a physics option was explicitly set by the user.

        Uses Pydantic v2 ``model_fields_set`` to distinguish user-provided
        values from defaults, so conditional validation only fires when the
        user actively chose the option.

        Parameters
        ----------
        option_name : str
            Name of the physics field to check (e.g. ``"rsl_method"``).
        """
        physics = getattr(self.model, "physics", None)
        return bool(physics and hasattr(physics, "model_fields_set") and option_name in physics.model_fields_set)

    def _validate_storage(self, site: Site, site_index: int) -> List[str]:
        """
        Validate DyOHM storage-heat method requirements for a site.

        This function checks that all required parameters for the DyOHM storage-heat
        method (storage_heat_method 6, 7, or 8) are present and valid for the given site.
        It ensures that required building material properties and initial-state
        arrays are non-empty and contain only finite numeric values. Building material
        properties and ``lambda_c`` are required only for methods 6 and 8, which
        calculate building DyOHM coefficients. STEBBS owns the building storage
        heat and temperatures in method 7, which requires SPARTACUS-Surface net
        radiation.

        Parameters
        ----------
        site : Site
            The site object to validate.
        site_index : int
            Index of the site in the configuration.

        Returns
        -------
        issues : list of str
            List of issue messages describing any missing or invalid parameters.

        Notes
        -----
        - For methods 6 and 8, checks ``land_cover.bldgs.thermal_layers`` rather
          than a SPARTACUS wall.
        - Ensures that required material-property arrays are non-empty and finite.
          Methods 6 and 8 require building dz, k, and rho_cp. Method 7 does not
          use the building material layers.
        - Requires method 7 to use SPARTACUS-Surface net radiation (1001--1003),
          which consumes the separate STEBBS roof and wall temperatures.
        - Checks that lambda_c is set and non-null for methods 6 and 8.
        """
        issues: List[str] = []

        site_name = getattr(site, "name", f"Site {site_index}")
        props = getattr(site, "properties", None)
        states = getattr(site, "initial_states", None)
        if not props:
            return issues

        physics = getattr(getattr(self, "model", None), "physics", None)
        storage_heat = getattr(physics, "storage_heat", None)
        storage_heat_method = getattr(storage_heat, "value", storage_heat)
        storage_heat_method = getattr(storage_heat_method, "value", storage_heat_method)
        try:
            storage_heat_method = int(storage_heat_method)
        except (TypeError, ValueError):
            storage_heat_method = None

        if storage_heat_method == 7:
            net_radiation = getattr(physics, "net_radiation", None)
            net_radiation_method = getattr(
                net_radiation, "value", net_radiation
            )
            net_radiation_method = getattr(
                net_radiation_method, "value", net_radiation_method
            )
            try:
                net_radiation_method = int(net_radiation_method)
            except (TypeError, ValueError):
                net_radiation_method = None
            if net_radiation_method not in {1001, 1002, 1003}:
                issues.append(
                    f"{site_name}: storage_heat_method 7 uses separate STEBBS "
                    "roof and wall temperatures and requires "
                    "model.physics.net_radiation to be a SPARTACUS-Surface "
                    "method (1001, 1002, or 1003)"
                )

        land_cover = getattr(props, "land_cover", None)
        bldgs = getattr(land_cover, "bldgs", None) if land_cover else None

        if storage_heat_method in DYOHM_BUILDING_METHODS:
            if bldgs is None:
                issues.append(
                    f"{site_name}: storage_heat_method {storage_heat_method} "
                    "(building DyOHM) selected -> missing "
                    "properties.land_cover.bldgs"
                )
            else:
                th = getattr(bldgs, "thermal_layers", None)
                for arr in DYOHM_BUILDING_LAYERS_REQUIRED:
                    field = getattr(th, arr, None) if th else None
                    vals = getattr(field, "value", field)
                    if (
                        not isinstance(vals, list)
                        or len(vals) == 0
                        or any(
                            not isinstance(v, (int, float))
                            or isinstance(v, bool)
                            or not np.isfinite(v)
                            for v in vals
                        )
                    ):
                        issues.append(
                            f"{site_name}: storage_heat_method "
                            f"{storage_heat_method} selected -> "
                            "properties.land_cover.bldgs.thermal_layers."
                            f"{arr} must be a non-empty list of finite numeric "
                            "values (no nulls, NaN, or infinities)"
                        )

        if storage_heat_method in DYOHM_BUILDING_METHODS:
            lam_field = getattr(props, "lambda_c", None)
            lam = getattr(lam_field, "value", lam_field)
            if (
                lam in (None, "")
                or not isinstance(lam, (int, float))
                or isinstance(lam, bool)
                or not np.isfinite(lam)
            ):
                issues.append(
                    f"{site_name}: storage_heat_method {storage_heat_method} (DyOHM building) selected -> "
                    "properties.lambda_c must be set and non-null"
                )

        return issues

    def _validate_same_surface_property(
        self,
        site: Site,
        site_index: int,
        surface_type: str,
        layers_attr: str,
        layer_field: str,
        archetype_attr: str,
        param_name: str,
        property_name: str,
    ) -> List[str]:
        """Validate that a surface property is uniform across layers and matches the archetype.

        Delegates the actual invariant checks to
        ``validation.rules.hard_invariants.check_same_surface_property``.
        """
        from ..validation.rules.hard_invariants import check_same_surface_property

        site_name = getattr(site, "name", f"Site {site_index}")
        props = getattr(site, "properties", None)
        vl = getattr(props, "vertical_layers", None) if props is not None else None
        layers = getattr(vl, layers_attr, None) if vl is not None else None

        layer_values = None
        if layers:
            layer_values = []
            for layer in layers:
                field = getattr(layer, layer_field, None)
                layer_values.append(
                    getattr(field, "value", field) if field is not None else None
                )

        ba = getattr(props, "building_archetype", None) if props is not None else None
        arch_field = getattr(ba, archetype_attr, None) if ba is not None else None
        arch_raw = (
            getattr(arch_field, "value", arch_field) if arch_field is not None else None
        )

        violations = check_same_surface_property(
            layer_values,
            arch_raw,
            site_name=site_name,
            layers_attr=layers_attr,
            layer_field=layer_field,
            archetype_attr=archetype_attr,
            param_name=param_name,
            property_name=property_name,
            archetype_present=ba is not None,
            tol=SAME_SURFACE_TOL,
        )
        return [v.message for v in violations]

    def _validate_same_albedo_wall(self, site: Site, site_index: int) -> List[str]:
        """
        Validate that wall albedo is uniform across all wall layers and matches the building archetype.

        Returns
        -------
        list of str
            List of issue messages if validation fails; empty if valid.

        Notes
        -----
        - Checks that all wall albedo values in vertical_layers.walls are identical (within tolerance).
        - Checks that the common wall albedo matches properties.building_archetype.reflectivity_wall_external.
        - Used when same_albedo_wall option is enabled.
        """
        return self._validate_same_surface_property(
            site, site_index, "wall", "walls", "alb", "reflectivity_wall_external",
            "same_albedo_wall", "albedo",
        )

    def _validate_same_albedo_roof(self, site: Site, site_index: int) -> List[str]:
        """
        Validate that roof albedo is uniform across all roof layers and matches the building archetype.

        Returns
        -------
        list of str
            List of issue messages if validation fails; empty if valid.

        Notes
        -----
        - Checks that all roof albedo values in vertical_layers.roofs are identical (within tolerance).
        - Checks that the common roof albedo matches properties.building_archetype.reflectivity_roof_external.
        - Used when same_albedo_roof option is enabled.
        """
        return self._validate_same_surface_property(
            site, site_index, "roof", "roofs", "alb", "reflectivity_roof_external",
            "same_albedo_roof", "albedo",
        )

    def _validate_same_emissivity_wall(self, site: Site, site_index: int) -> List[str]:
        """
        Validate that wall emissivity is uniform across all wall layers and matches the building archetype.

        Returns
        -------
        list of str
            List of issue messages if validation fails; empty if valid.

        Notes
        -----
        - Checks that all wall emissivity values in vertical_layers.walls are identical (within tolerance).
        - Checks that the common wall emissivity matches properties.building_archetype.emissivity_wall_external.
        - Used when same_emissivity_wall option is enabled.
        """
        return self._validate_same_surface_property(
            site, site_index, "wall", "walls", "emis", "emissivity_wall_external",
            "same_emissivity_wall", "emissivity",
        )

    def _validate_same_emissivity_roof(self, site: Site, site_index: int) -> List[str]:
        """
        Validate that roof emissivity is uniform across all roof layers and matches the building archetype.

        Returns
        -------
        list of str
            List of issue messages if validation fails; empty if valid.

        Notes
        -----
        - Checks that all roof emissivity values in vertical_layers.roofs are identical (within tolerance).
        - Checks that the common roof emissivity matches properties.building_archetype.emissivity_roof_external.
        - Used when same_emissivity_roof option is enabled.
        """
        return self._validate_same_surface_property(
            site, site_index, "roof", "roofs", "emis", "emissivity_roof_external",
            "same_emissivity_roof", "emissivity",
        )

    def _needs_spartacus_validation(self) -> bool:
        """
        Determine if SPARTACUS method is enabled.

        Returns
        -------
        bool
            True if SPARTACUS is enabled (i.e., net_radiation_method is 1001, 1002, or 1003), False otherwise.

        Notes
        -----
        SPARTACUS is enabled when the model physics parameter `net_radiation_method`
        is set to one of the following values: 1001, 1002, or 1003.
        """
        spartacus_methods = {1001, 1002, 1003}
        netrad_method = _unwrap_value(getattr(self.model.physics, "net_radiation", None))
        try:
            netrad_method = int(netrad_method)
        except (TypeError, ValueError):
            pass
        return netrad_method in spartacus_methods

    def _validate_spartacus_building_height(self, site: Site, site_index: int) -> List[str]:
        """
        Check that building heights do not exceed the SPARTACUS domain top.

        If SPARTACUS is enabled, this function enforces that:
        - The building height (bldgh) does not exceed the domain top (height[nlayer]).
        - If stebbs_method == 1, the archetype's archetype_height also does not exceed the domain top.

        Parameters
        ----------
        site : Site
            The site object to validate.
        site_index : int
            Index of the site in the configuration.

        Returns
        -------
        issues : list of str
            List of issue messages if validation fails; empty if valid.

        Notes
        -----
        - The domain top is defined as the last entry in the vertical_layers.height array (height[nlayer]).
        - If stebbs_method == 1, both bldgh and archetype_height are checked.
        - All issues are reported with the site name for clarity.
        """
        issues: List[str] = []
        site_name = getattr(site, "name", f"Site {site_index}")
        props = getattr(site, "properties", None)
        if not props or not hasattr(props, "land_cover") or not props.land_cover:
            return issues

        bldgs = getattr(props.land_cover, "bldgs", None)
        bldgh = _unwrap_value(getattr(bldgs, "bldgh", None)) if bldgs else None
        vertical_layers = getattr(props, "vertical_layers", None)
        height_arr = _unwrap_value(getattr(vertical_layers, "height", None)) if vertical_layers else None
        nlayer = _unwrap_value(getattr(vertical_layers, "nlayer", None)) if vertical_layers else None

        if (
            height_arr is not None and
            nlayer is not None and
            isinstance(height_arr, (list, tuple)) and
            len(height_arr) > nlayer
        ):
            spartacus_top = height_arr[nlayer]
            if bldgh is not None and bldgh > spartacus_top:
                issues.append(
                    f"Site '{site_name}' has bldgh={bldgh} exceeding SPARTACUS domain top (height[{nlayer}]={spartacus_top})."
                )

            # Whenever STEBBS is enabled, also check archetype_height (gh#2694).
            stebbs_method_val = self._composed_stebbsmethod()

            if stebbs_method_val in (1, 2):
                building_archetype = getattr(props, "building_archetype", None)
                building_height = _unwrap_value(getattr(building_archetype, "archetype_height", None)) if building_archetype else None
                if building_height is not None and building_height > spartacus_top:
                    issues.append(
                        f"Site '{site_name}' has archetype_height={building_height} exceeding SPARTACUS domain top (height[{nlayer}]={spartacus_top})."
                    )
        return issues

    def _validate_spartacus_sfr(self, site: Site, site_index: int) -> list:
        """
        Validate SPARTACUS surface-fraction bounds for a site.

        SPARTACUS vertical-layer fractions describe radiative geometry, so the
        layer fractions do not have to equal the corresponding land-cover
        fractions. Building and vegetation fractions are still checked together
        so that no layer exceeds full occupancy.

        Returns
        -------
        list of str
            List of issue messages if validation fails; empty if valid.
        """
        issues: list = []
        site_name = getattr(site, "name", f"Site {site_index}")
        props = getattr(site, "properties", None)
        if not props:
            return issues

        vertical_layers = getattr(props, "vertical_layers", None)
        if not vertical_layers:
            return issues

        building_frac = _unwrap_value(getattr(vertical_layers, "building_frac", None))
        veg_frac = _unwrap_value(getattr(vertical_layers, "veg_frac", None))
        if not isinstance(veg_frac, (list, tuple)):
            return issues

        tol = 1e-6

        def _layer_fraction_at(values: list | tuple, layer_idx: int) -> float | None:
            if layer_idx >= len(values):
                return 0.0
            return _unwrap_value(values[layer_idx])

        # Per-layer occupancy bound: buildings and vegetation together cannot
        # exceed full occupancy in any layer. Needs both fraction arrays.
        if isinstance(building_frac, (list, tuple)):
            for layer_idx in range(max(len(building_frac), len(veg_frac))):
                building_layer_frac = _layer_fraction_at(building_frac, layer_idx)
                veg_layer_frac = _layer_fraction_at(veg_frac, layer_idx)
                if building_layer_frac is None or veg_layer_frac is None:
                    continue
                layer_total = building_layer_frac + veg_layer_frac
                if layer_total - 1.0 > tol:
                    issues.append(
                        f"{site_name}: vertical_layers.building_frac[{layer_idx}] "
                        f"+ vertical_layers.veg_frac[{layer_idx}] ({layer_total}) "
                        "exceeds 1.0"
                    )

        # Trunk / near-ground rule needs only the vegetation profile: if any
        # upper layer carries vegetation, the lowest layer must be non-zero.
        first_veg_frac = _unwrap_value(veg_frac[0]) if veg_frac else None
        upper_has_vegetation = False
        for veg_layer_frac in veg_frac[1:]:
            veg_layer_frac = _unwrap_value(veg_layer_frac)
            if veg_layer_frac is not None and veg_layer_frac > tol:
                upper_has_vegetation = True
                break
        if upper_has_vegetation and (
            first_veg_frac is None or first_veg_frac <= tol
        ):
            issues.append(
                f"{site_name}: vertical_layers.veg_frac[0] must be greater "
                "than 0 when vegetation is present in upper layers"
            )

        return issues

    def _validate_spartacus_veg_dimensions(self, site: Site, site_index: int) -> list:
        """
        Validate that veg_scale and veg_frac are zero above the tree canopy layer.

        This check ensures that vegetation-related arrays (veg_scale and veg_frac)
        are zero for all layers above the tallest tree in the site. The procedure is:

        1. Determine the maximum tree height (max_tree) from dectr and evetr heights.
        2. Find the first vertical layer index (layer_index) such that
           max_tree <= height[layer_index].
        3. For all layers from layer_index to nlayer-1 (inclusive), check that
           veg_scale and veg_frac are zero (within a small tolerance).

        Parameters
        ----------
        site : Site
            The site object to validate.
        site_index : int
            Index of the site in the configuration.

        Returns
        -------
        issues : list of str
            List of issue messages if validation fails; empty if valid.

        Notes
        -----
        - If no tree heights are provided, or height array is too short, no issues are reported.
        - Uses np.isclose with atol=1e-6 for floating point comparisons.
        """
        issues: list = []
        site_name = getattr(site, "name", f"Site {site_index}")

        vertical_layers = getattr(getattr(site, "properties", None), "vertical_layers", None)
        land_cover = getattr(getattr(site, "properties", None), "land_cover", None)

        # Get tree heights
        height_deciduous_tree = _unwrap_value(getattr(getattr(land_cover, "dectr", None), "height_deciduous_tree", None)) if land_cover and getattr(land_cover, "dectr", None) else None
        height_evergreen_tree = _unwrap_value(getattr(getattr(land_cover, "evetr", None), "height_evergreen_tree", None)) if land_cover and getattr(land_cover, "evetr", None) else None

        # Compute max_tree
        tree_heights = [h for h in [height_deciduous_tree, height_evergreen_tree] if h is not None]
        if not tree_heights:
            return issues  # No tree heights to check

        max_tree = max(tree_heights)

        # Get height array (should be nlayer+1)
        height_arr = _unwrap_value(getattr(vertical_layers, "height", None)) if vertical_layers else None
        if not isinstance(height_arr, (list, tuple)) or len(height_arr) < 2:
            return issues  # Not enough height info

        # Find the first layer where max_tree <= height[layer] (layer index 1..nlayer)
        layer_index = None
        for i in range(1, len(height_arr)):
            if max_tree <= height_arr[i]:
                layer_index = i
                break
        if layer_index is None:
            # max_tree exceeds all layers
            issues.append(
                f"Site {site_name}: max_tree ({max_tree}) exceeds all vertical_layers heights."
            )
            return issues

        # Check veg_scale and veg_frac from the tree layer onward (layer_index to nlayer-1)
        veg_scale = _unwrap_value(getattr(vertical_layers, "veg_scale", None)) if vertical_layers else None
        veg_frac = _unwrap_value(getattr(vertical_layers, "veg_frac", None)) if vertical_layers else None

        nlayer = len(height_arr) - 1  # nlayer is height_arr length minus 1

        for arr_name, arr in [("veg_scale", veg_scale), ("veg_frac", veg_frac)]:
            if isinstance(arr, (list, tuple)):
                for i in range(layer_index, min(nlayer, len(arr))):
                    val = arr[i]
                    if not np.isclose(val, 0, atol=1e-6):
                        issues.append(
                            f"Site {site_name}: {arr_name}[{i}] should be zero (provided max tree height {max_tree} does not reach height {height_arr[i+1]} of layer {i+1})."
                        )
        return issues

    def _validate_spartacus_storage_heat_method_dependency(
        self, site: Site, site_index: int
    ) -> list[str]:
        """Validate storage heat method dependencies when SPARTACUS is employed.

        Delegates to ``validation.rules.hard_invariants.check_spartacus_storage_heat``
        so ``SUEWSConfig`` and Phase B enforce the exact same contract (gh#1834).
        """
        from ..validation.rules.hard_invariants import check_spartacus_storage_heat

        site_name = getattr(site, "name", f"Site {site_index}")

        physics = getattr(self.model, "physics", None)
        net_rad_method = _unwrap_value(getattr(physics, "net_radiation", None))
        try:
            net_rad_method = int(net_rad_method)
        except (TypeError, ValueError):
            net_rad_method = None

        storage_heat_method = _unwrap_value(getattr(physics, "storage_heat", None))
        try:
            storage_heat_method = int(storage_heat_method)
        except (TypeError, ValueError):
            storage_heat_method = None

        props = getattr(site, "properties", None)
        land_cover = getattr(props, "land_cover", None)
        bldgs = getattr(land_cover, "bldgs", None)
        sfr_value = _unwrap_value(getattr(bldgs, "sfr", None))
        try:
            sfr_value = float(sfr_value)
        except (TypeError, ValueError):
            sfr_value = None

        violations = check_spartacus_storage_heat(
            net_rad_method,
            storage_heat_method,
            bldgs_present=sfr_value is not None and sfr_value > BUILDING_PRESENT_SFR_TOL,
            bldgs_sfr=sfr_value,
            stebbs_method=self._composed_stebbsmethod(),
            site_name=site_name,
            check_stebbs_for_method_7=True,
        )
        return [v.message for v in violations]

    def _validate_stebbs_qf_coupling(self) -> list[str]:
        """Require coupled STEBBS for STEBBS anthropogenic heat (``emissions == 7``).

        Delegates to ``validation.rules.hard_invariants.check_stebbs_qf_coupling``
        so ``SUEWSConfig`` and Phase B enforce the same contract (gh#2373).
        """
        from ..validation.rules.hard_invariants import check_stebbs_qf_coupling

        physics = getattr(self.model, "physics", None)
        violations = check_stebbs_qf_coupling(
            resolve_emissions_code(physics),
            resolve_storage_heat_code(physics),
            self._composed_stebbsmethod(),
            resolve_net_radiation_code(physics),
        )
        return [v.message for v in violations]

    def _validate_conditional_parameters(self) -> List[str]:
        """
        Run conditional, method-specific validations for all sites.

        This method performs additional validation checks that depend on the
        configuration of specific model options, such as STEBBS, RSL, StorageHeat,
        same_albedo_wall/roof, same_emissivity_wall/roof, and SPARTACUS. These
        checks are only executed if the corresponding method is enabled in the
        model configuration.

        Returns
        -------
        list of str
            List of issue messages describing any validation failures found.

        Notes
        -----
        - STEBBS: Validates required STEBBS and building archetype parameters when
          `stebbs_method == 1`.
        - RSL: Validates that `bldgs.faibldg` is set when `rsl_method == 2`.
        - StorageHeat: Checks DyOHM storage-heat method requirements when
          `storage_heat_method == 6, 7, or 8`.
        - same_albedo_wall/roof: Ensures uniform albedo across wall/roof layers and
          matches the building archetype if enabled.
        - same_emissivity_wall/roof: Ensures uniform emissivity across wall/roof
          layers and matches the building archetype if enabled.
        - SPARTACUS: Validates building height, surface fraction, and vegetation
          layer consistency when SPARTACUS is enabled, as well as storage heat method
          and STEBBS dependencies.
        - STEBBS anthropogenic heat: ``emissions == 7`` requires STEBBS storage
          heat, an enabled STEBBS model and SPARTACUS radiation.

        All issues found are accumulated and returned as a list of messages.
        """
        all_issues: List[str] = self._validate_stebbs_qf_coupling()
        if all_issues:
            self._validation_summary["issue_types"].add("STEBBS anthropogenic heat")

        # Determine which checks to run once up front
        needs_stebbs = self._needs_stebbs_validation()
        needs_rsl = self._needs_rsl_validation()
        needs_storage = self._needs_storage_validation()
        needs_same_albedo_wall = self._needs_same_albedo_wall_validation()
        needs_same_albedo_roof = self._needs_same_albedo_roof_validation()
        needs_same_emissivity_wall = self._needs_same_emissivity_wall_validation()
        needs_same_emissivity_roof = self._needs_same_emissivity_roof_validation()
        needs_spartacus = self._needs_spartacus_validation()

        # Nothing to do?
        if not (needs_stebbs or needs_rsl or needs_storage or needs_same_albedo_wall
                or needs_same_albedo_roof or needs_same_emissivity_wall or needs_same_emissivity_roof or needs_spartacus):
            return all_issues

        for idx, site in enumerate(self.sites):
            site_name = getattr(site, "name", f"Site {idx}")

            # STEBBS
            if needs_stebbs:
                stebbs_issues = self._validate_stebbs(site, idx)
                if stebbs_issues:
                    self._validation_summary["issue_types"].add("STEBBS parameters")
                    if site_name not in self._validation_summary["sites_with_issues"]:
                        self._validation_summary["sites_with_issues"].append(site_name)
                    all_issues.extend(stebbs_issues)

            # RSL
            if needs_rsl:
                rsl_issues = self._validate_rsl(site, idx)
                if rsl_issues:
                    self._validation_summary["issue_types"].add("RSL faibldg")
                    if site_name not in self._validation_summary["sites_with_issues"]:
                        self._validation_summary["sites_with_issues"].append(site_name)
                    all_issues.extend(rsl_issues)

            # StorageHeat (DyOHM)
            if needs_storage:
                storage_issues = self._validate_storage(site, idx)
                if storage_issues:
                    self._validation_summary["issue_types"].add(
                        "StorageHeat parameters"
                    )
                    if site_name not in self._validation_summary["sites_with_issues"]:
                        self._validation_summary["sites_with_issues"].append(site_name)
                    all_issues.extend(storage_issues)
            
            # same_albedo_wall
            if needs_same_albedo_wall:
                same_albedo_wall_issues = self._validate_same_albedo_wall(site, idx)
                if same_albedo_wall_issues:
                    self._validation_summary["issue_types"].add(
                        "same_albedo_wall parameters"
                    )
                    if site_name not in self._validation_summary["sites_with_issues"]:
                        self._validation_summary["sites_with_issues"].append(site_name)
                    all_issues.extend(same_albedo_wall_issues)

            # same_albedo_roof
            if needs_same_albedo_roof:
                same_albedo_roof_issues = self._validate_same_albedo_roof(site, idx)
                if same_albedo_roof_issues:
                    self._validation_summary["issue_types"].add(
                        "same_albedo_roof parameters"
                    )
                    if site_name not in self._validation_summary["sites_with_issues"]:
                        self._validation_summary["sites_with_issues"].append(site_name)
                    all_issues.extend(same_albedo_roof_issues)

            # same_emissivity_wall
            if needs_same_emissivity_wall:
                same_emissivity_wall_issues = self._validate_same_emissivity_wall(site, idx)
                if same_emissivity_wall_issues:
                    self._validation_summary["issue_types"].add(
                        "same_emissivity_wall parameters"
                    )
                    if site_name not in self._validation_summary["sites_with_issues"]:
                        self._validation_summary["sites_with_issues"].append(site_name)
                    all_issues.extend(same_emissivity_wall_issues)

            # same_emissivity_roof
            if needs_same_emissivity_roof:
                same_emissivity_roof_issues = self._validate_same_emissivity_roof(site, idx)
                if same_emissivity_roof_issues:
                    self._validation_summary["issue_types"].add(
                        "same_emissivity_roof parameters"
                    )
                    if site_name not in self._validation_summary["sites_with_issues"]:
                        self._validation_summary["sites_with_issues"].append(site_name)
                    all_issues.extend(same_emissivity_roof_issues)

            # SPARTACUS building height, sfr, and vegetation consistency checks
            if needs_spartacus:
                spartacus_issues = self._validate_spartacus_building_height(site, idx)
                if spartacus_issues:
                    self._validation_summary["issue_types"].add("SPARTACUS building height")
                    if site_name not in self._validation_summary["sites_with_issues"]:
                        self._validation_summary["sites_with_issues"].append(site_name)
                    all_issues.extend(spartacus_issues)

                spartacus_sfr_issues = self._validate_spartacus_sfr(site, idx)
                if spartacus_sfr_issues:
                    self._validation_summary["issue_types"].add("SPARTACUS SFR")
                    if site_name not in self._validation_summary["sites_with_issues"]:
                        self._validation_summary["sites_with_issues"].append(site_name)
                    all_issues.extend(spartacus_sfr_issues)

                spartacus_veg_issues = self._validate_spartacus_veg_dimensions(site, idx)
                if spartacus_veg_issues:
                    self._validation_summary["issue_types"].add("SPARTACUS vegetation layer consistency")
                    if site_name not in self._validation_summary["sites_with_issues"]:
                        self._validation_summary["sites_with_issues"].append(site_name)
                    all_issues.extend(spartacus_veg_issues)

                spartacus_storage_issues = self._validate_spartacus_storage_heat_method_dependency(site, idx)
                if spartacus_storage_issues:
                    self._validation_summary["issue_types"].add("SPARTACUS storage heat method")
                    if site_name not in self._validation_summary["sites_with_issues"]:
                        self._validation_summary["sites_with_issues"].append(site_name)
                    all_issues.extend(spartacus_storage_issues)

        return all_issues

    def _check_critical_null_physics_params(self) -> List[str]:
        """
        Check for critical null physics parameters that would cause runtime crashes.

        This method inspects the model physics parameters that are critical for
        simulation and must not be set to None. If any of these parameters are
        missing or set to null, a runtime crash will occur (e.g., when converting
        to DataFrame state or running the model).

        Returns
        -------
        List[str]
            List of error messages for each critical parameter found to be null.

        Notes
        -----
        - The list of critical parameters is defined in ``core.model``
          (``REQUIRED_PHYSICS_OPTIONS`` + ``REQUIRED_STEBBS_SWITCHES``).
        - Handles both direct values and RefValue wrappers.
        - Returns an empty list if all critical parameters are set.
        """
        critical_issues = []

        if not hasattr(self, "model") or not self.model or not self.model.physics:
            return critical_issues

        physics = self.model.physics
        # gh#1456: several critical physics switches now live on the nested
        # model.physics.stebbs object. Resolve each critical param against the
        # top-level physics first, then the nested stebbs container.
        stebbs = getattr(physics, "stebbs", None)
        stebbs_active = self._composed_stebbsmethod() != 0
        ohm_active = is_ohm_active_for_storage_heat(resolve_storage_heat_code(physics))
        base_physics_params = tuple(
            p for p in REQUIRED_PHYSICS_OPTIONS if p != "ohm_inc_qf" or ohm_active
        )
        params_to_check = (
            base_physics_params + REQUIRED_STEBBS_SWITCHES
            if stebbs_active
            else base_physics_params
        )

        for param_name in params_to_check:
            if hasattr(physics, param_name):
                container = physics
            elif stebbs is not None and hasattr(stebbs, param_name):
                container = stebbs
            else:
                continue

            param_value = getattr(container, param_name)
            # Handle RefValue wrapper
            if hasattr(param_value, "value"):
                actual_value = param_value.value
            else:
                actual_value = param_value

            # Check if the parameter is null
            if actual_value is None:
                critical_issues.append(
                    f"{param_name} is set to null and will cause runtime crash - must be set to appropriate non-null value"
                )

        return critical_issues

    def _iter_critical_null_site_param_issues(
        self,
        *,
        include_programmatic: bool = False,
        require_land_cover: bool = True,
    ) -> list[dict[str, str]]:
        """Return structured issues for critical null site-level parameters.

        Complements :meth:`_check_critical_null_physics_params` (which covers
        the top-level ``ModelPhysics`` switches) by auditing site- and
        surface-level fields that are presence- or physics-conditional.
        Missing values here are stripped from the YAML by
        ``model_dump(exclude_none=True, mode="json")`` and reach the Rust
        backend as zero; on x86_64 this produces NaN via ``0/0`` and
        ``0*Inf`` in the Fortran stomatal-conductance and LAI paths. See
        gh#1333.

        Rules applied per site:

        - For each vegetated surface (``dectr`` / ``evetr`` / ``grass``)
          with ``sfr > 0``, the surface's ``lai`` block must carry
          non-None values for ``lai_max``, ``base_temperature``,
          ``base_temperature_senescence``, ``gdd_full``, ``sdd_full``.
        - For ``bldgs`` with ``sfr > 0``: ``bldgh`` and ``faibldg`` must
          be non-None.
        - For ``evetr`` with ``sfr > 0``: ``height_evergreen_tree`` and
          ``fai_evergreen_tree`` must be non-None.
        - For ``dectr`` with ``sfr > 0``: ``height_deciduous_tree`` and
          ``fai_deciduous_tree`` must be non-None.
        - For each non-water surface (``paved``, ``bldgs``, ``evetr``,
          ``dectr``, ``grass``, ``bsoil``) with ``sfr > 0``: ``soil_depth``,
          ``soil_store_capacity`` and ``saturated_hydraulic_conductivity``
          must be non-None (gh#2077).
        - If any vegetated surface is active, the site's ``conductance``
          block must carry non-None values for all eleven fields
          (``g_max``, ``g_k``, ``g_q_base``, ``g_q_shape``, ``g_t``,
          ``g_sm``, ``kmax``, ``s1``, ``s2``, ``tl``, ``th``). Both
          ``GSModel.JARVI`` and ``GSModel.WARD`` consume these.

        - Whenever the emissions method uses it (biogenic methods 11-16,
          21-26, 31-36, 41-46), each site must give
          ``anthropogenic_emissions.co2.emission_co2_point_source``
          (:meth:`_iter_co2_point_source_issues`, gh#2001). Unlike the
          rules above, this one does not depend on an explicit
          ``land_cover`` block.

        - Under the storage-heat methods that read them (1, 3, 8), the
          land-cover OHM coefficients, and under the emissions methods that
          read them, the anthropogenic CO2 scalars
          (:meth:`_iter_active_ohm_co2_scalar_issues`, gh#2309). At load only
          an explicit null is reported; at the handoff
          (``include_programmatic``) an omitted value is reported too, on
          every site under ``require_land_cover`` and otherwise on sites
          that declared the owning block.

        Returns
        -------
        List[Dict[str, str]]
            One structured issue per missing field. Each issue carries an
            ``error_text`` for the raised exception plus the ``path`` /
            ``param`` / ``message`` / ``fix`` metadata used by the
            annotated-YAML generator.

        Notes
        -----
        Gated on raw-input presence in ``self._yaml_raw``. The check
        fires only when:

        1. The configuration was loaded from user-shaped input — a YAML
           file via ``from_yaml`` or a dict via ``from_dict``, both of
           which record the raw input (not a programmatic
           ``SUEWSConfig(sites=[Site(...)])`` construction, which does
           not), AND
        2. The site carries an explicit ``land_cover`` mapping in the raw
           input. Within that block, both user-declared surface mappings
           and omitted surfaces that remain active through
           ``default_factory`` are checked. Sites that omit
           ``land_cover`` entirely are skipped.

        Rationale: the pydantic default factories materialise every
        surface with ``sfr=1/7`` and every phenology/conductance field
        as ``None``, so a naive check fires on any sparse YAML — test
        fixtures that only exercise timezone/schema-version handling,
        docs examples that illustrate a single feature, etc. Restricting
        the check to sites with an explicit ``land_cover`` block keeps it
        focused on real user-assembled land-cover configurations, while
        still catching omitted surfaces that would otherwise stay active
        at their default fractions and silently produce NaN.
        """
        issues: List[Dict[str, str]] = []

        if not include_programmatic and getattr(self, "_yaml_raw", None) is None:
            return issues

        if not getattr(self, "sites", None):
            return issues

        yaml_raw = getattr(self, "_yaml_raw", None)
        physics = getattr(getattr(self, "model", None), "physics", None)

        def _scalar_value(value: Any) -> Any:
            """Unwrap FlexibleRefValue / Enum layers to a plain scalar."""
            value = getattr(value, "value", value)
            return getattr(value, "value", value)

        lai_method = _scalar_value(
            getattr(physics, "laimethod", LAIMethod.MODELLED)
        )
        require_calculated_lai = lai_method != LAIMethod.OBSERVED.value

        fai_method = _scalar_value(
            getattr(physics, "frontal_area_index", FAIMethod.OBSERVED)
        )
        require_provided_fai = fai_method == FAIMethod.OBSERVED.value

        biogenic_family = self._active_biogenic_co2_family()
        emissions_method = _scalar_value(getattr(physics, "emissions", None))

        def _raw_site_properties(site_index: int) -> Dict[str, Any]:
            """Return the raw ``sites[i].properties`` dict, or an empty
            dict if absent or malformed."""
            if not isinstance(yaml_raw, dict):
                return {}
            raw_sites = yaml_raw.get("sites")
            if not isinstance(raw_sites, list) or site_index >= len(raw_sites):
                return {}
            raw_site = raw_sites[site_index]
            if not isinstance(raw_site, dict):
                return {}
            raw_props = raw_site.get("properties")
            if not isinstance(raw_props, dict):
                return {}
            return raw_props

        def _raw_land_cover(site_index: int) -> Optional[Dict[str, Any]]:
            """Return the raw ``sites[i].properties.land_cover`` dict."""
            raw_props = _raw_site_properties(site_index)
            raw_lc = raw_props.get("land_cover")
            if not isinstance(raw_lc, dict):
                return None
            return raw_lc

        def _raw_surface(site_index: int, surface_name: str) -> Dict[str, Any]:
            """Return the raw ``sites[i].properties.land_cover.<surface>`` dict."""
            raw_lc = _raw_land_cover(site_index)
            if raw_lc is None:
                return {}
            raw_surface = raw_lc.get(surface_name)
            if not isinstance(raw_surface, dict):
                return {}
            return raw_surface

        def _surface_requires_validation(site_index: int, surface_name: str) -> bool:
            """True if this surface should participate in hard-fail checks.

            Covers both explicitly declared mappings and surfaces omitted
            from an explicit ``land_cover`` block, because omitted
            surfaces still materialise with ``sfr=1/7`` via
            ``default_factory``. Invalid shorthand (for example
            ``bldgs: 0.3``) is excluded here; pydantic rejects it before
            these checks run. When ``include_programmatic`` is True (at the
            execution handoff boundary), every site surface is validated even
            without a raw YAML snapshot.
            """
            if include_programmatic:
                if require_land_cover:
                    return True
                props = getattr(self.sites[site_index], "properties", None)
                fields_set = getattr(props, "model_fields_set", set())
                return "land_cover" in fields_set
            raw_lc = _raw_land_cover(site_index)
            if raw_lc is None:
                return False
            raw_surface = raw_lc.get(surface_name)
            return raw_surface is None or isinstance(raw_surface, dict)

        # Sourced from the shared registry so the documentation generator can
        # describe the same conditions to readers. Copied rather than aliased,
        # because the FAI entries below are added conditionally per call.
        lai_required = dict(LAI_REQUIRED)
        lai_calculated_only_required = dict(LAI_CALCULATED_ONLY_REQUIRED)
        conductance_required = dict(CONDUCTANCE_REQUIRED)

        building_required = dict(BUILDING_REQUIRED)
        if require_provided_fai:
            building_required.update(BUILDING_REQUIRED_PROVIDED_FAI)
        evergreen_required = dict(EVERGREEN_REQUIRED)
        if require_provided_fai:
            evergreen_required.update(EVERGREEN_REQUIRED_PROVIDED_FAI)
        deciduous_required = dict(DECIDUOUS_REQUIRED)
        if require_provided_fai:
            deciduous_required.update(DECIDUOUS_REQUIRED_PROVIDED_FAI)

        def _add_issue(
            *,
            error_text: str,
            path: str,
            param: str,
            message: str,
            fix: str,
        ) -> None:
            issues.append(
                {
                    "error_text": error_text,
                    "path": path,
                    "param": param,
                    "message": message,
                    "fix": fix,
                }
            )

        for i, site in enumerate(self.sites):
            site_name = getattr(site, "name", f"site[{i}]")
            props = getattr(site, "properties", None)
            if props is None:
                continue

            land_cover = getattr(props, "land_cover", None)

            active_veg: Dict[str, float] = {}

            if land_cover is not None:
                for surface_name in ("dectr", "evetr", "grass"):
                    if not _surface_requires_validation(i, surface_name):
                        continue
                    surface = getattr(land_cover, surface_name, None)
                    if surface is None:
                        continue
                    sfr_raw = getattr(surface, "sfr", None)
                    sfr_value = getattr(sfr_raw, "value", sfr_raw)
                    if sfr_value is None or sfr_value <= 0:
                        continue

                    active_veg[surface_name] = sfr_value

                    issues.extend(
                        self._iter_vegetated_scheme_issues(
                            i,
                            site_name,
                            surface_name,
                            surface,
                            biogenic_family=biogenic_family,
                            emissions_method=emissions_method,
                            require_lai_power=require_calculated_lai,
                            veg_sfr_total=self._vegetated_sfr_total(land_cover),
                        )
                    )

                    raw_surface = _raw_surface(i, surface_name)
                    if not isinstance(raw_surface.get("lai"), dict):
                        _add_issue(
                            error_text="",
                            path=(
                                f"sites[{i}]/properties/land_cover/{surface_name}"
                            ),
                            param="lai",
                            message=(
                                f"LAI block is required when {surface_name}.sfr > 0"
                            ),
                            fix=(
                                "Add an lai block with phenology parameters for the active vegetated surface"
                            ),
                        )

                    lai = getattr(surface, "lai", None)
                    if lai is None:
                        _add_issue(
                            error_text=(
                                f"sites[{i}] ({site_name}), land_cover.{surface_name}: "
                                f"lai block is missing but sfr={sfr_value} > 0"
                            ),
                            path=(
                                f"sites[{i}]/properties/land_cover/{surface_name}"
                            ),
                            param="lai",
                            message=(
                                f"LAI block is required when {surface_name}.sfr > 0"
                            ),
                            fix=(
                                "Add an lai block with phenology parameters for the active vegetated surface"
                            ),
                        )
                        continue
                    lai_required_fields = dict(lai_required)
                    if require_calculated_lai:
                        lai_required_fields.update(lai_calculated_only_required)

                    for field_name, (message, fix) in lai_required_fields.items():
                        raw = getattr(lai, field_name, None)
                        if getattr(raw, "value", raw) is None:
                            _add_issue(
                                error_text=(
                                    f"sites[{i}] ({site_name}), land_cover.{surface_name}.lai: "
                                    f"{field_name} is None but {surface_name}.sfr={sfr_value} > 0"
                                ),
                                path=(
                                    f"sites[{i}]/properties/land_cover/{surface_name}/lai"
                                ),
                                param=field_name,
                                message=message,
                                fix=fix,
                            )

                if _surface_requires_validation(i, "bldgs"):
                    bldgs = getattr(land_cover, "bldgs", None)
                    if bldgs is not None:
                        sfr_raw = getattr(bldgs, "sfr", None)
                        sfr_value = getattr(sfr_raw, "value", sfr_raw)
                        if sfr_value is not None and sfr_value > 0:
                            for field_name, (message, fix) in building_required.items():
                                raw = getattr(bldgs, field_name, None)
                                if getattr(raw, "value", raw) is None:
                                    _add_issue(
                                        error_text=(
                                            f"sites[{i}] ({site_name}), land_cover.bldgs: "
                                            f"{field_name} is None but bldgs.sfr={sfr_value} > 0"
                                        ),
                                        path=f"sites[{i}]/properties/land_cover/bldgs",
                                        param=field_name,
                                        message=message,
                                        fix=fix,
                                    )

                if _surface_requires_validation(i, "evetr"):
                    evetr = getattr(land_cover, "evetr", None)
                    if evetr is not None:
                        sfr_raw = getattr(evetr, "sfr", None)
                        sfr_value = getattr(sfr_raw, "value", sfr_raw)
                        if sfr_value is not None and sfr_value > 0:
                            for field_name, (message, fix) in evergreen_required.items():
                                raw = getattr(evetr, field_name, None)
                                if getattr(raw, "value", raw) is None:
                                    _add_issue(
                                        error_text=(
                                            f"sites[{i}] ({site_name}), land_cover.evetr: "
                                            f"{field_name} is None but evetr.sfr={sfr_value} > 0"
                                        ),
                                        path=f"sites[{i}]/properties/land_cover/evetr",
                                        param=field_name,
                                        message=message,
                                        fix=fix,
                                    )

                if _surface_requires_validation(i, "dectr"):
                    dectr = getattr(land_cover, "dectr", None)
                    if dectr is not None:
                        sfr_raw = getattr(dectr, "sfr", None)
                        sfr_value = getattr(sfr_raw, "value", sfr_raw)
                        if sfr_value is not None and sfr_value > 0:
                            for field_name, (message, fix) in deciduous_required.items():
                                raw = getattr(dectr, field_name, None)
                                if getattr(raw, "value", raw) is None:
                                    _add_issue(
                                        error_text=(
                                            f"sites[{i}] ({site_name}), land_cover.dectr: "
                                            f"{field_name} is None but dectr.sfr={sfr_value} > 0"
                                        ),
                                        path=f"sites[{i}]/properties/land_cover/dectr",
                                        param=field_name,
                                        message=message,
                                        fix=fix,
                                    )

                for surface_name in NON_WATER_SURFACES:
                    if not _surface_requires_validation(i, surface_name):
                        continue
                    surface = getattr(land_cover, surface_name, None)
                    if surface is None:
                        continue
                    sfr_raw = getattr(surface, "sfr", None)
                    sfr_value = getattr(sfr_raw, "value", sfr_raw)
                    if sfr_value is None or sfr_value <= 0:
                        continue
                    for field_name, (message, fix) in SOIL_REQUIRED.items():
                        raw = getattr(surface, field_name, None)
                        if getattr(raw, "value", raw) is None:
                            _add_issue(
                                error_text=(
                                    f"sites[{i}] ({site_name}), "
                                    f"land_cover.{surface_name}: "
                                    f"{field_name} is None but "
                                    f"{surface_name}.sfr={sfr_value} > 0"
                                ),
                                path=f"sites[{i}]/properties/land_cover/{surface_name}",
                                param=field_name,
                                message=message,
                                fix=fix,
                            )

            if active_veg:
                conductance = getattr(props, "conductance", None)
                raw_props = _raw_site_properties(i)
                readout = ", ".join(
                    f"{name}.sfr={sfr}" for name, sfr in active_veg.items()
                )
                if not isinstance(raw_props.get("conductance"), dict):
                    _add_issue(
                        error_text="",
                        path=f"sites[{i}]/properties",
                        param="conductance",
                        message=(
                            "Conductance block is required when vegetated surfaces are active"
                        ),
                        fix=(
                            "Add a conductance block with the required evapotranspiration parameters"
                        ),
                    )
                if conductance is None:
                    _add_issue(
                        error_text=(
                            f"sites[{i}] ({site_name}): conductance block is missing "
                            f"but vegetated surfaces are active ({readout})"
                        ),
                        path=f"sites[{i}]/properties",
                        param="conductance",
                        message=(
                            "Conductance block is required when vegetated surfaces are active"
                        ),
                        fix=(
                            "Add a conductance block with the required evapotranspiration parameters"
                        ),
                    )
                else:
                    for field_name, (message, fix) in conductance_required.items():
                        raw = getattr(conductance, field_name, None)
                        if getattr(raw, "value", raw) is None:
                            _add_issue(
                                error_text=(
                                    f"sites[{i}] ({site_name}): conductance.{field_name} "
                                    f"is None but vegetated surfaces are active ({readout})"
                                ),
                                path=f"sites[{i}]/properties/conductance",
                                param=field_name,
                                message=message,
                                fix=fix,
                            )

        issues.extend(
            [
                *self._iter_co2_point_source_issues(
                    include_programmatic=include_programmatic
                ),
                *self._iter_active_ohm_co2_scalar_issues(
                    include_omitted=include_programmatic,
                    declared_only=not require_land_cover,
                ),
            ]
        )
        issues.extend(self._iter_active_defaulted_null_issues())
        issues.extend(self._iter_active_snow_irrigation_issues())
        issues.extend(self._iter_active_thermal_issues())
        issues.extend(self._iter_active_facet_soil_issues())
        issues.extend(self._iter_active_day_profile_null_issues())
        return issues

    def validate_non_null_ref_values(self, _path: str = "") -> None:
        """Check non-optional values and consumed conditional inputs at handoff."""
        self._rebind_irrigation_owner_refs()
        super().validate_non_null_ref_values(_path)
        null_issues = [
            *self._iter_active_defaulted_null_issues(),
            *self._iter_active_snow_irrigation_issues(),
            *self._iter_active_thermal_issues(),
            *self._iter_active_facet_soil_issues(),
            *self._iter_active_day_profile_null_issues(),
            *self._iter_daywat_flag_issues(),
        ]
        if null_issues:
            raise ValueError("; ".join(issue["error_text"] for issue in null_issues))

    @staticmethod
    def _is_finite_in_range(value: Any, low: float, high: float) -> bool:
        """Return whether *value* is a non-bool finite number in ``[low, high]``."""
        return (
            isinstance(value, (int, float))
            and not isinstance(value, bool)
            and math.isfinite(float(value))
            and low <= float(value) <= high
        )

    def _check_execution_scalar_bounds(self) -> list[str]:
        """Re-check core scalar bounds bypassed by ``model_construct()`` or mutations."""
        bound_errors: list[str] = []
        for idx, site in enumerate(self.sites):
            site_name = getattr(site, "name", f"Site {idx}")
            props = getattr(site, "properties", None)
            if props is None:
                continue
            for coord, low, high in (("lat", -90.0, 90.0), ("lng", -180.0, 180.0)):
                val = _unwrap_value(getattr(props, coord, None))
                if val is not None and not self._is_finite_in_range(val, low, high):
                    bound_errors.append(
                        f"{site_name}: {coord} ({val!r}) must be finite and in "
                        f"[{int(low)}, {int(high)}]"
                    )
            land_cover = getattr(props, "land_cover", None)
            if land_cover is None:
                continue
            for surf_name in (
                "paved",
                "bldgs",
                "evetr",
                "dectr",
                "grass",
                "bsoil",
                "water",
            ):
                surf = getattr(land_cover, surf_name, None)
                if surf is None:
                    continue
                for field_name in ("sfr", "emis"):
                    raw = _unwrap_value(getattr(surf, field_name, None))
                    if raw is not None and not self._is_finite_in_range(raw, 0.0, 1.0):
                        bound_errors.append(
                            f"{site_name}: land_cover.{surf_name}.{field_name} "
                            f"({raw!r}) must be finite and in [0, 1]"
                        )
            bound_errors.extend(self._check_lai_physical_bounds(site_name, land_cover))
        return bound_errors

    def _check_lai_physical_bounds(self, site_name: str, land_cover: Any) -> list[str]:
        """Re-check the ``LAIParams`` physical range (gh#570) on live vegetated surfaces.

        ``LAIParams`` rejects out-of-range ``lai_min``/``lai_max`` at construction;
        this catches values set afterwards (``lai.lai_max.value = 55``) before
        ``to_df_state()``, ``update_config()`` or a run hands them on.
        """
        low, high = LAIParams.LAI_PHYSICAL_MIN, LAIParams.LAI_PHYSICAL_MAX
        errors: list[str] = []
        for surf_name in ("evetr", "dectr", "grass"):
            lai = getattr(getattr(land_cover, surf_name, None), "lai", None)
            if lai is None:
                continue
            for field_name in ("lai_min", "lai_max"):
                raw = _unwrap_value(getattr(lai, field_name, None))
                # A live assignment is not coerced by ``LAIParams``, so check
                # whatever the export will read as a number (NumPy scalars,
                # ``Decimal``, numeric strings) by its float value. Booleans and
                # values with no float reading are left to the type checks.
                if isinstance(raw, (bool, np.bool_)):
                    continue
                try:
                    value = float(raw)
                except (TypeError, ValueError):
                    continue
                if not self._is_finite_in_range(value, low, high):
                    errors.append(
                        f"{site_name}: land_cover.{surf_name}.lai.{field_name} "
                        f"({raw!r}) must be finite and in [{low:g}, {high:g}] m2 m-2"
                    )
        return errors

    @staticmethod
    def _extract_land_cover_fractions(land_cover: Any) -> dict[str, Any]:
        """Extract unwrapped surface fractions for the seven canonical surfaces."""
        fractions: dict[str, Any] = {}
        for surface_type, _ in _LAND_COVER_SURFACE_TYPES:
            surface = getattr(land_cover, surface_type, None)
            if surface is not None and hasattr(surface, "sfr"):
                sfr_raw = _unwrap_value(surface.sfr)
                fractions[surface_type] = 0.0 if sfr_raw is None else sfr_raw
            else:
                fractions[surface_type] = 0.0
        return fractions

    def validate_land_cover_fractions(self) -> None:
        """Enforce the three-band land-cover fraction sum policy before engine handoff.

        Raises ``ValueError`` when ``|sum(sfr) - 1.0| > 1e-4`` (or all zero /
        invalid), and emits a site-specific ``UserWarning`` without mutating
        the configuration when ``1e-6 < |sum(sfr) - 1.0| <= 1e-4``.
        """
        errors: list[str] = []
        for idx, site in enumerate(getattr(self, "sites", None) or []):
            props = getattr(site, "properties", None)
            land_cover = getattr(props, "land_cover", None) if props is not None else None
            if land_cover is None:
                continue
            fractions = self._extract_land_cover_fractions(land_cover)
            sum_check = check_land_cover_fraction_sum(fractions)
            if sum_check.band == "error" and sum_check.violation is not None:
                site_label = self._format_site_label(site, idx)
                errors.append(f"{site_label}: {sum_check.violation.message}")
            elif sum_check.band == "auto_fix" and sum_check.violation is not None:
                site_label = self._format_site_label(site, idx)
                warnings.warn(
                    f"{site_label}: {sum_check.violation.message}",
                    UserWarning,
                    stacklevel=2,
                )
        if errors:
            raise ValueError("\n".join(errors))

    def validate_for_engine(
        self,
        *,
        require_land_cover: bool = True,
        require_drainage: Optional[bool] = None,
    ) -> None:
        """Enforce live runtime and cross-field contracts before engine or state handoff.

        Canonical pre-execution boundary invoked by ``SUEWSSimulation.update_config``,
        ``SUEWSSimulation.run``, ``config_to_engine_yaml``, ``_grid_config_jsons``,
        and ``SUEWSConfig.to_df_state``. Runs ``validate_non_null_ref_values``,
        ``validate_soil_depths``, ``validate_active_veg_lai_max``,
        ``validate_water_distributions``, ``validate_hourly_profile_hours``,
        ``validate_doy_parameters``, and ``_validate_engine_contracts``
        (structural, scalar-bound, conditional/physics, active-site including
        non-water soil parameters, active drainage coefficients, and cross-field
        rules) so programmatic construction, ``model_construct()``, or
        post-construction in-place mutations cannot bypass loader validation
        before lossy state conversion or Rust execution (gh#2086, gh#2099,
        gh#2128).

        Parameters
        ----------
        require_land_cover : bool, default True
            When True (engine export and execution boundaries), validate active
            surface requirements even if ``land_cover`` was omitted and filled by
            Pydantic's default factory. When False (``to_df_state()``), validate
            active surface requirements on every site that declared ``land_cover``
            while preserving sparse non-land-cover fixtures used for incremental
            patching and unit-test round-trips.
        require_drainage : bool, optional
            When True, require a non-placeholder ``storage_drain_params`` block on
            every active non-water surface. Defaults to ``require_land_cover``.
            ``SUEWSSimulation.update_config(SUEWSConfig)`` passes ``False`` so
            configs that omit drainage blocks can still be updated before execution
            while preserving declared-drainage checks and ``require_land_cover``.

        Raises
        ------
        ValueError
            If the configuration contains unvalidated dict sub-models, live null
            ``RefValue`` wrappers, zero ``soil_depth`` on active surfaces with
            positive ``soil_store_capacity``, non-positive or non-finite
            ``lai_max`` on active vegetated surfaces, invalid per-surface
            ``WaterDistribution`` invariants, incomplete or invalid 24-hour
            profile keys, non-integer or out-of-range (``1..366``) day-of-year
            fields, a non-positive ``lambda_c`` under building DyOHM
            (``storage_heat`` 6 or 8; engine boundaries only, i.e. when
            ``require_land_cover`` is True), missing required active runtime
            parameters, or violated cross-field bounds.
        """
        if not isinstance(getattr(self, "model", None), Model):
            raise ValueError(
                "SUEWS configuration requires a validated Model instance before "
                "execution (use SUEWSConfig.from_dict() or SUEWSConfig.from_yaml())."
            )
        sites = getattr(self, "sites", None)
        if not sites or not all(isinstance(site, Site) for site in sites):
            raise ValueError(
                "SUEWS configuration must define at least one validated Site "
                "before execution (use SUEWSConfig.from_dict() or "
                "SUEWSConfig.from_yaml())."
            )

        self.validate_non_null_ref_values()
        self.validate_land_cover_fractions()
        self.validate_soil_depths()
        self.validate_active_veg_lai_max()
        self.validate_water_distributions()
        self.validate_hourly_profile_hours()
        self.validate_ten_minute_profile_keys()
        self._validate_senescence_states()
        self.validate_doy_parameters()
        if require_land_cover:
            # Engine export and execution only: serialisation round-trips
            # (``validate_for_serialisation`` / ``to_df_state``) keep the
            # schema's ``lambda_c >= 0`` contract.
            self._validate_building_dyohm_lambda_c()
        self._validate_engine_contracts(
            require_land_cover=require_land_cover,
            require_drainage=require_drainage,
        )
        # Last, so the checks above keep their specific messages: re-run the
        # loader's validation on a snapshot to catch any other post-load
        # change the loader would refuse (``exit_gate``).
        self.revalidate()

    def revalidate(self) -> None:
        """Re-run the loader's validation on a snapshot of this configuration.

        A loaded configuration can be changed in place into a state the
        loader would refuse (most sub-models do not validate on assignment).
        Every export (``validate_for_engine``, ``to_df_state``, ``to_yaml``)
        therefore calls this method, which validates a snapshot that keeps the
        record of which fields were given, exactly as ``from_dict`` would. It
        does not change ``self``. Objects admitted through a named bypass
        (``use_conditional_validation=False``, legacy ``from_df_state``) are
        not re-validated, and an unchanged configuration that passed before is
        not validated again.

        Raises
        ------
        ValueError
            With the message ``from_dict`` gives for the same input, if the
            loader would refuse the configuration as it now stands.
        """
        if not exit_gate.should_revalidate(self):
            return
        _check_live_label(self)
        exit_gate.revalidate(self, type(self)._validate_snapshot)

    @classmethod
    def _validate_snapshot(cls, data: dict) -> "SUEWSConfig":
        """Validate a ``revalidate`` snapshot exactly as ``from_dict`` would.

        The bookkeeping keys recorded at load (``_yaml_raw`` and the like) are
        dropped and rebuilt from the snapshot by the loader's own
        ``_prepare_raw_input``: the raw-input record says which blocks were
        given, and after a post-load change the record made at load no longer
        does. Errors are reported as ``from_dict`` reports them.
        """
        data = {key: value for key, value in data.items() if not key.startswith("_")}

        _check_snapshot_label(data.get("schema_version"))
        prepared, had_signature = cls._prepare_raw_input(
            data, _entry_prepared=data.get("schema_version") == CURRENT_SCHEMA_VERSION
        )
        try:
            return cls._validate_raw_mapping(prepared)
        except ValidationError as error:
            raise cls._transform_validation_error(
                error, prepared, had_signature=had_signature
            ) from None
        except (TypeError, AttributeError) as error:
            raise cls._build_drift_error(
                error, prepared, had_signature=had_signature
            ) from error

    def _validate_building_dyohm_lambda_c(self) -> None:
        """Require ``lambda_c > 0`` when building DyOHM (``storage_heat`` 6 or 8) runs.

        The schema only bounds ``lambda_c >= 0`` (its default is 0 and it is
        unused by the other storage-heat methods), but building DyOHM divides
        by the building surface-to-plan-area ratio and the Rust engine rejects
        ``lambda_c <= 0`` (``sim.rs``). Checking here makes cold-start
        readiness, ``validate_config`` and ``run()`` agree before the engine is
        reached.

        Raises
        ------
        ValueError
            If a building-DyOHM method is selected and any site's ``lambda_c``
            is a finite number that is not strictly positive. Missing and
            non-finite values are reported by the existing scheme-gated checks.
        """
        physics = getattr(getattr(self, "model", None), "physics", None)
        if resolve_storage_heat_code(physics) not in DYOHM_BUILDING_METHODS:
            return
        errors: list[str] = []
        for idx, site in enumerate(getattr(self, "sites", None) or []):
            props = getattr(site, "properties", None)
            lam = _unwrap_value(getattr(props, "lambda_c", None))
            if is_finite_real_number(lam) and float(lam) <= 0.0:
                errors.append(
                    f"{self._format_site_label(site, idx)}: properties.lambda_c "
                    f"({lam!r}) must be greater than 0 when DyOHM storage heat "
                    f"(storage_heat {resolve_storage_heat_code(physics)}) computes "
                    "building coefficients"
                )
        if errors:
            raise ValueError("; ".join(errors))

    def validate_for_serialisation(self) -> None:
        """Check live values while retaining support for partial configurations.

        Configuration updates and DataFrame round-trips do not execute physics.
        They retain omitted drainage blocks, but still reject invalid declared
        coefficients, non-optional null values, positive-capacity zero depths,
        non-positive active vegetation ``lai_max``, invalid water routing,
        non-finite vegetation senescence (``sdd_id``), and malformed hourly
        profiles.
        """
        self.validate_for_engine(require_land_cover=False, require_drainage=False)

    def _validate_engine_contracts(
        self,
        *,
        require_land_cover: bool = True,
        require_drainage: Optional[bool] = None,
    ) -> None:
        """Validate scalar bounds, active-site requirements, and cross-field rules."""
        # Normalise/revalidate STEBBS and scheme-gated physics/site/profile fields
        # before conditional parameter checks so live numeric-string mutations
        # (e.g. ratio_window_to_wall="0") are coerced before conditional gating.
        self.validate_stebbs_parameters()
        self.validate_scheme_gated_parameters()
        bound_errors = self._check_execution_scalar_bounds()
        if bound_errors:
            raise ValueError("; ".join(bound_errors))

        if not hasattr(self, "_validation_summary") or not isinstance(
            self._validation_summary, dict
        ):
            self._validation_summary = {
                "total_warnings": 0,
                "sites_with_issues": [],
                "issue_types": set(),
                "yaml_path": getattr(self, "_yaml_path", None),
                "detailed_messages": [],
                "info_messages": [],
            }

        all_critical_issues: list[str] = []
        all_critical_issues.extend(self._validate_conditional_parameters())
        # Also catch storage_heat in {6, 7, 8} when model_construct() left
        # model_fields_set empty so _needs_storage_validation() skipped it.
        shm_raw = _unwrap_value(getattr(self.model.physics, "storage_heat", None))
        try:
            shm_int = int(shm_raw)
        except (TypeError, ValueError):
            shm_int = None
        if shm_int in {6, 7, 8} and not self._needs_storage_validation():
            for idx, site in enumerate(self.sites):
                all_critical_issues.extend(self._validate_storage(site, idx))
        all_critical_issues.extend(self._check_critical_null_physics_params())
        all_critical_issues.extend(
            self._check_critical_null_site_params(
                include_programmatic=True,
                require_land_cover=require_land_cover,
            )
        )
        for_drainage = (
            require_land_cover if require_drainage is None else require_drainage
        )
        all_critical_issues.extend(
            issue["error_text"]
            for issue in self._iter_drainage_coefficient_issues(
                for_execution=for_drainage
            )
        )
        if all_critical_issues:
            error_message = "\n".join(all_critical_issues)
            raise ValueError(f"Critical validation failed:\n{error_message}")

        self._validate_soil_observation()
        self.validate_model_output_config()
        if (
            self.model.control.output.timestamp_reference
            == OutputTimestampReference.DAYLIGHT
        ):
            self.validate_model_output_timestamp_reference()
        self.validate_site_required_fields()
        self.validate_snow_parameters()
        self.validate_albedo_ranges()
        self.validate_deciduous_porosity_ranges()
        self.validate_building_layers()
        self.validate_surface_states()
        self.validate_dls_parameters()

    def _active_biogenic_co2_family(self) -> int | None:
        """Return the tens digit of an active biogenic CO2 emissions method, else None."""
        physics = getattr(getattr(self, "model", None), "physics", None)
        method = getattr(physics, "emissions", None)
        method = getattr(method, "value", method)
        method = getattr(method, "value", method)
        if not isinstance(method, int) or (
            method // 10 not in CO2_POINT_SOURCE_METHOD_FAMILIES
            or method % 10 not in CO2_POINT_SOURCE_METHOD_DIGITS
        ):
            return None
        return method // 10

    @staticmethod
    def _active_surface_sfr(land_cover: Any, surf_name: str) -> float | None:
        """Return ``sfr`` of *surf_name* when it is a positive number, else None."""
        surface = getattr(land_cover, surf_name, None)
        if surface is None:
            return None
        sfr_val = _unwrap_value(getattr(surface, "sfr", None))
        if not is_finite_real_number(sfr_val) or float(sfr_val) <= 0.0:
            return None
        return float(sfr_val)

    def _iter_vegetated_scheme_issues(
        self,
        site_index: int,
        site_name: str,
        surface_name: str,
        surface: Any,
        *,
        biogenic_family: int | None,
        emissions_method: Any,
        require_lai_power: bool,
        veg_sfr_total: float,
    ) -> list[dict[str, str]]:
        """Return issues for scheme-read parameters missing on an active vegetated surface.

        The caller has established that *surface* has ``sfr > 0``. Biogenic
        CO2 parameters are required for the families that read them
        (``BIOGENIC_CO2_REQUIRED_FAMILIES``; respiration only above the
        kernel's surface and total-vegetation thresholds) and the four LAI
        power coefficients under modelled LAI. Each missing value was dropped
        from the engine YAML, so the configuration loaded and was refused only
        by the engine bridge at run time (gh#2309). A missing ``lai`` block is
        reported by the caller, so its power coefficients are not reported
        again here.
        """
        sfr_value = _unwrap_value(getattr(surface, "sfr", None))
        prefix = f"sites[{site_index}] ({site_name}): land_cover.{surface_name}"
        path = f"sites[{site_index}]/properties/land_cover/{surface_name}"
        issues: list[dict[str, str]] = []

        checks: list[tuple[Any, str, str, tuple[str, str], str]] = []
        respiration_read = (
            is_finite_real_number(sfr_value)
            and float(sfr_value) > BIOGENIC_RESPIRATION_SFR_MIN
            and veg_sfr_total > BIOGENIC_RESPIRATION_VEG_SUM_MIN
        )
        if biogenic_family is not None:
            for field_name, message_fix in BIOGENIC_CO2_REQUIRED.items():
                if field_name in BIOGENIC_RESPIRATION_FIELDS and not respiration_read:
                    continue
                if biogenic_family in BIOGENIC_CO2_REQUIRED_FAMILIES[field_name]:
                    checks.append(
                        (
                            surface,
                            field_name,
                            "",
                            message_fix,
                            f"emissions method {emissions_method}",
                        )
                    )
        lai = getattr(surface, "lai", None)
        if require_lai_power and lai is not None:
            lai_power = getattr(lai, "lai_power", None)
            for field_name, message_fix in LAI_POWER_REQUIRED.items():
                checks.append(
                    (lai_power, field_name, ".lai.lai_power", message_fix, "modelled LAI")
                )

        for owner, field_name, sub_path, (message, fix), user in checks:
            raw = getattr(owner, field_name, None)
            if getattr(raw, "value", raw) is not None:
                continue
            issues.append(
                {
                    "error_text": (
                        f"{prefix}{sub_path}.{field_name} is None but {user} uses it "
                        f"({surface_name}.sfr={sfr_value} > 0)"
                    ),
                    "path": path + sub_path.replace(".", "/"),
                    "param": field_name,
                    "message": message,
                    "fix": fix,
                }
            )
        return issues

    @classmethod
    def _vegetated_sfr_total(cls, land_cover: Any) -> float:
        """Return the summed ``sfr`` of the vegetated surfaces (non-finite counts as 0)."""
        return sum(
            cls._active_surface_sfr(land_cover, surf_name) or 0.0
            for surf_name in BIOGENIC_CO2_SURFACES
        )

    def _iter_active_snow_irrigation_issues(self) -> list[dict[str, str]]:
        """Return issues for snow and irrigation parameters an active scheme reads.

        Each check mirrors the engine bridge (``yaml_config.rs``), which
        refuses the same value at run time; omitted or null, the value was
        dropped from the engine YAML, so the configuration passed validation
        and failed only when run (gh#1982, gh#2309):

        - with snow enabled, ``temperature_rain_snow_threshold``,
          ``snow_density_min`` and ``snow_density_max`` (no default), and
          ``snowpack_limit`` on each non-water surface with ``sfr > 0``;
        - with ``snow_use == 1`` and a storage-heat method whose QS calls OHM
          (1, 3, 6, 7, 8), the snow ``winter_wet`` coefficients ``a1``-``a3``;
        - ``h_maintain`` (no default) under modelled irrigation
          (``water_use`` modelled with at least one ``daywat == 1``);
        - ``internalwateruse_h`` (no default) under modelled irrigation or
          observed water use;
        - an explicit null on ``irrigation_fraction`` on every land cover
          whenever ``water_use`` is modelled.

        An unresolved snow or storage-heat selector counts as reading the
        field. Like the null checks, this runs on every configuration at load
        and at the engine handoff.
        """
        if not getattr(self, "sites", None):
            return []
        from ..validation.rules.hard_invariants import (
            is_modelled_irrigation_active,
            resolve_water_use_code,
        )

        physics = getattr(getattr(self, "model", None), "physics", None)
        snow_code = resolve_snow_use_code(getattr(physics, "snow_use", None))
        sh_code = resolve_storage_heat_code(physics)
        water_use = getattr(physics, "water_use", None)
        water_use_code = resolve_water_use_code(water_use)
        snow_active = snow_code is None or snow_code != 0
        snow_ohm_read = snow_code in (None, 1) and (
            sh_code is None or sh_code in SNOW_OHM_STORAGE_HEAT_METHODS
        )

        issues: list[dict[str, str]] = []

        def _add(i: int, site_name: str, field: str, path: str, user: str) -> None:
            issues.append(
                {
                    "error_text": (
                        f"sites[{i}] ({site_name}): {field} (None) must be a finite "
                        f"number when {user}"
                    ),
                    "path": f"sites[{i}]/properties/{path}",
                    "param": field.rsplit(".", 1)[-1],
                    "message": f"{field} is missing or null but {user}",
                    "fix": f"Supply a finite value for {field}",
                }
            )

        def _missing(owner: Any, field_name: str) -> bool:
            return _unwrap_value(getattr(owner, field_name, None)) is None

        for i, site in enumerate(self.sites):
            site_name = getattr(site, "name", f"site[{i}]")
            props = getattr(site, "properties", None)
            if props is None:
                continue
            land_cover = getattr(props, "land_cover", None)
            snow = getattr(props, "snow", None)
            if snow_active and snow is not None:
                user = "snow_use is enabled"
                for field_name in SNOW_ACTIVE_REQUIRED_FIELDS:
                    if _missing(snow, field_name):
                        _add(i, site_name, f"snow.{field_name}", "snow", user)
                if snow_ohm_read:
                    season = getattr(
                        getattr(snow, "ohm_coef", None), SNOW_OHM_SEASON, None
                    )
                    for coef in SNOW_OHM_COEFFICIENTS:
                        if _missing(season, coef):
                            _add(
                                i,
                                site_name,
                                f"snow.ohm_coef.{SNOW_OHM_SEASON}.{coef}",
                                f"snow/ohm_coef/{SNOW_OHM_SEASON}",
                                f"snow_use is 1 and storage heat method {sh_code} calls OHM",
                            )
            if snow_active and land_cover is not None:
                for surf_name in NON_WATER_SURFACES:
                    if self._active_surface_sfr(land_cover, surf_name) is None:
                        continue
                    if _missing(getattr(land_cover, surf_name), "snowpack_limit"):
                        _add(
                            i,
                            site_name,
                            f"land_cover.{surf_name}.snowpack_limit",
                            f"land_cover/{surf_name}",
                            f"snow_use is enabled and {surf_name}.sfr > 0 "
                            "(omit the field to use its default)",
                        )
            irrigation = getattr(props, "irrigation", None)
            irrigation_active = (
                irrigation is not None
                and is_modelled_irrigation_active(water_use, irrigation)
            )
            required: list[tuple[str, str]] = []
            if irrigation_active:
                required.extend(
                    (name, "modelled irrigation is active")
                    for name in IRRIGATION_MODELLED_REQUIRED_FIELDS
                )
            if irrigation_active or water_use_code == WATER_USE_OBSERVED:
                required.extend(
                    (name, "water use is modelled with irrigation or observed")
                    for name in IRRIGATION_WATER_USE_REQUIRED_FIELDS
                )
            for field_name, user in required:
                if _missing(irrigation, field_name):
                    _add(i, site_name, f"irrigation.{field_name}", "irrigation", user)
            if water_use_code != WATER_USE_MODELLED:
                continue
            for surf_name in LAND_COVER_SURFACES:
                surface = getattr(land_cover, surf_name, None)
                if surface is not None and _missing(surface, "irrigation_fraction"):
                    _add(
                        i,
                        site_name,
                        f"land_cover.{surf_name}.irrigation_fraction",
                        f"land_cover/{surf_name}",
                        "water use is modelled (omit the field to use its default)",
                    )
        return issues

    def _iter_active_thermal_issues(self) -> list[dict[str, str]]:
        """Return issues for thermal layers and initial temperatures a scheme reads.

        Each check covers a value the engine bridge reads (``yaml_config.rs``
        ``apply_ehc_overrides`` and ``apply_state_overrides``); before it, the
        value was dropped from the engine YAML or a short array was emitted, so
        the configuration passed validation and only the run or the
        ``df_state`` export refused it, or the run started from another value
        (gh#2309). The five-entry rule is stricter than the bridge, which reads
        only the leading entries the method uses: a shorter list is accepted
        there, but its entries no longer sit at the layers they were written
        for. The checks:

        - a land-cover ``thermal_layers`` array the storage-heat method reads
          (``_surface_thermal_layer_contract``) must hold
          ``THERMAL_LAYER_COUNT`` entries, an omitted entry shifting the deeper
          layers up. Under EHC every entry must be a finite number; under the
          DyOHM family, and for the ``k`` and ``rho_cp`` other methods read
          when given, the first. Under EHC a missing array is refused as
          well (the building DyOHM check already requires the building
          arrays);
        - when EHC resolves the facets (EHC with SPARTACUS), each roof and
          wall ``thermal_layers`` array must hold that many finite numbers;
        - an explicit null on ``initial_states.<surface>.tsfc`` under every
          method, on ``initial_states.<surface>.tin`` under EHC, on the roof
          and wall ``tsfc`` under SPARTACUS and on their ``tin`` when EHC
          resolves the facets. These carry defaults, so omitting them is fine.

        An unresolved storage-heat or net-radiation selector counts as reading
        the field. Like the null checks, this runs on every configuration at
        load and at the engine handoff.
        """
        if not getattr(self, "sites", None):
            return []

        physics = getattr(getattr(self, "model", None), "physics", None)
        sh_code = resolve_storage_heat_code(physics)
        spartacus_on = is_spartacus_active_for_net_radiation(
            resolve_net_radiation_code(physics)
        )
        ehc_on = sh_code is None or sh_code == EHC_STORAGE_HEAT_METHOD
        facets_read = ehc_on and spartacus_on
        n_layers = THERMAL_LAYER_COUNT

        issues: list[dict[str, str]] = []

        def _add(
            i: int, site_name: str, label: str, path: str, detail: str, fix: str
        ) -> None:
            issues.append({
                "error_text": f"sites[{i}] ({site_name}): {label} {detail}",
                "path": f"sites[{i}]/{path}",
                "param": label.rsplit(".", 1)[-1],
                "message": f"{label} {detail}",
                "fix": fix,
            })

        def _check_layers(
            i: int,
            site_name: str,
            owner: Any,
            prefix: str,
            path: str,
            fields: tuple[str, ...],
            *,
            required: bool,
            all_finite: bool,
            user: str,
        ) -> None:
            for field_name in fields:
                vals = _unwrap_value(getattr(owner, field_name, None))
                label = f"{prefix}.{field_name}"
                layer_fix = (
                    f"Give {label} one finite number per material layer "
                    f"({n_layers} in all)"
                )
                if vals is None:
                    if required:
                        _add(
                            i,
                            site_name,
                            label,
                            path,
                            f"is missing; it must be a list of {n_layers} numbers "
                            f"when {user}",
                            layer_fix,
                        )
                    continue
                if not isinstance(vals, (list, tuple)) or len(vals) != n_layers:
                    got = len(vals) if isinstance(vals, (list, tuple)) else vals
                    _add(
                        i,
                        site_name,
                        label,
                        path,
                        f"must be a list of {n_layers} numbers, one per material "
                        f"layer, when {user} (got {got!r})",
                        layer_fix,
                    )
                    continue
                read = vals if all_finite else vals[:1]
                for idx, val in enumerate(read):
                    if not is_finite_real_number(val):
                        _add(
                            i,
                            site_name,
                            f"{label}[{idx}]",
                            path,
                            f"({val!r}) must be a finite number when {user}",
                            layer_fix,
                        )

        def _check_null(
            i: int, site_name: str, owner: Any, label: str, path: str, user: str
        ) -> None:
            field_name = label.rsplit(".", 1)[-1]
            if (
                owner is None
                or _unwrap_value(getattr(owner, field_name, None)) is not None
            ):
                return
            _add(
                i,
                site_name,
                label,
                path,
                f"needs a number when {user}; null is not accepted (omit the "
                "field to use its default)",
                f"Supply a finite value or omit {field_name} to use its default",
            )

        for i, site in enumerate(self.sites):
            site_name = getattr(site, "name", f"site[{i}]")
            props = getattr(site, "properties", None)
            land_cover = getattr(props, "land_cover", None)
            if land_cover is not None:
                for surf_name in LAND_COVER_SURFACES:
                    surface = getattr(land_cover, surf_name, None)
                    if surface is None:
                        continue
                    require_all, check_k_cp = self._surface_thermal_layer_contract(
                        sh_code, surf_name
                    )
                    if not (require_all or check_k_cp):
                        continue
                    user = f"storage heat method {sh_code} reads them"
                    _check_layers(
                        i,
                        site_name,
                        getattr(surface, "thermal_layers", None),
                        f"land_cover.{surf_name}.thermal_layers",
                        f"properties/land_cover/{surf_name}/thermal_layers",
                        THERMAL_LAYER_FIELDS
                        if require_all
                        else THERMAL_LAYER_DIAGNOSTIC_FIELDS,
                        required=require_all and ehc_on,
                        all_finite=ehc_on,
                        user=user,
                    )
            vertical_layers = getattr(props, "vertical_layers", None)
            if facets_read and vertical_layers is not None:
                for facet_attr in ("roofs", "walls"):
                    facets = getattr(vertical_layers, facet_attr, None)
                    if not isinstance(facets, list):
                        continue
                    for f_idx, facet in enumerate(facets):
                        layers = getattr(facet, "thermal_layers", None)
                        if layers is None:
                            continue
                        _check_layers(
                            i,
                            site_name,
                            layers,
                            f"vertical_layers.{facet_attr}[{f_idx}].thermal_layers",
                            f"properties/vertical_layers/{facet_attr}/{f_idx}/thermal_layers",
                            THERMAL_LAYER_FIELDS,
                            required=True,
                            all_finite=True,
                            user="EHC resolves the roof and wall facets",
                        )
            init_states = getattr(site, "initial_states", None)
            if init_states is None:
                continue
            for surf_name in LAND_COVER_SURFACES:
                surf_state = getattr(init_states, surf_name, None)
                _check_null(
                    i,
                    site_name,
                    surf_state,
                    f"initial_states.{surf_name}.tsfc",
                    f"initial_states/{surf_name}",
                    "the surface energy balance starts from it",
                )
                if ehc_on:
                    _check_null(
                        i,
                        site_name,
                        surf_state,
                        f"initial_states.{surf_name}.tin",
                        f"initial_states/{surf_name}",
                        "EHC reads it",
                    )
            for facet_attr in ("roofs", "walls"):
                facet_states = getattr(init_states, facet_attr, None)
                if not isinstance(facet_states, list):
                    continue
                for f_idx, f_state in enumerate(facet_states):
                    path = f"initial_states/{facet_attr}/{f_idx}"
                    if spartacus_on:
                        _check_null(
                            i,
                            site_name,
                            f_state,
                            f"initial_states.{facet_attr}[{f_idx}].tsfc",
                            path,
                            "SPARTACUS reads it",
                        )
                    if facets_read:
                        _check_null(
                            i,
                            site_name,
                            f_state,
                            f"initial_states.{facet_attr}[{f_idx}].tin",
                            path,
                            "EHC resolves the roof and wall facets",
                        )
        return issues

    def _iter_active_facet_soil_issues(self) -> list[dict[str, str]]:
        """Return issues for roof and wall soil store capacity EHC reads.

        When EHC resolves the roof and wall facets (storage heat method 5 with
        SPARTACUS), the engine bridge reads ``soil_store_capacity`` from each of
        the first ``vertical_layers.nlayer`` roof and wall layers and refuses a
        missing, null or non-finite value (``yaml_config.rs``
        ``apply_ehc_overrides``, ``require_numeric``). The field has no
        default, so before this check such a configuration loaded and only the
        run refused it (gh#2575). Outside that combination the bridge does not
        read the field, and an omitted value stays accepted (gh#2363).

        An unresolved storage-heat or net-radiation selector counts as reading
        the field, as in ``_iter_active_thermal_issues``. Like the other null
        checks this runs at load and at the engine handoff.
        """
        if not getattr(self, "sites", None):
            return []

        physics = getattr(getattr(self, "model", None), "physics", None)
        sh_code = resolve_storage_heat_code(physics)
        ehc_on = sh_code is None or sh_code == EHC_STORAGE_HEAT_METHOD
        spartacus_on = is_spartacus_active_for_net_radiation(
            resolve_net_radiation_code(physics)
        )
        if not (ehc_on and spartacus_on):
            return []

        issues: list[dict[str, str]] = []
        for i, site in enumerate(self.sites):
            site_name = getattr(site, "name", f"site[{i}]")
            props = getattr(site, "properties", None)
            vertical_layers = getattr(props, "vertical_layers", None)
            if vertical_layers is None:
                continue
            nlayer = _unwrap_value(getattr(vertical_layers, "nlayer", None))
            for facet_attr in ("roofs", "walls"):
                facets = getattr(vertical_layers, facet_attr, None)
                if not isinstance(facets, list):
                    continue
                if isinstance(nlayer, int) and not isinstance(nlayer, bool):
                    facets = facets[: max(nlayer, 0)]
                for f_idx, facet in enumerate(facets):
                    for field_name, (message, fix) in FACET_SOIL_REQUIRED.items():
                        value = _unwrap_value(getattr(facet, field_name, None))
                        if is_finite_real_number(value):
                            continue
                        label = f"vertical_layers.{facet_attr}[{f_idx}].{field_name}"
                        state = (
                            "is missing"
                            if value is None
                            else f"({value!r}) is not a finite number"
                        )
                        issues.append({
                            "error_text": (
                                f"sites[{i}] ({site_name}): {label} {state}; it "
                                "must be a finite number when EHC resolves the "
                                "roof and wall facets (storage heat method 5 with "
                                "SPARTACUS)"
                            ),
                            "path": (
                                f"sites[{i}]/properties/vertical_layers/"
                                f"{facet_attr}/{f_idx}"
                            ),
                            "param": field_name,
                            "message": message,
                            "fix": fix,
                        })
        return issues

    def _iter_daywat_flag_issues(self) -> list[dict[str, str]]:
        """Return issues for ``irrigation.daywat`` flags other than 0 or 1 that are read.

        The kernel reads each weekday flag as an on/off switch under modelled
        water use (gh#517), so there every set flag must be 0 or 1. Under
        observed water use the flags are not read and any finite value is kept
        as a placeholder; a non-finite one is refused by the field itself. The
        method is taken from this configuration's ``model.physics.water_use``,
        whatever context each site was first built in, so a site built under
        observed water use and placed in a modelled configuration is checked
        too. An unresolved method counts as reading the flags. It runs on
        every construction (``validate_parameter_completeness``) and again at
        the engine handoff (``validate_non_null_ref_values``), so a flag
        changed after loading is refused before it reaches ``df_state``.
        """
        if not getattr(self, "sites", None):
            return []
        from ..validation.rules.hard_invariants import (
            _IRRIGATION_WEEKDAYS,
            daywat_flag_is_valid,
            daywat_flag_message,
            resolve_water_use_code,
        )

        physics = getattr(getattr(self, "model", None), "physics", None)
        water_use_code = resolve_water_use_code(getattr(physics, "water_use", None))
        if water_use_code not in {None, WATER_USE_MODELLED}:
            return []

        issues: list[dict[str, str]] = []
        for i, site in enumerate(self.sites):
            site_name = getattr(site, "name", f"site[{i}]")
            irrigation = getattr(getattr(site, "properties", None), "irrigation", None)
            daywat = getattr(irrigation, "daywat", None)
            if daywat is None:
                continue
            bad = [
                f"{day}={value!r}"
                for day in _IRRIGATION_WEEKDAYS
                if (value := getattr(daywat, day, None)) is not None
                and not daywat_flag_is_valid(value)
            ]
            if not bad:
                continue
            message = daywat_flag_message(bad)
            issues.append({
                "error_text": f"sites[{i}] ({site_name}): {message}",
                "path": f"sites[{i}]/properties/irrigation/daywat",
                "param": "daywat",
                "message": message,
                "fix": (
                    "Set each weekday flag to 0 or 1, and give the fraction of "
                    "properties irrigating in irrigation.daywatper"
                ),
            })
        return issues

    def _iter_active_day_profile_null_issues(self) -> list[dict[str, str]]:
        """Return issues for null day values in profiles an active scheme reads.

        ``DayProfile`` and ``WeeklyProfile`` values carry defaults, so omitting
        one is fine, but an explicit ``null`` was kept as ``None`` and dropped
        from the engine YAML, leaving the engine bridge to refuse the run
        (gh#2309). Mirroring ``apply_anthro_emis_overrides`` and
        ``apply_irrigation_overrides`` in ``yaml_config.rs``, a null is
        reported where the scheme reads the value:

        - ``working_day``/``holiday`` of the anthropogenic heat and CO2
          ``DayProfile`` fields, under the methods listed in
          ``required_fields`` (``DAY_PROFILE_*``);
        - ``irrigation.daywat.<day>`` when water use is modelled, and
          ``irrigation.daywatper.<day>`` when that day's ``daywat`` is 1.

        Elsewhere a null stays accepted (gh#2363). An unresolved emissions
        selector counts as reading the values. Like the other null checks this
        runs at load and at the engine handoff.
        """
        if not getattr(self, "sites", None):
            return []
        from ..validation.rules.hard_invariants import (
            _IRRIGATION_WEEKDAYS,
            resolve_water_use_code,
        )

        physics = getattr(getattr(self, "model", None), "physics", None)
        method = resolve_emissions_code(physics)
        digit = None if method is None else method % 10
        water_modelled = (
            resolve_water_use_code(getattr(physics, "water_use", None))
            == WATER_USE_MODELLED
        )

        def _reads(min_method: int = 1, digits: tuple[int, ...] = ()) -> bool:
            if method is None:
                return True
            return method >= min_method and (not digits or digit in digits)

        read_fields: list[tuple[str, str, str]] = [
            *(
                ("heat", name, "every emissions method")
                for name in DAY_PROFILE_HEAT_ALWAYS
            ),
            # Method 7 takes QF from STEBBS and never enters
            # ``AnthropogenicEmissions`` (``apply_anthro_emis_overrides``).
            *(
                ("heat", name, f"emissions method {method}")
                for name in DAY_PROFILE_HEAT_EMISSIONS_ON
                if is_anthropogenic_emissions_active(method)
            ),
            *(
                ("heat", name, f"emissions method {method}")
                for name, digits in DAY_PROFILE_HEAT_DIGITS.items()
                if _reads(digits=digits)
            ),
            *(
                ("co2", name, f"emissions method {method}")
                for name, min_method in DAY_PROFILE_CO2_MIN_METHOD.items()
                if _reads(min_method=min_method)
            ),
            *(
                ("co2", name, f"emissions method {method}")
                for name, digits in DAY_PROFILE_CO2_DIGITS.items()
                if _reads(digits=digits)
            ),
        ]

        issues: list[dict[str, str]] = []

        def _add(i: int, site_name: str, label: str, path: str, user: str) -> None:
            issues.append({
                "error_text": (
                    f"sites[{i}] ({site_name}): {label} is null but {user} "
                    "reads it; give a number or omit it to use its default"
                ),
                "path": f"sites[{i}]/properties/{path}",
                "param": label.rsplit(".", 1)[-1],
                "message": f"{label} is null but {user} reads it",
                "fix": f"Supply a finite value for {label} or omit it",
            })

        for i, site in enumerate(self.sites):
            site_name = getattr(site, "name", f"site[{i}]")
            props = getattr(site, "properties", None)
            emissions = getattr(props, "anthropogenic_emissions", None)
            for section, name, user in read_fields:
                profile = getattr(getattr(emissions, section, None), name, None)
                if profile is None:
                    continue
                for day in DAY_PROFILE_DAYS:
                    if getattr(profile, day, None) is None:
                        _add(
                            i,
                            site_name,
                            f"anthropogenic_emissions.{section}.{name}.{day}",
                            f"anthropogenic_emissions/{section}/{name}",
                            user,
                        )
            irrigation = getattr(props, "irrigation", None)
            daywat = getattr(irrigation, "daywat", None)
            if not water_modelled or daywat is None:
                continue
            daywatper = getattr(irrigation, "daywatper", None)
            for day in _IRRIGATION_WEEKDAYS:
                flag = getattr(daywat, day, None)
                if flag is None:
                    _add(
                        i,
                        site_name,
                        f"irrigation.daywat.{day}",
                        "irrigation/daywat",
                        "modelled water use",
                    )
                elif (
                    flag == 1.0
                    and daywatper is not None
                    and getattr(daywatper, day, None) is None
                ):
                    _add(
                        i,
                        site_name,
                        f"irrigation.daywatper.{day}",
                        "irrigation/daywatper",
                        f"modelled water use with daywat.{day} = 1",
                    )
        return issues

    def _iter_active_defaulted_null_issues(self) -> list[dict[str, str]]:
        """Return issues for explicit nulls on defaulted parameters an active scheme reads.

        These parameters carry documented defaults, so omitting them is fine;
        they remain ``Optional`` only so inactive blocks may be nulled (Phase B,
        gh#2363). Where the owning scheme reads them on a surface with
        ``sfr > 0``, an explicit ``null`` or ``{value: null}`` would drop the key
        from engine YAML instead of keeping the default, leaving the engine
        bridge to refuse the run (gh#2087, gh#2309):

        - ``min_res_bioco2`` under every biogenic CO2 family, on active
          vegetated surfaces;
        - ``alpha_enh_bioco2`` / ``beta_enh_bioco2`` on the evergreen surface
          under the general model (31-36) whenever any vegetation is present,
          since that model reads them from the evergreen surface alone;
        - ``ohm_threshold_summer_winter`` on every surface, and
          ``ohm_threshold_wet_dry`` on vegetated and bare-soil surfaces with a
          positive soil store capacity, under the storage-heat methods that
          read the land-cover OHM coefficients (1, 3, 8);
        - ``ch_anohm``, ``k_anohm`` and ``rho_cp_anohm`` under AnOHM (3).

        Unlike the omission checks this runs on every configuration, since a
        default can only be replaced by null deliberately.
        """
        if not getattr(self, "sites", None):
            return []

        physics = getattr(getattr(self, "model", None), "physics", None)
        method = getattr(physics, "emissions", None)
        method = getattr(method, "value", method)
        method = getattr(method, "value", method)
        family = self._active_biogenic_co2_family()
        sh_code = resolve_storage_heat_code(physics)
        ohm_coef_read = sh_code is None or sh_code in OHM_COEF_STORAGE_HEAT_METHODS
        anohm_read = sh_code is None or sh_code in ANOHM_STORAGE_HEAT_METHODS

        def _is_null(raw: Any) -> bool:
            return raw is None or (isinstance(raw, RefValue) and raw.value is None)

        issues: list[dict[str, str]] = []
        for i, site in enumerate(self.sites):
            site_name = getattr(site, "name", f"site[{i}]")
            land_cover = getattr(getattr(site, "properties", None), "land_cover", None)
            if land_cover is None:
                continue
            for surf_name in BIOGENIC_CO2_SURFACES:
                if family is None or self._active_surface_sfr(land_cover, surf_name) is None:
                    continue
                surface = getattr(land_cover, surf_name)
                for field_name, families in BIOGENIC_CO2_NON_NULL_FAMILIES.items():
                    if family not in families:
                        continue
                    if not _is_null(getattr(surface, field_name, None)):
                        continue
                    issues.append(
                        {
                            "error_text": (
                                f"sites[{i}] ({site_name}), land_cover.{surf_name}: "
                                f"{field_name} needs a number when emissions method "
                                f"{method} is active; null is not accepted "
                                "(omit the field to use its default)"
                            ),
                            "path": f"sites[{i}]/properties/land_cover/{surf_name}",
                            "param": field_name,
                            "message": (
                                f"{field_name} is null on active {surf_name} "
                                f"surface under emissions method {method}"
                            ),
                            "fix": (
                                f"Supply a finite value or omit {field_name} "
                                "to use its default"
                            ),
                        }
                    )
            evergreen = getattr(land_cover, BIOGENIC_CO2_ENH_SURFACE, None)
            if (
                family in BIOGENIC_CO2_ENH_FAMILIES
                and evergreen is not None
                and self._vegetated_sfr_total(land_cover) > 0.0
            ):
                for field_name in BIOGENIC_CO2_ENH_FIELDS:
                    if not _is_null(getattr(evergreen, field_name, None)):
                        continue
                    issues.append(
                        {
                            "error_text": (
                                f"sites[{i}] ({site_name}): land_cover."
                                f"{BIOGENIC_CO2_ENH_SURFACE}.{field_name} needs a "
                                f"number when emissions method {method} is active "
                                "and vegetation is present; null is not accepted "
                                "(omit the field to use its default)"
                            ),
                            "path": (
                                f"sites[{i}]/properties/land_cover/"
                                f"{BIOGENIC_CO2_ENH_SURFACE}"
                            ),
                            "param": field_name,
                            "message": (
                                f"{field_name} is null under emissions method "
                                f"{method}, which reads it from the evergreen surface"
                            ),
                            "fix": (
                                f"Supply a finite value or omit {field_name} "
                                "to use its default"
                            ),
                        }
                    )
            for surf_name in LAND_COVER_SURFACES:
                if self._active_surface_sfr(land_cover, surf_name) is None:
                    continue
                surface = getattr(land_cover, surf_name)
                null_fields: list[tuple[str, str]] = []
                if ohm_coef_read:
                    null_fields.append(("ohm_threshold_summer_winter", "OHM"))
                    soil_cap = _unwrap_value(
                        getattr(surface, "soil_store_capacity", None)
                    )
                    if (
                        surf_name in OHM_WET_DRY_SURFACES
                        and is_finite_real_number(soil_cap)
                        and float(soil_cap) > 0.0
                    ):
                        null_fields.append(("ohm_threshold_wet_dry", "OHM"))
                if anohm_read:
                    null_fields.extend((name, "AnOHM") for name in ANOHM_FIELDS)
                for field_name, scheme in null_fields:
                    if not _is_null(getattr(surface, field_name, None)):
                        continue
                    issues.append(
                        {
                            "error_text": (
                                f"sites[{i}] ({site_name}): "
                                f"land_cover.{surf_name}.{field_name} needs a number "
                                f"when storage heat method {sh_code} ({scheme}) is "
                                "active; null is not accepted (omit the field to "
                                "use its default)"
                            ),
                            "path": f"sites[{i}]/properties/land_cover/{surf_name}",
                            "param": field_name,
                            "message": (
                                f"{field_name} is null on active {surf_name} "
                                f"surface under storage heat method {sh_code}"
                            ),
                            "fix": (
                                f"Supply a finite value or omit {field_name} "
                                "to use its default"
                            ),
                        }
                    )
        return issues

    def _iter_co2_point_source_issues(
        self, *, include_programmatic: bool = False
    ) -> list[dict[str, str]]:
        """Return an issue per site missing a CO2 point source that is used.

        The kernel adds ``emission_co2_point_source`` to the anthropogenic CO2
        flux for the biogenic emissions methods 11-16, 21-26, 31-36 and
        41-46. Methods 0-6 do not use it: the driver discards every CO2 flux
        they compute. A missing value used to reach the kernel as the Rust
        bridge's own 0; for those methods it must now be given, ``0``
        included (gh#2001). At construction time this applies to configurations
        loaded from user input (``from_yaml`` / ``from_dict``); at execution
        handoff (``include_programmatic=True``) it applies unconditionally.

        Returns
        -------
        List[Dict[str, str]]
            Issues in the shape of
            :meth:`_iter_critical_null_site_param_issues`.
        """
        if (
            not include_programmatic and getattr(self, "_yaml_raw", None) is None
        ) or not getattr(self, "sites", None):
            return []

        physics = getattr(getattr(self, "model", None), "physics", None)
        method = getattr(physics, "emissions", None)
        method = getattr(method, "value", method)
        method = getattr(method, "value", method)
        if not isinstance(method, int) or (
            method // 10 not in CO2_POINT_SOURCE_METHOD_FAMILIES
            or method % 10 not in CO2_POINT_SOURCE_METHOD_DIGITS
        ):
            return []

        issues: List[Dict[str, str]] = []
        for i, site in enumerate(self.sites):
            site_name = getattr(site, "name", f"site[{i}]")
            emissions = getattr(
                getattr(site, "properties", None), "anthropogenic_emissions", None
            )
            co2 = getattr(emissions, "co2", None)
            for field_name, (message, fix) in CO2_POINT_SOURCE_REQUIRED.items():
                raw = getattr(co2, field_name, None)
                if getattr(raw, "value", raw) is None:
                    issues.append(
                        {
                            "error_text": (
                                f"sites[{i}] ({site_name}), anthropogenic_emissions.co2: "
                                f"{field_name} is None but emissions method "
                                f"{method} uses it"
                            ),
                            "path": f"sites[{i}]/properties/anthropogenic_emissions/co2",
                            "param": field_name,
                            "message": message,
                            "fix": fix,
                        }
                    )
        return issues

    def _iter_active_ohm_co2_scalar_issues(
        self, *, include_omitted: bool, declared_only: bool = False
    ) -> list[dict[str, str]]:
        """Return issues for OHM coefficients and CO2 scalars an active scheme reads.

        Each mirrors a value the kernel reads and the engine bridge
        (``yaml_config.rs``) refuses when missing; omitted or null, the value
        was dropped from the engine YAML, so the configuration passed
        validation and failed only when run (gh#2309):

        - the land-cover OHM coefficients ``a1``-``a3`` in every season on all
          seven surfaces, whatever their ``sfr``, under storage-heat methods 1,
          3 and 8 (``OHM_coef_cal`` loops over every surface);
        - the heat metabolism bounds under every emissions method except 0
          and 7 (STEBBS heat);
          the vehicle energy factor under every CO2 method (11-16, 21-26,
          31-36, 41-46) and the statistical heat methods (units digit 4-6);
          the other five anthropogenic CO2 scalars under every CO2 method.

        Under any other method the values stay optional (gh#2363). An
        unresolved storage-heat or emissions selector counts as reading them.

        Parameters
        ----------
        include_omitted : bool
            When False (configuration load), only an explicit ``null`` or
            ``{value: null}`` is reported, so older sparse configurations that
            omit these values still load. When True (the handoff in
            ``validate_for_engine``), an omitted value is reported as well:
            the engine refuses it, and ``to_df_state`` would write it as 0.
        declared_only : bool, default False
            With ``include_omitted``, report an omission only on sites whose
            input declared the owning block (``land_cover`` for the OHM
            coefficients, ``anthropogenic_emissions`` for the CO2 scalars),
            as ``validate_for_engine(require_land_cover=False)`` does for the
            other active-surface checks at the ``df_state`` export.

        Returns
        -------
        list[dict[str, str]]
            Issues in the shape of
            :meth:`_iter_critical_null_site_param_issues`.
        """
        if not getattr(self, "sites", None):
            return []
        return [
            *self._iter_active_ohm_coef_issues(include_omitted, declared_only),
            *self._iter_active_co2_scalar_issues(include_omitted, declared_only),
        ]

    def _omission_counts(
        self, site_index: int, block: str, include_omitted: bool, declared_only: bool
    ) -> bool:
        """Return whether an omission under *block* counts on this site."""
        if not include_omitted:
            return False
        if not declared_only:
            return True
        props = getattr(self.sites[site_index], "properties", None)
        return block in getattr(props, "model_fields_set", set())

    @staticmethod
    def _scalar_is_missing(owner: Any, field_name: str, include_omitted: bool) -> bool:
        """Return whether *field_name* on *owner* is null, or omitted when that counts.

        An explicit ``null`` is told from an omission by Pydantic's
        ``model_fields_set``; a missing *owner* counts as an omission.
        """
        if owner is None:
            return include_omitted
        if _unwrap_value(getattr(owner, field_name, None)) is not None:
            return False
        return include_omitted or field_name in getattr(
            owner, "model_fields_set", set()
        )

    @staticmethod
    def _missing_scalar_issue(
        i: int, site_name: str, label: str, path: str, param: str, user: str
    ) -> dict[str, str]:
        """Build the issue for a missing value that the selected method reads."""
        return {
            "error_text": (
                f"sites[{i}] ({site_name}): {label} needs a number when "
                f"{user}; omitted or null, the engine refuses the run"
            ),
            "path": path,
            "param": param,
            "message": f"{param} is missing but {user}",
            "fix": f"Supply a finite value for {param}",
        }

    def _iter_active_ohm_coef_issues(
        self, include_omitted: bool, declared_only: bool
    ) -> list[dict[str, str]]:
        """Return issues for land-cover OHM coefficients storage heat reads."""
        physics = getattr(getattr(self, "model", None), "physics", None)
        sh_code = resolve_storage_heat_code(physics)
        if sh_code is not None and sh_code not in OHM_COEF_STORAGE_HEAT_METHODS:
            return []
        user = f"storage heat method {sh_code} reads it"
        issues: list[dict[str, str]] = []
        for i, site in enumerate(self.sites):
            site_name = getattr(site, "name", f"site[{i}]")
            land_cover = getattr(
                getattr(site, "properties", None), "land_cover", None
            )
            omitted = self._omission_counts(
                i, "land_cover", include_omitted, declared_only
            )
            for surf_name in LAND_COVER_SURFACES:
                surface = getattr(land_cover, surf_name, None)
                if surface is None:
                    continue
                base = f"sites[{i}]/properties/land_cover/{surf_name}"
                ohm_coef = getattr(surface, "ohm_coef", None)
                if ohm_coef is None:
                    if self._scalar_is_missing(surface, "ohm_coef", omitted):
                        issues.append(
                            self._missing_scalar_issue(
                                i,
                                site_name,
                                f"land_cover.{surf_name}.ohm_coef",
                                base,
                                "ohm_coef",
                                user,
                            )
                        )
                    continue
                issues.extend(
                    self._missing_scalar_issue(
                        i,
                        site_name,
                        f"land_cover.{surf_name}.ohm_coef.{season}.{term}",
                        f"{base}/ohm_coef/{season}",
                        term,
                        user,
                    )
                    for season in OHM_COEF_SEASONS
                    for term in OHM_COEF_TERMS
                    if self._scalar_is_missing(
                        getattr(ohm_coef, season, None), term, omitted
                    )
                )
        return issues

    def _iter_active_co2_scalar_issues(
        self, include_omitted: bool, declared_only: bool
    ) -> list[dict[str, str]]:
        """Return issues for anthropogenic CO2 scalars the emissions method reads."""
        physics = getattr(getattr(self, "model", None), "physics", None)
        method = resolve_emissions_code(physics)
        co2_on = method is None or method >= CO2_ANTHROPOGENIC_MIN_METHOD
        co2_fields = [
            *(
                HEAT_METABOLISM_SCALARS
                if is_anthropogenic_emissions_active(method)
                else ()
            ),
            *(
                (CO2_VEHICLE_ENERGY_SCALAR,)
                if co2_on or method % 10 in QF_STATISTICAL_HEAT_DIGITS
                else ()
            ),
            *(CO2_ONLY_SCALARS if co2_on else ()),
        ]
        if not co2_fields:
            return []
        user = f"emissions method {method} reads it"
        issues: list[dict[str, str]] = []
        for i, site in enumerate(self.sites):
            site_name = getattr(site, "name", f"site[{i}]")
            emissions = getattr(
                getattr(site, "properties", None), "anthropogenic_emissions", None
            )
            co2 = getattr(emissions, "co2", None)
            omitted = self._omission_counts(
                i, "anthropogenic_emissions", include_omitted, declared_only
            )
            issues.extend(
                self._missing_scalar_issue(
                    i,
                    site_name,
                    f"anthropogenic_emissions.co2.{field_name}",
                    f"sites[{i}]/properties/anthropogenic_emissions/co2",
                    field_name,
                    user,
                )
                for field_name in co2_fields
                if self._scalar_is_missing(co2, field_name, omitted)
            )
        return issues

    def _check_critical_null_site_params(
        self,
        *,
        include_programmatic: bool = False,
        require_land_cover: bool = True,
    ) -> list[str]:
        """Check for critical null site-level parameters that silently yield NaN output."""
        return [
            issue["error_text"]
            for issue in self._iter_critical_null_site_param_issues(
                include_programmatic=include_programmatic,
                require_land_cover=require_land_cover,
            )
            if issue["error_text"]
        ]

    @staticmethod
    def _extract_numeric_scalar(raw: Any) -> float | None:
        """Unwrap RefValue or ``{'value': ...}`` to float (excluding bool), or None."""
        val = _unwrap_value(raw)
        if isinstance(val, Mapping) and "value" in val:
            val = _unwrap_value(val["value"])
        if val is None or isinstance(val, (bool, np.bool_)):
            return None
        try:
            return float(val)
        except (TypeError, ValueError):
            return None

    @staticmethod
    def _field_or_key(obj: Any, *names: str) -> Any:
        """Return the first present field/key among *names*, or None."""
        if isinstance(obj, Mapping):
            for name in names:
                if name in obj:
                    return obj[name]
            return None
        for name in names:
            if hasattr(obj, name):
                return getattr(obj, name)
        return None

    @classmethod
    def _extract_aliased_numeric(cls, obj: Any, *names: str) -> float | None:
        """Return the first present non-None numeric value across *names*."""
        for name in names:
            if isinstance(obj, Mapping):
                if name not in obj:
                    continue
                raw = obj[name]
            else:
                if not hasattr(obj, name):
                    continue
                raw = getattr(obj, name)
            val = cls._extract_numeric_scalar(raw)
            if val is not None:
                return val
        return None

    @classmethod
    def _format_site_label(cls, site: Any, site_index: int) -> str:
        """Format a human-readable site label including name and gridiv when present."""
        raw_name = _unwrap_value(cls._field_or_key(site, "name"))
        if isinstance(raw_name, Mapping) and "value" in raw_name:
            raw_name = _unwrap_value(raw_name["value"])
        raw_gridiv = _unwrap_value(cls._field_or_key(site, "gridiv"))
        if isinstance(raw_gridiv, Mapping) and "value" in raw_gridiv:
            raw_gridiv = _unwrap_value(raw_gridiv["value"])
        label_parts: list[str] = []
        if raw_name is not None and str(raw_name).strip():
            label_parts.append(str(raw_name).strip())
        if raw_gridiv is not None and not isinstance(raw_gridiv, (bool, np.bool_)):
            label_parts.append(f"gridiv={raw_gridiv}")
        return (
            f"sites[{site_index}] ({', '.join(label_parts)})"
            if label_parts
            else f"sites[{site_index}]"
        )

    def _iter_zero_soil_depth_issues(self) -> list[dict[str, str]]:
        """Return issues for zero ``soil_depth`` on active positive-capacity surfaces.

        Applies unconditionally (without gating on ``_yaml_raw``) across all six
        non-water surfaces (``paved``, ``bldgs``, ``evetr``, ``dectr``,
        ``grass``, ``bsoil``) whenever ``sfr > 0``, ``soil_store_capacity > 0``
        and ``soil_depth == 0.0``. Zero capacity, inactive surfaces, ``water``,
        positive depths, and negative/non-finite values are untouched here.

        Returns
        -------
        list of dict of str to str
            Structured issue records matching
            :meth:`_iter_critical_null_site_param_issues`.
        """
        if not getattr(self, "sites", None):
            return []

        issues: list[dict[str, str]] = []
        for i, site in enumerate(self.sites):
            props = self._field_or_key(site, "properties")
            land_cover = (
                self._field_or_key(props, "land_cover") if props is not None else None
            )
            if land_cover is None:
                continue

            site_label = self._format_site_label(site, i)

            for surface_name in NON_WATER_SURFACES:
                surface = self._field_or_key(land_cover, surface_name)
                if surface is None:
                    continue
                if isinstance(surface, Mapping):
                    sfr_raw = surface.get("sfr", 1.0 / 7.0)
                else:
                    sfr_raw = getattr(surface, "sfr", None)
                sfr_value = self._extract_numeric_scalar(sfr_raw)
                if sfr_value is None or not (
                    math.isfinite(sfr_value) and sfr_value > 0.0
                ):
                    continue

                cap_value = self._extract_aliased_numeric(
                    surface, *spellings_of("SurfaceProperties", "soil_store_capacity")
                )
                if cap_value is None or math.isnan(cap_value) or cap_value <= 0.0:
                    continue

                depth_value = self._extract_aliased_numeric(
                    surface, *spellings_of("SurfaceProperties", "soil_depth")
                )
                if depth_value is None or depth_value != 0:
                    continue

                issues.append(
                    {
                        "error_text": (
                            f"{site_label}, "
                            f"properties.land_cover.{surface_name}.soil_depth "
                            f"must not be 0 when {surface_name}.sfr={sfr_value:g} > 0 "
                            f"and soil_store_capacity={cap_value:g} > 0; supply a "
                            "positive soil_depth (in mm) or set "
                            "soil_store_capacity to 0"
                        ),
                        "path": f"sites[{i}]/properties/land_cover/{surface_name}",
                        "param": "soil_depth",
                        "message": (
                            f"Soil depth cannot be 0 on active {surface_name} surface "
                            f"with positive soil_store_capacity ({cap_value:g})"
                        ),
                        "fix": (
                            "Supply a positive soil_depth in millimetres beneath this "
                            "surface, or set soil_store_capacity to 0"
                        ),
                    }
                )
        return issues

    def _check_zero_soil_depth_params(self) -> list[str]:
        """Return error texts for zero ``soil_depth`` on active positive-capacity surfaces."""
        return [
            issue["error_text"]
            for issue in self._iter_zero_soil_depth_issues()
            if issue["error_text"]
        ]

    def validate_soil_depths(self) -> None:
        """Validate ``soil_depth`` across all sites and non-water surfaces.

        Re-checks every site so post-construction live mutations cannot carry
        explicit zero ``soil_depth`` on an active (``sfr > 0``) non-water
        surface with positive ``soil_store_capacity`` into ``to_df_state()``,
        ``SUEWSSimulation.update_config()``, ``SUEWSSimulation.run()``, or the
        Rust engine.

        Raises
        ------
        ValueError
            If any active non-water surface with positive
            ``soil_store_capacity`` has ``soil_depth == 0``.
        """
        issues = self._check_zero_soil_depth_params()
        if issues:
            raise ValueError("\n".join(issues))

    def _validate_senescence_states(self) -> None:
        """Check live vegetation SDD values before serialisation can lose them."""
        if not isinstance(self.sites, list):
            return
        for i, site in enumerate(self.sites):
            states = self._field_or_key(site, "initial_states")
            grid_id = self._field_or_key(site, "gridiv")
            for surface_name in ("evetr", "dectr", "grass"):
                surface = self._field_or_key(states, surface_name)
                if surface is None:
                    continue
                # Omission in an unchecked raw mapping keeps the source default;
                # an explicitly supplied null must still fail.
                value = (
                    surface.get("sdd_id", 0)
                    if isinstance(surface, Mapping)
                    else surface.sdd_id
                )
                validate_sdd_id(
                    value,
                    f"sites[{i}] (gridiv={grid_id}).initial_states."
                    f"{surface_name}.sdd_id",
                )

    @classmethod
    def _extract_aliased_unwrapped(cls, obj: Any, *names: str) -> Any:
        """Return the first present non-None unwrapped value across *names*, or None."""
        for name in names:
            if isinstance(obj, Mapping):
                if name not in obj:
                    continue
                raw = obj[name]
            else:
                if not hasattr(obj, name):
                    continue
                raw = getattr(obj, name)
            val = _unwrap_value(raw)
            if isinstance(val, Mapping) and "value" in val:
                val = _unwrap_value(val["value"])
            if val is not None:
                return val
        return None

    def _iter_active_veg_lai_max_issues(self) -> list[dict[str, str]]:
        """Return issues for invalid explicit ``lai_max`` on active vegetation.

        Applies unconditionally (without gating on ``_yaml_raw``) across the
        three vegetated surfaces (``evetr``, ``dectr``, ``grass``) whenever
        ``sfr > 0`` and an explicit ``lai_max`` (or legacy ``laimax``) is
        non-positive (``<= 0``), non-finite, an explicit boolean (``bool`` or
        ``np.bool_``), or another malformed non-null value. Omitted/``None``
        values (including ``{value: null}`` wrapped nulls) are left to
        :meth:`_iter_critical_null_site_param_issues`; inactive vegetated
        surfaces (``sfr == 0``) remain permitted to carry ``lai_max == 0``
        (gh#2149).

        Returns
        -------
        list of dict of str to str
            Structured issue records matching
            :meth:`_iter_critical_null_site_param_issues`.
        """
        if not getattr(self, "sites", None):
            return []

        issues: list[dict[str, str]] = []
        for i, site in enumerate(self.sites):
            props = self._field_or_key(site, "properties")
            land_cover = (
                self._field_or_key(props, "land_cover") if props is not None else None
            )
            if land_cover is None:
                continue

            site_label = self._format_site_label(site, i)

            for surface_name in ("evetr", "dectr", "grass"):
                surface = self._field_or_key(land_cover, surface_name)
                if surface is None:
                    continue
                if isinstance(surface, Mapping):
                    sfr_raw = surface.get("sfr", 1.0 / 7.0)
                else:
                    sfr_raw = getattr(surface, "sfr", None)
                sfr_value = self._extract_numeric_scalar(sfr_raw)
                if sfr_value is None or not (
                    math.isfinite(sfr_value) and sfr_value > 0.0
                ):
                    continue

                lai = self._field_or_key(surface, "lai")
                if lai is None:
                    continue

                unwrapped_lai_max = self._extract_aliased_unwrapped(
                    lai, *spellings_of("LAIParams", "lai_max")
                )
                if unwrapped_lai_max is None:
                    continue

                lai_max_value = self._extract_numeric_scalar(unwrapped_lai_max)
                if (
                    lai_max_value is not None
                    and math.isfinite(lai_max_value)
                    and lai_max_value > 0.0
                ):
                    continue

                got_display = (
                    f"{lai_max_value:g}"
                    if lai_max_value is not None
                    else repr(unwrapped_lai_max)
                )

                issues.append(
                    {
                        "error_text": (
                            f"{site_label}, "
                            f"properties.land_cover.{surface_name}.lai.lai_max "
                            f"must be positive (> 0) when {surface_name}.sfr={sfr_value:g} > 0 "
                            f"(got {got_display}); supply a positive lai_max "
                            f"(in m2 m-2) or set {surface_name}.sfr to 0 if this "
                            "vegetation type is absent"
                        ),
                        "path": f"sites[{i}]/properties/land_cover/{surface_name}/lai",
                        "param": "lai_max",
                        "message": (
                            f"Maximum LAI must be positive (> 0) on active {surface_name} "
                            f"surface (sfr={sfr_value:g}, got lai_max={got_display})"
                        ),
                        "fix": (
                            "Supply a positive lai_max (in m2 m-2), or set "
                            f"{surface_name}.sfr to 0 if this vegetation type is absent"
                        ),
                    }
                )
        return issues

    def _check_active_veg_lai_max_params(self) -> list[str]:
        """Return error texts for non-positive or non-finite ``lai_max`` on active vegetation."""
        return [
            issue["error_text"]
            for issue in self._iter_active_veg_lai_max_issues()
            if issue["error_text"]
        ]

    def validate_active_veg_lai_max(self) -> None:
        """Validate ``lai_max > 0`` across all active vegetated surfaces.

        Re-checks every site so post-construction live mutations cannot carry
        non-positive or non-finite ``lai_max`` on an active (``sfr > 0``)
        vegetated surface (``evetr``, ``dectr``, ``grass``) into
        ``to_df_state()``, ``SUEWSSimulation.update_config()``,
        ``SUEWSSimulation.run()``, or the Rust engine.

        Raises
        ------
        ValueError
            If any active vegetated surface has ``lai_max <= 0`` or non-finite.
        """
        issues = self._check_active_veg_lai_max_params()
        if issues:
            raise ValueError("\n".join(issues))

    def _collect_active_irrigation_doy_errors(self) -> list[str]:
        """Validate ``ie_start``/``ie_end`` scalars and pairing on active modelled-irrigation sites."""
        from ..validation.rules.hard_invariants import (
            check_irrigation_doy_pair,
            is_modelled_irrigation_active,
            resolve_water_use_code,
        )
        from .human_activity import coerce_integer_doy_scalar

        water_use = (
            self.model.physics.water_use
            if getattr(self, "model", None) is not None
            and getattr(self.model, "physics", None) is not None
            else None
        )
        water_use_code = resolve_water_use_code(water_use)
        water_use_modelled = not (water_use_code is not None and water_use_code != 0)
        errors: list[str] = []
        for site_index, site in enumerate(self.sites):
            site_name = getattr(site, "name", f"Site {site_index + 1}")
            props = getattr(site, "properties", None)
            if props is None or props.irrigation is None:
                continue
            active = is_modelled_irrigation_active(water_use, props.irrigation)
            if hasattr(props.irrigation, "_sync_doy_validation_state"):
                props.irrigation._sync_doy_validation_state(
                    active=active,
                    water_use_modelled=water_use_modelled,
                    config=self,
                )
            elif hasattr(props.irrigation, "_doy_validation_active"):
                object.__setattr__(props.irrigation, "_doy_validation_active", active)
            if not active:
                continue

            site_had_scalar_err = False
            for path, raw in (
                ("irrigation.ie_start", props.irrigation.ie_start),
                ("irrigation.ie_end", props.irrigation.ie_end),
            ):
                inner = raw.value if isinstance(raw, RefValue) else raw
                if inner is None:
                    continue
                try:
                    val = coerce_integer_doy_scalar(inner, f"{site_name}: {path}")
                except ValueError as exc:
                    errors.append(str(exc))
                    site_had_scalar_err = True
                    continue
                if not (1 <= val <= 366):
                    errors.append(
                        f"{site_name}: {path} must be an integer day of year "
                        f"between 1 and 366 (greater than or equal to 1 and "
                        f"less than or equal to 366), got {val}."
                    )
                    site_had_scalar_err = True

            if not site_had_scalar_err:
                ie_start_raw = (
                    props.irrigation.ie_start.value
                    if isinstance(props.irrigation.ie_start, RefValue)
                    else props.irrigation.ie_start
                )
                ie_end_raw = (
                    props.irrigation.ie_end.value
                    if isinstance(props.irrigation.ie_end, RefValue)
                    else props.irrigation.ie_end
                )
                pair_violations, _, _ = check_irrigation_doy_pair(
                    ie_start_raw,
                    ie_end_raw,
                    site_name=site_name,
                    coerce_doy=coerce_integer_doy_scalar,
                )
                errors.extend(v.message for v in pair_violations)
        return errors

    def _rebind_irrigation_owner_refs(self) -> None:
        """Rebind scheme-gated child models' live owner references to *self*."""
        from ..validation.rules.hard_invariants import (
            is_modelled_irrigation_active,
            resolve_water_use_code,
        )

        model = getattr(self, "model", None)
        physics = getattr(model, "physics", None) if model is not None else None
        water_use = getattr(physics, "water_use", None) if physics is not None else None
        water_use_code = resolve_water_use_code(water_use)
        water_use_modelled = not (water_use_code is not None and water_use_code != 0)
        snow_code = (
            resolve_snow_use_code(getattr(physics, "snow_use", None))
            if physics is not None
            else None
        )
        snow_active = snow_code is None or snow_code != 0
        sm_code = (
            resolve_soil_moisture_code(getattr(physics, "soil_moisture", None))
            if physics is not None
            else None
        )
        soil_obs_active = sm_code is None or sm_code == 1
        stebbs_code = (
            resolve_stebbs_method_code(physics) if physics is not None else None
        )
        stebbs_active = stebbs_code is None or stebbs_code != 0
        sh_code = resolve_storage_heat_code(physics)
        ehc_coupling = resolve_ehc_coupling_code(physics)
        nrad_code = resolve_net_radiation_code(physics)
        em_code = resolve_emissions_code(physics)
        mom_code = resolve_roughness_mom_code(physics)
        rsl_code = resolve_rsl_code(physics)
        ehc_active = sh_code is None or sh_code == 5
        ehc_implicit_active = ehc_active and (
            ehc_coupling is None or ehc_coupling != 0
        )
        ohm_active = is_ohm_active_for_storage_heat(sh_code)
        spartacus_active = is_spartacus_active_for_net_radiation(nrad_code)
        vl_active = is_vertical_layers_active(sh_code, nrad_code)
        emissions_active = is_anthropogenic_emissions_active(em_code)
        roughness_in_active = is_roughness_in_active(mom_code, rsl_code)
        lambda_c_active = is_lambda_c_active(sh_code)

        if physics is not None and hasattr(physics, "_sync_physics_validation_state"):
            physics._sync_physics_validation_state(
                ohm_active=ohm_active,
                ehc_active=ehc_active,
                ehc_implicit_active=ehc_implicit_active,
                config=self,
            )
        stebbs_phys = getattr(physics, "stebbs", None) if physics is not None else None
        if stebbs_phys is not None and hasattr(
            stebbs_phys, "_sync_stebbs_validation_state"
        ):
            stebbs_phys._sync_stebbs_validation_state(
                active=stebbs_active, config=self
            )
        sites = getattr(self, "sites", None)
        if not isinstance(sites, list):
            return
        for site in sites:
            props = getattr(site, "properties", None)
            if props is not None:
                if hasattr(props, "_sync_snow_validation_state"):
                    props._sync_snow_validation_state(
                        active=snow_active,
                        soil_obs_active=soil_obs_active,
                        stebbs_active=stebbs_active,
                        spartacus_active=spartacus_active,
                        vertical_layers_active=vl_active,
                        roughness_in_active=roughness_in_active,
                        lambda_c_active=lambda_c_active,
                        rsl_method_code=rsl_code,
                        config=self,
                    )
                irr = getattr(props, "irrigation", None)
                if irr is not None and hasattr(irr, "_sync_doy_validation_state"):
                    irr._sync_doy_validation_state(
                        active=is_modelled_irrigation_active(water_use, irr),
                        water_use_modelled=water_use_modelled,
                        config=self,
                    )
                snow_params = getattr(props, "snow", None)
                if snow_params is not None and hasattr(
                    snow_params, "_sync_snow_validation_state"
                ):
                    snow_params._sync_snow_validation_state(
                        active=snow_active,
                        config=self,
                        site_props=props,
                        profile_active=snow_active
                        and site_non_water_active(getattr(props, "land_cover", None)),
                    )
                soil_obs = getattr(props, "soil_observation", None)
                if soil_obs is not None and hasattr(
                    soil_obs, "_sync_soil_obs_validation_state"
                ):
                    soil_obs._sync_soil_obs_validation_state(
                        active=soil_obs_active, config=self
                    )
                stebbs_props = getattr(props, "stebbs", None)
                if stebbs_props is not None and hasattr(
                    stebbs_props, "_sync_stebbs_validation_state"
                ):
                    stebbs_props._sync_stebbs_validation_state(
                        active=stebbs_active, config=self
                    )
                arch_props = getattr(props, "building_archetype", None)
                if arch_props is not None and hasattr(
                    arch_props, "_sync_stebbs_validation_state"
                ):
                    arch_props._sync_stebbs_validation_state(
                        active=stebbs_active, config=self
                    )
                sp_params = getattr(props, "spartacus", None)
                if sp_params is not None and hasattr(
                    sp_params, "_sync_spartacus_validation_state"
                ):
                    sp_params._sync_spartacus_validation_state(
                        active=spartacus_active, config=self
                    )
                vl_obj = getattr(props, "vertical_layers", None)
                if vl_obj is not None and hasattr(
                    vl_obj, "_sync_vertical_layers_validation_state"
                ):
                    vl_obj._sync_vertical_layers_validation_state(
                        vertical_layers_active=vl_active,
                        spartacus_active=spartacus_active,
                        ehc_active=ehc_active,
                        config=self,
                    )
                anthro = getattr(props, "anthropogenic_emissions", None)
                if anthro is not None and hasattr(
                    anthro, "_sync_emissions_validation_state"
                ):
                    anthro._sync_emissions_validation_state(
                        active=emissions_active, config=self
                    )
            init_states = getattr(site, "initial_states", None)
            if init_states is not None:
                if hasattr(init_states, "_sync_owner_config_ref"):
                    init_states._sync_owner_config_ref(self)
                for surf_name in (
                    "paved",
                    "bldgs",
                    "evetr",
                    "dectr",
                    "grass",
                    "bsoil",
                    "water",
                ):
                    surf_state = getattr(init_states, surf_name, None)
                    if surf_state is not None and hasattr(
                        surf_state, "_sync_ehc_validation_state"
                    ):
                        surf_state._sync_ehc_validation_state(
                            active=ehc_active, config=self, is_facet=False
                        )
                for facet_attr in ("roofs", "walls"):
                    facet_states = getattr(init_states, facet_attr, None)
                    if isinstance(facet_states, list):
                        for f_state in facet_states:
                            if hasattr(f_state, "_sync_ehc_validation_state"):
                                f_state._sync_ehc_validation_state(
                                    active=ehc_active and spartacus_active,
                                    config=self,
                                    is_facet=True,
                                )

    @model_validator(mode="after")
    def _bind_scheme_owner_refs(self) -> "SUEWSConfig":
        """Bind child snow/soil/irrigation validators to live parent physics switches."""
        self._rebind_irrigation_owner_refs()
        return self

    def __deepcopy__(self, memo: dict[int, Any] | None = None) -> "SUEWSConfig":
        """Deep-copy the configuration and rebind child irrigation owner references."""
        copied = super().__deepcopy__(memo)
        copied._rebind_irrigation_owner_refs()
        return copied

    def model_copy(
        self, *, update: Mapping[str, Any] | None = None, deep: bool = False
    ) -> "SUEWSConfig":
        """Copy the configuration and rebind child irrigation owner refs on deep copy."""
        copied = super().model_copy(update=update, deep=deep)
        if deep:
            copied._rebind_irrigation_owner_refs()
        return copied

    @model_validator(mode="after")
    def validate_irrigation_parameters(self) -> "SUEWSConfig":
        """Enforce irrigation DOY scalar and pairing invariants when modelled irrigation is active."""
        errors = self._collect_active_irrigation_doy_errors()
        if errors:
            raise ValueError("\n".join(errors))
        return self

    def validate_doy_parameters(self) -> None:
        """Validate integer day-of-year (1..366) invariants across all sites.

        Defence in depth at public engine/export boundaries in case a live
        model was mutated post-construction (for example ``ie_start.value = 0``,
        ``ie_start = 20.5``, or clearing only one end of the irrigation pair).
        Irrigation checks are gated on active modelled irrigation
        (``water_use == 0`` and any ``daywat == 1.0``); DLS checks stay separate.
        """
        from .human_activity import coerce_integer_doy_scalar

        errors = self._collect_active_irrigation_doy_errors()
        for site_index, site in enumerate(self.sites):
            site_name = getattr(site, "name", f"Site {site_index + 1}")
            props = getattr(site, "properties", None)
            if props is None or props.anthropogenic_emissions is None:
                continue
            dls_fields = (
                (
                    "anthropogenic_emissions.startdls",
                    props.anthropogenic_emissions.startdls,
                ),
                (
                    "anthropogenic_emissions.enddls",
                    props.anthropogenic_emissions.enddls,
                ),
            )
            for path, raw in dls_fields:
                inner = raw.value if isinstance(raw, RefValue) else raw
                if inner is None:
                    continue
                try:
                    val = coerce_integer_doy_scalar(inner, f"{site_name}: {path}")
                except ValueError as exc:
                    errors.append(str(exc))
                    continue
                if not (1 <= val <= 366):
                    errors.append(
                        f"{site_name}: {path} must be an integer day of year "
                        f"between 1 and 366 (greater than or equal to 1 and "
                        f"less than or equal to 366), got {val}."
                    )
        if errors:
            raise ValueError("\n".join(errors))

    def generate_annotated_yaml(
        self, yaml_path: str, output_path: Optional[str] = None
    ) -> str:
        """
        Generate an annotated YAML file with validation feedback.

        Args:
            yaml_path: Path to the original YAML file
            output_path: Optional path for the annotated file

        Returns:
            Path to the generated annotated file
        """
        from pathlib import Path

        annotator = YAMLAnnotator()

        # Collect validation issues by running validation
        for i, site in enumerate(self.sites):
            site_name = getattr(site, "name", f"Site {i}")
            self._collect_validation_issues(site, site_name, i, annotator)

        # Generate annotated file
        try:
            input_path = Path(yaml_path)
            if not input_path.exists():
                logger_supy.error(f"Input file does not exist: {yaml_path}")
                return None

            if output_path:
                output_path = Path(output_path)
                # Check if output directory exists
                if not output_path.parent.exists():
                    logger_supy.error(
                        f"Output directory does not exist: {output_path.parent}"
                    )
                    return None
            else:
                output_path = input_path.parent / f"{input_path.stem}_annotated.yml"

            annotated_path = annotator.generate_annotated_file(input_path, output_path)

            logger_supy.info(f"Generated annotated YAML file: {annotated_path}")
            return str(annotated_path)
        except Exception as e:
            logger_supy.error(f"Failed to generate annotated YAML: {e}")
            return None

    def _collect_validation_issues(
        self, site: Site, site_name: str, site_index: int, annotator: YAMLAnnotator
    ) -> None:
        """Collect validation issues for annotation."""

        if not hasattr(site, "properties") or not site.properties:
            return

        # Mirror the hard-failure sparse-YAML checks in the annotated output so
        # auto_generate_annotated=True remains actionable on the raise path.
        site_prefix = f"sites[{site_index}]"
        for issue in (
            *self._iter_critical_null_site_param_issues(),
            *self._iter_zero_soil_depth_issues(),
            *self._iter_active_veg_lai_max_issues(),
            *self._iter_drainage_coefficient_issues(for_execution=True),
        ):
            if issue["path"] == site_prefix or issue["path"].startswith(
                f"{site_prefix}/"
            ):
                annotator.add_issue(
                    path=issue["path"],
                    param=issue["param"],
                    message=issue["message"],
                    fix=issue["fix"],
                    level="ERROR",
                )

        # Check conductance (only when vegetated surfaces are active)
        physics = getattr(getattr(self, "model", None), "physics", None)
        em_code = resolve_emissions_code(physics)
        emissions_active = is_anthropogenic_emissions_active(em_code)
        land_cover = getattr(site.properties, "land_cover", None)

        if hasattr(site.properties, "conductance") and site.properties.conductance:
            from ..validation.core.utils import check_missing_params

            critical_params = {
                "g_max": "Surface conductance scaling coefficient",
                "g_k": "Conductance parameter for solar radiation",
                "g_sm": "Conductance parameter for soil moisture",
                "s1": "Lower soil moisture threshold",
                "s2": "Soil moisture dependence parameter",
            }

            missing_params = check_missing_params(
                critical_params,
                site.properties.conductance,
                "surface conductance",
                "evapotranspiration calculations",
            )

            for param, desc in critical_params.items():
                if param in missing_params:
                    annotator.add_issue(
                        path=f"sites[{site_index}]/properties/conductance",
                        param=param,
                        message=f"Missing {desc}",
                        fix=f"Add {param} value for accurate evapotranspiration",
                        level="WARNING",
                    )

        # Check CO2 parameters (only when the anthropogenic calculation runs)
        if (
            emissions_active
            and hasattr(site.properties, "anthropogenic_emissions")
            and site.properties.anthropogenic_emissions
            and hasattr(site.properties.anthropogenic_emissions, "co2")
            and site.properties.anthropogenic_emissions.co2
        ):
            from ..validation.core.utils import check_missing_params

            critical_params = {
                "emission_factor_co2_fuel": "CO2 emission factor per unit of fuel energy",
                "fraction_fossil_fuel_heating": "Fraction of heating energy from fossil fuels",
                "fraction_fossil_fuel_non_heating": "Fraction of non-heating energy from fossil fuels",
            }

            missing_params = check_missing_params(
                critical_params,
                site.properties.anthropogenic_emissions.co2,
                "CO2 emission",
                "model accuracy",
            )

            for param, desc in critical_params.items():
                if param in missing_params:
                    annotator.add_issue(
                        path=f"sites[{site_index}]/properties/anthropogenic_emissions/co2",
                        param=param,
                        message=f"Missing {desc}",
                        fix=f"Add {param} value for CO2 emission calculations",
                        level="WARNING",
                    )

        # Check land cover
        if hasattr(site.properties, "land_cover") and site.properties.land_cover:
            self._collect_land_cover_issues(
                site.properties.land_cover, site_name, site_index, annotator
            )

    def _collect_land_cover_issues(
        self, land_cover, site_name: str, site_index: int, annotator: YAMLAnnotator
    ) -> None:
        """Collect land cover validation issues."""
        physics = getattr(getattr(self, "model", None), "physics", None)

        def _scalar_value(value: Any) -> Any:
            value = getattr(value, "value", value)
            return getattr(value, "value", value)

        fai_method = _scalar_value(
            getattr(physics, "frontal_area_index", FAIMethod.OBSERVED)
        )
        require_provided_fai = fai_method == FAIMethod.OBSERVED.value

        surface_types = ["bldgs", "grass", "dectr", "evetr", "bsoil", "paved", "water"]

        for surface_type in surface_types:
            if hasattr(land_cover, surface_type):
                surface = getattr(land_cover, surface_type)
                if surface:
                    # Get surface fraction
                    sfr_value = 0
                    if hasattr(surface, "sfr") and surface.sfr is not None:
                        sfr_value = getattr(surface.sfr, "value", surface.sfr)

                    if sfr_value > 0:
                        path = (
                            f"sites[{site_index}]/properties/land_cover/{surface_type}"
                        )

                        # Building-specific checks
                        if surface_type == "bldgs" and sfr_value > 0:
                            if not hasattr(surface, "bldgh") or surface.bldgh is None:
                                annotator.add_issue(
                                    path=path,
                                    param="bldgh",
                                    message=f"Building height required (fraction: {sfr_value:.1%})",
                                    fix="Add building height in meters (e.g., 10-50m for urban areas)",
                                    level="WARNING",
                                )

                            if require_provided_fai and (
                                not hasattr(surface, "faibldg")
                                or surface.faibldg is None
                            ):
                                annotator.add_issue(
                                    path=path,
                                    param="faibldg",
                                    message="Frontal area index needed for wind calculations",
                                    fix="Add frontal area index (typical: 0.1-0.7)",
                                    level="WARNING",
                                )

                        # Thermal layers check matching native consumer contract
                        sh_code = resolve_storage_heat_code(physics)
                        require_all_thermal, check_supplied_k_cp = (
                            self._surface_thermal_layer_contract(sh_code, surface_type)
                        )
                        if (
                            (require_all_thermal or check_supplied_k_cp)
                            and hasattr(surface, "thermal_layers")
                            and surface.thermal_layers
                        ):
                            thermal = surface.thermal_layers
                            k_field = getattr(thermal, "k", None)
                            rho_cp_field = getattr(thermal, "rho_cp", None)
                            k_val = (
                                k_field.value if hasattr(k_field, "value") else k_field
                            )
                            rho_cp_val = (
                                rho_cp_field.value
                                if hasattr(rho_cp_field, "value")
                                else rho_cp_field
                            )
                            if require_all_thermal:
                                thermal_invalid = (
                                    not _is_valid_layer_array(
                                        getattr(thermal, "dz", None)
                                    )
                                    or not _is_valid_layer_array(k_field)
                                    or not _is_valid_layer_array(rho_cp_field)
                                )
                            else:
                                thermal_invalid = (
                                    k_val is not None
                                    and not _is_valid_layer_array(k_field)
                                ) or (
                                    rho_cp_val is not None
                                    and not _is_valid_layer_array(rho_cp_field)
                                )

                            # First check if the raw YAML contains 'cp' instead of 'rho_cp'
                            yaml_path = getattr(self, "_yaml_path", None)
                            if self._check_raw_yaml_for_cp_field(
                                yaml_path, path
                            ):
                                annotator.add_issue(
                                    path=f"{path}/thermal_layers",
                                    param="cp_field",
                                    message="Found 'cp' field - should be 'rho_cp'",
                                    fix="Change 'cp:' to 'rho_cp:' in your YAML file",
                                    level="WARNING",
                                )
                                # This is a naming issue, not a missing parameter issue
                                if self._check_thermal_layers_naming_issue(
                                    surface.thermal_layers, surface_type, site_name
                                ):
                                    has_issues = True
                            elif thermal_invalid:
                                annotator.add_issue(
                                    path=f"{path}/thermal_layers",
                                    param="thermal_layers",
                                    message="Incomplete thermal layer properties",
                                    fix="Add dz (thickness), k (conductivity), and rho_cp (heat capacity) arrays",
                                    level="WARNING",
                                )
                                # Add to validation summary for missing parameters
                                self._validation_summary["total_warnings"] += 1
                                self._validation_summary["issue_types"].add(
                                    "Missing thermal layer parameters"
                                )
                                if (
                                    site_name
                                    not in self._validation_summary["sites_with_issues"]
                                ):
                                    self._validation_summary[
                                        "sites_with_issues"
                                    ].append(site_name)
                                has_issues = True

                        # LAI range check for present vegetation surfaces
                        if (
                            surface_type in ["grass", "dectr", "evetr"]
                            and hasattr(surface, "lai")
                            and surface.lai
                        ):
                            lai = surface.lai

                            # Check lai_min vs lai_max
                            if lai.lai_min is not None and lai.lai_max is not None:
                                lai_min_val = (
                                    lai.lai_min.value
                                    if hasattr(lai.lai_min, "value")
                                    else lai.lai_min
                                )
                                lai_max_val = (
                                    lai.lai_max.value
                                    if hasattr(lai.lai_max, "value")
                                    else lai.lai_max
                                )

                                if (
                                    is_finite_real_number(lai_min_val)
                                    and is_finite_real_number(lai_max_val)
                                    and lai_min_val > lai_max_val
                                ):
                                    annotator.add_issue(
                                        path=f"{path}/lai",
                                        param="lai_min_lai_max",
                                        message=f"LAI range invalid: lai_min ({lai_min_val}) > lai_max ({lai_max_val})",
                                        fix="Set lai_min <= lai_max (typical values: lai_min=0.1-1.0, lai_max=3.0-8.0)",
                                        level="WARNING",
                                    )

                            # Check base_temperature vs gddfull
                            if lai.base_temperature is not None and lai.gdd_full is not None:
                                baset_val = (
                                    lai.base_temperature.value
                                    if hasattr(lai.base_temperature, "value")
                                    else lai.base_temperature
                                )
                                gddfull_val = (
                                    lai.gdd_full.value
                                    if hasattr(lai.gdd_full, "value")
                                    else lai.gdd_full
                                )

                                if (
                                    is_finite_real_number(baset_val)
                                    and is_finite_real_number(gddfull_val)
                                    and baset_val > gddfull_val
                                ):
                                    annotator.add_issue(
                                        path=f"{path}/lai",
                                        param="base_temperature_gddfull",
                                        message=f"GDD range invalid: base_temperature ({baset_val}) > gddfull ({gddfull_val})",
                                        fix="Set base_temperature <= gddfull (typical values: base_temperature=5-10 C, gddfull=200-1000 C.day)",
                                        level="WARNING",
                                    )

                        # Check vegetation parameters for biogenic CO2 calculations
                        em_code = resolve_emissions_code(physics)
                        if (
                            surface_type in ["grass", "dectr", "evetr"]
                            and sfr_value > 0
                            and is_biogenic_co2_active(em_code)
                        ):
                            from ..validation.core.utils import check_missing_params

                            vegetation_params = {
                                "beta_bio_co2": "Biogenic CO2 exchange coefficient",
                                "alpha_bio_co2": "Biogenic CO2 exchange coefficient",
                                "resp_a": "Respiration coefficient",
                                "resp_b": "Respiration coefficient",
                            }

                            missing_params = check_missing_params(
                                vegetation_params,
                                surface,
                                "vegetation",
                                "CO2 flux calculations",
                            )

                            for param, desc in vegetation_params.items():
                                param_with_desc = f"{param} ({desc})"
                                if param_with_desc in missing_params:
                                    annotator.add_issue(
                                        path=path,
                                        param=param,
                                        message=f"Missing {desc}",
                                        fix=f"Add {param} value for accurate CO2 flux calculations",
                                        level="WARNING",
                                    )

        # Check land cover fractions sum to 1.0 via shared kernel.
        fractions = self._extract_land_cover_fractions(land_cover)
        sum_check = check_land_cover_fraction_sum(fractions)
        if sum_check.band != "pass" and sum_check.violation is not None:
            annotator.add_issue(
                path=f"sites[{site_index}]/properties/land_cover",
                param="surface_fractions",
                message=sum_check.violation.message,
                fix=sum_check.violation.suggested_value
                or "Adjust surface fractions so they sum to 1.0",
                level=sum_check.severity,
            )

    # @model_validator(mode="after")
    # def check_forcing(self):
    #     from .._load import load_SUEWS_Forcing_met_df_yaml
    #     forcing = load_SUEWS_Forcing_met_df_yaml(self.model.control.forcing.file.value)
    #
    #     # Cut the forcing data to model period
    #     cut_forcing = forcing.loc[self.model.control.start_time: self.model.control.end_time]
    #
    #     # Check for missing forcing data
    #     missing_data = any(cut_forcing.isna().any())
    #     if missing_data:
    #         raise ValueError("Forcing data contains missing values.")
    #
    #     # Check initial meteorology (for initial_states)
    #     first_day_forcing = cut_forcing.loc[self.model.control.start_time]
    #     first_day_min_temp = first_day_forcing.iloc[0]["Tair"]
    #     first_day_precip = first_day_forcing.iloc[0]["rain"] # Could check previous day if available
    #
    #     # Use min temp for surface temperature states
    #     for site in self.site:
    #         for surf_type in SurfaceType:
    #             surface = getattr(site.initial_states, surf_type)
    #             surface.temperature.value = [first_day_min_temp]*5
    #             surface.tsfc.value = first_day_min_temp
    #             surface.tin.value = first_day_min_temp
    #
    #     # Use precip to determine wetness state
    #     for site in self.site:
    #         for surf_type in SurfaceType:
    #             surface_is = getattr(site.initial_states, surf_type)
    #             surface_props =getattr(site.properties.land_cover, surf_type)
    #             if first_day_precip:
    #                 surface_is.state.value = surface_props.state_limit
    #                 surface_is.soilstore.value = surface_props.soil_store_capacity
    #                 if first_day_min_temp < 4:
    #                     surface_is.snowpack.value = surface_props.snowpack_limit
    #                     surface_is.snowfrac.value = 0.5 # Can these sum to greater than 1?
    #                     surface_is.icefrac.value = 0.5 # Can these sum to greater than 1?
    #                     surface_is.snowwater.value = 1 # TODO: What is the limit to this?
    #                     surface_is.snowdens.value = surface_props.snow_density_max
    #             else:
    #                 surface_is.state.value = 0
    #     return self

    @model_validator(mode="after")
    def validate_building_layers(self) -> "SUEWSConfig":
        """
        Validate building layer consistency across all sites.

        Ensures that building-related arrays and lists have consistent lengths
        with respect to the number of vertical layers (`nlayer`). This is
        critical for correct model operation and prevents runtime errors.

        Checks performed for each site:
            - Building heights array (`height`) must have `nlayer + 1` elements.
            - Building fractions array (`building_frac`) must have `nlayer` elements.
            - Building scales array (`building_scale`) must have `nlayer` elements.
            - Roof layers list (`roofs`) must have `nlayer` elements.
            - Wall layers list (`walls`) must have `nlayer` elements.

        Returns
        -------
        SUEWSConfig
            The validated SUEWSConfig instance.

        Raises
        ------
        ValueError
            If any array or list does not match the expected length for `nlayer`.

        Notes
        -----
        - Uses `_unwrap_value` to handle RefValue wrappers.
        - Skips validation for missing properties or arrays.
        """
        from .type import RefValue  # Import here to avoid circular import

        physics = getattr(getattr(self, "model", None), "physics", None)
        sh_code = resolve_storage_heat_code(physics)
        nrad_code = resolve_net_radiation_code(physics)
        vl_active = is_vertical_layers_active(sh_code, nrad_code)
        if not vl_active:
            return self
        spartacus_active = is_spartacus_active_for_net_radiation(nrad_code)

        for site_index, site in enumerate(self.sites):
            # Get site name (Site class has name field with default "test site")
            site_name = getattr(site, "name", f"Site {site_index + 1}")

            # Get vertical layers (building validation is on vertical layers, not bldgs)
            if not site.properties or not site.properties.vertical_layers:
                continue

            vertical_layers = site.properties.vertical_layers

            # Extract nlayer value using helper for consistent unwrapping
            nlayer_val = _unwrap_value(vertical_layers.nlayer)
            if (
                nlayer_val is None
                or isinstance(nlayer_val, (bool, np.bool_))
                or not isinstance(nlayer_val, (int, np.integer))
                or int(nlayer_val) < 1
            ):
                raise ValueError(
                    f"{site_name}: vertical_layers.nlayer ({nlayer_val!r}) must be a positive integer"
                )
            nlayer_val = int(nlayer_val)

            # Validate building heights array
            if (
                hasattr(vertical_layers, "height")
                and vertical_layers.height is not None
            ):
                heights_val = _unwrap_value(vertical_layers.height)
                expected_height_len = nlayer_val + 1
                if not isinstance(heights_val, (list, tuple)) or len(heights_val) != expected_height_len:
                    got_len = len(heights_val) if isinstance(heights_val, (list, tuple)) else 0
                    raise ValueError(
                        f"{site_name}: Building heights array length ({got_len}) "
                        f"must be nlayer+1 ({expected_height_len})"
                    )

            # Validate building fractions array
            if (
                hasattr(vertical_layers, "building_frac")
                and vertical_layers.building_frac is not None
            ):
                fractions_val = _unwrap_value(vertical_layers.building_frac)
                if not isinstance(fractions_val, (list, tuple)) or len(fractions_val) != nlayer_val:
                    got_len = len(fractions_val) if isinstance(fractions_val, (list, tuple)) else 0
                    raise ValueError(
                        f"{site_name}: Building fractions array length ({got_len}) "
                        f"must match nlayer ({nlayer_val})"
                    )

            if spartacus_active:
                self._check_spartacus_vegetation_layers(
                    vertical_layers, nlayer_val, site_name
                )
                fractions = _unwrap_value(vertical_layers.building_frac)
                if not isinstance(fractions, (list, tuple)) or any(
                    not is_finite_real_number(x) or float(x) < 0 or float(x) > 1
                    for x in fractions
                ):
                    raise ValueError(f"{site_name}: building_frac must be finite and in [0,1]")
                if any(fractions[i] > fractions[i - 1] for i in range(1, len(fractions))):
                    raise ValueError(f"{site_name}: building_frac cannot increase with height")
                spartacus = site.properties.spartacus
                if spartacus is not None:
                    for name in ("n_stream_sw_urban", "n_stream_lw_urban",
                                 "n_stream_sw_forest", "n_stream_lw_forest"):
                        val = _unwrap_value(getattr(spartacus, name))
                        if not is_finite_real_number(val) or float(val) < 1:
                            raise ValueError(f"{site_name}: {name} must be positive")
                    land_cover = site.properties.land_cover
                    trees = sum(_unwrap_value(getattr(land_cover, name).sfr)
                                for name in ("evetr", "dectr"))
                    if trees > 1e-12:
                        for name in ("n_vegetation_region_urban", "n_vegetation_region_forest"):
                            if _unwrap_value(getattr(spartacus, name)) not in (1, 2):
                                raise ValueError(f"{site_name}: {name} must be 1 or 2")

            # Validate building scales array
            if (
                hasattr(vertical_layers, "building_scale")
                and vertical_layers.building_scale is not None
            ):
                scales_val = (
                    vertical_layers.building_scale.value
                    if isinstance(vertical_layers.building_scale, RefValue)
                    else vertical_layers.building_scale
                )
                if not isinstance(scales_val, (list, tuple)) or len(scales_val) != nlayer_val:
                    got_len = len(scales_val) if isinstance(scales_val, (list, tuple)) else 0
                    raise ValueError(
                        f"{site_name}: Building scales array length ({got_len}) "
                        f"must match nlayer ({nlayer_val})"
                    )

            # Roof and wall facet arrays are only consumed by SPARTACUS (net_radiation > 1000).
            if spartacus_active:
                # Validate roof layers count
                if hasattr(vertical_layers, "roofs") and vertical_layers.roofs is not None:
                    if len(vertical_layers.roofs) != nlayer_val:
                        raise ValueError(
                            f"{site_name}: Roof layers count ({len(vertical_layers.roofs)}) "
                            f"must match nlayer ({nlayer_val})"
                        )

                # Validate wall layers count
                if hasattr(vertical_layers, "walls") and vertical_layers.walls is not None:
                    if len(vertical_layers.walls) != nlayer_val:
                        raise ValueError(
                            f"{site_name}: Wall layers count ({len(vertical_layers.walls)}) "
                            f"must match nlayer ({nlayer_val})"
                        )

        return self

    @staticmethod
    def _check_spartacus_vegetation_layers(
        vertical_layers: Any, nlayer: int, site_name: str
    ) -> None:
        """Require one vegetation entry per layer where SPARTACUS reads them.

        SPARTACUS (``net_radiation > 1000``) is the one reader of
        ``veg_frac``, ``veg_scale`` and ``veg_ext``, and the engine bridge
        requires at least ``nlayer`` entries in each
        (``vegetation_layers_are_read`` in ``yaml_config.rs``). A shorter
        list used to pass validation and reach the engine YAML with an entry
        missing, so only the run refused it (gh#2309). A longer list is left
        as the bridge leaves it: only the first ``nlayer`` entries are read.
        Under EHC without SPARTACUS the lists are not read and stay
        unchecked (gh#2363).

        Raises
        ------
        ValueError
            If a supplied vegetation list holds fewer than ``nlayer`` entries.
        """
        for field_name in ("veg_frac", "veg_scale", "veg_ext"):
            vals = _unwrap_value(getattr(vertical_layers, field_name, None))
            if vals is None:
                continue
            got = len(vals) if isinstance(vals, (list, tuple)) else 0
            if got < nlayer:
                raise ValueError(
                    f"{site_name}: vertical_layers.{field_name} has {got} "
                    f"values; SPARTACUS (net_radiation > 1000) reads one per "
                    f"layer, so it needs nlayer = {nlayer}"
                )

    @model_validator(mode="after")
    def validate_surface_states(self) -> "SUEWSConfig":
        """Validate surface state types match expected surface types across all sites.

        Ensures that initial states have appropriate surface types:
        - InitialStateVeg: DECTR, EVETR, or GRASS
        - InitialStateDectr: DECTR only
        - All surface-specific initial state classes have correct surface types
        """
        from .type import SurfaceType  # Import here to avoid circular import

        for site_index, site in enumerate(self.sites):
            # Get site name (Site class has name field with default "test site")
            site_name = getattr(site, "name", f"Site {site_index + 1}")

            # Get initial states
            if not site.initial_states:
                continue

            initial_states = site.initial_states

            # Validate vegetated surface states (evetr, dectr, grass)
            vegetated_surfaces = ["evetr", "dectr", "grass"]
            for surface_name in vegetated_surfaces:
                if hasattr(initial_states, surface_name):
                    surface_state = getattr(initial_states, surface_name)
                    if surface_state and hasattr(surface_state, "_surface_type"):
                        surface_type = surface_state._surface_type
                        expected_types = [
                            SurfaceType.DECTR,
                            SurfaceType.EVETR,
                            SurfaceType.GRASS,
                        ]

                        # For vegetated surfaces, check they're in valid vegetated types
                        if (
                            surface_name in ["evetr", "grass"]
                            and surface_type not in expected_types
                        ):
                            raise ValueError(
                                f"{site_name}: Invalid surface type {surface_type} for vegetated surface {surface_name}"
                            )

                        # For deciduous trees, check it's specifically DECTR
                        if (
                            surface_name == "dectr"
                            and surface_type != SurfaceType.DECTR
                        ):
                            raise ValueError(
                                f"{site_name}: {surface_name} state is only valid for deciduous trees, got {surface_type}"
                            )

        return self

    def _validate_land_cover_surfaces(self, *, set_surface_types: bool) -> None:
        """Validate every site's surface water distributions.

        When ``set_surface_types`` is True (model load/construction), binds
        ``_surface_type`` via ``set_surface_type``, which normalises explicit
        numeric zeros in inapplicable destinations to ``None`` while rejecting
        non-zero or invalid values. When False (post-load handoff checks),
        validates strictly and rejects any non-null inapplicable destination
        including ``0.0``.
        """
        errors: list[str] = []
        for site_index, site in enumerate(self.sites):
            props = getattr(site, "properties", None)
            land_cover = (
                getattr(props, "land_cover", None) if props is not None else None
            )
            if land_cover is None:
                continue

            site_name = getattr(site, "name", f"Site {site_index}")
            raw_gridiv = getattr(site, "gridiv", None)
            gridiv = (
                raw_gridiv.value if isinstance(raw_gridiv, RefValue) else raw_gridiv
            )
            site_label = (
                f"sites[{site_index}] ({site_name}, gridiv={gridiv})"
                if gridiv is not None
                else f"sites[{site_index}] ({site_name})"
            )
            for surface_name, surface_type in _LAND_COVER_SURFACE_TYPES:
                surface_prop = getattr(land_cover, surface_name, None)
                if surface_prop is None:
                    continue
                try:
                    if set_surface_types and hasattr(surface_prop, "set_surface_type"):
                        surface_prop.set_surface_type(surface_type)
                    elif hasattr(surface_prop, "validate_water_distribution"):
                        surface_prop.validate_water_distribution(surface_type)
                except ValueError as exc:
                    errors.append(
                        f"{site_label}: Invalid surface configuration for "
                        f"{surface_name}: {exc}"
                    )

        if errors:
            raise ValueError("\n".join(errors))

    def validate_water_distributions(self) -> None:
        """Validate water distributions across all sites and land-cover surfaces.

        Re-checks every site's seven surface ``waterdist`` blocks (owning
        destinations and unit sum when ``sfr > 0``, disallowed destinations and
        finite ``[0, 1]`` bounds regardless of ``sfr``, and absence on
        ``water``) so in-place mutations made after ``SUEWSConfig``
        construction cannot reach the engine or ``df_state`` unchecked.

        Raises
        ------
        ValueError
            If any site has a missing (on an active ``sfr > 0`` surface),
            disallowed, out-of-range, or non-unit water distribution.
        """
        self._validate_land_cover_surfaces(set_surface_types=False)

    @model_validator(mode="after")
    def set_surface_types_validation(self) -> "SUEWSConfig":
        """Set surface types on all land cover properties across all sites.

        This validator ensures that all surface property objects have their
        surface type identifiers properly set. This is required for internal
        validation and processing logic. Migrated from LandCover.set_surface_types
        to provide centralized validation across all sites.
        """
        self._validate_land_cover_surfaces(set_surface_types=True)
        return self

    @model_validator(mode="after")
    def validate_hourly_profile_hours(self) -> "SUEWSConfig":
        """
        Validate hourly profiles have complete and valid hour coverage.

        Ensures all HourlyProfile instances across all sites have:
            - All hour keys between 1 and 24 (inclusive)
            - Exactly hours 1-24 with no missing or extra hours

        This applies to profiles such as snow, irrigation, anthropogenic heat,
        population, traffic, and human activity profiles.

        Notes
        -----
        - Migrated from HourlyProfile.validate_hours for centralized validation.
        - Raises ValueError if any profile is missing required hours or contains invalid hour keys.

        Returns
        -------
        SUEWSConfig
            The validated SUEWSConfig instance.

        Raises
        ------
        ValueError
            If any hourly profile is missing required hours, contains invalid hour keys,
            or has hours outside the 1-24 range.
        """
        from ..validation.rules.hard_invariants import is_modelled_irrigation_active

        physics = getattr(getattr(self, "model", None), "physics", None)
        snow_code = resolve_snow_use_code(getattr(physics, "snow_use", None))
        snow_active = snow_code is None or snow_code != 0
        em_code = resolve_emissions_code(physics)
        emissions_active = is_anthropogenic_emissions_active(em_code)
        water_use = getattr(physics, "water_use", None) if physics is not None else None

        for site_index, site in enumerate(self.sites):
            # Get site name (Site class has name field with default "test site")
            site_name = getattr(site, "name", f"Site {site_index + 1}")
            errors = []

            # Collect HourlyProfile instances with their owning-scheme activity
            hourly_profiles: list[tuple[str, Any, bool]] = []
            lc = (
                getattr(site.properties, "land_cover", None)
                if site.properties is not None
                else None
            )

            # Snow profiles
            if site.properties and site.properties.snow:
                snow_prof_active = snow_active and site_non_water_active(lc)
                hourly_profiles.append((
                    "snow.snow_profile_24hr",
                    site.properties.snow.snow_profile_24hr,
                    snow_prof_active,
                ))

            # Irrigation profiles
            if site.properties and site.properties.irrigation:
                irrigation = site.properties.irrigation
                irr_prof_active = is_modelled_irrigation_active(water_use, irrigation)
                hourly_profiles.extend([
                    ("irrigation.wuprofa_24hr", irrigation.wuprofa_24hr, irr_prof_active),
                    ("irrigation.wuprofm_24hr", irrigation.wuprofm_24hr, irr_prof_active),
                ])

            # Anthropogenic emissions profiles
            if site.properties and site.properties.anthropogenic_emissions:
                anthro_heat = site.properties.anthropogenic_emissions.heat
                if anthro_heat is not None:
                    hourly_profiles.extend([
                        (
                            "anthropogenic_emissions.heat.ahprof_24hr",
                            anthro_heat.ahprof_24hr,
                            emissions_active,
                        ),
                        (
                            "anthropogenic_emissions.heat.popprof_24hr",
                            anthro_heat.popprof_24hr,
                            emissions_active,
                        ),
                    ])

                # CO2 profiles (traffic and human activity)
                anthro_co2 = site.properties.anthropogenic_emissions.co2
                if anthro_co2 is not None:
                    hourly_profiles.extend([
                        (
                            "anthropogenic_emissions.co2.profile_traffic_24hr",
                            anthro_co2.profile_traffic_24hr,
                            emissions_active,
                        ),
                        (
                            "anthropogenic_emissions.co2.profile_human_activity_24hr",
                            anthro_co2.profile_human_activity_24hr,
                            emissions_active,
                        ),
                    ])

            # Validate each profile (always normalise non-null key mappings; enforce
            # presence, empty-map completeness, and day/night bounds only when active)
            for profile_name, profile, is_active in hourly_profiles:
                if profile is None:
                    if is_active:
                        errors.append(
                            f"{site_name}: {profile_name} is missing while its owning scheme is active"
                        )
                    continue

                # Validate both working_day and holiday profiles
                for day_type in ["working_day", "holiday"]:
                    day_profile = getattr(profile, day_type, None)
                    if day_profile is None:
                        if is_active:
                            errors.append(
                                f"{site_name}: {profile_name}.{day_type} is missing while its owning scheme is active"
                            )
                        continue

                    if not isinstance(day_profile, dict):
                        errors.append(
                            f"{site_name}: {profile_name}.{day_type} must be a mapping "
                            f"keyed by hours '1'..'24', got {type(day_profile).__name__}."
                        )
                        continue

                    # Strictly normalise keys ("01".."09" -> "1".."9") and reject
                    # malformed, out-of-range, or colliding keys even when inactive.
                    try:
                        normalised = normalise_hourly_profile_mapping(day_profile)
                    except ValueError as exc:
                        errors.append(
                            f"{site_name}: {profile_name}.{day_type}: {exc}"
                        )
                        continue

                    if (
                        normalised != day_profile
                        or list(normalised.keys()) != list(day_profile.keys())
                    ):
                        setattr(profile, day_type, normalised)

                    # A slot takes a plain number or null. Loading already refuses
                    # anything else; this catches an in-place edit, such as a
                    # ``{value: ...}`` mapping, before export or engine handoff
                    # (gh#2309).
                    non_numeric = [
                        f"properties.{profile_name}.{day_type}.{hour} "
                        f"({type(value).__name__})"
                        for hour, value in normalised.items()
                        if value is not None
                        and (
                            isinstance(value, (bool, np.bool_))
                            or not isinstance(value, (int, float, np.number))
                        )
                    ]
                    if non_numeric:
                        errors.append(
                            f"{site_name}: hourly profile slot(s) "
                            f"{', '.join(non_numeric)} must be plain numbers "
                            "or null"
                        )
                        continue

                    # Inactive schemes permit an explicit empty mapping {}; active
                    # schemes and any non-empty mapping must cover all hours 1..24.
                    if not is_active and len(normalised) == 0:
                        continue

                    # Check complete coverage (must have canonical hours "1".."24")
                    if set(normalised.keys()) != _CANONICAL_HOUR_KEY_SET:
                        hours = [int(h) for h in normalised.keys()]
                        missing_hours = set(range(1, 25)) - set(hours)
                        extra_hours = set(hours) - set(range(1, 25))
                        error_parts = []
                        if missing_hours:
                            error_parts.append(
                                f"missing hours: {sorted(missing_hours)}"
                            )
                        if extra_hours:
                            error_parts.append(f"extra hours: {sorted(extra_hours)}")

                        errors.append(
                            f"{site_name}: {profile_name}.{day_type} must have all hours from 1 to 24. "
                            f"Issues: {', '.join(error_parts)}"
                        )

                    # An active scheme reads every hour; a null slot used to reach
                    # the engine as null, or silently as 0 for the irrigation
                    # profiles, which the bridge does not require (gh#2309).
                    # Some profiles are read only under some emissions digits.
                    slot_digits = HOURLY_PROFILE_NULL_SLOT_DIGITS.get(profile_name)
                    slots_read = is_active and (
                        slot_digits is None
                        or em_code is None
                        or em_code % 10 in slot_digits
                    )
                    null_slots = [
                        f"properties.{profile_name}.{day_type}.{hour}"
                        for hour, value in normalised.items()
                        if value is None
                    ]
                    if slots_read and null_slots:
                        errors.append(
                            f"{site_name}: hourly profile slot(s) "
                            f"{', '.join(null_slots)} are null while the owning "
                            "scheme reads every hour; give a number for each hour"
                        )

                if is_active and profile_name in DAY_NIGHT_HOURLY_PROFILE_NAMES:
                    try:
                        validate_day_night_hourly_profile(profile, profile_name)
                    except ValueError as exc:
                        errors.append(f"{site_name}: {exc}")

            if errors:
                raise ValueError("\n".join(errors))

        return self

    @model_validator(mode="after")
    def validate_ten_minute_profile_keys(self) -> "SUEWSConfig":
        """Validate and normalise 10-minute STEBBS profile keys across all sites.

        Enforces canonical ``"1"``..``"144"`` key normalisation and rejects
        malformed, out-of-range, or colliding keys on live ``TenMinuteProfile``
        instances (including post-construction in-place mutations) before
        serialisation, YAML export, or engine handoff.

        Returns
        -------
        SUEWSConfig
            The validated SUEWSConfig instance.

        Raises
        ------
        ValueError
            If any 10-minute profile contains a non-mapping day profile, a
            malformed or out-of-range key, or colliding canonical keys.
        """
        for site_index, site in enumerate(self.sites):
            site_name = getattr(site, "name", f"Site {site_index + 1}")
            errors: list[str] = []

            ten_minute_profiles = []
            if site.properties and site.properties.building_archetype:
                archetype = site.properties.building_archetype
                ten_minute_profiles.extend([
                    (
                        "building_archetype.profile_metabolism",
                        archetype.profile_metabolism,
                    ),
                    (
                        "building_archetype.profile_setpoint_temperature_heating_air",
                        archetype.profile_setpoint_temperature_heating_air,
                    ),
                    (
                        "building_archetype.profile_setpoint_temperature_cooling_air",
                        archetype.profile_setpoint_temperature_cooling_air,
                    ),
                ])

            if site.properties and site.properties.stebbs:
                stebbs = site.properties.stebbs
                ten_minute_profiles.extend([
                    ("stebbs.profile_flow_hot_water", stebbs.profile_flow_hot_water),
                    ("stebbs.profile_appliance", stebbs.profile_appliance),
                ])

            for profile_name, profile in ten_minute_profiles:
                if profile is None:
                    continue

                for day_type in ("working_day", "holiday"):
                    day_profile = (
                        profile.get(day_type)
                        if isinstance(profile, dict)
                        else getattr(profile, day_type, None)
                    )
                    if day_profile is None:
                        continue

                    if not isinstance(day_profile, dict):
                        errors.append(
                            f"{site_name}: {profile_name}.{day_type} must be a mapping "
                            f"keyed by steps '1'..'144', got {type(day_profile).__name__}."
                        )
                        continue

                    try:
                        normalised = normalise_ten_minute_profile_mapping(day_profile)
                    except ValueError as exc:
                        errors.append(
                            f"{site_name}: {profile_name}.{day_type}: {exc}"
                        )
                        continue

                    if (
                        normalised != day_profile
                        or list(normalised.keys()) != list(day_profile.keys())
                    ):
                        if isinstance(profile, dict):
                            profile[day_type] = normalised
                        else:
                            setattr(profile, day_type, normalised)

            if errors:
                raise ValueError("\n".join(errors))

        return self

    @model_validator(mode="after")
    def validate_dls_parameters(self) -> "SUEWSConfig":
        """
        Validate daylight saving time (DLS) parameters across all sites.

        This validator performs the following checks for each site:

        1. Consistency: Ensures that both `startdls` and `enddls` are either set or both None.
           Raises an error if only one is set.

        2. Leap year validation: Checks that the day-of-year (DOY) values for `startdls` and `enddls`
           do not exceed 365 for non-leap years or 366 for leap years. Raises an error if invalid.

        3. Informational comparison: If latitude, longitude, and simulation year are available,
           compares user-provided DLS values with those calculated for the site's location and year.
           Adds informational messages if they differ.

        These checks help ensure correct DLS configuration, especially when running Phase C
        standalone or loading YAML directly via `SUEWSConfig.from_yaml()`.

        Returns
        -------
        SUEWSConfig
            The validated SUEWSConfig instance.

        Raises
        ------
        ValueError
            If DLS parameters are inconsistent or out of valid range for the simulation year.

        Notes
        -----
        - Leap year is determined from `model.control.start_time`.
        - Informational messages are added to the validation summary if user values differ from calculated values.
        """
        # Initialize validation summary if not already present
        if not hasattr(self, "_validation_summary"):
            self._validation_summary = {
                "total_warnings": 0,
                "sites_with_issues": [],
                "issue_types": set(),
                "yaml_path": getattr(self, "_yaml_path", None),
                "detailed_messages": [],
                "info_messages": [],
            }

        # Get simulation year from model.control.start_time
        try:
            year = int(str(self.model.control.start_time)[:4])
        except (AttributeError, ValueError, IndexError):
            year = None  # Cannot determine year, skip leap year check

        is_leap = calendar.isleap(year) if year else None
        max_doy = 366 if (is_leap or year is None) else 365

        errors = []

        for site_index, site in enumerate(self.sites):
            # Get site name (Site class has name field with default "test site")
            site_name = getattr(site, "name", f"Site {site_index + 1}")

            if not (site.properties and site.properties.anthropogenic_emissions):
                continue

            anthro = site.properties.anthropogenic_emissions

            # Extract values (handle RefValue wrapper)
            startdls_val = (
                anthro.startdls.value
                if hasattr(anthro.startdls, "value")
                else anthro.startdls
            )
            enddls_val = (
                anthro.enddls.value
                if hasattr(anthro.enddls, "value")
                else anthro.enddls
            )

            # 1. Consistency check + 2. Leap year refinement via shared kernel
            from ..validation.rules.hard_invariants import check_dls_doy_pair
            from .human_activity import coerce_integer_doy_scalar

            dls_violations, half_configured, _, _ = check_dls_doy_pair(
                startdls_val,
                enddls_val,
                model_year=year,
                site_name=site_name,
                coerce_doy=coerce_integer_doy_scalar,
            )
            if half_configured:
                errors.append(
                    f"{site_name}: startdls and enddls must both be set or both be None. "
                    "Cannot have only one parameter set."
                )
                continue  # Skip other checks if inconsistent

            # If both None, skip remaining checks
            if startdls_val is None and enddls_val is None:
                continue

            errors.extend(v.message for v in dls_violations)

            # 3. Compare user values with calculated DLS values (informational only)
            # Get latitude and longitude for DLS calculation
            try:
                lat_val = (
                    site.properties.lat.value
                    if hasattr(site.properties.lat, "value")
                    else site.properties.lat
                )
                lng_val = (
                    site.properties.lng.value
                    if hasattr(site.properties.lng, "value")
                    else site.properties.lng
                )

                if lat_val is not None and lng_val is not None and year:
                    # Import DLSCheck dynamically to avoid circular imports
                    from ..validation.core.yaml_helpers import (
                        DLSCheck,
                        resolve_dst_schedule,
                    )

                    # Calculate what DLS values should be
                    dls = DLSCheck(lat=lat_val, lng=lng_val, year=year)
                    schedule = resolve_dst_schedule(dls)
                    calculated_start = schedule.start
                    calculated_end = schedule.end

                    if schedule.has_multiple_periods:
                        info_msg = (
                            f"{site_name}: Cannot compare DLS values automatically "
                            f"because {schedule.describe_multiple_periods(year)}, which "
                            "cannot be represented by a single startdls/enddls pair."
                        )
                        self._validation_summary["detailed_messages"].append(info_msg)
                        self._validation_summary["info_messages"].append(info_msg)
                    elif schedule.has_non_hourly_dst:
                        info_msg = (
                            f"{site_name}: Cannot compare DLS values automatically "
                            f"because {schedule.describe_non_hourly_dst(year)}, whereas "
                            "SUEWS startdls/enddls assumes a 1-hour DST shift."
                        )
                        self._validation_summary["detailed_messages"].append(info_msg)
                        self._validation_summary["info_messages"].append(info_msg)
                    elif calculated_start and calculated_end:
                        # Compare user values with calculated values
                        # Create separate messages for each parameter

                        if calculated_start != startdls_val:
                            info_msg = (
                                f"startdls for site {site_name}: DLS values differ from calculated "
                                f"values based on your location (lat={lat_val:.2f}, lng={lng_val:.2f}). "
                                f"Check your value ({int(startdls_val)}) against the calculated one "
                                f"({int(calculated_start)}). You might need to change your startdls."
                            )
                            self._validation_summary["detailed_messages"].append(
                                info_msg
                            )
                            self._validation_summary["info_messages"].append(info_msg)

                        if calculated_end != enddls_val:
                            info_msg = (
                                f"enddls for site {site_name}: DLS values differ from calculated "
                                f"values based on your location (lat={lat_val:.2f}, lng={lng_val:.2f}). "
                                f"Check your value ({int(enddls_val)}) against the calculated one "
                                f"({int(calculated_end)}). You might need to change your enddls."
                            )
                            self._validation_summary["detailed_messages"].append(
                                info_msg
                            )
                            self._validation_summary["info_messages"].append(info_msg)
                elif lat_val is not None and lng_val is not None:
                    info_msg = (
                        f"{site_name}: Cannot compare DLS values because simulation year "
                        f"is not specified. Consider setting model.control.start_time."
                    )
                    self._validation_summary["info_messages"].append(info_msg)

            except (AttributeError, TypeError, ImportError):
                # Cannot calculate DLS, skip comparison
                pass

        # Raise errors if any
        if errors:
            raise ValueError("\n".join(errors))

        return self

    @classmethod
    def _validate_raw_mapping(cls, config_data: dict) -> "SUEWSConfig":
        """Validate user-controlled config subtrees with strict extra keys."""
        config_data = cls._prepare_radiation_memory_input(config_data)
        config_data = cls._prepare_continuation_state_input(config_data)
        prepared = config_data
        line_errors = []

        raw_model = prepared.get("model")
        if isinstance(raw_model, Mapping):
            with cls._scheme_validation_context(
                **cls._resolve_scheme_context_kwargs(prepared)
            ):
                try:
                    prepared["model"] = Model.model_validate(
                        raw_model, extra="forbid"
                    )
                except ValidationError as error:
                    line_errors.extend(_prefixed_line_errors(error, ("model",)))

        raw_sites = prepared.get("sites")
        if isinstance(raw_sites, Iterable) and not isinstance(
            raw_sites, (str, bytes, Mapping)
        ):
            with cls._scheme_validation_context(
                **cls._resolve_scheme_context_kwargs(prepared)
            ):
                validated_sites = []
                for index, raw_site in enumerate(raw_sites):
                    if isinstance(raw_site, Mapping):
                        try:
                            raw_site = Site.model_validate(
                                raw_site, extra="forbid"
                            )
                        except ValidationError as error:
                            line_errors.extend(
                                _prefixed_line_errors(error, ("sites", index))
                            )
                    validated_sites.append(raw_site)
                prepared["sites"] = validated_sites

        if line_errors:
            raise ValidationError.from_exception_data("SUEWSConfig", line_errors)

        return cls(**prepared)

    @classmethod
    def _transform_validation_error(
        cls,
        error: ValidationError,
        config_data: dict,
        *,
        had_signature: bool = True,
    ) -> ValidationError:
        """Transform Pydantic validation errors to label sites by GRIDID.

        Uses structured error data to avoid string replacement collisions, and
        formats locations as ``sites[gridiv=...]`` so a GRIDID such as 1 is not
        mistaken for a second list item.

        `had_signature` carries whether the source YAML actually shipped a
        `schema_version` field. It is forwarded to `_drift_hint` so unsigned
        YAMLs get a hint that asks for `-f/--from <release-tag>` rather
        than a bare `suews-convert` invocation that the CLI would reject.
        """

        # Extract GRIDID mapping from sites
        sites = config_data.get("sites", [])
        if not isinstance(sites, list):
            sites = []
        site_gridid_map = {}
        for idx, site in enumerate(sites):
            if isinstance(site, dict):
                gridiv = site.get("gridiv")
                if isinstance(gridiv, dict) and "value" in gridiv:
                    site_gridid_map[idx] = gridiv["value"]
                elif gridiv is not None:
                    site_gridid_map[idx] = gridiv
                else:
                    site_gridid_map[idx] = idx  # Fallback to index
            else:
                site_gridid_map[idx] = idx  # Fallback to index

        # Process structured errors (not string manipulation!)
        modified_errors = []
        for err in error.errors():
            err_copy = err.copy()
            modified_errors.append(err_copy)

        # Format into readable message
        error_lines = [
            f"{error.error_count()} validation error{'s' if error.error_count() > 1 else ''} for SUEWSConfig"
        ]

        for err in modified_errors:
            loc_str = cls._format_validation_loc(err["loc"], site_gridid_map)
            error_lines.append(loc_str)
            message = err["msg"]
            if err.get("type") == "extra_forbidden" and err.get("loc"):
                moved = _moved_input_location(err["loc"])
                suggestion = _legacy_yaml_key_suggestion(err["loc"][-1])
                if moved is not None:
                    message += f"; {moved}"
                elif suggestion is not None:
                    message += f"; legacy field was renamed to '{suggestion}'"
            error_lines.append(f"  {message} [type={err['type']}]")
            if "url" in err:
                error_lines.append(f"    For further information visit {err['url']}")

        # If any key failed with `extra_forbidden`, the error is very likely
        # YAML schema drift (a field from an older release that has been
        # removed, renamed, or moved). Append the drift hint so users know
        # where to look. `extra_forbidden` at the SUEWSConfig root is not
        # possible (it uses `extra="allow"`), but nested models (e.g.
        # SiteProperties, RefValue, and others) do enforce `extra="forbid"`
        # and surface the smell when a drifted YAML reaches them.
        has_extra_forbidden = any(
            err.get("type") == "extra_forbidden" for err in modified_errors
        )
        if has_extra_forbidden:
            error_lines.append("")
            error_lines.append(
                cls._drift_hint(
                    config_data, had_signature=had_signature, unknown_fields=True
                )
            )

        error_msg = "\n".join(error_lines)
        raise ValueError(f"SUEWS Configuration Validation Error:\n{error_msg}")

    @staticmethod
    def _format_validation_loc(loc: tuple, site_gridid_map: dict) -> str:
        """Format a Pydantic error location with explicit site GRIDID labels."""
        parts = []
        index = 0
        while index < len(loc):
            item = loc[index]
            if (
                item == "sites"
                and index + 1 < len(loc)
                and isinstance(loc[index + 1], int)
            ):
                site_idx = loc[index + 1]
                if site_idx in site_gridid_map:
                    parts.append(f"sites[gridiv={site_gridid_map[site_idx]}]")
                else:
                    parts.append(f"sites[{site_idx}]")
                index += 2
                continue
            parts.append(str(item))
            index += 1
        return ".".join(parts)

    @classmethod
    def _drift_hint(
        cls,
        config_data: dict,
        *,
        had_signature: bool = True,
        unknown_fields: bool = False,
    ) -> str:
        """Build the actionable hint shown when YAML schema drift is suspected.

        Returns a multi-line string naming the detected schema version (or
        noting its absence), the current schema version, and the
        `suews-convert` command the user should run. Kept in one place so
        the loader's `TypeError`/`AttributeError` path and the
        `extra_forbidden` branch in `_transform_validation_error` agree.

        When `had_signature` is False the YAML predates schema versioning,
        so the recommended command includes an explicit `-f/--from-ver` flag
        (the CLI rejects unsigned YAMLs without one). This avoids the
        self-contradictory hint that pointed users at a command that could
        not work.
        """
        from ..configuration import CURRENT_SCHEMA_VERSION
        from ..configuration.migration import SchemaMigrator

        # Validation replaces subtrees in place; read the user's raw mapping.
        raw = config_data.get("_yaml_raw", config_data)
        soil_conflicts = _soil_contract_conflicts(raw)

        if had_signature:
            # A file converted in memory on load names the label it was written with.
            detected = config_data.get("_source_schema_version")
            if detected is None:
                try:
                    detected = SchemaMigrator().auto_detect_version(config_data)
                except Exception:  # noqa: BLE001 - detection is best-effort
                    detected = "unspecified"
            converted_from = config_data.get("_source_schema_version")
            if unknown_fields and not soil_conflicts and converted_from is not None:
                # The file was already converted on load; converting it again
                # writes the same keys, so the hint is to remove or rename them.
                return (
                    f"The file is labelled {converted_from} and was converted in "
                    f"memory to {CURRENT_SCHEMA_VERSION}; the field(s) named above "
                    "are not part of the current schema, and converting the file "
                    "again keeps them. Earlier releases ignored unknown keys "
                    "without a word. Remove them, or rename them to a current "
                    "field; see the configuration reference at "
                    "https://docs.suews.io/stable/inputs/yaml/index.html"
                )
            if (
                unknown_fields
                and not soil_conflicts
                and str(detected) == CURRENT_SCHEMA_VERSION
            ):
                # Converting a current-schema YAML changes nothing; the named
                # fields are simply not accepted at that location.
                return (
                    f"The YAML already declares the current schema version "
                    f"({CURRENT_SCHEMA_VERSION}), so this is not schema drift: the "
                    "field(s) named above are not accepted at that location. Remove "
                    "or move them; see the configuration reference at "
                    "https://docs.suews.io/stable/inputs/yaml/index.html"
                )
            detected_line = f"  Detected schema version: {detected}\n"
            upgrade_cmd = "suews-convert -i <old.yml> -o <new.yml>"
        else:
            detected_line = (
                "  No schema_version field in YAML "
                "(predates schema versioning).\n"
            )
            upgrade_cmd = "suews-convert -i <old.yml> -o <new.yml> -f <release-tag>"

        if soil_conflicts:
            # The coordinated converter refuses a mix too; name what to remove.
            upgrade_cmd = _soil_contract_conflict_message(soil_conflicts) + (
                " (add -f <release-tag> to the conversion)" if not had_signature else ""
            )
        elif _uses_legacy_observed_soil(raw):
            # A YAML-only upgrade refuses observed soil moisture; the YAML and
            # its xsmd forcing must be converted together.
            from ...util._forcing import SOIL_CONVERT_HINT

            upgrade_cmd = (
                "this YAML uses legacy observed soil moisture. "
                + SOIL_CONVERT_HINT
                + (" (add -f <release-tag>)" if not had_signature else "")
            )

        return (
            "This usually means the YAML was produced by an older supy release "
            "and no longer matches the current schema.\n"
            f"{detected_line}"
            f"  Current schema version:  {CURRENT_SCHEMA_VERSION}\n"
            f"  Try: {upgrade_cmd}\n"
            "  (see https://github.com/UMEP-dev/SUEWS/issues/1304)\n"
            "  Or share the YAML on the community forum for migration guidance."
        )

    @classmethod
    def _build_drift_error(
        cls,
        exc: Exception,
        config_data: dict,
        *,
        had_signature: bool = True,
    ) -> ValueError:
        """Wrap a raw `TypeError`/`AttributeError` from validation with drift context.

        Pydantic union validation can raise low-level Python exceptions when a
        dict with drifted keys reaches a model whose `__init__` rejects them.
        The bare traceback is opaque, so we re-raise as a `ValueError` that
        names the detected/current schema versions and points at the upgrade
        tool. `had_signature` is forwarded to `_drift_hint`.
        """
        original = f"{type(exc).__name__}: {exc}"
        hint = cls._drift_hint(config_data, had_signature=had_signature)
        return ValueError(
            "SUEWS Configuration Validation Error (suspected schema drift):\n"
            f"  {original}\n\n"
            f"{hint}"
        )

    @classmethod
    def from_yaml(
        cls,
        path: str,
        use_conditional_validation: bool = True,
        strict: bool = True,
        auto_generate_annotated: bool = False,
    ) -> "SUEWSConfig":
        """Initialise SUEWSConfig from a YAML file with conditional validation.

        .. deprecated:: 2026.6
            Passing ``strict=False`` is deprecated and ignored; strict Pydantic
            validation always applies and the ``strict`` parameter will be
            removed in a future release. Omit ``strict`` (or pass
            ``strict=True``) for validated loading, or pass
            ``use_conditional_validation=False`` when unchecked construction is
            explicitly required.

        Parameters
        ----------
        path : str
            Path to the YAML configuration file.
        use_conditional_validation : bool, default True
            Whether to run full Pydantic and conditional validation.
        strict : bool, default True
            Deprecated compatibility parameter. ``strict=False`` emits a
            ``DeprecationWarning`` and is ignored; strict validation always
            applies when ``use_conditional_validation=True``.
        auto_generate_annotated : bool, default False
            If True, automatically write an annotated YAML file when validation
            issues are found.

        Returns
        -------
        SUEWSConfig
            Validated instance of SUEWSConfig initialised from YAML.
        """
        if not strict:
            _warn_deprecated_strict_false("SUEWSConfig.from_yaml", stacklevel=3)

        with open(path, "r", encoding="utf-8") as file:
            config_data = load_user_yaml(file)

        return cls._from_dict_impl(
            config_data,
            use_conditional_validation=use_conditional_validation,
            auto_generate_annotated=auto_generate_annotated,
            yaml_path=path,
            _caller_stacklevel=4,
        )

    @classmethod
    def _prepare_raw_input(
        cls,
        config_data: dict,
        *,
        yaml_path: Optional[str] = None,
        auto_generate_annotated: bool = False,
        _entry_prepared: bool = False,
    ) -> tuple:
        """Copy a raw YAML mapping and add the loader's bookkeeping keys.

        Shared by ``from_dict`` and any caller that must validate exactly as
        the loader does (the soil-observation converter): the ``_yaml_raw``
        snapshot gates the site-completeness checks, so validating a mapping
        without it silently skips them. Internal callers set ``_entry_prepared``
        only after entry scanning and conversion; model validation still runs.
        Returns the prepared copy and whether
        the input declared ``schema_version``.
        """
        # Work on a copy so the caller's dict is never mutated. An older
        # label is converted first, whichever route the mapping came by.
        config_data = detached_copy(config_data)
        if _entry_prepared:
            # Conversion deliberately leaves an older label on malformed sites.
            # Let Pydantic report the original list_type error in that case.
            sites = config_data.get("sites")
            if sites is None or isinstance(sites, list):
                _check_snapshot_label(config_data.get("schema_version"))
        else:
            config_data = _mapping_to_current_schema(
                config_data,
                None if yaml_path is None else str(yaml_path),
            )
        config_data = cls._prepare_radiation_memory_input(config_data)
        config_data = cls._prepare_continuation_state_input(config_data)

        # Snapshot the raw user input so site-level completeness checks can
        # distinguish user-declared surfaces from pydantic-factory defaults
        # (gh#1333 follow-up). Deep-copied so later mutations of
        # ``config_data`` do not bleed into the validator's view.
        yaml_raw_snapshot = copy_admitted_data(config_data)

        # Store source path (if any) in config data for later use
        if yaml_path is not None:
            config_data["_yaml_path"] = yaml_path
        config_data["_auto_generate_annotated"] = auto_generate_annotated
        config_data["_yaml_raw"] = yaml_raw_snapshot

        # Log schema version information if present
        from ..configuration import CURRENT_SCHEMA_VERSION, get_schema_compatibility_message

        # Remember whether the source YAML carried a schema_version field so the
        # drift-hint builder does not report the default-stamped CURRENT_SCHEMA_VERSION
        # as "detected". Unsigned YAMLs need a hint that asks for -f/--from-ver.
        had_signature = "schema_version" in config_data

        if had_signature:
            # A re-validation at export repeats a load that was already logged.
            if not exit_gate.REVALIDATING.get():
                logger_supy.info(
                    f"Loading config with schema version: {config_data['schema_version']}"
                )
                # Check compatibility and log any concerns
                message = get_schema_compatibility_message(
                    config_data["schema_version"]
                )
                if message:
                    logger_supy.info(message)
        else:
            logger_supy.debug(
                f"No schema version specified, assuming current ({CURRENT_SCHEMA_VERSION})"
            )
            # Set default schema version
            config_data["schema_version"] = CURRENT_SCHEMA_VERSION

        return config_data, had_signature

    @classmethod
    def from_dict(
        cls,
        config_data: dict,
        use_conditional_validation: bool = True,
        strict: bool = True,
        auto_generate_annotated: bool = False,
        yaml_path: Optional[str] = None,
    ) -> "SUEWSConfig":
        """Initialise SUEWSConfig from a configuration dict with validation.

        This is the single validated construction path for dict input
        (gh#1530); ``from_yaml`` delegates to the same shared loader after
        reading the file.

        .. deprecated:: 2026.6
            Passing ``strict=False`` is deprecated and ignored; strict Pydantic
            validation always applies and the ``strict`` parameter will be
            removed in a future release. Omit ``strict`` (or pass
            ``strict=True``) for validated loading, or pass
            ``use_conditional_validation=False`` when unchecked construction is
            explicitly required.

        Parameters
        ----------
        config_data : dict
            Configuration data, YAML-shaped.
        use_conditional_validation : bool, default True
            Whether to run full Pydantic and conditional validation.
        strict : bool, default True
            Deprecated compatibility parameter. ``strict=False`` emits a
            ``DeprecationWarning`` and is ignored; strict validation always
            applies when ``use_conditional_validation=True``.
        auto_generate_annotated : bool, default False
            If True, automatically write an annotated YAML file when validation
            issues are found.
        yaml_path : str, optional
            Source YAML path, when loaded from a file.

        Returns
        -------
        SUEWSConfig
            Validated instance of SUEWSConfig.
        """
        if not strict:
            _warn_deprecated_strict_false("SUEWSConfig.from_dict", stacklevel=3)

        return cls._from_dict_impl(
            config_data,
            use_conditional_validation=use_conditional_validation,
            auto_generate_annotated=auto_generate_annotated,
            yaml_path=yaml_path,
            _caller_stacklevel=4,
        )

    @classmethod
    def _from_dict_impl(
        cls,
        config_data: dict,
        *,
        use_conditional_validation: bool = True,
        auto_generate_annotated: bool = False,
        yaml_path: str | None = None,
        _caller_stacklevel: int = 3,
        _entry_prepared: bool = False,
    ) -> "SUEWSConfig":
        """Shared validated dict loader backing ``from_dict`` and ``from_yaml``."""
        config_data, had_signature = cls._prepare_raw_input(
            config_data,
            yaml_path=yaml_path,
            auto_generate_annotated=auto_generate_annotated,
            _entry_prepared=_entry_prepared,
        )

        if use_conditional_validation:
            logger_supy.debug(
                "Running comprehensive Pydantic validation with conditional checks."
            )
            try:
                # Root ``extra="allow"`` is reserved for the bookkeeping keys
                # above; the shared raw-mapping path enforces strictness below.
                config = cls._validate_raw_mapping(config_data)
            except ValidationError as e:
                # Transform Pydantic validation error messages to use GRIDID instead of array indices
                transformed_error = cls._transform_validation_error(
                    e, config_data, had_signature=had_signature
                )
                raise transformed_error
            except (TypeError, AttributeError) as e:
                # Raw Python exceptions (e.g. TypeError from a custom __init__ or
                # AttributeError from an unexpected attribute access) can escape
                # Pydantic's union validation when the YAML has drifted. Wrap
                # them with actionable schema-drift context (gh#1303).
                raise cls._build_drift_error(
                    e, config_data, had_signature=had_signature
                ) from e
            _warn_anthropogenic_heat_defaults(
                config,
                getattr(config, "_yaml_raw", None),
                stacklevel=_caller_stacklevel,
            )
            return config
        else:
            # Optional checks may be bypassed, but observed soil geometry and
            # capacity remain mandatory. Parse only this scientific boundary;
            # preserve the established unchecked semantics for unrelated fields.
            raw_physics = config_data.get("model", {}).get("physics", {})
            soil_keys = spellings_of("ModelPhysics", "soil_moisture")
            soil_physics = ModelPhysics.model_validate({
                key: raw_physics[key] for key in soil_keys if key in raw_physics
            })
            if int(_unwrap_value(soil_physics.soil_moisture)) == 1:
                soil_sites = []
                for raw_site in config_data.get("sites", []):
                    props = raw_site.get("properties", {})
                    obs = props.get("soil_observation")
                    properties = SiteProperties.model_construct(
                        soil_observation=SoilObservationConfig.model_validate(obs) if obs is not None else None,
                        land_cover=LandCover.model_validate(props.get("land_cover", {})),
                    )
                    soil_sites.append(Site.model_construct(properties=properties))
                probe = cls.model_construct(
                    model=Model.model_construct(physics=soil_physics), sites=soil_sites,
                )
                probe._validate_soil_observation()
            logger_supy.info("Optional validation disabled; mandatory soil observation checks retained.")
            return cls.model_construct(**config_data)

    def create_multi_index_columns(self, columns_file: str) -> pd.MultiIndex:
        """Create MultiIndex from df_state_columns.txt"""
        with open(columns_file, "r", encoding="utf-8") as f:
            lines = f.readlines()

        tuples = []
        for line in lines:
            col_name, indices = line.strip().split(",", 1)
            str_indices = f"{indices}" if indices != "0" else "0"
            tuples.append((col_name, str_indices))

        return pd.MultiIndex.from_tuples(tuples)

    def to_df_state(
        self, use_conditional_validation: bool = False, strict: bool = False
    ) -> pd.DataFrame:
        """Convert config to DataFrame state format with optional conditional validation.

        Args:
            use_conditional_validation (bool): Whether to run conditional validation before conversion.
                Defaults to False since validation module is not loaded by default.
            strict (bool): If True, fail on validation errors; if False, warn and continue

        Returns:
            pd.DataFrame: DataFrame containing SUEWS configuration state
        """
        self.validate_for_serialisation()
        if use_conditional_validation and _validation_available:
            # Pre-validate configuration before conversion
            config_data = self.model_dump()
            try:
                enhanced_to_df_state_validation(config_data, strict=strict)
            except ValueError:
                if strict:
                    raise
                # Continue with warnings already issued
        elif use_conditional_validation and not _validation_available:
            warnings.warn(
                "Conditional validation requested but validation module not available. "
                "Proceeding without additional validation checks.",
                ConditionalValidationWarning,
                stacklevel=2,
            )

        # Proceed with DataFrame conversion under full scheme-activation context
        phys = getattr(self.model, "physics", None)
        stebbs_code = resolve_stebbs_method_code(phys)
        stebbs_phys = getattr(phys, "stebbs", None) if phys is not None else None
        setpoint_raw = (
            _unwrap_value(getattr(stebbs_phys, "setpoint", None))
            if stebbs_phys is not None
            else None
        )
        setpoint_profile_active = (
            stebbs_code is None or stebbs_code != 0
        ) and setpoint_raw in (SetpointMethod.SCHEDULED, SetpointMethod.SCHEDULED.value)
        try:
            with (
                storage_heat_code_context(resolve_storage_heat_code(phys)),
                type(self)._scheme_validation_context(
                    **type(self)._resolve_scheme_context_kwargs(
                        self, stebbs_setpoint_profile_active=setpoint_profile_active
                    )
                ),
            ):
                grid_ids = []
                site_col_dicts = []
                for site in self.sites:
                    grid_id = site.gridiv
                    grid_ids.append(grid_id)
                    site_cols = site._to_df_state_cols(grid_id)
                    model_cols = self.model._to_df_state_cols(grid_id)
                    merge_df_state_cols(site_cols, model_cols)
                    site_cols[("config", "0")] = self.name
                    site_cols[("description", "0")] = self.description
                    site_col_dicts.append(site_cols)

                if not site_col_dicts:
                    df = pd.concat([], axis=0)
                elif len(site_col_dicts) == 1:
                    df = df_from_cols(
                        site_col_dicts[0], index=pd.Index(grid_ids, name="grid")
                    )
                else:
                    ordered_cols: list = []
                    seen_cols: set = set()
                    for sc in site_col_dicts:
                        for k in sc:
                            if k not in seen_cols:
                                seen_cols.add(k)
                                ordered_cols.append(k)
                    combined = {
                        k: [sc.get(k, np.nan) for sc in site_col_dicts]
                        for k in ordered_cols
                    }
                    df = df_from_cols(combined, index=pd.Index(grid_ids, name="grid"))
        except Exception as e:
            if use_conditional_validation and not strict:
                warnings.warn(
                    f"Error during to_df_state conversion: {e}. This may be due to invalid parameters for disabled methods."
                )
                raise
            else:
                raise

        # # Fix level=1 columns sorted alphabetically not numerically (i.e. 10 < 2)
        # # Filter columns based on level=0 criteria
        # level_0_counts = df.columns.get_level_values(0).value_counts()
        # columns_to_sort = [col for col in df.columns if level_0_counts[col[0]] >= 10]

        # # Sort the filtered columns numericallyí
        # def sort_key(col):
        #     try:
        #         return (col[0], ast.literal_eval(col[1]))
        #     except ValueError:
        #         return (col[0], col[1])

        # sorted_columns = sorted(columns_to_sort, key=sort_key)

        # # Combine the sorted columns with the remaining columns
        # remaining_columns = [col for col in df.columns if col not in columns_to_sort]
        # final_columns = remaining_columns + sorted_columns

        # # Reindex the DataFrame using the final column order
        # df = df.reindex(columns=pd.MultiIndex.from_tuples(final_columns))

        # # set index name
        # df.index.set_names("grid", inplace=True)

        # Custom sorting function for level=1 columns
        def parse_level_1(value):
            """Parse level=1 column values into sortable tuples."""
            if value.startswith("(") and value.endswith(")"):
                # Remove parentheses and split by comma
                parts = value[1:-1].split(",")
                # Convert to integers, ignoring empty strings
                return tuple(int(part) for part in parts if part)
            try:
                # Try converting to an integer for single values like "x"
                return (int(value),)
            except ValueError:
                # Fallback for non-numeric values
                return (value,)

        # Extract MultiIndex levels as a list of tuples
        columns = list(df.columns)

        # Sort the columns using the custom function
        sorted_columns = sorted(
            columns, key=lambda col: (col[0], parse_level_1(col[1]))
        )

        # Re-create the MultiIndex with the sorted columns
        sorted_multi_index = pd.MultiIndex.from_tuples(sorted_columns)

        # Reindex the DataFrame with the sorted MultiIndex to preserve values
        df = df.reindex(columns=sorted_multi_index)

        # set column names
        df.columns.set_names(["var", "ind_dim"], inplace=True)
        df.index.name = "grid"



        return df

    @classmethod
    def from_df_state(cls, df: pd.DataFrame) -> "SUEWSConfig":
        """Create config from DataFrame state format.

        Args:
            df (pd.DataFrame): DataFrame containing SUEWS configuration state.

        Returns:
            SUEWSConfig: Instance of SUEWSConfig reconstructed from DataFrame.
        """
        # Initialize with default values
        config = cls()
        # The legacy assembly below accepts raw values that cross-field
        # validators would refuse (``suews convert`` writes them out for
        # validation to report), so exports do not re-validate it.
        exit_gate.set_admission(config, exit_gate.ADMISSION_LEGACY_DF_STATE)

        # Get grid IDs from DataFrame index
        grid_ids = df.index.tolist()

        # Reconstruct model first so scheme-gated site parameter validators
        # (such as modelled irrigation ie_start/ie_end) see resolved physics.
        model = Model.from_df_state(df, grid_ids[0])
        _assign_trusted(config, "model", model)

        stebbs_code = resolve_stebbs_method_code(model.physics)
        stebbs_phys_df = getattr(model.physics, "stebbs", None)
        setpoint_raw_df = (
            _unwrap_value(getattr(stebbs_phys_df, "setpoint", None))
            if stebbs_phys_df is not None
            else None
        )
        stebbs_setpoint_active = (
            stebbs_code is None or stebbs_code != 0
        ) and setpoint_raw_df in (
            SetpointMethod.SCHEDULED,
            SetpointMethod.SCHEDULED.value,
        )
        # The land-cover thermal_layers read back a NaN as null only for the
        # fields the resolved storage_heat leaves unread, as the export wrote it.
        with (
            storage_heat_code_context(resolve_storage_heat_code(model.physics)),
            cls._scheme_validation_context(
                **cls._resolve_scheme_context_kwargs(
                    config, stebbs_setpoint_profile_active=stebbs_setpoint_active
                )
            ),
        ):
            # Create list of sites
            sites = []
            for grid_id in grid_ids:
                # Create site instance
                site = Site(gridiv=grid_id)

                # Set site properties
                site_properties = SiteProperties.from_df_state(df, grid_id)
                _assign_trusted(site, "properties", site_properties)

                # Set initial states
                initial_states = InitialStates.from_df_state(df, grid_id)
                _assign_trusted(site, "initial_states", initial_states)

                sites.append(site)

        # Update config with reconstructed data
        _assign_trusted(config, "sites", sites)
        config._rebind_irrigation_owner_refs()

        # Set name and description, using defaults if columns don't exist
        if ("config", "0") in df.columns:
            _assign_trusted(config, "name", df.loc[grid_ids[0], ("config", "0")])
        elif "config" in df.columns:
            _assign_trusted(config, "name", df["config"].iloc[0])
        else:
            _assign_trusted(config, "name", "Converted from legacy format")

        if ("description", "0") in df.columns:
            _assign_trusted(config, "description", df.loc[grid_ids[0], ("description", "0")])
        elif "description" in df.columns:
            _assign_trusted(config, "description", df["description"].iloc[0])
        else:
            _assign_trusted(
                config,
                "description",
                "Configuration converted from legacy SUEWS table format",
            )

        return config

    def to_yaml(
        self, path: str = "./config-suews.yml", include_internal: bool = True
    ):
        """Convert config to YAML format.

        Parameters
        ----------
        path : str
            Output YAML file path. Missing parent directories are created.
        include_internal : bool
            If True, preserve internal-only fields for lossless round-tripping.
            Set to False to produce a clean user-facing YAML export.
        """
        # Enforce 24-hour and 10-minute profile key normalisation and rejection
        # before dumping so post-construction mutations cannot bypass validation
        # on ordinary YAML export (mirroring config_to_engine_yaml()).
        if isinstance(self.sites, list) and all(
            isinstance(site, Site) for site in self.sites
        ):
            self.validate_hourly_profile_hours()
            self.validate_ten_minute_profile_keys()
            if not isinstance(self.model, dict):
                self.validate_stebbs_parameters()
                self.validate_scheme_gated_parameters()
                self.validate_building_layers()
                if self._needs_stebbs_validation():
                    stebbs_export_issues: list[str] = []
                    same_surface_checks = (
                        (
                            self._needs_same_albedo_wall_validation(),
                            self._validate_same_albedo_wall,
                        ),
                        (
                            self._needs_same_albedo_roof_validation(),
                            self._validate_same_albedo_roof,
                        ),
                        (
                            self._needs_same_emissivity_wall_validation(),
                            self._validate_same_emissivity_wall,
                        ),
                        (
                            self._needs_same_emissivity_roof_validation(),
                            self._validate_same_emissivity_roof,
                        ),
                    )
                    for idx, site in enumerate(self.sites):
                        stebbs_export_issues.extend(self._validate_stebbs(site, idx))
                        for needed, validator_fn in same_surface_checks:
                            if needed:
                                stebbs_export_issues.extend(validator_fn(site, idx))
                    if stebbs_export_issues:
                        raise ValueError("; ".join(stebbs_export_issues))

        self._validate_senescence_states()
        # Every site and sub-model is checked, whatever it holds now: a plain
        # mapping put in place of a validated ``Site`` is re-validated too.
        # A configuration built without validation is skipped by its admission.
        self.revalidate()
        # Use mode='json' to serialize enums as their values. round_trip
        # leaves out computed fields (stebbs.deep_soil_temperature): they are
        # derived, so a stale copy in the YAML would fail the next load once
        # its source changed (gh#2001).
        config_dict = self.model_dump(exclude_none=True, mode="json", round_trip=True)

        # An explicit null forcing file means "forcing supplied at runtime"
        # (gh#1722). exclude_none would drop it, and reloading would then
        # fall back to the 'forcing.txt' default, so write it back.
        # A config loaded without validation holds plain dicts, not models.
        node = self.model
        for key in ("control", "forcing"):
            node = node.get(key) if isinstance(node, dict) else getattr(node, key, None)
        file_entry = (
            node.get("file", "") if isinstance(node, dict) else getattr(node, "file", "")
        )
        if node is not None and file_entry is None:
            forcing_dict = (
                config_dict.setdefault("model", {})
                .setdefault("control", {})
                .setdefault("forcing", {})
            )
            forcing_dict["file"] = None

        # Preserve explicit scheme-gated nulls on inactive snow/soil/STEBBS fields so
        # YAML round-tripping does not silently reinstate usable defaults (#2363).
        def _null_ref_yaml_entry(ref_val: RefValue) -> dict[str, Any]:
            entry: dict[str, Any] = {"value": None}
            if ref_val.ref is not None:
                entry["ref"] = ref_val.ref.model_dump(mode="json", exclude_none=True)
            return entry

        phys_obj = getattr(self.model, "physics", None) if not isinstance(self.model, dict) else None
        stebbs_method_for_yaml = (
            resolve_stebbs_method_code(phys_obj) if phys_obj is not None else None
        )
        stebbs_inactive_for_yaml = stebbs_method_for_yaml == 0
        stebbs_phys_obj = getattr(phys_obj, "stebbs", None) if phys_obj is not None else None
        stebbs_setpoint_inactive_for_yaml = (
            stebbs_method_for_yaml in (1, 2)
            and isinstance(stebbs_phys_obj, StebbsPhysics)
            and _unwrap_value(getattr(stebbs_phys_obj, "setpoint", None))
            not in (SetpointMethod.SCHEDULED, SetpointMethod.SCHEDULED.value)
        )
        if isinstance(stebbs_phys_obj, StebbsPhysics):
            stebbs_phys_dict = (
                config_dict.setdefault("model", {})
                .setdefault("physics", {})
                .setdefault("stebbs", {})
            )
            nullable_switches = DEPRECATED_STEBBS_SWITCHES + (
                REQUIRED_STEBBS_SWITCHES if stebbs_inactive_for_yaml else ()
            )
            for switch_name in nullable_switches:
                raw = getattr(stebbs_phys_obj, switch_name, None)
                if raw is None:
                    stebbs_phys_dict[switch_name] = None
                elif isinstance(raw, RefValue) and raw.value is None:
                    stebbs_phys_dict[switch_name] = _null_ref_yaml_entry(raw)

        if isinstance(phys_obj, ModelPhysics):
            phys_dict = config_dict.setdefault("model", {}).setdefault("physics", {})
            for field_name in ModelPhysics._SCHEME_GATED_PHYSICS_FIELDS:
                if phys_obj._is_physics_field_active(field_name):
                    continue
                raw = getattr(phys_obj, field_name, None)
                if raw is None and field_name in phys_obj.model_fields_set:
                    phys_dict[field_name] = None
                elif isinstance(raw, RefValue) and raw.value is None:
                    phys_dict[field_name] = _null_ref_yaml_entry(raw)

        def _preserve_hourly_profile_nulls(
            parent_dict: dict[str, Any], field_name: str, prof: Any, was_set: bool
        ) -> None:
            if prof is None and was_set:
                parent_dict[field_name] = None
            elif isinstance(prof, (HourlyProfile, DayNightHourlyProfile)):
                if prof.working_day is None or prof.holiday is None:
                    p_dict = parent_dict.setdefault(field_name, {})
                    if prof.working_day is None:
                        p_dict["working_day"] = None
                    if prof.holiday is None:
                        p_dict["holiday"] = None

        sites_out = config_dict.get("sites")
        if (
            isinstance(self.sites, list)
            and isinstance(sites_out, list)
            and len(self.sites) == len(sites_out)
        ):
            for site_obj, site_dict in zip(self.sites, sites_out):
                if not isinstance(site_obj, Site) or not isinstance(site_dict, dict):
                    continue
                props_obj = getattr(site_obj, "properties", None)
                props_dict = site_dict.get("properties")
                if props_obj is not None and isinstance(props_dict, dict):
                    snow_obj = getattr(props_obj, "snow", None)
                    if snow_obj is None:
                        props_dict["snow"] = None
                    elif isinstance(snow_obj, SnowParams):
                        snow_dict = props_dict.setdefault("snow", {})
                        for field_name in SnowParams._SNOW_NON_OPTIONAL_SCALAR_FIELDS:
                            raw = getattr(snow_obj, field_name, None)
                            if raw is None:
                                snow_dict[field_name] = None
                            elif isinstance(raw, RefValue) and raw.value is None:
                                snow_dict[field_name] = _null_ref_yaml_entry(raw)
                        _preserve_hourly_profile_nulls(
                            snow_dict,
                            "snow_profile_24hr",
                            snow_obj.snow_profile_24hr,
                            "snow_profile_24hr" in snow_obj.model_fields_set,
                        )
                    soil_obs_obj = getattr(props_obj, "soil_observation", None)
                    if isinstance(soil_obs_obj, SoilObservationConfig):
                        soil_obs_dict = props_dict.setdefault("soil_observation", {})
                        for field_name in (
                            "layer_depth",
                            "layer_top",
                            "soil_not_rocks",
                        ):
                            raw = getattr(soil_obs_obj, field_name, None)
                            if raw is None:
                                soil_obs_dict[field_name] = None
                            elif isinstance(raw, RefValue) and raw.value is None:
                                soil_obs_dict[field_name] = _null_ref_yaml_entry(raw)

                    # Preserve explicit nulls on inactive scheme-gated site blocks & scalars (#2363)
                    for blk_name in ("spartacus", "vertical_layers"):
                        blk_obj = getattr(props_obj, blk_name, None)
                        if blk_obj is None and blk_name in props_obj.model_fields_set:
                            props_dict[blk_name] = None
                    sp_obj = getattr(props_obj, "spartacus", None)
                    if isinstance(sp_obj, SPARTACUSParams) and not sp_obj._is_spartacus_validation_active():
                        sp_dict = props_dict.setdefault("spartacus", {})
                        for field_name in (
                            *SPARTACUSParams._SPARTACUS_INT_FIELDS,
                            *SPARTACUSParams._SPARTACUS_FLOAT_FIELDS,
                        ):
                            raw = getattr(sp_obj, field_name, None)
                            if raw is None and field_name in sp_obj.model_fields_set:
                                sp_dict[field_name] = None
                            elif isinstance(raw, RefValue) and raw.value is None:
                                sp_dict[field_name] = _null_ref_yaml_entry(raw)
                    vl_obj = getattr(props_obj, "vertical_layers", None)
                    if isinstance(vl_obj, VerticalLayers):
                        vl_dict = props_dict.get("vertical_layers")
                        if (
                            not vl_obj._is_vertical_layers_active()
                            or not vl_obj._is_spartacus_active()
                        ):
                            vl_dict = props_dict.setdefault("vertical_layers", {})
                            for field_name in (
                                *VerticalLayers._VL_INT_FIELDS,
                                *VerticalLayers._VL_GEOMETRY_LIST_FIELDS,
                                *VerticalLayers._VL_VEG_LIST_FIELDS,
                                *VerticalLayers._VL_FACET_LIST_FIELDS,
                            ):
                                raw = getattr(vl_obj, field_name, None)
                                if raw is None and field_name in vl_obj.model_fields_set:
                                    vl_dict[field_name] = None
                                elif isinstance(raw, RefValue) and raw.value is None:
                                    vl_dict[field_name] = _null_ref_yaml_entry(raw)
                        if isinstance(vl_dict, dict):
                            for f_attr in ("roofs", "walls"):
                                facets_obj = getattr(vl_obj, f_attr, None)
                                facets_dict = vl_dict.get(f_attr)
                                if isinstance(facets_obj, list) and isinstance(
                                    facets_dict, list
                                ):
                                    for f_obj, f_d in zip(facets_obj, facets_dict):
                                        if not isinstance(
                                            f_obj, BuildingLayer
                                        ) or not isinstance(f_d, dict):
                                            continue
                                        if not f_obj._is_spartacus_validation_active():
                                            for sf_name in type(
                                                f_obj
                                            )._FACET_SPARTACUS_SCALAR_FIELDS:
                                                if sf_name not in type(
                                                    f_obj
                                                ).model_fields:
                                                    continue
                                                raw = getattr(f_obj, sf_name, None)
                                                if (
                                                    raw is None
                                                    and sf_name in f_obj.model_fields_set
                                                ):
                                                    f_d[sf_name] = None
                                                elif (
                                                    isinstance(raw, RefValue)
                                                    and raw.value is None
                                                ):
                                                    f_d[sf_name] = (
                                                        _null_ref_yaml_entry(raw)
                                                    )
                                        if (
                                            not f_obj._is_facet_thermal_active()
                                            and f_obj.thermal_layers is None
                                            and "thermal_layers"
                                            in f_obj.model_fields_set
                                        ):
                                            f_d["thermal_layers"] = None
                    for field_name in (
                        *SiteProperties._GATED_SITE_FLOAT_SCALARS,
                        *SiteProperties._GATED_SITE_INT_SCALARS,
                    ):
                        if props_obj._is_site_scalar_active(field_name):
                            continue
                        raw = getattr(props_obj, field_name, None)
                        if raw is None and field_name in props_obj.model_fields_set:
                            props_dict[field_name] = None
                        elif isinstance(raw, RefValue) and raw.value is None:
                            props_dict[field_name] = _null_ref_yaml_entry(raw)

                    irr_obj = getattr(props_obj, "irrigation", None)
                    if isinstance(irr_obj, IrrigationParams) and not irr_obj._is_doy_validation_active():
                        irr_dict = props_dict.setdefault("irrigation", {})
                        faut_raw = getattr(irr_obj, "faut", None)
                        if faut_raw is None and "faut" in irr_obj.model_fields_set:
                            irr_dict["faut"] = None
                        elif isinstance(faut_raw, RefValue) and faut_raw.value is None:
                            irr_dict["faut"] = _null_ref_yaml_entry(faut_raw)
                        for p_name in ("wuprofa_24hr", "wuprofm_24hr"):
                            _preserve_hourly_profile_nulls(
                                irr_dict,
                                p_name,
                                getattr(irr_obj, p_name, None),
                                p_name in irr_obj.model_fields_set,
                            )

                    anthro_obj = getattr(props_obj, "anthropogenic_emissions", None)
                    if (
                        isinstance(anthro_obj, AnthropogenicEmissions)
                        and not anthro_obj._is_emissions_validation_active()
                    ):
                        anthro_dict = props_dict.setdefault("anthropogenic_emissions", {})
                        heat_obj = getattr(anthro_obj, "heat", None)
                        if isinstance(heat_obj, AnthropogenicHeat):
                            heat_dict = anthro_dict.setdefault("heat", {})
                            pop_raw = getattr(heat_obj, "popdensnighttime", None)
                            if pop_raw is None and "popdensnighttime" in heat_obj.model_fields_set:
                                heat_dict["popdensnighttime"] = None
                            elif isinstance(pop_raw, RefValue) and pop_raw.value is None:
                                heat_dict["popdensnighttime"] = _null_ref_yaml_entry(pop_raw)
                            for p_name in ("ahprof_24hr", "popprof_24hr"):
                                _preserve_hourly_profile_nulls(
                                    heat_dict,
                                    p_name,
                                    getattr(heat_obj, p_name, None),
                                    p_name in heat_obj.model_fields_set,
                                )
                        co2_obj = getattr(anthro_obj, "co2", None)
                        if co2_obj is None and "co2" in anthro_obj.model_fields_set:
                            anthro_dict["co2"] = None
                        elif isinstance(co2_obj, CO2Params):
                            co2_dict = anthro_dict.setdefault("co2", {})
                            for f_name in (
                                "fraction_fossil_fuel_heating",
                                "fraction_fossil_fuel_non_heating",
                            ):
                                raw = getattr(co2_obj, f_name, None)
                                if raw is None and f_name in co2_obj.model_fields_set:
                                    co2_dict[f_name] = None
                                elif isinstance(raw, RefValue) and raw.value is None:
                                    co2_dict[f_name] = _null_ref_yaml_entry(raw)
                            for p_name in (
                                "profile_traffic_24hr",
                                "profile_human_activity_24hr",
                            ):
                                _preserve_hourly_profile_nulls(
                                    co2_dict,
                                    p_name,
                                    getattr(co2_obj, p_name, None),
                                    p_name in co2_obj.model_fields_set,
                                )
                    if stebbs_inactive_for_yaml:
                        stebbs_obj = getattr(props_obj, "stebbs", None)
                        if stebbs_obj is None:
                            props_dict["stebbs"] = None
                        elif isinstance(stebbs_obj, StebbsProperties):
                            stebbs_dict = props_dict.setdefault("stebbs", {})
                            for field_name in (
                                stebbs_obj.model_fields_set
                                | StebbsProperties._STEBBS_PROFILE_FIELDS
                            ):
                                if field_name == "ref":
                                    continue
                                raw = getattr(stebbs_obj, field_name, None)
                                if raw is None and field_name in stebbs_obj.model_fields_set:
                                    stebbs_dict[field_name] = None
                                elif (
                                    isinstance(raw, RefValue)
                                    and raw.value is None
                                    and field_name in stebbs_obj.model_fields_set
                                ):
                                    stebbs_dict[field_name] = _null_ref_yaml_entry(raw)
                                elif isinstance(raw, TenMinuteProfile) and (
                                    raw.working_day is None or raw.holiday is None
                                ):
                                    prof_dict = stebbs_dict.setdefault(field_name, {})
                                    if raw.working_day is None:
                                        prof_dict["working_day"] = None
                                    if raw.holiday is None:
                                        prof_dict["holiday"] = None
                        arch_obj = getattr(props_obj, "building_archetype", None)
                        if arch_obj is None:
                            props_dict["building_archetype"] = None
                        elif isinstance(arch_obj, ArchetypeProperties):
                            arch_dict = props_dict.setdefault("building_archetype", {})
                            for field_name in (
                                arch_obj.model_fields_set
                                | ArchetypeProperties._ARCHETYPE_PROFILE_FIELDS
                            ):
                                if field_name == "ref":
                                    continue
                                raw = getattr(arch_obj, field_name, None)
                                if raw is None and field_name in arch_obj.model_fields_set:
                                    arch_dict[field_name] = None
                                elif (
                                    isinstance(raw, RefValue)
                                    and raw.value is None
                                    and field_name in arch_obj.model_fields_set
                                ):
                                    arch_dict[field_name] = _null_ref_yaml_entry(raw)
                                elif isinstance(raw, TenMinuteProfile) and (
                                    raw.working_day is None or raw.holiday is None
                                ):
                                    prof_dict = arch_dict.setdefault(field_name, {})
                                    if raw.working_day is None:
                                        prof_dict["working_day"] = None
                                    if raw.holiday is None:
                                        prof_dict["holiday"] = None
                    elif stebbs_setpoint_inactive_for_yaml:
                        arch_obj = getattr(props_obj, "building_archetype", None)
                        if isinstance(arch_obj, ArchetypeProperties):
                            arch_dict = props_dict.setdefault("building_archetype", {})
                            for field_name in (
                                "profile_setpoint_temperature_heating_air",
                                "profile_setpoint_temperature_cooling_air",
                            ):
                                raw = getattr(arch_obj, field_name, None)
                                if raw is None and field_name in arch_obj.model_fields_set:
                                    arch_dict[field_name] = None
                                elif isinstance(raw, TenMinuteProfile) and (
                                    raw.working_day is None or raw.holiday is None
                                ):
                                    prof_dict = arch_dict.setdefault(field_name, {})
                                    if raw.working_day is None:
                                        prof_dict["working_day"] = None
                                    if raw.holiday is None:
                                        prof_dict["holiday"] = None

                init_obj = getattr(site_obj, "initial_states", None)
                init_dict = site_dict.get("initial_states")
                if init_obj is not None and isinstance(init_dict, dict):
                    for surf_name in (
                        "paved",
                        "bldgs",
                        "evetr",
                        "dectr",
                        "grass",
                        "bsoil",
                        "water",
                    ):
                        surf_obj = getattr(init_obj, surf_name, None)
                        surf_dict = init_dict.get(surf_name)
                        if surf_obj is None or not isinstance(surf_dict, dict):
                            continue
                        for state_field in (
                            "snowfrac",
                            "snowpack",
                            "icefrac",
                            "snowwater",
                            "snowdens",
                            "temperature",
                        ):
                            raw = getattr(surf_obj, state_field, None)
                            if raw is None:
                                surf_dict[state_field] = None
                            elif isinstance(raw, RefValue) and raw.value is None:
                                surf_dict[state_field] = _null_ref_yaml_entry(raw)
                    for facet_attr in ("roofs", "walls"):
                        facet_objs = getattr(init_obj, facet_attr, None)
                        facet_dicts = init_dict.get(facet_attr)
                        if not isinstance(facet_objs, list) or not isinstance(
                            facet_dicts, list
                        ):
                            continue
                        for facet_obj, facet_dict in zip(
                            facet_objs, facet_dicts, strict=False
                        ):
                            if not isinstance(facet_dict, dict):
                                continue
                            raw_t = getattr(facet_obj, "temperature", None)
                            if raw_t is None:
                                facet_dict["temperature"] = None
                            elif isinstance(raw_t, RefValue) and raw_t.value is None:
                                facet_dict["temperature"] = _null_ref_yaml_entry(raw_t)

        # Strip private implementation fields
        for key in (
            "_yaml_path",
            "_auto_generate_annotated",
            "_yaml_raw",
            "_source_schema_version",
        ):
            config_dict.pop(key, None)

        # The fields written are the current schema's, whatever label the
        # mapping arrived with, so the file is labelled current.
        from ..configuration import CURRENT_SCHEMA_VERSION

        config_dict["schema_version"] = CURRENT_SCHEMA_VERSION

        # `strict_initial_state_bounds` is a converter-set legacy-compatibility
        # flag; surface it only when actively relaxed (False), so normal configs
        # stay clean and the field does not appear in user-facing exports.
        if config_dict.get("strict_initial_state_bounds") is True:
            config_dict.pop("strict_initial_state_bounds", None)

        if not include_internal:
            _strip_internal_fields(config_dict, type(self))

        # Create missing parent directories, as the YAML upgrade path and
        # ``suews schema migrate --output-dir`` already do, so that
        # ``suews convert -o newdir/config.yml`` works in an empty directory
        # (gh#2552).
        Path(path).parent.mkdir(parents=True, exist_ok=True)
        with open(path, "w", encoding="utf-8") as file:
            yaml.dump(
                config_dict,
                file,
                sort_keys=False,
                allow_unicode=True,
            )


def init_config_from_yaml(path: str = "./config-suews.yml") -> SUEWSConfig:
    """Initialize SUEWSConfig from YAML file.

    This is a convenience function that delegates to SUEWSConfig.from_yaml
    for consistency in version checking and validation.
    """
    return SUEWSConfig.from_yaml(path)
