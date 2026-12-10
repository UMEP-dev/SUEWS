"""Unified in-memory and staged SUEWS configuration validation engine.

Provides :class:`ValidationEngine` and the public top-level
:func:`validate_config` entry point. By default validation runs completely in
memory with zero disk writes, executing the same Phase A (structural), Phase B
(scientific), and Phase C (Pydantic consistency) checks as ``suews validate``.
"""

from __future__ import annotations

from collections.abc import Mapping
from copy import deepcopy
from dataclasses import dataclass
from pathlib import Path
import types
from typing import (
    TYPE_CHECKING,
    Annotated,
    Any,
    ForwardRef,
    Union,
    get_args,
    get_origin,
)

from pydantic import BaseModel
import yaml

from ..core._yaml_io import safe_load_yaml
from ..core.field_renames import read_physics_key
from ..core.physics_families import drop_spelling_clashes, find_spelling_clashes
from ..core.physics_orthogonal import SpellingClashError
from ..core.profile import (
    normalise_hourly_profile_keys_in_raw_config,
    normalise_ten_minute_profile_keys_in_raw_config,
)
from .core.yaml_helpers import get_stebbsmethod_value
from .normalise import normalise_config
from .pipeline import phase_a, phase_b, phase_c
from .pipeline.document import thaw_copy
from .pipeline.orchestrator import (
    VALID_PIPELINES,
    publish_validation_outputs,
    render_yaml_with_standard_header,
    restamp_yaml_header,
    run_pipeline,
)
from .pipeline.renderers import warn_legacy_phase_deprecation
from .readiness import (
    engine_contract_issues_alongside_errors,
    evaluate_runtime_readiness_for_config,
)
from .pipeline.phase_b_rules import (
    _DEFAULT_RUN_VALIDATION,
    CANONICAL_BLOCKING_TABLE,
    RuleEvaluationRecord,
    RulesRegistry,
    ValidationContext,
    ValidationResult,
    blocking_for_profile,
    compute_rule_verdict,
)
from .pipeline.report_schema import (
    SEVERITY_ERROR,
    SEVERITY_WARNING,
    Issue,
    PhaseReport,
    ValidationReport,
)
from .rules.readonly_model import (
    ReadOnlyModelProxy,
    _dump_with_vetted_serializers,
    _safe_snapshot_copy,
    _unwrap_model_for_validation,
    freeze_model,
)

if TYPE_CHECKING:
    from ..core.config import SUEWSConfig

VALID_MODES = frozenset({"public", "dev"})
VALID_FORCING_OPTIONS = frozenset({"on", "off"})
VALID_SCIENCE_FIXES = frozenset({"suggest", "apply", "off"})


def check_public_mode_restrictions(raw_data: Any) -> list[str]:
    """Return experimental-feature restriction messages violated in public mode.

    Accepts both canonical and legacy physics spellings. Malformed mappings
    return ``[]`` so downstream structural/schema validation reports their
    exact locations instead of masking them as policy violations.
    """
    if not isinstance(raw_data, Mapping):
        return []
    model = raw_data.get("model")
    if not isinstance(model, Mapping):
        return []
    physics = model.get("physics")
    if not isinstance(physics, Mapping):
        return []

    restrictions: list[str] = []
    try:
        stebbsmethod = get_stebbsmethod_value(physics)
    except ValueError as exc:
        restrictions.append(f"Invalid STEBBS physics configuration: {exc}")
        stebbsmethod = None
    if stebbsmethod is not None and stebbsmethod != 0:
        restrictions.append("STEBBS is enabled (stebbs.enabled is true)")

    try:
        snowuse = read_physics_key(physics, "snow_use")
    except (ValueError, TypeError):
        # Defer invalid snow_use/snow values to downstream structural/Pydantic
        # validation instead of crashing public-mode policy checks.
        snowuse = None
    if snowuse is not None and snowuse != 0:
        restrictions.append("Snow calculations are enabled (snow_use != 0)")

    return restrictions


def _normalise_pipeline_arg(pipeline: str) -> str:
    normalised = str(pipeline).upper()
    if normalised not in VALID_PIPELINES:
        raise ValueError(
            f"Unknown validation pipeline {pipeline!r}; expected one of "
            f"{sorted(VALID_PIPELINES)}"
        )
    return normalised


def _normalise_mode_arg(mode: str) -> str:
    normalised = str(mode).lower()
    if normalised not in VALID_MODES:
        raise ValueError(
            f"Unknown validation mode {mode!r}; expected one of {sorted(VALID_MODES)}"
        )
    return normalised


def _normalise_forcing_arg(forcing: str) -> str:
    normalised = str(forcing).lower()
    if normalised not in VALID_FORCING_OPTIONS:
        raise ValueError(
            f"Unknown forcing option {forcing!r}; expected one of "
            f"{sorted(VALID_FORCING_OPTIONS)}"
        )
    return normalised


def _normalise_science_fixes_arg(science_fixes: str) -> str:
    normalised = str(science_fixes).lower()
    if normalised not in VALID_SCIENCE_FIXES:
        raise ValueError(
            f"Unknown science_fixes option {science_fixes!r}; expected one of "
            f"{sorted(VALID_SCIENCE_FIXES)}"
        )
    return normalised


def _strip_unauthored_critical_physics(
    config: SUEWSConfig, raw_data: dict[str, Any]
) -> None:
    """Drop required physics defaults that were never authored on *config*.

    ``model_dump()`` materialises Pydantic enum defaults for omitted switches,
    which would otherwise disguise an omitted choice as an explicit setting
    when validating an in-memory ``SUEWSConfig``. Inspecting live
    ``model_fields_set`` preserves omission provenance while still honouring
    subsequent in-memory assignments on *config*.
    """
    model_obj = getattr(config, "model", None)
    raw_model = raw_data.get("model")
    if not isinstance(model_obj, BaseModel) or not isinstance(raw_model, dict):
        return
    raw_physics = raw_model.get("physics")
    if not isinstance(raw_physics, dict):
        return

    physics_obj = getattr(model_obj, "physics", None)
    if isinstance(physics_obj, BaseModel):
        physics_fields_set = physics_obj.model_fields_set
        for param in phase_c._CRITICAL_PHYSICS_PARAMS:
            if param in phase_c._STEBBS_LEAF_NAMES:
                continue
            if param not in physics_fields_set:
                raw_physics.pop(param, None)
    elif not isinstance(physics_obj, Mapping):
        for param in phase_c._CRITICAL_PHYSICS_PARAMS:
            if param in phase_c._STEBBS_LEAF_NAMES:
                continue
            raw_physics.pop(param, None)

    raw_stebbs = raw_physics.get("stebbs")
    if not isinstance(raw_stebbs, dict):
        return
    if isinstance(physics_obj, BaseModel):
        stebbs_obj = getattr(physics_obj, "stebbs", None)
    elif isinstance(physics_obj, Mapping):
        stebbs_obj = physics_obj.get("stebbs")
    else:
        stebbs_obj = None
    if isinstance(stebbs_obj, BaseModel):
        stebbs_fields_set = stebbs_obj.model_fields_set
        for param in phase_c._STEBBS_LEAF_NAMES:
            if param not in stebbs_fields_set:
                raw_stebbs.pop(param, None)
    elif not isinstance(stebbs_obj, Mapping):
        for param in phase_c._STEBBS_LEAF_NAMES:
            raw_stebbs.pop(param, None)


def _annotation_allows_none(annotation: Any) -> bool:
    """Return True when *annotation* permits ``None`` (or is unconstrained)."""
    if (
        annotation is None
        or annotation is Any
        or annotation is type(None)
        or isinstance(annotation, (str, ForwardRef))
    ):
        return True
    origin = get_origin(annotation)
    if origin is Annotated:
        args = get_args(annotation)
        return bool(args) and _annotation_allows_none(args[0])
    if origin in (Union, types.UnionType):
        return any(_annotation_allows_none(arg) for arg in get_args(annotation))
    return False


def _expected_model_or_list_kind(
    annotation: Any, *, ref_value_cls: type[Any]
) -> tuple[str | None, Any]:
    """Classify a field annotation as expecting a nested ``BaseModel``, ``list``, or other."""
    while get_origin(annotation) is Annotated:
        args = get_args(annotation)
        if not args:
            return None, None
        annotation = args[0]

    origin = get_origin(annotation)
    if origin in (Union, types.UnionType):
        arms = [arg for arg in get_args(annotation) if arg is not type(None)]
        if not arms:
            return None, None
        if all(
            isinstance(arm, type)
            and issubclass(arm, BaseModel)
            and not issubclass(arm, ref_value_cls)
            for arm in arms
        ):
            return "model", tuple(arms)
        if len(arms) == 1:
            return _expected_model_or_list_kind(arms[0], ref_value_cls=ref_value_cls)
        return None, None

    if (
        isinstance(annotation, type)
        and issubclass(annotation, BaseModel)
        and not issubclass(annotation, ref_value_cls)
    ):
        return "model", (annotation,)

    if annotation is list or origin is list:
        args = get_args(annotation)
        return "list", args[0] if args else Any

    return None, None


def _is_live_model_field_inactive(model_obj: BaseModel, field_name: str) -> bool:
    """Return True when *field_name* on live *model_obj* belongs to an inactive scheme.

    Mirrors the scheme-gating predicates on ``SUEWSConfig`` and its sub-models
    (gh#2363) so ``_validate_live_model_shapes`` accepts ``None`` on inactive
    scheme-gated fields while still rejecting explicit ``None`` on active or
    unconditional non-optional fields (such as ``sites=None`` or ``lat=None``).
    """
    cls_name = type(model_obj).__name__

    # ModelPhysics: OHM / EHC / EHC-implicit fields
    is_phys_active = getattr(model_obj, "_is_physics_field_active", None)
    gated_phys = getattr(type(model_obj), "_SCHEME_GATED_PHYSICS_FIELDS", ())
    if callable(is_phys_active) and field_name in gated_phys:
        return not is_phys_active(field_name)

    # StebbsPhysics (model.physics.stebbs): switches gated by enabled toggle
    if cls_name == "StebbsPhysics" and field_name not in ("enabled", "parameters"):
        is_stebbs = getattr(model_obj, "_is_stebbs_validation_active", None)
        if callable(is_stebbs) and not is_stebbs():
            return True

    # SiteProperties: inactive scheme blocks and gated site scalars
    if cls_name == "SiteProperties":
        if field_name == "snow":
            fn = getattr(model_obj, "_is_snow_validation_active", None)
            return callable(fn) and not fn()
        if field_name == "soil_observation":
            fn = getattr(model_obj, "_is_soil_observation_active", None)
            return callable(fn) and not fn()
        if field_name == "building_archetype":
            fn = getattr(model_obj, "_is_stebbs_validation_active", None)
            return callable(fn) and not fn()
        if field_name == "stebbs":
            fn = getattr(model_obj, "_is_stebbs_validation_active", None)
            if callable(fn) and not fn():
                parent_ref = getattr(model_obj, "_parent_config_ref", None)
                parent_cfg = parent_ref.get() if parent_ref is not None else None
                if parent_cfg is not None:
                    from ..core.type import (  # ruff: ignore[import-outside-top-level]
                        resolve_stebbs_shared_temp_fields,
                    )

                    phys = getattr(getattr(parent_cfg, "model", None), "physics", None)
                    return not bool(resolve_stebbs_shared_temp_fields(phys))
                stebbs_val = getattr(model_obj, "stebbs", None)
                shared_fn = getattr(stebbs_val, "_active_shared_temp_fields", None)
                if callable(shared_fn):
                    return not bool(shared_fn())
                return True
            return False
        if field_name == "spartacus":
            fn = getattr(model_obj, "_is_spartacus_validation_active", None)
            return callable(fn) and not fn()
        if field_name == "vertical_layers":
            fn = getattr(model_obj, "_is_vertical_layers_validation_active", None)
            return callable(fn) and not fn()
        gated_site = (
            getattr(type(model_obj), "_GATED_SITE_FLOAT_SCALARS", ())
            or ()
        )
        gated_site_int = (
            getattr(type(model_obj), "_GATED_SITE_INT_SCALARS", ())
            or ()
        )
        if field_name in gated_site or field_name in gated_site_int:
            fn = getattr(model_obj, "_is_site_scalar_active", None)
            return callable(fn) and not fn(field_name)

    # SnowParams
    if cls_name == "SnowParams":
        fn_snow = getattr(model_obj, "_is_snow_validation_active", None)
        if callable(fn_snow) and not fn_snow():
            return True
        if field_name == "snow_profile_24hr":
            fn_prof = getattr(model_obj, "_is_snow_profile_active", None)
            return callable(fn_prof) and not fn_prof()

    # ArchetypeProperties / StebbsProperties
    if cls_name == "ArchetypeProperties":
        fn = getattr(model_obj, "_is_stebbs_validation_active", None)
        if callable(fn) and not fn():
            return True
    if cls_name == "StebbsProperties":
        fn = getattr(model_obj, "_is_stebbs_validation_active", None)
        if callable(fn) and not fn():
            shared_fn = getattr(model_obj, "_active_shared_temp_fields", None)
            shared = shared_fn() if callable(shared_fn) else frozenset()
            return field_name not in shared

    # SPARTACUSParams / SoilObservationConfig
    if cls_name == "SPARTACUSParams":
        fn = getattr(model_obj, "_is_spartacus_validation_active", None)
        return callable(fn) and not fn()
    if cls_name == "SoilObservationConfig":
        fn = getattr(model_obj, "_is_soil_observation_active", None)
        return callable(fn) and not fn()

    # VerticalLayers & roof/wall facet layers
    if cls_name == "VerticalLayers":
        fn_vl = getattr(model_obj, "_is_vertical_layers_active", None)
        if callable(fn_vl) and not fn_vl():
            return True
        fn_sp = getattr(model_obj, "_is_spartacus_active", None)
        if callable(fn_sp) and not fn_sp():
            vl_int = getattr(type(model_obj), "_VL_INT_FIELDS", ())
            vl_geom = getattr(type(model_obj), "_VL_GEOMETRY_LIST_FIELDS", ())
            if field_name not in vl_int and field_name not in vl_geom:
                return True
    if cls_name in ("RoofLayer", "WallLayer"):
        fn_sp = getattr(model_obj, "_is_spartacus_validation_active", None)
        fn_th = getattr(model_obj, "_is_facet_thermal_active", None)
        if field_name == "thermal_layers":
            return callable(fn_th) and not fn_th()
        return callable(fn_sp) and not fn_sp()

    # SurfaceInitialState (and all surface/facet subclasses): temperature gated by EHC
    if field_name == "temperature":
        fn_ehc = getattr(model_obj, "_is_ehc_validation_active", None)
        if callable(fn_ehc) and not fn_ehc():
            return True

    # InitialStates: roofs/walls gated by EHC/vertical layers
    if cls_name == "InitialStates" and field_name in ("roofs", "walls"):
        fn_ehc = getattr(model_obj, "_is_ehc_validation_active", None)
        if callable(fn_ehc) and not fn_ehc():
            return True
        # Fall back to checking any facet item or parent config if InitialStates
        # itself does not carry _is_ehc_validation_active directly.
        parent_ref = getattr(model_obj, "_parent_config_ref", None)
        parent_cfg = parent_ref.get() if parent_ref is not None else None
        if parent_cfg is not None:
            from ..core.type import (  # ruff: ignore[import-outside-top-level]
                is_vertical_layers_active,
                resolve_net_radiation_code,
                resolve_storage_heat_code,
            )

            phys = getattr(getattr(parent_cfg, "model", None), "physics", None)
            if not is_vertical_layers_active(
                resolve_storage_heat_code(phys), resolve_net_radiation_code(phys)
            ):
                return True

    # IrrigationParams: faut / profiles gated by modelled irrigation
    if cls_name == "IrrigationParams" and field_name in (
        "faut",
        "wuprofa_24hr",
        "wuprofm_24hr",
        "ie_start",
        "ie_end",
    ):
        fn_irr = getattr(model_obj, "_is_doy_validation_active", None)
        return callable(fn_irr) and not fn_irr()

    # AnthropogenicEmissions / AnthropogenicHeat / CO2Params
    if cls_name in ("AnthropogenicEmissions", "AnthropogenicHeat", "CO2Params"):
        fn_em = getattr(model_obj, "_is_emissions_validation_active", None)
        if callable(fn_em) and not fn_em():
            if cls_name == "AnthropogenicEmissions":
                return field_name in ("co2", "heat")
            return True

    # SurfaceProperties: waterdist on inactive (sfr == 0) surface
    if field_name == "waterdist":
        fn_surf = getattr(model_obj, "_is_active_surface", None)
        if callable(fn_surf) and not fn_surf():
            return True

    return False


def _is_live_model_entirely_inactive(model_obj: BaseModel) -> bool:
    """Return True when an entire nested sub-model belongs to an inactive scheme."""
    cls_name = type(model_obj).__name__
    if cls_name in ("SnowParams",):
        fn = getattr(model_obj, "_is_snow_validation_active", None)
        return callable(fn) and not fn()
    if cls_name in ("ArchetypeProperties",):
        fn = getattr(model_obj, "_is_stebbs_validation_active", None)
        return callable(fn) and not fn()
    if cls_name in ("SPARTACUSParams",):
        fn = getattr(model_obj, "_is_spartacus_validation_active", None)
        return callable(fn) and not fn()
    if cls_name in ("SoilObservationConfig",):
        fn = getattr(model_obj, "_is_soil_observation_active", None)
        return callable(fn) and not fn()
    if cls_name in ("VerticalLayers",):
        fn = getattr(model_obj, "_is_vertical_layers_active", None)
        return callable(fn) and not fn()
    if cls_name in ("AnthropogenicHeat", "CO2Params"):
        fn = getattr(model_obj, "_is_emissions_validation_active", None)
        return callable(fn) and not fn()
    return False


def _validate_live_model_shapes(
    model_obj: BaseModel, *, ref_value_cls: type[Any], path: str = ""
) -> list[str]:
    """Recursively reject explicit nulls on non-optional fields and malformed nested shapes.

    Live ``BaseModel`` instances mutated via ``model_copy(update=...)`` or
    ``object.__setattr__`` can carry ``None`` on non-optional non-RefValue
    fields (such as ``sites=None``) or non-model values in nested model slots
    (such as ``initial_states.evetr = 7``). Checking these before running
    pre-dump validators or ``model_dump(exclude_none=True)`` ensures explicit
    nulls are never erased into defaults and malformed shapes never escape as
    ``AttributeError`` / ``TypeError``. Inactive physical-scheme sub-models and
    fields are skipped in alignment with ``SUEWSConfig`` (gh#2363).
    """
    if isinstance(model_obj, ref_value_cls):
        return []
    if _is_live_model_entirely_inactive(model_obj):
        return []

    errors: list[str] = []
    for field_name, field_info in type(model_obj).model_fields.items():
        if field_name.startswith("_"):
            continue
        if _is_live_model_field_inactive(model_obj, field_name):
            continue
        val = getattr(model_obj, field_name, None)
        field_path = f"{path}.{field_name}" if path else field_name
        if val is None:
            if (
                not _annotation_allows_none(field_info.annotation)
                and field_info.default is not None
            ):
                errors.append(f"{field_path}: value cannot be null")
            continue

        kind, target = _expected_model_or_list_kind(
            field_info.annotation, ref_value_cls=ref_value_cls
        )
        if kind == "model":
            if isinstance(val, BaseModel):
                errors.extend(
                    _validate_live_model_shapes(
                        val, ref_value_cls=ref_value_cls, path=field_path
                    )
                )
            elif not isinstance(val, Mapping):
                errors.append(
                    f"{field_path}: expected mapping or model instance, "
                    f"got {type(val).__name__}"
                )
        elif kind == "list":
            if not isinstance(val, list):
                errors.append(f"{field_path}: expected list, got {type(val).__name__}")
            else:
                item_kind, _ = _expected_model_or_list_kind(
                    target, ref_value_cls=ref_value_cls
                )
                for idx, item in enumerate(val):
                    item_path = f"{field_path}[{idx}]"
                    if item is None:
                        if not _annotation_allows_none(target):
                            errors.append(f"{item_path}: value cannot be null")
                    elif item_kind == "model":
                        if isinstance(item, BaseModel):
                            errors.extend(
                                _validate_live_model_shapes(
                                    item,
                                    ref_value_cls=ref_value_cls,
                                    path=item_path,
                                )
                            )
                        elif not isinstance(item, Mapping):
                            errors.append(
                                f"{item_path}: expected mapping or model instance, "
                                f"got {type(item).__name__}"
                            )
                    elif isinstance(item, BaseModel):
                        errors.extend(
                            _validate_live_model_shapes(
                                item, ref_value_cls=ref_value_cls, path=item_path
                            )
                        )
        elif isinstance(val, BaseModel):
            errors.extend(
                _validate_live_model_shapes(
                    val, ref_value_cls=ref_value_cls, path=field_path
                )
            )
        elif isinstance(val, Mapping):
            for key, item in val.items():
                if isinstance(item, BaseModel):
                    errors.extend(
                        _validate_live_model_shapes(
                            item,
                            ref_value_cls=ref_value_cls,
                            path=f"{field_path}.{key}",
                        )
                    )
    return errors


def _restore_explicit_and_non_optional_nulls(
    model_obj: BaseModel, dumped: dict[str, Any], *, ref_value_cls: type[Any]
) -> None:
    """Restore explicit ``None`` values (and non-optional nulls) stripped by ``exclude_none=True``.

    Preserves optional fields explicitly set to ``None`` (via ``model_fields_set``)
    so downstream scientific checks see the same nulls as an equivalent mapping
    or YAML document, while leaving unauthored optional defaults omitted.
    """
    if isinstance(model_obj, ref_value_cls):
        return
    fields_set = getattr(model_obj, "model_fields_set", frozenset())
    for field_name, field_info in type(model_obj).model_fields.items():
        if field_name.startswith("_"):
            continue
        val = getattr(model_obj, field_name, None)
        if val is None:
            if field_name not in dumped and (
                field_name in fields_set
                or (
                    not _annotation_allows_none(field_info.annotation)
                    and field_info.default is not None
                )
            ):
                dumped[field_name] = None
            continue
        target = dumped.get(field_name)
        if (
            isinstance(val, BaseModel)
            and not isinstance(val, ref_value_cls)
            and isinstance(target, dict)
        ):
            _restore_explicit_and_non_optional_nulls(
                val, target, ref_value_cls=ref_value_cls
            )
        elif isinstance(val, list) and isinstance(target, list):
            for item_obj, item_target in zip(val, target):
                if (
                    isinstance(item_obj, BaseModel)
                    and not isinstance(item_obj, ref_value_cls)
                    and isinstance(item_target, dict)
                ):
                    _restore_explicit_and_non_optional_nulls(
                        item_obj, item_target, ref_value_cls=ref_value_cls
                    )
        elif isinstance(val, Mapping) and isinstance(target, dict):
            for key, item_obj in val.items():
                item_target = target.get(key)
                if (
                    isinstance(item_obj, BaseModel)
                    and not isinstance(item_obj, ref_value_cls)
                    and isinstance(item_target, dict)
                ):
                    _restore_explicit_and_non_optional_nulls(
                        item_obj, item_target, ref_value_cls=ref_value_cls
                    )


def _validate_dict_backed_profile_keys(
    config_copy: SUEWSConfig, *, from_readonly_proxy: bool = False
) -> None:
    """Validate hourly and 10-minute profile keys on a Python-mode dump before JSON coercion.

    Catches mixed integer/string key collisions (such as ``1`` alongside ``"1"``)
    even on unchecked ``SUEWSConfig`` objects whose ``sites`` entries remain raw
    mappings (for example from ``SUEWSConfig.from_dict(..., use_conditional_validation=False)``
    or ``model_copy(update=...)``).
    """
    from ..core.profile import (  # noqa: PLC0415
        _HOURLY_PROFILE_PATHS,
        _TEN_MINUTE_PROFILE_RAW_PATHS,
        normalise_hourly_profile_mapping,
        normalise_ten_minute_profile_mapping,
    )

    raw_py = (
        _dump_with_vetted_serializers(config_copy, mode="python", round_trip=True)
        if from_readonly_proxy
        else config_copy.model_dump(mode="python", round_trip=True)
    )
    sites = raw_py.get("sites") if isinstance(raw_py, Mapping) else None
    if not isinstance(sites, list):
        return

    errors: list[str] = []
    for site_idx, site in enumerate(sites):
        if not isinstance(site, Mapping):
            continue
        props = site.get("properties")
        if not isinstance(props, Mapping):
            continue
        for paths, normalise_mapping in (
            (_HOURLY_PROFILE_PATHS, normalise_hourly_profile_mapping),
            (_TEN_MINUTE_PROFILE_RAW_PATHS, normalise_ten_minute_profile_mapping),
        ):
            for rel_path in paths:
                node: Any = props
                for part in rel_path:
                    if not isinstance(node, Mapping) or part not in node:
                        node = None
                        break
                    node = node[part]
                    if (
                        isinstance(node, Mapping)
                        and "value" in node
                        and isinstance(node["value"], Mapping)
                    ):
                        node = node["value"]
                if not isinstance(node, Mapping):
                    continue
                for day_type in ("working_day", "holiday"):
                    day_map = node.get(day_type)
                    if (
                        isinstance(day_map, Mapping)
                        and "value" in day_map
                        and isinstance(day_map["value"], Mapping)
                    ):
                        day_map = day_map["value"]
                    if not isinstance(day_map, Mapping):
                        continue
                    try:
                        normalise_mapping(dict(day_map))
                    except ValueError as exc:
                        path_str = ".".join(rel_path)
                        errors.append(
                            f"sites[{site_idx}].properties.{path_str}.{day_type}: {exc}"
                        )
    if errors:
        raise ValueError("\n".join(errors))


def _validate_suews_config_before_dump(
    config: SUEWSConfig,
    *,
    first_phase: str,
    from_readonly_proxy: bool = False,
) -> tuple[SUEWSConfig, PhaseReport | None]:
    """Validate live model shapes, profile keys, and senescence states on a deep copy.

    ``model_dump(exclude_none=True, mode="json")`` coerces integer keys to
    strings (silently overwriting mixed int/string key collisions such as ``1``
    alongside ``"1"``) and drops explicit ``None`` values (such as
    ``sites=None`` or ``sdd_id=None`` from ``model_copy(update=...)``).
    Validating nested shapes first, then live invariants on a deep copy,
    mirrors ``SUEWSConfig.to_yaml()`` without mutating the caller's live
    ``SUEWSConfig`` instance or letting malformed nested values escape as raw
    exceptions.
    """
    from ..core.config import SUEWSConfig as _SUEWSConfig  # noqa: PLC0415
    from ..core.site import Site  # noqa: PLC0415
    from ..core.type import RefValue  # noqa: PLC0415

    config_copy = (
        _safe_snapshot_copy(config) if from_readonly_proxy else deepcopy(config)
    )

    shape_errors = _validate_live_model_shapes(config_copy, ref_value_cls=RefValue)
    if shape_errors:
        return (
            config_copy,
            PhaseReport(
                phase=first_phase,
                issues=[
                    Issue(
                        phase=first_phase,
                        severity=SEVERITY_ERROR,
                        code=f"{first_phase}.CONFIG_CONSISTENCY.INVALID_MODEL_STATE",
                        message=msg,
                        category="CONFIG_CONSISTENCY",
                    )
                    for msg in shape_errors
                ],
                yaml_in=None,
            ),
        )

    validators: list[tuple[str, Any]] = []
    if isinstance(config_copy.sites, list) and all(
        isinstance(site, Site) for site in config_copy.sites
    ):
        if from_readonly_proxy:
            validators.extend([
                (
                    "PROFILE_KEY_ERROR",
                    lambda: _SUEWSConfig.validate_hourly_profile_hours(config_copy),
                ),
                (
                    "PROFILE_KEY_ERROR",
                    lambda: _SUEWSConfig.validate_ten_minute_profile_keys(config_copy),
                ),
            ])
        else:
            validators.extend([
                ("PROFILE_KEY_ERROR", config_copy.validate_hourly_profile_hours),
                ("PROFILE_KEY_ERROR", config_copy.validate_ten_minute_profile_keys),
            ])
    validators.append((
        "PROFILE_KEY_ERROR",
        lambda: _validate_dict_backed_profile_keys(
            config_copy, from_readonly_proxy=from_readonly_proxy
        ),
    ))
    validators.append((
        "SENESCENCE_STATE_ERROR",
        (lambda: _SUEWSConfig._validate_senescence_states(config_copy))
        if from_readonly_proxy
        else config_copy._validate_senescence_states,
    ))
    validators.append((
        "NON_NULL_VALUE_ERROR",
        (lambda: _SUEWSConfig.validate_non_null_ref_values(config_copy))
        if from_readonly_proxy
        else config_copy.validate_non_null_ref_values,
    ))

    issues: list[Issue] = []
    has_profile_error = False
    for code_suffix, validator in validators:
        if code_suffix == "PROFILE_KEY_ERROR" and has_profile_error:
            continue
        try:
            validator()
        except (ValueError, TypeError, AttributeError) as exc:
            if code_suffix == "PROFILE_KEY_ERROR":
                has_profile_error = True
            lines = [line.strip() for line in str(exc).splitlines() if line.strip()]
            if not lines:
                lines = [f"{type(exc).__name__}: invalid configuration state"]
            for stripped in lines:
                issues.append(
                    Issue(
                        phase=first_phase,
                        severity=SEVERITY_ERROR,
                        code=f"{first_phase}.CONFIG_CONSISTENCY.{code_suffix}",
                        message=stripped,
                        category="CONFIG_CONSISTENCY",
                    )
                )

    if issues:
        return (
            config_copy,
            PhaseReport(
                phase=first_phase,
                issues=issues,
                yaml_in=None,
            ),
        )
    return config_copy, None


def _dump_suews_config(
    config: SUEWSConfig,
    *,
    dumped_copy: SUEWSConfig | None = None,
    from_readonly_proxy: bool = False,
    preserve_resolved_defaults: bool = False,
) -> dict[str, Any]:
    """Serialise an in-memory ``SUEWSConfig`` to a YAML-equivalent dict.

    Mirrors ``SUEWSConfig.to_yaml``: ``round_trip=True`` excludes computed
    fields (such as ``stebbs.deep_soil_temperature``), ``exclude_none=True``
    avoids inapplicable null slots while restoring explicit nulls on
    non-optional fields, private bookkeeping keys are stripped, explicit
    runtime-null ``forcing.file`` is preserved, and unauthored required
    physics defaults are removed using live ``model_fields_set`` unless
    *preserve_resolved_defaults* is True (resolved runtime readiness checks).
    """
    from ..core.type import RefValue  # noqa: PLC0415

    source_for_dump = config if dumped_copy is None else dumped_copy
    raw_data = (
        _dump_with_vetted_serializers(
            source_for_dump, exclude_none=True, mode="json", round_trip=True
        )
        if from_readonly_proxy
        else source_for_dump.model_dump(exclude_none=True, mode="json", round_trip=True)
    )
    _restore_explicit_and_non_optional_nulls(
        source_for_dump, raw_data, ref_value_cls=RefValue
    )
    node: Any = config.model
    for key in ("control", "forcing"):
        node = node.get(key) if isinstance(node, dict) else getattr(node, key, None)
    file_entry = (
        node.get("file", "") if isinstance(node, dict) else getattr(node, "file", "")
    )
    if node is not None and file_entry is None:
        forcing_dict = (
            raw_data.setdefault("model", {})
            .setdefault("control", {})
            .setdefault("forcing", {})
        )
        forcing_dict["file"] = None
    if not preserve_resolved_defaults:
        _strip_unauthored_critical_physics(config, raw_data)
    for key in ("_yaml_path", "_auto_generate_annotated", "_yaml_raw"):
        raw_data.pop(key, None)
    if raw_data.get("strict_initial_state_bounds") is True:
        raw_data.pop("strict_initial_state_bounds", None)
    return raw_data


def _load_source_in_memory(
    source: str | Path | Mapping[str, Any] | SUEWSConfig | ReadOnlyModelProxy,
    *,
    first_phase: str,
    preserve_resolved_defaults: bool = False,
    text_out: list[str] | None = None,
    source_text: str | None = None,
) -> tuple[Any, Path | None, PhaseReport | None]:
    """Resolve *source* into ``(raw_data, source_path, error_report)`` without writes.

    For a file, the text that was parsed is appended to *text_out* when
    given, so the updated YAML is rendered from exactly what was checked.
    *source_text* is the file's text when the caller has already read it:
    the file is then not opened again (gh#2671).
    """
    from ..core.config import SUEWSConfig  # noqa: PLC0415

    from_readonly_proxy = isinstance(source, ReadOnlyModelProxy)
    if from_readonly_proxy:
        try:
            source = _unwrap_model_for_validation(source)
        except TypeError as exc:
            return (
                None,
                None,
                PhaseReport(
                    phase=first_phase,
                    issues=[
                        Issue(
                            phase=first_phase,
                            severity=SEVERITY_ERROR,
                            code=f"{first_phase}.CONFIG_CONSISTENCY.INVALID_MODEL_STATE",
                            message=f"Could not serialise read-only config proxy safely: {exc}",
                            category="CONFIG_CONSISTENCY",
                        )
                    ],
                    yaml_in=None,
                ),
            )

    if isinstance(source, SUEWSConfig):
        validated_copy, pre_dump_err = _validate_suews_config_before_dump(
            source,
            first_phase=first_phase,
            from_readonly_proxy=from_readonly_proxy,
        )
        if pre_dump_err is not None:
            return None, None, pre_dump_err
        try:
            dumped = _dump_suews_config(
                source,
                dumped_copy=validated_copy,
                from_readonly_proxy=from_readonly_proxy,
                preserve_resolved_defaults=preserve_resolved_defaults,
            )
        except (ValueError, TypeError, AttributeError) as exc:
            return (
                None,
                None,
                PhaseReport(
                    phase=first_phase,
                    issues=[
                        Issue(
                            phase=first_phase,
                            severity=SEVERITY_ERROR,
                            code=f"{first_phase}.CONFIG_CONSISTENCY.INVALID_MODEL_STATE",
                            message=f"Could not serialise SUEWSConfig: {exc}",
                            category="CONFIG_CONSISTENCY",
                        )
                    ],
                    yaml_in=None,
                ),
            )
        return dumped, None, None

    if isinstance(source, Mapping):
        return thaw_copy(source), None, None

    if isinstance(source, (str, Path)):
        path = Path(source).resolve()
        try:
            text = (
                source_text
                if source_text is not None
                else path.read_text(encoding="utf-8")
            )
        except FileNotFoundError as exc:
            return (
                None,
                path,
                PhaseReport(
                    phase=first_phase,
                    issues=[
                        Issue(
                            phase=first_phase,
                            severity=SEVERITY_ERROR,
                            code=f"{first_phase}.PIPELINE.FILE_NOT_FOUND",
                            message=f"File not found: {exc}",
                            category="PIPELINE",
                        )
                    ],
                    yaml_in=str(path),
                ),
            )
        except (OSError, UnicodeDecodeError) as exc:
            return (
                None,
                path,
                PhaseReport(
                    phase=first_phase,
                    issues=[
                        Issue(
                            phase=first_phase,
                            severity=SEVERITY_ERROR,
                            code=f"{first_phase}.PIPELINE.READ_ERROR",
                            message=str(exc),
                            category="PIPELINE",
                        )
                    ],
                    yaml_in=str(path),
                ),
            )
        if text_out is not None:
            text_out.append(text)
        try:
            loaded = safe_load_yaml(text)
        except (yaml.YAMLError, ValueError) as exc:
            return (
                None,
                path,
                PhaseReport(
                    phase=first_phase,
                    issues=[
                        Issue(
                            phase=first_phase,
                            severity=SEVERITY_ERROR,
                            code=f"{first_phase}.PIPELINE.YAML_PARSE_ERROR",
                            message=f"Invalid YAML: {exc}",
                            category="PIPELINE",
                        )
                    ],
                    yaml_in=str(path),
                ),
            )
        return loaded, path, None

    raise TypeError(
        "source must be a YAML path (str or Path), a mapping, or a SUEWSConfig; "
        f"got {type(source).__name__}"
    )


def _convert_source_to_current(
    raw_data: Any,
    source: Any,
    source_path: Path | None,
    *,
    first_phase: str,
) -> tuple[Any, str | None, list[Issue], PhaseReport | None]:
    """Bring a loaded file or mapping to the current schema, as the loader does.

    Every check then reads the current-schema document, so an older label is
    converted once, by the converter, and nothing later renames a field or
    moves an older form (gh#2671). Returns ``(document, source_label,
    notices, error)``: a conversion names the label it converted from and
    adds one warning naming it; a label the converter cannot read is an
    error report. A model or read-only proxy is already current and passes
    unchanged.
    """
    from ..core.config import SUEWSConfig, convert_to_current_schema  # noqa: PLC0415

    if isinstance(source, (SUEWSConfig, ReadOnlyModelProxy)) or not isinstance(
        raw_data, dict
    ):
        return raw_data, None, [], None
    where = str(source_path) if source_path is not None else "configuration"
    yaml_in = str(source_path) if source_path is not None else None
    try:
        document, source_label, notice = convert_to_current_schema(raw_data, where)
    except ValueError as exc:
        return (
            None,
            None,
            [],
            PhaseReport(
                phase=first_phase,
                issues=[
                    Issue(
                        phase=first_phase,
                        severity=SEVERITY_ERROR,
                        code=f"{first_phase}.PIPELINE.SCHEMA_VERSION",
                        message=str(exc),
                        yaml_path="schema_version",
                        category="PIPELINE",
                        verdict="needs_input",
                    )
                ],
                yaml_in=yaml_in,
            ),
        )
    if source_label is None:
        return document, None, [], None
    return (
        document,
        source_label,
        [
            Issue(
                phase=first_phase,
                severity=SEVERITY_WARNING,
                code=f"{first_phase}.PIPELINE.SCHEMA_CONVERTED",
                message=notice,
                yaml_path="schema_version",
                category="PIPELINE",
                verdict="notice",
            )
        ],
        None,
    )


def _without_spelling_clashes(
    document: Any, clashes: list[tuple[str, SpellingClashError]]
) -> Any:
    """*document* as every check reads it: each clash's duplicate removed.

    The entry reports each clash once (:func:`_spelling_clash_issues`); the
    checks then read a copy with the place each clash says to remove taken
    out, so they judge the rest of the document as loading would after the
    fix, and none of them meets the clash again (gh#2671).
    """
    if not clashes:
        return document
    return drop_spelling_clashes(thaw_copy(document), clashes)


def _spelling_clash_issues(
    clashes: list[tuple[str, SpellingClashError]], *, first_phase: str
) -> list[Issue]:
    """One error for each clash in *clashes* (from :func:`find_spelling_clashes`).

    The entry reports every clash here, once (gh#2671); the checks read the
    document without the duplicates (:func:`_without_spelling_clashes`).
    """
    return [
        Issue(
            phase=first_phase,
            severity=SEVERITY_ERROR,
            code=f"{first_phase}.PIPELINE.SPELLING_CLASH",
            message=str(clash),
            yaml_path=path,
            category="PIPELINE",
            verdict="needs_input",
        )
        for path, clash in clashes
    ]


def read_without_spelling_clashes(
    document: Any, *, first_phase: str
) -> tuple[Any, list[Issue]]:
    """The entry's reading of *document* for a check made before the engine.

    Returns the document as every check reads it (each clash's duplicate
    removed) and one error for each clash. The command's public-mode gate
    decides on this reading, so it agrees with the library (gh#2671).
    """
    clashes = find_spelling_clashes(document)
    return (
        _without_spelling_clashes(document, clashes),
        _spelling_clash_issues(clashes, first_phase=first_phase),
    )


def _phase_a_forcing_check(
    working: Any,
    *,
    source_path: Path | None,
    forcing: str,
    forcing_snapshot: Any,
    physics_known: bool = True,
) -> tuple[bool, bool, list[str], list[str]]:
    """Run Phase A's forcing check: ``(ran, deferred, errors, warnings)``.

    It reads the forcing entry from the user's own data, so it runs even when
    a structural check has stopped Phase A early.  When the physics block
    could not be normalised (*physics_known* false), the file itself is still
    checked but the column requirements of the physics options are not.
    """
    forcing_ran = forcing == "on" and source_path is not None
    if not forcing_ran:
        return False, False, [], []
    physics_config = None
    if physics_known and isinstance(working, dict):
        model = working.get("model")
        if isinstance(model, dict):
            physics_config = model.get("physics")
    forcing_errors, _ = phase_a.validate_forcing_data(
        str(source_path),
        physics=physics_config,
        _preloaded_user_data=forcing_snapshot,
    )
    forcing_deferred = False
    forcing_warnings: list[str] = []
    if phase_a.forcing_file_is_runtime(working):
        forcing_deferred = True
        forcing_warnings.append(phase_a.RUNTIME_FORCING_WARNING)
    return forcing_ran, forcing_deferred, list(forcing_errors), forcing_warnings


def _early_phase_a_forcing(
    working: Any,
    *,
    source_path: Path | None,
    forcing: str,
    forcing_snapshot: Any,
    physics_known: bool = True,
) -> tuple[list[Issue], dict]:
    """Run the forcing check for an early Phase A stop: issues and its record."""
    ran, deferred, errors, warnings = _phase_a_forcing_check(
        working,
        source_path=source_path,
        forcing=forcing,
        forcing_snapshot=forcing_snapshot,
        physics_known=physics_known,
    )
    issues = phase_a._issues_from_phase_a_state(
        missing_params=None,
        extra_params=None,
        dimension_errors=None,
        forcing_errors=errors,
        nlayer_limit_errors=None,
        forcing_warnings=warnings,
    )
    record = next(
        rec
        for rec in phase_a._build_phase_a_rule_evaluations(
            forcing_ran=ran,
            forcing_deferred=deferred,
            forcing_errors=errors,
            forcing_warnings=warnings,
        )
        if rec.get("rule_id") == "forcing_data"
    )
    return issues, record


def _with_forcing_record(records: list[dict], forcing_record: dict) -> list[dict]:
    """Replace the ``forcing_data`` record in *records* with *forcing_record*."""
    return [
        forcing_record if rec.get("rule_id") == "forcing_data" else rec
        for rec in records
    ]


def _run_phase_a_in_memory(
    raw_data: Any,
    *,
    source_path: Path | None,
    forcing: str,
    findings_out: dict[str, Any] | None = None,
) -> tuple[Any, PhaseReport]:
    """Run Phase A structural checks in memory without writing any files.

    When *findings_out* is given and the checks run to the end, it receives
    what :func:`_render_structure_document` needs to build the updated YAML.
    """
    from ..core.config import (  # noqa: PLC0415
        _soil_contract_conflict_message,
        _soil_contract_conflicts,
        _uses_legacy_observed_soil,
    )

    if not isinstance(raw_data, Mapping):
        return (
            raw_data,
            PhaseReport(
                phase="A",
                issues=[
                    Issue(
                        phase="A",
                        severity=SEVERITY_ERROR,
                        code="A.PIPELINE.YAML_NOT_MAPPING",
                        message=(
                            "YAML root must be a mapping (got "
                            f"{type(raw_data).__name__})"
                        ),
                        category="STRUCTURE",
                    )
                ],
                yaml_in=str(source_path) if source_path is not None else None,
                extra={"rule_evaluations": phase_a._build_phase_a_rule_evaluations()},
            ),
        )

    working = thaw_copy(raw_data)
    forcing_snapshot = (
        phase_a._snapshot_forcing_user_data(working)
        if forcing == "on" and source_path is not None
        else phase_a._MISSING
    )
    nlayer = phase_a.detect_nlayer_from_yaml_data(working)
    legacy_soil = _uses_legacy_observed_soil(working)
    soil_conflicts = _soil_contract_conflicts(working)

    try:
        normalised = normalise_config(working, repair=True)
        working = normalised.data
    except ValueError as exc:
        forcing_issues, forcing_record = _early_phase_a_forcing(
            working,
            source_path=source_path,
            forcing=forcing,
            forcing_snapshot=forcing_snapshot,
            physics_known=False,
        )
        return (
            working,
            PhaseReport(
                phase="A",
                issues=[
                    Issue(
                        phase="A",
                        severity=SEVERITY_ERROR,
                        code="A.PIPELINE.NORMALISATION_ERROR",
                        message=str(exc),
                        yaml_path="model.physics",
                        category="STRUCTURE",
                        verdict="needs_input",
                    ),
                    *forcing_issues,
                ],
                yaml_in=str(source_path) if source_path is not None else None,
                extra={
                    "rule_evaluations": _with_forcing_record(
                        phase_a._build_phase_a_rule_evaluations(), forcing_record
                    )
                },
            ),
        )

    try:
        vl_active = phase_a._vertical_layers_active_in_phase_a(working)
        nlayer_limit_errors = phase_a.validate_nlayer_limit(working)
    except Exception as exc:
        from .pipeline.phase_b_rules.rules_core import (  # noqa: PLC0415
            RuleEvaluationRecord,
        )

        forcing_issues, forcing_record = _early_phase_a_forcing(
            working,
            source_path=source_path,
            forcing=forcing,
            forcing_snapshot=forcing_snapshot,
        )
        return (
            working,
            PhaseReport(
                phase="A",
                issues=[
                    Issue(
                        phase="A",
                        severity=SEVERITY_ERROR,
                        code="VALIDATOR.RULE_FAILED.VERTICAL_LAYER_DIMENSIONS",
                        message=f"Phase A activity resolution failed: {exc}",
                        yaml_path="model.physics",
                        category="INTERNAL_ERROR",
                        verdict="incomplete",
                        rule_id="vertical_layer_dimensions",
                    ),
                    *forcing_issues,
                ],
                yaml_in=str(source_path) if source_path is not None else None,
                extra={
                    "rule_evaluations": [
                        RuleEvaluationRecord(
                            rule_id="schema_completeness", status="skipped"
                        ).to_dict(),
                        RuleEvaluationRecord(
                            rule_id="vertical_layer_dimensions",
                            status="incomplete",
                            error=f"{type(exc).__name__}: {exc}",
                        ).to_dict(),
                        forcing_record,
                    ]
                },
            ),
        )
    dimension_errors = []
    if nlayer is not None:
        try:
            working, dimension_errors = phase_a.validate_nlayer_dimensions(
                working, nlayer, per_site=True
            )
        except (AttributeError, TypeError, ValueError) as exc:
            forcing_issues, forcing_record = _early_phase_a_forcing(
                working,
                source_path=source_path,
                forcing=forcing,
                forcing_snapshot=forcing_snapshot,
            )
            return (
                working,
                PhaseReport(
                    phase="A",
                    issues=[
                        Issue(
                            phase="A",
                            severity=SEVERITY_ERROR,
                            code="A.PIPELINE.DIMENSION_VALIDATION_ERROR",
                            message=f"Invalid vertical layer structure: {exc}",
                            yaml_path="sites",
                            category="STRUCTURE",
                            verdict="incomplete",
                            rule_id="vertical_layer_dimensions",
                        ),
                        *forcing_issues,
                    ],
                    yaml_in=str(source_path) if source_path is not None else None,
                    extra={
                        "rule_evaluations": _with_forcing_record(
                            phase_a._build_phase_a_rule_evaluations(
                                vl_active=vl_active,
                                dimension_error_exc=exc,
                            ),
                            forcing_record,
                        )
                    },
                ),
            )

    forcing_ran, forcing_deferred, forcing_errors, forcing_warnings = (
        _phase_a_forcing_check(
            working,
            source_path=source_path,
            forcing=forcing,
            forcing_snapshot=forcing_snapshot,
        )
    )

    working_no_ref = phase_a._strip_ref_blocks(working)
    missing_params = phase_a.find_missing_parameters_from_schema(
        working_no_ref, _normalised=True
    )
    extra_params = phase_a.find_extra_parameters_from_schema(
        working_no_ref, _normalised=True
    )

    migration_errors: list[str] = []
    if legacy_soil:
        from ...util._forcing import SOIL_CONVERT_HINT  # noqa: PLC0415

        missing_params = [
            entry
            for entry in missing_params
            if not phase_a.is_legacy_soil_path(entry[0])
        ]
        extra_params = [
            path for path in extra_params if not phase_a.is_legacy_soil_path(path)
        ]
        if soil_conflicts:
            migration_errors.append(_soil_contract_conflict_message(soil_conflicts))
        else:
            migration_errors.append(
                f"{phase_a.LEGACY_OBSERVED_SOIL_MESSAGE} {SOIL_CONVERT_HINT}"
            )
    forcing_errors = phase_a._drop_repeated_convert_hint(
        migration_errors, forcing_errors
    )

    issues = phase_a._issues_from_phase_a_state(
        missing_params=missing_params,
        extra_params=extra_params,
        dimension_errors=dimension_errors,
        forcing_errors=forcing_errors,
        nlayer_limit_errors=nlayer_limit_errors,
        forcing_warnings=forcing_warnings,
        migration_errors=migration_errors,
    )
    phase_a_evals = phase_a._build_phase_a_rule_evaluations(
        vl_active=vl_active,
        nlayer_limit_errors=nlayer_limit_errors,
        dimension_errors=dimension_errors,
        forcing_ran=forcing_ran,
        forcing_deferred=forcing_deferred,
        forcing_errors=forcing_errors,
        forcing_warnings=forcing_warnings,
        schema_ran=True,
        missing_params=missing_params,
        extra_params=extra_params,
        migration_errors=migration_errors,
    )
    if findings_out is not None:
        findings_out.update(
            data=working,
            legacy_soil=legacy_soil,
            has_findings=bool(
                missing_params
                or extra_params
                or dimension_errors
                or forcing_errors
                or nlayer_limit_errors
                or forcing_warnings
                or migration_errors
            ),
            dimension_errors=dimension_errors,
            missing_params=missing_params,
            extra_params=extra_params,
        )
    return (
        working,
        PhaseReport(
            phase="A",
            issues=issues,
            yaml_in=str(source_path) if source_path is not None else None,
            extra={"rule_evaluations": phase_a_evals},
        ),
    )


def _render_structure_document(
    source_text: str | None,
    raw_data: Any,
    findings: Mapping[str, Any],
    *,
    mode: str,
) -> str | None:
    """Render the updated YAML the structure check (Phase A) publishes.

    The document is built from the user's own text, so that comments and
    layout survive wherever no canonical form forces a re-serialisation.
    Returns ``None`` when the checks stopped early or there is no source text.
    """
    if source_text is None or not findings:
        return None
    try:
        text, _ = phase_a.prepare_structure_document(
            source_text, thaw_copy(raw_data)
        )
    except (yaml.YAMLError, ValueError):
        return None
    return phase_a.render_structure_document(
        text,
        findings["data"],
        has_findings=findings["has_findings"],
        dimension_errors=findings["dimension_errors"],
        missing_params=findings["missing_params"],
        extra_params=findings["extra_params"],
        mode=mode,
    )


def _render_science_document(data: Any, *, phase_a_performed: bool) -> str:
    """Render the updated YAML the scientific check (Phase B) publishes."""
    return phase_b.create_science_yaml_header(phase_a_performed) + yaml.dump(
        data, default_flow_style=False, sort_keys=False
    )


def _render_consistency_document(previous: str, data: Any) -> str:
    """Render the updated YAML the consistency check (Phase C) publishes.

    Phase C changes the document only to make profile keys canonical; it
    otherwise republishes *previous* under the standard header.
    """
    normalised, hourly = normalise_hourly_profile_keys_in_raw_config(data)
    normalised, ten_minute = normalise_ten_minute_profile_keys_in_raw_config(
        normalised
    )
    if hourly or ten_minute:
        return render_yaml_with_standard_header(normalised)
    return restamp_yaml_header(previous)


def _prepare_typed_model_proxy(
    typed_model: BaseModel | ReadOnlyModelProxy | None,
) -> ReadOnlyModelProxy | None:
    """Return a read-only proxy for Phase B rules, or ``None`` if safe freezing fails."""
    if isinstance(typed_model, ReadOnlyModelProxy):
        return typed_model
    if not isinstance(typed_model, BaseModel):
        return None
    try:
        return freeze_model(typed_model)
    except TypeError:
        return None


def _run_phase_b_in_memory(
    working_data: Any,
    *,
    source_path: Path | None,
    science_fixes: str,
    upstream_has_errors: bool,
    mode: str = "public",
    base_dir: Path | None = None,
    typed_model: BaseModel | ReadOnlyModelProxy | None = None,
) -> tuple[Any, PhaseReport]:
    """Run Phase B scientific checks and optional in-memory adjustments."""
    if not isinstance(working_data, Mapping):
        return (
            working_data,
            PhaseReport(
                phase="B",
                issues=[
                    Issue(
                        phase="B",
                        severity=SEVERITY_ERROR,
                        code="B.PIPELINE.YAML_NOT_MAPPING",
                        message=(
                            "YAML root must be a mapping (got "
                            f"{type(working_data).__name__})"
                        ),
                        category="STRUCTURE",
                    )
                ],
                yaml_in=str(source_path) if source_path is not None else None,
            ),
        )

    data = thaw_copy(working_data)
    effective_fixes = (
        "off" if upstream_has_errors and science_fixes == "apply" else science_fixes
    )

    eval_records = []
    try:
        data = normalise_config(data).data
        resolved_base_dir = (
            base_dir
            if base_dir is not None
            else (source_path.parent if source_path is not None else None)
        )
        model_year, start_date, _end_date, bound_notes = (
            phase_b.resolve_simulation_parameters(
                data,
                resolved_base_dir,
            )
        )
        frozen_typed_model = _prepare_typed_model_proxy(typed_model)
        validation_context = ValidationContext(
            yaml_data=data,
            start_date=start_date,
            model_year=model_year,
            effective_fixes=effective_fixes,
            typed_model=frozen_typed_model,
            profile=mode,
        )
        registry = RulesRegistry(context=validation_context)
        if RulesRegistry.run_validation is not _DEFAULT_RUN_VALIDATION:
            rule_results = registry.run_validation()
            eval_records = []
        else:
            rule_results, eval_records = registry.run_validation_with_records(
                profile=mode
            )
        validation_results = bound_notes + rule_results
    except (ValueError, KeyError, FileNotFoundError, TypeError) as exc:
        error_message = str(exc)
        parts = error_message.split("; ") if ";" in error_message else [error_message]
        validation_results = [
            ValidationResult(
                parameter="model.control",
                site_index=None,
                status="ERROR",
                message=f"Phase B initialization failed: {part.strip()}",
                severity="ERROR",
                category="INITIALIZATION",
            )
            for part in parts
        ]
        issues = [r.to_issue() for r in validation_results]
        return (
            working_data,
            PhaseReport(
                phase="B",
                issues=issues,
                yaml_in=str(source_path) if source_path is not None else None,
            ),
        )

    critical_errors = [r for r in validation_results if r.status == "ERROR"]
    adjustments = []
    suggestions = []
    adjustment_errors: list[ValidationResult] = []
    planner_records: list[RuleEvaluationRecord] = []
    if not critical_errors:
        if effective_fixes == "apply":
            data, adjustments = phase_b.run_scientific_adjustment_pipeline(
                data,
                start_date,
                model_year,
                errors=adjustment_errors,
                records=planner_records,
            )
            if (
                adjustments
                and not adjustment_errors
                and RulesRegistry.run_validation is _DEFAULT_RUN_VALIDATION
            ):
                post_ctx = ValidationContext(
                    yaml_data=data,
                    start_date=start_date,
                    model_year=model_year,
                    effective_fixes=effective_fixes,
                    typed_model=None,
                    profile=mode,
                )
                post_results, eval_records = RulesRegistry(
                    context=post_ctx
                ).run_validation_with_records(profile=mode)
                pre_fix_infos = [
                    r for r in rule_results if r.status == "INFO"
                ]
                post_info_keys = {
                    (r.parameter, r.site_index, r.message)
                    for r in post_results
                    if r.status == "INFO"
                }
                preserved_infos = [
                    r
                    for r in pre_fix_infos
                    if (r.parameter, r.site_index, r.message) not in post_info_keys
                ]
                validation_results = bound_notes + preserved_infos + post_results
        elif effective_fixes == "suggest":
            suggestions = phase_b.collect_science_suggestions(
                data,
                start_date,
                model_year,
                errors=adjustment_errors,
                records=planner_records,
            )
        else:
            planner_records = phase_b._skipped_planner_records()
    else:
        planner_records = phase_b._skipped_planner_records()
    if planner_records:
        eval_records = [*eval_records, *planner_records]
    if adjustment_errors:
        validation_results = [*validation_results, *adjustment_errors]
    has_blocking_result = any(r.status == "ERROR" for r in validation_results)
    has_blocking_eval = any(
        rec.status == "incomplete"
        or (
            rec.status == "completed"
            and (rec.blocks or rec.verdict == "needs_input")
        )
        for rec in eval_records
    )
    if adjustment_errors or has_blocking_result or has_blocking_eval:
        adjustments = []
        data = thaw_copy(working_data) if isinstance(working_data, Mapping) else {}

    issues = [r.to_issue() for r in validation_results]
    issues.extend(phase_b._adjustment_to_issue(a) for a in adjustments)
    if effective_fixes == "suggest":
        issues.extend(s.to_issue() for s in suggestions)
    extra = (
        {"rule_evaluations": [rec.to_dict() for rec in eval_records]}
        if eval_records
        else {}
    )
    return (
        data,
        PhaseReport(
            phase="B",
            issues=issues,
            yaml_in=str(source_path) if source_path is not None else None,
            extra=extra,
        ),
    )


def _run_phase_c_in_memory(
    working_data: Any,
    *,
    source_path: Path | None,
    check_missing_critical_physics: bool = False,
    source_label: str | None = None,
) -> PhaseReport:
    """Run single-pass Phase C Pydantic validation in memory."""
    result = phase_c.validate_phase_c(
        str(source_path) if source_path is not None else None,
        raw_data=deepcopy(working_data)
        if isinstance(working_data, dict)
        else working_data,
        check_missing_critical_physics=check_missing_critical_physics,
        source_label=source_label,
    )
    return PhaseReport(
        phase="C",
        issues=result.issues,
        yaml_in=str(source_path) if source_path is not None else None,
        extra=(
            {"rule_evaluations": [rec.to_dict() for rec in result.rule_evaluations]}
            if result.rule_evaluations
            else {}
        ),
    )


def build_experimental_feature_issues(
    raw_data: Any, *, mode: str, phase: str
) -> list[Issue]:
    """Return experimental-feature policy issues governed by ``CANONICAL_BLOCKING_TABLE``.

    In ``public`` mode, experimental features (STEBBS, snow) block with
    ``SEVERITY_ERROR`` (``MODE.PUBLIC.RESTRICTED_FEATURE``). In ``dev`` mode,
    they emit non-blocking ``SEVERITY_WARNING`` notices
    (``MODE.DEV.EXPERIMENTAL_FEATURE``).
    """
    restrictions = check_public_mode_restrictions(raw_data)
    if not restrictions:
        return []
    if blocking_for_profile("experimental_feature", mode):
        return [
            Issue(
                phase=phase,
                severity=SEVERITY_ERROR,
                code="MODE.PUBLIC.RESTRICTED_FEATURE",
                message=msg,
                yaml_path="model.physics",
                category="POLICY",
                verdict="needs_input",
                rule_id="experimental_features",
            )
            for msg in restrictions
        ]
    return [
        Issue(
            phase=phase,
            severity=SEVERITY_WARNING,
            code="MODE.DEV.EXPERIMENTAL_FEATURE",
            message=f"{msg} (experimental feature enabled in dev mode)",
            yaml_path="model.physics",
            category="POLICY",
            verdict="notice",
            rule_id="experimental_features",
        )
        for msg in restrictions
    ]


def build_experimental_feature_record(
    issues: list[Issue], *, mode: str
) -> RuleEvaluationRecord:
    """Build the ``RuleEvaluationRecord`` for the ``experimental_features`` rule."""
    blocks = bool(issues) and blocking_for_profile("experimental_feature", mode)
    return RuleEvaluationRecord(
        rule_id="experimental_features",
        status="completed",
        verdict=compute_rule_verdict(
            status="completed",
            has_issue=bool(issues),
            fix="none",
            blocks=blocks,
        ),
        blocks=blocks,
        issue_count=len(issues),
    )


def _build_policy_issues(
    raw_data: Any, *, mode_norm: str, first_phase: str
) -> list[Issue]:
    return build_experimental_feature_issues(
        raw_data, mode=mode_norm, phase=first_phase
    )


def _prepend_phase_issues(
    phases: list[PhaseReport],
    issues: list[Issue],
    phase_name: str,
    yaml_in: str | None,
) -> None:
    if phases:
        phases[0].issues = [*issues, *phases[0].issues]
    else:
        phases.append(PhaseReport(phase=phase_name, issues=issues, yaml_in=yaml_in))


def _prepend_rule_evaluations(
    phases: list[PhaseReport],
    records: list[dict[str, Any]],
) -> None:
    if not records or not phases:
        return
    existing = phases[0].extra.get("rule_evaluations", [])
    phases[0].extra["rule_evaluations"] = [
        *records,
        *(list(existing) if isinstance(existing, list) else []),
    ]


def _is_run_ready_completed(
    *,
    pipeline_norm: str,
    forcing_norm: str,
    source_path: Path | None,
    phases: list[PhaseReport],
    working_data: Any = None,
    restart_checked: bool = False,
    backend_checked: bool = False,
) -> bool:
    """Return True only when all four runtime-readiness checks have completed.

    ``run_ready`` requires explicit completion evidence for forcing, period,
    restart, and backend checks (#2348 Tree 2). Because ``ValidationEngine``
    validates configuration and forcing without executing restart or backend
    readiness checks (which belong to the simulation runtime), pure config
    validation retains ``config_runnable`` until runtime readiness checks pass.
    """
    if not (restart_checked and backend_checked):
        return False
    if pipeline_norm != "ABC" or forcing_norm != "on" or source_path is None:
        return False
    phases_ran = {p.phase for p in phases}
    if not {"A", "B", "C"}.issubset(phases_ran):
        return False
    for phase_rep in phases:
        if phase_rep.phase != "A":
            continue
        for issue in phase_rep.issues:
            if (
                phase_a.RUNTIME_FORCING_WARNING in issue.message
                or "RUNTIME" in issue.code.upper()
            ):
                return False
    if isinstance(working_data, Mapping) and phase_a.forcing_file_is_runtime(
        working_data
    ):
        return False
    return True


class ValidationEngine:
    """Single entry point for SUEWS YAML configuration validation.

    Runs phases A (structural completeness), B (scientific consistency), and
    C (Pydantic model validation) in memory by default with zero disk writes.
    Pass ``write_outputs=True`` with a file path to run the transactional
    staged writer that publishes ``updated_<name>.yml``, ``report_<stem>.txt``,
    and ``report_<stem>.json``.
    """

    def _validate_staged(
        self,
        source: str | Path | Mapping[str, Any] | SUEWSConfig | ReadOnlyModelProxy,
        *,
        pipeline_norm: str,
        mode_norm: str,
        forcing_norm: str,
        fixes_norm: str,
        continue_on_error: bool,
        checkpoint: Any = None,
    ) -> ValidationReport:
        if not isinstance(source, (str, Path)):
            raise ValueError(
                "write_outputs=True requires a YAML file path (str or Path)."
            )
        path_str = str(Path(source).resolve())
        entry_text: list[str] = []
        raw_for_policy, _, load_err = _load_source_in_memory(
            path_str, first_phase=pipeline_norm[0], text_out=entry_text
        )
        conversion_notices: list[Issue] = []
        if load_err is None:
            raw_for_policy, _, conversion_notices, load_err = (
                _convert_source_to_current(
                    raw_for_policy,
                    path_str,
                    Path(path_str),
                    first_phase=pipeline_norm[0],
                )
            )
        if load_err is not None:
            return ValidationReport(
                phases=[load_err],
                _render_mode=mode_norm,
                _render_science_fixes=fixes_norm,
                _run_ready_checked=False,
            )
        # The unified run reports a clash once and reads the document
        # without it, as in memory; the legacy staged selectors keep their
        # own reads.
        clashes = find_spelling_clashes(raw_for_policy) if pipeline_norm == "ABC" else []
        policy_issues = _build_policy_issues(
            _without_spelling_clashes(raw_for_policy, clashes),
            mode_norm=mode_norm,
            first_phase=pipeline_norm[0],
        )
        policy_record = build_experimental_feature_record(
            policy_issues, mode=mode_norm
        )
        has_policy_errors = any(
            issue.severity == SEVERITY_ERROR for issue in policy_issues
        )
        if has_policy_errors and not continue_on_error:
            return ValidationReport(
                phases=[
                    PhaseReport(
                        phase=pipeline_norm[0],
                        # The run stops here, so the conversion notice and any
                        # clash (unified run only) are reported with the
                        # policy errors, as in memory.
                        issues=[
                            *conversion_notices,
                            *_spelling_clash_issues(
                                clashes, first_phase=pipeline_norm[0]
                            ),
                            *policy_issues,
                        ],
                        yaml_in=path_str,
                        extra={"rule_evaluations": [policy_record.to_dict()]},
                    )
                ],
                _render_mode=mode_norm,
                _render_science_fixes=fixes_norm,
                _run_ready_checked=False,
            )
        if pipeline_norm == "ABC":
            # The unified run: checked in memory, published once.
            report, document = self._validate_in_memory(
                path_str,
                pipeline_norm=pipeline_norm,
                mode_norm=mode_norm,
                forcing_norm=forcing_norm,
                fixes_norm=fixes_norm,
                continue_on_error=continue_on_error,
                checkpoint=checkpoint,
                want_document=True,
                # The file was read above; the run uses that text.
                source_text=entry_text[0] if entry_text else None,
            )
            staged = publish_validation_outputs(
                path_str,
                report.phases,
                document.text if document is not None else None,
                document.phases if document is not None else (),
                mode=mode_norm,
                science_fixes=fixes_norm,
            )
        else:
            staged = run_pipeline(
                path_str,
                pipeline=pipeline_norm,
                mode=mode_norm,
                forcing=forcing_norm,
                science_fixes=(
                    "off"
                    if has_policy_errors and fixes_norm == "apply"
                    else fixes_norm
                ),
                continue_on_error=continue_on_error,
                prepend_issues=policy_issues or None,
                prepend_rule_evaluations=[policy_record.to_dict()],
                checkpoint=checkpoint,
            )
        staged_phases = list(staged.phases)
        if staged.cleanup_warning:
            evidence_note = (
                f" Evidence preserved at: {staged.evidence_dir}"
                if staged.evidence_dir
                else ""
            )
            cleanup_issue = Issue(
                phase=pipeline_norm[-1],
                severity=SEVERITY_WARNING,
                code="PIPELINE.CLEANUP_WARNING",
                message=f"{staged.cleanup_warning}{evidence_note}",
                category="PIPELINE",
            )
            if staged_phases:
                staged_phases[-1].issues.append(cleanup_issue)
            else:
                staged_phases.append(
                    PhaseReport(
                        phase=pipeline_norm[-1],
                        issues=[cleanup_issue],
                        yaml_in=path_str,
                    )
                )
        return ValidationReport(
            phases=staged_phases,
            _render_mode=mode_norm,
            _render_science_fixes=fixes_norm,
        )

    def validate(
        self,
        source: str | Path | Mapping[str, Any] | SUEWSConfig | ReadOnlyModelProxy,
        *,
        pipeline: str | None = None,
        mode: str = "public",
        forcing: str = "off",
        science_fixes: str = "suggest",
        continue_on_error: bool = True,
        write_outputs: bool = False,
        checkpoint: Any = None,
        _internal: bool = False,
        _preserve_resolved_defaults: bool = False,
    ) -> ValidationReport:
        """Validate *source* and return a structured :class:`ValidationReport`."""
        if pipeline is not None and not _internal:
            warn_legacy_phase_deprecation(
                f"The `pipeline={pipeline!r}` phase selector",
                stacklevel=2,
            )
        pipeline_norm = _normalise_pipeline_arg("ABC" if pipeline is None else pipeline)
        mode_norm = _normalise_mode_arg(mode)
        forcing_norm = _normalise_forcing_arg(forcing)
        fixes_norm = _normalise_science_fixes_arg(science_fixes)

        if write_outputs:
            return self._validate_staged(
                source,
                pipeline_norm=pipeline_norm,
                mode_norm=mode_norm,
                forcing_norm=forcing_norm,
                fixes_norm=fixes_norm,
                continue_on_error=continue_on_error,
                checkpoint=checkpoint,
            )

        report, _ = self._validate_in_memory(
            source,
            pipeline_norm=pipeline_norm,
            mode_norm=mode_norm,
            forcing_norm=forcing_norm,
            fixes_norm=fixes_norm,
            continue_on_error=continue_on_error,
            checkpoint=checkpoint,
            preserve_resolved_defaults=_preserve_resolved_defaults,
        )
        return report

    def _validate_in_memory(
        self,
        source: str | Path | Mapping[str, Any] | SUEWSConfig | ReadOnlyModelProxy,
        *,
        pipeline_norm: str,
        mode_norm: str,
        forcing_norm: str,
        fixes_norm: str,
        continue_on_error: bool,
        checkpoint: Any = None,
        preserve_resolved_defaults: bool = False,
        want_document: bool = False,
        source_text: str | None = None,
    ) -> tuple[ValidationReport, PublishedDocument | None]:
        """Run every requested check in memory, writing nothing.

        Returns the report and, when *want_document* is set and the source
        is a YAML file, the updated YAML that a published run writes: the
        document of the last check that passed (the structure check's
        annotated copy of the user's text, the scientific check's
        serialisation, or the consistency check's restamped copy), with the
        phases that produced a document. It is ``None`` when no check
        produced one.
        """
        first_phase = pipeline_norm[0]
        entry_text: list[str] = []
        raw_data, source_path, load_error = _load_source_in_memory(
            source,
            first_phase=first_phase,
            preserve_resolved_defaults=preserve_resolved_defaults,
            text_out=entry_text,
            source_text=source_text,
        )
        if load_error is None:
            (
                raw_data,
                source_label,
                conversion_issues,
                load_error,
            ) = _convert_source_to_current(
                raw_data, source, source_path, first_phase=first_phase
            )
            if source_label is not None and entry_text:
                # The published document is built from the converted one.
                entry_text[0] = phase_a._dump_yaml_text(raw_data)
        if load_error is not None:
            return (
                ValidationReport(
                    phases=[load_error],
                    _render_mode=mode_norm,
                    _render_science_fixes=fixes_norm,
                    _run_ready_checked=False,
                ),
                None,
            )
        unwrapped_source: Any = (
            _unwrap_model_for_validation(source)
            if isinstance(source, ReadOnlyModelProxy)
            else source
        )

        # A value written in two places is reported once, here, and every
        # check reads the document without the duplicate, so each still
        # judges the rest of it (gh#2671). A clash is an error, not a policy
        # stop.
        clashes = find_spelling_clashes(raw_data)
        clash_issues = _spelling_clash_issues(clashes, first_phase=first_phase)
        checked_data = _without_spelling_clashes(raw_data, clashes)
        feature_issues = _build_policy_issues(
            checked_data, mode_norm=mode_norm, first_phase=first_phase
        )
        policy_record = build_experimental_feature_record(
            feature_issues, mode=mode_norm
        )
        has_policy_errors = any(
            issue.severity == SEVERITY_ERROR
            for issue in (*conversion_issues, *feature_issues)
        )
        policy_issues = conversion_issues + clash_issues + feature_issues
        if has_policy_errors and not continue_on_error:
            return (
                ValidationReport(
                    phases=[
                        PhaseReport(
                            phase=first_phase,
                            issues=policy_issues,
                            yaml_in=str(source_path) if source_path else None,
                            extra={"rule_evaluations": [policy_record.to_dict()]},
                        )
                    ],
                    _render_mode=mode_norm,
                    _render_science_fixes=fixes_norm,
                    _run_ready_checked=False,
                ),
                None,
            )

        phases: list[PhaseReport] = []
        document: str | None = None
        document_phases: list[str] = []
        working_data = checked_data
        has_errors = has_policy_errors or bool(clash_issues)

        if "A" in pipeline_norm:
            findings: dict[str, Any] = {}
            phase_a_out, phase_a_report = _run_phase_a_in_memory(
                checked_data,
                source_path=source_path,
                forcing=forcing_norm,
                findings_out=findings,
            )
            phases.append(phase_a_report)
            if want_document:
                document = _render_structure_document(
                    entry_text[0] if entry_text else None,
                    raw_data,
                    findings,
                    mode=mode_norm,
                )
                if document is not None:
                    document_phases.append("A")
            if not phase_a_report.has_errors:
                working_data = phase_a_out
            has_errors = has_errors or phase_a_report.has_errors

        bound_base_dir: Path | None = (
            source_path.parent if source_path is not None else None
        )
        if bound_base_dir is None:
            yaml_path_attr = getattr(unwrapped_source, "_yaml_path", None)
            if isinstance(yaml_path_attr, (str, Path)) and str(yaml_path_attr).strip():
                bound_base_dir = Path(yaml_path_attr).resolve().parent

        if "B" in pipeline_norm and (not has_errors or continue_on_error):
            phase_b_typed_source: BaseModel | ReadOnlyModelProxy | None = (
                source
                if isinstance(source, ReadOnlyModelProxy)
                else (
                    unwrapped_source
                    if isinstance(unwrapped_source, BaseModel)
                    else None
                )
            )
            phase_b_out, phase_b_report = _run_phase_b_in_memory(
                working_data,
                source_path=source_path,
                science_fixes=fixes_norm,
                upstream_has_errors=has_errors,
                mode=mode_norm,
                base_dir=bound_base_dir,
                typed_model=phase_b_typed_source,
            )
            phases.append(phase_b_report)
            if not phase_b_report.has_errors:
                working_data = phase_b_out
                if want_document and not has_errors:
                    document = _render_science_document(
                        phase_b_out, phase_a_performed="A" in pipeline_norm
                    )
                    document_phases.append("B")
            has_errors = has_errors or phase_b_report.has_errors

        if "C" in pipeline_norm and (not has_errors or continue_on_error):
            phase_c_report = _run_phase_c_in_memory(
                working_data,
                source_path=source_path,
                check_missing_critical_physics="A" not in pipeline_norm,
                source_label=source_label,
            )
            phases.append(phase_c_report)
            if (
                want_document
                and document is not None
                and not has_errors
                and not phase_c_report.has_errors
            ):
                document = _render_consistency_document(document, working_data)
                document_phases.append("C")

        if policy_issues:
            _prepend_phase_issues(
                phases,
                policy_issues,
                first_phase,
                str(source_path) if source_path else None,
            )
        _prepend_rule_evaluations(phases, [policy_record.to_dict()])

        checks_failed = any(p.has_errors for p in phases)
        if (
            pipeline_norm == "ABC"
            and phases
            and (not checks_failed or checkpoint is not None)
        ):
            rt_issues, rt_records = evaluate_runtime_readiness_for_config(
                working_data,
                source_path=source_path,
                forcing=forcing_norm,
                phases=phases,
                checkpoint=checkpoint,
            )
            if rt_issues:
                phases[-1].issues.extend(rt_issues)
            if rt_records:
                existing_evals = phases[-1].extra.get("rule_evaluations", [])
                phases[-1].extra["rule_evaluations"] = [
                    *(list(existing_evals) if isinstance(existing_evals, list) else []),
                    *(rec.to_dict() for rec in rt_records),
                ]
        if pipeline_norm == "ABC" and phases and checks_failed and continue_on_error:
            # Collecting every issue: an error elsewhere must not hide an
            # independent engine-contract error in the configuration itself.
            # Runtime readiness checks the contract only on a clean
            # configuration, so this never repeats its check, with or
            # without a checkpoint.
            phases[-1].issues.extend(
                engine_contract_issues_alongside_errors(
                    working_data,
                    source_path=source_path,
                    reported_messages=[
                        issue.message
                        for phase in phases
                        for issue in phase.issues
                        if issue.severity == SEVERITY_ERROR
                    ],
                )
            )

        return (
            ValidationReport(
                phases=phases,
                _render_mode=mode_norm,
                _render_science_fixes=fixes_norm,
            ),
            PublishedDocument(document, tuple(document_phases))
            if document is not None
            else None,
        )



@dataclass(frozen=True)
class PublishedDocument:
    """The updated YAML a published validation run writes.

    Attributes
    ----------
    text : str
        The complete document, header included.
    phases : tuple of str
        The phases that produced a document, in order; the last one wrote
        *text*.
    """

    text: str
    phases: tuple[str, ...]


def validate_for_publication(
    source: str | Path,
    *,
    mode: str = "public",
    forcing: str = "on",
    science_fixes: str = "suggest",
    continue_on_error: bool = True,
    source_text: str | None = None,
    pipeline: str = "ABC",
) -> tuple[ValidationReport, PublishedDocument | None]:
    """Validate a YAML file in memory and render the updated YAML it publishes.

    The report is the one :func:`validate_config` returns for the same
    arguments; the document is what ``suews validate`` writes as
    ``updated_<name>.yml`` (``None`` when no check produced one). Nothing is
    written: :func:`~supy.data_model.validation.pipeline.orchestrator.publish_validation_outputs`
    writes the files, and ``suews validate --dry-run`` reports the same
    report without writing them.

    *source_text* is the file's text when the caller has already read it
    (the command does, once, at entry); the file is then not opened again.
    *pipeline* is ``"ABC"`` except for the deprecated ``-p C --dry-run``.
    """
    pipeline_norm = _normalise_pipeline_arg(pipeline)
    if pipeline_norm not in {"ABC", "C"}:
        raise ValueError(
            f"validate_for_publication runs pipeline 'ABC' or 'C', not {pipeline!r}"
        )
    return ValidationEngine()._validate_in_memory(
        source,
        pipeline_norm=pipeline_norm,
        mode_norm=_normalise_mode_arg(mode),
        forcing_norm=_normalise_forcing_arg(forcing),
        fixes_norm=_normalise_science_fixes_arg(science_fixes),
        continue_on_error=continue_on_error,
        want_document=True,
        source_text=source_text,
    )


def validate_config(
    source: str | Path | Mapping[str, Any] | SUEWSConfig | ReadOnlyModelProxy,
    *,
    pipeline: str | None = None,
    mode: str = "public",
    forcing: str = "off",
    science_fixes: str = "suggest",
    continue_on_error: bool = True,
    write_outputs: bool = False,
    checkpoint: Any = None,
    _internal: bool = False,
) -> ValidationReport:
    """Validate a SUEWS YAML configuration file, dict, or ``SUEWSConfig`` object.

    Runs completely in memory with zero file writes by default and targets the
    ``config_runnable`` readiness level (``forcing="off"``). Pass
    ``forcing="on"`` with a YAML file path (and optional ``checkpoint``) to
    evaluate full ``run_ready`` readiness (forcing, period, restart, and
    backend). Set ``write_outputs=True`` (with a file path) to publish
    ``updated_<name>.yml``, ``report_<stem>.txt``, and ``report_<stem>.json``
    next to the config.

    Parameters
    ----------
    source : str, pathlib.Path, Mapping, SUEWSConfig, or ReadOnlyModelProxy
        Path to a SUEWS YAML configuration, an in-memory config mapping, an
        already-loaded :class:`~supy.data_model.SUEWSConfig`, or a
        :class:`~supy.data_model.validation.rules.readonly_model.ReadOnlyModelProxy`.
    pipeline : str, optional
        Deprecated phase selector (``"A"``, ``"B"``, ``"C"``, ``"AB"``, ``"AC"``,
        ``"BC"``, or ``"ABC"``). Omit to run the unified validator without a
        deprecation warning.
    mode : str, default "public"
        Validation mode: ``"public"`` (rejects experimental features such as
        STEBBS and snow) or ``"dev"``.
    forcing : str, default "off"
        Forcing and runtime-readiness switch (``"off"`` for ``config_runnable``
        or ``"on"`` for ``run_ready`` checks on a YAML file path).
    science_fixes : str, default "suggest"
        Phase B scientific transformation policy: ``"suggest"``, ``"apply"``,
        or ``"off"``.
    continue_on_error : bool, default True
        Collect every issue: later checks still run after an earlier one
        reports a blocking error, so one run lists everything to correct.
        A check that depends on a field found invalid is recorded as skipped
        (``blocked_by`` on its rule evaluation) rather than failing. Pass
        ``False`` to stop once a stage (structural, scientific or model
        check) has reported a blocking error; the rest of that stage still
        runs.
    write_outputs : bool, default False
        When ``True``, run the staged disk publisher (requires a file path).
    checkpoint : str, pathlib.Path, or SUEWSCheckpoint, optional
        Optional checkpoint to validate for restart readiness.

    Returns
    -------
    ValidationReport
        Structured validation report with ``verdict`` (``cannot_run``,
        ``incomplete``, ``partial``, ``config_runnable``, or ``run_ready``),
        ``is_valid``, ``is_config_runnable``, ``is_run_ready``, ``readiness``,
        ``errors``, ``warnings``, ``suggestions``, ``applied_fixes``,
        ``to_dict()``, and ``to_text()``.
    """
    if pipeline is not None and not _internal:
        warn_legacy_phase_deprecation(
            f"The `pipeline={pipeline!r}` phase selector",
            stacklevel=2,
        )
    return ValidationEngine().validate(
        source,
        pipeline=pipeline,
        mode=mode,
        forcing=forcing,
        science_fixes=science_fixes,
        continue_on_error=continue_on_error,
        write_outputs=write_outputs,
        checkpoint=checkpoint,
        _internal=True,
    )
