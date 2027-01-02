"""Unified in-memory SUEWS configuration validation engine.

Provides :class:`ValidationEngine` and the public top-level
:func:`validate_config` entry point. By default validation runs completely in
memory with zero disk writes, executing the same Phase A (structural), Phase B
(scientific), and Phase C (Pydantic consistency) checks as ``suews validate``.
"""

from __future__ import annotations

from collections.abc import Callable, Collection, Iterable, Mapping, Sequence
from copy import deepcopy
from dataclasses import dataclass, field, replace
from functools import partial
from math import isfinite
import os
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
import warnings

from pydantic import BaseModel
import yaml

from ..._env import logger_supy
from ..core._yaml_io import (
    GraphError, check_renderable_int_values, detached_copy, is_graph_refusal, load_user_yaml,
    snapshot_model,
)
from ..core import exit_gate
from ..core import field_names as ledger
from ..core import shared_build
from ..core.resolution import (
    ResolutionReport,
    UserProvenance,
    capture_provenance_from_document,
    capture_provenance_from_model,
    enrich_provenance_with_model_defaults,
    resolve_config_parameters,
)
from ..core.field_errors import InvalidFieldValue, RuleFinding
from ..core._entry import EntryClash, check_entry_label, scan_entry_clashes as find_spelling_clashes
from ..core.field_names import spellings_of
from ..core.physics_families import (
    coerce_nested_to_flat,
    read_physics_key,
)
from ..core.physics_orthogonal import (
    coerce_orthogonal_to_flat,
    include_qf_token,
    storage_heat_qf_paths,
)
from ..core.physics_written import find_numeric_option_codes, respell_options
from ..core.profile import (
    normalise_hourly_profile_keys_in_raw_config,
    normalise_ten_minute_profile_keys_in_raw_config,
)
from .applicability import (
    _check_physics_enum_entry,
    canonical_switch_path,
    capture_written_paths,
    capture_written_switch_paths,
    decide_rule_applicability,
    thaw_for_source_view,
)
from .closest_release import read_as_closest_release
from .core.yaml_helpers import (
    _is_stebbs_nested_block,
    _legacy_stebbs_master_value,
    _parse_stebbs_enabled_value,
)
from .normalise import normalise_config
from .source_values import REFUSED, read_source
from .pipeline import (
    consistency_checks as phase_c,
    science_checks as phase_b,
    structure_checks as phase_a,
)
from .pipeline.document import deep_freeze, thaw_copy, unwrap_entry
from .pipeline.patch_normaliser import _strict_equal
from .pipeline.orchestrator import (
    input_name_error,
    publish,
    render_yaml_with_standard_header,
    restamp_yaml_header,
)
from .engine_contract import (
    evaluate_engine_contract_alongside_errors,
    not_evaluated_records as not_evaluated_engine_contract_records,
)
from .readiness import (
    fitting_saved_states,
    _resolve_config_model_with_error,
    evaluate_runtime_readiness_for_config,
    missing_run_ready_records,
)
from .catalogue import (
    CANONICAL_BLOCKING_TABLE,
    STATIC_RULE_CATALOGUE,
    RuleEvaluationRecord,
    RulesRegistry,
    ValidationContext,
    ValidationResult,
    blocking_for_profile,
    compute_rule_verdict,
)
from .catalogue.rules_core import MAIN_PASS_LEVELS
from .catalogue.rules_core import (
    invalid_field_result,
    start_failure_message,
)
from .deciding_rules import (
    ON_VALUES,
    decide_on_forcing,
    findings_of,
    judging_once,
    judging_what_was_given,
    records_of,
    rules_alone,
    rules_decide,
)
from .pipeline.report_schema import (
    SEVERITY_ERROR,
    SEVERITY_WARNING,
    Issue,
    PhaseReport,
    ValidationReport,
    drop_findings_within,
    is_invalid_field_finding,
    merge_phase_findings,
    merge_typo_findings,
    populate_blocked_rules,
    public_yaml_path,
    rewrite_written_paths,
)
from .problem_codes import (
    ABSENT_FIELD_CODES,
    FIELD_MISSING,
    INTERNAL_ERROR,
    RULE_FAILED,
)

if TYPE_CHECKING:
    from ...util.converter.yaml_upgrade import NoReleaseFitsError
    from ..configuration.departures import Departure
    from ..core.config import SUEWSConfig
    from .deciding_rules import Report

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

    thawed_physics = thaw_for_source_view(physics)
    restrictions: list[str] = []
    stebbs_enabled = False
    if "stebbs" in thawed_physics:
        raw_stebbs = thawed_physics["stebbs"]
        if _is_stebbs_nested_block(raw_stebbs):
            if "enabled" in raw_stebbs:
                raw_enabled = raw_stebbs["enabled"]
                if isinstance(raw_enabled, Mapping) and not (
                    "value" in raw_enabled and set(raw_enabled) <= {"value", "ref"}
                ):
                    stebbs_enabled = False
                else:
                    try:
                        parsed_enabled = _parse_stebbs_enabled_value(
                            unwrap_entry(raw_enabled)
                        )
                        if (
                            read_source("model.physics.stebbs.enabled", raw_enabled)
                            is not REFUSED
                        ):
                            stebbs_enabled = bool(parsed_enabled)
                    except (ValueError, TypeError):
                        # Defer malformed stebbs.enabled to rule applicability /
                        # the invalid_field_value finding rather than masking it as an
                        # experimental-feature notice.
                        stebbs_enabled = False
        else:
            stebbs_enabled = _legacy_stebbs_master_value(raw_stebbs) in (1, 2)
    if stebbs_enabled:
        restrictions.append("STEBBS is enabled (stebbs.enabled is true)")

    snow_candidate: Any = None
    if any(key in thawed_physics for key in spellings_of("ModelPhysics", "snow_use")):
        raw_snow = next(
            thawed_physics[key]
            for key in spellings_of("ModelPhysics", "snow_use")
            if key in thawed_physics
        )
        try:
            snow_candidate = coerce_nested_to_flat(
                "snow_use", coerce_orthogonal_to_flat("snow_use", raw_snow)
            )
        except (ValueError, TypeError):
            # Defer invalid snow_use/snow values to rule applicability /
            # the invalid_field_value finding rather than emitting policy notices.
            snow_candidate = None
    else:
        try:
            snow_candidate = read_physics_key(thawed_physics, "snow_use")
        except (ValueError, TypeError):
            snow_candidate = None
    if snow_candidate is not None:
        parsed_snow = read_source("model.physics.snow_use", snow_candidate)
        if parsed_snow is not REFUSED and int(parsed_snow) != 0:
            restrictions.append("Snow calculations are enabled (snow_use != 0)")

    return restrictions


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


def _normalise_accept_arg(accept: Sequence[str], fixes_norm: str) -> tuple[str, ...]:
    """Return the names in *accept* once each; one string is one name."""
    names = (accept,) if isinstance(accept, str) else accept
    names = tuple(names) if isinstance(names, Iterable) else (names,)
    if not all(isinstance(name, str) for name in names):
        raise TypeError("accept must be the names of suggestions, as strings.")
    if names and fixes_norm != "suggest":
        raise ValueError(
            f"accept cannot be combined with science_fixes={fixes_norm!r}: it "
            "applies the named suggestions and lists the others."
        )
    return tuple(dict.fromkeys(name.strip() for name in names))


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


def _live_model_field_unread(root: BaseModel, full_path: str) -> bool:
    """Return True when the compiled schema declarations say *full_path* is not read.

    Only a definite ``False`` skips a field: when a switch *full_path* depends
    on has been mutated to an unreadable value, ``is_read`` returns ``None``
    and the field stays checked.
    """
    from .read_conditions import compile_activation_graph, pattern_of  # noqa: PLC0415

    graph = compile_activation_graph()
    if pattern_of(full_path) not in graph.nodes:
        return False
    return graph.is_read(root, full_path) is False


#: Blocks that may be null where the run reads them but does not require them.
#: Any other block is needed to write the configuration out.
_DISPENSABLE_BLOCKS = frozenset({"sites.*.properties.building_archetype"})


def _live_model_block_dispensable(root: BaseModel, full_path: str) -> bool:
    """Return True when the run reads the block at *full_path* but can do without it.

    Its ``required_when`` says so. In doubt the block stays checked.
    """
    from .read_conditions import compile_activation_graph, pattern_of  # noqa: PLC0415

    graph = compile_activation_graph()
    if pattern_of(full_path) not in _DISPENSABLE_BLOCKS:
        return False
    return graph.is_required(root, full_path) is False


def _validate_live_model_shapes(
    model_obj: BaseModel,
    *,
    ref_value_cls: type[Any],
    path: str = "",
    _root: BaseModel | None = None,
) -> list[str]:
    """Recursively reject explicit nulls on non-optional fields and malformed nested shapes.

    Live ``BaseModel`` instances mutated via ``model_copy(update=...)`` or
    ``object.__setattr__`` can carry ``None`` on non-optional non-RefValue
    fields (such as ``sites=None``) or non-model values in nested model slots
    (such as ``initial_states.evetr = 7``). Checking these before running
    pre-dump validators or ``model_dump(exclude_none=True)`` ensures explicit
    nulls are never erased into defaults and malformed shapes never escape as
    ``AttributeError`` / ``TypeError``. Fields declared unread under the
    compiled ``read_when`` schema graph are skipped (gh#2687).
    """
    if isinstance(model_obj, ref_value_cls):
        return []
    root = model_obj if _root is None else _root

    errors: list[str] = []
    for field_name, field_info in type(model_obj).model_fields.items():
        if field_name.startswith("_"):
            continue
        field_path = f"{path}.{field_name}" if path else field_name
        if _live_model_field_unread(root, field_path):
            continue
        val = getattr(model_obj, field_name, None)
        kind, target = _expected_model_or_list_kind(
            field_info.annotation, ref_value_cls=ref_value_cls
        )
        if val is None:
            if (
                not _annotation_allows_none(field_info.annotation)
                and field_info.default is not None
                and not (
                    kind == "model" and _live_model_block_dispensable(root, field_path)
                )
            ):
                errors.append(f"{field_path}: value cannot be null")
            continue

        if kind == "model":
            if isinstance(val, BaseModel):
                errors.extend(
                    _validate_live_model_shapes(
                        val, ref_value_cls=ref_value_cls, path=field_path, _root=root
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
                                    _root=root,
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
                                item,
                                ref_value_cls=ref_value_cls,
                                path=item_path,
                                _root=root,
                            )
                        )
        elif isinstance(val, BaseModel):
            errors.extend(
                _validate_live_model_shapes(
                    val, ref_value_cls=ref_value_cls, path=field_path, _root=root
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
                            _root=root,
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


def _with_non_finite_numbers(value: Any, dumped: Any) -> Any:
    """Return *dumped* with each NaN and infinity that *value* holds.

    JSON has neither, so the dump writes a null for one inside ``{value: ...}``.
    The report would then call the value missing, which a file's report does not.
    """
    from ..core.type import RefValue  # noqa: PLC0415

    if isinstance(value, float):
        return dumped if isfinite(value) else value
    if isinstance(value, RefValue):
        parts = {"value": value.value}
    elif isinstance(value, BaseModel):
        parts = {name: getattr(value, name, None) for name in type(value).model_fields}
    elif isinstance(value, Mapping):
        parts = {str(name): item for name, item in value.items()}
    elif isinstance(value, list) and isinstance(dumped, list):
        return [
            _with_non_finite_numbers(item, entry) for item, entry in zip(value, dumped)
        ]
    else:
        return dumped
    if isinstance(dumped, dict):
        for name in parts.keys() & dumped.keys():
            dumped[name] = _with_non_finite_numbers(parts[name], dumped[name])
    return dumped


def _validate_dict_backed_profile_keys(config_copy: SUEWSConfig) -> None:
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

    raw_py = config_copy.model_dump(mode="python", round_trip=True)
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
    from ..core.site import Site  # noqa: PLC0415
    from ..core.type import RefValue  # noqa: PLC0415

    # The caller has already detached the live model during admission.
    config_copy = config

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
                        code="config.invalid_state",
                        message=msg,
                        yaml_path=msg.partition(":")[0],
                        category="CONFIG_CONSISTENCY",
                        rule_id="invalid_model_state",
                    )
                    for msg in shape_errors
                ],
                yaml_in=None,
            ),
        )

    # As at every export: a starting albedo that loading filled in follows its
    # inputs (gh#3509).
    if exit_gate.should_revalidate(config_copy):
        config_copy._fill_vegetation_albedo()

    validators: list[tuple[str, Any]] = []
    if isinstance(config_copy.sites, list) and all(
        isinstance(site, Site) for site in config_copy.sites
    ):
        validators.extend([
            ("PROFILE_KEY_ERROR", config_copy.validate_hourly_profile_hours),
            ("PROFILE_KEY_ERROR", config_copy.validate_ten_minute_profile_keys),
        ])
    validators.append((
        "PROFILE_KEY_ERROR",
        lambda: _validate_dict_backed_profile_keys(config_copy),
    ))
    validators.append((
        "SENESCENCE_STATE_ERROR",
        config_copy._validate_senescence_states,
    ))
    validators.append((
        "NON_NULL_VALUE_ERROR",
        config_copy.validate_non_null_ref_values,
    ))

    issues: list[Issue] = []
    has_profile_error = False
    _suffix_rule_ids = {
        "PROFILE_KEY_ERROR": "profile_key_error",
        "SENESCENCE_STATE_ERROR": "senescence_state_error",
        "NON_NULL_VALUE_ERROR": "non_null_value_error",
    }
    # The problem each live check reports when it raises a plain error. A
    # null value names its field (``NullValueError``) and is named by the
    # field's read condition instead; the entry below covers a null check
    # that names no field.
    suffix_codes = {
        "PROFILE_KEY_ERROR": "profile.bad_keys",
        "SENESCENCE_STATE_ERROR": "value.invalid",
        "NON_NULL_VALUE_ERROR": FIELD_MISSING,
    }
    for code_suffix, validator in validators:
        if code_suffix == "PROFILE_KEY_ERROR" and has_profile_error:
            continue
        try:
            validator()
        except (ValueError, TypeError, AttributeError) as exc:
            from ..core.field_errors import StructuredRuleError  # noqa: PLC0415

            if code_suffix == "PROFILE_KEY_ERROR":
                has_profile_error = True
            if isinstance(exc, StructuredRuleError):
                for finding in exc.findings:
                    issues.append(
                        Issue(
                            phase=first_phase,
                            severity=SEVERITY_ERROR,
                            code=finding.code,
                            message=finding.message,
                            yaml_path=finding.path,
                            site_index=finding.site_index,
                            category=finding.category or "CONFIG_CONSISTENCY",
                            suggested_value=finding.fix if finding.category else None,
                            rule_id=finding.rule_id,
                        )
                    )
            else:
                from ..core.field_errors import NullValueError, WrongTypeError  # ruff: ignore[import-outside-top-level]
                from .read_conditions import absent_field_code  # ruff: ignore[import-outside-top-level]

                msg = str(exc).strip() or f"{type(exc).__name__}: invalid configuration state"
                issues.append(
                    Issue(
                        phase=first_phase,
                        severity=SEVERITY_ERROR,
                        code=(
                            absent_field_code(exc.path, unresolved=FIELD_MISSING)
                            if isinstance(exc, NullValueError)
                            else exc.code
                            if isinstance(exc, WrongTypeError)
                            else suffix_codes[code_suffix]
                        ),
                        message=msg,
                        category="CONFIG_CONSISTENCY",
                        rule_id=_suffix_rule_ids.get(
                            code_suffix, code_suffix.lower()
                        ),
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
    preserve_resolved_defaults: bool = False,
) -> dict[str, Any]:
    """Serialise an in-memory ``SUEWSConfig`` to a YAML-equivalent dict.

    Mirrors ``SUEWSConfig.to_yaml``: ``round_trip=True`` excludes computed
    fields, ``exclude_none=True`` avoids inapplicable null slots while restoring explicit nulls on
    non-optional fields, private bookkeeping keys are stripped, explicit
    runtime-null ``forcing.file`` is preserved, and unauthored required
    physics defaults are removed using live ``model_fields_set`` unless
    *preserve_resolved_defaults* is True (resolved runtime readiness checks).
    """
    from ..core.type import RefValue  # noqa: PLC0415

    source_for_dump = config if dumped_copy is None else dumped_copy
    raw_data = source_for_dump.model_dump(
        exclude_none=True, mode="json", round_trip=True, warnings=False
    )
    _restore_explicit_and_non_optional_nulls(
        source_for_dump, raw_data, ref_value_cls=RefValue
    )
    raw_data = _with_non_finite_numbers(source_for_dump, raw_data)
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
    else:
        raw_physics = (
            raw_data.get("model", {}).get("physics")
            if isinstance(raw_data.get("model"), dict)
            else None
        )
        if isinstance(raw_physics, dict) and _live_model_field_unread(
            config, "model.physics.ohm_inc_qf"
        ):
            raw_qf = raw_physics.get("ohm_inc_qf")
            if raw_qf is None or (
                isinstance(raw_qf, dict) and raw_qf.get("value") is None
            ):
                raw_physics["ohm_inc_qf"] = 0
    for key in ("_yaml_path", "_auto_generate_annotated", "_yaml_raw"):
        raw_data.pop(key, None)
    if raw_data.get("strict_initial_state_bounds") is True:
        raw_data.pop("strict_initial_state_bounds", None)
    return raw_data


def _capture_mapping(source):
    """Check and detach before the ledger visits each written occurrence."""
    from ...util.converter.yaml_upgrade import _ALIAS_EXPANSION_LIMIT  # ruff: ignore[import-outside-top-level]

    return detached_copy(source, limit=_ALIAS_EXPANSION_LIMIT, copy_leaf=_capture_leaf)


def _capture_leaf(value):
    """Copy one written value, refusing one that no rule could read safely.

    A model becomes the mapping it stands for, captured like any other: rules
    read mappings, so a block written as a model would look absent.
    """
    name = type(value).__name__
    try:
        deep_freeze(value)
    except TypeError as exc:
        raise GraphError(
            f"Cannot check a configuration that holds a value of type {name!r}."
        ) from exc
    captured = thaw_copy(value)
    if not isinstance(captured, BaseModel):
        return captured
    try:
        _mark_nested_edits(captured)
        return _capture_mapping(_dump_written(captured))
    except (ValueError, TypeError, AttributeError) as exc:
        raise GraphError(f"Cannot read the {name} model in this mapping: {exc}") from exc


def _dump_written(value: Any) -> Any:
    """Dump *value* with only the fields that were written."""
    if isinstance(value, BaseModel):
        return value.model_dump(exclude_unset=True, round_trip=True, warnings=False)
    if isinstance(value, list):
        return [_dump_written(item) for item in value]
    if isinstance(value, dict):
        return {key: _dump_written(item) for key, item in value.items()}
    return value


def _mark_nested_edits(value: Any) -> None:
    """Mark a defaulted block as written once something inside it was edited.

    Pydantic marks only the innermost edited field, so a dump of the written
    fields would drop the edit together with its unwritten parent.
    """
    if isinstance(value, (list, dict)):
        for item in value.values() if isinstance(value, dict) else value:
            _mark_nested_edits(item)
    if not isinstance(value, BaseModel):
        return
    for name, info in type(value).model_fields.items():
        item = getattr(value, name)
        _mark_nested_edits(item)
        if name not in value.model_fields_set and isinstance(item, (BaseModel, list, dict)):
            default = info.get_default(call_default_factory=True)
            if not _strict_equal(_dump_written(item), _dump_written(default)):
                value.model_fields_set.add(name)


def _unreadable_file(
    first_phase: str, path: Path, message: str, envelope_error: str
) -> PhaseReport:
    """Report that the file at *path* cannot be used as configuration text."""
    return PhaseReport(
        phase=first_phase,
        issues=[
            Issue(
                phase=first_phase,
                severity=SEVERITY_ERROR,
                code="document.unreadable",
                message=message,
                category="PIPELINE",
                rule_id="read_error",
                _envelope_error=envelope_error,
            )
        ],
        yaml_in=str(path),
    )


#: Entry findings that say the file was not read as YAML: nothing exists at
#: the path, it cannot be read or its name is refused, or its text is not
#: YAML.
_UNREAD_CODES = frozenset(
    {"document.not_found", "document.unreadable", "document.yaml_syntax"}
)


def _source_path(source: str | Path) -> Path:
    """Return the absolute path the loader opens for *source*.

    ``resolve()`` folds ``..`` and follows links. Where it cannot (a link
    loop raises ``RuntimeError`` on Python 3.12 and ``OSError`` later, a NUL
    character in the path ``ValueError``), the absolute path as given is used,
    so reading it reports why.
    """
    path = Path(source)
    try:
        return path.resolve()
    except (OSError, RuntimeError, ValueError):
        return path.absolute()


def _dangling_link_message(path: Path) -> str | None:
    """Say why *path* is a link that cannot be followed to a file, or ``None``.

    A link whose target does not exist is something existing at the path
    given, so it is ``read_error``, not ``file_not_found``. A link loop is
    left to the loader, which reports it as unreadable with the reason.
    """
    # ``os.path`` answers False where ``Path.is_symlink`` raises on Python
    # 3.12 (a directory that cannot be searched, a name that is too long);
    # reading the file then reports why.
    if not os.path.islink(path):
        return None
    try:
        path.stat()
    except FileNotFoundError:
        return f"Cannot follow the link {path}: its target does not exist"
    except OSError:
        return None
    return None


def _refused_file_name(source: Any, first_phase: str) -> PhaseReport | None:
    """Refuse an existing file that is not named ``.yml`` or ``.yaml``.

    The name is judged as given, so a ``config.yml`` link to a file with
    another name is accepted. A link whose target does not exist is
    refused too, whatever its name. A file that does not exist is left for
    the loader to report as not found.
    """
    if not isinstance(source, (str, Path)):
        return None
    # Judge the name as given, but ask whether something exists at the path
    # the loader will open: ``Path`` drops a trailing slash and ``resolve()``
    # folds ``..`` from the text, so ``config.txt/`` and
    # ``nosuchdir/../config.txt`` are judged, not let through.
    path = Path(source)
    dangling = _dangling_link_message(path)
    if dangling is not None:
        return _unreadable_file(
            first_phase, path.absolute(), dangling, "FILE_READ_ERROR"
        )
    message = input_name_error(path)
    if message is None:
        return None
    resolved = _source_path(path)
    # ``os.path.exists`` is False, not an error, for a link loop or where the
    # directory cannot be searched; reading the file then reports why.
    if not os.path.exists(resolved):
        return None
    return _unreadable_file(first_phase, resolved, message, "FILE_READ_ERROR")


def _load_source_in_memory(
    source: str | Path | Mapping[str, Any] | SUEWSConfig,
    *,
    first_phase: str,
    preserve_resolved_defaults: bool = False,
    recover_live: bool = False,
    text_out: list[str] | None = None,
    model_out: list[BaseModel] | None = None,
    source_text: str | None = None,
) -> tuple[Any, Path | None, PhaseReport | None]:
    """Resolve *source* into ``(raw_data, source_path, error_report)`` without writes.

    For a file, the text that was parsed is appended to *text_out* when
    given, so the updated YAML is rendered from exactly what was checked.
    *source_text* is the file's text when the caller has already read it:
    the file is then not opened again (gh#2671).
    """
    from ..core.config import SUEWSConfig, _check_live_label  # noqa: PLC0415

    if isinstance(source, SUEWSConfig):
        try:
            source = snapshot_model(source)
        except GraphError as exc:
            return None, None, _graph_refusal(first_phase, exc)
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
                            code="config.invalid_state",
                            message=f"Could not snapshot configuration safely: {exc}",
                            category="CONFIG_CONSISTENCY",
                            rule_id="invalid_model_state",
                        )
                    ],
                    yaml_in=None,
                ),
            )
        if model_out is not None:
            model_out.append(source)
        # JSON mode can turn a byte-valued label into an apparently valid string.
        try:
            _check_live_label(source)
        except ValueError as exc:
            return None, None, _schema_refusal(first_phase, exc, None)
        with judging_what_was_given():
            validated_copy, pre_dump_err = _validate_suews_config_before_dump(
                source,
                first_phase=first_phase,
            )
        if pre_dump_err is not None and (
            not recover_live
            or any(
                issue.code == "config.invalid_state"
                and ": expected " in issue.message
                for issue in pre_dump_err.issues
            )
            or not isinstance(getattr(validated_copy, "sites", None), list)
            or not isinstance(getattr(validated_copy, "model", None), (BaseModel, Mapping))
        ):
            return None, None, pre_dump_err
        try:
            dumped = _dump_suews_config(
                source,
                dumped_copy=validated_copy,
                preserve_resolved_defaults=preserve_resolved_defaults,
            )
        except (ValueError, TypeError, AttributeError) as exc:
            prior_issues = (
                list(pre_dump_err.issues) if pre_dump_err is not None else []
            )
            return (
                None,
                None,
                PhaseReport(
                    phase=first_phase,
                    issues=[
                        *prior_issues,
                        Issue(
                            phase=first_phase,
                            severity=SEVERITY_ERROR,
                            code="config.invalid_state",
                            message=f"Could not serialise SUEWSConfig: {exc}",
                            category="CONFIG_CONSISTENCY",
                            rule_id="invalid_model_state",
                        ),
                    ],
                    yaml_in=None,
                ),
            )
        return dumped, None, pre_dump_err

    if isinstance(source, Mapping):
        return source, None, None

    if isinstance(source, (str, Path)):
        path = _source_path(source)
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
                            code="document.not_found",
                            message=f"File not found: {exc}",
                            category="PIPELINE",
                            rule_id="file_not_found",
                        )
                    ],
                    yaml_in=str(path),
                ),
            )
        except UnicodeDecodeError as exc:
            return None, path, _unreadable_file(
                first_phase,
                path,
                f"File is not valid UTF-8 text: {path} ({exc})",
                "INVALID_YAML",
            )
        except (OSError, ValueError) as exc:  # ValueError: a NUL character in the path
            return None, path, _unreadable_file(
                first_phase, path, str(exc), "FILE_READ_ERROR"
            )
        if text_out is not None:
            text_out.append(text)
        try:
            loaded = load_user_yaml(text)
        except (yaml.YAMLError, ValueError) as exc:
            if is_graph_refusal(exc):
                return None, path, _graph_refusal(first_phase, exc)
            return (
                None,
                path,
                PhaseReport(
                    phase=first_phase,
                    issues=[
                        Issue(
                            phase=first_phase,
                            severity=SEVERITY_ERROR,
                            code="document.yaml_syntax",
                            message=f"Invalid YAML: {exc}",
                            yaml_path=getattr(exc, "path", None),
                            category="PIPELINE",
                            rule_id="yaml_parse_error",
                            # A duplicated key, named from the document root.
                            _rooted=True,
                        )
                    ],
                    yaml_in=str(path),
                ),
            )
        return loaded, path, None

    raise _unsupported_source(source)


def _unsupported_source(source: Any) -> TypeError:
    return TypeError(
        "source must be a YAML path (str or Path), a mapping, or a SUEWSConfig; "
        f"got {type(source).__name__}"
    )


def _schema_refusal_issues(
    first_phase: str,
    entries: Sequence[tuple[str, str]],
    yaml_in: str | None,
    departures: Sequence[Departure] = (),
) -> PhaseReport:
    """Report a refused label, then each place that fits no release."""
    shared = {
        "phase": first_phase,
        "severity": SEVERITY_ERROR,
        "category": "PIPELINE",
        "verdict": "needs_input",
        "rule_id": "schema_version",
        "_rooted": True,
    }
    issues = [
        Issue(code="document.schema_unsupported", message=message, yaml_path=key, **shared)
        for key, message in entries
    ]
    issues += [
        Issue(code=found.code, message=found.detail, yaml_path=found.path, **shared)
        for found in departures
    ]
    return PhaseReport(phase=first_phase, issues=issues, yaml_in=yaml_in)


def _unfit_cause(exc: ValueError) -> NoReleaseFitsError | None:
    """Return the refusal of a file that fits no release, if that is what *exc* wraps."""
    from ...util.converter.yaml_upgrade import (  # ruff: ignore[import-outside-top-level]
        NoReleaseFitsError,
    )

    return exc.__cause__ if isinstance(exc.__cause__, NoReleaseFitsError) else None


def _schema_refusal(first_phase: str, exc: ValueError, yaml_in: str | None) -> PhaseReport:
    message = str(exc)
    departures = ()
    if (cause := _unfit_cause(exc)) is not None:
        # Each place is a finding of its own, so the first need not list them.
        message = message.replace(str(cause), cause.summary)
        departures = cause.departures
    return _schema_refusal_issues(
        first_phase,
        [(getattr(exc, "key", "schema_version"), message)],
        yaml_in,
        departures,
    )


def _unresolved_after_refusal(refusal: PhaseReport) -> ResolutionReport:
    message = (
        refusal.issues[0].message
        if refusal.issues
        else "configuration could not be loaded for parameter resolution"
    )
    return ResolutionReport(status="unavailable", error=message)


def _with_closest_release_copy(entry: PreparedEntry) -> PreparedEntry | None:
    """Give a refused *entry* a copy that the other checks can read (gh#3116).

    The copy is the file read as the release it is closest to. Returns
    ``None`` when the file cannot be read as that release.
    """
    copy = read_as_closest_release(entry.ranked, entry.unfit)
    if copy is None:
        return None
    entry = _with_first_finding_adding(
        entry,
        f"The other checks read a copy of the file converted as release {entry.unfit.release}; "
        "those that need a place named here were held back.",
    )
    return replace(entry, document=copy.document, written_paths=copy.written, held=copy.held)


def _not_run_sentence(stopped_by: Exception | None) -> str:
    """Say that the other checks did not run, and what else stops the conversion."""
    from ...util.converter.yaml_upgrade import (  # ruff: ignore[import-outside-top-level]
        YamlUpgradeError,
    )

    told = "The other checks were not run on this file."
    if isinstance(stopped_by, YamlUpgradeError):
        told += f" The rest of it cannot be converted either: {stopped_by}"
    return told


def _with_first_finding_adding(entry: PreparedEntry, sentence: str) -> PreparedEntry:
    """Return the refused *entry* with *sentence* at the end of its first finding."""
    head, *places = entry.refusal.issues
    issues = [replace(head, message=f"{head.message} {sentence}"), *places]
    return replace(entry, refusal=replace(entry.refusal, issues=issues))


def _convert_source_to_current(
    raw_data: Any,
    source: Any,
    source_path: Path | None,
    *,
    first_phase: str,
    live_error: PhaseReport | None = None,
) -> tuple[Any, str | None, list[Issue], PhaseReport | None, NoReleaseFitsError | None]:
    """Bring a loaded file or mapping to the current schema, as the loader does.

    Every check then reads the current-schema document, so an older label is
    converted once, by the converter, and nothing later renames a field or
    moves an older form (gh#2671). Returns ``(document, source_label,
    notices, error, unfit)``: a conversion names the label it converted from
    and adds one warning naming it; a label the converter cannot read is an
    error report, with the cause when the file fits no release. Typed
    snapshots must declare the current schema or omit it.
    """
    from ..core.config import (  # noqa: PLC0415
        SUEWSConfig,
        _convert_ranked_to_current,
    )

    if isinstance(source, SUEWSConfig) or not isinstance(
        raw_data, dict
    ):
        return raw_data, None, live_error.issues if live_error else [], None, None
    where = str(source_path) if source_path is not None else "configuration"
    yaml_in = str(source_path) if source_path is not None else None
    try:
        if isinstance(source, SUEWSConfig):
            return raw_data, None, [], None, None
        document, source_label, notice = _convert_ranked_to_current(raw_data, where)
    except InvalidFieldValue as exc:
        issues = [
            replace(invalid_field_result(error).to_issue(), phase=first_phase)
            for error in getattr(exc, "errors", (exc,))
        ]
        return None, None, [], PhaseReport(phase=first_phase, issues=issues, yaml_in=yaml_in), None
    except ValueError as exc:
        return None, None, [], _schema_refusal(first_phase, exc, yaml_in), _unfit_cause(exc)
    if source_label is None:
        return document, None, [], None, None
    return (
        document,
        source_label,
        [
            Issue(
                phase=first_phase,
                severity=SEVERITY_WARNING,
                code="document.schema_older",
                message=notice,
                yaml_path="schema_version",
                category="PIPELINE",
                verdict="notice",
                rule_id="schema_converted",
            )
        ],
        None,
        None,
    )


@dataclass(frozen=True)
class PreparedEntry:
    """One capture shared by policy, diagnostics, staging and readiness."""

    captured: Any = None
    ranked: Any = None
    document: Any = None
    source_label: str | None = None
    notice: tuple[Issue, ...] = ()
    clashes: tuple[EntryClash, ...] = ()
    refusal: PhaseReport | None = None
    written_switch_paths: Mapping[str, str] = field(default_factory=dict)
    written_paths: Mapping[str, str] = field(default_factory=dict)
    invalid: tuple[InvalidFieldValue, ...] = ()
    provenance: UserProvenance | None = None
    #: The refusal of a file that fits no release, which names the closest.
    unfit: NoReleaseFitsError | None = None
    #: The fields that the refusal has named, where *document* is a copy
    #: made for the other checks after it.
    held: tuple[str, ...] = ()

    def entry_issues(self, first_phase: str) -> list[Issue]:
        """Report clashes and rejected winners at their original paths."""
        return [
            *_spelling_clash_issues(self.clashes, first_phase=first_phase),
            *(replace(invalid_field_result(exc).to_issue(), phase=first_phase)
              for exc in self.invalid),
        ]

    @property
    def publication_input(self):
        """Keep the captured spellings until migration changes the layout."""
        return self.document if self.source_label else self.captured


def _graph_refusal(first_phase, exc: GraphError, entry: PreparedEntry | None = None):
    issues = [Issue(
        phase=first_phase,
        severity=SEVERITY_ERROR,
        code="document.invalid",
        message=str(exc),
        category="PIPELINE",
        verdict="needs_input",
        rule_id="invalid_document",
    )]
    if entry is not None:
        issues.extend(entry.entry_issues(first_phase))
    return PhaseReport(phase=first_phase, issues=issues)


def _prepare_validation_entry(
    raw_data: Any,
    source: Any,
    source_path: Path | None,
    *,
    first_phase: str,
    live_error: PhaseReport | None = None,
) -> PreparedEntry:
    """Scan the captured input once and convert only the ranked winners.

    Entry-level legacy version-metadata refusal (not catalogued because it
    runs during document admission before schema resolution, conversion, or
    any post-admission catalogue rule can execute):

    - When it applies: any configuration mapping entering validation that
      declares top-level ``version`` or ``config_version``.
    - What the check says: if ``schema_version`` is also present, report one
      blocking ``document.schema_unsupported`` (``rule_id="schema_version"``)
      finding per conflicting legacy key at its top-level path naming the key
      and instructing the user to remove it or ``schema_version`` (verdict
      ``cannot_run``); without ``schema_version``, report unrecognised legacy
      ``version`` or ``config_version`` values at their top-level key path
      instead of raising ``YamlUpgradeError``.
    """
    yaml_in = str(source_path) if source_path is not None else None
    try:
        # JSON-mode model dumps are already detached. They still need
        # bounded admission, but contain no frozen views to thaw.
        if isinstance(source, BaseModel):
            raw_data = detached_copy(raw_data)
        else:
            raw_data = _capture_mapping(raw_data)
        check_renderable_int_values(raw_data)
    except GraphError as exc:
        return PreparedEntry(refusal=_graph_refusal(first_phase, exc))
    if isinstance(raw_data, Mapping):
        from ...util.converter.yaml_upgrade import (  # ruff: ignore[import-outside-top-level]
            _conflicting_legacy_version_errors,
            _legacy_version_metadata_errors,
        )

        conflict_errors = _conflicting_legacy_version_errors(raw_data)
        if conflict_errors:
            return PreparedEntry(
                refusal=_schema_refusal_issues(first_phase, conflict_errors, yaml_in)
            )
    try:
        check_entry_label(raw_data)
    except ValueError as exc:
        return PreparedEntry(refusal=_schema_refusal(first_phase, exc, yaml_in))
    if isinstance(raw_data, Mapping):
        version_errors = _legacy_version_metadata_errors(raw_data)
        if version_errors:
            return PreparedEntry(
                refusal=_schema_refusal_issues(first_phase, version_errors, yaml_in)
            )
    clashes = ()
    try:
        clashes = _scan_entry(raw_data)
        ranked = _ranked_copy(raw_data, clashes)
    except GraphError as exc:
        entry = PreparedEntry(captured=raw_data, clashes=clashes)
        return replace(entry, refusal=_graph_refusal(first_phase, exc, entry))
    document, label, notices, error, unfit = _convert_source_to_current(
        ranked.document,
        source,
        source_path,
        first_phase=first_phase,
        live_error=live_error,
    )
    written_switch = {**capture_written_switch_paths(ranked.document), **ranked.written}
    written_all = (
        {**capture_written_paths(ranked.document), **written_switch}
        if label is None
        else dict(written_switch)
    )
    doc_provenance = (
        capture_provenance_from_document(document)
        if error is None and not isinstance(source, BaseModel)
        else None
    )
    # A live configuration dumps codes that no user wrote.
    numeric_codes = (
        find_numeric_option_codes(document)
        if error is None and not isinstance(source, BaseModel)
        else ()
    )
    entry = PreparedEntry(
        captured=raw_data, ranked=ranked.document, document=document, source_label=label,
        notice=tuple(notices), clashes=clashes, refusal=error,
        invalid=(*ranked.invalid, *numeric_codes),
        written_switch_paths=written_switch,
        written_paths=written_all,
        provenance=doc_provenance,
        unfit=unfit,
    )
    if error is not None:
        error.issues.extend(entry.entry_issues(first_phase))
    return entry


def _scan_entry(document):
    from ...util.converter.yaml_upgrade import _document_schema  # ruff: ignore[import-outside-top-level]

    return find_spelling_clashes(document, schema=_document_schema(document))


def _parent(document, steps):
    node = document
    for step in steps[:-1]:
        node = node[step]
    return node, steps[-1]


@dataclass(frozen=True)
class _Displaced:
    survivor: str
    key: str
    value: Any
    authored: str


@dataclass(frozen=True)
class RankedEntry:
    """A clash-free reading and the provenance of displaced switches."""

    document: Any
    invalid: tuple[InvalidFieldValue, ...] = ()
    written: Mapping[str, str] = field(default_factory=dict)


def _displaced_ohm(document, losses) -> _Displaced | None:
    """Select the leaf before discarding a competing storage selector."""
    prefix = "model.physics."
    parents = spellings_of("ModelPhysics", "storage_heat")
    if not any(prefix + parent in losses for parent in parents):
        return None
    model = document.get("model") if isinstance(document, Mapping) else None
    physics = model.get("physics") if isinstance(model, Mapping) else None
    if not isinstance(physics, Mapping):
        return None
    current, legacy, _ = storage_heat_qf_paths(physics)
    nested = current + legacy
    if not nested:
        return None
    parent = nested[0].split(".", 1)[0]
    survivor = losses.get(prefix + parent)
    if not survivor:
        return None
    authored = prefix + nested[0]
    source, key = _parent(document, authored.split("."))
    return _Displaced(survivor.removeprefix(prefix), key, thaw_copy(source[key]), authored)


def _preserve_ohm_winner(working, displaced: _Displaced, written) -> InvalidFieldValue | None:
    """Check a displaced leaf before moving it to either survivor shape."""
    value = displaced.value
    if displaced.key == "include_qf":
        value = include_qf_token(value)
        if value is None:
            return InvalidFieldValue(
                displaced.authored,
                "expects a boolean or one of 'include'/'exclude'.",
                code="scheme.unknown_name",
            )
    else:
        invalid = _check_physics_enum_entry(
            "model.physics.ohm_inc_qf", "ohm_inc_qf", value, displaced.authored
        )
        if invalid is not None:
            return invalid

    written["model.physics.ohm_inc_qf"] = displaced.authored
    physics = working["model"]["physics"]
    storage = physics[displaced.survivor]
    if (
        isinstance(storage, dict)
        and set(storage) <= {"ohm", "ref"}
        and isinstance(storage.get("ohm"), dict)
        and "value" not in storage["ohm"]
    ):
        storage["ohm"][displaced.key] = displaced.value
        return None

    if isinstance(storage, dict) and "scheme" in storage and set(storage) <= {"scheme", "ref"}:
        physics[displaced.survivor] = {
            "value": storage["scheme"],
            **({"ref": storage["ref"]} if "ref" in storage else {}),
        }
    physics["ohm_inc_qf"] = value
    return None


def _ranked_copy(document: Any, clashes: tuple[EntryClash, ...]) -> RankedEntry:
    """Remove explicit losers, preserving selected leaves before parent removal."""
    working = thaw_copy(document)
    if not clashes:
        return RankedEntry(working)
    losses = {path: clash.keep for clash in clashes for path in clash.removals}
    displaced = _displaced_ohm(document, losses)
    targets = [clash.target(path) for clash in clashes for path in clash.removals]
    for steps in sorted(targets, key=len, reverse=True):
        node, key = _parent(working, steps)
        node.pop(key, None)

    written = {}
    invalid = _preserve_ohm_winner(working, displaced, written) if displaced else None
    for clash in clashes:
        if not clash.keep:
            continue
        item = clash.ledger_clash
        if item is None or "." not in item.field:
            continue
        block, leaf = item.field.split(".", 1)
        # Only unguarded folds preserve the raw value. Scalar master switches
        # must reach their historical decomposition handler in place.
        if leaf not in ledger.folded_leaves(item.owner, block).values():
            continue
        parent, _ = _parent(working, (*item.steps, block))
        nested = parent.get(block)
        if ledger.is_fold_block_mapping(item.owner, block, nested) and leaf not in nested:
            node, key = _parent(working, clash.target(clash.keep))
            if key in node:
                nested[leaf] = node.pop(key)
                canonical = f"{item.location}.{item.field}" if item.location else item.field
                written[canonical] = clash.keep
    return RankedEntry(working, (invalid,) if invalid is not None else (), written)


def _spelling_clash_issues(
    clashes: tuple[EntryClash, ...],
    *,
    first_phase: str,
) -> list[Issue]:
    """One error for each clash in *clashes* (from :func:`find_spelling_clashes`).

    The entry reports every clash here, once (gh#2671, gh#2690); the checks
    read the document without the duplicates (:func:`_ranked_copy`).
    """
    return [
        Issue(
            phase=first_phase,
            severity=SEVERITY_ERROR,
            code="field.spelling_clash",
            message=str(clash.error),
            yaml_path=clash.path,
            category="PIPELINE",
            verdict="needs_input",
            rule_id="spelling_clash",
        )
        for clash in clashes
    ]


def _phase_a_forcing_check(
    working: Any,
    *,
    source_path: Path | None,
    forcing: str,
    forcing_snapshot: Any,
    physics_known: bool = True,
    facts_out: list[dict[str, Any]] | None = None,
    alone_out: list[Report] | None = None,
) -> tuple[bool, bool, bool, list[str | Issue], list[str | Issue]]:
    """Run Phase A's forcing check: ``(ran, deferred, blocked, errors, warnings)``.

    It reads the forcing entry from the user's own data, so it runs even when
    a structural check has stopped Phase A early.  When the physics block
    could not be normalised (*physics_known* false), the file itself is still
    checked but the column requirements of the physics options are not.
    *facts_out* gets the facts about each file, for :func:`_doubt_forcing_again`, and
    *alone_out* what the rules say on each that stand beside no function.
    """
    forcing_ran = forcing == "on" and source_path is not None
    if not forcing_ran:
        return False, False, False, [], []
    physics_config = None
    if physics_known and isinstance(working, dict):
        model = working.get("model")
        if isinstance(model, dict):
            physics_config = model.get("physics")
    doubts: list[RuleFinding] = []
    alone: list[Report] = [] if alone_out is None else alone_out
    forcing_errors, forcing_paths = phase_a.validate_forcing_data(
        str(source_path),
        physics=physics_config,
        _preloaded_user_data=forcing_snapshot,
        document=working if physics_known else None,
        doubts_out=doubts,
        facts_out=facts_out,
        alone_out=alone,
    )
    forcing_deferred = False
    forcing_warnings: list[str | Issue] = [
        _forcing_issue(finding, working, SEVERITY_WARNING) for finding in doubts
    ]
    if phase_a.forcing_file_is_runtime(working):
        forcing_deferred = True
        forcing_warnings.append(phase_a.RUNTIME_FORCING_WARNING)
    forcing_blocked = (
        not forcing_deferred and not forcing_errors and forcing_paths is None
    )
    return (
        forcing_ran,
        forcing_deferred,
        forcing_blocked,
        [*forcing_errors, *_refusals(alone, working)],
        forcing_warnings,
    )


def _refusals(alone: Iterable[Report], document: Mapping[str, Any]) -> list[Issue]:
    """Return why the run cannot go ahead, by the rules on the forcing that stand alone."""
    return [
        _forcing_issue(finding, document, SEVERITY_ERROR)
        for report in alone
        for finding in findings_of(report.findings, document, "cannot run")
    ]


def _records_alone(
    records: Iterable[Mapping[str, Any]], alone: Sequence[Report]
) -> list[dict[str, Any]]:
    """Return the records of the rules on the forcing file that stand alone.

    *records* are those of the other checks. Where no file could be judged, such a rule
    waits for the same as ``forcing_data``. One under the id of another check is counted
    there.
    """
    from .forcing_facts import FORCING  # ruff: ignore[import-outside-top-level]

    if not rules_decide():
        return []
    others = {record["rule_id"]: record for record in records}
    checked = others["forcing_data"]
    unheard = (
        ("blocked", "upstream_failed")
        if checked["status"] == "completed"
        else (checked["status"], checked["reason"])
    )
    return [
        record.to_dict()
        for record in records_of(rules_alone(FORCING), alone, unheard)
        if record.rule_id not in others
    ]


def _forcing_issue(
    finding: RuleFinding, document: Mapping[str, Any], severity: str
) -> Issue:
    """Return the issue for what a rule finds in a forcing file, or there at a site."""
    from .rules.site_kernels import (  # ruff: ignore[import-outside-top-level]
        effective_site_gridiv,
    )

    index = finding.site_index
    return Issue(
        phase="A",
        severity=severity,
        code=finding.code,
        message=finding.message,
        yaml_path=finding.path,
        site_index=index,
        site_gridid=(
            None if index is None else effective_site_gridiv(document["sites"][index])
        ),
        category=finding.category,
        suggested_value=finding.fix,
        verdict="needs_input" if severity == SEVERITY_ERROR else "notice",
        rule_id=finding.rule_id,
    )


def _doubt_forcing_again(
    phase_a_report: PhaseReport,
    document: Mapping[str, Any],
    files: Sequence[Mapping[str, Any]],
) -> None:
    """Judge the doubts about the forcing again, on a *document* with corrections.

    Phase B judges its own rules again after a correction. Here the time zone of a site
    may have been corrected. *files* has the facts about each file, which stay the same.
    What the rules that stand alone say is judged again too.
    """
    from .forcing_facts import FORCING  # ruff: ignore[import-outside-top-level]

    doubts: list[RuleFinding] = []
    alone: list[Report] = []
    for facts in files:
        decide_on_forcing([], document, facts, doubts_out=doubts, alone_out=alone)
    own = {bound.rule.rule_id for bound in rules_alone(FORCING)} - {"forcing_data"}
    # Of files that were read, all warnings are doubts.
    kept = [
        issue
        for issue in phase_a_report.issues
        if (issue.rule_id, issue.severity) != ("forcing_data", SEVERITY_WARNING)
        and issue.rule_id not in own
    ]
    phase_a_report.issues = [
        *kept,
        *(i for i in _refusals(alone, document) if i.rule_id in own),
        *(_forcing_issue(finding, document, SEVERITY_WARNING) for finding in doubts),
    ]
    others = [r for r in phase_a_report.rule_evaluations if r["rule_id"] not in own]
    phase_a_report.extra["rule_evaluations"] = [*others, *_records_alone(others, alone)]
    count = sum(i.rule_id == "forcing_data" for i in phase_a_report.issues)
    for record in phase_a_report.rule_evaluations:
        if record["rule_id"] == "forcing_data":
            record["issue_count"] = count
            record["verdict"] = "notice" if count else None


def _early_phase_a_forcing(
    working: Any,
    *,
    source_path: Path | None,
    forcing: str,
    forcing_snapshot: Any,
    physics_known: bool = True,
) -> tuple[list[Issue], list[dict]]:
    """Run the forcing check for an early Phase A stop: issues and its records."""
    alone: list[Report] = []
    ran, deferred, blocked, errors, warnings = _phase_a_forcing_check(
        working,
        source_path=source_path,
        forcing=forcing,
        forcing_snapshot=forcing_snapshot,
        physics_known=physics_known,
        alone_out=alone,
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
            forcing_enabled=(forcing == "on"),
            forcing_deferred=deferred,
            forcing_blocked=blocked,
            forcing_errors=errors,
            forcing_warnings=warnings,
        )
        if rec.get("rule_id") == "forcing_data"
    )
    return issues, [record, *_records_alone([record], alone)]


def _with_forcing_records(
    records: list[dict], forcing_records: list[dict]
) -> list[dict]:
    """Replace the ``forcing_data`` record in *records* with the first of the others."""
    record, *more = forcing_records
    kept = [record if rec.get("rule_id") == "forcing_data" else rec for rec in records]
    return [*kept, *more]


def _run_phase_a_in_memory(
    raw_data: Any,
    *,
    source_path: Path | None,
    forcing: str,
    findings_out: dict[str, Any] | None = None,
    written_switch_paths: Mapping[str, str] | None = None,
    invalid_fields_out: dict[str, InvalidFieldValue] | None = None,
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
                        code="document.not_mapping",
                        message=(
                            "YAML root must be a mapping (got "
                            f"{type(raw_data).__name__})"
                        ),
                        category="STRUCTURE",
                        rule_id="yaml_not_mapping",
                    )
                ],
                yaml_in=str(source_path) if source_path is not None else None,
                extra={
                    "rule_evaluations": phase_a._build_phase_a_rule_evaluations(
                        stop_reason="parse_failed"
                    )
                },
            ),
        )

    working = thaw_copy(raw_data)
    gridiv_applies, gridiv_issues = phase_a._evaluate_site_gridiv_unique(working)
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
        forcing_issues, forcing_records = _early_phase_a_forcing(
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
                        code="document.normalisation_failed",
                        message=str(exc),
                        yaml_path="model.physics",
                        category="STRUCTURE",
                        verdict="needs_input",
                        rule_id="normalisation_error",
                    ),
                    *gridiv_issues,
                    *forcing_issues,
                ],
                yaml_in=str(source_path) if source_path is not None else None,
                extra={
                    "rule_evaluations": _with_forcing_records(
                        phase_a._build_phase_a_rule_evaluations(
                            stop_reason="upstream_failed",
                            gridiv_checked=True,
                            gridiv_applies=gridiv_applies,
                            gridiv_issues=gridiv_issues,
                        ),
                        forcing_records,
                    )
                },
            ),
        )

    try:
        if (
            phase_a._vertical_layers_active_in_phase_a
            is not phase_a._DEFAULT_VERTICAL_LAYERS_ACTIVE_IN_PHASE_A
        ):
            vl_active = bool(phase_a._vertical_layers_active_in_phase_a(working))
            vl_blocked_by: tuple[str, ...] = ()
        else:
            vl_decision, vl_invalid = phase_a._vertical_layers_applicability_in_phase_a(
                working, written_paths=written_switch_paths
            )
            if invalid_fields_out is not None:
                for path, exc in vl_invalid.items():
                    invalid_fields_out.setdefault(path, exc)
            vl_active = vl_decision.value == "applies"
            vl_blocked_by = vl_decision.blocked_by
        nlayer_limit_errors = (
            phase_a.validate_nlayer_limit(working) if vl_active else []
        )
    except Exception as exc:
        from .catalogue.rules_core import (  # noqa: PLC0415
            RuleEvaluationRecord,
        )

        gridiv_rec = next(
            rec
            for rec in phase_a._build_phase_a_rule_evaluations(
                gridiv_checked=True,
                gridiv_applies=gridiv_applies,
                gridiv_issues=gridiv_issues,
            )
            if rec["rule_id"] == "site_gridiv_unique"
        )
        forcing_issues, forcing_records = _early_phase_a_forcing(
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
                        code=RULE_FAILED,
                        message=f"Could not work out which inputs are active: {exc}",
                        yaml_path="model.physics",
                        category="INTERNAL_ERROR",
                        verdict="incomplete",
                        rule_id="vertical_layer_dimensions",
                    ),
                    *gridiv_issues,
                    *forcing_issues,
                ],
                yaml_in=str(source_path) if source_path is not None else None,
                extra={
                    "rule_evaluations": [
                        RuleEvaluationRecord(
                            rule_id="schema_completeness",
                            status="blocked",
                            reason="upstream_failed",
                        ).to_dict(),
                        RuleEvaluationRecord(
                            rule_id="vertical_layer_dimensions",
                            status="incomplete",
                            error=f"{type(exc).__name__}: {exc}",
                        ).to_dict(),
                        gridiv_rec,
                        *forcing_records,
                    ]
                },
            ),
        )
    dimension_errors = []
    if vl_active and nlayer is not None:
        try:
            working, dimension_errors = phase_a.validate_nlayer_dimensions(
                working, nlayer, per_site=True
            )
        except (AttributeError, TypeError, ValueError) as exc:
            forcing_issues, forcing_records = _early_phase_a_forcing(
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
                            code=RULE_FAILED,
                            message=f"Invalid vertical layer structure: {exc}",
                            yaml_path="sites",
                            category="STRUCTURE",
                            verdict="incomplete",
                            rule_id="vertical_layer_dimensions",
                        ),
                        *gridiv_issues,
                        *forcing_issues,
                    ],
                    yaml_in=str(source_path) if source_path is not None else None,
                    extra={
                        "rule_evaluations": _with_forcing_records(
                            phase_a._build_phase_a_rule_evaluations(
                                stop_reason="upstream_failed",
                                vl_checked=True,
                                vl_active=vl_active,
                                dimension_error_exc=exc,
                                gridiv_checked=True,
                                gridiv_applies=gridiv_applies,
                                gridiv_issues=gridiv_issues,
                            ),
                            forcing_records,
                        )
                    },
                ),
            )

    forcing_facts: list[dict[str, Any]] = []
    forcing_alone: list[Report] = []
    forcing_ran, forcing_deferred, forcing_blocked, forcing_errors, forcing_warnings = (
        _phase_a_forcing_check(
            working,
            source_path=source_path,
            forcing=forcing,
            forcing_snapshot=forcing_snapshot,
            facts_out=forcing_facts,
            alone_out=forcing_alone,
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
        gridiv_issues=gridiv_issues,
    )
    phase_a_evals = phase_a._build_phase_a_rule_evaluations(
        vl_checked=True,
        vl_active=vl_active,
        vl_blocked_by=vl_blocked_by,
        nlayer_limit_errors=nlayer_limit_errors,
        dimension_errors=dimension_errors,
        forcing_ran=forcing_ran,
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
    phase_a_evals += _records_alone(phase_a_evals, forcing_alone)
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
                or gridiv_issues
            ),
            dimension_errors=dimension_errors,
            missing_physics=[item for item in missing_params if item[2]],
            extra_params=extra_params,
            forcing_facts=forcing_facts,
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


def _restore_publication_physics(data: Any, publication_input: Any) -> Any:
    """Restore unflattened ``model.physics`` spellings before YAML publication.

    Phase A/B checking collapses readable physics selectors (such as
    ``net_radiation.narp.ldown``, ``storage_heat.ohm.include_qf``,
    ``kdown_split_method.constant.sw_dn_direct_frac``, ``emissions``) for rule
    evaluation, while Phase B/C adjustments never edit ``model.physics``.
    Re-attaching the pre-flattened ``model.physics`` section from
    *publication_input* preserves authored and migrated spellings verbatim
    without lossy reverse-reconstruction (gh#2690).
    """
    if not isinstance(data, Mapping) or not isinstance(publication_input, Mapping):
        return data
    pub_model = publication_input.get("model")
    data_model = data.get("model")
    if not isinstance(pub_model, Mapping) or not isinstance(data_model, Mapping):
        return data
    if "physics" not in pub_model:
        return data
    out = dict(data)
    out_model = dict(data_model)
    out_model["physics"] = thaw_copy(pub_model["physics"])
    out["model"] = out_model
    # A live configuration carries option codes, which a file cannot (gh#2913).
    if find_numeric_option_codes(out):
        respell_options(out)
    return out


def _render_structure_document(
    source_text: str | None,
    raw_data: Any,
    findings: Mapping[str, Any],
    *,
    mode: str,
    phases: Sequence[PhaseReport],
) -> str | None:
    """Render the updated YAML the structure check (Phase A) publishes.

    The document is built from the user's own text, so that comments and
    layout survive wherever no canonical form forces a re-serialisation.
    Returns ``None`` when the checks stopped early or there is no source text.
    """
    if source_text is None or not findings:
        return None
    try:
        text, publication_data = phase_a.prepare_structure_document(
            source_text, thaw_copy(raw_data)
        )
    except (yaml.YAMLError, ValueError):
        return None
    missing = findings["missing_physics"]
    if missing:
        # A rename can fill the gap. Any rule can own a remaining omission.
        absent = {
            issue.yaml_path
            for phase in phases
            for issue in phase.issues
            if issue.code in ABSENT_FIELD_CODES
        }
        missing = [item for item in missing if item[0] in absent]
    return phase_a.render_structure_document(
        text,
        findings["data"],
        has_findings=findings["has_findings"],
        dimension_errors=findings["dimension_errors"],
        missing_params=missing,
        extra_params=findings["extra_params"],
        mode=mode,
        publication_data=publication_data,
    )


def _render_science_document(
    data: Any,
    *,
    phase_a_performed: bool,
    publication_input: Any = None,
    source_text: str | None = None,
) -> str:
    """Render the updated YAML the scientific check (Phase B) publishes."""
    render_data = _restore_publication_physics(data, publication_input)
    rendered = yaml.dump(render_data, default_flow_style=False, sort_keys=False)
    header = phase_b.create_science_yaml_header(phase_a_performed)
    if source_text and "#" in source_text:
        clean_source = source_text.removeprefix(header).removeprefix(
            header.replace("\n", "\r\n")
        )
        rendered = phase_a._retain_migration_comments(clean_source, rendered)
    return header + rendered


def _render_consistency_document(
    previous: str,
    data: Any,
    *,
    publication_input: Any = None,
    source_text: str | None = None,
) -> str:
    """Render the updated YAML the consistency check (Phase C) publishes.

    Phase C changes the document only to make profile keys canonical; it
    otherwise republishes *previous* under the standard header.
    """
    normalised, hourly = normalise_hourly_profile_keys_in_raw_config(data)
    normalised, ten_minute = normalise_ten_minute_profile_keys_in_raw_config(
        normalised
    )
    if hourly or ten_minute:
        render_data = _restore_publication_physics(normalised, publication_input)
        return render_yaml_with_standard_header(
            render_data, source_text=source_text
        )
    return restamp_yaml_header(previous)


def _leaves_corrections(found: ValidationResult | Issue) -> bool:
    """Return whether an error is that a value is missing, as a rule kept as data says.

    It does not make the corrections of other values wrong.
    """
    return found.rule_id == ON_VALUES and found.code in ABSENT_FIELD_CODES


def _run_phase_b_in_memory(
    working_data: Any,
    *,
    source_path: Path | None,
    science_fixes: str,
    upstream_has_errors: bool,
    accepted: frozenset[str] | None = None,
    collect_all: bool = False,
    mode: str = "public",
    base_dir: Path | None = None,
    written_switch_paths: Mapping[str, str] | None = None,
    user_set_paths: frozenset[str] | None = None,
    applied_fix_paths_out: set[str] | None = None,
    held_paths: Sequence[str] = (),
    saved_states: Any = None,
    saved_file: str | None = None,
) -> tuple[Any, PhaseReport]:
    """Run Phase B scientific checks and optional in-memory adjustments.

    A rule that reads one of *held_paths* is held back. The suggestions called
    *accepted* are applied: the rules first judge the document as before
    ``apply``, so that an error a suggestion corrects does not hold it back,
    and then as in ``suggest``, so that one not accepted is still reported.
    """
    if accepted is not None:
        science_fixes = "apply"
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
                collect_all=collect_all,
            )
        )
        validation_context = ValidationContext(
            yaml_data=data,
            start_date=start_date,
            model_year=model_year,
            effective_fixes=effective_fixes,
            profile=mode,
            written_switch_paths=written_switch_paths,
            user_set_paths=user_set_paths,
            saved_states=saved_states,
            saved_file=saved_file,
        )
        registry = RulesRegistry(
            context=validation_context, levels=MAIN_PASS_LEVELS
        )
        rule_results, eval_records = registry.run_validation_with_records(
            profile=mode,
            invalid_paths=[
                *held_paths,
                *(r.path for r in bound_notes if r.status == "ERROR" and r.path),
            ],
        )
        validation_results = bound_notes + rule_results
    except (ValueError, KeyError, FileNotFoundError, TypeError) as exc:
        from ..core.field_errors import StructuredRuleError  # noqa: PLC0415

        if isinstance(exc, StructuredRuleError):
            validation_results = [
                ValidationResult(
                    parameter=finding.path or "model.control",
                    path=finding.path or "model.control",
                    site_index=finding.site_index,
                    status="ERROR",
                    message=start_failure_message(finding.rule_id, finding.message),
                    severity="ERROR",
                    category="INITIALIZATION",
                    code=finding.code,
                    rule_id=finding.rule_id,
                )
                for finding in exc.findings
            ]
        else:
            validation_results = [
                ValidationResult(
                    parameter="model.control",
                    site_index=None,
                    status="ERROR",
                    message=start_failure_message(None, exc),
                    severity="ERROR",
                    category="INITIALIZATION",
                    code="validator.init_failed",
                    rule_id="validation_initialization",
                )
            ]
        issues = [
            r.to_issue()
            for r in validation_results
            if (r.severity or r.status or "").upper() != "PASS"
        ]
        return (
            working_data,
            PhaseReport(
                phase="B",
                issues=issues,
                yaml_in=str(source_path) if source_path is not None else None,
            ),
        )

    # A correction may fill in a value that is missing; what is left then counts below.
    critical_errors = [
        r
        for r in validation_results
        if r.status == "ERROR" and r.rule_id != ON_VALUES
    ]
    already_reported_paths = frozenset(
        r.path or r.parameter
        for r in validation_results
        if is_invalid_field_finding(r)
    )
    adjustments = []
    suggestions = []
    adjustment_errors: list[ValidationResult] = []
    planner_records: list[RuleEvaluationRecord] = []
    if not critical_errors:
        if effective_fixes == "apply":
            if accepted is not None:
                data, adjustments, suggestions = phase_b.run_accepted_suggestions(
                    data,
                    accepted,
                    start_date,
                    model_year,
                    adjustment_errors,
                    planner_records,
                    written_paths=written_switch_paths,
                    already_reported_paths=already_reported_paths,
                    continued=saved_states is not None,
                )
                effective_fixes = "suggest"
            else:
                data, adjustments = phase_b.run_scientific_adjustment_pipeline(
                    data,
                    start_date,
                    model_year,
                    errors=adjustment_errors,
                    records=planner_records,
                    written_paths=written_switch_paths,
                    already_reported_paths=already_reported_paths,
                    continued=saved_states is not None,
                )
            if adjustments and not any(r.status == "ERROR" for r in adjustment_errors):
                post_ctx = ValidationContext(
                    yaml_data=data,
                    start_date=start_date,
                    model_year=model_year,
                    effective_fixes=effective_fixes,
                    profile=mode,
                    written_switch_paths=written_switch_paths,
                    user_set_paths=user_set_paths,
                    saved_states=saved_states,
                    saved_file=saved_file,
                )
                post_results, eval_records = RulesRegistry(
                    context=post_ctx, levels=MAIN_PASS_LEVELS
                ).run_validation_with_records(profile=mode)
                # Before accepted suggestions, a note can announce a change
                # that was not accepted; the second pass reports it.
                pre_fix_infos = [
                    r
                    for r in rule_results
                    if r.status == "INFO" and accepted is None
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
                written_paths=written_switch_paths,
                already_reported_paths=already_reported_paths,
                continued=saved_states is not None,
            )
        else:
            invalid_start_paths = tuple(
                dict.fromkeys(
                    r.path
                    for r in bound_notes
                    if r.status == "ERROR" and r.path and "start_time" in r.path
                )
            )
            planner_records, planner_notices = (
                phase_b.evaluate_skipped_planner_applicability(
                    data,
                    start_date,
                    written_paths=written_switch_paths,
                    already_reported_paths=already_reported_paths,
                    skip_reason=(
                        "disabled" if science_fixes == "off" else "upstream_failed"
                    ),
                    invalid_start_paths=invalid_start_paths,
                )
            )
            adjustment_errors.extend(planner_notices)
    else:
        invalid_start_paths = tuple(
            dict.fromkeys(
                r.path
                for r in bound_notes
                if r.status == "ERROR" and r.path and "start_time" in r.path
            )
        )
        planner_records, planner_notices = (
            phase_b.evaluate_skipped_planner_applicability(
                data,
                start_date,
                written_paths=written_switch_paths,
                already_reported_paths=already_reported_paths,
                skip_reason=(
                    "disabled" if science_fixes == "off" else "upstream_failed"
                ),
                invalid_start_paths=invalid_start_paths,
            )
        )
        adjustment_errors.extend(planner_notices)
    if planner_records:
        eval_records = [*eval_records, *planner_records]
    if adjustment_errors:
        validation_results = [*validation_results, *adjustment_errors]
    has_blocking_result = any(
        r.status == "ERROR" and not _leaves_corrections(r) for r in validation_results
    )
    has_blocking_eval = any(
        rec.status == "incomplete"
        or (
            rec.status == "completed"
            and (rec.blocks or rec.verdict == "needs_input")
        )
        for rec in eval_records
    )
    if has_blocking_result or has_blocking_eval:
        adjustments = []
        data = thaw_copy(working_data)

    if applied_fix_paths_out is not None and adjustments:
        def _record_tree_leaves(
            prefix: str, tree: Any, skip: frozenset[str]
        ) -> None:
            if isinstance(tree, Mapping):
                for raw_k, val in tree.items():
                    key = str(raw_k)
                    if key.startswith("_") or key == "ref" or key in skip:
                        continue
                    _record_tree_leaves(f"{prefix}.{key}", val, frozenset())
            else:
                applied_fix_paths_out.add(prefix)

        for adj in adjustments:
            if adj.patches:
                for patch in adj.patches:
                    canon = (
                        public_yaml_path(patch.path, site_index=adj.site_index)
                        or patch.path
                    )
                    if not canon:
                        continue
                    if (
                        getattr(patch, "action", None) == "nullify_tree"
                        and isinstance(getattr(patch, "old_value", None), Mapping)
                    ):
                        skip_keys = frozenset(
                            str(k) for k in (getattr(patch, "skip_keys", ()) or ())
                        )
                        _record_tree_leaves(canon, patch.old_value, skip_keys)
                    else:
                        applied_fix_paths_out.add(canon)
            elif adj.parameter:
                canon = public_yaml_path(adj.parameter, site_index=adj.site_index)
                if canon:
                    applied_fix_paths_out.add(canon)

    issues = [
        r.to_issue()
        for r in validation_results
        if (r.severity or r.status or "").upper() != "PASS"
    ]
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
    source_label: str | None = None,
    written_switch_paths: Mapping[str, str] | None = None,
    missing_paths: Collection[str] = (),
) -> PhaseReport:
    """Run single-pass Phase C Pydantic validation in memory."""
    result = phase_c.validate_phase_c(
        deepcopy(working_data),
        yaml_path=str(source_path) if source_path is not None else None,
        source_label=source_label,
        written_switch_paths=written_switch_paths,
        missing_paths=missing_paths,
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
                code="scheme.experimental",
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
            code="scheme.experimental",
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


def _evaluate_experimental_features_policy(
    checked_data: Any,
    *,
    mode_norm: str,
    first_phase: str,
    written_paths: Mapping[str, str] | None = None,
) -> tuple[list[Issue], RuleEvaluationRecord, dict[str, InvalidFieldValue]]:
    """Decide applicability for ``experimental_features`` before running its check."""
    invalid_fields: dict[str, InvalidFieldValue] = {}
    if isinstance(checked_data, Mapping):
        decision = decide_rule_applicability(
            STATIC_RULE_CATALOGUE["experimental_features"],
            checked_data,
            written_paths=written_paths,
            invalid_out=invalid_fields,
        )
        if decision.value == "unknown":
            return (
                [],
                RuleEvaluationRecord(
                    rule_id="experimental_features",
                    status="blocked",
                    reason="invalid_input",
                    issue_count=0,
                    blocked_by=decision.blocked_by,
                ),
                invalid_fields,
            )
        if decision.value == "does_not_apply":
            return (
                [],
                RuleEvaluationRecord(
                    rule_id="experimental_features",
                    status="not_applicable",
                    reason="inapplicable_physics",
                ),
                invalid_fields,
            )
    feature_issues = _build_policy_issues(
        checked_data, mode_norm=mode_norm, first_phase=first_phase
    )
    return (
        feature_issues,
        build_experimental_feature_record(feature_issues, mode=mode_norm),
        invalid_fields,
    )


def _append_unreported_invalid_switches(
    phases: list[PhaseReport],
    invalid_fields: Mapping[str, InvalidFieldValue],
    *,
    first_phase: str,
    yaml_in: str | None,
) -> None:
    """Emit each invalid switch once if Phase B did not already emit it."""
    if not invalid_fields:
        return
    reported_canonical = {
        canonical_switch_path(issue.yaml_path)
        for phase_rep in phases
        for issue in phase_rep.issues
        if is_invalid_field_finding(issue) and issue.yaml_path
    }
    missing = [
        exc
        for path, exc in invalid_fields.items()
        if canonical_switch_path(path) not in reported_canonical
    ]
    if not missing:
        return
    target_phase = next((p for p in phases if p.phase == "B"), None)
    if target_phase is not None:
        for exc in missing:
            target_phase.issues.append(
                replace(invalid_field_result(exc).to_issue(), phase="B")
            )
        return
    issues_to_add = [
        replace(invalid_field_result(exc).to_issue(), phase=first_phase)
        for exc in missing
    ]
    if phases:
        phases[0].issues.extend(issues_to_add)
    else:
        phases.append(
            PhaseReport(phase=first_phase, issues=issues_to_add, yaml_in=yaml_in)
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


class ValidationEngine:
    """Single entry point for SUEWS YAML configuration validation.

    Runs structural, scientific, and Pydantic model validation in memory by
    default with zero disk writes. Pass ``write_outputs=True`` with a file
    path to run the transactional staged writer that publishes
    ``updated_<name>.yml``, ``report_<stem>.txt``, and ``report_<stem>.json``.
    """

    def validate(
        self,
        source: str | Path | Mapping[str, Any] | SUEWSConfig,
        *,
        mode: str = "public",
        forcing: str = "off",
        science_fixes: str = "suggest",
        accept: Sequence[str] = (),
        continue_on_error: bool = True,
        write_outputs: bool = False,
        checkpoint: Any = None,
        _preserve_resolved_defaults: bool = False,
        _admitted_models: list[BaseModel] | None = None,
        _relations: Any = None,
        _authored_provenance: UserProvenance | None = None,
        _saved_states: Any = None,
    ) -> ValidationReport:
        """Validate *source* and return a structured :class:`ValidationReport`.

        The report is :func:`validate`'s; with *write_outputs* it is also
        published, and a failure to render or write the files is raised.
        """
        if write_outputs and not isinstance(source, (str, Path)):
            raise ValueError(
                "write_outputs=True requires a YAML file path (str or Path)."
            )
        context = _RunContext(
            preserve_resolved_defaults=_preserve_resolved_defaults,
            admitted_models=_admitted_models,
            relations=_relations,
            authored_provenance=_authored_provenance,
            saved_states=_saved_states,
        )
        report = validate(
            source,
            ValidationOptions(
                mode=mode,
                forcing=forcing,
                science_fixes=science_fixes,
                accept=accept,
                continue_on_error=continue_on_error,
                checkpoint=checkpoint,
                render_document=write_outputs,
            ),
            _context=None if context.is_empty else context,
        )
        if write_outputs:
            publication = publish(report)
            if publication.exception is not None:
                raise publication.exception
            if publication.cleanup_issue is not None:
                report.phases[-1].issues.append(publication.cleanup_issue)
        return report

    # One check builds each distinct document into a model once (gh#2867);
    # stages must not change a model the loader hands them (see shared_build).
    @shared_build.one_build_per_document()
    def _validate_in_memory(
        self,
        source: str | Path | Mapping[str, Any] | SUEWSConfig,
        *,
        mode_norm: str,
        forcing_norm: str,
        fixes_norm: str,
        continue_on_error: bool,
        accepted: frozenset[str] | None = None,
        checkpoint: Any = None,
        preserve_resolved_defaults: bool = False,
        want_document: bool = False,
        source_text: str | None = None,
        _prepared_entry: PreparedEntry | None = None,
        _admitted_models: list[BaseModel] | None = None,
        _relations: Any = None,
        _authored_provenance: UserProvenance | None = None,
        _saved_states: Any = None,
    ) -> tuple[ValidationReport, PublishedDocument | None]:
        """Run every requested check in memory, writing nothing.

        Returns the report and, when *want_document* is set and the source
        is a YAML file, the updated YAML that a published run writes: the
        document of the last check that passed (the structure check's
        annotated copy of the user's text, the scientific check's
        serialisation, or the consistency check's restamped copy), with the
        stages that produced a document. It is ``None`` when no check
        produced one, except that a failed conversion with spelling clashes
        retains the captured input for publication.

        An exception while rendering that document ends the rendering, not
        the checks: the report keeps it in ``_document_error`` and the
        returned document is ``None``.
        """
        first_phase = "A"
        entry_text: list[str] = []
        models: list[BaseModel] = []
        document_error: Exception | None = None

        def render(renderer: Callable[..., Any], *args: Any, **kwargs: Any) -> Any:
            nonlocal document_error
            if document_error is not None:
                return None
            try:
                return renderer(*args, **kwargs)
            except Exception as exc:
                document_error = exc
                return None

        entry = _prepared_entry
        if entry is not None:
            source_path = _source_path(source) if isinstance(source, (str, Path)) else None
            if source_text is not None:
                entry_text.append(source_text)
        else:
            # A caller that has read the file has already judged its name.
            refused_name = (
                _refused_file_name(source, first_phase) if source_text is None else None
            )
            captured, source_path, error = (
                (None, _source_path(source), refused_name)
                if refused_name is not None
                else _load_source_in_memory(
                    source,
                    first_phase=first_phase,
                    preserve_resolved_defaults=preserve_resolved_defaults,
                    recover_live=continue_on_error,
                    text_out=entry_text,
                    source_text=source_text,
                    model_out=models,
                )
            )
            entry = (
                PreparedEntry(refusal=error)
                if error is not None and not isinstance(captured, Mapping)
                else _prepare_validation_entry(
                    captured,
                    source,
                    source_path,
                    first_phase=first_phase,
                    live_error=error,
                )
            )
        if entry.unfit is not None and entry.document is None and continue_on_error:
            stopped_by = None
            try:
                readable = _with_closest_release_copy(entry)
                if readable is not None:
                    return self._validate_in_memory(
                        source,
                        mode_norm=mode_norm,
                        forcing_norm=forcing_norm,
                        fixes_norm=fixes_norm,
                        accepted=accepted,
                        continue_on_error=continue_on_error,
                        checkpoint=checkpoint,
                        preserve_resolved_defaults=preserve_resolved_defaults,
                        want_document=want_document,
                        source_text=entry_text[0] if entry_text else None,
                        _prepared_entry=readable,
                        _admitted_models=_admitted_models,
                        _relations=_relations,
                        _authored_provenance=_authored_provenance,
                        _saved_states=_saved_states,
                    )
            except Exception as exc:
                # The refusal stands whatever becomes of the copy.
                logger_supy.debug("The checks of the copy did not finish", exc_info=True)
                stopped_by = exc
            entry = _with_first_finding_adding(entry, _not_run_sentence(stopped_by))
        refusal = entry.refusal
        raw_data = entry.publication_input
        checked_data = entry.document
        source_label = entry.source_label
        conversion_issues = list(entry.notice)
        load_error = refusal if entry.document is None else None
        clashes = entry.clashes
        if want_document and entry_text:
            # A header would move the byte order mark into the first key.
            entry_text[0] = entry_text[0].removeprefix("\ufeff")
            if source_label is not None:
                entry_text[0] = render(
                    phase_a._dump_yaml_text, raw_data, source_text=entry_text[0]
                )
        refused_document = (
            PublishedDocument(entry_text[0], (first_phase,))
            if want_document and clashes and entry_text and document_error is None
            else None
        )
        if load_error is not None:
            missing_rt = missing_run_ready_records(
                [load_error],
                forcing=forcing_norm,
                checkpoint_requested=checkpoint is not None,
            )
            if missing_rt:
                existing_evals = load_error.extra.get("rule_evaluations", [])
                load_error = replace(
                    load_error,
                    extra={
                        **load_error.extra,
                        "rule_evaluations": [
                            *(
                                list(existing_evals)
                                if isinstance(existing_evals, list)
                                else []
                            ),
                            *missing_rt,
                        ],
                    },
                )
            return (
                ValidationReport(
                    phases=[load_error],
                    _render_mode=mode_norm,
                    _render_science_fixes=fixes_norm,
                    _run_ready_checked=False,
                    resolution_report=_unresolved_after_refusal(load_error),
                    _document_error=document_error,
                    _stop=(
                        "unread"
                        if any(i.code in _UNREAD_CODES for i in load_error.issues)
                        else "refused"
                    ),
                ),
                refused_document,
            )
        if refusal is not None:
            # The checks read a converted copy; no updated YAML is made from it.
            want_document = False
        # Share the admitted snapshot only after every entry check succeeds.
        # Ordinary phase errors still allow runtime checks on this snapshot.
        if _admitted_models is not None:
            _admitted_models.extend(models)
        unwrapped_source: Any = models[0] if models else source
        if _authored_provenance is not None:
            authored_provenance = _authored_provenance
        elif models:
            authored_provenance = capture_provenance_from_model(models[0])
        elif isinstance(source, BaseModel):
            authored_provenance = capture_provenance_from_model(source)
        elif entry.provenance is not None:
            authored_provenance = entry.provenance
        else:
            authored_provenance = capture_provenance_from_document(checked_data)

        # A value written in two places is reported once, here, and every
        # check reads the document without the duplicate, so each still
        # judges the rest of it (gh#2671, gh#2690). A clash is an error, not a
        # policy stop.
        clash_issues = (
            entry.entry_issues(first_phase)
            if refusal is None
            else [replace(issue) for issue in refusal.issues]
        )
        written_switch_paths = entry.written_switch_paths
        written_paths = entry.written_paths or written_switch_paths
        feature_issues, policy_record, policy_invalid_fields = (
            _evaluate_experimental_features_policy(
                checked_data,
                mode_norm=mode_norm,
                first_phase=first_phase,
                written_paths=written_switch_paths,
            )
        )
        has_policy_errors = any(
            issue.severity == SEVERITY_ERROR
            for issue in (*conversion_issues, *feature_issues)
        )
        policy_issues = conversion_issues + clash_issues + feature_issues
        if has_policy_errors and not continue_on_error:
            early_issues = [
                *policy_issues,
                *(
                    replace(
                        invalid_field_result(exc).to_issue(),
                        phase=first_phase,
                    )
                    for exc in policy_invalid_fields.values()
                ),
            ]
            early_phase = PhaseReport(
                phase=first_phase,
                issues=early_issues,
                yaml_in=str(source_path) if source_path else None,
                extra={"rule_evaluations": [policy_record.to_dict()]},
            )
            early_phase.extra["rule_evaluations"].extend(
                missing_run_ready_records(
                    [early_phase],
                    forcing=forcing_norm,
                    checkpoint_requested=checkpoint is not None,
                )
            )
            populate_blocked_rules([early_phase])
            return (
                ValidationReport(
                    phases=[early_phase],
                    _render_mode=mode_norm,
                    _render_science_fixes=fixes_norm,
                    _run_ready_checked=False,
                    resolution_report=ResolutionReport(
                        status="skipped",
                        user_set_paths=authored_provenance.user_set_paths,
                        skipped_reason="early_stop",
                        provenance=authored_provenance,
                    ),
                    _document_error=document_error,
                    _stop="policy",
                ),
                None,
            )

        phases: list[PhaseReport] = []
        document: str | None = None
        document_phases: list[str] = []
        working_data = checked_data
        has_errors = has_policy_errors or bool(clash_issues)
        phase_a_invalid_fields: dict[str, InvalidFieldValue] = {}

        findings: dict[str, Any] = {}
        phase_a_out, phase_a_report = _run_phase_a_in_memory(
            checked_data,
            source_path=source_path,
            forcing=forcing_norm,
            findings_out=findings,
            written_switch_paths=written_switch_paths,
            invalid_fields_out=phase_a_invalid_fields,
        )
        phases.append(phase_a_report)
        if not isinstance(checked_data, Mapping):
            # The later checks have nothing to read and would each report it again.
            continue_on_error = False

        def render_structure() -> None:
            nonlocal document
            document = render(
                _render_structure_document,
                entry_text[0] if entry_text else None,
                raw_data,
                findings,
                mode=mode_norm,
                phases=phases,
            )
            if document is not None:
                document_phases.append("A")

        # A missing physics option blocks later documents. Wait for the
        # report to pair misspellings with omissions before adding placeholders.
        defer_structure = want_document and bool(findings.get("missing_physics"))
        if want_document and not defer_structure:
            render_structure()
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

        applied_fix_paths: set[str] = set()
        if not has_errors or continue_on_error:
            if _saved_states is None and checkpoint is not None:
                _saved_states = fitting_saved_states(checkpoint, working_data)
            phase_b_out, phase_b_report = _run_phase_b_in_memory(
                working_data,
                source_path=source_path,
                science_fixes=fixes_norm,
                upstream_has_errors=has_errors or bool(clashes),
                accepted=accepted,
                collect_all=continue_on_error,
                mode=mode_norm,
                base_dir=bound_base_dir,
                written_switch_paths=written_switch_paths,
                user_set_paths=authored_provenance.user_set_paths,
                applied_fix_paths_out=applied_fix_paths,
                held_paths=entry.held,
                saved_states=_saved_states,
                saved_file=(
                    str(checkpoint) if isinstance(checkpoint, (str, Path)) else None
                ),
            )
            phase_a.combine_vertical_checks(phase_a_report, phase_b_report)
            phases.append(phase_b_report)
            if not (
                phase_b_report.has_incomplete
                or phase_b_report.has_blocking_evaluations
                or any(
                    issue.severity == SEVERITY_ERROR and not _leaves_corrections(issue)
                    for issue in phase_b_report.issues
                )
            ):
                working_data = phase_b_out
                if applied_fix_paths and (files := findings.get("forcing_facts")):
                    _doubt_forcing_again(phase_a_report, working_data, files)
                if want_document and not has_errors and not clashes:
                    document = render(
                        _render_science_document,
                        phase_b_out,
                        phase_a_performed=True,
                        publication_input=raw_data,
                        source_text=entry_text[0] if entry_text else None,
                    )
                    document_phases.append("B")
            has_errors = has_errors or phase_b_report.has_errors

        if not has_errors or continue_on_error:
            phase_c_report = _run_phase_c_in_memory(
                working_data,
                source_path=source_path,
                source_label=source_label,
                written_switch_paths=written_switch_paths,
                missing_paths={
                    issue.yaml_path
                    for issue in phase_a_report.issues
                    if issue.code in ABSENT_FIELD_CODES and issue.yaml_path
                },
            )
            phases.append(phase_c_report)
            merge_phase_findings(phases)
            previous_doc = (
                document
                if document is not None
                else (entry_text[0] if entry_text else None)
            )
            if (
                want_document
                and previous_doc is not None
                and not clashes
                and not has_errors
                and not phase_c_report.has_errors
            ):
                document = render(
                    _render_consistency_document,
                    previous_doc,
                    working_data,
                    publication_input=raw_data,
                    source_text=entry_text[0] if entry_text else None,
                )
                document_phases.append("C")

        if policy_issues:
            _prepend_phase_issues(
                phases,
                policy_issues,
                first_phase,
                str(source_path) if source_path else None,
            )
        _prepend_rule_evaluations(phases, [policy_record.to_dict()])
        _append_unreported_invalid_switches(
            phases,
            {**policy_invalid_fields, **phase_a_invalid_fields},
            first_phase=first_phase,
            yaml_in=str(source_path) if source_path else None,
        )

        checks_failed = any(p.has_errors for p in phases)
        if phases and (not checks_failed or checkpoint is not None):
            rt_issues, rt_records = evaluate_runtime_readiness_for_config(
                checked_data if clashes else working_data,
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
        if phases:
            missing_rt = missing_run_ready_records(
                phases,
                forcing=forcing_norm,
                checkpoint_requested=checkpoint is not None,
            )
            if missing_rt:
                existing_evals = phases[-1].extra.get("rule_evaluations", [])
                phases[-1].extra["rule_evaluations"] = [
                    *(list(existing_evals) if isinstance(existing_evals, list) else []),
                    *missing_rt,
                ]
        if phases:
            _append_engine_contract(
                phases,
                working_data,
                run_alongside=bool(checks_failed and continue_on_error),
                profile=mode_norm,
                held_paths=entry.held,
            )

        if refusal is not None:
            resolution_report = _unresolved_after_refusal(refusal)
        else:
            resolution_report = _evaluate_parameter_resolution(
                effective_doc=checked_data if clashes else working_data,
                pre_fix_doc=checked_data,
                authored_provenance=authored_provenance,
                applied_fix_paths=applied_fix_paths,
                phases=phases,
                checks_failed=checks_failed,
                continue_on_error=continue_on_error,
                relations=_relations,
            )

        drop_findings_within(phases, entry.held)
        rewrite_written_paths(phases, written_paths)
        merge_phase_findings(phases)
        merge_typo_findings(
            phases,
            raw_data=raw_data if isinstance(raw_data, Mapping) else None,
        )
        populate_blocked_rules(phases)

        if defer_structure:
            render_structure()
        if want_document and clashes and "A" not in document_phases:
            document = (
                entry_text[0] if entry_text else render(phase_a._dump_yaml_text, raw_data)
            )
            document_phases = [first_phase]

        return (
            ValidationReport(
                phases=phases,
                _render_mode=mode_norm,
                _render_science_fixes=fixes_norm,
                resolution_report=resolution_report,
                _document_error=document_error,
                _stop="refused" if refusal is not None else None,
            ),
            PublishedDocument(document, tuple(document_phases))
            if document is not None and document_error is None
            else refused_document,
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


@dataclass(frozen=True)
class ValidationOptions:
    """What one validation run checks, as :func:`validate_config` takes it.

    Attributes
    ----------
    mode, forcing, science_fixes, continue_on_error, checkpoint
        As the :func:`validate_config` parameters of the same names.
    accept : sequence of str
        As the :func:`validate_config` parameter; it cannot be combined with
        *structural_schema*.
    structural_schema : Mapping or str, optional
        Check the file as written against an older saved JSON Schema instead
        of running the engine's checks: the schema itself, or the schema
        version to generate it for (once per version). Needs a file path;
        forcing and checkpoint are not checked.
    render_document : bool
        Also render the updated YAML, so that the report can be published.
        Needs a file path, and cannot be combined with *structural_schema*.
    """

    mode: str = "public"
    forcing: str = "off"
    science_fixes: str = "suggest"
    accept: Sequence[str] = ()
    continue_on_error: bool = True
    checkpoint: Any = None
    structural_schema: Mapping[str, Any] | str | None = None
    render_document: bool = False


@dataclass(frozen=True)
class _RunContext:
    """Inputs and output lists of the package's own callers of the engine.

    A run with a context raises on an internal error instead of reporting it:
    those callers handle the exception and read the lists.
    """

    preserve_resolved_defaults: bool = False
    admitted_models: list[BaseModel] | None = None
    relations: Any = None
    authored_provenance: UserProvenance | None = None
    saved_states: Any = None

    @property
    def is_empty(self) -> bool:
        return not self.preserve_resolved_defaults and all(
            item is None
            for item in (
                self.admitted_models,
                self.relations,
                self.authored_provenance,
                self.saved_states,
            )
        )


@phase_a._share_forcing_frames()
def validate(
    source: str | Path | Mapping[str, Any] | SUEWSConfig,
    options: ValidationOptions = ValidationOptions(),
    *,
    _context: _RunContext | None = None,
) -> ValidationReport:
    """Validate *source* and return the one report every route presents.

    Problems with the document are findings, never exceptions, and so is an
    unexpected error inside the validator: the report then has the verdict
    ``incomplete``. Nothing is written;
    :func:`~supy.data_model.validation.pipeline.orchestrator.publish` writes
    the outputs of a report made with ``render_document=True``.

    Raises
    ------
    ValueError
        If an option or the environment variable ``SUEWS_VALIDATOR`` is not
        one of its accepted values, ``render_document`` or
        ``structural_schema`` is set for a source that is not a file path, or
        both are set.
    TypeError
        If *source* is of an unsupported type, or ``structural_schema`` is
        neither a mapping nor a version string.
    """
    from ..core.config import SUEWSConfig  # ruff: ignore[import-outside-top-level]

    mode_norm = _normalise_mode_arg(options.mode)
    forcing_norm = _normalise_forcing_arg(options.forcing)
    fixes_norm = _normalise_science_fixes_arg(options.science_fixes)
    accept = _normalise_accept_arg(options.accept, fixes_norm)
    rules_decide()  # Refuses a setting that is no choice, as for an argument.
    is_path = isinstance(source, (str, Path))
    if not is_path and not isinstance(
        source, (Mapping, SUEWSConfig)
    ):
        raise _unsupported_source(source)
    if options.render_document and not is_path:
        raise ValueError(
            "render_document=True requires a YAML file path (str or Path)."
        )
    structural = options.structural_schema
    if structural is not None:
        if not isinstance(structural, (Mapping, str)):
            raise TypeError(
                "structural_schema must be a JSON Schema mapping or a schema "
                f"version string, not {type(structural).__name__}."
            )
        if not is_path:
            raise ValueError(
                "structural_schema requires a YAML file path (str or Path)."
            )
        if accept:
            raise ValueError("structural_schema cannot be combined with accept.")
        if options.render_document:
            raise ValueError(
                "structural_schema cannot be combined with render_document=True."
            )
    context = _context if _context is not None else _RunContext()
    try:
        source_path = _source_path(source) if is_path else None
        if structural is not None:
            report = _structural_report(
                source, source_path, structural, mode_norm, fixes_norm
            )
            report._source_path = source_path
            return report
        run = partial(
            ValidationEngine()._validate_in_memory,
            source,
            mode_norm=mode_norm,
            forcing_norm=forcing_norm,
            fixes_norm=fixes_norm,
            continue_on_error=options.continue_on_error,
            checkpoint=options.checkpoint,
            preserve_resolved_defaults=context.preserve_resolved_defaults,
            want_document=options.render_document,
            _admitted_models=context.admitted_models,
            _relations=context.relations,
            _authored_provenance=context.authored_provenance,
            _saved_states=context.saved_states,
        )
        continued = (options.checkpoint, context.saved_states) != (None, None)
        with judging_once(source, continued=continued):
            report, document = run()
            if accept and report._stop != "unread":
                report, document = _accept_suggestions(report, document, accept, run)
    except Exception as exc:
        if _context is not None:
            raise
        logger_supy.debug("Validation could not finish", exc_info=True)
        return _internal_error_report(
            exc, source if is_path else None, mode_norm, forcing_norm, fixes_norm, options
        )
    report._source_path = source_path
    report._render_requested = options.render_document
    report._document = document
    return report


def _accept_suggestions(
    report: ValidationReport,
    document: PublishedDocument | None,
    names: Sequence[str],
    run: Callable[..., tuple[ValidationReport, PublishedDocument | None]],
) -> tuple[ValidationReport, PublishedDocument | None]:
    """Return the result of *run* with the suggestions *names* choose applied.

    *report* and *document* are the result with nothing accepted, so the names
    are judged by what a ``suggest`` run of the same source lists. The report
    is returned, with the reason first, when a name chooses nothing (then
    without a document) and when errors keep the suggestions from being
    applied. Such an error can arise only while applying: two switches that
    undo each other's change, say.
    """
    accepted, unknown = phase_b.match_accepted(report.issues, names)
    if unknown:
        added, document = unknown, None
        report._stop = "selection"
    else:
        updated, document = run(accepted=accepted)
        if updated.applied_fixes:
            return updated, document
        known = {(i.code, i.yaml_path, i.message) for i in report.errors}
        added = [
            phase_b.accepted_not_applied(accepted),
            *(
                i
                for i in updated.errors
                if (i.code, i.yaml_path, i.message) not in known
            ),
        ]
        report.resolution_report = updated.resolution_report
    first = report.phases[0]
    first.issues[:0] = [replace(issue, phase=first.phase) for issue in added]
    return report, document


def _structural_report(
    source: str | Path,
    path: Path,
    schema: Mapping[str, Any] | str,
    mode_norm: str,
    fixes_norm: str,
) -> ValidationReport:
    """Check the file at *path* against an older saved schema only.

    The file is admitted as on every other route: an existing file not
    named ``.yml`` or ``.yaml`` (judged on *source*, the name as given) is
    refused with ``read_error``, before any schema is generated.
    """
    from . import older_schema  # ruff: ignore[import-outside-top-level]

    refused = _refused_file_name(source, "A")
    if refused is not None:
        return ValidationReport(
            phases=[older_schema.structural_phase(path, None, refusal=refused.issues[0])],
            _render_mode=mode_norm,
            _render_science_fixes=fixes_norm,
        )
    generation_error = None
    if isinstance(schema, str):
        try:
            schema = older_schema.schema_for_version(schema)
        except Exception as exc:
            logger_supy.debug("Schema generation failed", exc_info=True)
            generation_error = (
                f"the JSON Schema for version {schema} could not be generated: "
                f"{type(exc).__name__}: {exc}"
            )
            schema = None
    return ValidationReport(
        phases=[
            older_schema.structural_phase(
                path, schema, generation_error=generation_error
            )
        ],
        _render_mode=mode_norm,
        _render_science_fixes=fixes_norm,
    )


def _internal_error_report(
    exc: Exception,
    source: str | Path | None,
    mode_norm: str,
    forcing_norm: str,
    fixes_norm: str,
    options: ValidationOptions,
) -> ValidationReport:
    """Report an exception that no check handled as one incomplete finding."""
    detail = f"{type(exc).__name__}: {exc}" if str(exc) else type(exc).__name__
    message = f"Validation could not finish: {detail}"
    yaml_in = str(_source_path(source)) if source is not None else None
    phase = PhaseReport(
        phase="A",
        issues=[
            Issue(
                phase="A",
                severity=SEVERITY_ERROR,
                code=INTERNAL_ERROR,
                message=message,
                category="PIPELINE",
                verdict="incomplete",
                rule_id="pipeline_exception",
            )
        ],
        yaml_in=yaml_in,
    )
    phase.extra["rule_evaluations"] = missing_run_ready_records(
        [phase],
        forcing=forcing_norm,
        checkpoint_requested=options.checkpoint is not None,
    )
    return ValidationReport(
        phases=[phase],
        _render_mode=mode_norm,
        _render_science_fixes=fixes_norm,
        resolution_report=ResolutionReport(status="unavailable", error=message),
        _render_requested=options.render_document,
        _stop="internal",
    )


def validate_config(
    source: str | Path | Mapping[str, Any] | SUEWSConfig,
    *,
    mode: str = "public",
    forcing: str = "off",
    science_fixes: str = "suggest",
    accept: Sequence[str] = (),
    continue_on_error: bool = True,
    write_outputs: bool = False,
    checkpoint: Any = None,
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
    source : str, pathlib.Path, Mapping, or SUEWSConfig
        Path to a SUEWS YAML configuration, an in-memory config mapping, or an
        already-loaded :class:`~supy.data_model.SUEWSConfig`.
    mode : str, default "public"
        Validation mode: ``"public"`` (rejects experimental features such as
        STEBBS and snow) or ``"dev"``.
    forcing : str, default "off"
        Forcing and runtime-readiness switch (``"off"`` for ``config_runnable``
        or ``"on"`` for ``run_ready`` checks on a YAML file path).
    science_fixes : str, default "suggest"
        Scientific transformation policy: ``"suggest"``, ``"apply"``,
        or ``"off"``.
    accept : sequence of str, optional
        Names of the suggestions to apply, as ``accept_as`` gives them in the
        findings of an earlier run; the others are listed, not applied. A
        name that ends in ``.*`` takes every suggestion below that position,
        and ``PLACE.{a, b}`` stands for two names. If a name matches no
        suggestion that this file gets without *accept*, that is an error in
        the report and nothing is applied or written. If other errors in the
        file keep the suggestions from being applied, a warning says so. Only
        with ``science_fixes="suggest"``.
    continue_on_error : bool, default True
        Collect every issue: later checks still run after an earlier one
        reports a blocking error, so one run lists everything to correct.
        A check that depends on a field found invalid is recorded as ``blocked``
        (``blocked_by`` on its rule evaluation) rather than failing. Pass
        ``False`` to stop once a group of checks (structural, scientific or
        model) has reported a blocking error; the rest of that group still
        runs.
    write_outputs : bool, default False
        When ``True`` (with a file path), also write ``updated_<name>.yml``,
        ``report_<stem>.txt`` and ``report_<stem>.json`` beside the
        configuration, replacing earlier ones as one set. A file that
        cannot be read as YAML, a run stopped by a policy and an error inside
        the validator write nothing; a document refused at entry gets its two
        reports, and an earlier ``updated_<name>.yml`` is removed.
    checkpoint : str, pathlib.Path, or SUEWSCheckpoint, optional
        Optional checkpoint to validate for restart readiness.

    Returns
    -------
    ValidationReport
        Structured validation report with ``verdict`` (``cannot_run``,
        ``incomplete``, ``partial``, ``config_runnable``, or ``run_ready``),
        ``is_valid``, ``is_config_runnable``, ``is_run_ready``, ``readiness``,
        ``errors``, ``warnings``, ``suggestions``, ``applied_fixes``,
        ``to_dict()``, and ``to_text()``. An unexpected error inside the
        validator is reported as one ``pipeline_exception`` finding, with the
        verdict ``incomplete``, instead of being raised.

    Raises
    ------
    ValueError
        If an option or the environment variable ``SUEWS_VALIDATOR`` is not
        one of its accepted values, *accept* is given with another
        *science_fixes* than ``"suggest"``, or *write_outputs* is set for a
        source that is not a file path.
    TypeError
        If *source* is of an unsupported type.
    Exception
        With *write_outputs*, the error that stopped the updated YAML from
        being rendered or the output files from being written.
    """
    return ValidationEngine().validate(
        source,
        mode=mode,
        forcing=forcing,
        science_fixes=science_fixes,
        accept=accept,
        continue_on_error=continue_on_error,
        write_outputs=write_outputs,
        checkpoint=checkpoint,
    )


def _append_engine_contract(
    phases: list[Any],
    working_data: Any,
    *,
    run_alongside: bool,
    profile: str,
    held_paths: Sequence[str] = (),
) -> None:
    """Add the engine-contract findings and records to the last phase.

    Collecting every issue, an error elsewhere must not hide an independent
    engine-contract error (gh#2670). With *run_alongside*, each
    engine-contract check whose inputs are valid runs and reports, and one
    reading an invalid field is reported as skipped. Otherwise the checks are
    recorded as not evaluated: runtime readiness judges the contract on a
    clean configuration, so this never repeats its check, with or without a
    checkpoint.
    """
    if run_alongside:
        reported = [issue for phase in phases for issue in phase.issues]
        ec_issues, ec_records = evaluate_engine_contract_alongside_errors(
            working_data,
            invalid_paths=[
                *held_paths,
                *(
                    issue.yaml_path
                    for issue in reported
                    if issue.yaml_path and (
                        is_invalid_field_finding(issue)
                        or issue.code == "config.invalid_state"
                    )
                ),
            ],
            profile=profile,
        )
        phases[-1].issues.extend(ec_issues)
    else:
        ec_records = not_evaluated_engine_contract_records()

    all_issues = [i for phase in phases for i in phase.issues]
    reconciled: list[RuleEvaluationRecord] = []
    for rec in ec_records:
        hits = [i for i in all_issues if i.rule_id == rec.rule_id]
        if not hits:
            reconciled.append(rec)
            continue
        if rec.status == "incomplete":
            reconciled.append(
                replace(
                    rec,
                    blocks=rec.blocks
                    or any(i.severity == SEVERITY_ERROR for i in hits),
                    issue_count=len(hits),
                )
            )
            continue
        blocking = any(i.severity == SEVERITY_ERROR for i in hits)
        if rec.status == "blocked":
            blocked_blocks = rec.blocks or blocking
            reconciled.append(
                replace(
                    rec,
                    blocks=blocked_blocks,
                    verdict="needs_input" if blocked_blocks else "notice",
                    issue_count=len(hits),
                )
            )
            continue
        reconciled.append(
            RuleEvaluationRecord(
                rule_id=rec.rule_id,
                status="completed",
                verdict="needs_input" if blocking else "notice",
                blocks=blocking,
                issue_count=len(hits),
            )
        )
    ec_records = reconciled
    # Readiness and recovery both attribute the handoff error to the model.
    retained = [
        i for phase in phases for i in phase.issues if i.rule_id == "pydantic_model"
    ]
    if any(i.severity == SEVERITY_ERROR for i in retained):
        for phase in phases:
            for record in phase.extra.get("rule_evaluations", []):
                if record["rule_id"] == "pydantic_model":
                    record["issue_count"] = len(retained)
                    if record["status"] == "completed":
                        record.update(blocks=True, verdict="needs_input")
    existing_evals = phases[-1].extra.get("rule_evaluations", [])
    phases[-1].extra["rule_evaluations"] = [
        *(list(existing_evals) if isinstance(existing_evals, list) else []),
        *(rec.to_dict() for rec in ec_records),
    ]


def _resolution_conflicts_to_phase_records(
    resolution_report: ResolutionReport,
) -> tuple[list[Issue], list[RuleEvaluationRecord]]:
    """Translate resolution conflicts into structured findings and rule records.

    Emits no ``PASS`` findings and no records for routine derivations; an empty
    conflict tuple yields ``([], [])``.
    """
    if not resolution_report.conflicts:
        return [], []
    issues: list[Issue] = []
    by_rule: dict[str, list[Issue]] = {}
    for conflict in resolution_report.conflicts:
        is_error = conflict.severity == SEVERITY_ERROR
        issue = Issue(
            phase="C",
            severity=conflict.severity,
            code=conflict.code,
            message=conflict.message,
            yaml_path=conflict.yaml_path,
            site_gridid=conflict.site_gridid,
            site_index=conflict.site_index,
            category=conflict.category,
            suggested_value=conflict.derived_value,
            verdict="needs_input" if is_error else "notice",
            rule_id=conflict.rule_id,
        )
        issues.append(issue)
        by_rule.setdefault(conflict.rule_id, []).append(issue)

    records: list[RuleEvaluationRecord] = []
    for rid, rule_issues in by_rule.items():
        blocking = any(item.severity == SEVERITY_ERROR for item in rule_issues)
        records.append(
            RuleEvaluationRecord(
                rule_id=rid,
                status="completed",
                verdict="needs_input" if blocking else "notice",
                blocks=blocking,
                issue_count=len(rule_issues),
            )
        )
    return issues, records


def _evaluate_parameter_resolution(
    *,
    effective_doc: Any,
    pre_fix_doc: Any = None,
    authored_provenance: UserProvenance,
    applied_fix_paths: set[str],
    phases: list[PhaseReport],
    checks_failed: bool,
    continue_on_error: bool,
    relations: Any = None,
) -> ResolutionReport:
    """Run parameter resolution against the effective post-fix configuration.

    Preserves original authored provenance separately from Phase B applied
    fixes, enriches authored-default classification against the pre-fix input
    before Phase B edits are attached, never mutates models shared through
    ``shared_build``, reports build failures explicitly as ``unavailable``,
    and appends any conflict findings and evaluation records before path
    rewriting and finding merge.
    """
    if (
        applied_fix_paths
        and pre_fix_doc is not None
        and not authored_provenance.authored_default_paths
    ):
        with warnings.catch_warnings():
            warnings.simplefilter("ignore")
            pre_fix_model, _ = _resolve_config_model_with_error(pre_fix_doc)
        if pre_fix_model is not None:
            authored_provenance = enrich_provenance_with_model_defaults(
                authored_provenance, pre_fix_model
            )
        else:
            # A simultaneous repairable error (e.g. an unrelated null) can block
            # whole-document pre-fix model construction. Still classify repaired
            # authored leaves against their schema defaults from pre_fix_doc so
            # authored_default is not lost when applied_fix_paths are excluded.
            from ..core.provenance import (  # ruff: ignore[import-outside-top-level]
                _lookup_raw_doc_value,
                _lookup_schema_field_info,
                _normalise_doc_for_provenance,
                _resolve_field_default,
                _same_physical_value,
            )

            norm_pre = _normalise_doc_for_provenance(pre_fix_doc)
            matched_pre: set[str] = set()
            for path in (
                applied_fix_paths
                & authored_provenance.user_set_paths
                - authored_provenance.explicit_null_paths
                - authored_provenance.authored_default_paths
            ):
                found, raw_val = _lookup_raw_doc_value(norm_pre, path)
                if not found:
                    continue
                info = _lookup_schema_field_info(path)
                if info is None:
                    continue
                default_val = _resolve_field_default(info[0], info[1], info[2], None)
                if default_val is not exit_gate._NO_DEFAULT and _same_physical_value(
                    raw_val, default_val
                ):
                    matched_pre.add(path)
            if matched_pre:
                authored_provenance = UserProvenance(
                    user_set_paths=authored_provenance.user_set_paths,
                    explicit_null_paths=authored_provenance.explicit_null_paths,
                    authored_default_paths=(
                        authored_provenance.authored_default_paths
                        | frozenset(matched_pre)
                    ),
                    container_paths=authored_provenance.container_paths,
                    metadata_only_paths=authored_provenance.metadata_only_paths,
                    applied_fix_paths=authored_provenance.applied_fix_paths,
                    admission=authored_provenance.admission,
                )

    eff_prov = authored_provenance.with_applied_fix_paths(applied_fix_paths)
    if eff_prov.admission == exit_gate.ADMISSION_LEGACY_DF_STATE:
        return ResolutionReport(
            status="already_resolved",
            user_set_paths=eff_prov.user_set_paths,
            already_resolved=True,
            provenance=eff_prov,
        )
    if eff_prov.admission == exit_gate.ADMISSION_UNCHECKED:
        return ResolutionReport(
            status="skipped",
            user_set_paths=eff_prov.user_set_paths,
            skipped_reason="unchecked",
            provenance=eff_prov,
        )
    if checks_failed and not continue_on_error:
        return ResolutionReport(
            status="skipped",
            user_set_paths=eff_prov.user_set_paths,
            skipped_reason="early_stop",
            provenance=eff_prov,
        )

    if checks_failed:
        with warnings.catch_warnings():
            warnings.simplefilter("ignore")
            effective_model, effective_err = _resolve_config_model_with_error(
                effective_doc
            )
    else:
        effective_model, effective_err = _resolve_config_model_with_error(effective_doc)
    if effective_model is None:
        return ResolutionReport(
            status="unavailable",
            user_set_paths=eff_prov.user_set_paths,
            error=effective_err or "configuration could not be built for parameter resolution",
            provenance=eff_prov,
        )

    resolved_model, res_report = resolve_config_parameters(
        effective_model,
        provenance=eff_prov,
        relations=relations,
        copy_on_noop=False,
    )
    if phases and (resolved_model is not effective_model or res_report.has_derivations):
        from .readiness import _check_config_engine_contract  # ruff: ignore[import-outside-top-level]

        phases[-1].issues.extend(
            _check_config_engine_contract(resolved_model, None, just_built=False)
        )
    if res_report.conflicts and phases:
        conflict_issues, conflict_records = _resolution_conflicts_to_phase_records(
            res_report
        )
        phases[-1].issues.extend(conflict_issues)
        existing_evals = phases[-1].extra.get("rule_evaluations", [])
        phases[-1].extra["rule_evaluations"] = [
            *(list(existing_evals) if isinstance(existing_evals, list) else []),
            *(rec.to_dict() for rec in conflict_records),
        ]
    return res_report
