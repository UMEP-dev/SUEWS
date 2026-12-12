"""Engine-contract checks reported beside other model errors (gh#2670).

When collect-all validation has already found an error, the configuration may
not build, and ``SUEWSConfig.validate_for_engine()`` stops at its first
failing check, so engine-contract findings independent of that error were
lost. Here the engine-contract (``run_ready``) catalogue rules run on the
document itself:

- a rule whose inputs are valid runs and reports under its own ``rule_id``;
- a rule that reads a field the model check found invalid is held back and
  reported as skipped, naming that field; no default is put in its place.

When the configuration does build, ``validate_for_engine()`` still runs as a
backstop, and only the findings not already reported are kept.
"""

from __future__ import annotations

from collections import deque
from collections.abc import Iterable, Mapping, Sequence
from copy import deepcopy
import dataclasses
from typing import Any, get_args

from pydantic import BaseModel, ValidationError
from pydantic_core import SchemaValidator, core_schema

from ..core.field_renames import strip_vertical_layer_cross_facet_keys_in_raw_config
from ..core.profile import TEN_MINUTE_PROFILE_PATHS
from .applicability import RuleApplicability, thaw_for_source_view
from .catalogue.rules_core import (
    MAIN_PASS_LEVELS,
    RuleEvaluationRecord,
    RulesRegistry,
    ValidationContext,
    ValidationResult,
    blocking_field_paths,
    field_label,
    normalise_field_path,
    rule_blocked_result,
)
from .pipeline.report_schema import Issue
from .required_fields import (
    BIOGENIC_CO2_REQUIRED,
    BIOGENIC_CO2_SURFACES,
    DAY_PROFILE_DAYS,
    DYOHM_BUILDING_LAYERS_REQUIRED,
    LAI_POWER_REQUIRED,
    LAND_COVER_SURFACES,
)
from .rules.emissions import PROFILES
from .rules.engine_contract_kernels import (
    BIOGENIC_NULL_FIELDS,
    DAY_PROFILE_FIELDS,
    storage_fields,
    storage_method,
)
from .rules.hard_invariants import _IRRIGATION_WEEKDAYS
from .rules.land_cover_kernels import NON_WATER_SURFACE_NAMES, VEGETATED_SURFACES
from .rules.typed_view import model_integer, surface_fraction, surface_properties

# Pydantic appends the member of a union or a validator wrapper to the
# location of a field error (``sfr.RefValue[float].value``, ``tstep.int``).
# These segments are not fields: the path stops before the first of them.
_TYPE_TAGS = frozenset({
    "bool",
    "bytes",
    "date",
    "datetime",
    "decimal",
    "dict",
    "float",
    "int",
    "list",
    "none",
    "set",
    "str",
    "tuple",
})

ENGINE_CONTRACT_LEVELS: tuple[str, ...] = ("run_ready",)

# Concrete dependencies for each independent kernel invocation. Site names
# and grid IDs are diagnostic labels, not inputs to the decisions.
_SURFACE_FIELDS = {
    "soil_depth_capacity": ("sfr", "soil_depth", "soil_store_capacity"),
    "vegetation_lai_max_positive": ("sfr", "lai.lai_max"),
    "water_distribution_routing": ("sfr", "waterdist"),
    "drainage_coefficients": ("sfr", "storage_drain_params"),
    "drainage_blocks_present": ("sfr", "storage_drain_params", "storedrainprm"),
    "vegetation_albedo_range": ("alb_min", "alb_max"),
    "deciduous_porosity_range": ("porosity_min_deciduous", "porosity_max_deciduous"),
}


_VEGETATED = tuple(name for name, _ in VEGETATED_SURFACES)
_SURFACES = {
    "vegetation_albedo_range": _VEGETATED,
    "vegetation_lai_max_positive": _VEGETATED,
    "deciduous_porosity_range": ("dectr",),
    "water_distribution_routing": LAND_COVER_SURFACES,
}


def _scheme_instances(index, storage):
    """Separate profile switches from surface-specific null checks."""
    props = f"sites[{index}].properties"
    for section, name in DAY_PROFILE_FIELDS:
        for day in DAY_PROFILE_DAYS:
            field = f"{section}.{name}.{day}"
            yield (
                (index, f"emissions.{field}"),
                (
                    "model.physics.emissions",
                    f"{props}.anthropogenic_emissions.{field}",
                ),
            )
    for day in _IRRIGATION_WEEKDAYS:
        flag = f"{props}.irrigation.daywat.{day}"
        yield (index, f"daywat.{day}"), ("model.physics.water_use", flag)
        yield (
            (index, f"daywatper.{day}"),
            ("model.physics.water_use", flag, f"{props}.irrigation.daywatper.{day}"),
        )
    for surface in LAND_COVER_SURFACES:
        prefix = f"{props}.land_cover.{surface}"
        if surface in BIOGENIC_CO2_SURFACES:
            yield (
                (index, f"emissions.{surface}"),
                (
                    "model.physics.emissions",
                    f"{prefix}.sfr",
                    *(f"{prefix}.{name}" for name in BIOGENIC_NULL_FIELDS),
                ),
            )
        fields = tuple(storage_fields(storage, surface))
        if fields:
            # Establish activity once, before the method-specific null checks.
            yield (index, f"storage_heat.{surface}"), (f"{prefix}.sfr",)
        for field in fields:
            reads = ("model.physics.storage_heat", f"{prefix}.{field}")
            if field == "ohm_threshold_wet_dry":
                reads += (f"{prefix}.soil_store_capacity",)
            yield (index, f"storage_heat.{surface}.{field}"), reads


# A presence or range check diagnoses its own target. Only prerequisites
# must be valid before that check runs (e.g. daywat gates irrigation, while
# the weekday check itself must still diagnose a non-binary flag).
_SITE = "sites.*.properties."
_FRACTIONS = _SITE + "land_cover.*.sfr"
_STEBBS = "model.physics.stebbs.enabled"
_WEEKDAYS = tuple(_SITE + "irrigation.daywat." + day for day in _IRRIGATION_WEEKDAYS)
_PROFILE_PATHS = tuple(
    _SITE + f"{section}.{key}" for section, key in TEN_MINUTE_PROFILE_PATHS
)
_PREREQUISITES = {
    "physics_params": (),
    "option_dependencies": (),
    "physics_scheme_fields_present": ("model.physics.storage_heat",),
    "forcing_height": ("model.physics.net_radiation", "model.physics.storage_heat"),
    "land_cover": (),
    "geographic": ("model.control.start_time",),
    "morphology": ("model.physics.frontal_area_index", _FRACTIONS),
    "irrigation_weekday_flags": ("model.physics.water_use",),
    "irrigation": ("model.physics.water_use", "model.control.start_time", *_WEEKDAYS),
    "veg_albedo": (
        *(_SITE + f"land_cover.{name}.sfr" for name in _VEGETATED),
        *(f"sites.*.initial_states.{name}.alb_id" for name in _VEGETATED),
    ),
    "land_cover_parameters_present": tuple(
        _SITE + f"land_cover.{name}.{key}"
        for name in _VEGETATED
        for key in ("sfr", "lai")
    ),
    "snow_parameter_order": ("model.physics.snow_use",),
    "snow_block_present": ("model.physics.snow_use", _FRACTIONS),
    "soil_observation_consistency": (
        "model.physics.soil_moisture",
        _SITE + "soil_observation",
        *(
            _SITE + "land_cover.*." + field
            for field in (
                "sfr",
                "soil_depth",
                "soil_store_capacity",
                "soil_field_capacity",
            )
        ),
    ),
    "biogenic_co2_inputs_present": (
        "model.physics.emissions",
        "model.physics.laimethod",
        *(
            _SITE + f"land_cover.{surface}.{key}"
            for surface in BIOGENIC_CO2_SURFACES
            for key in (
                "sfr",
                *BIOGENIC_CO2_REQUIRED,
                *("lai.lai_power." + f for f in LAI_POWER_REQUIRED),
            )
        ),
    ),
    "snow_initial_states_range": ("model.physics.snow_use",),
    "stebbs_blocks_present": (_STEBBS, "model.physics.storage_heat"),
    "ten_minute_profile_keys": _PROFILE_PATHS,
    "setpoint": (_STEBBS, "model.physics.stebbs.setpoint"),
    "stebbs_ten_minute_profiles_complete": (
        _STEBBS,
        "model.physics.stebbs.setpoint",
    ),
    "same_surface_property_uniform": (
        _STEBBS,
        _SITE + "vertical_layers",
        _SITE + "building_archetype",
    ),
    "internal_shading": (_STEBBS, _SITE + "stebbs.internal_shading"),
    "rcmethod": (_STEBBS, "model.physics.stebbs.capacitance"),
    "site_required_scheme_fields": (
        "model.physics.roughness_length_momentum",
        "model.physics.roughness_sublayer",
        _FRACTIONS,
    ),
    "rsl_building_frontal_area": (
        "model.physics.roughness_sublayer",
        _SITE + "land_cover.bldgs.sfr",
        _SITE + "land_cover.bldgs.faibldg",
    ),
}


def _site_reads(rule_id, site, reads):
    """Bind selectors and the concrete blocks the site adapter consumes."""
    paths = _PREREQUISITES.get(rule_id, reads)
    if rule_id == "site_scheme_scalars_present":
        paths = tuple(
            _FRACTIONS if path == _SITE + "land_cover" else path for path in reads
        )
    elif rule_id == "hourly_profile_complete":
        snow = site.properties.get("snow")
        paths = (
            "model.physics.emissions",
            "model.physics.water_use",
            "model.physics.snow_use",
            _FRACTIONS,
            *_WEEKDAYS,
            *(
                _SITE + f"{owner}.{field}"
                for owner, fields in PROFILES.items()
                for field in fields
                if owner != "snow"
                or (isinstance(snow, Mapping) and isinstance(snow.get(field), Mapping))
            ),
        )
    elif rule_id == "irrigation_engine_inputs_present":
        paths = ("model.physics.water_use",)
        if isinstance(site.properties.get("irrigation"), Mapping):
            paths += tuple(
                _SITE + "irrigation." + key
                for key in ("daywat", "faut", "h_maintain", "internalwateruse_h")
            )
    elif rule_id == "snow_engine_inputs_present":
        paths = (
            "model.physics.snow_use",
            "model.physics.storage_heat",
            *(
                (_SITE + "snow.ohm_coef",)
                if isinstance(site.properties.get("snow"), Mapping)
                else ()
            ),
            *(
                _SITE + f"land_cover.{surface}.{key}"
                for surface in NON_WATER_SURFACE_NAMES
                if (props := surface_properties(site, surface)) is not None
                and surface_fraction(props) is not None
                for key in ("sfr", "snowpack_limit")
            ),
        )
    elif rule_id == "vertical_layer_dimensions":
        paths = (
            "model.physics.net_radiation",
            "model.physics.storage_heat",
            _SITE + "vertical_layers",
            "sites.*.initial_states",
        )
    return tuple(
        path.replace("sites.*.", f"sites.{site.index}.", 1)
        for path in paths
        if path not in {"sites.*.name", "sites.*.gridiv"}
    )


def _instances(rule_id, view, reads):
    """Bind catalogue reads to original site indices before calling a kernel."""
    if not any(path.startswith("sites.") for path in reads):
        yield (0, "global"), _PREREQUISITES.get(rule_id, reads)
        return
    for site in view.sites:
        if rule_id == "active_scheme_nulls":
            yield from _scheme_instances(site.index, storage_method(view.physics.raw))
            continue
        if rule_id == "irrigation_engine_inputs_present":
            yield (site.index, "activity"), _site_reads(rule_id, site, reads)
            for surface in LAND_COVER_SURFACES:
                yield (
                    (site.index, surface),
                    (
                        "model.physics.water_use",
                        f"sites.{site.index}.properties.land_cover.{surface}.irrigation_fraction",
                        f"sites.{site.index}.properties.land_cover.{surface}.irrfrac",
                    ),
                )
            continue
        if rule_id == "dyohm_storage_inputs":
            prefix = f"sites.{site.index}.properties"
            for branch, path in (
                *(
                    (arr, f"land_cover.bldgs.thermal_layers.{arr}")
                    for arr in DYOHM_BUILDING_LAYERS_REQUIRED
                ),
                ("ratio", "lambda_c"),
            ):
                yield (
                    (site.index, branch),
                    ("model.physics.storage_heat", f"{prefix}.{path}"),
                )
            continue
        if rule_id not in _SURFACE_FIELDS:
            yield (site.index, "site"), _site_reads(rule_id, site, reads)
            continue
        root = f"sites[{site.index}]"
        land = f"{root}.properties.land_cover"
        surfaces = _SURFACES.get(rule_id, NON_WATER_SURFACE_NAMES)
        for surface in surfaces:
            fields = _SURFACE_FIELDS[rule_id]
            props = surface_properties(site, surface)
            if (
                "sfr" in fields
                and rule_id != "water_distribution_routing"
                and isinstance(props, Mapping)
                and surface_fraction(props) == 0
            ):
                continue
            paths = tuple(f"{land}.{surface}.{field}" for field in fields)
            if rule_id == "vegetation_albedo_range":
                paths += (
                    f"{root}.initial_states.{surface}.alb_id",
                    "strict_initial_state_bounds",
                )
            yield (site.index, surface), paths


@dataclasses.dataclass(frozen=True)
class _Scope:
    blocked: tuple[tuple[int, str], ...] = ()
    paths: tuple[str, ...] = ()
    runnable: bool = True
    activity_unknown: bool = False

    def decision(self, original):
        """Keep independent branches runnable when a switch is refused."""
        if not self.paths:
            return original
        if original.value == "does_not_apply" and not self.activity_unknown:
            return original
        if self.runnable and original.value != "does_not_apply":
            return RuleApplicability("applies")
        if original.value == "unknown" and original.blocked_by:
            return original
        return RuleApplicability("unknown", blocked_by=self.paths)

    def run(self, rule_id, rule_fn, context):
        if self.paths:
            yield rule_blocked_result(rule_id, self.paths, partial=True)
            context = dataclasses.replace(context, blocked_instances=self.blocked)
        yield from rule_fn(context)


def _unreadable_intervals(view):
    """Catch malformed control values even when an earlier validator failed."""
    control = view.control.raw
    if model_integer(control.get("tstep", 300)) is None:
        yield "model.control.tstep"
    output = control.get("output")
    if isinstance(output, Mapping):
        freq = output.get("freq")
        if freq is not None and model_integer(freq) is None:
            yield "model.control.output.freq"


def plan_instances(items, view, inspection, metadata, levels, invalid_paths):
    """Plan before execution, independently of how refused switches are reported."""
    supplied = tuple(invalid_paths)
    model_invalid = ()
    if levels is None or set(MAIN_PASS_LEVELS).intersection(levels):
        _, model_invalid = _build_model(thaw_for_source_view(view.raw))
    # The canonical switch keys include those covered by domain-specific
    # errors. Keep the original spelling of any more specific model error.
    switches = (*inspection.switch_errors, *inspection.null_switch_errors)
    invalid = (
        *supplied,
        *model_invalid,
        *(normalise_field_path(p) for p in switches),
        *_unreadable_intervals(view),
    )
    return [(rid, fn, _scope(metadata(rid), view, invalid)) for rid, fn in items]


# These adapters report malformed values directly, including their public
# diagnostic codes. Other consumers of the same path must still skip.
_DIAGNOSTIC_FIELDS = {
    "vertical_layer_dimensions": {
        ("properties", "vertical_layers"),
        ("properties", "vertical_layers", "ndepth"),
    },
    "spartacus_inputs_present": {("properties", "spartacus")},
    "anthropogenic_emission_inputs_present": {
        ("properties", "anthropogenic_emissions", "heat", "popdensnighttime")
    },
}


def _diagnoses(rule_id, path, view):
    if not isinstance(path, tuple) or path[:1] != ("sites",):
        return False
    # These adapters only visit existing surfaces. A null block is refused
    # by the loader and has no albedo, soil or frontal area to evaluate.
    if (
        rule_id
        in {
            "vegetation_albedo_range",
            "soil_observation_consistency",
            "rsl_building_frontal_area",
        }
        and len(path) == 5
        and path[2:4] == ("properties", "land_cover")
    ):
        return any(
            str(site.index) == path[1] and site.land_cover.get(path[4], {}) is None
            for site in view.sites
        )
    if rule_id == "ehc_facet_inputs_present":
        return path[2:3] == ("initial_states",) and path[-1] == "temperature"
    return path[2:] in _DIAGNOSTIC_FIELDS.get(rule_id, ())


def _scope(meta, view, invalid):
    """Return blocked instances, the invalid fields and whether any can run."""
    if not invalid:
        return _Scope()
    invalid = tuple(
        path for path in invalid if not _diagnoses(meta.rule_id, path, view)
    )
    blocked = []
    paths = {}
    runnable = False
    for key, reads in _instances(meta.rule_id, view, meta.reads):
        held = blocking_field_paths(reads, invalid)
        if held:
            blocked.append(key)
            for path in held:
                paths.setdefault(normalise_field_path(path), path)
        else:
            runnable = True
    # A false surface guard is inconclusive if the fraction itself is
    # unreadable. A definitive scheme decision always takes precedence.
    activity_unknown = "sfr" in _SURFACE_FIELDS.get(meta.rule_id, ()) and bool(
        blocking_field_paths(
            (f"sites.{i}.properties.land_cover.{name}.sfr" for i, name in blocked),
            invalid,
        )
    )
    return _Scope(tuple(blocked), tuple(paths.values()), runnable, activity_unknown)


_INVALID_FIELD_CODE = "VALIDATOR.INVALID_FIELD_VALUE"


def _is_type_tag(segment: Any) -> bool:
    return isinstance(segment, str) and (
        "[" in segment or "-" in segment or segment in _TYPE_TAGS
    )


def _location_segments(
    loc: Sequence[Any], raw: Any = None, error: Mapping[str, Any] | None = None
) -> tuple[str, ...]:
    """Drop validator and union tags without splitting literal mapping keys."""
    segments: list[str] = []
    error = error or {}
    for index, segment in enumerate(loc):
        literal = isinstance(raw, Mapping) and segment in raw
        extra = index == len(loc) - 1 and error.get("type") == "extra_forbidden"
        if not literal and not extra and _is_type_tag(segment):
            continue
        if isinstance(segment, int) and segments:
            segments.append(str(segment))
            raw = (
                raw[segment]
                if isinstance(raw, (list, tuple)) and 0 <= segment < len(raw)
                else None
            )
        else:
            segments.append(str(segment))
            raw = raw[segment] if literal else None
    if (
        error.get("type") == "value_error"
        and isinstance(raw, Mapping)
        and isinstance(error.get("input", raw), Mapping)
        and "value" not in raw
    ):
        if (
            segments[-1:] == ["properties"]
            and "timezone" in error.get("msg", "").lower()
        ):
            segments.append("timezone")
        else:
            # A validator on a well-shaped model does not identify a bad child.
            return ()
    if (
        len(segments) > 1
        and segments[-1] == "value"
        and error.get("type") != "extra_forbidden"
    ):
        segments.pop()
    return tuple(segments)


def field_path_from_loc(loc, raw=None, error=None) -> str | None:
    """Return a display path for a Pydantic error."""
    return field_label(_location_segments(loc, raw, error)) or None


def _validation_errors(exc: BaseException) -> list[dict[str, Any]]:
    """Return the Pydantic errors behind *exc*, following the exception chain.

    The loader re-raises a Pydantic ``ValidationError`` as a ``ValueError``
    with a formatted message; the structured errors stay on the original.
    """
    seen: set[int] = set()
    current: BaseException | None = exc
    while current is not None and id(current) not in seen:
        seen.add(id(current))
        errors = getattr(current, "errors", None)
        if callable(errors):
            try:
                return list(errors())
            except Exception:
                return []
        current = current.__cause__ or current.__context__
    return []


def _child_errors(root, loc, data):
    """Check children independently when a mapping validator stops descent."""
    model = root
    for part in loc:
        if isinstance(part, int):
            model = next(iter(get_args(model)), None)
        elif (
            isinstance(model, type)
            and issubclass(model, BaseModel)
            and part in model.model_fields
        ):
            model = model.model_fields[part].annotation
        else:
            return
        if type(None) in get_args(model):
            model = next(t for t in get_args(model) if t is not type(None))
    if not isinstance(model, type) or not issubclass(model, BaseModel):
        return
    # Keep the owner's field validators, configuration and sibling data. Only
    # bypass the model validators which stopped descent in the first place.
    node = model.__pydantic_core_schema__
    definitions = []
    config = None
    while node["type"] != "model-fields":
        if node["type"] == "definitions":
            definitions.extend(node["definitions"])
        if node["type"] == "model":
            config = node.get("config")
        node = node["schema"]
    fields = {k: v for k, v in node["fields"].items() if k in data}
    schema = {**node, "fields": fields}
    if definitions:
        schema = core_schema.definitions_schema(schema, definitions)
    try:
        SchemaValidator(schema, config).validate_python(
            deepcopy({k: data[k] for k in fields}), extra="forbid"
        )
    except ValidationError as exc:
        for error in exc.errors():
            yield {**error, "loc": (*loc, *error["loc"])}


def _recovery_errors(model, data, errors):
    """Recover dependencies missed by loader, subtree or parent refusals."""
    # The loader checks model and sites before constructing the root. A
    # plain loader refusal can precede both, leaving no locations at all.
    pending = deque(errors)
    root = {k: v for k, v in data.items() if not errors or k not in {"model", "sites"}}
    # Recovery bypasses loader preparation. Discard the same obsolete facet
    # keys as the layer model before replaying the supplied site fields.
    root, _ = strip_vertical_layer_cross_facet_keys_in_raw_config(root)
    pending.extend(_child_errors(model, (), root))
    while pending:
        error = pending.popleft()
        yield error
        value = error.get("input")
        loc = error.get("loc", ())
        if (
            loc
            and error["type"] == "value_error"
            and isinstance(value, Mapping)
            and "value" not in value
        ):
            pending.extend(_child_errors(model, loc, value))


def _build_model(
    cfg_data: Mapping[str, Any],
) -> tuple[Any | None, tuple[tuple[str, ...], ...]]:
    """Build the model, retaining structural locations until after matching."""
    from ..core.config import SUEWSConfig  # ruff: ignore[import-outside-top-level]

    try:
        return SUEWSConfig.from_dict(dict(cfg_data)), ()
    except Exception as exc:
        errors = _validation_errors(exc)
        # The loader wraps spelling-fold TypeErrors as schema drift. Replaying
        # that same fold cannot recover the model. Still check the sites and
        # root settings independently of the unreadable physics block.
        paths = {}
        raw_model = cfg_data.get("model")
        if (
            not errors
            and isinstance(exc.__context__, TypeError)
            and isinstance(raw_model, Mapping)
            and "physics" in raw_model
        ):
            other = {k: v for k, v in raw_model.items() if k != "physics"}
            cfg_data = {**cfg_data, "model": other}
            paths["model", "physics"] = None
    with SUEWSConfig._scheme_validation_context(
        **SUEWSConfig._resolve_scheme_context_kwargs(cfg_data)
    ):
        for error in _recovery_errors(SUEWSConfig, cfg_data, errors):
            path = _location_segments(error.get("loc", ()), cfg_data, error)
            if path:
                paths[path] = None
    return None, tuple(paths)


def _as_issue(result: ValidationResult) -> Issue:
    return dataclasses.replace(result.to_issue(), phase="C")


def evaluate_engine_contract_alongside_errors(
    cfg_data: Any,
    *,
    reported_messages: Iterable[str] = (),
    invalid_paths: Iterable[str] = (),
    reported_rule_ids: Iterable[str] = (),
    skipped_rule_ids: Iterable[str] = (),
    profile: str = "public",
) -> tuple[list[Issue], list[RuleEvaluationRecord]]:
    """Run the engine-contract rules on a document that has other errors.

    Parameters
    ----------
    cfg_data : Mapping
        The configuration document as validated.
    reported_messages : iterable of str
        Messages of the errors already reported; a finding repeating one is
        dropped.
    invalid_paths : iterable of str
        Fields already found invalid, in addition to those the model check
        finds here.
    reported_rule_ids : iterable of str
        Rules whose findings are already in the report; their findings are
        not repeated.
    skipped_rule_ids : iterable of str
        Rules already reported as skipped; their skip notices are not
        repeated.
    profile : str
        Validation profile.

    Returns
    -------
    tuple of (list of Issue, list of RuleEvaluationRecord)
        Issues to report and one evaluation record per engine-contract rule.
    """
    from .readiness import (  # ruff: ignore[import-outside-top-level]
        _check_config_engine_contract,
        _drop_reported_findings,
        _finding_reported,
    )

    if not isinstance(cfg_data, Mapping):
        return [], []
    config_obj, model_invalid = _build_model(cfg_data)
    held = tuple(dict.fromkeys([*model_invalid, *invalid_paths]))
    known = [msg for msg in reported_messages if msg]
    reported_rule_ids = set(reported_rule_ids)
    skipped_rule_ids = set(skipped_rule_ids)

    registry = RulesRegistry(
        context=ValidationContext(yaml_data=dict(cfg_data), profile=profile),
        levels=ENGINE_CONTRACT_LEVELS,
    )
    rule_ids = set(registry.selected_rule_ids())
    results, records = registry.run_validation_with_records(
        profile=profile, invalid_paths=held
    )

    issues: list[Issue] = []
    if config_obj is not None:
        # When the model builds, ``validate_for_engine`` is the reference: its
        # finding is reported under the engine-contract code, and the rules
        # below add only what its stop-at-first pass did not reach.
        for issue in _check_config_engine_contract(config_obj, None):
            message = _drop_reported_findings(issue.message, known)
            if message is not None:
                issues.append(dataclasses.replace(issue, message=message))
                known.append(message)
    for result in results:
        if result.rule_id not in rule_ids or result.code == _INVALID_FIELD_CODE:
            # Structure errors and refused switches are the main pass's to report.
            continue
        is_skip = (result.code or "").startswith("VALIDATOR.RULE_SKIPPED.")
        if is_skip and result.rule_id in skipped_rule_ids:
            continue
        if not is_skip and (
            result.rule_id in reported_rule_ids
            or _finding_reported(result.message, known)
        ):
            continue
        issues.append(_as_issue(result))
        known.append(result.message)

    # Records describe the findings retained under that rule's own ID.
    return issues, _reconciled_records(records, issues, rule_ids)


def _reconciled_records(records, issues, rule_ids):
    reconciled = []
    for rec in records:
        if rec.rule_id not in rule_ids:
            continue
        kept = [issue for issue in issues if issue.rule_id == rec.rule_id]
        if len(kept) != rec.issue_count:
            blocking = any(issue.severity == "ERROR" for issue in kept)
            reconciled.append(
                dataclasses.replace(
                    rec,
                    issue_count=len(kept),
                    blocks=blocking,
                    verdict=rec.verdict if blocking else ("notice" if kept else None),
                )
            )
        else:
            reconciled.append(rec)
    return reconciled


def engine_contract_rule_ids() -> tuple[str, ...]:
    """Return the ids of the registered engine-contract (``run_ready``) rules."""
    return RulesRegistry(levels=ENGINE_CONTRACT_LEVELS).selected_rule_ids()


def not_evaluated_records() -> list[RuleEvaluationRecord]:
    """Return a skipped record for each engine-contract rule not run.

    The engine-contract rules run only beside other errors; on a clean
    configuration ``validate_for_engine()`` judges the same contract.
    """
    return [
        RuleEvaluationRecord(rule_id=rule_id, status="skipped")
        for rule_id in engine_contract_rule_ids()
    ]
