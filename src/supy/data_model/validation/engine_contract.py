"""Engine-contract checks reported beside other model errors (gh#2670).

When collect-all validation has already found an error, the configuration may
not build, and ``SUEWSConfig.validate_for_engine()`` stops at its first
failing check, so engine-contract findings independent of that error were
lost. Here the engine-contract (``run_ready``) catalogue rules run on the
document itself:

- a rule whose inputs are valid runs and reports under its own ``rule_id``;
- a rule that reads a field the model check found invalid is held back and
  reported as skipped, naming that field; no default is put in its place;
- a rule that would read a schema default because the field is there only
  under a misspelt key is held back in the same way, naming that key.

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

from ..core.field_names import spellings_of
from ..core.profile import TEN_MINUTE_PROFILE_PATHS
from ..core.surface import strip_vertical_layer_cross_facet_keys_in_raw_config
from .applicability import RuleApplicability, thaw_for_source_view
from .catalogue.land_cover_rules import drain_equation
from .catalogue.required_input_rules import capacity_reader
from .catalogue.rules_core import (
    MAIN_PASS_LEVELS,
    STATIC_RULE_CATALOGUE,
    RuleEvaluationRecord,
    RulesRegistry,
    ValidationContext,
    ValidationResult,
    blocking_field_paths,
    field_label,
    normalise_field_path,
)
from .core.yaml_helpers import get_ref_or_bare, read_section
from .pipeline.document import is_ref_wrapper, read_raw_tokens
from .pipeline.report_schema import (
    Issue,
    _typo_distance,
    finding_identity_key,
    is_invalid_field_finding,
)
from .required_fields import (
    BIOGENIC_CO2_ENH_FIELDS,
    BIOGENIC_CO2_ENH_SURFACE,
    BIOGENIC_CO2_NON_NULL_FAMILIES,
    BIOGENIC_CO2_REQUIRED,
    BIOGENIC_CO2_SURFACES,
    DAY_PROFILE_DAYS,
    DAY_PROFILE_HEAT_ALWAYS,
    DYOHM_BUILDING_LAYERS_REQUIRED,
    LAI_POWER_REQUIRED,
    LAND_COVER_SURFACES,
    WATER_USE_MODELLED,
    WATER_USE_OBSERVED,
)
from .rules.emissions import PROFILES
from .rules.engine_contract_kernels import (
    DAY_PROFILE_FIELDS,
    active_fraction,
    storage_fields,
    storage_method,
)
from .rules.hard_invariants import (
    _IRRIGATION_WEEKDAYS,
    is_modelled_irrigation_active,
    resolve_water_use_code,
)
from .rules.land_cover_kernels import NON_WATER_SURFACE_NAMES, VEGETATED_SURFACES
from .rules.typed_view import (
    WAVE1_FIELD_KINDS,
    lax_integer,
    model_integer,
    read_field,
    surface_fraction,
    surface_properties,
)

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
    "drainage_blocks_present": ("sfr", *spellings_of(None, "storage_drain_params")),
    "vegetation_albedo_range": ("sfr", "alb_min", "alb_max"),
    "deciduous_porosity_range": ("porosity_min_deciduous", "porosity_max_deciduous"),
}


_VEGETATED = tuple(name for name, _ in VEGETATED_SURFACES)
_SURFACES = {
    "vegetation_albedo_range": _VEGETATED,
    "vegetation_lai_max_positive": _VEGETATED,
    "deciduous_porosity_range": ("dectr",),
    "water_distribution_routing": LAND_COVER_SURFACES,
}


def _is_daywat_switch_path(path: Any) -> bool:
    norm = tuple(normalise_field_path(path).split("."))
    return (
        len(norm) >= 5
        and norm[0] == "sites"
        and norm[2:5] == ("properties", "irrigation", "daywat")
    )


def _water_use_observed(view) -> bool:
    try:
        raw = view.physics.read("water_use", WATER_USE_MODELLED)
    except (TypeError, ValueError):
        return False
    return resolve_water_use_code(raw) == WATER_USE_OBSERVED


def _scheme_instances(site, storage, *, water_observed: bool):
    """Separate profile switches from surface-specific null checks."""
    index = site.index
    props = f"sites[{index}].properties"
    for section, name in DAY_PROFILE_FIELDS:
        always = section == "heat" and name in DAY_PROFILE_HEAT_ALWAYS
        for day in DAY_PROFILE_DAYS:
            field = f"{section}.{name}.{day}"
            path = f"{props}.anthropogenic_emissions.{field}"
            yield (
                (index, f"emissions.{field}"),
                (path,) if always else ("model.physics.emissions", path),
            )
    if not water_observed:
        for day in _IRRIGATION_WEEKDAYS:
            flag = f"{props}.irrigation.daywat.{day}"
            yield (index, f"daywat.{day}"), ("model.physics.water_use", flag)
            yield (
                (index, f"daywatper.{day}"),
                ("model.physics.water_use", flag, f"{props}.irrigation.daywatper.{day}"),
            )
    veg_active = any(
        (sfr := active_fraction(surface_fraction(sprops))) is not None and sfr <= 1.0
        for surf in BIOGENIC_CO2_SURFACES
        if (sprops := surface_properties(site, surf)) is not None
    )
    for surface in LAND_COVER_SURFACES:
        prefix = f"{props}.land_cover.{surface}"
        if surface in BIOGENIC_CO2_SURFACES:
            for name in BIOGENIC_CO2_NON_NULL_FAMILIES:
                yield (
                    (index, f"emissions.{surface}.{name}"),
                    ("model.physics.emissions", f"{prefix}.sfr", f"{prefix}.{name}"),
                )
            if surface == BIOGENIC_CO2_ENH_SURFACE:
                extra_reads = (
                    ()
                    if veg_active
                    else tuple(
                        f"{props}.land_cover.{surf}.sfr"
                        for surf in BIOGENIC_CO2_SURFACES
                    )
                )
            else:
                extra_reads = (
                    *(
                        f"{props}.land_cover.{surf}.sfr"
                        for surf in BIOGENIC_CO2_SURFACES
                    ),
                    *(
                        f"{props}.land_cover.{surf}.{coef}"
                        for surf in BIOGENIC_CO2_SURFACES
                        for coef in ("alpha_bio_co2", "beta_bio_co2", "theta_bio_co2")
                    ),
                    *(
                        f"{props}.land_cover.{BIOGENIC_CO2_ENH_SURFACE}.{coef}"
                        for coef in BIOGENIC_CO2_ENH_FIELDS
                    ),
                )
            for name in BIOGENIC_CO2_ENH_FIELDS:
                yield (
                    (index, f"emissions.{surface}.{name}"),
                    ("model.physics.emissions", *extra_reads, f"{prefix}.{name}"),
                )
        fields = tuple(storage_fields(storage, surface))
        entries = surface_properties(site, surface) or {}
        for field in fields:
            reads = ("model.physics.storage_heat", f"{prefix}.{field}")
            if get_ref_or_bare(entries, field, default="") is None:
                # Only a null needs to know whether the surface has an area.
                reads += (f"{prefix}.sfr",)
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
    "physics_scheme_fields_present": (),
    "net_radiation_observed_ldown_sample_forcing": ("model.physics.net_radiation",),
    "forcing_height": ("model.physics.net_radiation",),
    "land_cover": (),
    "geographic": ("model.control.start_time",),
    "morphology": (
        "model.physics.frontal_area_index",
        *(_SITE + f"land_cover.{name}.sfr" for name in ("bldgs", "evetr", "dectr")),
    ),
    "irrigation_weekday_flags": ("model.physics.water_use",),
    "irrigation": ("model.physics.water_use", "model.control.start_time", *_WEEKDAYS),
    "veg_albedo": (
        *(_SITE + f"land_cover.{name}.sfr" for name in _VEGETATED),
        *(f"sites.*.initial_states.{name}.alb_id" for name in _VEGETATED),
    ),
    "snow_parameter_order": ("model.physics.snow_use",),
    "snow_block_present": ("model.physics.snow_use", _FRACTIONS),
    "soil_observation_consistency": (
        "model.physics.soil_moisture",
        _SITE + "soil_observation",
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
    # These name what a null block lacks and skip a block of a wrong type, so
    # only what decides whether a value is read holds them back.
    "co2_parameters_present": ("model.physics.emissions",),
    "snow_initial_states_range": ("model.physics.snow_use",),
    "stebbs_blocks_present": (_STEBBS, "model.physics.storage_heat"),
    "ten_minute_profile_keys": (),
    "setpoint": (_STEBBS, "model.physics.stebbs.setpoint"),
    "stebbs_ten_minute_profiles_complete": (_STEBBS,),
    "archetype_properties": (_STEBBS,),
    "occupants_metabolism": (_STEBBS,),
    "daylight_control": (_STEBBS,),
    "stebbs_props": (_STEBBS,),
    "same_albedo": (_STEBBS,),
    "same_emissivity": (_STEBBS,),
    "stebbs_required_parameters": (_STEBBS,),
    "wwr_wall_window_cleanup": (_STEBBS,),
    "setpoint_cleanup": (_STEBBS,),
    "same_surface_property_uniform": (
        _STEBBS,
        *(
            _SITE + f"building_archetype.{prop}_{facet}_external"
            for facet in ("roof", "wall")
            for prop in ("emissivity", "reflectivity")
        ),
        *(
            _SITE + f"vertical_layers.{facet}.*.{prop}"
            for facet in ("roofs", "walls")
            for prop in ("alb", "emis")
        ),
    ),
    "internal_shading": (_STEBBS, _SITE + "stebbs.internal_shading"),
    STATIC_RULE_CATALOGUE["rcmethod_capacity_fix"].depends_on[0]: (
        _STEBBS,
        "model.physics.stebbs.capacitance",
    ),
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


def _site_reads(rule_id, site, reads, *, water_observed: bool = False):
    """Bind selectors and the concrete blocks the site adapter consumes."""
    paths = _PREREQUISITES.get(rule_id, reads)
    if rule_id == "site_scheme_scalars_present":
        # The rule counts an unusable STEBBS switch or EHC coupling as off, so
        # neither holds back the scalars that do not depend on them.
        paths = tuple(
            path
            for path in reads
            if path
            not in {
                "model.physics.stebbs.enabled",
                "model.physics.ehc_surface_coupling",
            }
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
                tuple(
                    _SITE + f"snow.ohm_coef.winter_wet.{coef}"
                    for coef in ("a1", "a2", "a3")
                )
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
    return tuple(
        path.replace("sites.*.", f"sites.{site.index}.", 1)
        for path in paths
        if path not in {"sites.*.name", "sites.*.gridiv"}
    )


def _irrigation_instances(site, view, *, water_observed: bool):
    """Yield per-field and per-surface irrigation engine-input instances."""
    irr = site.properties.get("irrigation")
    irr_mapping = irr if isinstance(irr, Mapping) else None
    irr_prefix = f"sites.{site.index}.properties.irrigation"
    try:
        raw_water_use = view.physics.read("water_use", WATER_USE_MODELLED)
    except (TypeError, ValueError):
        raw_water_use = None
    daywat_active = (
        not water_observed
        and irr_mapping is not None
        and is_modelled_irrigation_active(raw_water_use, irr_mapping)
    )
    daywat_reads = (
        ()
        if water_observed or daywat_active or irr_mapping is None
        else (f"{irr_prefix}.daywat",)
    )
    for field_name in ("faut", "h_maintain", "internalwateruse_h"):
        field_reads: tuple[str, ...] = ("model.physics.water_use",)
        if irr_mapping is not None:
            field_reads += (f"{irr_prefix}.{field_name}",)
        if field_name != "internalwateruse_h" or not water_observed:
            field_reads += daywat_reads
        yield (site.index, field_name), field_reads
    for surface in LAND_COVER_SURFACES:
        yield (
            (site.index, surface),
            (
                "model.physics.water_use",
                *(
                    f"sites.{site.index}.properties.land_cover.{surface}.{key}"
                    for key in spellings_of(None, "irrigation_fraction")
                ),
            ),
        )


def _hourly_profile_instances(site, view, *, water_observed: bool):
    """Plan hourly profile checks per owner so unrelated surface errors do not block them."""
    snow = site.properties.get("snow")
    irr = site.properties.get("irrigation")
    irr_mapping = irr if isinstance(irr, Mapping) else None
    prefix = f"sites.{site.index}.properties."
    try:
        raw_water_use = view.physics.read("water_use", WATER_USE_MODELLED)
    except (TypeError, ValueError):
        raw_water_use = None
    irr_active = (
        not water_observed
        and irr_mapping is not None
        and is_modelled_irrigation_active(raw_water_use, irr_mapping)
    )
    weekdays = (
        ()
        if water_observed or irr_active
        else tuple(
            path.replace("sites.*.", f"sites.{site.index}.", 1) for path in _WEEKDAYS
        )
    )
    try:
        snow_code = view.physics.code("snow_use", 0)
    except (TypeError, ValueError):
        snow_code = None
    snow_surface_active = any(
        (sfr := surface_fraction(sprops)) is not None and 0.0 < sfr <= 1.0
        for surf in NON_WATER_SURFACE_NAMES
        if (sprops := surface_properties(site, surf)) is not None
    )
    non_water_fracts = (
        ()
        if snow_code == 0 or snow_surface_active
        else tuple(f"{prefix}land_cover.{surf}.sfr" for surf in NON_WATER_SURFACE_NAMES)
    )
    for owner, fields in PROFILES.items():
        if owner == "snow":
            if not (
                isinstance(snow, Mapping)
                and any(isinstance(snow.get(field), Mapping) for field in fields)
            ):
                continue
            deps: tuple[str, ...] = ("model.physics.snow_use", *non_water_fracts)
        elif owner == "irrigation":
            deps = ("model.physics.water_use", *weekdays)
        else:
            deps = ("model.physics.emissions",)
        yield (site.index, owner), deps


def _surface_input_instances(site, _view):
    """Hold back each value by what decides whether it is needed, and no other."""
    yield (site.index, "frontal_area"), ("model.physics.frontal_area_index",)
    yield (site.index, "leaf_area"), ("model.physics.laimethod",)
    land = f"sites.{site.index}.properties.land_cover"
    for surface in NON_WATER_SURFACE_NAMES:
        yield (site.index, surface), (f"{land}.{surface}.sfr",)


def _storage_capacity_instances(site, view):
    """Hold the capacity back only while no value given already asks for it."""
    land = f"sites.{site.index}.properties.land_cover"
    for surface in LAND_COVER_SURFACES:
        props = surface_properties(site, surface) or {}
        equation = drain_equation(props.get("storage_drain_params"))
        drain = f"{land}.{surface}.storage_drain_params"
        reads = [f"{land}.{surface}.sfr", f"{drain}.store_max"]
        if capacity_reader(view, surface, equation and equation.value) is None:
            reads.append("model.physics.evapmethod")
            if surface != "water":
                reads.append(f"{drain}.drain_eq")
            if surface == "bldgs":
                reads += ["model.physics.net_radiation", "model.physics.storage_heat"]
        yield (site.index, surface), tuple(reads)


def _ohm_coefficient_instances(site, _view):
    """Hold back each surface by its own fraction and the storage heat scheme."""
    land = f"sites.{site.index}.properties.land_cover"
    for surface in LAND_COVER_SURFACES:
        yield (
            (site.index, surface),
            ("model.physics.storage_heat", f"{land}.{surface}.sfr"),
        )


def _conductance_instances(site, _view):
    """One vegetated surface with an area is enough to need the parameters."""
    for surface in _VEGETATED:
        yield (
            (site.index, surface),
            (f"sites.{site.index}.properties.land_cover.{surface}.sfr",),
        )


_REQUIRED_INPUT_INSTANCES = {
    "conductance_parameters_present": _conductance_instances,
    "surface_inputs_present": _surface_input_instances,
    "storage_capacity_present": _storage_capacity_instances,
    "ohm_coefficients_present": _ohm_coefficient_instances,
}


def _site_special_instances(rule_id, site, view, *, water_observed: bool):
    """Yield per-site instances for rules with fine-grained branch splits."""
    if rule_id == "hourly_profile_complete":
        yield from _hourly_profile_instances(site, view, water_observed=water_observed)
        return
    if rule_id == "stebbs_blocks_present":
        try:
            stebbs_on = view.physics.stebbs_method_int in {1, 2}
        except (TypeError, ValueError):
            stebbs_on = False
        yield (
            (site.index, "site"),
            (_STEBBS,) if stebbs_on else (_STEBBS, "model.physics.storage_heat"),
        )
        return
    if rule_id == "active_scheme_nulls":
        yield from _scheme_instances(
            site, storage_method(view.physics.raw), water_observed=water_observed
        )
        return
    if rule_id == "irrigation_engine_inputs_present":
        yield from _irrigation_instances(site, view, water_observed=water_observed)
        return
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
        return
    if rule_id in _REQUIRED_INPUT_INSTANCES:
        yield from _REQUIRED_INPUT_INSTANCES[rule_id](site, view)
        return
    if rule_id == "vegetation_albedo_range":
        root = f"sites[{site.index}]"
        land = f"{root}.properties.land_cover"
        for surface in _VEGETATED:
            endpoints = tuple(
                f"{land}.{surface}.{field}" for field in ("alb_min", "alb_max", "sfr")
            )
            yield (site.index, f"{surface}.endpoints"), endpoints
            yield (
                (site.index, f"{surface}.initial"),
                (
                    *endpoints,
                    f"{root}.initial_states.{surface}.alb_id",
                    "strict_initial_state_bounds",
                ),
            )


_SPECIAL_SITE_RULES = frozenset({
    "hourly_profile_complete",
    "stebbs_blocks_present",
    "active_scheme_nulls",
    "irrigation_engine_inputs_present",
    "dyohm_storage_inputs",
    "vegetation_albedo_range",
    *_REQUIRED_INPUT_INSTANCES,
})


def _instances(rule_id, view, reads):
    """Bind catalogue reads to original site indices before calling a kernel."""
    if rule_id == "output_frequency_timestep":
        yield (0, "freq"), ("model.control.output.freq",)
        yield (0, "divisibility"), ("model.control.tstep", "model.control.output.freq")
        return
    if not any(path.startswith("sites.") for path in reads):
        yield (0, "global"), _PREREQUISITES.get(rule_id, reads)
        return
    water_observed = _water_use_observed(view)
    for site in view.sites:
        if rule_id in _SPECIAL_SITE_RULES:
            yield from _site_special_instances(
                rule_id, site, view, water_observed=water_observed
            )
            continue
        if rule_id not in _SURFACE_FIELDS:
            yield (
                (site.index, "site"),
                _site_reads(rule_id, site, reads, water_observed=water_observed),
            )
            continue
        root = f"sites[{site.index}]"
        land = f"{root}.properties.land_cover"
        surfaces = _SURFACES.get(rule_id, NON_WATER_SURFACE_NAMES)
        for surface in surfaces:
            fields = _SURFACE_FIELDS[rule_id]
            if rule_id == "water_distribution_routing" and surface == "water":
                # Water takes no routing block, so its fraction is not looked at.
                fields = ("waterdist",)
            props = surface_properties(site, surface)
            if (
                "sfr" in fields
                and rule_id != "water_distribution_routing"
                and isinstance(props, Mapping)
                and surface_fraction(props) == 0
            ):
                continue
            yield (site.index, surface), tuple(
                f"{land}.{surface}.{field}" for field in fields
            )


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
        if freq is not None and lax_integer(freq) is None:
            yield "model.control.output.freq"


def plan_instances(
    items, view, inspection, metadata, levels, invalid_paths, *, build_model=True
):
    """Plan before execution, independently of how refused switches are reported."""
    supplied = tuple(invalid_paths)
    model_invalid = ()
    if build_model and (
        levels is None or set(MAIN_PASS_LEVELS).intersection(levels)
    ):
        _, model_invalid = _build_model(thaw_for_source_view(view.raw))
    # The canonical switch keys include those covered by domain-specific
    # errors. Keep the original spelling of any more specific model error.
    switches = (*inspection.switch_errors, *inspection.null_switch_errors)
    if _water_use_observed(view):
        switches = tuple(path for path in switches if not _is_daywat_switch_path(path))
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


def _site_by_index(view, index_str: str):
    return next((site for site in view.sites if str(site.index) == index_str), None)


def _diagnoses_wave1_value(rule_id, path, site) -> bool:
    """Return True when a Wave-1 catalogue rule itself owns *path*'s value check."""
    if (
        rule_id == "dyohm_storage_inputs"
        and len(path) in {7, 8}
        and path[2:6] == ("properties", "land_cover", "bldgs", "thermal_layers")
        and path[6] in DYOHM_BUILDING_LAYERS_REQUIRED
    ):
        bldgs = surface_properties(site, "bldgs")
        layers = (
            read_section(bldgs, "thermal_layers").mapping if bldgs is not None else None
        )
        return isinstance(layers, Mapping) and isinstance(
            layers.get(path[6]), (list, tuple)
        )
    if (
        rule_id == "soil_observation_consistency"
        and len(path) == 5
        and path[2:4] == ("properties", "soil_observation")
        and path[4] == "layer_depth"
    ):
        soil_obs = read_section(site.raw, "properties", "soil_observation").mapping
        return (
            isinstance(soil_obs, Mapping)
            and read_field(soil_obs, "layer_depth").state == "value"
        )
    if (
        rule_id == "vegetation_albedo_range"
        and len(path) == 5
        and path[2] == "initial_states"
        and path[4] == "alb_id"
    ):
        state = read_section(site.raw, "initial_states", path[3]).mapping
        return (
            isinstance(state, Mapping) and read_field(state, "alb_id").state == "value"
        )
    if (
        rule_id == "water_distribution_routing"
        and len(path) == 7
        and path[2:4] == ("properties", "land_cover")
        and path[5] == "waterdist"
    ):
        props = surface_properties(site, path[4])
        wd = read_section(props, "waterdist").mapping if props is not None else None
        return (
            isinstance(wd, Mapping)
            and read_field(wd, path[6], WAVE1_FIELD_KINDS["to_*"]).state == "value"
        )
    if (
        rule_id == "vegetation_lai_max_positive"
        and len(path) == 7
        and path[2:4] == ("properties", "land_cover")
        and path[5:] == ("lai", "lai_max")
    ):
        props = surface_properties(site, path[4])
        lai = read_section(props, "lai").mapping if props is not None else None
        return (
            isinstance(lai, Mapping) and read_field(lai, "lai_max").state == "value"
        )
    return False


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
    # Both rules report the lists that a null block of thermal layers lacks.
    if (
        rule_id in {"ehc_facet_inputs_present", "dyohm_storage_inputs"}
        and len(path) == 6
        and path[2:4] == ("properties", "land_cover")
        and path[5] == "thermal_layers"
    ):
        site = _site_by_index(view, path[1])
        props = None if site is None else surface_properties(site, path[4])
        return props is not None and props.get("thermal_layers", {}) is None
    if rule_id == "ehc_facet_inputs_present":
        return path[2:3] == ("initial_states",) and path[-1] == "temperature"
    if len(path) > 1:
        site = _site_by_index(view, path[1])
        if site is not None and _diagnoses_wave1_value(rule_id, path, site):
            return True
    return path[2:] in _DIAGNOSTIC_FIELDS.get(rule_id, ())


class _ShadowedField(tuple):
    """Location of a field left out of the file because its key is misspelt.

    ``written`` is where the misspelt key stands, for display.
    """

    written: str


def _scope(meta, view, invalid):
    """Return blocked instances, the invalid fields and whether any can run."""
    if not invalid:
        return _Scope()
    shadowed = [path for path in invalid if isinstance(path, _ShadowedField)]
    plain = [
        path
        for path in invalid
        if not isinstance(path, _ShadowedField)
        and not _diagnoses(meta.rule_id, path, view)
    ]
    blocked = []
    paths = {}
    runnable = False
    for key, reads in _instances(meta.rule_id, view, meta.reads):
        held = (
            *blocking_field_paths(reads, plain),
            *(f.written for f in shadowed if blocking_field_paths(reads, (f,))),
        )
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
            (*plain, *shadowed),
        )
    )
    return _Scope(tuple(blocked), tuple(paths.values()), runnable, activity_unknown)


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
        and not is_ref_wrapper(raw)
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


def _model_at(root, loc):
    """Return the model class that describes the block at *loc*, or ``None``."""
    model = root
    for part in loc:
        if isinstance(part, int) or part.isdecimal():
            model = next(iter(get_args(model)), None)
        elif (
            isinstance(model, type)
            and issubclass(model, BaseModel)
            and part in model.model_fields
        ):
            model = model.model_fields[part].annotation
        else:
            return None
        if type(None) in get_args(model):
            model = next(t for t in get_args(model) if t is not type(None))
    if isinstance(model, type) and issubclass(model, BaseModel):
        return model
    return None


def _shadowed_fields(root, path, data):
    """Yield the fields that the unknown key at *path* looks like a misspelling of.

    The value under a misspelt key never reaches a rule, which would judge the
    schema default instead and report a value the user did not write. Only a
    field with a default is returned: one without is simply missing, and its
    rules say so. A key from an older schema is a rename, not a misspelling.
    """
    from ..core.config import (  # ruff: ignore[import-outside-top-level]
        _legacy_yaml_key_suggestion,
    )

    *parent, key = path
    model = _model_at(root, parent)
    tokens = [int(part) if part.isdecimal() else part for part in parent]
    block = read_raw_tokens(data, tokens)
    if model is None or not isinstance(block, Mapping):
        return
    for name, field in model.model_fields.items():
        if (
            _typo_distance(key, name) is None
            or any(spelling in block for spelling in spellings_of(None, name))
            or field.is_required()
            or field.get_default(call_default_factory=True) is None
            or _legacy_yaml_key_suggestion(key) is not None
        ):
            continue
        shadowed = _ShadowedField((*parent, name))
        shadowed.written = field_label(path)
        yield shadowed


def _child_errors(root, loc, data):
    """Check children independently when a mapping validator stops descent."""
    model = _model_at(root, loc)
    if model is None:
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
    except OverflowError:
        return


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
            and not is_ref_wrapper(value)
        ):
            pending.extend(_child_errors(model, loc, value))


def _build_model(
    cfg_data: Mapping[str, Any],
) -> tuple[Any | None, tuple[tuple[str, ...], ...]]:
    """Build the model, retaining structural locations until after matching."""
    from ..core.config import SUEWSConfig  # ruff: ignore[import-outside-top-level]

    try:
        return SUEWSConfig._from_dict_impl(dict(cfg_data), _entry_prepared=True), ()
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
            if path and error.get("type") == "extra_forbidden":
                paths |= dict.fromkeys(_shadowed_fields(SUEWSConfig, path, cfg_data))
    return None, tuple(paths)


def _as_issue(result: ValidationResult) -> Issue:
    return dataclasses.replace(result.to_issue(), phase="C")


def evaluate_engine_contract_alongside_errors(
    cfg_data: Any,
    *,
    reported_messages: Iterable[str] = (),
    reported_keys: Iterable[tuple[str, str]] = (),
    invalid_paths: Iterable[str] = (),
    reported_rule_ids: Iterable[str] = (),
    profile: str = "public",
    raw_issues_out: list[Issue] | None = None,
) -> tuple[list[Issue], list[RuleEvaluationRecord]]:
    """Run the engine-contract rules on a document that has other errors.

    Parameters
    ----------
    cfg_data : Mapping
        The configuration document as validated.
    reported_messages : iterable of str
        Deprecated unused parameter kept for signature compatibility;
        deduplication uses *reported_keys* (``(normalised_path, code)``).
    reported_keys : iterable of (str, str)
        ``(normalised_path, code)`` keys of findings already reported;
        matching findings are not repeated.
    invalid_paths : iterable of str
        Fields already found invalid, in addition to those the model check
        finds here.
    reported_rule_ids : iterable of str
        Rules whose findings are already in the report; their findings are
        not repeated.
    profile : str
        Validation profile.

    Returns
    -------
    tuple of (list of Issue, list of RuleEvaluationRecord)
        Issues to report and one evaluation record per engine-contract rule.
    """
    from .readiness import (  # ruff: ignore[import-outside-top-level]
        _check_config_engine_contract,
    )

    _ = reported_messages
    if not isinstance(cfg_data, Mapping):
        return [], []
    config_obj, model_invalid = _build_model(cfg_data)
    held = tuple(dict.fromkeys([*model_invalid, *invalid_paths]))
    external_keys: set[tuple[str, str]] = {k for k in reported_keys if k is not None}
    model_rule_keys: set[tuple[str, tuple[str, str]]] = set()
    reported_rule_ids = set(reported_rule_ids)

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
        # findings are kept when not already reported under the same
        # ``(path, code)`` key, and the rules below add only what its
        # stop-at-first pass did not reach.
        for issue in _check_config_engine_contract(config_obj, None):
            if raw_issues_out is not None:
                raw_issues_out.append(issue)
            key = finding_identity_key(issue)
            if key is not None and key in external_keys:
                continue
            issues.append(issue)
            if key is not None and issue.rule_id:
                model_rule_keys.add((issue.rule_id, key))
    for result in results:
        if (
            result.rule_id not in rule_ids
            or is_invalid_field_finding(result)
            or (result.severity or result.status or "").upper() == "PASS"
        ):
            # Structure errors and refused switches are the main pass's to report.
            continue
        issue = _as_issue(result)
        if raw_issues_out is not None:
            raw_issues_out.append(issue)
        key = finding_identity_key(issue)
        if result.rule_id in reported_rule_ids or (
            key is not None
            and (key in external_keys or (result.rule_id, key) in model_rule_keys)
        ):
            continue
        issues.append(issue)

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
    """Return a ``not_applicable`` (``disabled``) record for each engine-contract rule not run.

    The engine-contract rules run only beside other errors; on a clean
    configuration ``validate_for_engine()`` judges the same contract.
    """
    return [
        RuleEvaluationRecord(
            rule_id=rule_id, status="not_applicable", reason="disabled"
        )
        for rule_id in engine_contract_rule_ids()
    ]
