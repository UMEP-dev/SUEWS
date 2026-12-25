"""Values without a default that the chosen schemes read and a run cannot do without.

``validation.required_fields`` says which fields these are and when the model
reads them. The report, the loader and the engine handoff all ask the rules
here (:func:`supy.data_model.validation.model_judge.judge_model`).

Asked about a document, the rules name only the values set to null. Which of
the values left out are needed is known once every field of the document reads
(gh#3158), so those are named when the report asks about the model.
"""

from collections.abc import Collection, Iterable, Mapping
from typing import Any

from ...core.physics_families import read_renamed_key
from ...core.type import is_anthropogenic_emissions_active, resolve_emissions_code
from ..core.yaml_helpers import read_section
from ..read_conditions import absent_field_code
from ..required_fields import (
    BUILDING_REQUIRED,
    BUILDING_REQUIRED_PROVIDED_FAI,
    CO2_ANTHROPOGENIC_MIN_METHOD,
    CO2_ONLY_SCALARS,
    CO2_POINT_SOURCE_METHOD_DIGITS,
    CO2_POINT_SOURCE_METHOD_FAMILIES,
    CO2_POINT_SOURCE_REQUIRED,
    CO2_TRAFFIC_TYPE_SCALAR,
    CO2_VEHICLE_ENERGY_SCALAR,
    CONDUCTANCE_REQUIRED,
    DECIDUOUS_REQUIRED,
    DECIDUOUS_REQUIRED_PROVIDED_FAI,
    EHC_STORAGE_HEAT_METHOD,
    EVERGREEN_REQUIRED,
    EVERGREEN_REQUIRED_PROVIDED_FAI,
    HEAT_METABOLISM_SCALARS,
    LAI_CALCULATED_ONLY_REQUIRED,
    LAI_REQUIRED,
    LAND_COVER_SURFACES,
    NON_WATER_SURFACES,
    OHM_COEF_SEASONS,
    OHM_COEF_TERMS,
    QF_STATISTICAL_HEAT_DIGITS,
    SOIL_REQUIRED,
    ohm_coef_read,
)
from ..rules.engine_contract_kernels import storage_method
from ..rules.typed_view import classify_entry, surface_fraction, surface_properties
from .emissions_rules import modelled_lai
from .field_paths import field_paths, property_paths
from .land_cover_rules import drain_equation
from .rules_core import RulesRegistry, ValidationResult
from .waiting import per_site

#: What the model asks these rules about: missing inputs of present surfaces,
#: of the storage heat scheme and of the emissions scheme.
REQUIRED_INPUT_RULES = (
    "surface_inputs_present",
    "conductance_parameters_present",
    "biogenic_co2_inputs_present",
    "ohm_coefficients_present",
    "storage_capacity_present",
    "co2_parameters_present",
)

_ABSENT = object()
#: ``model.physics.evapmethod``, an internal field that keeps its default of 2.
RUTTER_EVAPORATION = 1
_VEGETATED = ("dectr", "evetr", "grass")
_CODES = ("field.missing", "field.needed_by_scheme")


def _states(block: Mapping[str, Any], fields: Iterable[str]) -> dict[str, str]:
    """Return how each of the *fields* without a value is written in *block*.

    A value with only a ``ref`` is not among them: the check of its type names it.
    """
    states = {}
    for field in fields:
        entry = read_renamed_key(block, field, default=_ABSENT)
        state = classify_entry(entry, present=entry is not _ABSENT).state
        if state in {"missing", "null"}:
            states[field] = state
    return states


def _judged(context, states: Mapping[str, str]) -> list[str]:
    """Return the fields of *states* to report: of a document, those set to null."""
    gaps = context.model is not None or context.gaps_are_missing
    return [field for field, state in states.items() if gaps or state == "null"]


def _block_states(
    parent: Mapping[str, Any], name: str, fields: Collection[str]
) -> dict[str, str]:
    """Return :func:`_states` of the block *name*, all null where it is null.

    A block of a wrong type has none: the check of its type reports it.
    """
    section = read_section(parent, name)
    if section.state == "malformed":
        return {}
    if section.state == "null":
        return dict.fromkeys(fields, "null")
    return _states(section.mapping or {}, fields)


def _missing(context, block: Mapping[str, Any], fields: Iterable[str]) -> list[str]:
    """Return the *fields* of *block* that are missing."""
    return _judged(context, _states(block, fields))


def _section(parent: Mapping[str, Any], name: str) -> Mapping[str, Any] | None:
    """Return a block, empty where it is left out or null, None where malformed."""
    section = read_section(parent, name)
    return None if section.state == "malformed" else section.mapping or {}


def _finding(site, path: str, when: str, fix: str, *, fields=()) -> ValidationResult:
    needs = f"needs numbers for {', '.join(fields)}" if fields else "needs a number"
    return ValidationResult(
        status="ERROR",
        category=(
            "EMISSIONS"
            if path.startswith("anthropogenic_emissions")
            else "CONDUCTANCE"
            if path.startswith("conductance")
            else "LAND_COVER"
        ),
        parameter=path,
        path=f"sites[{site.index}].properties.{path}",
        site_index=site.index,
        site_gridid=site.model_gridiv,
        message=f"sites[{site.index}] ({site.model_name}): {path} {needs} when {when}",
        suggested_value=fix,
        code=absent_field_code(path),
        verdict="needs_input",
    )


def _block_findings(
    context, site, parent: Mapping[str, Any], path: str, table, present: str
) -> list[ValidationResult]:
    """Report each missing field of the block at *path*, or the block once.

    *parent* holds the block. It is reported once if it is null, or if all of
    several fields are missing.
    """
    name = path.rpartition(".")[2]
    states = _block_states(parent, name, table)
    missing = _judged(context, states)
    null = read_section(parent, name).state == "null"
    if missing and (null or 1 < len(states) == len(table)):
        return [
            _finding(
                site,
                path,
                present,
                f"Add these fields to {path}",
                fields=states,
            )
        ]
    return [
        _finding(site, f"{path}.{field}", present, table[field][1]) for field in missing
    ]


def _present_surfaces(context, site, names: Collection[str]):
    """Yield ``(name, fields, fraction)`` of the surfaces with an area.

    A surface with a wrong value that decides what it needs is left out; the
    others are still judged.
    """
    for name in names:
        if (site.index, name) in context.blocked_instances:
            continue
        surface = site.model_surface(name)
        sfr = None if surface is None else surface_fraction(surface)
        if sfr is not None and sfr > 0:
            yield name, surface, sfr


def _when_surface(view) -> bool:
    return any(
        (surface := site.model_surface(name)) is not None
        and (surface_fraction(surface) or 0) > 0
        for site in view.sites
        for name in NON_WATER_SURFACES
    )


def _surface_table(name: str, *, given_fai: bool) -> dict[str, tuple[str, str]]:
    """Return the fields directly under a present surface that must be given."""
    own, fai = {
        "bldgs": (BUILDING_REQUIRED, BUILDING_REQUIRED_PROVIDED_FAI),
        "evetr": (EVERGREEN_REQUIRED, EVERGREEN_REQUIRED_PROVIDED_FAI),
        "dectr": (DECIDUOUS_REQUIRED, DECIDUOUS_REQUIRED_PROVIDED_FAI),
    }.get(name, ({}, {}))
    return {**own, **(fai if given_fai else {}), **SOIL_REQUIRED}


def _surface_parts(_site, _view):
    """Hold back each value by what decides whether it is needed, and no other."""
    yield "frontal_area", ("model.physics.frontal_area_index",)
    yield "leaf_area", ("model.physics.laimethod",)
    for surface in NON_WATER_SURFACES:
        yield surface, property_paths(f"land_cover.{surface}.sfr")


@RulesRegistry.add_rule(
    "surface_inputs_present",
    title="Soil, height and leaf area inputs",
    category="LAND_COVER",
    blocking_class="invariant",
    fix="none",
    reads=(
        *field_paths(
            "sites.*.{name,gridiv}",
            "model.physics.{frontal_area_index,laimethod}",
        ),
        *property_paths("land_cover.<land>.sfr"),
    ),
    judges_alone=property_paths(
        "land_cover.<land>.{saturated_hydraulic_conductivity,soil_depth,"
        "soil_store_capacity}",
        "land_cover.bldgs.{bldgh,faibldg}",
        "land_cover.dectr.{fai_deciduous_tree,height_deciduous_tree}",
        "land_cover.evetr.{fai_evergreen_tree,height_evergreen_tree}",
        "land_cover.<vegetated>.lai",
        "land_cover.<vegetated>.lai.{base_temperature,base_temperature_senescence,"
        "gdd_full,lai_max,sdd_full}",
    ),
    waits_for=per_site(_surface_parts),
    switch_paths=("model.physics.frontal_area_index", "model.physics.laimethod"),
    when=_when_surface,
    when_description="A surface other than water has an area (sfr > 0).",
    codes=_CODES,
)
def validate_surface_inputs_present(context) -> list[ValidationResult]:
    """Require the soil, height and leaf area values that a present surface reads.

    A surface other than water with a fraction above zero needs its soil depth,
    soil store capacity and saturated hydraulic conductivity. Buildings and
    trees also need their height, and their frontal area index where
    ``frontal_area_index`` takes it from the file. Vegetation needs
    ``lai.lai_max`` and, unless leaf area is observed, the base temperatures
    and degree-day totals of its growing season. These have no default: left
    out or null, there is nothing to run with. If a surface has none of its
    ``lai`` values, the block is reported once.
    """
    view = context.view
    results = []
    for site in view.sites:
        # A wrong option holds back only the values that it decides about.
        held = {name for index, name in context.blocked_instances if index == site.index}
        given_fai = (
            "frontal_area" not in held
            and view.physics.code("frontal_area_index", 0) == 0
        )
        calculated = "leaf_area" not in held and modelled_lai(view)
        lai_table = {
            **LAI_REQUIRED,
            **(LAI_CALCULATED_ONLY_REQUIRED if calculated else {}),
        }
        for name, surface, sfr in _present_surfaces(context, site, NON_WATER_SURFACES):
            path, present = f"land_cover.{name}", f"{name}.sfr is {sfr:g}"
            table = _surface_table(name, given_fai=given_fai)
            results.extend(
                _finding(site, f"{path}.{f}", present, table[f][1])
                for f in _missing(context, surface, table)
            )
            if name in _VEGETATED:
                results.extend(
                    _block_findings(
                        context,
                        site,
                        surface,
                        f"{path}.lai",
                        lai_table,
                        present,
                    )
                )
    return results


def _when_vegetated(view) -> bool:
    return any(
        (surface := site.model_surface(name)) is not None
        and (surface_fraction(surface) or 0) > 0
        for site in view.sites
        for name in _VEGETATED
    )


def _conductance_parts(_site, _view):
    """One vegetated surface with an area is enough to need the parameters."""
    for path in property_paths("land_cover.<vegetated>.sfr"):
        yield path.split(".")[-2], (path,)


@RulesRegistry.add_rule(
    "conductance_parameters_present",
    title="Surface conductance parameters",
    category="CONDUCTANCE",
    blocking_class="invariant",
    fix="none",
    reads=(
        *field_paths("sites.*.{name,gridiv}"),
        *property_paths("land_cover.<vegetated>.sfr"),
    ),
    judges_alone=property_paths(
        "conductance",
        "conductance.{g_k,g_max,g_q_base,g_q_shape,g_sm,g_t,kmax,s1,s2,th,tl}",
    ),
    waits_for=per_site(_conductance_parts),
    when=_when_vegetated,
    when_description="A vegetated surface has an area (sfr > 0).",
    codes=_CODES,
)
def validate_conductance_parameters_present(context) -> list[ValidationResult]:
    """Require the surface conductance parameters of a site with vegetation.

    The surface conductance scheme uses all eleven: ``g_max``, ``g_k``,
    ``g_q_base``, ``g_q_shape``, ``g_t``, ``g_sm``, ``kmax``, ``s1``, ``s2``,
    ``tl`` and ``th``. None has a default. If all are missing, the
    ``conductance`` block is reported once. A site whose evergreen trees,
    deciduous trees and grass have no area does not need them.
    """
    results = []
    for site in context.view.sites:
        if not any(_present_surfaces(context, site, _VEGETATED)):
            continue
        # site_required_scheme_fields reports a block that is set to null.
        if read_section(site.properties, "conductance").state != "null":
            results.extend(
                _block_findings(
                    context,
                    site,
                    site.properties,
                    "conductance",
                    CONDUCTANCE_REQUIRED,
                    "the surface conductance scheme reads it",
                )
            )
    return results


def _when_ohm(view) -> bool:
    method = storage_method(view.physics.raw)
    names = [name for name in LAND_COVER_SURFACES if ohm_coef_read(method, name)]
    return any(
        (surface := site.model_surface(name)) is not None
        and (surface_fraction(surface) or 0) > 0
        for site in view.sites
        for name in names
    )


def _ohm_parts(_site, _view):
    """Hold back each surface by its own fraction and the storage heat scheme."""
    for surface in LAND_COVER_SURFACES:
        yield (
            surface,
            (
                "model.physics.storage_heat",
                *property_paths(f"land_cover.{surface}.sfr"),
            ),
        )


@RulesRegistry.add_rule(
    "ohm_coefficients_present",
    title="OHM coefficients",
    category="LAND_COVER",
    blocking_class="invariant",
    fix="none",
    reads=(
        *field_paths("sites.*.{name,gridiv}", "model.physics.storage_heat"),
        *property_paths("land_cover.<surface>.sfr"),
    ),
    judges_alone=property_paths(
        "land_cover.<surface>.ohm_coef",
        "land_cover.<surface>.ohm_coef.{summer_dry,summer_wet,winter_dry,winter_wet}",
        "land_cover.<surface>.ohm_coef.{summer_dry,summer_wet,winter_dry,winter_wet}"
        ".{a1,a2,a3}",
    ),
    waits_for=per_site(_ohm_parts),
    switch_paths=("model.physics.storage_heat",),
    when=_when_ohm,
    when_description=(
        "A surface has an area (sfr > 0) and storage_heat is ohm, dyohm, "
        "dyohm_building or stebbs (which does not read those of buildings)."
    ),
    level="run_ready",
    codes=_CODES,
)
def validate_ohm_coefficients_present(context) -> list[ValidationResult]:
    """Require the OHM coefficients that the storage heat scheme reads.

    The scheme uses ``a1``, ``a2`` and ``a3`` of all four seasons on every
    land cover with a fraction above zero. If such a land cover has none of
    the twelve, its ``ohm_coef`` block is reported once. A file that leaves
    them out can be loaded, but not run; one that sets them to null is refused
    on loading too. A land cover without an area does not need them.
    """
    method = storage_method(context.view.physics.raw)
    user = _reader("storage heat method", method)
    results = []
    for site in context.view.sites:
        for name, surface, _ in _present_surfaces(context, site, LAND_COVER_SURFACES):
            if not ohm_coef_read(method, name):
                continue
            path = f"land_cover.{name}.ohm_coef"
            fix = f"Supply a finite value for each coefficient of {path}"
            whole = _finding(
                site,
                path,
                user,
                fix,
                fields=[f"{season}.a1 to a3" for season in OHM_COEF_SEASONS],
            )
            section = read_section(surface, "ohm_coef")
            if section.state in {"null", "malformed"}:
                # The model refuses what is not a block.
                results.extend([whole] if section.state == "null" else [])
                continue
            block = section.mapping or {}
            states = {
                f"{season}.{term}": state
                for season in OHM_COEF_SEASONS
                for term, state in _block_states(block, season, OHM_COEF_TERMS).items()
            }
            missing = _judged(context, states)
            if missing and len(states) == len(OHM_COEF_SEASONS) * len(OHM_COEF_TERMS):
                results.append(whole)
                continue
            # A season set to null is one gap, like any other block.
            null_seasons = [
                season
                for season in OHM_COEF_SEASONS
                if read_section(block, season).state == "null"
            ]
            results.extend(
                _finding(site, f"{path}.{season}", user, fix, fields=OHM_COEF_TERMS)
                for season in null_seasons
            )
            results.extend(
                _finding(
                    site, f"{path}.{field}", user, f"Supply a finite value for {field}"
                )
                for field in missing
                if field.split(".")[0] not in null_seasons
            )
    return results


def _reader(option: str, method: int | None) -> str:
    return (
        f"{option} {method} reads it"
        if method is not None
        else f"the {option} may read it"
    )


def capacity_reader(view, name: str, drain_eq: Any) -> str | None:
    """Return why the run reads ``store_cap`` of surface *name* with an area.

    One reason is enough, whatever the other options are, and an option that
    cannot be read is none. None if there is no reason.
    """

    def holds(test) -> bool:
        try:
            return bool(test())
        except (TypeError, ValueError):
            return False

    if name != "water" and drain_eq == 1:
        return "drainage equation 1 (drain_eq) reads it"
    if holds(lambda: view.physics.code("evapmethod", 2) == RUTTER_EVAPORATION):
        return "the Rutter evaporation scheme (evapmethod 1) reads it"
    if name == "bldgs" and holds(
        lambda: (
            view.physics.is_spartacus_enabled
            and storage_method(view.physics.raw) == EHC_STORAGE_HEAT_METHOD
        )
    ):
        return "the soil store of roofs and walls (EHC with SPARTACUS) reads it"
    return None


def _when_capacity(view) -> bool:
    return _when_surface(view) or (
        view.physics.code("evapmethod", 2) == RUTTER_EVAPORATION
    )


def _capacity_parts(site, view):
    """Hold the capacity back only while no value given already asks for it."""
    for surface in LAND_COVER_SURFACES:
        props = surface_properties(site, surface) or {}
        equation = drain_equation(props.get("storage_drain_params"))
        drain = f"land_cover.{surface}.storage_drain_params"
        needs = property_paths(f"land_cover.{surface}.sfr", f"{drain}.store_max")
        if capacity_reader(view, surface, equation and equation.value) is None:
            needs += ("model.physics.evapmethod",)
            if surface != "water":
                needs += property_paths(f"{drain}.drain_eq")
            if surface == "bldgs":
                needs += field_paths("model.physics.{net_radiation,storage_heat}")
        yield surface, needs


@RulesRegistry.add_rule(
    "storage_capacity_present",
    title="Water storage capacity",
    category="LAND_COVER",
    blocking_class="invariant",
    fix="none",
    reads=(
        *field_paths(
            "sites.*.{name,gridiv}",
            "model.physics.{evapmethod,net_radiation,storage_heat}",
        ),
        *property_paths(
            "land_cover.<surface>.sfr",
            "land_cover.<surface>.storage_drain_params.{drain_eq,store_max}",
        ),
    ),
    judges_alone=property_paths("land_cover.<surface>.storage_drain_params.store_cap"),
    waits_for=per_site(_capacity_parts),
    when=_when_capacity,
    when_description=(
        "A surface other than water has an area (sfr > 0), or evapmethod is 1."
    ),
    level="run_ready",
    codes=_CODES,
)
def validate_storage_capacity_present(context) -> list[ValidationResult]:
    """Require the water storage capacity of a surface where the run reads it.

    ``store_cap`` is read with drainage equation 1 (``drain_eq: 1``, not of
    water), for buildings when EHC runs with SPARTACUS, and of every surface
    with an area under the Rutter evaporation scheme. Without it the model takes
    ``store_max``, so one of the two must be given. Otherwise neither is
    needed. A file without them can be loaded, but not run.
    """
    view = context.view
    results = []
    for site in view.sites:
        for name, surface, _ in _present_surfaces(context, site, LAND_COVER_SURFACES):
            params = _section(surface, "storage_drain_params")
            states = _states(params or {}, ("store_cap", "store_max"))
            if params is None or len(states) < 2 or not _judged(context, states):
                continue
            # Left out of a block that has other values, the equation is 0. With a
            # null equation or no block at all, drainage_blocks_present or
            # drainage_coefficients reports the block.
            equation = drain_equation(params)
            if name != "water" and (equation is None or equation.state == "null"):
                continue
            reader = capacity_reader(view, name, equation and equation.value)
            if reader is not None:
                results.append(
                    _finding(
                        site,
                        f"land_cover.{name}.storage_drain_params.store_cap",
                        reader,
                        "Supply store_cap, or store_max for the model to take instead",
                    )
                )
    return results


def _co2_fields(method: int | None) -> dict[str, tuple[str, str]]:
    """Return the CO2 block's fields that emissions *method* reads, as a table."""
    if not is_anthropogenic_emissions_active(method):
        return {}
    co2 = method is None or method >= CO2_ANTHROPOGENIC_MIN_METHOD
    detailed = method is None or method % 10 in QF_STATISTICAL_HEAT_DIGITS
    names = (
        *HEAT_METABOLISM_SCALARS,
        *((CO2_VEHICLE_ENERGY_SCALAR,) if co2 or detailed else ()),
        *((CO2_TRAFFIC_TYPE_SCALAR,) if detailed else ()),
        *(CO2_ONLY_SCALARS if co2 else ()),
    )
    reader = _reader("emissions method", method)
    fields = {name: (reader, f"Supply a finite value for {name}") for name in names}
    if (
        method is not None
        and method // 10 in CO2_POINT_SOURCE_METHOD_FAMILIES
        and method % 10 in CO2_POINT_SOURCE_METHOD_DIGITS
    ):
        fields |= {
            name: (reader, fix) for name, (_, fix) in CO2_POINT_SOURCE_REQUIRED.items()
        }
    return fields


@RulesRegistry.add_rule(
    "co2_parameters_present",
    title="Metabolism, vehicle and CO2 values",
    category="EMISSIONS",
    blocking_class="invariant",
    fix="none",
    reads=field_paths("sites.*.{name,gridiv}", "model.physics.emissions"),
    judges_alone=property_paths(
        "anthropogenic_emissions.co2.{emission_co2_metabolism_max,"
        "emission_co2_metabolism_min,emission_co2_point_source,"
        "emission_factor_co2_fuel,emission_factor_energy_vehicle,"
        "emission_heat_metabolism_max,emission_heat_metabolism_min,"
        "fraction_fossil_fuel_heating,fraction_fossil_fuel_non_heating,"
        "type_traffic_rate}",
    ),
    # Names what a null block lacks and skips a block of a wrong type, so only
    # what decides whether a value is read holds it back.
    waits_for=("model.physics.emissions",),
    switch_paths=("model.physics.emissions",),
    when=lambda view: is_anthropogenic_emissions_active(
        resolve_emissions_code(view.physics.raw)
    ),
    when_description="Anthropogenic emissions are active.",
    level="run_ready",
    codes=_CODES,
)
def validate_co2_parameters_present(context) -> list[ValidationResult]:
    """Require the heat and CO2 parameters that the emissions option reads.

    Every active option reads the two bounds of metabolic heat. The detailed
    options also read the vehicle energy factor and the basis of the traffic
    rate. The options that model CO2 read the fuel and vehicle factors, the
    fossil fuel fractions and the bounds of metabolic CO2, and those among them
    that model the biogenic flux also the CO2 point source. None has a default.
    A file that leaves them out can be loaded, but not run, except that the
    point source must be given on loading too.
    """
    fields = _co2_fields(resolve_emissions_code(context.view.physics.raw))
    results = []
    for site in context.view.sites:
        emissions = _section(site.properties, "anthropogenic_emissions")
        co2 = None if emissions is None else _section(emissions, "co2")
        if co2 is None:
            continue
        results.extend(
            _finding(site, f"anthropogenic_emissions.co2.{name}", *fields[name])
            for name in _missing(context, co2, fields)
        )
    return results
