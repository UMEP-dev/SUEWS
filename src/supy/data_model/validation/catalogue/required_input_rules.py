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
from ...core.physics_written import model_physics_setting
from ...core.type import resolve_emissions_code
from ..core.yaml_helpers import read_section
from ..read_conditions import absent_field_code
from ..required_fields import (
    ALBEDO_REQUIRED,
    ANTHROPOGENIC_DAY_PROFILES,
    ANTHROPOGENIC_HEAT_REQUIRED,
    ANTHROPOGENIC_TRAFFIC_REQUIRED,
    BUILDING_REQUIRED,
    BUILDING_REQUIRED_PROVIDED_FAI,
    CO2_ONLY_SCALARS,
    CO2_POINT_SOURCE_REQUIRED,
    CO2_TRAFFIC_TYPE_SCALAR,
    CO2_VEHICLE_ENERGY_SCALAR,
    CONDUCTANCE_REQUIRED,
    DAY_VALUES,
    DECIDUOUS_REQUIRED,
    DECIDUOUS_REQUIRED_PROVIDED_FAI,
    EMISSIVITY_REQUIRED,
    EVERGREEN_REQUIRED,
    EVERGREEN_REQUIRED_PROVIDED_FAI,
    FACET_RADIATION_REQUIRED,
    FRACTION_REQUIRED,
    HEAT_METABOLISM_SCALARS,
    LAI_CALCULATED_ONLY_REQUIRED,
    LAI_REQUIRED,
    LAND_COVER_SURFACES,
    LAYER_REQUIRED,
    NON_WATER_SURFACES,
    OHM_COEF_SEASONS,
    OHM_COEF_TERMS,
    SOIL_REQUIRED,
    SPARTACUS_VEGETATION_REQUIRED,
    VEGETATION_REQUIRED,
    WATER_REQUIRED,
)
from ..rules.typed_view import (
    classify_entry,
    model_mapping,
    storage_method,
    surface_fraction,
)
from .field_paths import field_paths, property_paths
from .land_cover_rules import drain_equation
from .rules_core import RulesRegistry, ValidationResult
from .waiting import what_decides

#: What the model asks these rules about: missing inputs of present surfaces,
#: of the storage heat scheme, of the emissions scheme and of SPARTACUS.
REQUIRED_INPUT_RULES = (
    "surface_inputs_present",
    "conductance_parameters_present",
    "biogenic_co2_inputs_present",
    "ohm_coefficients_present",
    "storage_capacity_present",
    "anthropogenic_heat_inputs_present",
    "co2_parameters_present",
    "layer_inputs_present",
)

_ABSENT = object()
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


def _needed(
    context, site, path: str, table: Mapping[str, Any], *, apart_from=()
) -> dict[str, Any]:
    """Return the rows of *table* whose field below *path* the run needs."""
    return {
        field: row
        for field, row in table.items()
        if context.needs(
            f"sites[{site.index}].properties.{path}.{field}", apart_from=apart_from
        )
    }


def _missing(context, block: Mapping[str, Any], fields: Iterable[str]) -> list[str]:
    """Return the *fields* of *block* that are missing."""
    return _judged(context, _states(block, fields))


def _section(parent: Mapping[str, Any], name: str) -> Mapping[str, Any] | None:
    """Return a block, empty where it is left out or null, None where malformed."""
    section = read_section(parent, name)
    return None if section.state == "malformed" else section.mapping or {}


def _finding(
    site, path: str, when: str | None, fix: str, *, fields=(), what="a number"
) -> ValidationResult:
    """Report the value at *path*, needed *when* so, or in every run if None.

    It is *what*, or for a block its *fields*.
    """
    needs = f"needs numbers for {', '.join(fields)}" if fields else f"needs {what}"
    condition = "in every run" if when is None else f"when {when}"
    return ValidationResult(
        status="ERROR",
        category=(
            "EMISSIONS"
            if path.startswith("anthropogenic_emissions")
            else "CONDUCTANCE"
            if path.startswith("conductance")
            else "PHYSICS"
            if path.startswith(("vertical_layers", "spartacus"))
            else "LAND_COVER"
        ),
        parameter=path,
        path=f"sites[{site.index}].properties.{path}",
        site_index=site.index,
        site_gridid=site.model_gridiv,
        message=f"sites[{site.index}] ({site.model_name}): {path} {needs} {condition}",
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


#: The fields directly under a surface that have no default.
_SURFACE_TABLES = {
    name: {**FRACTION_REQUIRED, **EMISSIVITY_REQUIRED, **own}
    for name, own in {
        "paved": ALBEDO_REQUIRED | SOIL_REQUIRED,
        "bldgs": ALBEDO_REQUIRED
        | BUILDING_REQUIRED
        | BUILDING_REQUIRED_PROVIDED_FAI
        | SOIL_REQUIRED,
        "evetr": VEGETATION_REQUIRED
        | EVERGREEN_REQUIRED
        | EVERGREEN_REQUIRED_PROVIDED_FAI
        | SOIL_REQUIRED,
        "dectr": VEGETATION_REQUIRED
        | DECIDUOUS_REQUIRED
        | DECIDUOUS_REQUIRED_PROVIDED_FAI
        | SOIL_REQUIRED,
        "grass": VEGETATION_REQUIRED | SOIL_REQUIRED,
        "bsoil": ALBEDO_REQUIRED | SOIL_REQUIRED,
        "water": ALBEDO_REQUIRED | WATER_REQUIRED,
    }.items()
}
_LAI_TABLE = LAI_REQUIRED | LAI_CALCULATED_ONLY_REQUIRED
_SURFACE_INPUTS = property_paths(
    "land_cover.<surface>.{emis,sfr}",
    "land_cover.{paved,bldgs,bsoil,water}.alb",
    "land_cover.water.state_limit",
    "land_cover.<land>.{saturated_hydraulic_conductivity,soil_depth,"
    "soil_store_capacity}",
    "land_cover.bldgs.{bldgh,faibldg}",
    "land_cover.dectr.{capacity_max_deciduous,capacity_min_deciduous,"
    "fai_deciduous_tree,height_deciduous_tree,porosity_max_deciduous,"
    "porosity_min_deciduous}",
    "land_cover.evetr.{fai_evergreen_tree,height_evergreen_tree}",
    "land_cover.<vegetated>.{alb_max,alb_min,lai,max_conductance}",
    "land_cover.<vegetated>.lai.{base_temperature,base_temperature_senescence,"
    "gdd_base,lai_max,lai_min,sdd_base}",
)
#: ``rsl_building_frontal_area`` reports what this option needs.
_ROUGHNESS_SUBLAYER = ("model.physics.roughness_sublayer",)


def _when_needed(site, name: str, field: str, fraction: float) -> str | None:
    """Say when the run needs *field* of the surface *name*, None for always."""
    if field in FRACTION_REQUIRED:
        return None
    if name == "paved" and not fraction:
        built = site.surface_sfr("bldgs") or 0
        return f"bldgs.sfr is {built:g}: the ground between buildings counts as paved"
    return f"{name}.sfr is {fraction:g}"


@RulesRegistry.add_rule(
    "surface_inputs_present",
    title="Area, radiation, soil, height and leaf area inputs",
    category="LAND_COVER",
    blocking_class="invariant",
    reads=(
        *field_paths(
            "sites.*.{name,gridiv}",
            "model.physics.{frontal_area_index,laimethod,net_radiation,"
            "snow_use,soil_moisture,storage_heat}",
        ),
        *property_paths("land_cover.<surface>.sfr"),
    ),
    needs=_SURFACE_INPUTS,
    waits_for=what_decides(_SURFACE_INPUTS, apart_from=_ROUGHNESS_SUBLAYER),
    codes=_CODES,
)
def validate_surface_inputs_present(context) -> list[ValidationResult]:
    """Require the area of each surface and the values that a present one reads.

    Each of the seven surfaces needs its fraction ``sfr``; one that the site does
    not have is given 0. A surface with a fraction above zero needs its
    emissivity, unless net radiation is observed and snow is off, and, where it
    has no vegetation, its albedo. At a site with buildings the ground between
    them counts as paved, so there ``paved`` needs both also with a fraction of
    zero. Open water needs its ``state_limit``.

    A surface other than water with a fraction above zero needs its soil store
    capacity and, for the exchange of water between soils, its soil depth and
    saturated hydraulic conductivity. That exchange does not run with snow on,
    and buildings need none of the three where their roof and wall layers carry
    the water. Observed soil moisture needs the depth and the capacity of each.
    Buildings and trees also need their height, and their frontal area index where
    ``frontal_area_index`` takes it from the file.

    Vegetation needs the limits of its albedo (``alb_min``, ``alb_max``) and leaf
    area (``lai.lai_min``, ``lai.lai_max``), its ``max_conductance`` and, unless
    leaf area is observed, the base temperatures and degree days that start its
    growing season and its leaf fall. Deciduous trees also need the limits of
    their porosity and storage capacity. These have no default: left out or null, there is
    nothing to run with. If a surface has none of its ``lai`` values, the block
    is reported once.
    """
    results = []
    for site in context.view.sites:
        for name in LAND_COVER_SURFACES:
            path, surface = f"land_cover.{name}", site.model_surface(name)
            if surface is None:
                continue
            fraction = surface_fraction(surface) or 0
            table = _needed(
                context,
                site,
                path,
                _SURFACE_TABLES[name],
                apart_from=_ROUGHNESS_SUBLAYER,
            )
            results.extend(
                _finding(
                    site,
                    f"{path}.{f}",
                    _when_needed(site, name, f, fraction),
                    table[f][1],
                )
                for f in _missing(context, surface, table)
            )
            if name in _VEGETATED:
                lai = _needed(context, site, f"{path}.lai", _LAI_TABLE)
                results.extend(
                    _block_findings(
                        context,
                        site,
                        surface,
                        f"{path}.lai",
                        lai,
                        f"{name}.sfr is {fraction:g}",
                    )
                )
    return results


@RulesRegistry.add_rule(
    "conductance_parameters_present",
    title="Surface conductance parameters",
    category="CONDUCTANCE",
    blocking_class="invariant",
    reads=(
        *field_paths("sites.*.{name,gridiv}"),
        *property_paths("land_cover.<vegetated>.sfr"),
    ),
    needs=property_paths(
        "conductance.{g_k,g_max,g_q_base,g_q_shape,g_sm,g_t,kmax,s1,s2,th,tl}",
    ),
    judges_alone=property_paths("conductance"),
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
        table = _needed(context, site, "conductance", CONDUCTANCE_REQUIRED)
        # site_required_scheme_fields reports a block that is set to null.
        if table and read_section(site.properties, "conductance").state != "null":
            results.extend(
                _block_findings(
                    context,
                    site,
                    site.properties,
                    "conductance",
                    table,
                    "the surface conductance scheme reads it",
                )
            )
    return results


@RulesRegistry.add_rule(
    "ohm_coefficients_present",
    title="OHM coefficients",
    category="LAND_COVER",
    blocking_class="invariant",
    reads=(
        *field_paths("sites.*.{name,gridiv}", "model.physics.storage_heat"),
        *property_paths("land_cover.<surface>.sfr"),
    ),
    needs=property_paths(
        "land_cover.<surface>.ohm_coef",
        "land_cover.<surface>.ohm_coef.{summer_dry,summer_wet,winter_dry,winter_wet}",
        "land_cover.<surface>.ohm_coef.{summer_dry,summer_wet,winter_dry,winter_wet}"
        ".{a1,a2,a3}",
    ),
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
    user = f"{model_physics_setting('storage_heat', method)} reads it"
    results = []
    for site in context.view.sites:
        for name in LAND_COVER_SURFACES:
            path, surface = f"land_cover.{name}.ohm_coef", site.model_surface(name)
            if surface is None or not context.needs(
                f"sites[{site.index}].properties.{path}"
            ):
                continue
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


#: What can ask for the storage capacity of a surface: the value that decides,
#: and what to say. The first that does so is named.
_CAPACITY_READERS = {
    "sites.*.properties.land_cover.{surface}.storage_drain_params.drain_eq": (
        "drainage equation 1 (drain_eq) reads it"
    ),
    "model.physics.evapmethod": (
        "the Rutter evaporation scheme (evapmethod 1) reads it"
    ),
}


def _capacity_reader(context, site, surface: str) -> str | None:
    """Return why the run needs ``store_cap`` of *surface*, None if it does not."""
    path = (
        f"sites[{site.index}].properties.land_cover.{surface}"
        ".storage_drain_params.store_cap"
    )
    readers = {
        source.format(surface=surface): why for source, why in _CAPACITY_READERS.items()
    }
    for source, why in readers.items():
        if context.needs(path, apart_from=readers.keys() - {source}):
            return why
    return None


_CAPACITY = property_paths("land_cover.<surface>.storage_drain_params.store_cap")


def _stand_in(site, path: str) -> tuple[str, ...]:
    """Give the ``store_max`` that stands in where ``store_cap`` is left out."""
    surface = path.split(".")[-3]
    block = _section(site.model_surface(surface) or {}, "storage_drain_params")
    if block and "store_cap" not in _states(block, ("store_cap",)):
        return ()
    return (path.replace("store_cap", "store_max"),)


@RulesRegistry.add_rule(
    "storage_capacity_present",
    title="Water storage capacity",
    category="LAND_COVER",
    blocking_class="invariant",
    reads=(
        *field_paths(
            "sites.*.{name,gridiv}",
            "model.physics.evapmethod",
        ),
        *property_paths(
            "land_cover.<surface>.sfr",
            "land_cover.<land>.storage_drain_params.drain_eq",
            "land_cover.<surface>.storage_drain_params.store_max",
        ),
    ),
    needs=_CAPACITY,
    waits_for=what_decides(_CAPACITY, looks_at=_stand_in),
    when_description=(
        "A surface has an area (sfr > 0), and its drain_eq is 1 (not water) or "
        "evapmethod is 1."
    ),
    level="run_ready",
    codes=_CODES,
)
def validate_storage_capacity_present(context) -> list[ValidationResult]:
    """Require the water storage capacity of a surface where the run needs it.

    ``store_cap`` is needed with drainage equation 1 (``drain_eq: 1``, not of
    water), and of every surface with an area under the Rutter evaporation
    scheme. Without it the model takes ``store_max``, so one of the two must be
    given. Otherwise neither is needed. A file without them can be loaded, but
    not run.
    """
    results = []
    for site in context.view.sites:
        for name in LAND_COVER_SURFACES:
            surface = site.model_surface(name)
            reader = surface and _capacity_reader(context, site, name)
            if not reader:
                continue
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
            results.append(
                _finding(
                    site,
                    f"land_cover.{name}.storage_drain_params.store_cap",
                    reader,
                    "Supply store_cap, or store_max for the model to take instead",
                )
            )
    return results


def _state(block: Mapping[str, Any], field: str) -> str | None:
    """Return how *field* is written in *block* if it holds nothing, else None.

    An empty block holds nothing either, and counts as left out.
    """
    if isinstance(block.get(field), Mapping) and not block[field]:
        return "missing"
    return _states(block, (field,)).get(field)


def _day_states(block: Mapping[str, Any], field: str) -> dict[str, str]:
    """Return how the day values of *field* that are missing are written."""
    if _state(block, field) == "null":
        return dict.fromkeys(DAY_VALUES, "null")
    return _block_states(block, field, DAY_VALUES)


def _emissions_gaps(context, site, path: str, block, table) -> dict[str, list[str]]:
    """Return the fields of *table* that the run needs and does not have.

    With each go its missing day values, none for a single number.
    """
    place = f"sites[{site.index}].properties.{path}"
    gaps = {}
    for field in table:
        if field in ANTHROPOGENIC_DAY_PROFILES:
            days = _judged(context, _day_states(block, field))
            days = [d for d in days if context.needs(f"{place}.{field}.{d}")]
            if days:
                gaps[field] = days
            continue
        state = _state(block, field)
        if (
            state is not None
            and _judged(context, {field: state})
            and context.needs(f"{place}.{field}")
        ):
            gaps[field] = [] if field == "popdensnighttime" else [*DAY_VALUES]
    return gaps


def _reader_of_emissions(context, fields) -> str:
    """Say which option reads *fields* of the anthropogenic emissions."""
    physics = context.view.physics.raw
    method = resolve_emissions_code(physics)
    storage = storage_method(physics)
    storage_option = model_physics_setting("storage_heat", storage)
    # Observed heat reads one value, the share of buildings, for this scheme.
    if method == 0:
        return f"{storage_option} reads it"
    emissions_option = model_physics_setting("emissions", method)
    # EHC adds the heat of people and the split to the methods of heat alone. Of
    # these only J11 (2) reads the population by itself.
    added = {"qf0_beu", "popprof_24hr", "profile_human_activity_24hr"}
    if method != 2:
        added |= {"popdensdaytime", "popdensnighttime"}
    if method in {1, 2, 3} and storage == 5 and added & set(fields):
        return f"{emissions_option} with {storage_option} reads it"
    return f"{emissions_option} reads it"


_HEAT_INPUTS = property_paths(
    "anthropogenic_emissions.heat.{ah_min,ah_slope_cooling,ah_slope_heating,"
    "baset_cooling,baset_heating,popdensdaytime,qf0_beu,qf_a,qf_b,qf_c}.<day>",
    "anthropogenic_emissions.heat.{ahprof_24hr,popdensnighttime,popprof_24hr}",
    "anthropogenic_emissions.co2.{emission_factor_co2_vehicle,traffic_rate}.<day>",
    "anthropogenic_emissions.co2.{profile_human_activity_24hr,profile_traffic_24hr}",
)


@RulesRegistry.add_rule(
    "anthropogenic_heat_inputs_present",
    title="Heat, population and traffic inputs",
    category="EMISSIONS",
    blocking_class="invariant",
    reads=field_paths(
        "sites.*.{name,gridiv}", "model.physics.{emissions,storage_heat}"
    ),
    needs=_HEAT_INPUTS,
    judges_alone=property_paths(
        "anthropogenic_emissions.heat",
        "anthropogenic_emissions.heat.{ah_min,ah_slope_cooling,ah_slope_heating,"
        "baset_cooling,baset_heating,popdensdaytime,qf0_beu,qf_a,qf_b,qf_c}",
        "anthropogenic_emissions.co2.{emission_factor_co2_vehicle,traffic_rate}",
    ),
    when_description=(
        "emissions models heat, or is observed with storage_heat ehc."
    ),
    codes=_CODES,
)
def validate_anthropogenic_heat_inputs_present(context) -> list[ValidationResult]:
    """Require the heat, population and traffic values that the emissions option reads.

    None has a default: two sites with the same options differ in them. Those
    given by day need both ``working_day`` and ``holiday``, and those given by
    the hour need their profile.

    Every option that models heat needs ``baset_heating``. ``heat: J11`` also
    needs ``qf_a``, ``qf_b``, ``qf_c``, ``baset_cooling`` and the population
    densities; ``heat: L11`` needs ``ah_min`` and ``ah_slope_heating``; and
    ``heat: L11_UPDATED`` needs these two, ``ah_slope_cooling`` and
    ``baset_cooling``. ``ahprof_24hr`` is needed unless traffic and buildings are
    modelled in detail without CO2.

    The options that model CO2 or work in detail, and storage heat ``ehc``, use
    the heat of people and split the heat. They need the population densities,
    ``popprof_24hr``, ``profile_human_activity_24hr`` and ``qf0_beu``, of which
    ``ehc`` needs ``qf0_beu`` with observed heat too. ``traffic_rate`` and
    ``profile_traffic_24hr`` are needed in detail, and
    ``emission_factor_co2_vehicle`` with CO2. If a site gives no value
    of ``heat`` at all, the block is reported once.
    """
    results = []
    for site in context.view.sites:
        emissions = _section(site.properties, "anthropogenic_emissions")
        for name, table in (
            ("heat", ANTHROPOGENIC_HEAT_REQUIRED),
            ("co2", ANTHROPOGENIC_TRAFFIC_REQUIRED),
        ):
            section = read_section(emissions or {}, name)
            # anthropogenic_emission_inputs_present refuses a null block of CO2.
            if (
                emissions is None
                or section.state == "malformed"
                or (section.state == "null" and name == "co2")
            ):
                continue
            path = f"anthropogenic_emissions.{name}"
            block = section.mapping or {}
            if section.state == "null":
                block = dict.fromkeys(table)
            gaps = _emissions_gaps(context, site, path, block, table)
            if not gaps:
                continue
            if name == "heat" and len(gaps) > 1 and _gives_none(block, table):
                user = _reader_of_emissions(context, gaps)
                fix = f"Add these fields to {path}"
                results.append(_finding(site, path, user, fix, fields=gaps))
                continue
            for field, days in gaps.items():
                one = f".{days[0]}" if len(days) == 1 else ""
                results.append(
                    _finding(
                        site,
                        f"{path}.{field}{one}",
                        _reader_of_emissions(context, (field,)),
                        table[field][1],
                        fields=() if one else days,
                    )
                )
    return results


def _gives_none(block: Mapping[str, Any], table) -> bool:
    """Return whether *block* holds a value for none of the fields of *table*."""
    return all(
        len(_day_states(block, field)) == len(DAY_VALUES)
        if field in ANTHROPOGENIC_DAY_PROFILES
        else _state(block, field) is not None
        for field in table
    )


#: The parameters of the emissions without a default, in the order they are
#: reported, and what to do about each.
_CO2_TABLE = {
    **{
        name: f"Supply a finite value for {name}"
        for name in (
            *HEAT_METABOLISM_SCALARS,
            CO2_VEHICLE_ENERGY_SCALAR,
            CO2_TRAFFIC_TYPE_SCALAR,
            *CO2_ONLY_SCALARS,
        )
    },
    **{name: fix for name, (_, fix) in CO2_POINT_SOURCE_REQUIRED.items()},
}


@RulesRegistry.add_rule(
    "co2_parameters_present",
    title="Metabolism, vehicle and CO2 values",
    category="EMISSIONS",
    blocking_class="invariant",
    reads=field_paths(
        "sites.*.{name,gridiv}", "model.physics.{emissions,storage_heat}"
    ),
    needs=property_paths(
        "anthropogenic_emissions.co2.{emission_co2_metabolism_max,"
        "emission_co2_metabolism_min,emission_co2_point_source,"
        "emission_factor_co2_fuel,emission_factor_energy_vehicle,"
        "emission_heat_metabolism_max,emission_heat_metabolism_min,"
        "fraction_fossil_fuel_heating,fraction_fossil_fuel_non_heating,"
        "type_traffic_rate}",
    ),
    when_description="Anthropogenic emissions are active.",
    level="run_ready",
    codes=_CODES,
)
def validate_co2_parameters_present(context) -> list[ValidationResult]:
    """Require the heat and CO2 parameters that the emissions option reads.

    The two bounds of metabolic heat are needed with the detailed options, with
    the options that model CO2, and with storage heat ``ehc``, whose output
    shows the heat of buildings. The detailed options also read the vehicle
    energy factor and the basis of the traffic rate. The options that model CO2
    read the fuel and vehicle factors, the fossil fuel fractions and the bounds
    of metabolic CO2, and those among them that model the biogenic flux also the
    CO2 point source. None has a default.
    A file that leaves them out can be loaded, but not run, except that the
    point source must be given on loading too.
    """
    method = resolve_emissions_code(context.view.physics.raw)
    results = []
    for site in context.view.sites:
        emissions = _section(site.properties, "anthropogenic_emissions")
        co2 = None if emissions is None else _section(emissions, "co2")
        if co2 is None:
            continue
        path = "anthropogenic_emissions.co2"
        fields = _needed(context, site, path, _CO2_TABLE)
        results.extend(
            _finding(
                site,
                f"{path}.{name}",
                f"emissions method {method} reads it",
                fields[name],
            )
            for name in _missing(context, co2, fields)
        )
    return results


_FACETS = ("roofs", "walls")
_LAYER_INPUTS = property_paths(
    "spartacus.{veg_contact_fraction_const,veg_fsd_const}",
    "vertical_layers.{building_frac,building_scale,height,roofs,veg_frac,"
    "veg_scale,walls}",
    "vertical_layers.{roofs,walls}.*.{alb,emis}",
)


def _layer_reader(site, field: str) -> str:
    """Say why the run needs *field* of the vertical layers or of SPARTACUS."""
    built = site.surface_sfr("bldgs") or 0
    trees = (site.surface_sfr("evetr") or 0) + (site.surface_sfr("dectr") or 0)
    buildings, vegetation = f"bldgs.sfr is {built:g}", f"trees cover {trees:g}"
    if field in {"height", "building_frac"}:
        return "SPARTACUS runs"
    if field in {"veg_frac", "veg_scale"}:
        return f"SPARTACUS runs and {vegetation}"
    if field == "veg_contact_fraction_const":
        return f"SPARTACUS runs, {vegetation} and {buildings}"
    if field == "veg_fsd_const":
        return f"SPARTACUS runs, {vegetation} and their vegetation has two regions"
    if field in _FACETS and not built:
        return "SPARTACUS runs and EHC resolves the roofs and walls"
    return f"SPARTACUS runs and {buildings}"


@RulesRegistry.add_rule(
    "layer_inputs_present",
    title="Inputs of roofs, walls and vertical layers",
    category="PHYSICS",
    blocking_class="invariant",
    reads=(
        *field_paths(
            "sites.*.{name,gridiv}", "model.physics.{net_radiation,storage_heat}"
        ),
        *property_paths(
            "land_cover.{bldgs,dectr,evetr}.sfr",
            "spartacus.{n_vegetation_region_forest,n_vegetation_region_urban}",
        ),
    ),
    needs=_LAYER_INPUTS,
    judges_alone=property_paths("spartacus", "vertical_layers"),
    when_description="net_radiation selects SPARTACUS.",
    codes=_CODES,
)
def validate_layer_inputs_present(context) -> list[ValidationResult]:
    """Require what SPARTACUS reads of the roofs, walls and vertical layers.

    With SPARTACUS radiation a run needs the layer boundaries ``height`` and the
    ``building_frac`` of each layer. A site with buildings also needs
    ``building_scale``, and the albedo and emissivity of each roof and wall. A
    site with evergreen or deciduous trees needs ``veg_frac`` and ``veg_scale``;
    with buildings too, it needs ``spartacus.veg_contact_fraction_const``.
    ``spartacus.veg_fsd_const`` is needed where the vegetation of a layer has two
    regions (``n_vegetation_region_urban`` at a site with buildings,
    ``n_vegetation_region_forest`` elsewhere). With EHC storage heat the lists
    ``roofs`` and ``walls`` are needed at a site without buildings too. None of
    these has a default. If the site has none of the values that it needs in
    ``vertical_layers``, the block is reported once.

    Notes
    -----
    - EHC storage heat without SPARTACUS needs none of them: no result depends on
      the layers there.
    - A list of the wrong length and a null inside a list are left to
      ``vertical_layer_dimensions``, the thermal layers and the soil store of a
      roof or wall to ``ehc_facet_inputs_present``.
    """
    results = []
    for site in context.view.sites:
        for name, table in (
            ("vertical_layers", LAYER_REQUIRED),
            ("spartacus", SPARTACUS_VEGETATION_REQUIRED),
        ):
            section = read_section(site.properties, name)
            # The checks of the block itself report one that is null or no block.
            if section.state in {"null", "malformed"}:
                continue
            block = section.mapping or {}
            needed = _needed(context, site, name, table)
            missing = _missing(context, block, needed)
            if name == "vertical_layers" and 1 < len(missing) == len(needed):
                results.append(
                    _finding(
                        site,
                        name,
                        "SPARTACUS runs",
                        f"Add these fields to {name}",
                        fields=missing,
                    )
                )
                continue
            results.extend(
                _finding(
                    site,
                    f"{name}.{field}",
                    _layer_reader(site, field),
                    needed[field][1],
                    what=(
                        "a number"
                        if name == "spartacus"
                        else "one entry per layer"
                        if field in _FACETS
                        else "a list of numbers"
                    ),
                )
                for field in missing
            )
        results.extend(_facet_findings(context, site))
    return results


def _facet_findings(context, site) -> list[ValidationResult]:
    """Report the albedo and the emissivity that a roof or wall lacks."""
    layers = _section(site.properties, "vertical_layers") or {}
    results = []
    for kind in _FACETS:
        facets = layers.get(kind)
        if not isinstance(facets, (list, tuple)):
            continue
        needed = _needed(
            context, site, f"vertical_layers.{kind}.*", FACET_RADIATION_REQUIRED
        )
        for index, facet in enumerate(facets):
            block = model_mapping(facet)
            if block is None:
                continue
            path = f"vertical_layers.{kind}[{index}]"
            results.extend(
                _finding(
                    site, f"{path}.{field}", _layer_reader(site, field), needed[field][1]
                )
                for field in _missing(context, block, needed)
            )
    return results
