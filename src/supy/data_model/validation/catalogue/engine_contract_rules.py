"""Engine-contract checks run beside other model errors (gh#2670).

``SUEWSConfig.validate_for_engine()`` refuses some inputs only at the engine
handoff: a missing drainage block on an active non-water surface, and an
explicit null on a defaulted parameter or profile day that an active scheme
reads. When any other model error stopped the configuration from being
built, or stopped ``validate_for_engine()`` at its first failure, those
findings were lost. The rules here read the document directly, so collect-all
validation reports them beside the other errors.

They are ``run_ready`` rules: the main validation pass does not run them (a
configuration with only these findings still loads, and the engine handoff
reports them); the engine-contract stage runs them when other errors are
present, holding a rule back with a skip notice when a field it reads is
itself invalid.
"""

from __future__ import annotations

from collections.abc import Iterable, Mapping
from typing import Any

from ...core.field_names import spellings_of
from ...core.type import resolve_emissions_code
from ..core.yaml_helpers import get_ref_or_bare
from ..pipeline.document import unwrap_entry
from ..required_fields import (
    BIOGENIC_CO2_ENH_FIELDS,
    BIOGENIC_CO2_ENH_SURFACE,
    BIOGENIC_CO2_NON_NULL_FAMILIES,
    BIOGENIC_CO2_SURFACES,
    DAY_PROFILE_DAYS,
    DAY_PROFILE_HEAT_ALWAYS,
    LAND_COVER_SURFACES,
    WATER_USE_MODELLED,
)
from ..rules.engine_contract_kernels import (
    DAY_PROFILE_FIELDS,
    SiteDayProfileNulls,
    SiteDefaultedNulls,
    SurfaceNulls,
    active_fraction,
    day_profile_null_issues,
    defaulted_null_issues,
    is_valid_bioco2_number,
    storage_fields,
    storage_method,
)
from ..rules.hard_invariants import _IRRIGATION_WEEKDAYS, resolve_water_use_code
from ..rules.land_cover_kernels import (
    NON_WATER_SURFACE_NAMES,
    check_drainage_coefficients,
)
from ..rules.typed_view import (
    TypedConfigView,
    model_number,
    surface_fraction,
    surface_properties,
    weekday_number,
)
from .field_paths import field_paths, property_paths
from .land_cover_rules import drain_equation
from .rules_core import RulesRegistry, ValidationResult
from .waiting import per_site, per_surface, water_use_observed

_SWITCHES = (
    "model.physics.emissions",
    "model.physics.storage_heat",
    "model.physics.water_use",
)


def _view(context) -> TypedConfigView:
    return getattr(context, "view", None) or TypedConfigView.from_mapping(
        context.yaml_data
    )


def _mapping(value: Any) -> Mapping[str, Any] | None:
    value = unwrap_entry(value)
    return value if isinstance(value, Mapping) else None


_ABSENT = object()


def _is_null_entry(container: Mapping[str, Any], key: str) -> bool:
    """Return True when *key* is given as ``null`` or ``{value: null}``.

    An omitted key keeps its default and is not null.
    """
    if key not in container:
        return False
    # A ref-only mapping (no ``value``) reads as the sentinel, not as null.
    return get_ref_or_bare(container, key, _ABSENT) is None


def _result(
    site, *, parameter: str, path: str, message: str, fix: str, category: str, code: str
) -> ValidationResult:
    return ValidationResult(
        status="ERROR",
        category=category,
        parameter=parameter,
        path=path,
        site_index=site.index,
        site_gridid=site.model_gridiv,
        message=message,
        suggested_value=fix,
        code=code,
        verdict="needs_input",
    )


def _site_name(site) -> str:
    return site.model_name


# ---------------------------------------------------------------------------
# Drainage blocks
# ---------------------------------------------------------------------------


def _when_active_non_water(view):
    return any(
        (surface_fraction(props) or 0) > 0
        for site in view.sites
        for name in NON_WATER_SURFACE_NAMES
        if (props := surface_properties(site, name)) is not None
    )


@RulesRegistry.add_rule(
    "drainage_blocks_present",
    title="Drainage settings present",
    category="LAND_COVER",
    blocking_class="invariant",
    fix="none",
    reads=(
        *field_paths("sites.*.{name,gridiv}"),
        *property_paths(
            "land_cover.<land>.sfr",
            "land_cover.<land>.storage_drain_params.{drain_coef_1,drain_coef_2,"
            "drain_eq,store_cap,store_max,store_min}",
        ),
    ),
    judges_alone=property_paths("land_cover.<land>.storage_drain_params"),
    waits_for=per_surface("sfr", *spellings_of(None, "storage_drain_params")),
    when=_when_active_non_water,
    when_description="active non-water surfaces (sfr > 0)",
    level="run_ready",
    codes=(
        "field.missing",
        "field.needed_by_scheme",
    ),
)
def validate_drainage_blocks_present(context) -> list[ValidationResult]:
    """Check that each active non-water surface has a drainage block.

    The engine reads ``storage_drain_params`` on every active (``sfr > 0``)
    non-water surface and infers no default, so a missing or empty block is
    refused before a run. The values inside a supplied block are checked by
    ``drainage_coefficients``.

    Parameters
    ----------
    context : ValidationContext
        Immutable validation context.

    Returns
    -------
    list of ValidationResult
        One result per surface missing its block.
    """
    results: list[ValidationResult] = []
    for site in _view(context).sites:
        for surface in NON_WATER_SURFACE_NAMES:
            if (site.index, surface) in context.blocked_instances:
                continue
            props = surface_properties(site, surface)
            if props is None:
                continue
            # A block under its pre-rename key is still a block; migration
            # moves it (``yaml_upgrade``).
            raw_drain = next(
                (
                    props[key]
                    for key in spellings_of(None, "storage_drain_params")
                    if key in props
                ),
                None,
            )
            params = _mapping(raw_drain)
            if drain_equation(params) is not None:
                continue
            for issue in check_drainage_coefficients(
                site_index=site.index,
                surface=surface,
                sfr=surface_fraction(props),
                params_absent=True,
                drain_eq=None,
                drain_coef_1=None,
                drain_coef_2=None,
                for_execution=True,
            ):
                results.append(
                    _result(
                        site,
                        parameter=f"{surface}.storage_drain_params",
                        path=(
                            f"sites[{site.index}].properties.land_cover."
                            f"{surface}.storage_drain_params"
                        ),
                        message=issue["error_text"],
                        fix=issue["fix"],
                        category="LAND_COVER",
                        code=issue["code"],
                    )
                )
    return results


# ---------------------------------------------------------------------------
# Nulls on defaulted parameters and profile days an active scheme reads
# ---------------------------------------------------------------------------


def _bioco2_all_valid(props: Mapping[str, Any], surf_name: str) -> bool:
    if surf_name not in BIOGENIC_CO2_SURFACES:
        return True
    for key in ("alpha_bio_co2", "beta_bio_co2", "theta_bio_co2"):
        if key not in props or _is_null_entry(props, key):
            return False
        if not is_valid_bioco2_number(model_number(get_ref_or_bare(props, key))):
            return False
    if surf_name == BIOGENIC_CO2_ENH_SURFACE:
        for key in BIOGENIC_CO2_ENH_FIELDS:
            if key not in props:
                continue
            if _is_null_entry(props, key):
                return False
            if not is_valid_bioco2_number(model_number(get_ref_or_bare(props, key))):
                return False
    return True


def _defaulted_sites(
    view: TypedConfigView, blocked, storage_code
) -> Iterable[SiteDefaultedNulls]:
    for site in view.sites:
        surfaces: dict[str, SurfaceNulls] = {}
        for surf_name in LAND_COVER_SURFACES:
            bio_candidates = (
                (*BIOGENIC_CO2_NON_NULL_FAMILIES, *BIOGENIC_CO2_ENH_FIELDS)
                if surf_name in BIOGENIC_CO2_SURFACES
                else ()
            )
            bio = tuple(
                field
                for field in bio_candidates
                if (site.index, f"emissions.{surf_name}.{field}") not in blocked
            )
            storage = tuple(
                field
                for field in storage_fields(storage_code, surf_name)
                if (site.index, f"storage_heat.{surf_name}.{field}") not in blocked
            )
            props = surface_properties(site, surf_name)
            if props is None:
                continue
            # Keep vegetated surfaces in the map even if their own null fields are
            # blocked so ``veg_total`` and fallback checks remain accurate.
            if not bio and not storage and surf_name not in BIOGENIC_CO2_SURFACES:
                continue
            fields = bio + storage
            surfaces[surf_name] = SurfaceNulls(
                sfr=active_fraction(surface_fraction(props)),
                soil_store_capacity=model_number(
                    get_ref_or_bare(props, "soil_store_capacity")
                )
                if "ohm_threshold_wet_dry" in storage
                else None,
                null_fields=frozenset(
                    name for name in fields if _is_null_entry(props, name)
                ),
                bioco2_all_valid=_bioco2_all_valid(props, surf_name),
            )
        yield SiteDefaultedNulls(
            index=site.index,
            name=_site_name(site),
            surfaces=surfaces,
        )


def _weekly(irrigation, key, index, blocked) -> dict[str, Any] | None:
    if irrigation is None:
        return None
    profile = _mapping(irrigation.get(key))
    if profile is None:
        return None
    days = {}
    for day in _IRRIGATION_WEEKDAYS:
        if (index, f"{key}.{day}") in blocked or day not in profile:
            continue
        if _is_null_entry(profile, day):
            days[day] = None
        elif key == "daywat":
            number = weekday_number(profile[day])
            if number is not None:
                days[day] = number
        else:
            days[day] = get_ref_or_bare(profile, day, _ABSENT)
    return days


def _day_profile_sites(view: TypedConfigView, blocked) -> Iterable[SiteDayProfileNulls]:
    for site in view.sites:
        emissions = _mapping(site.properties.get("anthropogenic_emissions")) or {}
        profile_null_days: dict[tuple[str, str], tuple[str, ...]] = {}
        for section, name in DAY_PROFILE_FIELDS:
            block = _mapping(emissions.get(section)) or {}
            profile = _mapping(block.get(name))
            if profile is None:
                continue
            profile_null_days[section, name] = tuple(
                day
                for day in DAY_PROFILE_DAYS
                if (site.index, f"emissions.{section}.{name}.{day}") not in blocked
                and _is_null_entry(profile, day)
            )
        irrigation = _mapping(site.properties.get("irrigation"))
        yield SiteDayProfileNulls(
            index=site.index,
            name=_site_name(site),
            profile_null_days=profile_null_days,
            daywat=_weekly(irrigation, "daywat", site.index, blocked),
            daywatper=_weekly(irrigation, "daywatper", site.index, blocked),
        )


def _null_category(issue: Mapping[str, str]) -> str:
    path = issue["path"]
    if "/land_cover/" in path:
        return "LAND_COVER"
    if "/irrigation/" in path:
        return "IRRIGATION"
    return "EMISSIONS"


def _scheme_parts(site, view):
    """Separate profile switches from surface-specific null checks."""
    storage = storage_method(view.physics.raw)
    props = "sites.*.properties"
    for section, name in DAY_PROFILE_FIELDS:
        always = section == "heat" and name in DAY_PROFILE_HEAT_ALWAYS
        for day in DAY_PROFILE_DAYS:
            profile = f"{section}.{name}.{day}"
            path = f"{props}.anthropogenic_emissions.{profile}"
            yield (
                f"emissions.{profile}",
                (path,) if always else ("model.physics.emissions", path),
            )
    if not water_use_observed(view):
        for day in _IRRIGATION_WEEKDAYS:
            flag = f"{props}.irrigation.daywat.{day}"
            yield f"daywat.{day}", ("model.physics.water_use", flag)
            yield (
                f"daywatper.{day}",
                (
                    "model.physics.water_use",
                    flag,
                    f"{props}.irrigation.daywatper.{day}",
                ),
            )
    land = f"{props}.land_cover"
    fractions = tuple(f"{land}.{name}.sfr" for name in BIOGENIC_CO2_SURFACES)
    veg_active = any(
        (sfr := active_fraction(surface_fraction(sprops))) is not None and sfr <= 1.0
        for name in BIOGENIC_CO2_SURFACES
        if (sprops := surface_properties(site, name)) is not None
    )
    for surface in LAND_COVER_SURFACES:
        prefix = f"{land}.{surface}"
        if surface in BIOGENIC_CO2_SURFACES:
            for name in BIOGENIC_CO2_NON_NULL_FAMILIES:
                yield (
                    f"emissions.{surface}.{name}",
                    ("model.physics.emissions", f"{prefix}.sfr", f"{prefix}.{name}"),
                )
            if surface != BIOGENIC_CO2_ENH_SURFACE:
                extra_reads = (
                    *fractions,
                    *(
                        f"{land}.{name}.{coef}"
                        for name in BIOGENIC_CO2_SURFACES
                        for coef in ("alpha_bio_co2", "beta_bio_co2", "theta_bio_co2")
                    ),
                    *(
                        f"{land}.{BIOGENIC_CO2_ENH_SURFACE}.{coef}"
                        for coef in BIOGENIC_CO2_ENH_FIELDS
                    ),
                )
            else:
                extra_reads = () if veg_active else fractions
            for name in BIOGENIC_CO2_ENH_FIELDS:
                yield (
                    f"emissions.{surface}.{name}",
                    ("model.physics.emissions", *extra_reads, f"{prefix}.{name}"),
                )
        entries = surface_properties(site, surface) or {}
        for name in storage_fields(storage, surface):
            reads = ("model.physics.storage_heat", f"{prefix}.{name}")
            if get_ref_or_bare(entries, name, default="") is None:
                # Only a null needs to know whether the surface has an area.
                reads += (f"{prefix}.sfr",)
            if name == "ohm_threshold_wet_dry":
                reads += (f"{prefix}.soil_store_capacity",)
            yield f"storage_heat.{surface}.{name}", reads


@RulesRegistry.add_rule(
    "active_scheme_nulls",
    title="Empty values read by active schemes",
    category="LAND_COVER",
    blocking_class="invariant",
    fix="none",
    reads=(
        *field_paths(
            "sites.*.{name,gridiv}",
            "model.physics.{emissions,storage_heat,water_use}",
        ),
        *property_paths(
            "land_cover.<surface>.sfr",
            "land_cover.<vegetated>.{alpha_bio_co2,beta_bio_co2,theta_bio_co2,"
            "soil_store_capacity}",
            "land_cover.bsoil.soil_store_capacity",
        ),
    ),
    judges_alone=property_paths(
        "anthropogenic_emissions.co2.{emission_factor_co2_vehicle,traffic_rate}.<day>",
        "anthropogenic_emissions.heat.{ah_min,ah_slope_cooling,ah_slope_heating,"
        "baset_cooling,baset_heating,popdensdaytime,qf0_beu,qf_a,qf_b,qf_c}.<day>",
        "irrigation.{daywat,daywatper}.<weekday>",
        "land_cover.<surface>.ohm_threshold_summer_winter",
        "land_cover.<vegetated>.{alpha_enh_bioco2,beta_enh_bioco2,min_res_bioco2,"
        "ohm_threshold_wet_dry}",
        "land_cover.bsoil.ohm_threshold_wet_dry",
    ),
    waits_for=per_site(_scheme_parts),
    switch_paths=_SWITCHES,
    when_description="always",
    level="run_ready",
    codes=(
        "field.missing",
        "field.needed_by_scheme",
    ),
)
def validate_active_scheme_nulls(context) -> list[ValidationResult]:
    """Check for explicit nulls that an active scheme reads.

    A null on a defaulted land-cover parameter, or on a day of an
    anthropogenic emissions or irrigation profile, is dropped from the engine
    input instead of keeping the default, so the run is refused (gh#2087,
    gh#2309). The kernels are shared with ``SUEWSConfig.validate_for_engine``.

    Parameters
    ----------
    context : ValidationContext
        Immutable validation context.

    Returns
    -------
    list of ValidationResult
        One result per null that an active scheme reads.
    """
    view = _view(context)
    physics = view.physics.raw
    blocked = context.blocked_instances

    method = resolve_emissions_code(physics)
    storage_code = storage_method(physics)
    issues = [
        *defaulted_null_issues(
            _defaulted_sites(view, blocked, storage_code),
            method=method,
            sh_code=storage_code,
        ),
        *day_profile_null_issues(
            _day_profile_sites(view, blocked),
            method=method,
            water_modelled=(
                resolve_water_use_code(view.physics.read("water_use", 0))
                == WATER_USE_MODELLED
            ),
        ),
    ]
    sites = {site.index: site for site in view.sites}
    results: list[ValidationResult] = []
    for issue in issues:
        index = int(issue["path"].split("]", 1)[0].removeprefix("sites["))
        category = _null_category(issue)
        prefix = issue["path"].split("/properties/", 1)[-1].replace("/", ".")
        results.append(
            _result(
                sites[index],
                parameter=f"{prefix}.{issue['param']}",
                path=f"sites[{index}].properties.{prefix}.{issue['param']}",
                message=issue["error_text"],
                fix=issue["fix"],
                category=category,
                code=issue["code"],
            )
        )
    return results
