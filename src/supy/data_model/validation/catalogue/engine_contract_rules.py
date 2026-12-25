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

from collections.abc import Mapping
from typing import Any

from ...core.field_names import spellings_of
from ...core.type import is_finite_real_number, resolve_emissions_code
from ..core.yaml_helpers import get_ref_or_bare
from ..pipeline.document import unwrap_entry
from ..read_conditions import absent_field_code, compile_activation_graph
from ..required_fields import (
    BIOGENIC_CO2_ENH_FIELDS,
    BIOGENIC_CO2_ENH_SURFACE,
    BIOGENIC_CO2_SURFACES,
)
from ..rules.land_cover_kernels import (
    NON_WATER_SURFACE_NAMES,
    check_drainage_coefficients,
)
from ..rules.typed_view import (
    TypedConfigView,
    model_number,
    storage_method,
    surface_fraction,
    surface_properties,
)
from .field_paths import field_paths, property_paths
from .land_cover_rules import drain_equation
from .rules_core import RulesRegistry, ValidationResult
from .waiting import per_site, per_surface, what_decides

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


_PROPERTIES = "sites.*.properties."
#: How the model writes a missing value.
_MISSING = -999.0
_BIOGENIC_COEFFICIENTS = ("alpha_bio_co2", "beta_bio_co2", "theta_bio_co2")
_EMISSIONS_NULLS = property_paths(
    "anthropogenic_emissions.heat.{baset_cooling,baset_heating,qf0_beu,"
    "popdensdaytime,qf_a,qf_b,qf_c,ah_min,ah_slope_heating,ah_slope_cooling}.<day>",
    "anthropogenic_emissions.co2.{emission_factor_co2_vehicle,traffic_rate}.<day>",
)
_IRRIGATION_NULLS = property_paths("irrigation.{daywat,daywatper}.<weekday>")
_SURFACE_NULLS = property_paths(
    "land_cover.<vegetated>.{min_res_bioco2,alpha_enh_bioco2,beta_enh_bioco2}",
    "land_cover.<surface>.ohm_threshold_summer_winter",
    "land_cover.{<vegetated>,bsoil}.ohm_threshold_wet_dry",
)
#: The values the rule asks for, and the category of its finding on each.
_NULLS = {
    path: category
    for category, paths in {
        "LAND_COVER": _SURFACE_NULLS,
        "EMISSIONS": _EMISSIONS_NULLS,
        "IRRIGATION": _IRRIGATION_NULLS,
    }.items()
    for path in paths
}
#: The pair of the plants that may stand in for evergreen trees in the CO2 model,
#: and the values that decide whether they do.
_STAND_INS = frozenset(
    property_paths("land_cover.{dectr,grass}.{alpha_enh_bioco2,beta_enh_bioco2}")
)
_DECIDE_STAND_IN = property_paths(
    "land_cover.<vegetated>.{alpha_bio_co2,beta_bio_co2,theta_bio_co2}",
    "land_cover.evetr.{alpha_enh_bioco2,beta_enh_bioco2}",
)


def _is_null(site, path: str) -> bool:
    """Return whether the value of *site* at *path* is set to null.

    A value left out, or in a block that is not there, keeps its default.
    """
    *blocks, name = path.removeprefix(_PROPERTIES).split(".")
    held: Mapping[str, Any] | None = site.properties
    for block in blocks:
        held = _mapping(held.get(block))
        if held is None:
            return False
    return _is_null_entry(held, name)


def _has_all_coefficients(site) -> bool:
    """Return whether the CO2 model has a value for every coefficient of all plants.

    It then uses those of evergreen trees, with or without an area. Otherwise
    those of the first plants with an area stand in for them
    (``all_veg_present`` in ``suews_phys_biogenco2.f95``). The condition of a
    field sees only options and fractions, so the rule asks this itself.
    """

    def is_given(surface: str, name: str, default: float | None = None) -> bool:
        props = surface_properties(site, surface) or {}
        number = model_number(get_ref_or_bare(props, name, default))
        return is_finite_real_number(number) and number != _MISSING

    return all(
        is_given(surface, name)
        for surface in BIOGENIC_CO2_SURFACES
        for name in _BIOGENIC_COEFFICIENTS
    ) and all(
        is_given(BIOGENIC_CO2_ENH_SURFACE, name, default=0.0)
        for name in BIOGENIC_CO2_ENH_FIELDS
    )


def _wait_for_stand_in(site, view: TypedConfigView):
    needed_by = compile_activation_graph().needed_by
    if any(
        _is_null(site, path) and needed_by(path, options=view.raw)
        for path in _STAND_INS
    ):
        yield "stand_in", _DECIDE_STAND_IN


def _wait_for(view: TypedConfigView):
    """Wait for what decides whether the nulls of *view* are read."""
    yield from what_decides(_NULLS, reported=_is_null)(view)
    yield from per_site(_wait_for_stand_in)(view)


def _null_words(path: str, physics: Mapping[str, Any]) -> tuple[str, str]:
    """Return what is wrong with a null at *path*, and what to do about it.

    Only looks up the option that decides about this value: the other may be one
    that nobody can read.
    """
    block, _, name = path.rpartition(".")
    if not path.startswith("land_cover."):
        if ".baset_" in path:
            user = "every emissions method"
        elif path.startswith("irrigation.daywat."):
            user = "modelled water use"
        elif path.startswith("irrigation."):
            user = f"modelled water use with daywat.{name} = 1"
        else:
            user = f"emissions method {resolve_emissions_code(physics)}"
        return (
            f": {path} is null but {user} reads it; give a number or omit it to "
            "use its default",
            f"Supply a finite value for {path} or omit it",
        )
    where = f": {path}"
    if name.startswith("ohm_"):
        user = f"storage heat method {storage_method(physics)} (OHM) is active"
    else:
        user = f"emissions method {resolve_emissions_code(physics)} is active"
        if name in BIOGENIC_CO2_ENH_FIELDS:
            user += " and vegetation is present"
        else:
            where = f", {block}: {name}"
    return (
        f"{where} needs a number when {user}; null is not accepted (omit the field "
        "to use its default)",
        f"Supply a finite value or omit {name} to use its default",
    )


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
    needs=_NULLS,
    waits_for=_wait_for,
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
    gh#2309).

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
    results: list[ValidationResult] = []
    for site in view.sites:
        in_doubt = (site.index, "stand_in") in context.blocked_instances
        for pattern, category in _NULLS.items():
            field = pattern.removeprefix(_PROPERTIES)
            path = f"sites[{site.index}].properties.{field}"
            if not _is_null(site, pattern) or not context.needs(path):
                continue
            if pattern in _STAND_INS and (in_doubt or _has_all_coefficients(site)):
                continue
            words, fix = _null_words(field, view.physics.raw)
            results.append(
                _result(
                    site,
                    parameter=field,
                    path=path,
                    message=f"sites[{site.index}] ({site.model_name}){words}",
                    fix=fix,
                    category=category,
                    code=absent_field_code(path),
                )
            )
    return results
