"""Catalogue rules for land-cover ranges, routing, soil stores and soil observation.

Each rule reads the current-schema document through ``context.view`` and
decides with a pure kernel from ``validation.rules.land_cover_kernels``.
``SUEWSConfig`` asks these rules about the loaded model, or calls the same
kernel, so both report the same text (the engine-contract pass drops a finding
a rule already reported).
"""

from collections.abc import Iterable, Mapping
from dataclasses import replace
from typing import Any

from ...core.state import InitialStateDectr
from ...core.type import resolve_snow_use_code
from ..core.yaml_helpers import read_section
from ..required_fields import DRAINAGE_REQUIRED_EQUATIONS
from ..rules.hard_invariants import InvariantViolation
from ..rules.land_cover_kernels import (
    LAI_MIN_NEGATIVE_EXPONENT,
    NON_WATER_SURFACE_NAMES,
    VEGETATED_SURFACES,
    WATER_DISTRIBUTION_FIELDS,
    WATER_DISTRIBUTION_SURFACE_ORDER,
    SoilObservationSite,
    SoilObservationSurface,
    check_active_veg_lai_max,
    check_deciduous_porosity_range,
    check_drainage_coefficients,
    check_lai_ranges,
    check_soil_observation,
    check_surface_water_distribution,
    check_veg_lai_exponents,
    check_vegetation_albedo_range,
    check_zero_soil_depth,
    format_site_label,
    format_water_distribution_error,
)
from ..rules.typed_view import (
    WAVE1_FIELD_KINDS,
    TypedConfigView,
    as_float,
    classify_entry,
    read_field,
    surface_fraction,
    surface_properties,
)
from .emissions_rules import modelled_lai
from .field_paths import field_paths, property_paths
from .rules_core import RulesRegistry, ValidationResult
from .waiting import null_surface, per_site, per_surface, what_decides

_VEGETATED_NAMES: tuple[str, ...] = tuple(name for name, _ in VEGETATED_SURFACES)


def _view(context) -> TypedConfigView:
    return getattr(context, "view", None) or TypedConfigView.from_mapping(
        context.yaml_data
    )


def _site_label(site) -> str:
    return format_site_label(site.model_name, site.model_gridiv, site.index)


def _surface(site, name: str) -> Mapping[str, Any] | None:
    # Omitted and ``{}`` surfaces are model-default surfaces (sfr = 1/7).
    return site.model_surface(name)


def _any_active_surface(view: TypedConfigView, names: Iterable[str]) -> bool:
    names = tuple(names)
    for site in view.sites:
        for name in names:
            props = _surface(site, name)
            if props is None:
                continue
            sfr = surface_fraction(props)
            if sfr is not None and sfr > 0.0:
                return True
    return False


def _when_active_non_water(view: TypedConfigView) -> bool:
    """Guard: some site has an active (``sfr > 0``) non-water surface."""
    return _any_active_surface(view, NON_WATER_SURFACE_NAMES)


def _when_active_vegetation(view: TypedConfigView) -> bool:
    """Guard: some site has an active (``sfr > 0``) vegetated surface."""
    return _any_active_surface(view, _VEGETATED_NAMES)


def _when_observed_soil_moisture(view: TypedConfigView) -> bool:
    """Guard: ``soil_moisture`` selects observed soil moisture (code 1)."""
    return view.physics.code("soil_moisture") == 1


def _from_violation(violation: InvariantViolation, site) -> ValidationResult:
    return ValidationResult.from_violation(
        replace(violation, site_index=site.index, site_gridid=site.model_gridiv)
    )


def _issue_result(
    issue: Mapping[str, str], site, *, surface: str
) -> ValidationResult:
    return ValidationResult(
        status="ERROR",
        category="LAND_COVER",
        parameter=f"{surface}.{issue['param']}",
        site_index=site.index,
        site_gridid=site.model_gridiv,
        message=issue["error_text"],
        suggested_value=issue["fix"],
        code=issue["code"],
        verdict="needs_input",
    )


# ---------------------------------------------------------------------------
# Albedo and porosity ranges
# ---------------------------------------------------------------------------


def _albedo_parts(_site, _view):
    """Judge the range of each surface apart from its initial albedo."""
    for surface in _VEGETATED_NAMES:
        needs = property_paths(f"land_cover.{surface}.{{alb_min,alb_max,sfr}}")
        yield f"{surface}.endpoints", needs
        yield (
            f"{surface}.initial",
            (
                *needs,
                f"sites.*.initial_states.{surface}.alb_id",
                "strict_initial_state_bounds",
            ),
        )


def _is_given(block, name, *kind):
    """Return whether *block* holds a value for the field *name*."""
    return (
        isinstance(block, Mapping) and read_field(block, name, *kind).state == "value"
    )


def _reports_initial_or_surface(site, path):
    """Return whether *path* is an initial albedo, or a surface set to null."""
    if len(path) == 3 and path[0] == "initial_states" and path[2] == "alb_id":
        return _is_given(
            read_section(site.raw, "initial_states", path[1]).mapping, "alb_id"
        )
    return null_surface(site, path)


@RulesRegistry.add_rule(
    "vegetation_albedo_range",
    title="Vegetation albedo limits",
    category="LAND_COVER",
    blocking_class="invariant",
    reads=(
        *field_paths("sites.*.{name,gridiv}", "strict_initial_state_bounds"),
        *property_paths("land_cover.<vegetated>.sfr"),
    ),
    judges_alone=property_paths("land_cover.<vegetated>.{alb_max,alb_min}"),
    judges_together=(
        *field_paths("sites.*.initial_states.<vegetated>.alb_id"),
        *property_paths("land_cover.<vegetated>.{alb_max,alb_min}"),
    ),
    waits_for=per_site(_albedo_parts),
    reports_itself=_reports_initial_or_surface,
    when_description="always",
    level="config_runnable",
    codes=(
        "field.missing",
        "field.needed_by_scheme",
        "value.not_finite",
        "value.out_of_range",
        "value.wrong_order",
        "value.wrong_type",
    ),
    own_codes={
        "initial_state.albedo_relaxed_bound": (
            "Initial surface albedo lies outside [alb_min, alb_max] while strict "
            "initial-state bounds are disabled."
        ),
    },
)
def validate_vegetation_albedo_range(context) -> list[ValidationResult]:
    """Check the albedo range of evergreen trees, deciduous trees and grass.

    ``alb_min`` and ``alb_max`` must lie in [0, 1] with ``alb_min <=
    alb_max``, and a supplied initial albedo ``alb_id`` must lie between
    them. With ``strict_initial_state_bounds: false`` (legacy table sets),
    an ``alb_id`` outside the range is a warning instead of an error. For a
    surface without area (``sfr: 0``) each value need only lie in [0, 1].

    Parameters
    ----------
    context : ValidationContext
        Immutable validation context; rules read the configuration through
        ``context.view``.

    Returns
    -------
    list of ValidationResult
        One result per finding (empty when nothing is reported).
    """
    from ...core.site import VegetatedSurfaceProperties  # ruff: ignore[import-outside-top-level]

    fields = VegetatedSurfaceProperties.model_fields
    view = _view(context)
    strict = read_field(view.raw, "strict_initial_state_bounds", default=True).or_none()
    results: list[ValidationResult] = []
    for site in view.sites:
        site_name = site.model_name
        for surface, description in VEGETATED_SURFACES:
            if (site.index, f"{surface}.endpoints") in context.blocked_instances:
                continue
            props = _surface(site, surface)
            if props is None:
                continue
            initial_blocked = (
                site.index,
                f"{surface}.initial",
            ) in context.blocked_instances
            state = read_section(site.raw, "initial_states", surface).mapping
            alb_id = (
                read_field(state, "alb_id").for_kernel()
                if not initial_blocked
                and strict is not None
                and isinstance(state, Mapping)
                else None
            )
            violations, relaxed = check_vegetation_albedo_range(
                site_name=site_name,
                surface=surface,
                description=description,
                alb_min=read_field(
                    props, "alb_min", default=fields["alb_min"].default
                ).for_kernel(),
                alb_max=read_field(
                    props, "alb_max", default=fields["alb_max"].default
                ).for_kernel(),
                alb_id=alb_id,
                strict_initial_state_bounds=bool(strict),
                has_area=surface_fraction(props) != 0,
            )
            results.extend(_from_violation(v, site) for v in violations)
            results.extend(
                ValidationResult(
                    status="WARNING",
                    category="INITIAL_STATES",
                    parameter=f"initial_states.{surface}.alb_id",
                    site_index=site.index,
                    site_gridid=site.model_gridiv,
                    message=f"Relaxed initial-state bound (legacy): {msg}",
                    code="initial_state.albedo_relaxed_bound",
                )
                for msg in relaxed
            )
    return results


@RulesRegistry.add_rule(
    "deciduous_porosity_range",
    title="Deciduous tree porosity limits",
    category="LAND_COVER",
    blocking_class="invariant",
    reads=field_paths("sites.*.{name,gridiv}"),
    judges_alone=property_paths(
        "land_cover.dectr.{porosity_max_deciduous,porosity_min_deciduous}",
    ),
    judges_together=property_paths(
        "land_cover.dectr.{porosity_max_deciduous,porosity_min_deciduous}",
    ),
    waits_for=per_surface(
        "porosity_min_deciduous", "porosity_max_deciduous", surfaces=("dectr",)
    ),
    when_description="always",
    level="config_runnable",
    codes=(
        "field.missing",
        "field.needed_by_scheme",
        "value.not_finite",
        "value.out_of_range",
        "value.wrong_order",
        "value.wrong_type",
    ),
)
def validate_deciduous_porosity_range(context) -> list[ValidationResult]:
    """Check the deciduous-tree porosity range.

    ``porosity_min_deciduous`` and ``porosity_max_deciduous`` must lie in
    [0.1, 0.9], and the minimum must be strictly below the maximum.

    Parameters
    ----------
    context : ValidationContext
        Immutable validation context; rules read the configuration through
        ``context.view``.

    Returns
    -------
    list of ValidationResult
        One result per finding (empty when nothing is reported).
    """
    from ...core.site import DectrProperties  # ruff: ignore[import-outside-top-level]

    fields = DectrProperties.model_fields
    view = _view(context)
    results: list[ValidationResult] = []
    for site in view.sites:
        if (site.index, "dectr") in context.blocked_instances:
            continue
        props = _surface(site, "dectr")
        if props is None:
            continue
        violations = check_deciduous_porosity_range(
            site_name=site.model_name,
            pormin=read_field(
                props,
                "porosity_min_deciduous",
                default=fields["porosity_min_deciduous"].default,
            ).for_kernel(),
            pormax=read_field(
                props,
                "porosity_max_deciduous",
                default=fields["porosity_max_deciduous"].default,
            ).for_kernel(),
        )
        results.extend(_from_violation(v, site) for v in violations)
    return results


# ---------------------------------------------------------------------------
# Water distribution routing
# ---------------------------------------------------------------------------


def routing_block(props, surface):
    """Return the routing section and whether the specialist owns its root."""
    section = read_section(props, "waterdist")
    # A malformed non-water section belongs to the aggregate shape check.
    # Water forbids every non-null block, regardless of its shape.
    return section, surface == "water" or section.state != "malformed"


def _waterdist_values(block: Mapping[str, Any]) -> Mapping[str, Any]:
    return {
        field: read_field(block, field, WAVE1_FIELD_KINDS["to_*"]).for_kernel()
        for field in WATER_DISTRIBUTION_FIELDS
    }


def _reports_routing(site, path):
    """Return whether *path* is a routed fraction that is given."""
    if (
        len(path) != 5
        or path[:2] != ("properties", "land_cover")
        or path[3] != "waterdist"
    ):
        return False
    props = surface_properties(site, path[2])
    block = None if props is None else read_section(props, "waterdist").mapping
    return _is_given(block, path[4], WAVE1_FIELD_KINDS["to_*"])


@RulesRegistry.add_rule(
    "water_distribution_routing",
    title="Water routing between surfaces",
    category="LAND_COVER",
    blocking_class="invariant",
    reads=(
        *field_paths("sites.*.{name,gridiv}"),
        *property_paths("land_cover.<land>.sfr"),
    ),
    judges_alone=property_paths(
        "land_cover.<land>.waterdist.{to_<surface>,to_runoff,to_soilstore}",
        "land_cover.water.waterdist",
    ),
    judges_together=property_paths(
        "land_cover.<land>.waterdist.{to_<surface>,to_runoff,to_soilstore}",
    ),
    waits_for=per_surface(
        "sfr",
        "waterdist",
        surfaces=(*NON_WATER_SURFACE_NAMES, "water"),
        skip_without_area=False,
        # Water takes no routing block, so its fraction is not looked at.
        other_fields={"water": ("waterdist",)},
    ),
    reports_itself=_reports_routing,
    when_description="always",
    level="config_runnable",
    own_codes={
        "land_cover.water_routing": (
            "Surface water distribution fractions fail routing or sum constraints."
        ),
    },
)
def validate_water_distribution_routing(context) -> list[ValidationResult]:
    """Check each surface's within-grid water routing (``waterdist``).

    A supplied block may route only to the destinations its surface owns;
    each supplied fraction is finite in [0, 1]. On an active surface
    (``sfr > 0``) every owning destination is present and they sum to 1.0;
    on an inactive one the sum may not exceed 1.0. The water surface takes
    no block. An explicit zero on a destination the surface does not own is
    accepted, as on load, and an omitted block takes the model's defaults.

    Parameters
    ----------
    context : ValidationContext
        Immutable validation context; rules read the configuration through
        ``context.view``.

    Returns
    -------
    list of ValidationResult
        One result per finding (empty when nothing is reported).
    """
    view = _view(context)
    results: list[ValidationResult] = []
    for site in view.sites:
        site_label = (
            f"sites[{site.index}] ({site.model_name}, gridiv={site.model_gridiv})"
        )
        for surface in WATER_DISTRIBUTION_SURFACE_ORDER:
            if (site.index, surface) in context.blocked_instances:
                continue
            props = _surface(site, surface)
            if props is None:
                continue
            section, owned = routing_block(props, surface)
            if not owned or section.state == "missing":
                continue
            values = None
            if section.state != "null":
                values = _waterdist_values(section.mapping or {})
            sfr = surface_fraction(props)
            detail = check_surface_water_distribution(
                surface,
                values,
                active=sfr is not None and sfr > 0.0,
                accept_zero_disallowed=True,
            )
            if detail is None:
                continue
            results.append(
                ValidationResult(
                    status="ERROR",
                    category="LAND_COVER",
                    parameter=f"{surface}.waterdist",
                    site_index=site.index,
                    site_gridid=site.model_gridiv,
                    message=format_water_distribution_error(
                        site_label, surface, detail
                    ),
                    suggested_value=(
                        "Route water only to the destinations this surface owns, "
                        "with fractions in [0, 1] summing to 1.0 on an active surface"
                    ),
                    code="land_cover.water_routing",
                    verdict="needs_input",
                )
            )
    return results


# ---------------------------------------------------------------------------
# Soil depth, LAI maximum and drainage on active surfaces
# ---------------------------------------------------------------------------


def _iter_active_surfaces(
    context, names: Iterable[str]
) -> Iterable[tuple[Any, str, Mapping[str, Any], float | None]]:
    names = tuple(names)
    for site in _view(context).sites:
        for name in names:
            if (site.index, name) in context.blocked_instances:
                continue
            props = _surface(site, name)
            if props is not None:
                yield site, name, props, surface_fraction(props)


_SOIL_DEPTHS = property_paths("land_cover.<land>.soil_depth")


def _soil_depth_and_capacity(_site, path: str) -> tuple[str, str]:
    """Give the soil depth at *path* and the store capacity beside it."""
    return path, path.removesuffix("soil_depth") + "soil_store_capacity"


@RulesRegistry.add_rule(
    "soil_depth_capacity",
    title="Non-zero soil depth",
    category="LAND_COVER",
    blocking_class="invariant",
    reads=(
        *field_paths(
            "sites.*.{name,gridiv}",
            "model.physics.{net_radiation,snow_use,soil_moisture,storage_heat}",
        ),
        *property_paths("land_cover.<land>.sfr"),
    ),
    judges_together=property_paths(
        "land_cover.<land>.{soil_depth,soil_store_capacity}",
    ),
    needs=_SOIL_DEPTHS,
    waits_for=what_decides(_SOIL_DEPTHS, looks_at=_soil_depth_and_capacity),
    when_description="the run uses the soil depth of a non-water surface",
    level="config_runnable",
    own_codes={
        "land_cover.soil_depth_zero": (
            "Soil depth is zero on an active surface with positive soil store capacity."
        ),
    },
)
def validate_soil_depth_capacity(context) -> list[ValidationResult]:
    """Reject ``soil_depth = 0`` under a positive soil-store capacity.

    On an active (``sfr > 0``) non-water surface whose
    ``soil_store_capacity`` is positive, a zero ``soil_depth`` leaves the
    capacity with no soil to hold it. The depth is judged where the run uses
    it: for the exchange of water between the soils of the surfaces, which
    runs with snow off and leaves out buildings whose roof and wall layers
    carry the water, and for observed soil moisture.

    Parameters
    ----------
    context : ValidationContext
        Immutable validation context; rules read the configuration through
        ``context.view``.

    Returns
    -------
    list of ValidationResult
        One result per finding (empty when nothing is reported).
    """
    results: list[ValidationResult] = []
    for site, surface, props, sfr in _iter_active_surfaces(
        context, NON_WATER_SURFACE_NAMES
    ):
        depth = f"properties.land_cover.{surface}.soil_depth"
        if not context.needs(f"sites[{site.index}].{depth}"):
            continue
        issue = check_zero_soil_depth(
            site_label=_site_label(site),
            site_index=site.index,
            surface=surface,
            sfr=sfr,
            capacity=read_field(props, "soil_store_capacity").for_kernel(),
            depth=read_field(props, "soil_depth").for_kernel(),
        )
        if issue is not None:
            results.append(
                _issue_result(
                    issue,
                    site,
                    surface=surface,
                )
            )
    return results


def _reports_lai_max(site, path):
    """Return whether *path* is a maximum leaf area that is given."""
    if (
        len(path) != 5
        or path[:2] != ("properties", "land_cover")
        or path[3:] != ("lai", "lai_max")
    ):
        return False
    props = surface_properties(site, path[2])
    return _is_given(
        None if props is None else read_section(props, "lai").mapping, "lai_max"
    )


@RulesRegistry.add_rule(
    "vegetation_lai_max_positive",
    title="Positive maximum LAI",
    category="LAND_COVER",
    blocking_class="invariant",
    reads=(
        *field_paths("sites.*.{name,gridiv}"),
        *property_paths("land_cover.<vegetated>.sfr"),
    ),
    judges_alone=property_paths("land_cover.<vegetated>.lai.lai_max"),
    waits_for=per_surface("sfr", "lai.lai_max", surfaces=_VEGETATED_NAMES),
    reports_itself=_reports_lai_max,
    when=_when_active_vegetation,
    when_description="active vegetated surfaces (sfr > 0)",
    level="config_runnable",
    codes=(
        "field.missing",
        "field.needed_by_scheme",
        "value.not_finite",
        "value.out_of_range",
        "value.wrong_type",
    ),
)
def validate_vegetation_lai_max_positive(context) -> list[ValidationResult]:
    """Require a positive finite ``lai_max`` on active vegetated surfaces.

    An explicit ``lai_max`` on an active (``sfr > 0``) evergreen-tree,
    deciduous-tree or grass surface must be a finite number above zero. A
    missing value is left to the missing-parameter checks.

    Parameters
    ----------
    context : ValidationContext
        Immutable validation context; rules read the configuration through
        ``context.view``.

    Returns
    -------
    list of ValidationResult
        One result per finding (empty when nothing is reported).
    """
    results: list[ValidationResult] = []
    for site, surface, props, sfr in _iter_active_surfaces(
        context, _VEGETATED_NAMES
    ):
        lai = read_section(props, "lai").mapping
        if not isinstance(lai, Mapping):
            continue
        issue = check_active_veg_lai_max(
            site_label=_site_label(site),
            site_index=site.index,
            surface=surface,
            sfr=sfr,
            lai_max=read_field(lai, "lai_max").for_kernel(),
        )
        if issue is not None:
            results.append(
                _issue_result(
                    issue,
                    site,
                    surface=f"{surface}.lai",
                )
            )
    return results


def _when_modelled_lai(view: TypedConfigView) -> bool:
    """Guard: modelled LAI and some active (``sfr > 0``) vegetated surface."""
    return modelled_lai(view) and _when_active_vegetation(view)


@RulesRegistry.add_rule(
    "vegetation_lai_min_positive",
    title="Smallest leaf area with a negative exponent",
    category="LAND_COVER",
    blocking_class="invariant",
    reads=(
        *field_paths("sites.*.{name,gridiv}", "model.physics.laimethod"),
        *property_paths("land_cover.<vegetated>.sfr"),
    ),
    judges_together=(
        *field_paths("sites.*.initial_states.<vegetated>.lai_id"),
        *property_paths(
            "land_cover.<vegetated>.lai.lai_min",
            "land_cover.<vegetated>.lai.lai_power.{growth_lai,senescence_lai}",
        ),
    ),
    switch_paths=("model.physics.laimethod",),
    when=_when_modelled_lai,
    when_description=(
        "modelled LAI on active vegetated surfaces (sfr > 0) with a negative LAI "
        "growth or senescence exponent, or with a starting leaf area from a saved "
        "state"
    ),
    level="config_runnable",
    codes=("value.out_of_range",),
)
def validate_vegetation_lai_min_positive(context) -> list[ValidationResult]:
    """Require a leaf area that the growth of the leaves can start from.

    A vegetated surface whose LAI growth or senescence exponent is negative
    must have a smallest and a starting leaf area (``lai_min`` and ``lai_id``)
    of at least 0.001 m2 m-2. A starting leaf area from a saved state must not
    be negative, whatever the exponents are.

    Parameters
    ----------
    context : ValidationContext
        Immutable validation context; rules read the configuration through
        ``context.view``.

    Returns
    -------
    list of ValidationResult
        One result per finding (empty when nothing is reported).

    Notes
    -----
    Missing or null exponents, ``lai_min`` and ``lai_id`` are left to the
    missing-parameter checks. A tiny number to a negative power is too large to
    calculate; the limit is chosen for that and lies far below real values.
    Whether too small an initial ``lai_id`` stops the run depends on the weather
    of the first day, when growth or senescence may already be under way, so it
    is refused whatever ``lai_min`` is. A ``lai_min`` that is large enough is
    suggested in its place; it is never applied. For deciduous trees, applying
    the scientific fixes replaces ``lai_id`` by the value for the season, so the
    value is only announced then.
    """
    from ...core.site import LAIParams  # ruff: ignore[import-outside-top-level]
    from ...core.state import InitialStateVeg  # ruff: ignore[import-outside-top-level]

    seasonal_values_set = (
        context.fixes_starting_values
        and context.start_date is not None
    )
    results: list[ValidationResult] = []
    for site, surface, props, sfr in _iter_active_surfaces(context, _VEGETATED_NAMES):
        if sfr is None or sfr <= 0.0:
            continue
        lai = read_section(props, "lai").mapping
        if not isinstance(lai, Mapping):
            continue
        # ``seasonal_lai_albedo`` sets lai_id between lai_min and lai_max. An
        # error here would keep it from running. It needs a start date and a
        # supplied lai_min; a missing lai_max or latitude is an error of its own.
        supplied_min = read_field(lai, "lai_min").or_none()
        will_be_replaced = (
            seasonal_values_set
            and surface == "dectr"
            and supplied_min is not None
            and supplied_min >= LAI_MIN_NEGATIVE_EXPONENT
        )
        power = read_section(lai, "lai_power").mapping or {}
        state = read_section(site.initial_states, surface).mapping or {}
        lai_min = read_field(
            lai, "lai_min", default=LAIParams.model_fields["lai_min"].default
        ).or_none()
        found = check_veg_lai_exponents(
            site_label=_site_label(site),
            surface=surface,
            growth_lai=as_float(power.get("growth_lai"), allow_bool=True),
            senescence_lai=as_float(power.get("senescence_lai"), allow_bool=True),
            lai_min=lai_min,
            lai_id=as_float(
                state.get("lai_id", InitialStateVeg.model_fields["lai_id"].default),
                allow_bool=True,
            ),
        )
        for field_name, message in found:
            parameter = (
                f"properties.land_cover.{surface}.lai.lai_min"
                if field_name == "lai_min"
                else f"initial_states.{surface}.lai_id"
            )
            if field_name == "lai_id" and will_be_replaced:
                results.append(
                    ValidationResult(
                        status="INFO",
                        category="LAND_COVER",
                        parameter=parameter,
                        path=f"sites[{site.index}].{parameter}",
                        site_index=site.index,
                        site_gridid=site.model_gridiv,
                        message=f"{message}. It will be replaced by the value "
                        "for the season at the start date.",
                        code="value.out_of_range",
                    )
                )
                continue
            results.append(
                ValidationResult(
                    status="ERROR",
                    category="LAND_COVER",
                    parameter=parameter,
                    path=f"sites[{site.index}].{parameter}",
                    site_index=site.index,
                    site_gridid=site.model_gridiv,
                    message=message,
                    suggested_value=(
                        lai_min
                        if field_name == "lai_id"
                        and lai_min is not None
                        and lai_min >= LAI_MIN_NEGATIVE_EXPONENT
                        else None
                    ),
                    code="value.out_of_range",
                    verdict="needs_input",
                )
            )
    return results


#: Fields of ``initial_states.<surface>`` whose saved numbers this rule reports.
_SAVED_LAND_FIELDS = ("soilstore", "lai_id", "alb_id", "porosity_id")


def _saved_value_parts(_site, _view):
    """Only the saved albedo depends on the radiation and snow options."""
    yield (
        "values",
        field_paths(
            "sites.*.initial_states.<land>.soilstore",
            "sites.*.initial_states.<vegetated>.lai_id",
        ),
    )
    # Only the lower bound on a soil store needs its own surface fraction.
    for surface in NON_WATER_SURFACE_NAMES:
        yield surface, property_paths(f"land_cover.{surface}.sfr")
    yield "albedo", field_paths("model.physics.{net_radiation,snow_use}")


def _reads_saved_albedo(view: TypedConfigView) -> bool:
    """Return whether a run uses the starting albedo of the vegetation.

    ``SUEWS_cal_Qn`` takes it for modelled net radiation, and with snow on for
    observed net radiation too, because the snow scheme needs the model's own.
    """
    return (
        view.physics.code("net_radiation", 3) != 0
        or resolve_snow_use_code(view.physics.read("snow_use", 0)) == 1
    )


@RulesRegistry.add_rule(
    "saved_state_values",
    title="Soil water and vegetation in a saved state",
    category="INITIAL_STATES",
    blocking_class="invariant",
    fix="none",
    reads=(
        *field_paths(
            "sites.*.{name,gridiv}",
            "model.physics.{net_radiation,snow_use}",
        ),
        *property_paths("land_cover.<land>.sfr"),
    ),
    judges_alone=field_paths(
        "sites.*.initial_states.<land>.soilstore",
        "sites.*.initial_states.<vegetated>.{lai_id,alb_id}",
        "sites.*.initial_states.dectr.porosity_id",
    ),
    waits_for=per_site(_saved_value_parts),
    # Most of these fields take no null, but a saved NaN is what this rule is for.
    reports_itself=lambda _site, path: (
        path[0] == "initial_states" and path[-1] in _SAVED_LAND_FIELDS
    ),
    when_description=(
        "Runs that continue from a saved state, whatever the area of the vegetation. "
        "Albedo: always, except where net radiation is observed "
        "(``model.physics.net_radiation: observed``) and snow is off "
        "(``model.physics.snow: disabled``). Such a run does not use the saved albedo. "
        "Porosity: always. Every run uses it, also with a fixed roughness length, "
        "so the rule gives the same error with every "
        "``model.physics.roughness_length_momentum`` and "
        "``model.physics.roughness_sublayer``."
    ),
    level="config_runnable",
    codes=("value.not_finite", "value.out_of_range"),
)
def validate_saved_state_values(context) -> list[ValidationResult]:
    """Refuse a saved state whose soil water or vegetation cannot be used.

    A run that continues from a saved state starts from the soil store
    (``soilstore``), leaf area (``lai_id``), albedo (``alb_id``) and deciduous
    porosity (``porosity_id``) in it. A soil store that is not a number is an
    error for every land cover except water, whatever its fraction: the soil
    moisture deficit of the whole site would not be a number either. A negative
    one is an error where the land cover has area. A leaf area that is not a
    number is an error for every vegetated land cover, whatever its fraction.
    This holds for observed leaf area too: the run starts from the saved one and
    takes the observation at the end of each day.

    When a run continues from a saved state, the saved albedo of evergreen
    trees, deciduous trees and grass (``alb_id``) and the saved porosity of
    deciduous trees (``porosity_id``) must be numbers wherever the run uses
    them. The saved porosity must also lie from 0 to 1, which the configuration
    already requires of a starting ``porosity_id``. The message names each value
    that is refused.

    Parameters
    ----------
    context : ValidationContext
        Immutable validation context; rules read the configuration through
        ``context.view``.

    Returns
    -------
    list of ValidationResult
        One result per finding (empty when nothing is reported).

    Notes
    -----
    A soil store of 0 mm is accepted. With modelled leaf area, a negative leaf
    area is reported by ``vegetation_lai_min_positive``. A store above the
    capacity is reported by ``land_cover`` where the model does not move the
    excess to runoff. The soil stores of roofs and walls are not judged.
    """
    results: list[ValidationResult] = []
    view = context.view
    held_back = context.blocked_instances
    bounds = InitialStateDectr.model_fields["porosity_id"].metadata
    lower = next(item.ge for item in bounds if hasattr(item, "ge"))
    upper = next(item.le for item in bounds if hasattr(item, "le"))

    def refuse(site, surface: str, field: str, code: str, problem: str) -> None:
        parameter = f"initial_states.{surface}.{field}"
        results.append(
            ValidationResult(
                status="ERROR",
                category="INITIAL_STATES",
                parameter=parameter,
                path=f"sites[{site.index}].{parameter}",
                site_index=site.index,
                site_gridid=site.model_gridiv,
                message=f"{_site_label(site)}: {parameter} {problem}",
                code=code,
                verdict="needs_input",
            )
        )

    for site in view.sites:
        if not context.judges_saved(site):
            continue
        judge_albedo = (site.index, "albedo") not in held_back and _reads_saved_albedo(
            view
        )
        for surface in NON_WATER_SURFACE_NAMES:
            saved = site.initial_states[surface]
            store = saved["soilstore"]
            if store is None:
                refuse(
                    site,
                    surface,
                    "soilstore",
                    "value.not_finite",
                    "is not a number (NaN)",
                )
            elif (
                store < 0.0
                and (site.index, surface) not in held_back
                and (site.surface_sfr(surface) or 0.0) > 0.0
            ):
                refuse(
                    site,
                    surface,
                    "soilstore",
                    "value.out_of_range",
                    f"is {store:g} mm; the smallest value is 0 mm",
                )
            needed = []
            if surface in _VEGETATED_NAMES:
                needed += ["lai_id", *(["alb_id"] if judge_albedo else [])]
            if surface == "dectr":
                needed.append("porosity_id")
            for field in needed:
                value = as_float(saved[field])
                if value is None:
                    refuse(
                        site,
                        surface,
                        field,
                        "value.not_finite",
                        "is not a number (NaN)",
                    )
                elif field == "porosity_id" and not lower <= value <= upper:
                    refuse(
                        site,
                        surface,
                        field,
                        "value.out_of_range",
                        f"is {value}, outside {lower:g} to {upper:g}",
                    )
    return results


def drain_equation(params: Any):
    """Return the equation read for populated blocks only."""
    if not isinstance(params, Mapping) or all(
        classify_entry(params[key]).state == "null" for key in params if key != "ref"
    ):
        return None
    return read_field(params, "drain_eq", default=0)


@RulesRegistry.add_rule(
    "drainage_coefficients",
    title="Drainage coefficients",
    category="LAND_COVER",
    blocking_class="invariant",
    reads=(
        *field_paths("sites.*.{name,gridiv}"),
        *property_paths(
            "land_cover.<land>.sfr",
            "land_cover.<land>.storage_drain_params.{store_cap,store_max,store_min}",
        ),
    ),
    judges_alone=property_paths(
        "land_cover.<land>.storage_drain_params.{drain_coef_1,drain_coef_2,drain_eq}",
    ),
    waits_for=per_surface("sfr", "storage_drain_params"),
    when=_when_active_non_water,
    when_description="active non-water surfaces (sfr > 0)",
    level="config_runnable",
    codes=(
        "field.missing",
        "field.needed_by_scheme",
        "value.not_finite",
        "value.out_of_range",
        "value.wrong_type",
    ),
)
def validate_drainage_coefficients(context) -> list[ValidationResult]:
    """Check the drainage block of active non-water surfaces.

    On an active (``sfr > 0``) non-water surface with a
    ``storage_drain_params`` block, ``drain_eq`` must be an exact 32-bit
    integer, and with ``drain_eq`` 1, 2 or 3 both ``drain_coef_1`` and
    ``drain_coef_2`` must be finite (zero allowed).

    Parameters
    ----------
    context : ValidationContext
        Immutable validation context; rules read the configuration through
        ``context.view``.

    Returns
    -------
    list of ValidationResult
        One result per finding (empty when nothing is reported).

    Notes
    -----
    A missing block on an active surface is accepted here, as on load; the
    engine handoff check refuses it before a run.
    """
    results: list[ValidationResult] = []
    for site, surface, props, sfr in _iter_active_surfaces(
        context, NON_WATER_SURFACE_NAMES
    ):
        params = read_section(props, "storage_drain_params").mapping
        if params is None:
            continue
        equation = drain_equation(params)
        for issue in check_drainage_coefficients(
            site_index=site.index,
            surface=surface,
            sfr=sfr,
            params_absent=equation is None,
            drain_eq=equation.for_kernel() if equation else None,
            drain_coef_1=read_field(params, "drain_coef_1").for_kernel(),
            drain_coef_2=read_field(params, "drain_coef_2").for_kernel(),
        ):
            results.append(
                _issue_result(
                    issue,
                    site,
                    surface=f"{surface}.storage_drain_params",
                )
            )
    return results


@RulesRegistry.add_rule(
    "drainage_equation",
    title="Drainage equation",
    category="LAND_COVER",
    blocking_class="advisory",
    reads=(
        *field_paths("sites.*.{name,gridiv}"),
        *property_paths(
            "land_cover.<land>.sfr",
            "land_cover.<land>.storage_drain_params.{drain_coef_1,drain_coef_2,"
            "store_cap,store_max,store_min}",
        ),
    ),
    judges_alone=property_paths("land_cover.<land>.storage_drain_params.drain_eq"),
    # The other values only tell whether the block is empty.
    waits_for=per_surface("sfr", "storage_drain_params.drain_eq"),
    when=_when_active_non_water,
    when_description="active non-water surfaces (sfr > 0)",
    own_codes={
        "land_cover.no_drainage_equation": (
            "A surface has no drainage equation, so the water on it does not drain."
        ),
    },
)
def validate_drainage_equation(context) -> list[ValidationResult]:
    """Warn when a land surface has no drainage equation.

    The drainage equation of a land surface,
    ``land_cover.<surface>.storage_drain_params.drain_eq``, must be 1, 2 or 3.
    With any other number, or when it is left out, water on that surface does
    not drain, so evaporation is far too high and runoff far too low. The run
    is not stopped.

    Notes
    -----
    - A ``drain_eq`` that is left out counts as its schema default, 0.
      ``-999`` counts as any other number.
    - Open water and surfaces without area are not looked at.
    - A missing or empty ``storage_drain_params``, and a ``drain_eq`` that is
      null or not a whole number, are reported by other checks, not here.
    - With ``drain_eq`` 1, 2 or 3 the two coefficients are left to
      ``drainage_coefficients``.
    """
    results: list[ValidationResult] = []
    for site, surface, props, sfr in _iter_active_surfaces(
        context, NON_WATER_SURFACE_NAMES
    ):
        block = props.get("storage_drain_params")
        equation = drain_equation(block)
        if (
            not sfr
            or equation is None
            or equation.value in {None, *DRAINAGE_REQUIRED_EQUATIONS}
        ):
            continue
        name = f"land_cover.{surface}.storage_drain_params.drain_eq"
        state = "is" if "drain_eq" in block else "is left out, which means"
        results.append(
            ValidationResult(
                status="WARNING",
                category="LAND_COVER",
                parameter=f"properties.{name}",
                path=f"sites[{site.index}].properties.{name}",
                site_index=site.index,
                site_gridid=site.model_gridiv,
                message=(
                    f"Site '{site.model_name}': {name} {state} {equation.value}, and "
                    "only 1, 2 and 3 select a drainage equation. Water on this "
                    "surface will not drain, so evaporation will be far too high and "
                    "runoff far too low. Set drain_eq to 1, 2 or 3, with "
                    "drain_coef_1 and drain_coef_2."
                ),
                code="land_cover.no_drainage_equation",
                verdict="notice",
            )
        )
    return results


# ---------------------------------------------------------------------------
# LAI range advisories
# ---------------------------------------------------------------------------


@RulesRegistry.add_rule(
    "land_cover_parameters_present",
    title="Consistent LAI parameters",
    category="LAND_COVER",
    blocking_class="advisory",
    reads=(
        *field_paths("sites.*.{name,gridiv}"),
        *property_paths("land_cover.<vegetated>.sfr"),
    ),
    judges_together=property_paths(
        "land_cover.<vegetated>.lai.{lai_max,lai_min}",
    ),
    depends_on=("land_cover",),
    when=_when_active_vegetation,
    when_description="active vegetated surfaces (sfr > 0)",
    level="config_runnable",
    codes=("value.wrong_order",),
)
def check_land_cover_lai_ranges(context) -> list[ValidationResult]:
    """Warn when the smallest leaf area is above the largest.

    For each evergreen-tree, deciduous-tree or grass surface not switched
    off (``sfr`` not zero), warns when ``lai_min`` exceeds ``lai_max``.

    Parameters
    ----------
    context : ValidationContext
        Immutable validation context; rules read the configuration through
        ``context.view``.

    Returns
    -------
    list of ValidationResult
        One result per finding (empty when nothing is reported).

    Notes
    -----
    Missing land-cover parameters on active surfaces are errors of the
    ``land_cover`` rule and are not repeated here.
    """
    from ...core.site import LAIParams  # ruff: ignore[import-outside-top-level]

    view = _view(context)
    results: list[ValidationResult] = []
    for site in view.sites:
        site_name = site.model_name
        for surface in ("grass", "dectr", "evetr"):
            props = _surface(site, surface)
            if props is None:
                continue
            sfr = surface_fraction(props)
            if sfr is not None and sfr <= 0.0:
                continue
            lai = read_section(props, "lai").mapping
            if not isinstance(lai, Mapping) or not lai:
                continue
            for msg in check_lai_ranges(
                site_name=site_name,
                surface=surface,
                # An omitted lai_min takes the LAIParams default (0.1).
                lai_min=read_field(
                    lai, "lai_min", default=LAIParams.model_fields["lai_min"].default
                ).for_kernel(),
                lai_max=read_field(lai, "lai_max").for_kernel(),
            ):
                results.append(
                    ValidationResult(
                        status="WARNING",
                        category="LAND_COVER",
                        parameter=f"{surface}.lai",
                        site_index=site.index,
                        site_gridid=site.model_gridiv,
                        message=msg,
                        suggested_value="Set lai_min <= lai_max",
                        code="value.wrong_order",
                    )
                )
    return results


# ---------------------------------------------------------------------------
# Observed soil moisture
# ---------------------------------------------------------------------------


def _soil_observation_site(site) -> SoilObservationSite:
    obs = read_section(site.raw, "properties", "soil_observation").mapping
    if not isinstance(obs, Mapping):
        return SoilObservationSite(present=False)
    surfaces = []
    for name in NON_WATER_SURFACE_NAMES:
        props = _surface(site, name)
        if props is None:
            continue
        sfr = surface_fraction(props)
        surfaces.append(
            SoilObservationSurface(
                name=name,
                sfr=0.0 if sfr is None else sfr,
                soil_depth=read_field(
                    props,
                    "soil_depth",
                    default=site.surface_field(name, {}, "soil_depth"),
                ).for_kernel(),
                soil_store_capacity=read_field(
                    props,
                    "soil_store_capacity",
                    default=site.surface_field(name, {}, "soil_store_capacity"),
                ).for_kernel(),
                soil_field_capacity=read_field(
                    props,
                    "soil_field_capacity",
                    default=site.surface_field(name, {}, "soil_field_capacity"),
                ).for_kernel(),
            )
        )
    return SoilObservationSite(
        present=True,
        layer_depth=read_field(obs, "layer_depth").for_kernel(),
        layer_top=read_field(obs, "layer_top", default=0.0).for_kernel(),
        soil_not_rocks=read_field(obs, "soil_not_rocks", default=1.0).for_kernel(),
        bulk_density=read_field(obs, "bulk_density").for_kernel(),
        surfaces=tuple(surfaces),
    )


def _reports_depth_or_surface(site, path):
    """Return whether *path* is an observed layer depth, or a surface set to null."""
    if path == ("properties", "soil_observation", "layer_depth"):
        return _is_given(
            read_section(site.raw, "properties", "soil_observation").mapping,
            "layer_depth",
        )
    return null_surface(site, path)


@RulesRegistry.add_rule(
    "soil_observation_consistency",
    title="Observed soil moisture coverage",
    category="SOIL_OBSERVATION",
    blocking_class="invariant",
    reads=field_paths("sites.*.{name,gridiv}", "model.physics.soil_moisture"),
    judges_alone=property_paths(
        "land_cover.<land>.{soil_depth,soil_field_capacity,soil_store_capacity}",
        "soil_observation",
        "soil_observation.{bulk_density,layer_depth,layer_top,soil_not_rocks}",
    ),
    judges_together=property_paths(
        "land_cover.<land>.{sfr,soil_depth,soil_field_capacity,soil_store_capacity}",
        "soil_observation.{layer_depth,layer_top}",
    ),
    waits_for=field_paths(
        "model.physics.soil_moisture", "sites.*.properties.soil_observation"
    ),
    reports_itself=_reports_depth_or_surface,
    depends_on=("option_dependencies",),
    switch_paths=("model.physics.soil_moisture",),
    when=_when_observed_soil_moisture,
    when_description="soil_moisture is observed",
    level="config_runnable",
    own_codes={
        "soil_observation.inconsistent": (
            "Observed soil moisture configuration is internally inconsistent."
        ),
    },
)
def validate_soil_observation_consistency(context) -> list[ValidationResult]:
    """Check that observed soil moisture describes every contributing soil store.

    With ``soil_moisture: observed``, each site needs a
    ``soil_observation`` block whose layer starts at the surface
    (``layer_top`` 0) and reaches ``layer_depth`` equal to the
    ``soil_depth`` of every active non-water surface, with
    ``soil_not_rocks`` in (0, 1] and a positive ``bulk_density`` when
    given. Each such surface needs positive ``soil_depth`` and
    ``soil_store_capacity`` and a ``soil_field_capacity`` in (0, 1] that
    can hold the capacity. Sites sharing one forcing file must have
    matching bounds and bulk capacity.

    Parameters
    ----------
    context : ValidationContext
        Immutable validation context; rules read the configuration through
        ``context.view``.

    Returns
    -------
    list of ValidationResult
        The first finding of each site, or the cross-site finding.
    """
    view = _view(context)
    sites = [
        site
        for site in view.sites
        if not read_section(site.raw, "properties", "land_cover").rejected
        and read_section(site.raw, "properties", "soil_observation").state
        != "malformed"
    ]
    results: list[ValidationResult] = []
    for idx, message in check_soil_observation([
        _soil_observation_site(site) for site in sites
    ]):
        site = sites[idx] if idx is not None else None
        results.append(
            ValidationResult(
                status="ERROR",
                category="SOIL_OBSERVATION",
                # One message can name the field capacity of several surfaces.
                parameter="land_cover" if "land_cover." in message else "soil_observation",
                site_index=None if site is None else site.index,
                site_gridid=None if site is None else site.model_gridiv,
                message=message,
                suggested_value=(
                    "Make soil_observation and the land-cover soil stores agree, "
                    "or use soil_moisture: modelled"
                ),
                code="soil_observation.inconsistent",
                verdict="needs_input",
            )
        )
    return results


__all__: tuple[str, ...] = (
    "check_land_cover_lai_ranges",
    "validate_deciduous_porosity_range",
    "validate_drainage_coefficients",
    "validate_soil_depth_capacity",
    "validate_soil_observation_consistency",
    "validate_vegetation_albedo_range",
    "validate_vegetation_lai_max_positive",
    "validate_water_distribution_routing",
)
