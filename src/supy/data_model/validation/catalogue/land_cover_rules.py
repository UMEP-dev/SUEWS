"""Catalogue rules for land-cover ranges, routing, soil stores and soil observation.

Each rule reads the current-schema document through ``context.view`` and
decides with a pure kernel from ``validation.rules.land_cover_kernels``; the
matching ``SUEWSConfig`` validator calls the same kernel, so both report the
same text (the engine-contract pass drops a finding a rule already reported).
"""

from collections.abc import Iterable, Mapping
from dataclasses import replace
from typing import Any

from ...core.type import resolve_soil_moisture_code
from ..core.yaml_helpers import get_ref_or_bare, get_value_safe
from ..pipeline.document import unwrap_entry
from ..rules.hard_invariants import InvariantViolation
from ..rules.land_cover_kernels import (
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
    check_vegetation_albedo_range,
    check_zero_soil_depth,
    format_site_label,
    format_water_distribution_error,
    numeric_scalar,
)
from ..rules.typed_view import (
    TypedConfigView,
    model_bool,
    model_number,
    surface_fraction,
)
from .rules_core import RulesRegistry, ValidationResult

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
    return resolve_soil_moisture_code(view.physics.read("soil_moisture")) == 1


def _from_violation(violation: InvariantViolation, site) -> ValidationResult:
    return ValidationResult.from_violation(
        replace(violation, site_index=site.index, site_gridid=site.model_gridiv)
    )


def _issue_result(
    issue: Mapping[str, str], site, *, surface: str, code: str
) -> ValidationResult:
    return ValidationResult(
        status="ERROR",
        category="LAND_COVER",
        parameter=f"{surface}.{issue['param']}",
        site_index=site.index,
        site_gridid=site.model_gridiv,
        message=issue["error_text"],
        suggested_value=issue["fix"],
        code=code,
        verdict="needs_input",
    )


# ---------------------------------------------------------------------------
# Albedo and porosity ranges
# ---------------------------------------------------------------------------


@RulesRegistry.add_rule(
    "vegetation_albedo_range",
    category="LAND_COVER",
    blocking_class="invariant",
    fix="none",
    reads=(
        "sites.*.name",
        "sites.*.gridiv",
        "sites.*.properties.land_cover",
        "sites.*.initial_states",
        "strict_initial_state_bounds",
    ),
    when_description="always",
    level="config_runnable",
)
def validate_vegetation_albedo_range(context) -> list[ValidationResult]:
    """Check the albedo range of evergreen trees, deciduous trees and grass.

    ``alb_min`` and ``alb_max`` must lie in [0, 1] with ``alb_min <=
    alb_max``, and a supplied initial albedo ``alb_id`` must lie between
    them. With ``strict_initial_state_bounds: false`` (legacy table sets),
    an ``alb_id`` outside the range is a warning instead of an error.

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
    strict_raw = get_ref_or_bare(view.raw, "strict_initial_state_bounds", True)
    strict = model_bool(strict_raw, default=True)
    results: list[ValidationResult] = []
    for site in view.sites:
        site_name = site.model_name
        initial_states = site.initial_states
        for surface, description in VEGETATED_SURFACES:
            if (site.index, surface) in context.blocked_instances:
                continue
            props = _surface(site, surface)
            if props is None:
                continue
            state = unwrap_entry(initial_states.get(surface))
            alb_id = (
                numeric_scalar(get_value_safe(state, "alb_id"))
                if isinstance(state, Mapping)
                else None
            )
            violations, relaxed = check_vegetation_albedo_range(
                site_name=site_name,
                surface=surface,
                description=description,
                alb_min=numeric_scalar(
                    get_value_safe(props, "alb_min", fields["alb_min"].default)
                ),
                alb_max=numeric_scalar(
                    get_value_safe(props, "alb_max", fields["alb_max"].default)
                ),
                alb_id=alb_id,
                strict_initial_state_bounds=strict,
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
                    code="INITIAL_STATES.ALB_ID.RELAXED_BOUND",
                )
                for msg in relaxed
            )
    return results


@RulesRegistry.add_rule(
    "deciduous_porosity_range",
    category="LAND_COVER",
    blocking_class="invariant",
    fix="none",
    reads=(
        "sites.*.name",
        "sites.*.gridiv",
        "sites.*.properties.land_cover.dectr",
    ),
    when_description="always",
    level="config_runnable",
)
def validate_deciduous_porosity_range(context) -> list[ValidationResult]:
    """Check the deciduous-tree porosity range.

    ``porosity_min_deciduous`` and ``porosity_max_deciduous`` must lie in
    [0, 1], and the minimum must be strictly below the maximum.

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
            pormin=numeric_scalar(
                get_value_safe(
                    props,
                    "porosity_min_deciduous",
                    fields["porosity_min_deciduous"].default,
                )
            ),
            pormax=numeric_scalar(
                get_value_safe(
                    props,
                    "porosity_max_deciduous",
                    fields["porosity_max_deciduous"].default,
                )
            ),
        )
        results.extend(_from_violation(v, site) for v in violations)
    return results


# ---------------------------------------------------------------------------
# Water distribution routing
# ---------------------------------------------------------------------------


def _waterdist_values(entry: Any) -> Mapping[str, Any] | None:
    block = unwrap_entry(entry, default=entry)
    if not isinstance(block, Mapping):
        return None
    return {
        field: model_number(get_ref_or_bare(block, field))
        for field in WATER_DISTRIBUTION_FIELDS
    }


@RulesRegistry.add_rule(
    "water_distribution_routing",
    category="LAND_COVER",
    blocking_class="invariant",
    fix="none",
    reads=(
        "sites.*.name",
        "sites.*.gridiv",
        "sites.*.properties.land_cover",
    ),
    when_description="always",
    level="config_runnable",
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
            if props is None or "waterdist" not in props:
                continue
            values = _waterdist_values(props.get("waterdist"))
            if values is None and surface != "water":
                continue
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
                    code="LAND_COVER.WATER_DISTRIBUTION.INVALID",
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


@RulesRegistry.add_rule(
    "soil_depth_capacity",
    category="LAND_COVER",
    blocking_class="invariant",
    fix="none",
    reads=(
        "sites.*.name",
        "sites.*.gridiv",
        "sites.*.properties.land_cover",
    ),
    when=_when_active_non_water,
    when_description="active non-water surfaces (sfr > 0)",
    level="config_runnable",
)
def validate_soil_depth_capacity(context) -> list[ValidationResult]:
    """Reject ``soil_depth = 0`` under a positive soil-store capacity.

    On an active (``sfr > 0``) non-water surface whose
    ``soil_store_capacity`` is positive, a zero ``soil_depth`` leaves the
    capacity with no soil to hold it.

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
        issue = check_zero_soil_depth(
            site_label=_site_label(site),
            site_index=site.index,
            surface=surface,
            sfr=sfr,
            capacity=numeric_scalar(get_value_safe(props, "soil_store_capacity")),
            depth=numeric_scalar(get_value_safe(props, "soil_depth")),
        )
        if issue is not None:
            results.append(
                _issue_result(
                    issue, site, surface=surface,
                    code="LAND_COVER.SOIL_DEPTH.ZERO_WITH_CAPACITY",
                )
            )
    return results


@RulesRegistry.add_rule(
    "vegetation_lai_max_positive",
    category="LAND_COVER",
    blocking_class="invariant",
    fix="none",
    reads=(
        "sites.*.name",
        "sites.*.gridiv",
        "sites.*.properties.land_cover",
    ),
    when=_when_active_vegetation,
    when_description="active vegetated surfaces (sfr > 0)",
    level="config_runnable",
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
        lai = unwrap_entry(props.get("lai"))
        if not isinstance(lai, Mapping):
            continue
        issue = check_active_veg_lai_max(
            site_label=_site_label(site),
            site_index=site.index,
            surface=surface,
            sfr=sfr,
            lai_max=get_value_safe(lai, "lai_max"),
        )
        if issue is not None:
            results.append(
                _issue_result(
                    issue, site, surface=f"{surface}.lai",
                    code="LAND_COVER.LAI_MAX.NOT_POSITIVE",
                )
            )
    return results


def _drain_params_absent(params: Any) -> bool:
    if not isinstance(params, Mapping):
        return True
    return all(
        get_ref_or_bare(params, key) is None for key in params if key != "ref"
    )


@RulesRegistry.add_rule(
    "drainage_coefficients",
    category="LAND_COVER",
    blocking_class="invariant",
    fix="none",
    reads=(
        "sites.*.name",
        "sites.*.gridiv",
        "sites.*.properties.land_cover",
    ),
    when=_when_active_non_water,
    when_description="active non-water surfaces (sfr > 0)",
    level="config_runnable",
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
        params = unwrap_entry(props.get("storage_drain_params"))
        absent = _drain_params_absent(params)
        block = params if isinstance(params, Mapping) else {}
        for issue in check_drainage_coefficients(
            site_index=site.index,
            surface=surface,
            sfr=sfr,
            params_absent=absent,
            drain_eq=model_number(get_ref_or_bare(block, "drain_eq", 0)),
            drain_coef_1=model_number(get_ref_or_bare(block, "drain_coef_1")),
            drain_coef_2=model_number(get_ref_or_bare(block, "drain_coef_2")),
        ):
            results.append(
                _issue_result(
                    issue, site, surface=f"{surface}.storage_drain_params",
                    code=f"LAND_COVER.DRAINAGE.{issue['param'].upper()}",
                )
            )
    return results


# ---------------------------------------------------------------------------
# LAI range advisories
# ---------------------------------------------------------------------------


@RulesRegistry.add_rule(
    "land_cover_parameters_present",
    category="LAND_COVER",
    blocking_class="advisory",
    fix="none",
    reads=(
        "sites.*.name",
        "sites.*.gridiv",
        "sites.*.properties.land_cover",
    ),
    depends_on=("land_cover",),
    when=_when_active_vegetation,
    when_description="active vegetated surfaces (sfr > 0)",
    level="config_runnable",
)
def check_land_cover_lai_ranges(context) -> list[ValidationResult]:
    """Warn about inconsistent LAI parameters on vegetated surfaces.

    For each evergreen-tree, deciduous-tree or grass surface not switched
    off (``sfr`` not zero), warns when ``lai_min`` exceeds ``lai_max`` or
    ``base_temperature`` exceeds ``gdd_full``.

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
            sfr = surface_fraction(props) if "sfr" in props else None
            if sfr is not None and sfr <= 0.0:
                continue
            lai = unwrap_entry(props.get("lai"))
            if not isinstance(lai, Mapping) or not lai:
                continue
            for msg in check_lai_ranges(
                site_name=site_name,
                surface=surface,
                # An omitted lai_min takes the LAIParams default (0.1).
                lai_min=model_number(
                    get_value_safe(lai, "lai_min", LAIParams.model_fields["lai_min"].default)
                ),
                lai_max=model_number(get_value_safe(lai, "lai_max")),
                base_temperature=model_number(
                    get_value_safe(lai, "base_temperature")
                ),
                gdd_full=model_number(get_value_safe(lai, "gdd_full")),
            ):
                results.append(
                    ValidationResult(
                        status="WARNING",
                        category="LAND_COVER",
                        parameter=f"{surface}.lai",
                        site_index=site.index,
                        site_gridid=site.model_gridiv,
                        message=msg,
                        suggested_value=(
                            "Set lai_min <= lai_max and base_temperature <= gdd_full"
                        ),
                        code="LAND_COVER.LAI_RANGE",
                    )
                )
    return results


# ---------------------------------------------------------------------------
# Observed soil moisture
# ---------------------------------------------------------------------------


def _soil_observation_site(site) -> SoilObservationSite:
    obs = unwrap_entry(site.properties.get("soil_observation"))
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
                soil_depth=model_number(site.surface_field(name, props, "soil_depth")),
                soil_store_capacity=model_number(
                    site.surface_field(name, props, "soil_store_capacity")
                ),
                soil_field_capacity=model_number(
                    site.surface_field(name, props, "soil_field_capacity")
                ),
            )
        )
    return SoilObservationSite(
        present=True,
        layer_depth=model_number(get_value_safe(obs, "layer_depth")),
        layer_top=model_number(get_value_safe(obs, "layer_top", 0.0)),
        soil_not_rocks=model_number(get_value_safe(obs, "soil_not_rocks", 1.0)),
        bulk_density=model_number(get_value_safe(obs, "bulk_density")),
        surfaces=tuple(surfaces),
    )


@RulesRegistry.add_rule(
    "soil_observation_consistency",
    category="SOIL_OBSERVATION",
    blocking_class="invariant",
    fix="none",
    reads=(
        "sites.*.name",
        "sites.*.gridiv",
        "model.physics.soil_moisture",
        "sites.*.properties.soil_observation",
        "sites.*.properties.land_cover",
    ),
    depends_on=("option_dependencies",),
    switch_paths=("model.physics.soil_moisture",),
    when=_when_observed_soil_moisture,
    when_description="soil_moisture == observed (1)",
    level="config_runnable",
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
    sites = list(view.sites)
    results: list[ValidationResult] = []
    for idx, message in check_soil_observation(
        [_soil_observation_site(site) for site in sites]
    ):
        site = sites[idx] if idx is not None else None
        results.append(
            ValidationResult(
                status="ERROR",
                category="SOIL_OBSERVATION",
                parameter="soil_observation",
                site_index=None if site is None else site.index,
                site_gridid=None if site is None else site.model_gridiv,
                message=message,
                suggested_value=(
                    "Make soil_observation and the land-cover soil stores agree, "
                    "or use soil_moisture: modelled"
                ),
                code="SOIL_OBSERVATION.INCONSISTENT",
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
