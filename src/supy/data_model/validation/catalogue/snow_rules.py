"""Read active snow inputs from the current-schema document."""

from collections.abc import Mapping

from ...core.type import resolve_snow_use_code, site_non_water_active
from ..pipeline.document import unwrap_entry
from ..read_conditions import absent_field_code
from ..required_fields import (
    LAND_COVER_SURFACES,
    NON_WATER_SURFACES,
    SNOW_ACTIVE_REQUIRED_FIELDS,
    SNOW_OHM_COEFFICIENTS,
    SNOW_OHM_SEASON,
)
from ..rules import snow_kernels as checks
from ..rules.typed_view import model_block, model_number, surface_fraction, surface_properties
from .field_paths import field_paths, property_paths
from .rules_core import RulesRegistry, ValidationResult
from .waiting import per_site

_SWITCH = "model.physics.snow_use"
_STORAGE = "model.physics.storage_heat"

#: The model asks these rules instead of checking an active snow scheme again:
#: the first tuple on every construction, the second wherever it looks for
#: missing engine inputs (user files and the engine handoff).
SNOW_VALUE_RULES = (
    "snow_block_present",
    "snow_parameter_order",
    "snow_initial_states_range",
)
SNOW_INPUT_RULES = ("snow_engine_inputs_present",)


def _active(view):
    # An unreadable switch counts as on, so a live model cannot skip the check.
    return resolve_snow_use_code(view.physics.read("snow_use", 0)) != 0


def _number(context, block, field, default):
    value = block.get(field, default)
    if context.model is not None:
        return value
    return model_number(unwrap_entry(value), allow_bool=True)


def _findings(site, parameter, errors):
    """Wrap each ``(code, message)`` diagnostic as an error on *site*."""
    return [
        ValidationResult(
            status="ERROR",
            category="MODEL_OPTIONS",
            parameter=parameter,
            site_index=site.index,
            site_gridid=site.model_gridiv,
            message=message,
            code=code,
        )
        for code, message in errors
    ]


@RulesRegistry.add_rule(
    "snow_block_present",
    title="Snow settings present",
    category="MODEL_OPTIONS",
    reads=(
        *field_paths("sites.*.{name,gridiv}", "model.physics.snow_use"),
        *property_paths("land_cover.<surface>.sfr"),
    ),
    judges_alone=property_paths("snow", "snow.snow_profile_24hr"),
    waits_for=field_paths(
        "model.physics.snow_use", "sites.*.properties.land_cover.*.sfr"
    ),
    switch_paths=(_SWITCH,),
    when=_active,
    when_description="snow_use is enabled",
    codes=(
        "field.missing",
        "field.needed_by_scheme",
    ),
)
def validate_snow_block(context):
    """Require a snow block on every site, and a snow profile where land has an area."""
    results = []
    for site in context.view.sites:
        snow = model_block(site.properties, "snow")
        cover = {}
        for key in LAND_COVER_SURFACES:
            surface = model_block(site.land_cover, key)
            cover[key] = {
                "sfr": surface_fraction(surface) if surface is not None else None
            }
        errors = checks.check_snow_block(
            site.model_name,
            present=snow is not None,
            profile=(
                snow is not None and model_block(snow, "snow_profile_24hr") is not None
            ),
            non_water=site_non_water_active(cover),
        )
        target_path = "snow.snow_profile_24hr" if snow is not None else "snow"
        code = absent_field_code(target_path)
        results.extend(_findings(site, target_path, [(code, e) for e in errors]))
    return results


@RulesRegistry.add_rule(
    "snow_parameter_order",
    title="Snow parameter limits",
    category="MODEL_OPTIONS",
    reads=field_paths("sites.*.{name,gridiv}", "model.physics.snow_use"),
    judges_alone=property_paths(
        "snow.{narp_emissivity_snow,precipitation_threshold_albedo_reset,"
        "radiation_melt_factor,snow_albedo_max,snow_albedo_min,"
        "snow_depth_limit_building,snow_depth_limit_paved,tau_cold_snow,"
        "tau_melting_snow,tau_refreezing_snow,temperature_melt_factor,"
        "water_holding_capacity_max,water_holding_capacity_min}",
    ),
    judges_together=property_paths(
        "snow.{snow_albedo_max,snow_albedo_min,water_holding_capacity_max,"
        "water_holding_capacity_min}",
    ),
    waits_for=("model.physics.snow_use",),
    switch_paths=(_SWITCH,),
    when=_active,
    when_description="snow_use is enabled",
    codes=(
        "field.missing",
        "field.needed_by_scheme",
        "value.not_finite",
        "value.out_of_range",
        "value.wrong_order",
        "value.wrong_type",
    ),
)
def validate_snow_parameters(context):
    """Check that the snow parameters are finite, in range and in order.

    Every numeric snow parameter with a default holds a finite number, the
    minimum water holding capacity and albedo are below their maxima, these four
    values and the snow emissivity are in [0, 1], and the precipitation that
    resets the albedo is not negative.
    """
    from ...core.site import SnowParams  # ruff: ignore[import-outside-top-level]

    results = []
    for site in context.view.sites:
        snow = model_block(site.properties, "snow")
        if snow is None:
            continue
        values = {
            field: _number(context, snow, field, SnowParams.model_fields[field].default)
            for field in SnowParams._SNOW_NON_OPTIONAL_SCALAR_FIELDS
        }
        errors = checks.check_snow_parameters(site.model_name, values)
        results.extend(_findings(site, "snow", errors))
    return results


@RulesRegistry.add_rule(
    "snow_initial_states_range",
    title="Initial snow state limits",
    category="MODEL_OPTIONS",
    reads=field_paths("sites.*.{name,gridiv}", "model.physics.snow_use"),
    judges_alone=field_paths(
        "sites.*.initial_states",
        "sites.*.initial_states.<surface>",
        "sites.*.initial_states.<surface>.{icefrac,snowdens,snowfrac,snowpack,"
        "snowwater}",
        "sites.*.initial_states.snowalb",
    ),
    # Names what a null block lacks and skips a block of a wrong type, so only
    # what decides whether a value is read holds it back.
    waits_for=("model.physics.snow_use",),
    switch_paths=(_SWITCH,),
    when=_active,
    when_description="snow_use is enabled",
    codes=(
        "field.missing",
        "field.needed_by_scheme",
        "value.not_finite",
        "value.out_of_range",
        "value.wrong_type",
    ),
)
def validate_snow_states(context):
    """Check the initial snow albedo and the snow state of every surface.

    The snow albedo, snow fractions and ice fractions are in [0, 1]; snowpack,
    snow water and snow density are not negative; no surface state is missing.
    """
    results = []
    for site in context.view.sites:
        states = model_block(site.raw, "initial_states")
        surfaces = {}
        albedo = None
        if states is not None:
            albedo = _number(context, states, "snowalb", 0.5)
            for key in LAND_COVER_SURFACES:
                state = model_block(states, key)
                surfaces[key] = (
                    None
                    if state is None
                    else {
                        field: _number(context, state, field, 0.0)
                        for field in checks.STATE_FIELDS
                    }
                )
        errors = checks.check_snow_states(site.model_name, albedo, surfaces)
        results.extend(_findings(site, "initial_states", errors))
    return results


def _snow_parts(site, _view):
    """Ask only for the coefficients and limits of blocks that are there."""
    yield (
        "site",
        (
            *field_paths("model.physics.{snow_use,storage_heat}"),
            *(
                property_paths("snow.ohm_coef.winter_wet.{a1,a2,a3}")
                if isinstance(site.properties.get("snow"), Mapping)
                else ()
            ),
            *property_paths(
                *(
                    f"land_cover.{surface}.{{sfr,snowpack_limit}}"
                    for surface in NON_WATER_SURFACES
                    if (props := surface_properties(site, surface)) is not None
                    and surface_fraction(props) is not None
                )
            ),
        ),
    )


def _empty_inputs(view, site):
    """Yield each input that has no value, and why the snow scheme reads it."""
    snow = model_block(site.properties, "snow")
    if snow is not None:
        for field in SNOW_ACTIVE_REQUIRED_FIELDS:
            if unwrap_entry(snow.get(field)) is None:
                yield f"snow.{field}", "snow_use is enabled"
        # Only an omitted OHM block gets the complete snow-specific row.
        if "ohm_coef" in snow:
            ohm = model_block(snow, "ohm_coef")
            row = model_block(ohm, SNOW_OHM_SEASON) if ohm is not None else None
            method = view.physics.code("storage_heat", 1)
            for term in SNOW_OHM_COEFFICIENTS:
                if row is None or unwrap_entry(row.get(term)) is None:
                    yield (
                        f"snow.ohm_coef.{SNOW_OHM_SEASON}.{term}",
                        f"snow_use is 1 and storage heat method {method} calls OHM",
                    )
    for name in NON_WATER_SURFACES:
        surface = model_block(site.land_cover, name)
        if (
            surface is not None
            and unwrap_entry(surface.get("snowpack_limit", 10.0)) is None
        ):
            yield (
                f"land_cover.{name}.snowpack_limit",
                f"snow_use is enabled and {name}.sfr > 0 (omit the field to use its "
                "default)",
            )


@RulesRegistry.add_rule(
    "snow_engine_inputs_present",
    title="Snow model inputs",
    category="MODEL_OPTIONS",
    reads=(
        *field_paths("sites.*.{name,gridiv}", "model.physics.{snow_use,storage_heat}"),
        *property_paths("land_cover.<land>.sfr"),
    ),
    needs=property_paths(
        "land_cover.<land>.snowpack_limit",
        "snow.ohm_coef.winter_wet.{a1,a2,a3}",
        "snow.{snow_density_max,snow_density_min,temperature_rain_snow_threshold}",
    ),
    waits_for=per_site(_snow_parts),
    switch_paths=(_SWITCH, _STORAGE),
    when_description="snow_use is enabled",
    codes=(
        "field.missing",
        "field.needed_by_scheme",
    ),
)
def validate_snow_inputs(context):
    """Require the inputs without a usable default that the snow scheme reads.

    These are the rain-snow temperature threshold, the minimum and maximum snow
    density, the snowpack limit of each non-water surface with an area, and the
    winter wet OHM coefficients when the storage heat method calls OHM.
    """
    return [
        finding
        for site in context.view.sites
        for field, reason in _empty_inputs(context.view, site)
        if context.needs(f"sites[{site.index}].properties.{field}")
        for finding in _findings(
            site,
            field,
            [
                (
                    absent_field_code(field),
                    f"sites[{site.index}] ({site.model_name}): {field} (None) must "
                    f"be a finite number when {reason}",
                )
            ],
        )
    ]
