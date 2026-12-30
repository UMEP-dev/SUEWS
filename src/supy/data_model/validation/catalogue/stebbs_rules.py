from collections.abc import Mapping
import math
from typing import List

from ...core.physics_families import read_renamed_key
from ...core.profile import TEN_MINUTE_PROFILE_PATHS
from ...core.type import resolve_stebbs_shared_temp_fields
from ..core.yaml_helpers import read_section
from ..problem_codes import CHECK_PASSED
from ..read_conditions import absent_field_code, absent_fields_code
from ..rules import hard_invariants as checks
from ..rules.hard_invariants import check_stebbs_internal_shading
from ..rules.site_kernels import scalar_value_code
from ..rules.typed_view import (
    WAVE1_FIELD_KINDS,
    Kind,
    TypedConfigView,
    classify_entry,
    model_mapping,
    read_field,
    stebbs_switch as _switch,
)
from .field_paths import STEBBS_PARAMETER_PATHS, field_paths, property_paths
from .rules_core import (
    RulesRegistry,
    ValidationResult,
)
from .waiting import per_site, what_decides


def check_archetype_radiation_properties(archetype_data, facet, given=None):
    """
    Validate that the sum of reflectivity, absorptivity, and transmissivity for a given facet equals 1.

    This function checks the radiation properties (reflectivity, absorptivity, and transmissivity) of a specified facet
    in the provided archetype data. A reflectivity or transmissivity that is left out takes the model's default; if a property has no value, validation is skipped. If properties are provided as
    dictionaries (e.g., with a "value" key), their values are extracted. The function returns a ValidationResult indicating
    whether the sum of the three properties equals 1.

    Parameters
    ----------
    archetype_data : dict
        Dictionary containing the radiation properties for different facets.
    facet : str
        The facet name (e.g., "wall", "roof") whose radiation properties are to be validated.
    given : collection of str, optional
        The properties that the user gave, when ``archetype_data`` comes from a
        built model and so holds the defaults as well.

    Returns
    -------
    ValidationResult or None
        Returns a ValidationResult with status "PASS" if the sum is 1, "ERROR" otherwise.
        Returns None if any property has no value.
    """
    # Canonical archetype names; older ``{facet}_reflectivity`` spellings
    # are converted by ``to_current_schema`` before validation (gh#2671).
    keys = tuple(
        f"{prop}_{facet}_external"
        for prop in ("reflectivity", "absorptivity", "transmissivity")
    )
    from ...core.site import ArchetypeProperties  # ruff: ignore[import-outside-top-level]

    entries = [
        read_field(
            archetype_data, key, default=ArchetypeProperties.model_fields[key].default
        )
        for key in keys
    ]
    values = [entry.for_kernel() for entry in entries]

    # Skip validation if any radiation property is missing or null
    if any(v is None for v in values):
        return None

    parameter = ", ".join(keys)
    left_out = [
        key
        for key in keys
        if (given is not None and key not in given)
        or read_renamed_key(archetype_data, key, default=_OMITTED) is _OMITTED
    ]
    first, second, third = (
        f"{key} = {value}" + (" (left out, so the default)" if key in left_out else "")
        for key, value in zip(keys, values, strict=True)
    )
    summands = f"Facet {facet}: {first}, {second} and {third}"
    # The three summands sit side by side in the archetype; the finding points
    # at the first that is left out, because its value is not in the file, or
    # else at the first. This keeps the wall and roof findings apart.
    path = f"building_archetype.{(left_out or keys)[0]}"
    malformed = next(
        (
            (key, entry)
            for key, entry in zip(keys, entries, strict=True)
            if entry.state == "malformed"
        ),
        None,
    )
    if malformed is not None:
        key, entry = malformed
        return ValidationResult(
            status="ERROR",
            category="Archetype",
            parameter=parameter,
            path=f"building_archetype.{keys[0]}",
            message=f"{summands} must be numbers.",
            # Named by the first refused value (NaN, text, a boolean), as
            # the model check names it (gh#2870).
            code=scalar_value_code(entry.raw, f"building_archetype.{key}"),
        )

    radiation_properties_total = sum(values)

    if not math.isclose(radiation_properties_total, 1.0, rel_tol=0.0, abs_tol=1e-6):
        return ValidationResult(
            status="ERROR",
            category="Archetype",
            parameter=parameter,
            path=path,
            message=(
                f"{summands} must sum to 1. Current total = "
                f"{radiation_properties_total}."
            ),
            code="building.facet_radiation_sum",
        )
    return ValidationResult(
        status="PASS",
        category="Archetype",
        parameter=parameter,
        path=path,
        code=CHECK_PASSED,
    )


@RulesRegistry.add_rule(
    "archetype_properties",
    title="Building radiation properties",
    category="Archetype",
    blocking_class="invariant",
    reads=("sites.*.gridiv", "model.physics.stebbs.enabled"),
    judges_alone=property_paths(
        "building_archetype.{absorptivity_roof_external,absorptivity_wall_external,"
        "reflectivity_roof_external,reflectivity_wall_external,"
        "transmissivity_roof_external,transmissivity_wall_external}",
    ),
    judges_together=property_paths(
        "building_archetype.{absorptivity_roof_external,absorptivity_wall_external,"
        "reflectivity_roof_external,reflectivity_wall_external,"
        "transmissivity_roof_external,transmissivity_wall_external}",
    ),
    waits_for=("model.physics.stebbs.enabled",),
    depends_on=("option_dependencies",),
    read_when_paths=("sites.*.properties.building_archetype.archetype_height",),
    when_description="STEBBS active",
    level="config_runnable",
    codes=(
        "field.missing",
        "field.needed_by_scheme",
        "value.not_finite",
        "value.out_of_range",
        "value.wrong_type",
    ),
    own_codes={
        "building.facet_radiation_sum": (
            "Building facet reflectivity, absorptivity, and transmissivity do not sum "
            "to 1.0."
        ),
    },
)
def check_archetype_properties(context):
    """Validate the radiation properties of the building archetype.

    Applies when STEBBS is active. For the wall and the
    roof of each site's ``building_archetype``, the external reflectivity,
    absorptivity and transmissivity must sum to 1. A reflectivity or
    transmissivity that is left out takes the model's default. A wall or roof
    without its absorptivity, or with a null value, is left to
    ``stebbs_required_parameters``.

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
    view = getattr(context, "view", None) or TypedConfigView.from_mapping(
        context.yaml_data
    )
    results = []

    if view.physics.stebbs_method in (1, 2):
        for site in view.sites:
            archetype_props = _section(site, "building_archetype")
            if archetype_props is None:
                continue
            given = None
            if context.model is not None:
                properties = context.model.sites[site.index].properties
                block = properties.building_archetype
                given = getattr(block, "model_fields_set", None)
            for facet in ("wall", "roof"):
                result = check_archetype_radiation_properties(
                    archetype_props, facet=facet, given=given
                )
                if result is not None:
                    result.site_index = site.index
                    result.site_gridid = site.gridid
                    results.append(result)

    return results


@RulesRegistry.add_rule(
    "occupants_metabolism",
    title="Occupancy and metabolism",
    category="MODEL_OPTIONS",
    blocking_class="invariant",
    reads=("sites.*.gridiv", "model.physics.stebbs.enabled"),
    judges_together=property_paths(
        "building_archetype.occupants",
        "building_archetype.profile_metabolism.<day>",
    ),
    waits_for=("model.physics.stebbs.enabled",),
    depends_on=("option_dependencies",),
    read_when_paths=("sites.*.properties.building_archetype.archetype_height",),
    when_description="STEBBS active",
    level="config_runnable",
    own_codes={
        "stebbs.metabolism_without_occupants": (
            "STEBBS metabolism profile is nonzero while building occupant count is "
            "zero."
        ),
    },
)
def check_occupants_metabolism(context):
    """Check that occupancy and the metabolism profile agree.

    Applies when STEBBS is active. When a site's
    ``building_archetype.occupants`` is 0, every step of
    ``profile_metabolism`` in the ``working_day`` and ``holiday`` profiles
    must be 0. A profile that is left out takes the model's default, which is
    not 0. Null and missing steps are left to
    ``stebbs_ten_minute_profiles_complete``.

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
    view = getattr(context, "view", None) or TypedConfigView.from_mapping(
        context.yaml_data
    )
    results = []

    if view.physics.stebbs_method in (1, 2):
        for site in view.sites:
            building_archetype = _section(site, "building_archetype")
            if building_archetype is None:
                continue
            occupants = _parameter(site, "building_archetype", _OCCUPANTS)
            metabolism_profile = ten_minute_profile(
                site, "building_archetype", "profile_metabolism"
            )
            if occupants == 0.0 and model_mapping(metabolism_profile) is not None:
                problematic_entries = []
                for daytype in ("working_day", "holiday"):
                    profile = metabolism_profile.get(daytype, {})
                    if model_mapping(profile) is not None:
                        for hour_str, metab_val in profile.items():
                            if metab_val is None:
                                continue
                            value = checks.finite_float(metab_val)
                            if value is None or value != 0:
                                problematic_entries.append(
                                    f"{daytype}.{hour_str}={metab_val}"
                                )
                if problematic_entries:
                    listed = ", ".join(problematic_entries[:3])
                    if more := len(problematic_entries[3:]):
                        listed += f" and {more} more"
                    results.append(
                        ValidationResult(
                            status="ERROR",
                            category="MODEL_OPTIONS",
                            code="stebbs.metabolism_without_occupants",
                            parameter="building_archetype.profile_metabolism",
                            site_index=site.index,
                            site_gridid=site.gridid,
                            message=(
                                f"occupants is 0.0 but profile_metabolism has nonzero entries: {listed} (should all be 0)."
                            ),
                            suggested_value="Set all profile_metabolism entries to 0 if occupants is 0.0",
                        )
                    )
    return results


@RulesRegistry.add_rule(
    "daylight_control",
    title="Daylight control settings",
    category="MODEL_OPTIONS",
    blocking_class="invariant",
    reads=("sites.*.gridiv", "model.physics.stebbs.enabled"),
    judges_alone=property_paths(
        "stebbs.{daylight_control,threshold_lighting_illuminance}",
    ),
    waits_for=("model.physics.stebbs.enabled",),
    depends_on=("option_dependencies",),
    read_when_paths=("sites.*.properties.stebbs.daylight_control",),
    when_description="STEBBS active",
    level="config_runnable",
    codes=(
        "field.missing",
        "field.needed_by_scheme",
        "value.not_allowed",
    ),
)
def check_daylight_control(context):
    """Validate the STEBBS daylight-control switch.

    Applies when STEBBS is active. When set,
    ``daylight_control`` must be 0 (off) or 1 (on); when it is 1,
    ``threshold_lighting_illuminance`` must be provided. An unset switch is
    not reported by this rule.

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
    view = context.view
    results = []

    if view.physics.stebbs_method in (1, 2):
        for site in view.sites:
            stebbs = _section(site, "stebbs")
            if stebbs is None:
                continue
            site_gridid = site.gridid

            # get_value_safe accepts the legacy `control_daylight` spelling too.
            dc_val = _parameter(site, "stebbs", "daylight_control")

            if dc_val not in (0, 1, 0.0, 1.0, None):
                results.append(
                    ValidationResult(
                        status="ERROR",
                        category="MODEL_OPTIONS",
                        code="value.not_allowed",
                        parameter="stebbs.daylight_control",
                        site_index=site.index,
                        site_gridid=site_gridid,
                        message=f"daylight_control flag must be 0 (off) or 1 (on), got '{dc_val}'.",
                        suggested_value="Set daylight_control to 0 or 1",
                    )
                )

            threshold = "stebbs.threshold_lighting_illuminance"
            if (
                context.needs(f"sites[{site.index}].properties.{threshold}")
                and _parameter(site, *threshold.split(".")) is None
            ):
                results.append(
                    ValidationResult(
                        status="ERROR",
                        category="MODEL_OPTIONS",
                        code=absent_field_code(threshold),
                        parameter=threshold,
                        site_index=site.index,
                        site_gridid=site_gridid,
                        message=checks.MISSING_ILLUMINANCE,
                        suggested_value="Provide a value for threshold_lighting_illuminance in stebbs.",
                    )
                )

    return results


@RulesRegistry.add_rule(
    "internal_shading",
    title="Internal window shading",
    category="MODEL_OPTIONS",
    blocking_class="invariant",
    reads=("sites.*.gridiv", "model.physics.stebbs.enabled"),
    judges_alone=property_paths(
        "stebbs.{internal_shading,radiation_threshold_shading,"
        "reduction_factor_shading,temperature_threshold_shading}",
    ),
    waits_for=field_paths(
        "model.physics.stebbs.enabled", "sites.*.properties.stebbs.internal_shading"
    ),
    depends_on=("option_dependencies",),
    read_when_paths=("sites.*.properties.stebbs.internal_shading",),
    when_description="STEBBS active",
    level="config_runnable",
    codes=(
        "field.missing",
        "field.needed_by_scheme",
        "value.not_allowed",
        "value.not_finite",
        "value.out_of_range",
        "value.wrong_type",
    ),
)
def check_internal_shading(context):
    """Validate the STEBBS internal window-shading controls.

    Applies when STEBBS is active. When set,
    ``internal_shading`` must be 0, 1 or 2, and the shading inputs the
    selected mode needs (``reduction_factor_shading``,
    ``temperature_threshold_shading`` and ``radiation_threshold_shading``)
    must be set and within bounds, checked with the same invariant the data
    model applies.
    An unset mode is not reported by this rule.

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
    view = getattr(context, "view", None) or TypedConfigView.from_mapping(
        context.yaml_data
    )
    results = []

    if view.physics.stebbs_method not in (1, 2):
        return results

    for site in view.sites:
        stebbs = _section(site, "stebbs")
        if stebbs is None:
            continue
        shading_mode = classify_entry(stebbs.get("internal_shading", 0)).for_kernel()
        values = {
            field_name: read_field(stebbs, field_name, Kind.FLOAT).for_kernel()
            for field_name in (
                "reduction_factor_shading",
                "temperature_threshold_shading",
                "radiation_threshold_shading",
            )
        }
        violations = check_stebbs_internal_shading(
            shading_mode,
            values,
            present_fields=set(stebbs),
            require_explicit_presence=True,
            site_index=site.index,
            site_gridid=site.gridid,
        )
        results.extend(ValidationResult.from_violation(v) for v in violations)

    return results


@RulesRegistry.add_rule(
    "stebbs_props",
    title="Hot water flow profile",
    category="MODEL_OPTIONS",
    blocking_class="invariant",
    reads=("sites.*.gridiv", "model.physics.stebbs.enabled"),
    judges_alone=property_paths("stebbs.profile_flow_hot_water.<day>"),
    waits_for=("model.physics.stebbs.enabled",),
    depends_on=("option_dependencies",),
    read_when_paths=("sites.*.properties.stebbs.profile_flow_hot_water",),
    when_description="STEBBS active",
    level="config_runnable",
    codes=("value.not_finite", "value.out_of_range", "value.wrong_type"),
)
def check_stebbs_properties(context):
    """Validate the STEBBS hot-water flow profile.

    Applies when STEBBS is active. Every step of ``profile_flow_hot_water`` in
    the ``working_day`` and ``holiday`` profiles must be a number from 0 to 1:
    the share of ``rate_flow_hot_water`` that flows during that step. Null and
    missing steps are left to ``stebbs_ten_minute_profiles_complete``.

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
    view = getattr(context, "view", None) or TypedConfigView.from_mapping(
        context.yaml_data
    )
    results = []

    if view.physics.stebbs_method in (1, 2):
        for site in view.sites:
            profile = ten_minute_profile(site, "stebbs", "profile_flow_hot_water")
            if model_mapping(profile) is None:
                continue
            for daytype in ("working_day", "holiday"):
                steps = model_mapping(profile.get(daytype)) or {}
                refused = {}
                for step in steps:
                    value = read_field(
                        steps, step, Kind.FLOAT, renames=False
                    ).for_kernel()
                    if value is None:
                        continue
                    number = checks.finite_float(value)
                    if number is None or not 0 <= number <= 1:
                        refused[step] = value
                if not refused:
                    continue
                first = next(iter(refused))
                path = f"stebbs.profile_flow_hot_water.{daytype}.{first}"
                listed = ", ".join(
                    f"{daytype}.{step}={value}"
                    for step, value in list(refused.items())[:3]
                )
                if (more := len(refused) - 3) > 0:
                    listed += f" and {more} more"
                results.append(
                    ValidationResult(
                        status="ERROR",
                        category="MODEL_OPTIONS",
                        code=scalar_value_code(refused[first], path),
                        parameter=path,
                        site_index=site.index,
                        site_gridid=site.gridid,
                        message=(
                            "profile_flow_hot_water must be from 0 to 1 at every "
                            f"step, got {listed}."
                        ),
                        suggested_value=(
                            "Give the share of rate_flow_hot_water that flows "
                            "during each step, from 0 to 1"
                        ),
                    )
                )

    return results


def _unusual_setpoints(profile, *, heating):
    """Leave key and completeness errors to the two profile rules."""
    outside = []
    for day in ("working_day", "holiday"):
        slots, error = checks.check_ten_minute_keys(profile.get(day), day)
        if error:
            continue
        for key in sorted(slots, key=int):
            value = checks.finite_float(slots[key])
            if value is None:
                continue
            if (heating and value >= 30.0) or (not heating and value <= 15.0):
                outside.append(f"{day}.{key}={value}")
    return outside


#: What to set each setpoint to.
_SETPOINTS = {
    **{
        f"setpoint_temperature_{use}_air": "a valid temperature value"
        for use in ("heating", "cooling")
    },
    **{
        f"profile_setpoint_temperature_{use}_air": (
            "a mapping with working_day and holiday keys, each mapping ten-minute "
            "slices to temperature"
        )
        for use in ("heating", "cooling")
    },
}


def _unusual_message(key, found):
    """Return the message on unusual setpoints of a profile, and what to do."""
    use, extreme, limit, move = (
        ("heating", "high", ">= 30.0 degC", "lower them below")
        if "heating" in key
        else ("cooling", "low", "<= 15.0 degC", "raise them above")
    )
    return (
        f"{key} has unusually {extreme} values {limit} at: {', '.join(found)}. "
        f"Verify these scheduled {use} setpoints are intentional.",
        f"Verify scheduled {use} setpoints {limit} or {move} "
        f"{limit.partition(' ')[2]} if unintentional.",
    )


@RulesRegistry.add_rule(
    "setpoint",
    title="Heating and cooling setpoints",
    category="MODEL_OPTIONS",
    blocking_class="invariant",
    reads=field_paths(
        "sites.*.name",
        "model.physics.stebbs.{enabled,setpoint}",
        "sites.*.properties.building_archetype.max_power_heating_system_air",
        "sites.*.properties.stebbs.max_power_cooling_system_air",
    ),
    judges_alone=property_paths(
        "building_archetype.{profile_setpoint_temperature_cooling_air,"
        "profile_setpoint_temperature_heating_air}",
        "building_archetype.profile_setpoint_temperature_cooling_air.<day>",
        "building_archetype.profile_setpoint_temperature_heating_air.<day>",
        "building_archetype.{setpoint_temperature_cooling_air,"
        "setpoint_temperature_heating_air}",
    ),
    waits_for=field_paths("model.physics.stebbs.{enabled,setpoint}"),
    depends_on=("option_dependencies",),
    read_when_paths=("sites.*.properties.building_archetype.archetype_height",),
    switch_paths=("model.physics.stebbs.setpoint",),
    when_description="STEBBS active",
    level="config_runnable",
    codes=("field.missing", "field.needed_by_scheme"),
    own_codes={
        "stebbs.setpoint_unusual": (
            "STEBBS heating or cooling setpoint lies outside the typical comfort range."
        ),
    },
)
def validate_model_option_setpoint(context) -> List[ValidationResult]:
    """Validate the heating and cooling setpoint configuration.

    Applies when STEBBS is active. The inputs checked
    depend on the STEBBS ``setpoint`` option.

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
    - With ``setpoint: constant`` or ``setpoint: dependent``,
      ``setpoint_temperature_heating_air`` and
      ``setpoint_temperature_cooling_air`` must be set in each site's
      ``building_archetype``, each where the maximum power of its system is
      above zero.
    - With ``setpoint: scheduled``, require heating and cooling profile mappings.
      The profile completeness rule checks their days and slots. Warn
      for finite heating values >= 30.0 degC and cooling values <= 15.0 degC.
    """
    view = context.view
    results = []

    for site in view.sites:
        if _section(site, "building_archetype") is None:
            continue
        for key, wanted in _SETPOINTS.items():
            path = f"building_archetype.{key}"
            if not context.needs(f"sites[{site.index}].properties.{path}"):
                continue
            is_profile = key.startswith("profile_")
            # Omitted and ``{}`` profiles take complete model defaults.
            value = (
                model_mapping(ten_minute_profile(site, "building_archetype", key))
                if is_profile
                else _parameter(site, "building_archetype", key)
            )
            if value is None:
                status, code = "ERROR", absent_field_code(path)
                message = checks.missing_setpoint_message(key)
                suggestion = f"Set {key} to {wanted}."
            elif is_profile and (
                found := _unusual_setpoints(value, heating="heating" in key)
            ):
                status, code = "WARNING", "stebbs.setpoint_unusual"
                message, suggestion = _unusual_message(key, found)
            else:
                continue
            results.append(
                ValidationResult(
                    status=status,
                    category="MODEL_OPTIONS",
                    code=code,
                    parameter=key,
                    path=path,
                    site_gridid=site.name,
                    site_index=site.index,
                    message=message,
                    suggested_value=suggestion,
                )
            )
    return results


_STEBBS_MASTER = "model.physics.stebbs.enabled"
_SURFACES = {
    f"same_{prop}_{facet}": (f"{facet}s", field, f"{attr}_{facet}_external", prop)
    for facet in ("wall", "roof")
    for prop, field, attr in (
        ("albedo", "alb", "reflectivity"),
        ("emissivity", "emis", "emissivity"),
    )
}


def _section(site, name):
    """Use model defaults only for omitted sections."""
    return read_section(site.raw, "properties", name).or_default()


def _active(view):
    return view.physics.stebbs_method in {1, 2}


def _shared(view):
    physics = {"storage_heat": view.physics.code("storage_heat", 1)}
    if physics["storage_heat"] == 5:
        physics["ehc_surface_coupling"] = view.physics.code("ehc_surface_coupling", 1)
    return resolve_stebbs_shared_temp_fields(physics)


_OCCUPANTS = "occupants"


def _parameter(site, section, key):
    """Read scalar defaults without constructing a site or any profile models."""
    from ...core.site import ArchetypeProperties, StebbsProperties  # ruff: ignore[import-outside-top-level]

    schema = StebbsProperties if section == "stebbs" else ArchetypeProperties
    field = schema.model_fields[key]
    # Factory-backed profiles only need a presence marker in the required check.
    default = {} if field.default_factory else field.default
    block = _section(site, section)
    if block is None:
        return None
    if field.default_factory:
        return read_renamed_key(block, key, default=default)
    if key in WAVE1_FIELD_KINDS:
        entry = read_field(block, key, default=default)
    elif key in {"internal_shading", "destination_waste_heat"}:
        entry = classify_entry(read_renamed_key(block, key, default=default))
    else:
        kind = Kind.INT if key in {_OCCUPANTS, "daylight_control"} else Kind.FLOAT
        if key == "temperature_air_indoor_initial":
            kind = Kind.FLOAT_NO_BOOL
        entry = read_field(block, key, kind, default=default)
    return entry.raw if entry.state == "placeholder" else entry.for_kernel()


def _findings(site, parameter, code, errors):
    return [
        ValidationResult(
            status="ERROR",
            category="MODEL_OPTIONS",
            parameter=parameter,
            site_index=site.index,
            site_gridid=site.model_gridiv,
            message=error,
            code=code,
        )
        for error in errors
    ]


def _block_parts(_site, view):
    """Ask for the storage heat option only while the STEBBS switch does not decide."""
    try:
        stebbs_on = view.physics.stebbs_method_int in {1, 2}
    except (TypeError, ValueError):
        stebbs_on = False
    switch = "model.physics.stebbs.enabled"
    yield "site", (switch,) if stebbs_on else (switch, "model.physics.storage_heat")


@RulesRegistry.add_rule(
    "stebbs_blocks_present",
    title="STEBBS blocks present",
    category="MODEL_OPTIONS",
    blocking_class="invariant",
    reads=field_paths(
        "sites.*.{name,gridiv}",
        "model.physics.stebbs.enabled",
        "model.physics.{ehc_surface_coupling,storage_heat}",
    ),
    judges_alone=(
        "sites.*.properties",
        *property_paths(
            "{building_archetype,stebbs}",
            "stebbs.temperature_air_indoor_initial",
        ),
    ),
    waits_for=per_site(_block_parts),
    switch_paths=(
        _STEBBS_MASTER,
        "model.physics.storage_heat",
        "model.physics.ehc_surface_coupling",
    ),
    when=lambda view: _active(view) or bool(_shared(view)),
    when_description="STEBBS active, or implicit EHC reads the initial indoor temperature",
    codes=(
        "field.missing",
        "field.needed_by_scheme",
        "value.not_finite",
        "value.out_of_range",
        "value.wrong_type",
    ),
)
def check_blocks(context):
    """Require a ``stebbs`` and a ``building_archetype`` block at every site.

    When STEBBS is off but the EHC storage heat scheme uses the indoor air
    temperature as its boundary, every site needs a ``stebbs`` block whose
    initial indoor air temperature is a finite number.
    """
    view = context.view
    active = _active(view)
    shared = () if active else sorted(_shared(view))
    results = []
    for site in view.sites:
        if read_section(site.raw, "properties").rejected:
            continue
        values = {key: _parameter(site, "stebbs", key) for key in shared}
        for field, error in checks.check_stebbs_blocks(
            site.model_name,
            enabled=active,
            shared=values,
            stebbs_present=_section(site, "stebbs") is not None,
            archetype_present=_section(site, "building_archetype") is not None,
        ):
            key = field.partition(".")[2]
            code = (
                scalar_value_code(values[key], field)
                if key
                else absent_field_code(field)
            )
            results.extend(_findings(site, "properties", code, [error]))
    return results


_CAPACITY_INPUTS = {
    facet: tuple(
        f"{quantity}_{facet}{layer}"
        for layer, quantities in (
            ("", ("thickness", "density", "specific_heat_capacity")),
            (
                "_outer",
                ("thickness", "conductivity", "density", "specific_heat_capacity"),
            ),
        )
        for quantity in quantities
    )
    for facet in ("wall", "roof")
}


def _capacity_share(site, facet):
    """Return the share of *facet*, or None where one of its values is unusable."""
    values = {
        name: checks.finite_float(_parameter(site, "building_archetype", name))
        for name in _CAPACITY_INPUTS[facet]
    }
    if any(value is None or value <= 0 for value in values.values()):
        return None
    whole, outer = {}, {}
    for name, value in values.items():
        quantity, _, layer = name.partition(f"_{facet}")
        (outer if layer else whole)[quantity] = value
    return checks.stebbs_outer_capacity_share(whole, outer)


@RulesRegistry.add_rule(
    "stebbs_outer_capacity_share",
    title="Heat capacity outside the insulation",
    category="MODEL_OPTIONS",
    blocking_class="invariant",
    reads=field_paths("sites.*.gridiv", "model.physics.stebbs.{capacitance,enabled}"),
    judges_alone=property_paths(
        *(
            f"building_archetype.{name}"
            for names in _CAPACITY_INPUTS.values()
            for name in names
        )
    ),
    waits_for=what_decides(
        property_paths("building_archetype.thickness_{wall,roof}_outer"),
        usable=property_paths(
            *(
                f"building_archetype.{name}"
                for names in _CAPACITY_INPUTS.values()
                for name in names
            )
        ),
    ),
    depends_on=("option_dependencies",),
    read_when_paths=("sites.*.properties.building_archetype",),
    switch_paths=("model.physics.stebbs.capacitance",),
    when=lambda view: _active(view) and _switch(view, "capacitance") == 2,
    when_description="STEBBS on and ``capacitance: parameterise``",
    level="config_runnable",
    own_codes={
        "stebbs.capacity_share_out_of_range": (
            "The share of the heat capacity of a wall or roof outside the insulation, "
            "as the model calculates it, is not between 0 and 1."
        ),
    },
)
def check_outer_capacity_share(context):
    """Refuse a calculated share of heat capacity that is not between 0 and 1.

    With ``capacitance: parameterise``, the model calculates which share of the
    heat capacity of the walls and of the roof lies outside the insulation. Each
    share must lie between 0 and 1.

    Parameters
    ----------
    context : ValidationContext
        Immutable validation context; rules read the configuration through
        ``context.view``.

    Returns
    -------
    list of ValidationResult
        One result per wall or roof (empty when nothing is reported).

    Notes
    -----
    - The model stops with code 102 when a share is 0 or less, or 1 or more. The
      check repeats the formula of the model (``calculate_x1``).
    - A thin outer layer that conducts well, such as 3 mm of aluminium, gives a
      share below 0. A thick outer layer, or a thin concrete wall without
      insulation, gives a share above 1.
    - Another check reports a value that is missing, zero or negative.
    """
    results = []
    for site in context.view.sites:
        if _section(site, "building_archetype") is None:
            continue
        block = f"sites[{site.index}].properties.building_archetype"
        for facet, names in _CAPACITY_INPUTS.items():
            if not context.needs(f"{block}.thickness_{facet}_outer") or any(
                context.is_refused(f"{block}.{name}") for name in names
            ):
                continue
            share = _capacity_share(site, facet)
            if share is None or 0 < share < 1:
                continue
            shown = f"{share:.3g}"
            if float(shown) in {0.0, 1.0}:
                shown = repr(share)
            outer = [name for name in names if name.endswith("_outer")]
            results.append(
                ValidationResult(
                    status="ERROR",
                    category="MODEL_OPTIONS",
                    code="stebbs.capacity_share_out_of_range",
                    parameter=f"building_archetype.{outer[0]}",
                    site_index=site.index,
                    site_gridid=site.gridid,
                    message=(
                        f"With capacitance: parameterise, the calculated share of the "
                        f"heat capacity of the {facet} outside the insulation is "
                        f"{shown}. It must lie between 0 and 1. It follows from "
                        f"{', '.join(outer[:-1])} and {outer[-1]}, and from the "
                        f"thickness, density and specific heat capacity of the whole "
                        f"{facet}."
                    ),
                    suggested_value=(
                        "Set model.physics.stebbs.capacitance to provided, and give "
                        "fraction_heat_capacity_wall_external and "
                        "fraction_heat_capacity_roof_external, each between 0 and 1. "
                        f"Or review the outer layer of the {facet}."
                    ),
                )
            )
    return results


#: The rules ``SUEWSConfig`` asks when it is loaded, exported or run.
STEBBS_MODEL_RULES = (
    "stebbs_blocks_present",
    "stebbs_ten_minute_profiles_complete",
    "stebbs_required_parameters",
    "setpoint",
    "internal_shading",  # ``StebbsProperties`` refuses the same values itself.
    "rcmethod",
    "stebbs_outer_capacity_share",
    "daylight_control",
    "same_surface_property_uniform",
    "archetype_properties",
    "occupants_metabolism",
    "stebbs_props",
)

_OMITTED = object()


def ten_minute_profile(site, section, key):
    """Read a 10-minute profile as the model constructs it.

    An omitted profile and ``{}`` both take the profile class's two complete
    default days (``TenMinuteProfile(**{})``); explicit ``null`` and any
    populated mapping, including a partial one, are returned as written.
    """
    from ...core.site import ArchetypeProperties, StebbsProperties  # ruff: ignore[import-outside-top-level]

    block = _section(site, section)
    if block is None:
        return None
    profile = read_renamed_key(block, key, default=_OMITTED)
    if profile is _OMITTED or (isinstance(profile, Mapping) and not profile):
        schema = StebbsProperties if section == "stebbs" else ArchetypeProperties
        return schema.model_fields[key].default_factory.__init_default_values__()
    return profile


def _profiles(site):
    for section, key in TEN_MINUTE_PROFILE_PATHS:
        profile = ten_minute_profile(site, section, key)
        if model_mapping(profile) is not None:
            yield f"{section}.{key}", profile


def _day_key_findings(site, path, raw):
    _, error = checks.check_ten_minute_keys(raw, f"{site.model_name}: {path}")
    return _findings(site, path, "profile.bad_keys", [error]) if error else []


def _scheduled_setpoints(view):
    """Keep unrelated profile checks active when a selector is unreadable."""
    try:
        return _active(view) and _switch(view, "setpoint") == 2
    except (TypeError, ValueError):  # Includes InvalidFieldValue.
        return False


@RulesRegistry.add_rule(
    "ten_minute_profile_keys",
    title="Ten-minute profile time keys",
    category="MODEL_OPTIONS",
    blocking_class="invariant",
    reads=field_paths(
        "sites.*.{name,gridiv}",
        "model.physics.stebbs.{enabled,setpoint}",
    ),
    judges_alone=property_paths(
        "building_archetype.profile_metabolism.<day>",
        "building_archetype.profile_setpoint_temperature_cooling_air.<day>",
        "building_archetype.profile_setpoint_temperature_heating_air.<day>",
        "stebbs.profile_appliance.<day>",
        "stebbs.profile_flow_hot_water.<day>",
    ),
    waits_for=(),
    codes=("profile.bad_keys",),
)
def check_profile_keys(context):
    """Require unambiguous 10-minute step keys even in inactive profiles."""
    results = []
    scheduled = _scheduled_setpoints(context.view)
    for site in context.view.sites:
        for name, profile in _profiles(site):
            for day in ("working_day", "holiday"):
                raw = profile.get(day)
                if raw is None:
                    continue
                if (
                    scheduled
                    and "profile_setpoint_" in name
                    and not isinstance(raw, Mapping)
                ):
                    continue  # The scheduled profile rule owns malformed days.
                results.extend(_day_key_findings(site, f"{name}.{day}", raw))
    return results


@RulesRegistry.add_rule(
    "stebbs_ten_minute_profiles_complete",
    title="Complete ten-minute profiles",
    category="MODEL_OPTIONS",
    blocking_class="invariant",
    reads=field_paths(
        "sites.*.{name,gridiv}",
        "model.physics.stebbs.{enabled,setpoint}",
    ),
    judges_alone=property_paths(
        "building_archetype.profile_metabolism.<day>",
        "building_archetype.profile_setpoint_temperature_cooling_air.<day>",
        "building_archetype.profile_setpoint_temperature_heating_air.<day>",
        "stebbs.profile_appliance.<day>",
        "stebbs.profile_flow_hot_water.<day>",
    ),
    waits_for=("model.physics.stebbs.enabled",),
    read_when_paths=("sites.*.properties.building_archetype.archetype_height",),
    switch_paths=(_STEBBS_MASTER,),
    when=_active,
    when_description="STEBBS active",
    codes=(
        "field.missing",
        "field.needed_by_scheme",
        "field.unknown",
        "profile.bad_keys",
        "profile.incomplete",
        "scheme.unknown_name",
        "value.invalid",
        "value.not_allowed",
        "value.not_finite",
        "value.out_of_range",
        "value.wrong_type",
    ),
)
def check_profiles(context):
    """Require a finite number for all 144 steps of both days of each profile that is read.

    A supplied non-null profile that is not a mapping (such as ``[]``) is
    reported here once. An explicit ``null`` profile is left to
    ``stebbs_required_parameters``, and any non-mapping scheduled setpoint
    profile to ``setpoint``, so each malformed container gives one finding.
    """
    view = context.view
    scheduled = _scheduled_setpoints(view)
    results = []
    for site in view.sites:
        for section, key in TEN_MINUTE_PROFILE_PATHS:
            name = f"{section}.{key}"
            setpoint_profile = "profile_setpoint_" in name
            if setpoint_profile and not scheduled:
                continue
            profile = ten_minute_profile(site, section, key)
            if profile is None or (setpoint_profile and model_mapping(profile) is None):
                continue
            if isinstance(profile, Mapping) and model_mapping(profile) is None:
                results.extend(
                    _findings(
                        site,
                        name,
                        "profile.incomplete",
                        [
                            f"{site.model_name}: properties.{name} must be an unwrapped mapping"
                        ],
                    )
                )
                continue
            if setpoint_profile:
                for day in ("working_day", "holiday"):
                    raw = profile.get(day)
                    if raw is not None and not isinstance(raw, Mapping):
                        _, error = checks.check_ten_minute_keys(
                            raw, f"{site.model_name}: {name}.{day}"
                        )
                        if error:
                            results.extend(
                                _findings(
                                    site, f"{name}.{day}", "value.wrong_type", [error]
                                )
                            )
            profile_findings = checks.check_active_profile_findings(
                profile, f"{site.model_name}: properties.{name}"
            )
            for subpath, message in profile_findings:
                target = f"{name}.{subpath}" if subpath else name
                code = (
                    absent_field_code(f"sites[0].properties.{target}")
                    if subpath in {"working_day", "holiday"}
                    and subpath not in profile
                    else "profile.incomplete"
                )
                results.extend(_findings(site, target, code, [message]))
    return results


#: The inputs whose absence no other rule reports. ``setpoint``, ``rcmethod``,
#: ``internal_shading`` and ``daylight_control`` report those of their option, and
#: ``stebbs_ten_minute_profiles_complete`` checks the days of a profile.
_REQUIRED_INPUTS = tuple(
    path
    for path in dict.fromkeys(
        path.removesuffix(".working_day").removesuffix(".holiday")
        for path in STEBBS_PARAMETER_PATHS
    )
    if path
    not in property_paths(
        "building_archetype.fraction_heat_capacity_{roof,wall}_external",
        "building_archetype.{,profile_}setpoint_temperature_{cooling,heating}_air",
        "building_archetype.{conductivity,density,specific_heat_capacity,thickness}_"
        "{roof,wall}_outer",
        "stebbs.{radiation_threshold,reduction_factor,temperature_threshold}_shading",
        "stebbs.threshold_lighting_illuminance",
    )
)


#: EHC without STEBBS reads one of them: ``stebbs_blocks_present`` asks for it.
_EHC_ALONE = ("model.physics.storage_heat",)


@RulesRegistry.add_rule(
    "stebbs_required_parameters",
    title="Required STEBBS inputs",
    category="MODEL_OPTIONS",
    blocking_class="invariant",
    reads=field_paths(
        "sites.*.{name,gridiv}",
        "model.physics.stebbs.{capacitance,enabled}",
        "sites.*.properties.building_archetype.ratio_window_to_wall",
    ),
    needs=_REQUIRED_INPUTS,
    # A finding on several inputs is reported at the block that holds them.
    judges_alone=(
        "sites.*.properties",
        *property_paths("{building_archetype,stebbs}"),
    ),
    waits_for=what_decides(_REQUIRED_INPUTS, apart_from=_EHC_ALONE),
    when_description="STEBBS active",
    codes=(
        "field.missing",
        "field.needed_by_scheme",
    ),
)
def check_required_parameters(context):
    """Require every STEBBS and building archetype input that the selected options read.

    A missing setpoint, shading input, outer layer, provided heat capacity
    fraction or lighting threshold is reported by the rule of that option.

    Whether most inputs of the walls and the windows are read depends on
    ``ratio_window_to_wall``. Without a usable ratio they are not asked for. The
    efficiency of a heating or cooling system, and its setpoint, are needed where
    the maximum power of that system is above zero.
    """
    results = []
    for site in context.view.sites:
        missing = []
        for path in _REQUIRED_INPUTS:
            section, key = path.split(".")[-2:]
            if (
                context.needs(
                    path.replace("sites.*", f"sites[{site.index}]"),
                    apart_from=_EHC_ALONE,
                )
                and _section(site, section) is not None
                and _parameter(site, section, key) is None
            ):
                missing.append((section, key))
        if not missing:
            continue
        sections = {section for section, _ in missing}
        names = ", ".join(key for _, key in missing)
        results.extend(
            _findings(
                site,
                sections.pop() if len(sections) == 1 else "properties",
                absent_fields_code(map(".".join, missing)),
                [
                    f"Missing required STEBBS parameters: {names} (required when "
                    "STEBBS is enabled)"
                ],
            )
        )
    return results


@RulesRegistry.add_rule(
    "same_surface_property_uniform",
    title="Uniform wall and roof layers",
    category="MODEL_OPTIONS",
    blocking_class="invariant",
    reads=field_paths(
        "sites.*.{name,gridiv}",
        "model.physics.{net_radiation,storage_heat}",
        "model.physics.stebbs.{enabled,same_albedo_roof,same_albedo_wall,"
        "same_emissivity_roof,same_emissivity_wall}",
        "sites.*.properties.land_cover.bldgs.sfr",
        "sites.*.properties.building_archetype.ratio_window_to_wall",
    ),
    judges_alone=property_paths(
        "building_archetype",
        "vertical_layers.{roofs,walls}",
        "building_archetype.{emissivity_roof_external,emissivity_wall_external,"
        "reflectivity_roof_external,reflectivity_wall_external}",
        "vertical_layers.roofs.*.{alb,emis}",
        "vertical_layers.walls.*.{alb,emis}",
    ),
    judges_together=property_paths(
        "building_archetype.{emissivity_roof_external,emissivity_wall_external,"
        "reflectivity_roof_external,reflectivity_wall_external}",
        "vertical_layers.roofs.*.{alb,emis}",
        "vertical_layers.walls.*.{alb,emis}",
    ),
    waits_for=(
        "model.physics.stebbs.enabled",
        *property_paths(
            "building_archetype.{emissivity,reflectivity}_roof_external",
            "building_archetype.{emissivity,reflectivity}_wall_external",
            "vertical_layers.{roofs,walls}.*.{alb,emis}",
        ),
    ),
    read_when_paths=("sites.*.properties.building_archetype.archetype_height",),
    switch_paths=(
        _STEBBS_MASTER,
        *(f"model.physics.stebbs.{key}" for key in _SURFACES),
    ),
    when=lambda view: (
        _active(view) and any(_switch(view, key) == 1 for key in _SURFACES)
    ),
    when_description="STEBBS active and a same-surface switch enabled",
    codes=(
        "field.missing",
        "field.needed_by_scheme",
        "value.not_finite",
        "value.out_of_range",
        "value.wrong_type",
    ),
    own_codes={
        "building.same_value_archetype_differs": (
            "Building archetype facet property differs from the uniform vertical layer "
            "value while same-value mode is enabled."
        ),
        "building.same_value_layers_differ": (
            "Vertical layer wall or roof properties are not uniform across layers "
            "while same-value mode is enabled."
        ),
        "building.same_value_no_layers": (
            "Same-value facade uniformity check cannot run because no vertical layers "
            "with valid property values are configured."
        ),
    },
)
def check_uniform_surfaces(context):
    """Require the same albedo or emissivity in all wall or roof layers and the archetype.

    For each ``same_albedo_*`` or ``same_emissivity_*`` switch that is on, there
    are layers, and all that have a value have the same one, which equals the
    external reflectivity or emissivity of the wall or roof in the building
    archetype. A missing archetype value that the run needs is left to
    ``stebbs_required_parameters``. ``layer_inputs_present`` asks for a value, or a
    list of layers, that is missing and that the run needs.
    """
    view = context.view
    results = []
    for key, (layers, field, attr, prop) in _SURFACES.items():
        if _switch(view, key) != 1:
            continue
        for site in view.sites:
            if read_section(site.raw, "properties").rejected:
                continue
            values = site.facet_layer_raw_values(layers, field)
            if values is None and context.needs(
                f"sites[{site.index}].properties.vertical_layers.{layers}"
            ):
                continue
            violations = checks.check_same_surface_property(
                values,
                _parameter(site, "building_archetype", attr),
                site_name=site.model_name,
                layers_attr=layers,
                layer_field=field,
                archetype_attr=attr,
                param_name=key,
                property_name=prop,
                archetype_present=_section(site, "building_archetype") is not None,
                tol=checks.STEBBS_SURFACE_TOL,
            )
            archetype_path = f"building_archetype.{attr}"
            needed = context.needs(f"sites[{site.index}].properties.{archetype_path}")
            for violation in violations:
                if (
                    needed
                    and violation.parameter == archetype_path
                    and _parameter(site, "building_archetype", attr) is None
                ):
                    continue  # ``stebbs_required_parameters`` names it.
                result = ValidationResult.from_violation(violation)
                result.site_index = site.index
                result.site_gridid = site.model_gridiv
                results.append(result)
    return results
