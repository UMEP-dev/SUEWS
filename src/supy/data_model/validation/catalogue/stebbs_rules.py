from .rules_core import (
    RulesRegistry,
    ValidationResult,
)
from collections.abc import Mapping
from ..core.yaml_helpers import (
    get_ref_or_bare,
    get_value_safe,
)
from ..rules.hard_invariants import check_stebbs_internal_shading
from ...core.profile import TEN_MINUTE_PROFILE_PATHS
from ...core.type import resolve_stebbs_shared_temp_fields
from ..rules import hard_invariants as checks
from ..rules.typed_view import TypedConfigView, as_float, method_code
from typing import List
import math

def check_archetype_radiation_properties(archetype_data, facet):
    """
    Validate that the sum of reflectivity, absorptivity, and transmissivity for a given facet equals 1.

    This function checks the radiation properties (reflectivity, absorptivity, and transmissivity) of a specified facet
    in the provided archetype data. If any property is missing, validation is skipped. If properties are provided as
    dictionaries (e.g., with a "value" key), their values are extracted. The function returns a ValidationResult indicating
    whether the sum of the three properties equals 1.

    Parameters
    ----------
    archetype_data : dict
        Dictionary containing the radiation properties for different facets.
    facet : str
        The facet name (e.g., "wall", "roof") whose radiation properties are to be validated.

    Returns
    -------
    ValidationResult or None
        Returns a ValidationResult with status "PASS" if the sum is 1, "ERROR" otherwise.
        Returns None if any property is missing.
    """
    # Canonical archetype names; older ``{facet}_reflectivity`` spellings
    # are converted by ``to_current_schema`` before validation (gh#2671).
    keys = tuple(
        f"{prop}_{facet}_external"
        for prop in ("reflectivity", "absorptivity", "transmissivity")
    )
    values = [get_ref_or_bare(archetype_data, key) for key in keys]

    # Skip validation if any radiation property is missing or null
    if any(v is None for v in values):
        return None

    parameter = ", ".join(keys)
    if not all(
        isinstance(v, (int, float)) and not isinstance(v, bool) for v in values
    ):
        return ValidationResult(
            status="ERROR",
            category="Archetype",
            parameter=parameter,
            message=(
                f"Facet {facet} reflectivity, absorptivity and transmissivity must "
                f"be numbers. Current values = {values}"
            ),
        )

    result = ValidationResult(
        status="PASS",
        category="Archetype",
        parameter=parameter,
    )

    radiation_properties_total = sum(values)

    if not math.isclose(radiation_properties_total, 1.0, rel_tol=0.0, abs_tol=1e-6):
        result.status = "ERROR"
        result.message = f"Facet reflectivity, absorptivity and transmissivity must sum to 1. Current total = {radiation_properties_total}"

    return result

@RulesRegistry.add_rule(
    "archetype_properties",
    category="Archetype",
    blocking_class="invariant",
    fix="none",
    reads=("model.physics.stebbs", "sites.*.properties.building_archetype"),
    depends_on=("option_dependencies",),
    read_when_paths=("sites.*.properties.building_archetype",),
    when_description="STEBBS active",
    level="config_runnable",
)
def check_archetype_properties(context):
    """Validate the radiation properties of the building archetype.

    Applies when STEBBS is active. For the wall and the
    roof of each site's ``building_archetype``, the external reflectivity,
    absorptivity and transmissivity must sum to 1.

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
            archetype_props = site.building_archetype
            for facet in ("wall", "roof"):
                result = check_archetype_radiation_properties(
                    archetype_props, facet=facet
                )
                if result is not None:
                    result.site_index = site.index
                    result.site_gridid = site.gridid
                    results.append(result)

    return results


@RulesRegistry.add_rule(
    "occupants_metabolism",
    category="MODEL_OPTIONS",
    blocking_class="invariant",
    fix="none",
    reads=("model.physics.stebbs", "sites.*.properties.building_archetype"),
    depends_on=("option_dependencies",),
    read_when_paths=("sites.*.properties.building_archetype",),
    when_description="STEBBS active",
    level="config_runnable",
)
def check_occupants_metabolism(context):
    """Check that occupancy and the metabolism profile agree.

    Applies when STEBBS is active. When a site's
    ``building_archetype.occupants`` is 0, every entry of
    ``profile_metabolism`` in the ``working_day`` and ``holiday`` profiles
    must be 0 or null; nonzero entries are errors.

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
            building_archetype = site.building_archetype
            occupants = site.exact_scalar(building_archetype, "occupants")
            metabolism_profile = building_archetype.get("profile_metabolism", {})
            if occupants == 0.0 and isinstance(metabolism_profile, Mapping):
                problematic_entries = []
                for daytype in ("working_day", "holiday"):
                    profile = metabolism_profile.get(daytype, {})
                    if isinstance(profile, Mapping):
                        for hour_str, metab_val in profile.items():
                            if metab_val not in (0, 0.0, None):
                                problematic_entries.append(
                                    f"{daytype}.{hour_str}={metab_val}"
                                )
                if problematic_entries:
                    results.append(
                        ValidationResult(
                            status="ERROR",
                            category="MODEL_OPTIONS",
                            parameter="building_archetype.profile_metabolism",
                            site_index=site.index,
                            site_gridid=site.gridid,
                            message=(
                                f"occupants is 0.0 but profile_metabolism has nonzero entries: {', '.join(problematic_entries)} (should all be 0)."
                            ),
                            suggested_value="Set all profile_metabolism entries to 0 if occupants is 0.0",
                        )
                    )
    return results


@RulesRegistry.add_rule(
    "daylight_control",
    category="MODEL_OPTIONS",
    blocking_class="invariant",
    fix="none",
    reads=("model.physics.stebbs", "sites.*.properties.stebbs"),
    depends_on=("option_dependencies",),
    read_when_paths=("sites.*.properties.stebbs.daylight_control",),
    when_description="STEBBS active",
    level="config_runnable",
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
    view = getattr(context, "view", None) or TypedConfigView.from_mapping(
        context.yaml_data
    )
    results = []

    if view.physics.stebbs_method in (1, 2):
        for site in view.sites:
            stebbs = site.stebbs
            site_gridid = site.gridid

            # get_value_safe accepts the legacy `control_daylight` spelling too.
            dc_val = site.scalar(stebbs, "daylight_control")

            if dc_val not in (0, 1, 0.0, 1.0, None):
                results.append(
                    ValidationResult(
                        status="ERROR",
                        category="MODEL_OPTIONS",
                        parameter="stebbs.daylight_control",
                        site_index=site.index,
                        site_gridid=site_gridid,
                        message=f"daylight_control flag must be 0 (off) or 1 (on), got '{dc_val}'.",
                        suggested_value="Set daylight_control to 0 or 1",
                    )
                )

            if dc_val in (1, 1.0):
                lit_val = site.scalar(stebbs, "threshold_lighting_illuminance")
                if lit_val is None:
                    results.append(
                        ValidationResult(
                            status="ERROR",
                            category="MODEL_OPTIONS",
                            parameter="stebbs.threshold_lighting_illuminance",
                            site_index=site.index,
                            site_gridid=site_gridid,
                            message="threshold_lighting_illuminance must be provided when daylight_control is 1.",
                            suggested_value="Provide a value for threshold_lighting_illuminance in stebbs.",
                        )
                    )

    return results


@RulesRegistry.add_rule(
    "internal_shading",
    category="MODEL_OPTIONS",
    blocking_class="invariant",
    fix="none",
    reads=("model.physics.stebbs", "sites.*.properties.stebbs"),
    depends_on=("option_dependencies",),
    read_when_paths=("sites.*.properties.stebbs.internal_shading",),
    when_description="STEBBS active",
    level="config_runnable",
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
        stebbs = site.stebbs
        shading_mode = site.scalar(stebbs, "internal_shading")
        values = {
            field_name: site.scalar(stebbs, field_name)
            for field_name in (
                "reduction_factor_shading",
                "temperature_threshold_shading",
                "radiation_threshold_shading",
            )
        }
        violations = check_stebbs_internal_shading(
            shading_mode,
            values,
            require_explicit_presence=False,
            site_index=site.index,
            site_gridid=site.gridid,
        )
        results.extend(ValidationResult.from_violation(v) for v in violations)

    return results


@RulesRegistry.add_rule(
    "stebbs_props",
    category="MODEL_OPTIONS",
    blocking_class="invariant",
    fix="none",
    reads=("model.physics.stebbs", "sites.*.properties.stebbs"),
    depends_on=("option_dependencies",),
    read_when_paths=("sites.*.properties.stebbs.profile_flow_hot_water",),
    when_description="STEBBS active",
    level="config_runnable",
)
def check_stebbs_properties(context):
    """Validate the STEBBS hot-water flow profile.

    Applies when STEBBS is active. Every entry of
    ``profile_flow_hot_water`` in the ``working_day`` and ``holiday`` profiles
    must be 0 or 1.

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
            stebbs = site.stebbs
            site_gridid = site.gridid
            hwfp_entry = site.scalar(stebbs, "profile_flow_hot_water", {})
            if not isinstance(hwfp_entry, Mapping):
                continue
            for daytype in ("working_day", "holiday"):
                day_profile = hwfp_entry.get(daytype, {})
                if isinstance(day_profile, Mapping):
                    for hour_str, v in day_profile.items():
                        if v not in (0, 1, 0.0, 1.0):
                            results.append(
                                ValidationResult(
                                    status="ERROR",
                                    category="MODEL_OPTIONS",
                                    parameter=f"stebbs.profile_flow_hot_water.{daytype}.{hour_str}",
                                    site_index=site.index,
                                    site_gridid=site_gridid,
                                    message=(
                                        f"profile_flow_hot_water for '{daytype}' hour '{hour_str}' must be 0 or 1, got '{v}'."
                                    ),
                                    suggested_value="Set profile_flow_hot_water to 0 or 1"
                                )
                            )

    return results

@RulesRegistry.add_rule(
    "setpoint",
    category="MODEL_OPTIONS",
    blocking_class="invariant",
    fix="none",
    reads=("model.physics.stebbs", "sites.*.properties.building_archetype"),
    depends_on=("option_dependencies",),
    read_when_paths=("sites.*.properties.building_archetype",),
    switch_paths=("model.physics.stebbs.setpoint",),
    when_description="STEBBS active",
    level="config_runnable",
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
    - With ``setpoint`` 0 or 1, ``setpoint_temperature_heating_air`` and
      ``setpoint_temperature_cooling_air`` must be set in each site's
      ``building_archetype``.
    - With ``setpoint`` 2, every entry of
      ``profile_setpoint_temperature_heating_air`` and
      ``profile_setpoint_temperature_cooling_air`` must be set to a finite
      number for all 144 ten-minute slices of the ``working_day`` and
      ``holiday`` profiles; finite heating values >= 30.0 degC and cooling
      values <= 15.0 degC are reported as warnings.
    """
    view = getattr(context, "view", None) or TypedConfigView.from_mapping(
        context.yaml_data
    )
    results = []

    setpointmethod = view.physics.stebbs_value("setpoint")
    stebbsmethod = view.physics.stebbs_method

    if stebbsmethod not in (1, 2):
        return results

    if setpointmethod == 0 or setpointmethod == 1:
        for site in view.sites:
            site_name = site.name
            building_archetype = site.building_archetype
            heating = site.scalar(building_archetype, "setpoint_temperature_heating_air")
            cooling = site.scalar(building_archetype, "setpoint_temperature_cooling_air")
            if heating is None:
                results.append(
                    ValidationResult(
                        status="ERROR",
                        category="MODEL_OPTIONS",
                        parameter="setpoint_temperature_heating_air",
                        site_gridid=site_name,
                        site_index=None,
                        message="setpoint_temperature_heating_air must be set when setpointmethod == 0 or 1.",
                        suggested_value="Set setpoint_temperature_heating_air to a valid temperature value."
                    )
                )
            if cooling is None:
                results.append(
                    ValidationResult(
                        status="ERROR",
                        category="MODEL_OPTIONS",
                        parameter="setpoint_temperature_cooling_air",
                        site_gridid=site_name,
                        site_index=None,
                        message="setpoint_temperature_cooling_air must be set when setpointmethod == 0 or 1.",
                        suggested_value="Set setpoint_temperature_cooling_air to a valid temperature value."
                    )
                )
    elif setpointmethod == 2:
        for site in view.sites:
            site_idx = site.index
            site_name = site.name
            building_archetype = site.building_archetype
            # rename-aware: resolves the legacy `profile_temperature_air_*_setpoint`
            # spellings in un-normalised (Phase-B-standalone/BC) input.
            # Omitted and ``{}`` profiles take complete model defaults.
            heating_profile = ten_minute_profile(
                site, "building_archetype", "profile_setpoint_temperature_heating_air"
            )
            cooling_profile = ten_minute_profile(
                site, "building_archetype", "profile_setpoint_temperature_cooling_air"
            )

            # Check heating profile
            heating_missing_entries = []
            heating_invalid_entries = []
            heating_out_of_range = []
            if not isinstance(heating_profile, Mapping):
                results.append(
                    ValidationResult(
                        status="ERROR",
                        category="MODEL_OPTIONS",
                        parameter="profile_setpoint_temperature_heating_air",
                        site_gridid=site_name,
                        site_index=site_idx,
                        message="profile_setpoint_temperature_heating_air must be a mapping with daytype keys when setpointmethod == 2.",
                        suggested_value="Set profile_setpoint_temperature_heating_air to a mapping with working_day and holiday keys, each mapping ten-minute slices to temperature.",
                    )
                )
            else:
                for daytype in ("working_day", "holiday"):
                    profile = heating_profile.get(daytype, {})
                    if not isinstance(profile, Mapping):
                        results.append(
                            ValidationResult(
                                status="ERROR",
                                category="MODEL_OPTIONS",
                                parameter=f"profile_setpoint_temperature_heating_air.{daytype}",
                                site_gridid=site_name,
                                site_index=site_idx,
                                message=f"profile_setpoint_temperature_heating_air.{daytype} must be a mapping of ten-minute slice to value.",
                                suggested_value="Set each daytype to a mapping of ten-minute slice (as string) to temperature value.",
                            )
                        )
                    else:
                        # Enforce exactly 144 ten-minute slices per day-type (1-144)
                        expected_slices = {str(i) for i in range(1, 145)}
                        actual_slices = set(profile.keys())
                        missing_slices = expected_slices - actual_slices
                        extra_slices = actual_slices - expected_slices
                        for slice_str in sorted(expected_slices, key=int):
                            temp_val = profile.get(slice_str)
                            if temp_val is None:
                                heating_missing_entries.append(f"{daytype}.{slice_str}")
                            elif isinstance(temp_val, bool):
                                heating_invalid_entries.append(
                                    f"{daytype}.{slice_str}={temp_val}"
                                )
                            else:
                                try:
                                    fval = float(temp_val)
                                except (TypeError, ValueError):
                                    heating_invalid_entries.append(
                                        f"{daytype}.{slice_str}={temp_val}"
                                    )
                                else:
                                    if not math.isfinite(fval):
                                        heating_invalid_entries.append(
                                            f"{daytype}.{slice_str}={temp_val}"
                                        )
                                    elif fval >= 30.0:
                                        heating_out_of_range.append(
                                            f"{daytype}.{slice_str}={temp_val}"
                                        )
                        if missing_slices:
                            results.append(
                                ValidationResult(
                                    status="ERROR",
                                    category="MODEL_OPTIONS",
                                    parameter=f"profile_setpoint_temperature_heating_air.{daytype}",
                                    site_gridid=site_name,
                                    site_index=site_idx,
                                    message=f"profile_setpoint_temperature_heating_air.{daytype} is missing {len(missing_slices)} entries: {', '.join(sorted(missing_slices))}. Must have all 144 entries.",
                                    suggested_value="Define all 144 ten-minutes slice entries in the profile.",
                                )
                            )
                        if extra_slices:
                            results.append(
                                ValidationResult(
                                    status="ERROR",
                                    category="MODEL_OPTIONS",
                                    parameter=f"profile_setpoint_temperature_heating_air.{daytype}",
                                    site_gridid=site_name,
                                    site_index=site_idx,
                                    message=f"profile_setpoint_temperature_heating_air.{daytype} has {len(extra_slices)} unexpected entries: {', '.join(sorted(extra_slices))}. Only entries 1-144 are valid.",
                                    suggested_value="Remove any keys not in the range 1-144.",
                                )
                            )

                if heating_missing_entries:
                    results.append(
                        ValidationResult(
                            status="ERROR",
                            category="MODEL_OPTIONS",
                            parameter="profile_setpoint_temperature_heating_air",
                            site_gridid=site_name,
                            site_index=site_idx,
                            message=f"profile_setpoint_temperature_heating_air has null entries at: {', '.join(heating_missing_entries)}. All entries must be set when setpointmethod == 2.",
                            suggested_value="Set all entries in profile_setpoint_temperature_heating_air to valid temperature values.",
                        )
                    )
                if heating_invalid_entries:
                    results.append(
                        ValidationResult(
                            status="ERROR",
                            category="MODEL_OPTIONS",
                            parameter="profile_setpoint_temperature_heating_air",
                            site_gridid=site_name,
                            site_index=site_idx,
                            message=f"profile_setpoint_temperature_heating_air has non-numeric or non-finite entries at: {', '.join(heating_invalid_entries)}.",
                            suggested_value="Set all entries in profile_setpoint_temperature_heating_air to finite numeric temperatures.",
                        )
                    )
                if heating_out_of_range:
                    results.append(
                        ValidationResult(
                            status="WARNING",
                            category="MODEL_OPTIONS",
                            parameter="profile_setpoint_temperature_heating_air",
                            site_gridid=site_name,
                            site_index=site_idx,
                            message=f"profile_setpoint_temperature_heating_air has unusually high values >= 30.0 degC at: {', '.join(heating_out_of_range)}. Verify these scheduled heating setpoints are intentional.",
                            suggested_value="Verify scheduled heating setpoints >= 30.0 degC or lower them below 30.0 degC if unintentional.",
                        )
                    )

            # Check cooling profile
            cooling_missing_entries = []
            cooling_invalid_entries = []
            cooling_out_of_range = []
            if not isinstance(cooling_profile, Mapping):
                results.append(
                    ValidationResult(
                        status="ERROR",
                        category="MODEL_OPTIONS",
                        parameter="profile_setpoint_temperature_cooling_air",
                        site_gridid=site_name,
                        site_index=site_idx,
                        message="profile_setpoint_temperature_cooling_air must be a mapping with daytype keys when setpointmethod == 2.",
                        suggested_value="Set profile_setpoint_temperature_cooling_air to a mapping with working_day and holiday keys, each mapping ten-minutes slice to temperature.",
                    )
                )
            else:
                for daytype in ("working_day", "holiday"):
                    profile = cooling_profile.get(daytype, {})
                    if not isinstance(profile, Mapping):
                        results.append(
                            ValidationResult(
                                status="ERROR",
                                category="MODEL_OPTIONS",
                                parameter=f"profile_setpoint_temperature_cooling_air.{daytype}",
                                site_gridid=site_name,
                                site_index=site_idx,
                                message=f"profile_setpoint_temperature_cooling_air.{daytype} must be a mapping of ten-minute slice to value.",
                                suggested_value="Set each daytype to a mapping of ten-minute slice (as string) to temperature value.",
                            )
                        )
                    else:
                        # Enforce exactly 144 ten-minute slices per day-type (1-144)
                        expected_slices = {str(i) for i in range(1, 145)}
                        actual_slices = set(profile.keys())
                        missing_slices = expected_slices - actual_slices
                        extra_slices = actual_slices - expected_slices
                        for slice_str in sorted(expected_slices, key=int):
                            temp_val = profile.get(slice_str)
                            if temp_val is None:
                                cooling_missing_entries.append(f"{daytype}.{slice_str}")
                            elif isinstance(temp_val, bool):
                                cooling_invalid_entries.append(
                                    f"{daytype}.{slice_str}={temp_val}"
                                )
                            else:
                                try:
                                    fval = float(temp_val)
                                except (TypeError, ValueError):
                                    cooling_invalid_entries.append(
                                        f"{daytype}.{slice_str}={temp_val}"
                                    )
                                else:
                                    if not math.isfinite(fval):
                                        cooling_invalid_entries.append(
                                            f"{daytype}.{slice_str}={temp_val}"
                                        )
                                    elif fval <= 15.0:
                                        cooling_out_of_range.append(
                                            f"{daytype}.{slice_str}={temp_val}"
                                        )
                        if missing_slices:
                            results.append(
                                ValidationResult(
                                    status="ERROR",
                                    category="MODEL_OPTIONS",
                                    parameter=f"profile_setpoint_temperature_cooling_air.{daytype}",
                                    site_gridid=site_name,
                                    site_index=site_idx,
                                    message=f"profile_setpoint_temperature_cooling_air.{daytype} is missing {len(missing_slices)} entries: {', '.join(sorted(missing_slices))}. Must have all 144 entries.",
                                    suggested_value="Define all 144 ten-minute slice entries in the profile.",
                                )
                            )
                        if extra_slices:
                            results.append(
                                ValidationResult(
                                    status="ERROR",
                                    category="MODEL_OPTIONS",
                                    parameter=f"profile_setpoint_temperature_cooling_air.{daytype}",
                                    site_gridid=site_name,
                                    site_index=site_idx,
                                    message=f"profile_setpoint_temperature_cooling_air.{daytype} has {len(extra_slices)} unexpected entries: {', '.join(sorted(extra_slices))}. Only entries 1-144 are valid.",
                                    suggested_value="Remove any keys not in the range 1-144.",
                                )
                            )

                if cooling_missing_entries:
                    results.append(
                        ValidationResult(
                            status="ERROR",
                            category="MODEL_OPTIONS",
                            parameter="profile_setpoint_temperature_cooling_air",
                            site_gridid=site_name,
                            site_index=site_idx,
                            message=f"profile_setpoint_temperature_cooling_air has null entries at: {', '.join(cooling_missing_entries)}. All entries must be set when setpointmethod == 2.",
                            suggested_value="Set all entries in profile_setpoint_temperature_cooling_air to valid temperature values.",
                        )
                    )
                if cooling_invalid_entries:
                    results.append(
                        ValidationResult(
                            status="ERROR",
                            category="MODEL_OPTIONS",
                            parameter="profile_setpoint_temperature_cooling_air",
                            site_gridid=site_name,
                            site_index=site_idx,
                            message=f"profile_setpoint_temperature_cooling_air has non-numeric or non-finite entries at: {', '.join(cooling_invalid_entries)}.",
                            suggested_value="Set all entries in profile_setpoint_temperature_cooling_air to finite numeric temperatures.",
                        )
                    )
                if cooling_out_of_range:
                    results.append(
                        ValidationResult(
                            status="WARNING",
                            category="MODEL_OPTIONS",
                            parameter="profile_setpoint_temperature_cooling_air",
                            site_gridid=site_name,
                            site_index=site_idx,
                            message=f"profile_setpoint_temperature_cooling_air has unusually low values <= 15.0 degC at: {', '.join(cooling_out_of_range)}. Verify these scheduled cooling setpoints are intentional.",
                            suggested_value="Verify scheduled cooling setpoints <= 15.0 degC or raise them above 15.0 degC if unintentional.",
                        )
                    )
    return results


_STEBBS_MASTER = "model.physics.stebbs.enabled"
_STEBBS_READS = (
    "model.physics.stebbs",
    "sites.*.name",
    "sites.*.gridiv",
    "sites.*.properties.stebbs",
    "sites.*.properties.building_archetype",
)
_SURFACES = {
    f"same_{prop}_{facet}": (f"{facet}s", field, f"{attr}_{facet}_external", prop)
    for facet in ("wall", "roof")
    for prop, field, attr in (
        ("albedo", "alb", "reflectivity"),
        ("emissivity", "emis", "emissivity"),
    )
}


def _active(view):
    return view.physics.stebbs_method in {1, 2}


def _switch(view, key):
    return method_code(view.physics.stebbs_value(key, 0), key)


def _shared(view):
    physics = {"storage_heat": view.physics.code("storage_heat")}
    if physics["storage_heat"] == 5:
        physics["ehc_surface_coupling"] = view.physics.code("ehc_surface_coupling", 1)
    return resolve_stebbs_shared_temp_fields(physics)


def _parameter(site, section, key):
    """Read scalar defaults without constructing a site or any profile models."""
    from ...core.site import ArchetypeProperties, StebbsProperties  # ruff: ignore[import-outside-top-level]

    schema = StebbsProperties if section == "stebbs" else ArchetypeProperties
    field = schema.model_fields[key]
    # Factory-backed profiles only need a presence marker in the required check.
    default = {} if field.default_factory else field.default
    return site.scalar(getattr(site, section), key, default)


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


@RulesRegistry.add_rule(
    "stebbs_blocks_present",
    category="MODEL_OPTIONS",
    blocking_class="experimental_feature",
    reads=(
        *_STEBBS_READS,
        "model.physics.storage_heat",
        "model.physics.ehc_surface_coupling",
    ),
    switch_paths=(
        _STEBBS_MASTER,
        "model.physics.storage_heat",
        "model.physics.ehc_surface_coupling",
    ),
    when=lambda view: _active(view) or bool(_shared(view)),
    when_description="STEBBS active or storage heat consumes shared temperatures",
)
def check_blocks(context):
    """Require both active STEBBS blocks or the temperatures consumed by storage heat."""
    view = context.view
    active = _active(view)
    shared = () if active else sorted(_shared(view))
    results = []
    for site in view.sites:
        errors = checks.check_stebbs_blocks(
            site.model_name,
            enabled=active,
            shared={key: _parameter(site, "stebbs", key) for key in shared},
            stebbs_present=site.properties.get("stebbs", {}) is not None,
            archetype_present=site.properties.get("building_archetype", {}) is not None,
        )
        results.extend(_findings(site, "properties", "STEBBS.BLOCKS", errors))
    return results


_OMITTED = object()


def ten_minute_profile(site, section, key):
    """Read a 10-minute profile as the model constructs it.

    An omitted profile and ``{}`` both take the profile class's two complete
    default days (``TenMinuteProfile(**{})``); explicit ``null`` and any
    populated mapping, including a partial one, are returned as written.
    """
    from ...core.site import ArchetypeProperties, StebbsProperties  # ruff: ignore[import-outside-top-level]

    block = site.building_archetype if section == "building_archetype" else site.stebbs
    profile = site.scalar(block, key, _OMITTED)
    if profile is _OMITTED or (isinstance(profile, Mapping) and not profile):
        schema = StebbsProperties if section == "stebbs" else ArchetypeProperties
        return schema.model_fields[key].default_factory.__init_default_values__()
    return profile


def _profiles(site):
    for section, key in TEN_MINUTE_PROFILE_PATHS:
        profile = ten_minute_profile(site, section, key)
        if isinstance(profile, Mapping):
            yield f"{section}.{key}", profile


@RulesRegistry.add_rule(
    "ten_minute_profile_keys",
    category="MODEL_OPTIONS",
    blocking_class="invariant",
    reads=_STEBBS_READS[1:],
)
def check_profile_keys(context):
    """Require unambiguous 10-minute step keys even in inactive profiles."""
    results = []
    for site in context.view.sites:
        for name, profile in _profiles(site):
            for day in ("working_day", "holiday"):
                if profile.get(day) is None:
                    continue
                path = f"{name}.{day}"
                _, error = checks.check_ten_minute_keys(
                    profile[day], f"{site.model_name}: {path}"
                )
                if error:
                    results.extend(
                        _findings(site, path, "STEBBS.PROFILE_KEYS", [error])
                    )
    return results


@RulesRegistry.add_rule(
    "stebbs_ten_minute_profiles_complete",
    category="MODEL_OPTIONS",
    blocking_class="experimental_feature",
    reads=_STEBBS_READS,
    read_when_paths=("sites.*.properties.building_archetype",),
    switch_paths=(_STEBBS_MASTER, "model.physics.stebbs.setpoint"),
    when=_active,
    when_description="STEBBS active",
)
def check_profiles(context):
    """Require 144 finite values on both days of each consumed profile."""
    view = context.view
    scheduled = _switch(view, "setpoint") == 2
    results = []
    for site in view.sites:
        for name, profile in _profiles(site):
            if "profile_setpoint_" in name and not scheduled:
                continue
            errors = checks.check_active_profile(
                profile, f"{site.model_name}: properties.{name}"
            )
            results.extend(_findings(site, name, "STEBBS.PROFILE_INCOMPLETE", errors))
    return results


@RulesRegistry.add_rule(
    "stebbs_required_parameters",
    category="MODEL_OPTIONS",
    blocking_class="experimental_feature",
    reads=_STEBBS_READS,
    read_when_paths=("sites.*.properties.building_archetype",),
    switch_paths=(
        _STEBBS_MASTER,
        "model.physics.stebbs.capacitance",
        "model.physics.stebbs.setpoint",
    ),
    when=_active,
    when_description="STEBBS active",
)
def check_required_parameters(context):
    """Require consumed STEBBS inputs whose presence no other rule checks."""
    view = context.view
    results = []
    for site in view.sites:
        if any(
            site.properties.get(key, {}) is None
            for key in ("stebbs", "building_archetype")
        ):
            continue
        stebbs = {k: _parameter(site, "stebbs", k) for k in checks.STEBBS_REQUIRED_PARAMS}
        arch = {
            k: _parameter(site, "building_archetype", k) for k in checks.ARCHETYPE_INPUTS
        }
        for key in ("internal_shading", "daylight_control"):
            stebbs[key] = method_code(stebbs[key])
        arch["ratio_window_to_wall"] = as_float(arch["ratio_window_to_wall"])
        errors = checks.check_stebbs_required(
            stebbs,
            arch,
            setpoint=_switch(view, "setpoint"),
            capacitance=_switch(view, "capacitance"),
            include_covered=False,
        )
        results.extend(
            _findings(site, "properties", "STEBBS.REQUIRED_PARAMETERS", errors)
        )
    return results


@RulesRegistry.add_rule(
    "same_surface_property_uniform",
    category="MODEL_OPTIONS",
    blocking_class="experimental_feature",
    reads=(*_STEBBS_READS, "sites.*.properties.vertical_layers"),
    read_when_paths=("sites.*.properties.building_archetype",),
    switch_paths=(
        _STEBBS_MASTER,
        *(f"model.physics.stebbs.{key}" for key in _SURFACES),
    ),
    when=lambda view: (
        _active(view) and any(_switch(view, key) == 1 for key in _SURFACES)
    ),
    when_description="STEBBS active and a same-surface switch enabled",
)
def check_uniform_surfaces(context):
    """Require uniform wall or roof layer values equal to the archetype."""
    from ...core.surface import BuildingLayer, VerticalLayers  # ruff: ignore[import-outside-top-level]

    view = context.view
    results = []
    for key, (layers, field, attr, prop) in _SURFACES.items():
        if _switch(view, key) != 1:
            continue
        for site in view.sites:
            violations = checks.check_same_surface_property(
                site.facet_layer_raw_values(
                    layers,
                    field,
                    BuildingLayer.model_fields[field].default,
                    # An omitted list takes the model's default layers.
                    omitted_layers=len(
                        VerticalLayers.model_fields[layers].default_factory()
                    ),
                ),
                _parameter(site, "building_archetype", attr),
                site_name=site.model_name,
                layers_attr=layers,
                layer_field=field,
                archetype_attr=attr,
                param_name=key,
                property_name=prop,
                archetype_present=site.properties.get("building_archetype", {}) is not None,
                tol=checks.STEBBS_SURFACE_TOL,
            )
            for violation in violations:
                result = ValidationResult.from_violation(violation)
                result.site_index = site.index
                result.site_gridid = site.model_gridiv
                results.append(result)
    return results
