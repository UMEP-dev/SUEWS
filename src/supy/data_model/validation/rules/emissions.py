"""Shared checks for emissions inputs and the seven hourly profiles."""

from collections.abc import Mapping
from typing import Any

import numpy as np

from ...core.field_errors import ProfileKeyError
from ...core.profile import (
    CANONICAL_HOUR_KEYS,
    DAY_NIGHT_HOURLY_PROFILE_NAMES,
    normalise_hourly_profile_mapping,
    validate_day_night_values,
)
from ...core.type import is_finite_real_number, is_non_finite_value
from ..read_conditions import absent_field_code
from ..required_fields import (
    BIOGENIC_CO2_REQUIRED,
    BIOGENIC_CO2_REQUIRED_FAMILIES,
    BIOGENIC_RESPIRATION_FIELDS,
    BIOGENIC_RESPIRATION_SFR_MIN,
    BIOGENIC_RESPIRATION_VEG_SUM_MIN,
    CO2_POINT_SOURCE_METHOD_DIGITS,
    CO2_POINT_SOURCE_METHOD_FAMILIES,
    HOURLY_PROFILE_NULL_SLOT_DIGITS,
    LAI_POWER_REQUIRED,
)
from .site_kernels import scalar_value_code

DAYS = ("working_day", "holiday")
PROFILES = {
    "snow": ("snow_profile_24hr",),
    "irrigation": ("wuprofa_24hr", "wuprofm_24hr"),
    "anthropogenic_emissions.heat": ("ahprof_24hr", "popprof_24hr"),
    "anthropogenic_emissions.co2": (
        "profile_traffic_24hr",
        "profile_human_activity_24hr",
    ),
}
FRACTIONS = ("fraction_fossil_fuel_heating", "fraction_fossil_fuel_non_heating")
CO2_FIELDS = {
    "emission_factor_co2_fuel": "CO2 emission factor per unit of fuel energy",
    "fraction_fossil_fuel_heating": "Fraction of heating energy from fossil fuels",
    "fraction_fossil_fuel_non_heating": "Fraction of non-heating energy from fossil fuels",
}


def missing_co2_parameters(site, co2):
    """Return the missing fields counted in the model validation summary."""
    return {
        key: f"{site}: Missing CO2 emission parameters: {key} ({desc})"
        for key, desc in CO2_FIELDS.items()
        if co2.get(key) is None
    }


def emission_errors(site, heat, co2, *, active):
    """Check population and fuel fractions, retaining inactive finiteness checks."""
    errors = {}
    if heat is not None:
        pop = heat.get("popdensnighttime", 10.0)
        if active and (not is_finite_real_number(pop) or pop < 0):
            errors["heat.popdensnighttime"] = f"({pop!r}) must be finite and >= 0"
        elif is_non_finite_value(pop):
            errors["heat.popdensnighttime"] = f"({pop!r}) must be finite"
    if co2 is None:
        if active:
            errors["co2"] = "is required when emissions is not 0 or 7"
    else:
        for key in FRACTIONS:
            val = co2.get(key)
            if (
                active
                and val is not None
                and (not is_finite_real_number(val) or not 0 <= val <= 1)
            ):
                errors[f"co2.{key}"] = f"({val!r}) must be finite and in range [0, 1]"
            elif is_non_finite_value(val):
                errors[f"co2.{key}"] = f"({val!r}) must be finite"
    return {
        key: f"{site}: anthropogenic_emissions.{key} {msg}"
        for key, msg in errors.items()
    }


def emission_error_code(key, heat, co2):
    """Name the problem :func:`emission_errors` reported at *key* (gh#2870).

    *heat* and *co2* are the mappings passed to :func:`emission_errors`, so
    the catalogue rule and the model validator name each problem alike.
    """
    path = f"anthropogenic_emissions.{key}"
    block, _, name = key.partition(".")
    if not name:
        return absent_field_code(path)
    source = heat if block == "heat" else co2
    default = 10.0 if name == "popdensnighttime" else None
    return scalar_value_code((source or {}).get(name, default), path)


def profile_finiteness(profile, label):
    """Report the first non-finite slot in each day, including inactive profiles."""
    errors = []
    for day in DAYS:
        values = profile.get(day) if isinstance(profile, Mapping) else None
        if isinstance(values, Mapping):
            for hour, value in values.items():
                if is_non_finite_value(value):
                    errors.append(f"{label}.{day}.{hour} ({value!r}) must be finite")
                    break
    return errors


def check_hourly_profile(site_name, profile_name, profile, *, active, em_code):
    """Return diagnostics and canonical day mappings without mutating the input.

    Each diagnostic is a ``(code, message)`` pair (gh#2870): an active profile
    that is ``None`` uses :func:`absent_field_code` (``field.needed_by_scheme``);
    a malformed or colliding hour key is ``profile.bad_keys``; any other
    refusal, such as a missing day mapping or hour, is ``profile.incomplete``.
    """
    errors = []
    days = {}
    label = f"{site_name}: {profile_name}"
    missing = "is missing while its owning scheme is active"
    incomplete = "profile.incomplete"
    if profile is None:
        return (
            [(absent_field_code(profile_name), f"{label} {missing}")]
            if active
            else []
        ), days
    if not isinstance(profile, Mapping):
        return (
            [
                (
                    incomplete,
                    f"{label} must be a mapping with 'working_day' and "
                    f"'holiday', got {type(profile).__name__}.",
                )
            ]
            if active
            else []
        ), days

    digits = HOURLY_PROFILE_NULL_SLOT_DIGITS.get(profile_name)
    slots_read = active and (
        digits is None or em_code is None or em_code % 10 in digits
    )
    for day_type in DAYS:
        day = profile.get(day_type)
        if day is None:
            if active:
                errors.append((incomplete, f"{label}.{day_type} {missing}"))
            continue
        if not isinstance(day, Mapping):
            errors.append((
                incomplete,
                f"{label}.{day_type} must be a mapping "
                f"keyed by hours '1'..'24', got {type(day).__name__}.",
            ))
            continue
        try:
            normalised = normalise_hourly_profile_mapping(dict(day))
        except ValueError as exc:
            errors.append((
                exc.code if isinstance(exc, ProfileKeyError) else incomplete,
                f"{label}.{day_type}: {exc}",
            ))
            continue
        days[day_type] = normalised
        if not active and not normalised:
            continue
        prefix = f"properties.{profile_name}.{day_type}"
        non_numeric = [
            f"{prefix}.{hour} ({type(value).__name__})"
            for hour, value in normalised.items()
            if value is not None
            and (
                isinstance(value, (bool, np.bool_))
                or not isinstance(value, (int, float, np.number))
            )
        ]
        if non_numeric:
            errors.append((
                incomplete,
                f"{site_name}: hourly profile slot(s) {', '.join(non_numeric)} must be plain numbers or null",
            ))
            continue
        absent = [int(h) for h in CANONICAL_HOUR_KEYS if h not in normalised]
        if absent:
            errors.append((
                incomplete,
                f"{label}.{day_type} must have all hours from 1 to 24. Issues: missing hours: {absent}",
            ))
        nulls = [f"{prefix}.{h}" for h, v in normalised.items() if v is None]
        if slots_read and nulls:
            errors.append((
                incomplete,
                f"{site_name}: hourly profile slot(s) {', '.join(nulls)} are null while the owning "
                "scheme reads every hour; give a number for each hour",
            ))
    if active and profile_name in DAY_NIGHT_HOURLY_PROFILE_NAMES:
        try:
            validate_day_night_values(days, profile_name)
        except ValueError as exc:
            errors.append((incomplete, f"{site_name}: {exc}"))
    return errors, days


def detailed_emissions(method):
    """Return True when an emissions code uses the detailed traffic branch.

    Mirrors ``emissions_is_packed`` and ``emissions_qf_detailed`` in
    ``suews_ctrl_const.f95``: codes 4-6, 14-16, 24-26, 34-36 and 44-46.
    """
    return isinstance(method, int) and method // 10 in range(5) and method % 10 in {4, 5, 6}


def traffic_basis_error(site, basis):
    """Return the message for a traffic-rate basis the kernel does not handle."""
    if not isinstance(basis, float) or basis in {1.0, 2.0}:
        return None
    return (
        f"{site}: anthropogenic_emissions.co2.type_traffic_rate ({basis:g}) must "
        "be 1 (traffic rate per area) or 2 (traffic rate per capita) when a "
        "detailed emissions method reads it"
    )


def biogenic_family(method):
    """Return the biogenic family of a supported emissions code."""
    if (
        isinstance(method, int)
        and method // 10 in CO2_POINT_SOURCE_METHOD_FAMILIES
        and method % 10 in CO2_POINT_SOURCE_METHOD_DIGITS
    ):
        return method // 10
    return None


def vegetated_issues(
    site_index: int,
    site_name: str,
    surface_name: str,
    surface: Mapping[str, Any],
    *,
    biogenic_family: int | None,
    emissions_method: Any,
    require_lai_power: bool,
    veg_sfr_total: float,
) -> list[dict[str, str]]:
    """Check inputs read on a vegetated surface with positive area."""
    sfr_value = surface["sfr"]
    prefix = f"sites[{site_index}] ({site_name}): land_cover.{surface_name}"
    path = f"sites[{site_index}]/properties/land_cover/{surface_name}"
    issues: list[dict[str, str]] = []

    checks: list[tuple[Any, str, str, tuple[str, str], str]] = []
    respiration_read = (
        is_finite_real_number(sfr_value)
        and float(sfr_value) > BIOGENIC_RESPIRATION_SFR_MIN
        and veg_sfr_total > BIOGENIC_RESPIRATION_VEG_SUM_MIN
    )
    if biogenic_family is not None:
        for field_name, message_fix in BIOGENIC_CO2_REQUIRED.items():
            if field_name in BIOGENIC_RESPIRATION_FIELDS and not respiration_read:
                continue
            if biogenic_family in BIOGENIC_CO2_REQUIRED_FAMILIES[field_name]:
                checks.append((
                    surface,
                    field_name,
                    "",
                    message_fix,
                    f"emissions method {emissions_method}",
                ))
    lai = surface.get("lai")
    if require_lai_power and lai is not None:
        lai_power = lai.get("lai_power") or {}
        for field_name, message_fix in LAI_POWER_REQUIRED.items():
            checks.append((
                lai_power,
                field_name,
                ".lai.lai_power",
                message_fix,
                "modelled LAI",
            ))

    for owner, field_name, sub_path, (message, fix), user in checks:
        if owner.get(field_name) is not None:
            continue
        issues.append({
            "error_text": (
                f"{prefix}{sub_path}.{field_name} is None but {user} uses it "
                f"({surface_name}.sfr={sfr_value} > 0)"
            ),
            "code": absent_field_code(
                f"{path}{sub_path.replace('.', '/')}/{field_name}"
            ),
            "path": path + sub_path.replace(".", "/"),
            "param": field_name,
            "message": message,
            "fix": fix,
        })
    return issues
