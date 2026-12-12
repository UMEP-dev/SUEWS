"""Snow checks shared by the document and model adapters for active snow."""

from collections.abc import Iterator, Mapping
from typing import Any

from ...core.type import is_finite_real_number
from ..required_fields import (
    SNOW_ACTIVE_REQUIRED_FIELDS,
    SNOW_OHM_COEFFICIENTS,
    SNOW_OHM_SEASON,
    SNOW_OHM_STORAGE_HEAT_METHODS,
)

STATE_FIELDS = ("snowfrac", "icefrac", "snowpack", "snowwater", "snowdens")


def check_snow_block(
    name: str, *, present: bool, profile: bool, non_water: bool
) -> list[str]:
    """Require a profile only on sites with non-water area."""
    if not present:
        return [f"{name}: Required field 'snow' is missing when snow_use is enabled"]
    if non_water and not profile:
        return [f"{name}: snow.snow_profile_24hr is missing when snow_use is enabled"]
    return []


def check_snow_parameters(name: str, values: Mapping[str, Any]) -> list[str]:
    """Check finite required scalars, ordered capacities and albedos."""
    errors = []
    for field, value in values.items():
        if not is_finite_real_number(value):
            errors.append(
                f"{name}: snow.{field} ({value!r}) must be a finite number when snow_use is enabled"
            )

    def fraction(label, value):
        if is_finite_real_number(value) and not 0 <= value <= 1:
            errors.append(f"{name}: {label} ({value}) must be in range [0, 1]")

    for key, label in (("water_holding_capacity", "crw"), ("snow_albedo", "snowalb")):
        low, high = values[f"{key}_min"], values[f"{key}_max"]
        if is_finite_real_number(low) and is_finite_real_number(high) and low >= high:
            errors.append(
                f"{name}: {label}min ({low}) must be less than {label}max ({high})"
            )
        fraction(f"{label}min", low)
        fraction(f"{label}max", high)
    fraction("narp_emissivity_snow", values["narp_emissivity_snow"])
    reset = values["precipitation_threshold_albedo_reset"]
    if is_finite_real_number(reset) and reset < 0:
        errors.append(
            f"{name}: precipitation_threshold_albedo_reset ({reset}) must be greater than or equal to 0"
        )
    return errors


def check_snow_states(
    name: str, albedo: Any, surfaces: Mapping[str, Mapping[str, Any] | None]
) -> list[str]:
    """Check initial fractions and non-negative stores on all seven surfaces."""
    errors = []
    if not is_finite_real_number(albedo) or not 0 <= albedo <= 1:
        errors.append(
            f"{name}: initial_states.snowalb ({albedo!r}) must be finite and in range [0, 1]"
        )
    for surface, state in surfaces.items():
        if state is None:
            errors.append(
                f"{name}: initial_states.{surface} is missing when snow_use is enabled"
            )
            continue
        for field in STATE_FIELDS:
            value = state[field]
            fraction = field in {"snowfrac", "icefrac"}
            if (
                not is_finite_real_number(value)
                or value < 0
                or (fraction and value > 1)
            ):
                bound = "in range [0, 1]" if fraction else "greater than or equal to 0"
                errors.append(
                    f"{name}: initial_states.{surface}.{field} ({value!r}) must be finite and {bound} when snow_use is enabled"
                )
    return errors


def missing_snow_inputs(
    snow_code: int | None,
    storage_heat: int | None,
    snow: Mapping[str, Any] | None,
    winter_wet: Mapping[str, Any] | None,
    limits: Mapping[str, tuple[float | None, Any]],
) -> Iterator[tuple[str, str, str]]:
    """Yield field, parent path and reason for the engine and critical-null checks."""
    if snow_code == 0:
        return
    if snow is not None:
        for field in SNOW_ACTIVE_REQUIRED_FIELDS:
            if snow.get(field) is None:
                yield f"snow.{field}", "snow", "snow_use is enabled"
        if (
            winter_wet is not None
            and snow_code in {None, 1}
            and (storage_heat is None or storage_heat in SNOW_OHM_STORAGE_HEAT_METHODS)
        ):
            for coef in SNOW_OHM_COEFFICIENTS:
                if winter_wet.get(coef) is None:
                    yield (
                        f"snow.ohm_coef.{SNOW_OHM_SEASON}.{coef}",
                        f"snow/ohm_coef/{SNOW_OHM_SEASON}",
                        f"snow_use is 1 and storage heat method {storage_heat} calls OHM",
                    )
    for surface, (fraction, limit) in limits.items():
        if is_finite_real_number(fraction) and fraction > 0 and limit is None:
            yield (
                f"land_cover.{surface}.snowpack_limit",
                f"land_cover/{surface}",
                f"snow_use is enabled and {surface}.sfr > 0 (omit the field to use its default)",
            )


def missing_input_message(index: int, name: str, field: str, reason: str) -> str:
    """Match the engine diagnostic for a missing active input."""
    return (
        f"sites[{index}] ({name}): {field} (None) must be a finite number when {reason}"
    )
