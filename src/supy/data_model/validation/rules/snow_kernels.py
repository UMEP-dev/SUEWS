"""Checks behind the snow rules of the catalogue."""

from collections.abc import Mapping
from typing import Any

from ...core.type import is_finite_real_number
from ..read_conditions import absent_field_code
from .site_kernels import scalar_value_code

STATE_FIELDS = ("snowfrac", "icefrac", "snowpack", "snowwater", "snowdens")


def check_snow_block(
    name: str, *, present: bool, profile: bool, needed: bool, profile_needed: bool
) -> list[str]:
    """Return what is missing: the block, or the profile in it."""
    if needed and not present:
        return [f"{name}: Required field 'snow' is missing when snow_use is enabled"]
    if present and profile_needed and not profile:
        return [f"{name}: snow.snow_profile_24hr is missing when snow_use is enabled"]
    return []


def check_snow_states(
    name: str, albedo: Any, surfaces: Mapping[str, Mapping[str, Any] | None]
) -> list[tuple[str, str]]:
    """Check initial fractions and non-negative stores on all seven surfaces.

    Each diagnostic is a ``(code, message)`` pair (gh#2870): a missing surface
    block is named by its read condition, and a refused value by
    :func:`~.site_kernels.scalar_value_code` (null, non-finite, mistyped, or a
    finite value outside its range).
    """
    errors = []
    if not is_finite_real_number(albedo) or not 0 <= albedo <= 1:
        errors.append((
            scalar_value_code(albedo, "initial_states.snowalb"),
            f"{name}: initial_states.snowalb ({albedo!r}) must be finite and in range [0, 1]",
        ))
    for surface, state in surfaces.items():
        if state is None:
            errors.append((
                absent_field_code(f"initial_states.{surface}"),
                f"{name}: initial_states.{surface} is missing when snow_use is enabled",
            ))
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
                errors.append((
                    scalar_value_code(value, f"initial_states.{surface}.{field}"),
                    f"{name}: initial_states.{surface}.{field} ({value!r}) must be finite and {bound} when snow_use is enabled",
                ))
    return errors
