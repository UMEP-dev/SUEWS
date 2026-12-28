"""Shared land-cover and soil-observation kernels for SUEWS validation.

Each check here is pure: it takes unwrapped primitives (numbers, strings,
plain mappings) and returns finding text or :class:`InvariantViolation`
records. The rule catalogue (``validation.catalogue.land_cover_rules``) and
the checks that ``SUEWSConfig`` still makes itself call these kernels, so the
loaded model and the document-level rules decide with one implementation and
report the same text.

Design constraints
------------------
- No imports from ``supy.data_model.core`` (the core models import this
  module).
- Callers unwrap ``RefValue`` / ``{"value": ...}`` wrappers first; the
  kernels only coerce numbers.
"""

from __future__ import annotations

from collections.abc import Mapping, Sequence
from dataclasses import dataclass
import math
import numbers
from typing import Any

import numpy as np

from ..read_conditions import absent_field_code
from ..required_fields import WATER_DISTRIBUTION_REQUIRED
from .hard_invariants import (
    InvariantViolation,
    finite_float,
    initial_soilstore_condition,
)
from .site_kernels import scalar_value_code

DECIDUOUS_POROSITY_MIN = 0.1
DECIDUOUS_POROSITY_MAX = 0.9

#: Non-water land-cover surfaces, in model order.
NON_WATER_SURFACE_NAMES: tuple[str, ...] = (
    "paved",
    "bldgs",
    "evetr",
    "dectr",
    "grass",
    "bsoil",
)

#: Vegetated surfaces with their plain-language descriptions.
VEGETATED_SURFACES: tuple[tuple[str, str], ...] = (
    ("evetr", "evergreen trees"),
    ("dectr", "deciduous trees"),
    ("grass", "grass"),
)

#: Every ``WaterDistribution`` destination, in model field order.
WATER_DISTRIBUTION_FIELDS: tuple[str, ...] = (
    "to_paved",
    "to_bldgs",
    "to_dectr",
    "to_evetr",
    "to_grass",
    "to_bsoil",
    "to_water",
    "to_runoff",
    "to_soilstore",
)

#: Surfaces in the order ``SUEWSConfig`` checks their water distribution.
WATER_DISTRIBUTION_SURFACE_ORDER: tuple[str, ...] = (
    "paved",
    "bldgs",
    "dectr",
    "evetr",
    "grass",
    "bsoil",
    "water",
)

#: Initial ``soilstore`` (mm) below which a soil store starts dry.
SOILSTORE_DRY_START_THRESHOLD_MM: float = 10.0


def is_finite_number(value: Any) -> bool:
    """Return True for a finite non-boolean real scalar."""
    if isinstance(value, (bool, np.bool_)):
        return False
    if not isinstance(value, (int, float, np.number)):
        return False
    return finite_float(value) is not None


def format_site_label(name: Any, gridiv: Any, site_index: int) -> str:
    """Return ``sites[i] (name, gridiv=g)`` as ``SUEWSConfig`` formats it."""
    label_parts: list[str] = []
    if name is not None and str(name).strip():
        label_parts.append(str(name).strip())
    if gridiv is not None and not isinstance(gridiv, (bool, np.bool_)):
        label_parts.append(f"gridiv={gridiv}")
    return (
        f"sites[{site_index}] ({', '.join(label_parts)})"
        if label_parts
        else f"sites[{site_index}]"
    )


# ---------------------------------------------------------------------------
# Vegetation albedo and deciduous porosity ranges
# ---------------------------------------------------------------------------


def initial_vegetation_albedo(
    *,
    surface: str,
    lai_id: float,
    lai_min: float,
    lai_max: float,
    alb_min: float,
    alb_max: float,
) -> float:
    """Return the starting albedo the model derives from the initial LAI.

    Tree albedo rises from ``alb_min`` to ``alb_max`` as LAI goes from
    ``lai_min`` to ``lai_max``; grass albedo falls instead.
    """
    lai_range = lai_max - lai_min
    ratio = 0.0
    if lai_range > 0:
        ratio = min(max((lai_id - lai_min) / lai_range, 0.0), 1.0)
    alb_range = alb_max - alb_min
    albedo = (
        alb_max - alb_range * ratio
        if surface == "grass"
        else alb_min + alb_range * ratio
    )
    # Rounding can step outside: 1.0 - (1.0 - 0.46) is a little below 0.46.
    return min(max(albedo, alb_min), alb_max)


def highest_vegetation_albedo(
    start: float,
    lai_min: float | None,
    lai_max: float | None,
    alb_min: float | None,
    alb_max: float | None,
) -> str:
    """Name the value that is the highest albedo a vegetated surface reaches.

    The model changes the albedo with the leaf area, only where ``lai_max`` is
    greater than ``lai_min``, and keeps it between ``alb_min`` and ``alb_max``.
    Without usable limits the start counts.
    """
    if None in {lai_min, lai_max, alb_min, alb_max}:
        return "start"
    limit, value = ("alb_max", alb_max) if lai_max > lai_min else ("alb_min", alb_min)
    return limit if value > start else "start"


def area_mean(fractions: Mapping[str, float], values: Mapping[str, float]) -> float:
    """Return the mean of *values*, each weighted with the area fraction it covers."""
    total = sum(fractions.values())
    return sum(fraction * values[name] for name, fraction in fractions.items()) / total


def scaled_albedo(albedo: float, factor: float) -> float:
    """Return the albedo for direct radiation."""
    return albedo * factor


def check_vegetation_albedo_range(
    *,
    site_name: str,
    surface: str,
    description: str,
    alb_min: float | None,
    alb_max: float | None,
    alb_id: float | None,
    strict_initial_state_bounds: bool = True,
    has_area: bool = True,
) -> tuple[list[InvariantViolation], list[str]]:
    """Check one vegetated surface's albedo range and initial albedo.

    ``alb_min`` and ``alb_max`` must lie in [0, 1] with ``alb_min <=
    alb_max``. The initial albedo ``alb_id`` must lie in ``[alb_min,
    alb_max]`` when the range itself is ordered; with
    ``strict_initial_state_bounds`` False that finding is returned as a
    relaxed-bound message instead of a violation.

    With ``has_area`` False the order does not matter and ``alb_id`` need only
    lie in [0, 1]: the model weights the albedo of a surface by its area.

    Returns
    -------
    tuple of (list of InvariantViolation, list of str)
        The violations, and the relaxed-bound messages.
    """
    violations: list[InvariantViolation] = []
    relaxed: list[str] = []
    prefix = f"{site_name} {description}"

    def _add(parameter: str, code: str, message: str) -> None:
        violations.append(
            InvariantViolation(
                code=code,
                category="LAND_COVER",
                parameter=f"{surface}.{parameter}",
                message=message,
                suggested_value=("Set alb_min <= alb_id <= alb_max, all within [0, 1]"),
            )
        )

    if alb_min is not None and not (is_finite_number(alb_min) and 0 <= alb_min <= 1):
        _add(
            "alb_min",
            scalar_value_code(alb_min, f"{surface}.alb_min"),
            f"{prefix}: alb_min ({alb_min}) must be in range [0, 1]",
        )
    if alb_max is not None and not (is_finite_number(alb_max) and 0 <= alb_max <= 1):
        _add(
            "alb_max",
            scalar_value_code(alb_max, f"{surface}.alb_max"),
            f"{prefix}: alb_max ({alb_max}) must be in range [0, 1]",
        )
    if not is_finite_number(alb_min) or not is_finite_number(alb_max):
        return violations, relaxed
    if not has_area:
        low, high, limits = 0, 1, "[0, 1]"
    elif alb_min > alb_max:
        _add(
            "alb_min",
            "value.wrong_order",
            f"{prefix}: alb_min ({alb_min}) must be less than or equal to "
            f"alb_max ({alb_max})",
        )
        return violations, relaxed
    else:
        low, high = alb_min, alb_max
        limits = f"[alb_min, alb_max] ([{alb_min}, {alb_max}] provided)"
    if alb_id is not None and not (is_finite_number(alb_id) and low <= alb_id <= high):
        msg = f"{prefix}: alb_id ({alb_id}) must be in range {limits}"
        if strict_initial_state_bounds:
            violations.append(
                InvariantViolation(
                    code=scalar_value_code(alb_id, f"initial_states.{surface}.alb_id"),
                    category="INITIAL_STATES",
                    parameter=f"initial_states.{surface}.alb_id",
                    message=msg,
                    suggested_value=(
                        f"Set initial_states.{surface}.alb_id within "
                        f"[{low}, {high}]"
                    ),
                )
            )
        else:
            relaxed.append(msg)
    return violations, relaxed


def check_deciduous_porosity_range(
    *,
    site_name: str,
    pormin: float | None,
    pormax: float | None,
) -> list[InvariantViolation]:
    """Check deciduous porosity bounds and ``pormin_dec < pormax_dec``."""
    violations: list[InvariantViolation] = []
    prefix = f"{site_name} deciduous trees"

    def _add(parameter: str, code: str, message: str) -> None:
        violations.append(
            InvariantViolation(
                code=code,
                category="LAND_COVER",
                parameter=f"dectr.{parameter}",
                message=message,
                suggested_value=(
                    "Set 0.1 <= porosity_min_deciduous < porosity_max_deciduous <= 0.9"
                ),
            )
        )

    if pormin is not None and not (
        is_finite_number(pormin)
        and DECIDUOUS_POROSITY_MIN <= pormin <= DECIDUOUS_POROSITY_MAX
    ):
        _add(
            "porosity_min_deciduous",
            scalar_value_code(pormin, "dectr.porosity_min_deciduous"),
            f"{prefix}: pormin_dec ({pormin}) must be in range [0.1, 0.9]",
        )
    if pormax is not None and not (
        is_finite_number(pormax)
        and DECIDUOUS_POROSITY_MIN <= pormax <= DECIDUOUS_POROSITY_MAX
    ):
        _add(
            "porosity_max_deciduous",
            scalar_value_code(pormax, "dectr.porosity_max_deciduous"),
            f"{prefix}: pormax_dec ({pormax}) must be in range [0.1, 0.9]",
        )
    if is_finite_number(pormin) and is_finite_number(pormax) and pormin >= pormax:
        _add(
            "porosity_min_deciduous",
            "value.wrong_order",
            f"{prefix}: pormin_dec ({pormin}) must be less than pormax_dec ({pormax})",
        )
    return violations


# ---------------------------------------------------------------------------
# Water distribution routing
# ---------------------------------------------------------------------------


def water_fraction_error(field: str, surface: str, raw: Any) -> str | None:
    """Return the error for a supplied fraction outside finite [0, 1], else None."""
    if isinstance(raw, (bool, np.bool_)) or not isinstance(raw, numbers.Real):
        bad = True
    else:
        numeric = finite_float(raw)
        bad = numeric is None or not 0.0 <= numeric <= 1.0
    if not bad:
        return None
    return (
        f"Invalid water distribution value for {field} on {surface}: expected "
        f"a finite fraction in [0, 1], got {raw!r}"
    )


def is_normalisable_zero(raw: Any) -> bool:
    """Return True for an explicit finite numeric zero (not a boolean)."""
    return isinstance(raw, numbers.Real) and is_finite_number(raw) and not raw


def check_water_distribution_values(
    surface: str,
    values: Mapping[str, Any],
    *,
    require_complete: bool,
    accept_zero_disallowed: bool = False,
) -> str | None:
    """Return the first water-distribution defect of a non-water surface.

    Parameters
    ----------
    surface : str
        Land-cover key owning the block (not ``water``).
    values : Mapping
        Unwrapped destination values keyed by ``to_*`` field; a missing key
        is treated as absent.
    require_complete : bool
        True for an active surface (``sfr > 0``): every owning destination
        must be present and the destinations must sum to 1.0.
    accept_zero_disallowed : bool
        True when the input is read before load, where an explicit zero in
        an inapplicable destination is normalised to absent.

    Returns
    -------
    str or None
        The first defect, in the order the model raises them.
    """
    if surface == "water":
        return "Water surface should not have water distribution"
    error = _disallowed_destination_error(surface, values, accept_zero_disallowed)
    if error is not None:
        return error
    error, fractions, missing = _required_destination_values(surface, values)
    if error is not None:
        return error
    return _completeness_error(surface, sum(fractions), missing, require_complete)


def _disallowed_destination_error(
    surface: str, values: Mapping[str, Any], accept_zero_disallowed: bool
) -> str | None:
    """Return the first supplied destination the surface may not route to."""
    required_set = set(WATER_DISTRIBUTION_REQUIRED[surface])
    for field in WATER_DISTRIBUTION_FIELDS:
        raw = values.get(field)
        if field in required_set or raw is None:
            continue
        if accept_zero_disallowed and is_normalisable_zero(raw):
            continue
        return (
            f"Disallowed water distribution field {field} for {surface} "
            f"(got {raw}); omit it or set it to null"
        )
    return None


def _required_destination_values(
    surface: str, values: Mapping[str, Any]
) -> tuple[str | None, list[float], list[str]]:
    """Return ``(first invalid-value error, supplied fractions, missing fields)``."""
    fractions: list[float] = []
    missing: list[str] = []
    for field in WATER_DISTRIBUTION_REQUIRED[surface]:
        raw = values.get(field)
        if raw is None:
            missing.append(field)
            continue
        error = water_fraction_error(field, surface, raw)
        if error is not None:
            return error, fractions, missing
        fractions.append(float(raw))
    return None, fractions, missing


def _completeness_error(
    surface: str, total: float, missing: list[str], require_complete: bool
) -> str | None:
    """Return the sum or missing-field defect of the owning destinations."""
    sum_error = f"Water distribution sum must be 1.0, got {total}"
    if not require_complete:
        return sum_error if total > 1.0 + 1e-5 else None
    if missing:
        noun = "field" if len(missing) == 1 else "fields"
        return f"Missing required {noun} {', '.join(missing)} for {surface}"
    if not math.isclose(total, 1.0, rel_tol=1e-5):
        return sum_error
    return None


def check_surface_water_distribution(
    surface: str,
    waterdist: Mapping[str, Any] | None,
    *,
    active: bool,
    accept_zero_disallowed: bool = False,
) -> str | None:
    """Return the water-distribution defect of one land-cover surface, or None.

    ``waterdist`` is None when the surface carries no block.
    """
    if surface == "water":
        if waterdist is not None:
            return "Water surface should not have water distribution"
        return None
    if waterdist is None:
        if active:
            return f"Water distribution required for {surface}"
        return None
    return check_water_distribution_values(
        surface,
        waterdist,
        require_complete=active,
        accept_zero_disallowed=accept_zero_disallowed,
    )


def format_water_distribution_error(site_label: str, surface: str, detail: str) -> str:
    """Return the per-surface finding text ``SUEWSConfig`` raises."""
    return f"{site_label}: Invalid surface configuration for {surface}: {detail}"


# ---------------------------------------------------------------------------
# Soil depth, vegetation LAI and drainage on active surfaces
# ---------------------------------------------------------------------------


def _is_active_fraction(sfr: float | None) -> bool:
    return is_finite_number(sfr) and sfr > 0.0


def check_zero_soil_depth(
    *,
    site_label: str,
    site_index: int,
    surface: str,
    sfr: float | None,
    capacity: float | None,
    depth: float | None,
) -> dict[str, str] | None:
    """Return the issue for ``soil_depth == 0`` under a positive capacity, or None.

    Applies to an active (``sfr > 0``) non-water surface whose
    ``soil_store_capacity`` is positive.
    """
    if not _is_active_fraction(sfr):
        return None
    if not is_finite_number(capacity) or capacity <= 0.0:
        return None
    if depth is None or depth != 0:
        return None
    return {
        "error_text": (
            f"{site_label}, "
            f"properties.land_cover.{surface}.soil_depth "
            f"must not be 0 when {surface}.sfr={sfr:g} > 0 "
            f"and soil_store_capacity={capacity:g} > 0; supply a "
            "positive soil_depth (in mm) or set "
            "soil_store_capacity to 0"
        ),
        "code": "land_cover.soil_depth_zero",
        "path": f"sites[{site_index}]/properties/land_cover/{surface}",
        "param": "soil_depth",
        "message": (
            f"Soil depth cannot be 0 on active {surface} surface "
            f"with positive soil_store_capacity ({capacity:g})"
        ),
        "fix": (
            "Supply a positive soil_depth in millimetres beneath this "
            "surface, or set soil_store_capacity to 0"
        ),
    }


def check_active_veg_lai_max(
    *,
    site_label: str,
    site_index: int,
    surface: str,
    sfr: float | None,
    lai_max: Any,
) -> dict[str, str] | None:
    """Return the issue for a non-positive or non-finite ``lai_max``, or None.

    ``lai_max`` is the unwrapped explicit value; None (omitted or null) is
    left to the missing-parameter checks.
    """
    if not _is_active_fraction(sfr):
        return None
    if lai_max is None:
        return None
    value = finite_float(lai_max)
    if value is not None and value > 0.0:
        return None
    got = f"{value:g}" if value is not None else repr(lai_max)
    return {
        "error_text": (
            f"{site_label}, "
            f"properties.land_cover.{surface}.lai.lai_max "
            f"must be positive (> 0) when {surface}.sfr={sfr:g} > 0 "
            f"(got {got}); supply a positive lai_max "
            f"(in m2 m-2) or set {surface}.sfr to 0 if this "
            "vegetation type is absent"
        ),
        "code": (
            "value.out_of_range"
            if value is not None
            else scalar_value_code(lai_max, f"{surface}.lai.lai_max")
        ),
        "path": f"sites[{site_index}]/properties/land_cover/{surface}/lai",
        "param": "lai_max",
        "message": (
            f"Maximum LAI must be positive (> 0) on active {surface} "
            f"surface (sfr={sfr:g}, got lai_max={got})"
        ),
        "fix": (
            "Supply a positive lai_max (in m2 m-2), or set "
            f"{surface}.sfr to 0 if this vegetation type is absent"
        ),
    }


#: The smallest leaf area (m2 m-2) that a negative LAI exponent is asked of. A tiny
#: number to a negative power is too large to calculate. The limit is chosen for the
#: arithmetic and lies far below real values; no paper is behind it.
LAI_MIN_NEGATIVE_EXPONENT = 0.001


def check_veg_lai_exponents(
    *,
    site_label: str,
    surface: str,
    growth_lai: float | None,
    senescence_lai: float | None,
    lai_min: float | None,
    lai_id: float | None,
) -> list[tuple[str, str]]:
    """Return ``(field, message)`` pairs where LAI is too small for a negative exponent.

    ``calculate_lai`` raises the previous LAI to these exponents, which has no
    finite value at zero and none that can be calculated just above it.
    ``limit_lai`` ends each day with LAI at or above ``lai_min``, so ``lai_min``
    must reach ``LAI_MIN_NEGATIVE_EXPONENT``. The initial ``lai_id`` must too:
    growth or senescence can be under way on the first day, before ``lai_min``
    has lifted it. A negative ``lai_id``, which only a saved state can hold,
    stops the run whatever the exponents are. A None value is left to the
    missing-parameter checks.
    """
    found = []
    if lai_id is not None and lai_id < 0.0:
        found.append((
            "lai_id",
            f"{site_label}, initial_states.{surface}.lai_id ({lai_id:g}) must not be "
            "negative",
        ))
        lai_id = None
    negative = [
        f"{name}={value:g}"
        for name, value in (
            ("growth_lai", growth_lai),
            ("senescence_lai", senescence_lai),
        )
        if value is not None and value < 0.0
    ]
    if not negative:
        return found
    reason = (
        f"must be at least {LAI_MIN_NEGATIVE_EXPONENT:g} m2 m-2 when an LAI exponent "
        f"of an active {surface} surface is negative ({', '.join(negative)})"
    )
    if lai_min is not None and lai_min < LAI_MIN_NEGATIVE_EXPONENT:
        found.append((
            "lai_min",
            f"{site_label}, properties.land_cover.{surface}.lai.lai_min "
            f"({lai_min:g}) {reason}",
        ))
    if lai_id is not None and lai_id < LAI_MIN_NEGATIVE_EXPONENT:
        found.append((
            "lai_id",
            f"{site_label}, initial_states.{surface}.lai_id ({lai_id:g}) {reason}",
        ))
    return found


def _drainage_issue(path: str, field: str, message: str, code: str) -> dict[str, str]:
    return {
        "error_text": f"{path}.{field}: {message}",
        "code": code,
        "path": path.replace(".", "/"),
        "param": field,
        "message": message,
        "fix": (
            "Supply the identified input; no drainage equation or coefficient "
            "is inferred"
        ),
    }


def check_drainage_coefficients(
    *,
    site_index: int,
    surface: str,
    sfr: Any,
    params_absent: bool,
    drain_eq: Any,
    drain_coef_1: Any,
    drain_coef_2: Any,
    for_execution: bool = False,
) -> list[dict[str, str]]:
    """Return drainage issues for one non-water surface.

    An active surface (``sfr > 0``) with a drainage block needs an exact
    32-bit integer ``drain_eq``; with ``drain_eq`` 1, 2 or 3 it also needs
    finite ``drain_coef_1`` and ``drain_coef_2`` (zero allowed). A missing
    block is an issue only for an engine handoff (``for_execution``).
    """
    if not (is_finite_number(sfr) and float(sfr) > 0):
        return []
    path = f"sites[{site_index}].properties.land_cover.{surface}"
    if params_absent:
        if for_execution:
            return [
                _drainage_issue(
                    path,
                    "storage_drain_params",
                    "Missing drainage block for an active non-water surface",
                    absent_field_code(f"{path}.storage_drain_params"),
                )
            ]
        return []
    path += ".storage_drain_params"
    if not (
        isinstance(drain_eq, (int, float))
        and not isinstance(drain_eq, bool)
        and -(2**31) <= drain_eq <= 2**31 - 1
        and drain_eq == int(drain_eq)
    ):
        return [
            _drainage_issue(
                path,
                "drain_eq",
                "Drainage selector must be an exact 32-bit integer",
                scalar_value_code(drain_eq, f"{path}.drain_eq", integer=True),
            )
        ]
    if drain_eq not in {1, 2, 3}:
        return []
    issues = []
    for field, value in (
        ("drain_coef_1", drain_coef_1),
        ("drain_coef_2", drain_coef_2),
    ):
        if (
            isinstance(value, (int, float))
            and not isinstance(value, bool)
            and is_finite_number(value)
        ):
            continue
        issues.append(
            _drainage_issue(
                path,
                field,
                "A finite drainage coefficient is required for an active "
                "non-water surface using drain_eq 1, 2 or 3; explicit zero is allowed",
                scalar_value_code(value, f"{path}.{field}"),
            )
        )
    return issues


# ---------------------------------------------------------------------------
# LAI range summary warnings
# ---------------------------------------------------------------------------


def check_lai_ranges(
    *,
    site_name: str,
    surface: str,
    lai_min: Any,
    lai_max: Any,
) -> list[str]:
    """Return a warning when ``lai_min`` is above ``lai_max``.

    Values that are not finite numbers are not compared.
    """
    messages: list[str] = []
    if is_finite_number(lai_min) and is_finite_number(lai_max) and lai_min > lai_max:
        messages.append(
            f"{site_name} {surface}: lai_min ({lai_min}) must be <= lai_max ({lai_max})"
        )
    return messages


# ---------------------------------------------------------------------------
# Initial soil store against capacity
# ---------------------------------------------------------------------------


def check_initial_soilstore_against_capacity(
    *,
    path: str,
    surface: str,
    sfr: float | None,
    capacity: float | None,
    store: float | None,
    dry_start_mm: float = SOILSTORE_DRY_START_THRESHOLD_MM,
) -> list[str]:
    """Return warnings for an explicit initial ``soilstore`` against capacity.

    For an active non-water surface, warns that the soil starts dry when the
    capacity is positive and the store is below *dry_start_mm*, and that the
    store is inconsistent when the capacity is zero and the store positive.
    """
    condition = initial_soilstore_condition(
        sfr=sfr, capacity=capacity, store=store, dry_start_mm=dry_start_mm
    )
    if condition == "dry":
        return [
            (
                f"{path} = {store:g} mm is below {dry_start_mm:g} mm, so the "
                f"{surface} soil starts dry (soil_store_capacity = {capacity:g} mm). "
                "The supplied value is kept."
            )
        ]
    if condition == "zero_capacity":
        return [
            (
                f"{path} = {store:g} mm exceeds soil_store_capacity = 0 on {surface}; "
                "0 is the only initial soilstore consistent with a zero capacity. "
                "The supplied value is kept."
            )
        ]
    return []


# ---------------------------------------------------------------------------
# Observed soil moisture
# ---------------------------------------------------------------------------


@dataclass(frozen=True)
class SoilObservationSurface:
    """Unwrapped soil-store inputs of one non-water surface."""

    name: str
    sfr: float
    soil_depth: Any
    soil_store_capacity: Any
    soil_field_capacity: Any


@dataclass(frozen=True)
class SoilObservationSite:
    """Unwrapped observed-soil inputs of one site (``present`` False if no block)."""

    present: bool
    layer_depth: Any = None
    layer_top: Any = 0.0
    soil_not_rocks: Any = 1.0
    bulk_density: Any = None
    surfaces: tuple[SoilObservationSurface, ...] = ()


SHARED_SOIL_OBSERVATION_MESSAGE = (
    "Shared forcing requires matching soil-observation bounds and bulk "
    "soil-store capacity; run incompatible grids separately."
)


def _is_positive_number(value: Any) -> bool:
    return value is not None and is_finite_number(value) and float(value) > 0


def _soil_observation_layer_finding(site: SoilObservationSite) -> str | None:
    """Return the first defect of a site's ``soil_observation`` block, or None."""
    if not site.present:
        return "Observed soil moisture requires soil_observation layer bounds"
    top = site.layer_top
    snr = site.soil_not_rocks
    checks = (
        (
            lambda: not _is_positive_number(site.layer_depth),
            "Observed soil moisture requires finite positive soil_observation.layer_depth",
        ),
        (
            lambda: not is_finite_number(top) or float(top) < 0,
            "Observed soil moisture requires finite non-negative soil_observation.layer_top",
        ),
        (
            lambda: abs(float(top)) > 1e-6,
            "Observed soil moisture requires a whole-store layer with layer_top zero",
        ),
        (
            lambda: not is_finite_number(snr) or not (0.0 < float(snr) <= 1.0),
            "Observed soil moisture requires soil_observation.soil_not_rocks in (0, 1]",
        ),
        (
            lambda: (
                site.bulk_density is not None
                and not _is_positive_number(site.bulk_density)
            ),
            "Observed soil moisture requires finite positive soil_observation.bulk_density",
        ),
    )
    return next((message for failed, message in checks if failed()), None)


def _soil_observation_surface_finding(
    surface: SoilObservationSurface, depth: float
) -> str | None:
    """Return the first soil-depth or capacity defect of an active surface."""
    name = surface.name
    d = surface.soil_depth
    if not _is_positive_number(d):
        return f"{name}: observed soil moisture requires finite positive soil_depth"
    if abs(depth - d / 1000.0) > 1e-6:
        return (
            f"Observed soil moisture layer_depth {depth:g} m must match the "
            "soil_depth of every non-water surface with positive fraction: "
            f"{name}.soil_depth is {d:g} mm ({d / 1000.0:g} m). Set "
            f"soil_observation.layer_depth (suews convert --layer-depth) to "
            f"{d / 1000.0:g}, or correct soil_depth."
        )
    if not _is_positive_number(surface.soil_store_capacity):
        return (
            f"{name}: observed soil moisture requires finite positive "
            "soil_store_capacity"
        )
    return None


def _soil_field_capacity_problem(surface: SoilObservationSurface) -> str | None:
    """Describe a ``soil_field_capacity`` that cannot hold the store, or None."""
    d = surface.soil_depth
    c = surface.soil_store_capacity
    fc = surface.soil_field_capacity
    if not _is_positive_number(d) or not _is_positive_number(c):
        return f"{surface.name} needs finite positive soil depth and capacity"
    if (
        fc is not None
        and is_finite_number(fc)
        and 0 < float(fc) <= 1
        and float(fc) * float(d) >= float(c)
    ):
        return None
    # rho_w theta_fc d >= C with d in mm and C in kg m-2 is fc * d >= C.
    scaled = finite_float(c / d * 1e4)
    minimum = math.ceil(scaled) / 1e4 if scaled is not None else math.inf
    if fc is None:
        state = "missing"
    elif is_finite_number(fc):
        state = f"{fc:g}"
    else:
        state = repr(fc)
    return (
        f"{surface.name} ({state}; soil_depth {d:g} mm, soil_store_capacity "
        f"{c:g} kg m-2, needs at least {minimum:g})"
    )


def _soil_observation_site_finding(
    site: SoilObservationSite,
) -> tuple[str | None, tuple[float, float, float, float] | None]:
    """Return ``(first finding, None)`` or ``(None, bulk signature)`` for a site."""
    finding = _soil_observation_layer_finding(site)
    if finding is not None:
        return finding, None
    depth = float(site.layer_depth)
    area = capacity = field_content = 0.0
    fc_problems: list[str] = []
    for surface in site.surfaces:
        if not _is_active_fraction(surface.sfr):
            continue
        finding = _soil_observation_surface_finding(surface, depth)
        if finding is not None:
            return finding, None
        problem = _soil_field_capacity_problem(surface)
        if problem is not None:
            fc_problems.append(problem)
            continue
        area += surface.sfr
        capacity += surface.sfr * surface.soil_store_capacity
        field_content += surface.sfr * surface.soil_field_capacity * surface.soil_depth
    if fc_problems:
        return (
            "Observed soil moisture requires land_cover.<surface>.soil_field_capacity "
            "(volumetric liquid-water content at field capacity, m3 m-3) in (0, 1] on "
            "every non-water surface with positive fraction, such that 1000 kg m-3 x "
            "soil_field_capacity x soil_depth >= soil_store_capacity. Add or correct it "
            "for: " + "; ".join(fc_problems),
            None,
        )
    if area <= 0:
        return "Observed soil moisture requires positive non-water area", None
    signature = (float(site.layer_top), depth, capacity / area, field_content / area)
    if not all(is_finite_number(value) for value in (*signature, area)):
        return "Observed soil moisture requires finite area-weighted capacities", None
    return None, signature


def check_soil_observation(
    sites: Sequence[SoilObservationSite],
) -> list[tuple[int | None, str]]:
    """Check observed soil-moisture inputs across sites (``soil_moisture == 1``).

    Returns
    -------
    list of tuple of (int or None, str)
        ``(site index, finding)`` in model order: the first finding of each
        site, then (only when every site passes) the cross-site finding with
        site index None.
    """
    findings: list[tuple[int | None, str]] = []
    signatures: list[tuple[float, float, float, float]] = []
    for idx, site in enumerate(sites):
        finding, signature = _soil_observation_site_finding(site)
        if finding is not None:
            findings.append((idx, finding))
        elif signature is not None:
            signatures.append(signature)
    if findings:
        return findings
    if signatures and any(
        not np.allclose(signatures[0], item, rtol=0, atol=1e-6)
        for item in signatures[1:]
    ):
        return [(None, SHARED_SOIL_OBSERVATION_MESSAGE)]
    return []
