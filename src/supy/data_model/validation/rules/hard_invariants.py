"""Shared Tier-1 hard invariants for SUEWS configuration validation.

Every check in this module is pure and schema/model-agnostic: it operates on
plain unwrapped Python values so both Pydantic data-model validators
(``SUEWSConfig``, ``IrrigationParams``, ``StebbsProperties``) and Phase B
scientific rules share one authoritative decision kernel.

Design constraints
------------------
- No raw ``["value"]`` or ``.get("value")`` unwrapping here; callers unwrap
  values through ``pipeline.document`` or Pydantic attribute access first.
- No top-level imports from ``supy.data_model.core`` or ``pipeline`` so core
  models can import this module without circular import hazards.
"""

from __future__ import annotations

import calendar
from collections.abc import Callable, Mapping, Sequence
from dataclasses import dataclass
import math
from typing import Any, Literal

import numpy as np

from ....constants import C2K
from ..read_conditions import absent_field_code, absent_fields_code
from ..required_fields import (
    BUILDING_PRESENT_SFR_TOL,
    DYOHM_BUILDING_LAYERS_REQUIRED,
    DYOHM_BUILDING_METHODS,
    RSL_VARIABLE_BLDGS_REQUIRED,
    SPARTACUS_BUILDING_STORAGE_METHODS,
    SPARTACUS_OBSERVED_STORAGE_METHOD,
    STEBBS_PARAMETERISED_WALL_BULK_REQUIRED,
    STEBBS_SHADING_REQUIRED_MODES,
    stebbs_shading_requirements,
)
from .site_kernels import scalar_value_code

SPARTACUS_METHODS: frozenset[int] = frozenset({1001, 1002, 1003})
SAME_SURFACE_TOL: float = 1e-9
_IRRIGATION_WEEKDAYS: tuple[str, ...] = (
    "monday",
    "tuesday",
    "wednesday",
    "thursday",
    "friday",
    "saturday",
    "sunday",
)
_WATER_USE_STRING_CODES: dict[str, int] = {
    "modelled": 0,
    "modeled": 0,
    "observed": 1,
}
LAND_COVER_SUM_PASS_TOL: float = 1e-6
LAND_COVER_SUM_AUTO_FIX_TOL: float = 1e-4

# Surface-fraction regime thresholds that auto-normalisation must not cross
# (gh#2667): mirrors ``type.py`` / ``site.py`` (single-precision RSL and water
# bounds), ``physics_rules.py`` (forcing-height lower-multiple boundary), and
# ``config.py`` (building-summary threshold).
_WATER_ACTIVE_THRESHOLD: float = float(np.float32(1e-7))
_BLDG_SUMMARY_THRESHOLD: float = 0.05
_FORCING_HEIGHT_BLDG_THRESHOLD: float = 0.35
_RSL_PAI_LOWER_THRESHOLD: float = float(np.float32(0.1))
_RSL_BLDG_UPPER_THRESHOLD: float = float(np.float32(0.68))


def _is_threshold_safe_sfr_adjustment(
    clean: Mapping[str, float],
    surf: str,
    correction: float,
) -> bool:
    """Return True if shifting *surf* by *correction* crosses no regime boundary."""
    old_val = clean[surf]
    new_val = old_val + correction
    if not (old_val > 0.0 and 0.0 < new_val <= 1.0):
        return False
    if surf == "water" and (
        (old_val > _WATER_ACTIVE_THRESHOLD) != (new_val > _WATER_ACTIVE_THRESHOLD)
    ):
        return False
    if surf == "bldgs":
        if (old_val > _BLDG_SUMMARY_THRESHOLD) != (new_val > _BLDG_SUMMARY_THRESHOLD):
            return False
        if (old_val < _FORCING_HEIGHT_BLDG_THRESHOLD) != (
            new_val < _FORCING_HEIGHT_BLDG_THRESHOLD
        ):
            return False
        if (old_val < _RSL_BLDG_UPPER_THRESHOLD) != (
            new_val < _RSL_BLDG_UPPER_THRESHOLD
        ):
            return False
    if surf in ("bldgs", "evetr", "dectr"):
        old_pai = (
            clean.get("bldgs", 0.0)
            + clean.get("evetr", 0.0)
            + clean.get("dectr", 0.0)
        )
        new_pai = old_pai + correction
        if (old_pai > _RSL_PAI_LOWER_THRESHOLD) != (
            new_pai > _RSL_PAI_LOWER_THRESHOLD
        ):
            return False
    return True

_SHADING_MISSING_SUGGESTIONS: dict[str, str] = {
    "reduction_factor_shading": "Provide a value between 0 and 1",
    "temperature_threshold_shading": "Provide temperature_threshold_shading in degC",
    "radiation_threshold_shading": "Provide radiation_threshold_shading in W m-2",
}

_SHADING_THRESHOLD_SPECS: tuple[tuple[str, float, bool, str], ...] = (
    ("temperature_threshold_shading", -C2K, False, "degC"),
    ("radiation_threshold_shading", 0.0, True, "W m-2"),
)


@dataclass(frozen=True)
class InvariantViolation:
    """One hard-invariant violation produced by the shared validation kernel."""

    code: str
    category: str
    parameter: str
    message: str
    suggested_value: str | None = None
    site_index: int | None = None
    site_gridid: Any = None
    #: The configuration field the violation is about, when ``parameter`` is
    #: a label rather than that field's path.
    path: str | None = None

    @property
    def finding_path(self) -> str:
        """Return the path a finding built from this violation reports."""
        return self.path or self.parameter


def _default_coerce_doy(value: Any, name: str) -> int:
    # Lazy import avoids circular bootstrap with supy.data_model.core.human_activity.
    from ...core.human_activity import coerce_integer_doy_scalar  # noqa: PLC0415

    return coerce_integer_doy_scalar(value, name)


def _is_bool_like(value: Any) -> bool:
    """Return True for Python ``bool`` and NumPy ``bool_`` scalars."""
    return isinstance(value, (bool, np.bool_))


def _is_finite_real_number(value: Any) -> bool:
    if not isinstance(value, (int, float, np.number)) or _is_bool_like(value):
        return False
    return finite_float(value) is not None


def check_spartacus_storage_heat(
    net_radiation_code: int | None,
    storage_heat_code: int | None,
    *,
    bldgs_present: bool,
    bldgs_sfr: float | None = None,
    stebbs_method: int | None = None,
    site_name: str | None = None,
    check_stebbs_for_method_7: bool = False,
) -> list[InvariantViolation]:
    """Validate storage-heat compatibility with SPARTACUS radiation (gh#1834).

    Parameters
    ----------
    net_radiation_code : int or None
        Resolved integer code for ``model.physics.net_radiation``.
    storage_heat_code : int or None
        Resolved integer code for ``model.physics.storage_heat``.
    bldgs_present : bool
        Whether buildings are present (``land_cover.bldgs.sfr > BUILDING_PRESENT_SFR_TOL``).
    bldgs_sfr : float, optional
        Concrete site building surface fraction when checking one site.
    stebbs_method : int, optional
        Composed STEBBS method code (0/1/2), checked when
        ``check_stebbs_for_method_7`` is True.
    site_name : str, optional
        Site label used in ``SUEWSConfig`` per-site error messages. When
        ``None``, emits the model-wide Phase B phrasing.
    check_stebbs_for_method_7 : bool, default False
        When True (``SUEWSConfig`` path), also reject ``storage_heat == 7``
        with buildings present when STEBBS is not enabled. Phase B reports that
        separately in ``validate_storageheatmethod_dependencies``.
    """
    if net_radiation_code not in SPARTACUS_METHODS or storage_heat_code is None:
        return []

    violations: list[InvariantViolation] = []

    if storage_heat_code == SPARTACUS_OBSERVED_STORAGE_METHOD:
        if site_name is not None:
            msg = (
                f"{site_name}: observed storage heat fluxes (storage_heat 0) "
                "are not supported with SPARTACUS; use storage_heat 5 (EHC) "
                "or 7 (STEBBS)"
            )
        else:
            msg = (
                "Observed storage heat fluxes (StorageHeatMethod=0) are "
                "not supported with SPARTACUS."
            )
        violations.append(
            InvariantViolation(
                code="scheme.incompatible",
                category="MODEL_OPTIONS",
                parameter="netradiationmethod-storageheatmethod",
                path="model.physics.storage_heat",
                message=msg,
                suggested_value=(
                    "Set model.physics.storage_heat=7 (STEBBS, with "
                    "model.physics.stebbs.enabled=true) or 5 (EHC)."
                ),
            )
        )
        return violations

    effective_bldgs_present = (
        bldgs_sfr > BUILDING_PRESENT_SFR_TOL if bldgs_sfr is not None else bldgs_present
    )
    if not effective_bldgs_present:
        return violations

    if storage_heat_code not in SPARTACUS_BUILDING_STORAGE_METHODS:
        if site_name is not None:
            sfr_label = (
                f"land_cover.bldgs.sfr={bldgs_sfr}"
                if bldgs_sfr is not None
                else "land_cover.bldgs.sfr > 0"
            )
            msg = (
                f"{site_name}: SPARTACUS with buildings "
                f"({sfr_label}) requires a facet-resolved "
                "storage heat method: storage_heat 7 (STEBBS, with "
                "model.physics.stebbs.enabled=true) or 5 (EHC); got "
                f"storage_heat {storage_heat_code}"
            )
        else:
            msg = (
                f"StorageHeatMethod={storage_heat_code} is not supported "
                "with SPARTACUS when buildings are present "
                "(land_cover.bldgs.sfr > 0 at a site): SPARTACUS needs a "
                "storage heat method that resolves roof and wall facets."
            )
        violations.append(
            InvariantViolation(
                code="scheme.incompatible",
                category="MODEL_OPTIONS",
                parameter="netradiationmethod-storageheatmethod-bldgs",
                path="model.physics.storage_heat",
                message=msg,
                suggested_value=(
                    "Set model.physics.storage_heat=7 (STEBBS, with "
                    "model.physics.stebbs.enabled=true) or 5 (EHC)."
                ),
            )
        )
    elif (
        check_stebbs_for_method_7
        and storage_heat_code == 7
        and stebbs_method not in {1, 2}
    ):
        prefix = f"{site_name}: " if site_name is not None else ""
        violations.append(
            InvariantViolation(
                code="scheme.incompatible",
                category="MODEL_OPTIONS",
                parameter="storageheatmethod-stebbsmethod",
                path="model.physics.stebbs.enabled",
                message=(
                    f"{prefix}SPARTACUS with buildings and storage_heat 7 "
                    "requires STEBBS to be enabled "
                    "(model.physics.stebbs.enabled=true)"
                ),
                suggested_value=(
                    "Set model.physics.stebbs.enabled=true with parameters "
                    "default or provided."
                ),
            )
        )

    return violations


STEBBS_QF_EMISSIONS_METHOD = 7
"""``model.physics.emissions`` code that takes QF from STEBBS QEC (gh#2373)."""


def check_stebbs_qf_coupling(
    emissions_code: int | None,
    storage_heat_code: int | None,
    stebbs_method: int | None,
    net_radiation_code: int | None,
) -> list[InvariantViolation]:
    """Validate the options that STEBBS anthropogenic heat (``emissions == 7``) needs.

    The kernel takes ``QF = sfr_bldg * QEC_bldg_tstepFA`` immediately after the
    STEBBS call in ``SUEWS_cal_Qs``, so method 7 is only meaningful when STEBBS
    supplies storage heat (``storage_heat == 7``), STEBBS is enabled
    (composed ``stebbs_method`` 1 or 2) and SPARTACUS provides facet radiation
    (``net_radiation`` 1001-1003). The Rust bridge and the kernel (fatal code
    120) refuse the same combinations; this kernel lets ``SUEWSConfig`` and
    Phase B report them before a run.

    Parameters
    ----------
    emissions_code : int or None
        Resolved integer code for ``model.physics.emissions``.
    storage_heat_code : int or None
        Resolved integer code for ``model.physics.storage_heat``.
    stebbs_method : int or None
        Composed STEBBS method code (0/1/2).
    net_radiation_code : int or None
        Resolved integer code for ``model.physics.net_radiation``.

    Returns
    -------
    list of InvariantViolation
        One violation per unmet requirement; empty when ``emissions != 7``.
    """
    if emissions_code != STEBBS_QF_EMISSIONS_METHOD:
        return []

    prefix = "emissions=7 (STEBBS anthropogenic heat) requires "
    requirements = (
        (
            storage_heat_code == 7,
            "scheme.incompatible",
            "emissions-storageheatmethod",
            "model.physics.storage_heat",
            "storage_heat=7 so STEBBS supplies building storage heat",
            "Set model.physics.storage_heat=stebbs.",
        ),
        (
            stebbs_method in {1, 2},
            "scheme.incompatible",
            "emissions-stebbsmethod",
            "model.physics.stebbs.enabled",
            "STEBBS to be enabled (model.physics.stebbs.enabled=true)",
            "Set model.physics.stebbs.enabled=true.",
        ),
        (
            net_radiation_code in SPARTACUS_METHODS,
            "scheme.incompatible",
            "emissions-netradiationmethod",
            "model.physics.net_radiation",
            "SPARTACUS-Surface net radiation (1001, 1002 or 1003)",
            "Set model.physics.net_radiation to a SPARTACUS scheme.",
        ),
    )
    return [
        InvariantViolation(
            code=code,
            category="MODEL_OPTIONS",
            parameter=parameter,
            path=path,
            message=prefix + need,
            suggested_value=suggestion,
        )
        for ok, code, parameter, path, need, suggestion in requirements
        if not ok
    ]


def finite_float(raw: Any) -> float | None:
    """Convert a non-boolean scalar to a finite float, including overflow checks."""
    if _is_bool_like(raw):
        return None
    try:
        val = float(raw)
    except (TypeError, ValueError, OverflowError):
        return None
    return val if math.isfinite(val) else None


def check_same_surface_property(
    layer_values: Sequence[Any] | None,
    archetype_value: Any,
    *,
    site_name: str,
    layers_attr: str,
    layer_field: str,
    archetype_attr: str,
    param_name: str,
    property_name: str,
    archetype_present: bool = True,
    tol: float = SAME_SURFACE_TOL,
) -> list[InvariantViolation]:
    """Validate uniformity of a facet surface property across layers and archetype.

    Checks that:
    - ``vertical_layers.<layers_attr>`` is non-empty;
    - every layer provides a numeric ``<layer_field>`` and all layers agree
      within ``tol``;
    - ``properties.building_archetype.<archetype_attr>`` is present, numeric,
      and agrees with the common layer value within ``tol``.
    """
    violations: list[InvariantViolation] = []

    if not layer_values:
        violations.append(
            InvariantViolation(
                code="building.same_value_no_layers",
                category="MODEL_OPTIONS",
                parameter=f"vertical_layers.{layers_attr}",
                message=(
                    f"{site_name}: {param_name}=1, so vertical_layers.{layers_attr} "
                    "must be defined and non-empty"
                ),
            )
        )
        return violations

    vals: list[tuple[int, float]] = []
    for idx, raw in enumerate(layer_values):
        if raw is None:
            violations.append(
                InvariantViolation(
                    code=absent_field_code(
                        f"vertical_layers.{layers_attr}[{idx}].{layer_field}"
                    ),
                    category="MODEL_OPTIONS",
                    parameter=f"vertical_layers.{layers_attr}[{idx}].{layer_field}",
                    message=(
                        f"{site_name}: {param_name}=1, so {layers_attr}[{idx}].{layer_field} "
                        "must be set"
                    ),
                )
            )
            continue
        parsed_val = finite_float(raw)
        if parsed_val is None:
            violations.append(
                InvariantViolation(
                    code=scalar_value_code(
                        raw, f"vertical_layers.{layers_attr}[{idx}].{layer_field}"
                    ),
                    category="MODEL_OPTIONS",
                    parameter=f"vertical_layers.{layers_attr}[{idx}].{layer_field}",
                    message=(
                        f"{site_name}: {param_name}=1 but {layers_attr}[{idx}].{layer_field} "
                        f"({raw!r}) is not a finite number"
                    ),
                )
            )
            continue
        vals.append((idx, parsed_val))

    if not vals:
        violations.append(
            InvariantViolation(
                code="building.same_value_no_layers",
                category="MODEL_OPTIONS",
                parameter=f"vertical_layers.{layers_attr}",
                message=(
                    f"{site_name}: {param_name}=1 but no valid {layers_attr} "
                    f"{property_name} values found"
                ),
            )
        )
        return violations

    first_val = vals[0][1]
    mismatching = [(i, v) for i, v in vals if abs(v - first_val) > tol]
    if mismatching:
        all_str = ", ".join(f"{layers_attr}[{i}]={v}" for i, v in vals)
        violations.append(
            InvariantViolation(
                code="building.same_value_layers_differ",
                category="MODEL_OPTIONS",
                parameter=f"vertical_layers.{layers_attr}",
                message=(
                    f"{site_name}: {param_name}=1, so all {layers_attr} {property_name} "
                    f"values must be identical; found values: {all_str}"
                ),
            )
        )

    if not archetype_present:
        violations.append(
            InvariantViolation(
                code=absent_field_code("building_archetype"),
                category="MODEL_OPTIONS",
                parameter="building_archetype",
                message=(
                    f"{site_name}: {param_name}=1, so properties.building_archetype "
                    "must be defined"
                ),
            )
        )
        return violations

    if archetype_value is None:
        violations.append(
            InvariantViolation(
                code=absent_field_code(f"building_archetype.{archetype_attr}"),
                category="MODEL_OPTIONS",
                parameter=f"building_archetype.{archetype_attr}",
                message=(
                    f"{site_name}: {param_name}=1, so properties.building_archetype."
                    f"{archetype_attr} must be set"
                ),
            )
        )
        return violations

    arch_val = finite_float(archetype_value)
    if arch_val is None:
        violations.append(
            InvariantViolation(
                code=scalar_value_code(
                    archetype_value, f"building_archetype.{archetype_attr}"
                ),
                category="MODEL_OPTIONS",
                parameter=f"building_archetype.{archetype_attr}",
                message=(
                    f"{site_name}: {param_name}=1 but properties.building_archetype."
                    f"{archetype_attr} ({archetype_value!r}) is not a finite number"
                ),
            )
        )
        return violations

    if abs(first_val - arch_val) > tol:
        all_str = ", ".join(f"{layers_attr}[{i}]={v}" for i, v in vals)
        violations.append(
            InvariantViolation(
                code="building.same_value_archetype_differs",
                category="MODEL_OPTIONS",
                parameter=f"building_archetype.{archetype_attr}",
                message=(
                    f"{site_name}: {param_name}=1, so common {layers_attr} {property_name} "
                    f"(found {all_str}) must equal properties.building_archetype."
                    f"{archetype_attr} ({arch_val})"
                ),
            )
        )

    return violations


def check_stebbs_internal_shading(
    shading_mode: Any,
    values_by_field: Mapping[str, Any],
    *,
    present_fields: set[str] | frozenset[str] | None = None,
    require_explicit_presence: bool = False,
    site_index: int | None = None,
    site_gridid: Any = None,
) -> list[InvariantViolation]:
    """Validate STEBBS internal window-shading mode, required inputs, and bounds.

    Shared by ``StebbsProperties._validate_internal_shading_parameters`` (with
    ``require_explicit_presence=True`` and ``present_fields=self.model_fields_set``)
    and Phase B's ``check_internal_shading`` rule.
    """
    violations: list[InvariantViolation] = []

    is_valid_mode = shading_mode is None or (
        isinstance(shading_mode, (int, float))
        and not isinstance(shading_mode, bool)
        and _is_finite_real_number(shading_mode)
        and shading_mode in (0, 1, 2)
    )
    if not is_valid_mode:
        violations.append(
            InvariantViolation(
                code="value.not_allowed",
                category="MODEL_OPTIONS",
                parameter="stebbs.internal_shading",
                site_index=site_index,
                site_gridid=site_gridid,
                message=(
                    "internal_shading must be 0 (disabled), 1 (always active), "
                    f"or 2 (controlled), got '{shading_mode}'."
                ),
                suggested_value="Set internal_shading to 0, 1, or 2",
            )
        )
        return violations

    required_fields = stebbs_shading_requirements(shading_mode)
    if not required_fields:
        return violations

    for field_name, base_message in required_fields.items():
        val = values_by_field.get(field_name)
        is_missing = val is None or (
            require_explicit_presence
            and (present_fields is None or field_name not in present_fields)
        )
        if not is_missing:
            continue
        violations.append(
            InvariantViolation(
                code=absent_field_code(f"stebbs.{field_name}"),
                category="MODEL_OPTIONS",
                parameter=f"stebbs.{field_name}",
                site_index=site_index,
                site_gridid=site_gridid,
                message=base_message if require_explicit_presence else f"{base_message}.",
                suggested_value=_SHADING_MISSING_SUGGESTIONS[field_name],
            )
        )

    reduction_factor = values_by_field.get("reduction_factor_shading")
    if reduction_factor is not None and (
        not _is_finite_real_number(reduction_factor)
        or not 0.0 <= reduction_factor <= 1.0
    ):
        violations.append(
            InvariantViolation(
                code=scalar_value_code(
                    reduction_factor, "stebbs.reduction_factor_shading"
                ),
                category="MODEL_OPTIONS",
                parameter="stebbs.reduction_factor_shading",
                site_index=site_index,
                site_gridid=site_gridid,
                message=(
                    "reduction_factor_shading must be a finite value between "
                    f"0 and 1, got '{reduction_factor}'."
                ),
                suggested_value="Set reduction_factor_shading between 0 and 1",
            )
        )

    for field_name, lower_bound, inclusive, unit in _SHADING_THRESHOLD_SPECS:
        if field_name not in required_fields:
            continue
        threshold = values_by_field.get(field_name)
        if threshold is None:
            continue
        valid_number = _is_finite_real_number(threshold)
        above_lower = (
            (threshold >= lower_bound if inclusive else threshold > lower_bound)
            if valid_number
            else False
        )
        if not above_lower:
            comparison = "at least" if inclusive else "greater than"
            violations.append(
                InvariantViolation(
                    code=scalar_value_code(threshold, f"stebbs.{field_name}"),
                    category="MODEL_OPTIONS",
                    parameter=f"stebbs.{field_name}",
                    site_index=site_index,
                    site_gridid=site_gridid,
                    message=(
                        f"{field_name} must be finite and {comparison} "
                        f"{lower_bound} {unit}, got '{threshold}'."
                    ),
                    suggested_value=f"Provide a physically valid threshold in {unit}",
                )
            )

    return violations


def _unwrap_scalar(value: Any) -> Any:
    """Unwrap RefValue objects, RefValue mappings, Enum members, and NumPy scalars."""
    from ..pipeline.document import unwrap_entry  # noqa: PLC0415

    unwrapped = unwrap_entry(value)
    if hasattr(unwrapped, "value") and not isinstance(
        unwrapped, (Mapping, list, tuple, str, bytes)
    ):
        unwrapped = unwrapped.value
    if hasattr(unwrapped, "value") and not isinstance(
        unwrapped, (Mapping, list, tuple, str, bytes)
    ):
        unwrapped = unwrapped.value
    if getattr(type(unwrapped), "__module__", "").split(".")[0] == "numpy" and callable(
        getattr(unwrapped, "item", None)
    ):
        try:
            unwrapped = unwrapped.item()
        except (TypeError, ValueError):
            pass
    return unwrapped


def resolve_water_use_code(water_use: Any) -> int | None:
    """Resolve ``model.physics.water_use`` to its integer code, or ``None``.

    Returns ``0`` for ``WaterUseMethod.MODELLED`` / ``"modelled"`` / ``0``,
    ``1`` for ``WaterUseMethod.OBSERVED`` / ``"observed"`` / ``1``, and
    ``None`` when absent or unresolvable (so invalid selectors fail on their
    own physics validator instead of being coerced).
    """
    raw = _unwrap_scalar(water_use)
    if raw is None or isinstance(raw, bool):
        return None
    if isinstance(raw, str):
        cleaned = raw.strip().lower()
        if cleaned in _WATER_USE_STRING_CODES:
            return _WATER_USE_STRING_CODES[cleaned]
        try:
            return int(cleaned)
        except ValueError:
            return None
    if isinstance(raw, int):
        return raw
    if isinstance(raw, float):
        if math.isfinite(raw) and raw.is_integer():
            return int(raw)
        return None
    return None


def daywat_flag_is_valid(value: float) -> bool:
    """Return True iff *value* is a usable ``irrigation.daywat`` flag: 0 or 1.

    The kernel holds each weekday flag as a real but reads it as an on/off
    switch (gh#517), so under modelled water use any other value has no
    defined meaning.
    """
    return value in {0.0, 1.0}


def daywat_flag_message(bad: list[str]) -> str:
    """Return the refusal message for ``irrigation.daywat`` flags other than 0 or 1.

    *bad* lists the offending flags as ``"<day>=<value>"``.
    """
    return (
        "irrigation.daywat flags must be 0 (no irrigation) or 1 (irrigation "
        f"allowed) for each weekday where modelled water use reads them; got "
        f"{', '.join(bad)}. Use irrigation.daywatper for the fraction of "
        "properties irrigating on a given day."
    )


def _irrigation_has_active_daywat(irrigation: Any) -> bool:
    """Return True iff at least one weekday flag in ``irrigation.daywat`` equals ``1.0``."""
    if irrigation is None:
        return False
    if isinstance(irrigation, Mapping):
        daywat = _unwrap_scalar(irrigation.get("daywat"))
    else:
        daywat = _unwrap_scalar(getattr(irrigation, "daywat", None))
    if daywat is None:
        return False

    for day in _IRRIGATION_WEEKDAYS:
        if isinstance(daywat, Mapping):
            raw_flag = daywat.get(day)
        else:
            raw_flag = getattr(daywat, day, None)
        flag = _unwrap_scalar(raw_flag)
        if isinstance(flag, bool):
            if flag:
                return True
            continue
        if _is_finite_real_number(flag) and float(flag) == 1.0:
            return True
        if isinstance(flag, str):
            try:
                parsed = float(flag.strip())
            except ValueError:
                continue
            if math.isfinite(parsed) and parsed == 1.0:
                return True
    return False


def is_modelled_irrigation_active(water_use: Any, irrigation: Any) -> bool:
    """Return True iff modelled irrigation can execute for *irrigation*.

    Resolves *water_use* first (invalid/unresolvable selectors return ``False``
    so their own physics validator reports them cleanly) and returns ``True``
    iff ``int(water_use) == 0`` (``WaterUseMethod.MODELLED``) AND at least one
    weekday flag in ``irrigation.daywat`` equals ``1.0``, matching Rust
    ``yaml_config.rs::apply_irrigation_overrides`` and Fortran
    ``suews_phys_dailystate.f95::update_WaterUse``.
    """
    code = resolve_water_use_code(water_use)
    if code != 0:
        return False
    return _irrigation_has_active_daywat(irrigation)


def check_irrigation_doy_pair(
    ie_start: Any,
    ie_end: Any,
    *,
    model_year: int | None = None,
    site_name: str | None = None,
    coerce_doy: Callable[[Any, str], int] | None = None,
) -> tuple[list[InvariantViolation], int | None, int | None]:
    """Validate paired irrigation day-of-year inputs (``ie_start``, ``ie_end``).

    Returns ``(violations, ie_start_int, ie_end_int)``. When ``model_year`` is
    provided, enforces leap-year bounds (``1..366`` vs ``1..365``); when
    ``model_year`` is ``None`` (model construction without a year), enforces
    ``1..366`` and paired presence.
    """
    coerce = coerce_doy or _default_coerce_doy
    is_leap = calendar.isleap(model_year) if model_year is not None else True
    max_doy = 366 if is_leap else 365
    site_suffix = f" in site {site_name}" if site_name is not None else ""

    violations: list[InvariantViolation] = []
    parsed: dict[str, int | None] = {}
    has_type_error = False

    for param_name, param_value in (("ie_start", ie_start), ("ie_end", ie_end)):
        if param_value is None:
            parsed[param_name] = None
            continue
        try:
            parsed[param_name] = coerce(param_value, param_name)
        except ValueError as exc:
            has_type_error = True
            violations.append(
                InvariantViolation(
                    code=scalar_value_code(
                        param_value, f"irrigation.{param_name}", integer=True
                    ),
                    category="IRRIGATION",
                    parameter=f"{param_name}{site_suffix}",
                    path=f"irrigation.{param_name}",
                    message=str(exc),
                    suggested_value=(
                        f"Replace decimal or non-integer values with an integer "
                        f"day of year (1-{max_doy}), or null/None to disable"
                    ),
                )
            )

    if has_type_error:
        return violations, None, None

    ie_start_int = parsed["ie_start"]
    ie_end_int = parsed["ie_end"]

    has_range_error = False
    for param_name, param_value in (
        ("ie_start", ie_start_int),
        ("ie_end", ie_end_int),
    ):
        if param_value is not None and not (1 <= param_value <= max_doy):
            has_range_error = True
            if model_year is not None:
                year_detail = (
                    f" for {'leap' if is_leap else 'non-leap'} year {model_year}"
                )
            else:
                year_detail = ""
            violations.append(
                InvariantViolation(
                    code="value.out_of_range",
                    category="IRRIGATION",
                    parameter=f"{param_name}{site_suffix}",
                    path=f"irrigation.{param_name}",
                    message=(
                        f"{param_name}={param_value} is invalid. "
                        f"Must be an integer day of year between 1 and {max_doy}"
                        f"{year_detail}, or null/None to disable irrigation"
                    ),
                    suggested_value=f"Valid range: 1-{max_doy}, or null/None to disable",
                )
            )

    if has_range_error:
        return violations, ie_start_int, ie_end_int

    if (ie_start_int is None) != (ie_end_int is None):
        prefix = f"{site_name}: " if site_name is not None and model_year is None else ""
        violations.append(
            InvariantViolation(
                code="irrigation.window_incomplete",
                category="IRRIGATION",
                parameter=f"irrigation{site_suffix}",
                path="irrigation",
                message=(
                    f"{prefix}Both ie_start and ie_end must be specified together "
                    "(both set to valid integer DOY), "
                    "or both left as null/None (irrigation disabled). "
                    f"Currently: ie_start={ie_start}, ie_end={ie_end}"
                ),
                suggested_value=(
                    "Set both to valid integer DOY (1-365/366) or both to null/None"
                ),
            )
        )

    return violations, ie_start_int, ie_end_int


def check_dls_doy_pair(
    startdls: Any,
    enddls: Any,
    *,
    model_year: int | None = None,
    site_name: str | None = None,
    site_index: int | None = None,
    site_gridid: Any = None,
    coerce_doy: Callable[[Any, str], int] | None = None,
) -> tuple[list[InvariantViolation], bool, int | None, int | None]:
    """Validate DLS day-of-year scalar types and bounds, and report half-pairing.

    Returns ``(violations, half_configured, startdls_int, enddls_int)``.
    ``SUEWSConfig.validate_dls_parameters`` treats ``half_configured`` as a
    hard error, and Phase B's geographic rule also emits a blocking ``ERROR``
    under ``off``/``suggest`` or when DST cannot be computed for the site,
    emitting ``INFO`` only under ``--science-fixes apply`` when seasonal
    adjustment can fill the missing bound.
    """
    coerce = coerce_doy or _default_coerce_doy
    is_leap = calendar.isleap(model_year) if model_year is not None else True
    max_doy = 366 if is_leap else 365

    violations: list[InvariantViolation] = []
    parsed: dict[str, int | None] = {}

    for dls_name, dls_val in (("startdls", startdls), ("enddls", enddls)):
        if dls_val is None:
            parsed[dls_name] = None
            continue
        try:
            dls_int = coerce(dls_val, dls_name)
        except ValueError as exc:
            parsed[dls_name] = None
            violations.append(
                InvariantViolation(
                    code=scalar_value_code(
                        dls_val, f"anthropogenic_emissions.{dls_name}", integer=True
                    ),
                    category="GEOGRAPHY",
                    parameter=f"anthropogenic_emissions.{dls_name}",
                    site_index=site_index,
                    site_gridid=site_gridid,
                    message=str(exc),
                    suggested_value=(
                        "Replace decimal or non-integer values with an "
                        f"integer day of year between 1 and {max_doy}"
                    ),
                )
            )
            continue

        parsed[dls_name] = dls_int
        if not (1 <= dls_int <= max_doy):
            if site_name is not None and model_year is not None:
                msg = (
                    f"{site_name}: {dls_name} DOY {int(dls_int)} invalid for "
                    f"{'leap' if is_leap else 'non-leap'} year {model_year}. "
                    f"Must be in range [1, {max_doy}]"
                )
            else:
                msg = (
                    f"{dls_name}={dls_int} is invalid. Must be an "
                    f"integer day of year between 1 and {max_doy}."
                )
            violations.append(
                InvariantViolation(
                    code="value.out_of_range",
                    category="GEOGRAPHY",
                    parameter=f"anthropogenic_emissions.{dls_name}",
                    site_index=site_index,
                    site_gridid=site_gridid,
                    message=msg,
                    suggested_value=(
                        f"Set an integer day of year between 1 and {max_doy}, "
                        "or omit both startdls and enddls to disable "
                        "daylight saving"
                    ),
                )
            )

    half_configured = (startdls is None) != (enddls is None)
    return violations, half_configured, parsed["startdls"], parsed["enddls"]


@dataclass(frozen=True)
class LandCoverSumResult:
    """Outcome of checking land-cover surface fractions against tolerance bands."""

    band: str
    severity: str
    total: float
    difference: float
    max_surface: str | None = None
    correction: float | None = None
    violation: InvariantViolation | None = None


def coerce_land_cover_fraction(raw: Any) -> float | None:
    """Coerce a raw or unwrapped land-cover surface fraction to a finite float.

    Shared by Phase B rules, scientific patch planners, and the land-cover sum
    kernel so numeric strings (such as ``"0.6"``) are admitted identically
    everywhere while booleans, ``None``, and non-finite or non-numeric values
    return ``None``.
    """
    return finite_float(raw)


def check_land_cover_fraction_sum(
    fractions: Mapping[str, Any],
) -> LandCoverSumResult:
    """Validate land-cover fraction sum using the shared three-band policy.

    Bands evaluated on finite per-surface fractions in ``[0.0, 1.0]``:

    - ``abs(sum - 1.0) <= LAND_COVER_SUM_PASS_TOL`` (``1e-6``): ``pass``.
    - ``1e-6 < abs(sum - 1.0) <= LAND_COVER_SUM_AUTO_FIX_TOL`` (``1e-4``):
      ``auto_fix`` (``WARNING``, non-blocking; auto-normalisable under
      ``--science-fixes apply``).
    - ``abs(sum - 1.0) > LAND_COVER_SUM_AUTO_FIX_TOL`` or zero/invalid input:
      ``error`` (``ERROR``, blocking).
    """
    if not isinstance(fractions, Mapping) or not fractions:
        return LandCoverSumResult(
            band="error",
            severity="ERROR",
            total=0.0,
            difference=1.0,
            violation=InvariantViolation(
                code="land_cover.all_fractions_zero",
                category="LAND_COVER",
                parameter="land_cover.surface_fractions",
                path="land_cover",
                message="All surface fractions are zero or missing",
                suggested_value=(
                    "Set surface fractions (paved.sfr, bldgs.sfr, evetr.sfr, "
                    "dectr.sfr, grass.sfr, bsoil.sfr, water.sfr) that sum to 1.0"
                ),
            ),
        )

    clean: dict[str, float] = {}
    for surf_name, raw_val in fractions.items():
        val = coerce_land_cover_fraction(raw_val)
        if val is None:
            return LandCoverSumResult(
                band="error",
                severity="ERROR",
                total=0.0,
                difference=1.0,
                violation=InvariantViolation(
                    code=scalar_value_code(
                        _unwrap_scalar(raw_val), f"{surf_name}.sfr"
                    ),
                    category="LAND_COVER",
                    parameter=f"{surf_name}.sfr",
                    message=(
                        f"Surface fraction '{surf_name}.sfr' ({raw_val!r}) "
                        "is not a finite number"
                    ),
                    suggested_value=(
                        "Set surface fraction to a finite number between 0.0 and 1.0"
                    ),
                ),
            )
        if not 0.0 <= val <= 1.0:
            return LandCoverSumResult(
                band="error",
                severity="ERROR",
                total=0.0,
                difference=1.0,
                violation=InvariantViolation(
                    code="value.out_of_range",
                    category="LAND_COVER",
                    parameter=f"{surf_name}.sfr",
                    message=(
                        f"Surface fraction '{surf_name}.sfr' ({val:g}) "
                        "must be between 0.0 and 1.0"
                    ),
                    suggested_value="Set surface fraction between 0.0 and 1.0",
                ),
            )
        clean[surf_name] = val

    canonical_order = {
        name: idx
        for idx, name in enumerate(
            ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water")
        )
    }
    ordered_clean = sorted(
        clean.items(),
        key=lambda item: (canonical_order.get(item[0], len(canonical_order)), item[0]),
    )
    total = sum(val for _, val in ordered_clean)
    difference = abs(total - 1.0)
    max_surface = max(ordered_clean, key=lambda item: item[1])[0]

    if total == 0.0:
        return LandCoverSumResult(
            band="error",
            severity="ERROR",
            total=0.0,
            difference=1.0,
            max_surface=max_surface,
            violation=InvariantViolation(
                code="land_cover.all_fractions_zero",
                category="LAND_COVER",
                parameter="land_cover.surface_fractions",
                path="land_cover",
                message="All surface fractions are zero or missing",
                suggested_value=(
                    "Set surface fractions (paved.sfr, bldgs.sfr, evetr.sfr, "
                    "dectr.sfr, grass.sfr, bsoil.sfr, water.sfr) that sum to 1.0"
                ),
            ),
        )

    if difference <= LAND_COVER_SUM_PASS_TOL:
        return LandCoverSumResult(
            band="pass",
            severity="PASS",
            total=total,
            difference=difference,
            max_surface=max_surface,
        )

    surface_list = ", ".join(f"{surf}={val:.4f}" for surf, val in ordered_clean)
    if difference <= LAND_COVER_SUM_AUTO_FIX_TOL:
        correction = 1.0 - total
        target_surface = next(
            (
                surf
                for surf, _ in sorted(ordered_clean, key=lambda item: -item[1])
                if _is_threshold_safe_sfr_adjustment(clean, surf, correction)
            ),
            None,
        )
        if target_surface is not None:
            return LandCoverSumResult(
                band="auto_fix",
                severity="WARNING",
                total=total,
                difference=difference,
                max_surface=target_surface,
                correction=correction,
                violation=InvariantViolation(
                    code="land_cover.fraction_drift",
                    category="LAND_COVER",
                    parameter=f"{target_surface}.sfr",
                    message=(
                        f"Surface fractions sum to {total:.6f} (difference "
                        f"{difference:.2e} within auto-normalisation tolerance "
                        f"{LAND_COVER_SUM_AUTO_FIX_TOL:.1e}: {surface_list}). "
                        f"Re-run with --science-fixes apply to auto-normalise "
                        f"{target_surface}.sfr."
                    ),
                    suggested_value=(
                        f"Normalise {target_surface}.sfr (or adjust surface fractions) "
                        "so they sum to 1.0"
                    ),
                ),
            )
        return LandCoverSumResult(
            band="auto_fix",
            severity="WARNING",
            total=total,
            difference=difference,
            max_surface=max_surface,
            correction=None,
            violation=InvariantViolation(
                code="land_cover.fraction_drift",
                category="LAND_COVER",
                parameter=f"{max_surface}.sfr",
                message=(
                    f"Surface fractions sum to {total:.6f} (difference "
                    f"{difference:.2e} within auto-normalisation tolerance "
                    f"{LAND_COVER_SUM_AUTO_FIX_TOL:.1e}: {surface_list}), "
                    "but no single surface can absorb the remainder without "
                    "crossing a regime threshold; adjust surface fractions manually."
                ),
                suggested_value=(
                    "Adjust surface fractions manually so they sum to 1.0 "
                    "without crossing a building- or canopy-fraction threshold"
                ),
            ),
        )

    return LandCoverSumResult(
        band="error",
        severity="ERROR",
        total=total,
        difference=difference,
        max_surface=max_surface,
        violation=InvariantViolation(
            code="land_cover.fraction_sum",
            category="LAND_COVER",
            parameter=f"{max_surface}.sfr",
            message=(
                f"Surface fractions sum to {total:.4f}, should equal 1.0 "
                f"(auto-normalisation range: 1.0 +/- "
                f"{LAND_COVER_SUM_AUTO_FIX_TOL:.1e}, current: {surface_list})"
            ),
            suggested_value=(
                f"Adjust {max_surface}.sfr or other surface fractions so they "
                f"sum to 1.0 (within {LAND_COVER_SUM_AUTO_FIX_TOL:.1e})"
            ),
        ),
    )


# Roughness elements whose plan fraction, height and frontal area index the
# kernel combines into zH and FAI (``SUEWS_cal_RoughnessParameters`` in
# ``suews_phys_resist.f95``): (surface key, height field, FAI field, label).
ROUGHNESS_ELEMENT_FIELDS: tuple[tuple[str, str, str, str], ...] = (
    ("bldgs", "bldgh", "faibldg", "buildings"),
    ("evetr", "height_evergreen_tree", "fai_evergreen_tree", "evergreen trees"),
    ("dectr", "height_deciduous_tree", "fai_deciduous_tree", "deciduous trees"),
)


def check_roughness_element_morphology(
    surface: str,
    *,
    sfr: float | None,
    height: float | None,
    fai: float | None,
    fai_is_read: bool,
    height_field: str,
    fai_field: str,
    label: str,
    site_name: str,
) -> list[InvariantViolation]:
    """Reject plan fraction, height and frontal area that contradict each other (#753).

    A building or tree surface with ``sfr > 0`` covers part of the
    plan area, so it must stand above the ground and present some frontal
    area to the wind. A height of zero (or below) contradicts the plan
    fraction for every momentum roughness method, because the kernel weights
    the element heights by ``sfr`` to form the canopy height zH. A frontal
    area index of zero (or below) contradicts it only when the kernel reads
    the supplied FAI (``frontal_area_index: observed``); under the
    ``modelled`` scheme the kernel derives FAI itself.

    A surface with ``sfr = 0`` is not checked here: the roughness kernel
    ignores its height and FAI, while ``land_cover`` notes that
    active-surface completeness checks skip it even though other active
    schemes may still validate or read parameters under it.

    Missing (``None``) values are not reported here: the ``land_cover`` rule
    already reports a missing parameter on an active surface, and a null FAI
    is the way to give none for an absent one.

    Parameters
    ----------
    surface : str
        Land-cover key (``bldgs``, ``evetr`` or ``dectr``).
    sfr, height, fai : float or None
        Unwrapped finite values, or ``None`` when absent or not numeric.
    fai_is_read : bool
        Whether the kernel reads the supplied FAI (``frontal_area_index``
        resolves to 0, ``observed``).
    height_field, fai_field : str
        YAML field names of the height and FAI on this surface.
    label : str
        Plain-language name of the surface for messages.
    site_name : str
        Site label for messages.

    Notes
    -----
    Presence follows the kernel, which keeps an element's FAI whenever its
    ``sfr > 0`` (the ``MERGE`` in ``SUEWS_cal_RoughnessParameters``), so no
    tolerance is applied: a very small positive fraction still counts.

    Returns
    -------
    list of InvariantViolation
        One violation per contradiction found (empty when consistent).
    """
    if sfr is None:
        return []
    if sfr <= 0.0:
        return []

    violations: list[InvariantViolation] = []
    if height is not None and height <= 0.0:
        violations.append(
            InvariantViolation(
                code="value.out_of_range",
                category="LAND_COVER",
                parameter=f"{surface}.{height_field}",
                message=(
                    f"Site '{site_name}': {label} cover part of the site "
                    f"({surface}.sfr = {sfr:g}) but {surface}.{height_field} = "
                    f"{height:g} m. A surface with a plan fraction above zero "
                    "must have a height above zero; SUEWS weights this height "
                    "by sfr to form the roughness-element height zH."
                ),
                suggested_value=(
                    f"Set {surface}.{height_field} to the mean {label} height "
                    f"in metres, or set {surface}.sfr to 0 if there are no {label}."
                ),
            )
        )
    if fai_is_read and fai is not None and fai <= 0.0:
        violations.append(
            InvariantViolation(
                code="value.out_of_range",
                category="LAND_COVER",
                parameter=f"{surface}.{fai_field}",
                message=(
                    f"Site '{site_name}': {label} cover part of the site "
                    f"({surface}.sfr = {sfr:g}) but {surface}.{fai_field} = "
                    f"{fai:g}. With frontal_area_index: observed, SUEWS uses "
                    "this value directly, and elements with a plan fraction "
                    "above zero must present frontal area above zero."
                ),
                suggested_value=(
                    f"Set {surface}.{fai_field} to the frontal area index of the "
                    f"{label}, set {surface}.sfr to 0 if there are no {label}, "
                    "or use frontal_area_index: modelled to let SUEWS estimate it."
                ),
            )
        )
    return violations


def check_output_frequency_timestep(freq: int | None, tstep: int | None) -> None:
    """Require positive output intervals aligned with the model timestep."""
    if freq is None:
        return
    if freq <= 0:
        raise ValueError(f"Output frequency must be positive, got {freq}s")
    if tstep is None:
        return
    if not tstep or freq % tstep:
        raise ValueError(
            f"Output frequency ({freq}s) must be a multiple of timestep ({tstep}s)"
        )


@dataclass(frozen=True)
class OutputSiteClock:
    """Site values needed to label output timestamps."""

    name: str
    timezone: Any
    startdls: int | None
    enddls: int | None


def check_output_daylight_timezone(
    reference: str, sites: Sequence[OutputSiteClock]
) -> tuple[list[str], str | None]:
    """Return offset warnings and the combined error for missing DLS dates."""
    notices = []
    errors = []
    for site in sites:
        zero_offset = finite_float(site.timezone) == 0
        if reference in {"local_standard_time", "daylight"} and zero_offset:
            notices.append(
                f"{site.name}: output.timestamp_reference={reference!r} "
                "uses a zero UTC offset, so labels will match UTC except "
                "for any daylight-saving adjustment."
            )
        if reference == "daylight" and (site.startdls is None or site.enddls is None):
            errors.append(
                f"{site.name}: output.timestamp_reference='daylight' requires "
                "both anthropogenic_emissions.startdls and "
                "anthropogenic_emissions.enddls."
            )
    error = None
    if errors:
        error = "Output timestamp reference validation failed: " + "; ".join(errors)
    return notices, error


# ---------------------------------------------------------------------------
# model.physics option dependencies and scheme-gated physics fields (gh#2622)
# ---------------------------------------------------------------------------

RSL_VARIABLE_METHOD: int = 2
DYOHM_STEBBS_STORAGE_METHOD: int = 7
_SPARTACUS_SURFACE_NET_RADIATION: frozenset[int] = frozenset({1001, 1002, 1003})


def _coerce_float_or(raw: Any, fallback: float | None) -> float | None:
    """Return ``float(raw)``, or *fallback* when it cannot be converted."""
    try:
        return float(raw)
    except (TypeError, ValueError, OverflowError):
        return fallback


def check_rsl_building_frontal_area(
    rsl_code: int | None,
    bldgs_sfr: Any,
    bldgs_values: Mapping[str, Any],
    *,
    site_name: str,
    site_index: int | None = None,
    required_fields: Sequence[str] = RSL_VARIABLE_BLDGS_REQUIRED,
) -> list[InvariantViolation]:
    """Require the building frontal area index under the variable RSL method.

    With ``roughness_sublayer`` 2 (``variable``) the roughness sublayer reads
    the building frontal area index, so a site whose buildings cover part of
    the plan area (``bldgs.sfr > 0``) must give it.

    Parameters
    ----------
    rsl_code : int or None
        Resolved ``model.physics.roughness_sublayer`` code.
    bldgs_sfr : Any
        Unwrapped ``land_cover.bldgs.sfr``; ``None`` when the building block or
        its fraction is absent. A value that cannot be read as a number counts
        as no buildings.
    bldgs_values : Mapping
        Unwrapped ``land_cover.bldgs`` fields keyed by field name; a field
        absent from the mapping or ``None`` is missing.
    site_name : str
        Site label for messages.
    site_index : int, optional
        Site index, used to give each finding its full YAML path.
    required_fields : sequence of str
        Building fields the variable RSL method needs.

    Returns
    -------
    list of InvariantViolation
        One violation per missing field (empty when nothing is missing).
    """
    if rsl_code != RSL_VARIABLE_METHOD or bldgs_sfr is None:
        return []
    sfr = _coerce_float_or(bldgs_sfr, 0.0)
    if not sfr > 0:
        return []
    prefix = f"sites[{site_index}]." if site_index is not None else ""
    return [
        InvariantViolation(
            code=absent_field_code(f"properties.land_cover.bldgs.{field_name}"),
            category="PHYSICS",
            parameter=f"{prefix}properties.land_cover.bldgs.{field_name}",
            message=(
                f"{site_name}: for rsl_method=2 and bldgs.sfr={sfr}, "
                f"bldgs.{field_name} must be set"
            ),
            suggested_value=(
                f"Set land_cover.bldgs.{field_name}, or choose another "
                "model.physics.roughness_sublayer method"
            ),
        )
        for field_name in required_fields
        if bldgs_values.get(field_name) is None
    ]


def _is_finite_number_list(values: Any) -> bool:
    """Return True for a non-empty list or tuple of finite real numbers."""
    return (
        isinstance(values, (list, tuple))
        and len(values) > 0
        and all(_is_finite_real_number(v) for v in values)
    )


def _first_refused_item(values: Any) -> Any:
    """Return what :func:`_is_finite_number_list` refused in *values*.

    The first item that is not a finite real number, ``None`` for an empty
    list (no values supplied, as for an absent one), or *values* itself when
    it is not a list, so :func:`scalar_value_code` can name it.
    """
    if isinstance(values, (list, tuple)):
        if not values:
            return None
        return next((v for v in values if not _is_finite_real_number(v)), values)
    return values


def initial_soilstore_condition(
    *,
    sfr: float | None,
    capacity: float | None,
    store: float | None,
    dry_start_mm: float,
) -> Literal["dry", "zero_capacity", "needs_input"] | None:
    """Classify an active surface before adapting model warnings or YAML errors."""
    if (
        not all(_is_finite_real_number(v) for v in (sfr, capacity, dry_start_mm))
        or sfr <= 0
        or capacity < 0
        or (store is not None and not _is_finite_real_number(store))
    ):
        return None
    if capacity == 0 and store is not None and store > 0:
        return "zero_capacity"
    if capacity < dry_start_mm and (store is None or store > capacity):
        return "needs_input"
    if (
        capacity > 0
        and store is not None
        and 0 <= store <= capacity
        and store < dry_start_mm
    ):
        return "dry"
    return None


def check_dyohm_storage_net_radiation(
    storage_heat_code: int | None,
    net_radiation_code: int | None,
    *,
    site_name: str,
) -> list[InvariantViolation]:
    """Require SPARTACUS-Surface radiation for STEBBS storage heat (method 7).

    Kept apart from :func:`check_dyohm_storage_inputs` because the
    ``option_dependencies`` rule already reports this pairing under its own
    wording; only the ``SUEWSConfig`` adapter composes the two.
    """
    if storage_heat_code != DYOHM_STEBBS_STORAGE_METHOD:
        return []
    if net_radiation_code in _SPARTACUS_SURFACE_NET_RADIATION:
        return []
    return [
        InvariantViolation(
            code="scheme.incompatible",
            category="PHYSICS",
            parameter="model.physics.net_radiation",
            message=(
                f"{site_name}: storage_heat_method 7 uses separate STEBBS "
                "roof and wall temperatures and requires "
                "model.physics.net_radiation to be a SPARTACUS-Surface "
                "method (1001, 1002, or 1003)"
            ),
        )
    ]


def check_dyohm_storage_inputs(
    storage_heat_code: int | None,
    *,
    bldgs_present: bool | None,
    thermal_layers: Mapping[str, Any] | None,
    lambda_c: Any,
    site_name: str,
    site_index: int | None = None,
) -> list[InvariantViolation]:
    """Require the building inputs of building DyOHM (storage heat 6 or 8).

    Methods 6 and 8 calculate building DyOHM coefficients from the building
    thermal layers and the building surface-to-plan-area ratio, so they need
    a ``land_cover.bldgs`` block whose ``thermal_layers`` ``dz``, ``k`` and
    ``rho_cp`` are non-empty lists of finite numbers, and a finite
    ``properties.lambda_c``. Method 7 hands building storage heat to STEBBS
    and reads none of these.

    Parameters
    ----------
    storage_heat_code : int or None
        Resolved ``model.physics.storage_heat`` code.
    bldgs_present : bool or None
        Whether the site has a ``land_cover.bldgs`` block. None holds back
        building diagnostics when the block or its layers were rejected.
    thermal_layers : Mapping or None
        Unwrapped ``land_cover.bldgs.thermal_layers`` arrays keyed by name.
    lambda_c : Any
        Unwrapped ``properties.lambda_c``.
    site_name : str
        Site label for messages.
    site_index : int, optional
        Site index, used to give each finding its full YAML path.

    Returns
    -------
    list of InvariantViolation
        One violation per missing or invalid input.
    """
    return check_dyohm_layers(
        storage_heat_code, bldgs_present=bldgs_present, thermal_layers=thermal_layers,
        site_name=site_name, site_index=site_index,
    ) + check_dyohm_ratio(storage_heat_code, lambda_c, site_name, site_index)


def check_dyohm_ratio(storage_heat_code, lambda_c, site_name, site_index):
    """Require a finite ratio even when the thermal arrays cannot be read."""
    if storage_heat_code not in DYOHM_BUILDING_METHODS:
        return []
    prefix = f"sites[{site_index}]." if site_index is not None else ""
    violations: list[InvariantViolation] = []
    if not _is_finite_real_number(lambda_c):
        violations.append(
            InvariantViolation(
                code=scalar_value_code(lambda_c, "properties.lambda_c"),
                category="PHYSICS",
                parameter=f"{prefix}properties.lambda_c",
                message=(
                    f"{site_name}: storage_heat_method {storage_heat_code} "
                    "(DyOHM building) selected -> "
                    "properties.lambda_c must be set and non-null"
                ),
            )
        )
    return violations


def check_dyohm_layers(
    storage_heat_code, *, bldgs_present, thermal_layers, site_name, site_index,
    required_arrays=DYOHM_BUILDING_LAYERS_REQUIRED,
):
    """Check the thermal arrays independently of the building area ratio."""
    if storage_heat_code not in DYOHM_BUILDING_METHODS:
        return []
    prefix = f"sites[{site_index}]." if site_index is not None else ""
    violations: list[InvariantViolation] = []
    if bldgs_present is False:
        violations.append(
            InvariantViolation(
                code=absent_field_code("properties.land_cover.bldgs"),
                category="PHYSICS",
                parameter=f"{prefix}properties.land_cover.bldgs",
                message=(
                    f"{site_name}: storage_heat_method {storage_heat_code} "
                    "(building DyOHM) selected -> missing "
                    "properties.land_cover.bldgs"
                ),
            )
        )
    elif bldgs_present:
        layers = thermal_layers if isinstance(thermal_layers, Mapping) else {}
        for arr in required_arrays:
            if _is_finite_number_list(layers.get(arr)):
                continue
            violations.append(
                InvariantViolation(
                    code=scalar_value_code(
                        _first_refused_item(layers.get(arr)),
                        f"properties.land_cover.bldgs.thermal_layers.{arr}",
                    ),
                    category="PHYSICS",
                    parameter=(
                        f"{prefix}properties.land_cover.bldgs.thermal_layers.{arr}"
                    ),
                    message=(
                        f"{site_name}: storage_heat_method "
                        f"{storage_heat_code} selected -> "
                        "properties.land_cover.bldgs.thermal_layers."
                        f"{arr} must be a non-empty list of finite numeric "
                        "values (no nulls, NaN, or infinities)"
                    ),
                )
            )
    return violations


def check_dyohm_lambda_c_positive(
    storage_heat_code: int | None,
    lambda_c: Any,
    *,
    site_label: str,
    site_index: int | None = None,
) -> list[InvariantViolation]:
    """Require ``lambda_c > 0`` when building DyOHM (storage heat 6 or 8) runs.

    The schema bounds ``lambda_c >= 0`` only, but building DyOHM divides by
    the building surface-to-plan-area ratio and the engine refuses
    ``lambda_c <= 0``. A missing or non-finite value is left to
    :func:`check_dyohm_storage_inputs`.
    """
    if storage_heat_code not in DYOHM_BUILDING_METHODS:
        return []
    if not _is_finite_real_number(lambda_c) or float(lambda_c) > 0.0:
        return []
    prefix = f"sites[{site_index}]." if site_index is not None else ""
    return [
        InvariantViolation(
            code="value.out_of_range",
            category="PHYSICS",
            parameter=f"{prefix}properties.lambda_c",
            message=(
                f"{site_label}: properties.lambda_c "
                f"({lambda_c!r}) must be greater than 0 when DyOHM "
                f"storage heat (storage_heat {storage_heat_code}) computes "
                "building coefficients"
            ),
            suggested_value=(
                "Set properties.lambda_c to the building surface-to-plan-area "
                "ratio (roof plus wall area over plan area), which is above 0"
            ),
        )
    ]


def format_site_label(site_index: int, name: Any, gridiv: Any) -> str:
    """Return ``sites[i] (name, gridiv=g)``, omitting parts that are absent."""
    label_parts: list[str] = []
    if name is not None and str(name).strip():
        label_parts.append(str(name).strip())
    if gridiv is not None and not _is_bool_like(gridiv):
        label_parts.append(f"gridiv={gridiv}")
    return (
        f"sites[{site_index}] ({', '.join(label_parts)})"
        if label_parts
        else f"sites[{site_index}]"
    )


CRITICAL_PHYSICS_MISSING = "missing"
CRITICAL_PHYSICS_NULL = "null"


def find_critical_physics_nulls(
    entries: Mapping[str, Any],
    *,
    physics_params: Sequence[str],
    stebbs_params: Sequence[str],
    ohm_active: bool,
    stebbs_active: bool,
    missing: Any,
) -> list[tuple[str, str]]:
    """Return the critical physics switches that are missing or null.

    ``ohm_inc_qf`` is checked only while OHM computes storage heat, and the
    STEBBS switches only while STEBBS is active; an inactive switch is never
    read by the kernel.

    Parameters
    ----------
    entries : Mapping
        Value of each switch keyed by name: the *missing* sentinel when it is
        absent, ``None`` when it is null, otherwise its value.
    physics_params, stebbs_params : sequence of str
        Required ``model.physics`` and ``model.physics.stebbs`` switches.
    ohm_active, stebbs_active : bool
        Whether OHM storage heat and STEBBS are active.
    missing : Any
        Sentinel marking an absent switch in *entries*.

    Returns
    -------
    list of (str, str)
        ``(name, CRITICAL_PHYSICS_MISSING | CRITICAL_PHYSICS_NULL)`` in
        checking order: the physics switches, then the STEBBS switches.
    """
    names = [p for p in physics_params if p != "ohm_inc_qf" or ohm_active]
    if stebbs_active:
        names.extend(stebbs_params)
    found: list[tuple[str, str]] = []
    for name in names:
        value = entries.get(name, missing)
        if value is missing:
            found.append((name, CRITICAL_PHYSICS_MISSING))
        elif value is None:
            found.append((name, CRITICAL_PHYSICS_NULL))
    return found


def critical_physics_null_message(name: str) -> str:
    """Return the finding text for a critical physics switch set to null."""
    return (
        f"{name} is set to null and will cause runtime crash - must be set "
        "to appropriate non-null value"
    )


def check_physics_scheme_fields(
    values: Mapping[str, Any],
    active: Mapping[str, bool],
) -> list[InvariantViolation]:
    """Refuse scheme-gated physics fields that are null or non-finite.

    A field read by its active scheme (``ohm_inc_qf`` under OHM, the EHC
    controls and indoor resistances under EHC) cannot be null; any field,
    read or not, cannot hold a non-finite number.

    Parameters
    ----------
    values : Mapping
        Unwrapped value of each field keyed by field name; a field absent from
        the mapping is not checked.
    active : Mapping
        Whether each field's owning scheme is active, keyed by field name.

    Returns
    -------
    list of InvariantViolation
        One violation per refused field, in the order of *values*.
    """
    violations: list[InvariantViolation] = []
    for field_name, inner in values.items():
        path = f"model.physics.{field_name}"
        if _is_non_finite_number(inner):
            violations.append(
                InvariantViolation(
                    code="value.not_finite",
                    category="PHYSICS",
                    parameter=path,
                    message=f"{path} ({inner!r}) must be finite",
                )
            )
        elif inner is None and active.get(field_name, False):
            violations.append(
                InvariantViolation(
                    code=absent_field_code(path),
                    category="PHYSICS",
                    parameter=path,
                    message=(
                        f"{path} cannot be null when its owning scheme is active"
                    ),
                    suggested_value=f"Set {path}, or omit it to use its default",
                )
            )
    return violations


def _is_non_finite_number(value: Any) -> bool:
    """Return True for a non-finite number or non-finite numeric string."""
    # Lazy import avoids circular bootstrap with supy.data_model.core.type.
    from ...core.type import is_non_finite_value  # ruff: ignore[import-outside-top-level]

    return is_non_finite_value(value)


STEBBS_SURFACE_TOL = 1e-6
STEBBS_REQUIRED_PARAMS = [
    "convection_coefficient_wall_internal",
    "convection_coefficient_roof_internal",
    "convection_coefficient_internal_mass",
    "convection_coefficient_ground_floor_internal",
    "convection_coefficient_window_internal",
    "convection_coefficient_wall_external",
    "convection_coefficient_roof_external",
    "convection_coefficient_window_external",
    "depth_ground",
    "thermal_conductivity_ground",
    "threshold_metabolism",
    "ratio_latent_sensible",
    "daylight_control",
    "threshold_lighting_illuminance",
    "internal_shading",
    *STEBBS_SHADING_REQUIRED_MODES,
    "profile_appliance",
    "power_density_lighting",
    "efficiency_heating_system_air",
    "destination_waste_heat",
    "fraction_convective_heating",
    "max_power_cooling_system_air",
    "efficiency_cooling_system_air",
    "rate_ventilation",
    "temperature_air_outdoor_initial",
    "temperature_air_indoor_initial",
    "temperature_air_annual_mean",
    "temperature_air_month_mean_diffmax",
    "thickness_hot_water_tank_wall",
    "temperature_mains_water",
    "surface_area_hot_water_tank",
    "setpoint_temperature_heating_water",
    "emissivity_hot_water_tank_wall",
    "thickness_hot_water_vessel_wall",
    "volume_hot_water",
    "surface_area_hot_water",
    "rate_flow_hot_water",
    "profile_flow_hot_water",
    "specific_heat_capacity_hot_water",
    "specific_heat_capacity_hot_water_tank_wall",
    "specific_heat_capacity_hot_water_vessel_wall",
    "density_hot_water",
    "density_hot_water_tank_wall",
    "density_hot_water_vessel_wall",
    "conductivity_hot_water_tank_wall",
    "convection_coefficient_hot_water_tank_wall_internal",
    "convection_coefficient_hot_water_tank_wall_external",
    "conductivity_hot_water_vessel_wall",
    "convection_coefficient_hot_water_tank_vessel_internal",
    "convection_coefficient_hot_water_tank_vessel_external",
    "emissivity_hot_water_vessel_wall",
    "efficiency_heating_system_water",
]

ARCHETYPE_REQUIRED_PARAMS = [
    "archetype_name",
    "archetype_building_count",
    "occupants",
    "profile_metabolism",
    "archetype_height",
    "area_footprint",
    "area_wall_external",
    "ratio_internal_mass_volume",
    "area_internal_mass",
    "ratio_window_to_wall",
    "thickness_wall",
    "conductivity_wall",
    "density_wall",
    "specific_heat_capacity_wall",
    "fraction_heat_capacity_wall_external",
    "emissivity_wall_external",
    "emissivity_wall_internal",
    "transmissivity_wall_external",
    "absorptivity_wall_external",
    "reflectivity_wall_external",
    "thickness_roof",
    "conductivity_roof",
    "density_roof",
    "specific_heat_capacity_roof",
    "emissivity_roof_external",
    "emissivity_roof_internal",
    "transmissivity_roof_external",
    "absorptivity_roof_external",
    "reflectivity_roof_external",
    "thickness_ground_floor",
    "conductivity_ground_floor",
    "density_ground_floor",
    "specific_heat_capacity_ground_floor",
    "thickness_window",
    "conductivity_window",
    "density_window",
    "specific_heat_capacity_window",
    "emissivity_window_external",
    "emissivity_window_internal",
    "transmissivity_window_external",
    "absorptivity_window_external",
    "reflectivity_window_external",
    "density_internal_mass",
    "specific_heat_capacity_internal_mass",
    "emissivity_internal_mass",
    "max_power_heating_system_air",
    "volume_hot_water_tank",
    "max_power_heating_system_water",
    "setpoint_temperature_heating_air",
    "setpoint_temperature_cooling_air",
    "profile_setpoint_temperature_heating_air",
    "profile_setpoint_temperature_cooling_air",
]
_OUTER_FIELDS = tuple(
    f"{field}_{facet}_outer"
    for facet in ("roof", "wall")
    for field in ("thickness", "conductivity", "density", "specific_heat_capacity")
)
ARCHETYPE_INPUTS = (
    *ARCHETYPE_REQUIRED_PARAMS,
    "fraction_heat_capacity_roof_external",
    *_OUTER_FIELDS,
)


def check_stebbs_blocks(
    site_name: str,
    *,
    enabled: bool,
    shared: Mapping[str, Any],
    stebbs_present: bool,
    archetype_present: bool,
) -> list[tuple[str, str]]:
    """Check whole blocks and boundary temperatures consumed without STEBBS.

    Returns ``(field, message)`` pairs; *field* is the site-relative path of
    the block or value refused (``stebbs``, ``building_archetype`` or
    ``stebbs.<key>``), so a caller can name the problem from it.
    """
    if enabled:
        return [
            (
                name,
                f"{site_name}: Required field '{name}' is missing when STEBBS is enabled",
            )
            for name, present in (
                ("stebbs", stebbs_present),
                ("building_archetype", archetype_present),
            )
            if not present
        ]
    if shared and not stebbs_present:
        return [(
            "stebbs",
            f"{site_name}: properties.stebbs cannot be null when active "
            f"storage-heat scheme consumes {', '.join(sorted(shared))}",
        )]
    return [
        (
            f"stebbs.{key}",
            f"{site_name}: stebbs.{key} ({value!r}) must be a finite number "
            "for active EHC/DyOHM boundary temperature",
        )
        for key, value in shared.items()
        if finite_float(value) is None
    ]


def check_ten_minute_keys(day: Any, label: str) -> tuple[dict[str, Any], str | None]:
    """Return a canonical copy or a labelled refusal without changing the input."""
    from ...core.profile import normalise_ten_minute_profile_mapping  # ruff: ignore[import-outside-top-level]

    if not isinstance(day, Mapping):
        return (
            {},
            f"{label} must be a mapping keyed by steps '1'..'144', got {type(day).__name__}.",
        )
    try:
        return normalise_ten_minute_profile_mapping(dict(day)), None
    except ValueError as exc:
        return {}, f"{label}: {exc}"


def check_active_profile_findings(profile: Any, label: str) -> list[tuple[str, str]]:
    """Return ``(subpath, message)`` pairs for both consumed days of *profile*.

    A non-mapping *profile* (such as ``[]``) gives one finding for the container
    with empty *subpath*. Missing days and missing-slot counts carry the day
    name; invalid slot values carry ``<day>.<slot>`` so distinct slot faults on
    the same day keep distinct identities across phases.
    """
    from ...core.profile import CANONICAL_TEN_MINUTE_KEYS  # ruff: ignore[import-outside-top-level]

    if not isinstance(profile, Mapping):
        return [
            (
                "",
                f"{label} ({profile!r}) must be a mapping of working_day and holiday "
                "10-minute profiles when STEBBS is enabled",
            )
        ]
    findings: list[tuple[str, str]] = []
    for day in ("working_day", "holiday"):
        raw = profile.get(day)
        if not isinstance(raw, Mapping):
            if raw is not None:  # The unconditional key rule owns supplied days.
                continue
            findings.append(
                (
                    day,
                    f"{label}.{day} must be a 10-minute mapping when STEBBS is enabled",
                )
            )
            continue
        slots, error = check_ten_minute_keys(raw, f"{label}.{day}")
        if error:  # The unconditional key rule owns malformed and colliding keys.
            continue
        missing = [key for key in CANONICAL_TEN_MINUTE_KEYS if key not in slots]
        if missing:
            findings.append(
                (
                    day,
                    f"{label}.{day}.{missing[0]} is missing "
                    f"({len(missing)} of 144 ten-minute slots missing when STEBBS is enabled)",
                )
            )
        first_null: tuple[str, Any] | None = None
        invalid_slots: list[tuple[str, Any]] = []
        for key, value in slots.items():
            if value is None:
                if not missing and first_null is None:
                    first_null = (key, value)
            elif finite_float(value) is None:
                invalid_slots.append((key, value))
        if first_null is not None:
            key, value = first_null
            findings.append(
                (
                    f"{day}.{key}",
                    f"{label}.{day}.{key} ({value!r}) must be a finite number when STEBBS is enabled",
                )
            )
        for key, value in invalid_slots:
            findings.append(
                (
                    f"{day}.{key}",
                    f"{label}.{day}.{key} ({value!r}) must be a finite number when STEBBS is enabled",
                )
            )
    return findings


def check_active_profile(profile: Any, label: str) -> list[str]:
    """Check both consumed days after canonicalising keys and numeric strings.

    A non-mapping *profile* (such as ``[]``) gives one error for the container.
    """
    return [message for _, message in check_active_profile_findings(profile, label)]


def missing_setpoint_message(key: str) -> str:
    """Name the archetype field in both model and catalogue diagnostics."""
    requirement = (
        "a mapping with daytype keys when setpointmethod == 2"
        if key.startswith("profile_")
        else "set when setpointmethod == 0 or 1"
    )
    return f"building_archetype.{key} must be {requirement}."


MISSING_ILLUMINANCE = "stebbs.threshold_lighting_illuminance must be provided when daylight_control is 1."
_RCMETHOD_RULE_ID = "rcmethod"


def _covered_missing_entry(
    key: str, capacitance: int | None, shading: int | None
) -> tuple[str, str, str] | None:
    """Return ``(rule_id, path, message)`` for inputs owned by other catalogue rules."""
    if "setpoint_temperature_" in key and key.endswith("_air"):
        return ("setpoint", f"building_archetype.{key}", missing_setpoint_message(key))
    if key in STEBBS_SHADING_REQUIRED_MODES and shading in {1, 2}:
        return (
            "internal_shading",
            f"stebbs.{key}",
            f"{stebbs_shading_requirements(shading)[key]}.",
        )
    if key in _OUTER_FIELDS:
        return (
            _RCMETHOD_RULE_ID,
            f"building_archetype.{key}",
            f"{key} must be provided and non-null when rcmethod == 2.",
        )
    if capacitance == 1 and key.startswith("fraction_heat_capacity_"):
        return (
            _RCMETHOD_RULE_ID,
            f"building_archetype.{key}",
            f"{key} must be explicitly provided when rcmethod == 1.",
        )
    if key == "threshold_lighting_illuminance":
        return (
            "daylight_control",
            "stebbs.threshold_lighting_illuminance",
            MISSING_ILLUMINANCE,
        )
    return None


def _covered_missing(key: str, capacitance: int | None, shading: int | None) -> str | None:
    """Messages for missing inputs already owned by other catalogue rules."""
    entry = _covered_missing_entry(key, capacitance, shading)
    return None if entry is None else entry[2]


def _unused_air_setpoints(setpoint: int | None) -> set[str]:
    """Exclude both forms when the catalogue delegates to the setpoint rule."""
    unused = set()
    for mode in ("heating", "cooling"):
        if setpoint is None or setpoint == 2:
            unused.add(f"setpoint_temperature_{mode}_air")
        if setpoint != 2:
            unused.add(f"profile_setpoint_temperature_{mode}_air")
    return unused


def check_stebbs_required_findings(
    stebbs: Mapping[str, Any] | None,
    archetype: Mapping[str, Any] | None,
    *,
    setpoint: int | None = 0,
    capacitance: int | None = None,
    include_covered: bool = True,
) -> list[tuple[str, str, str, str]]:
    """Return ``(rule_id, path, message, code)`` for missing required STEBBS inputs.

    *code* names the problem by the read condition of the missing field
    (:func:`~..read_conditions.absent_field_code`); for the one finding that
    lists several fields it is ``field.needed_by_scheme`` when any of them is
    read only under a selected option.
    """
    wwr = archetype.get("ratio_window_to_wall") if archetype is not None else None
    shading = stebbs.get("internal_shading") if stebbs is not None else None
    excluded = set()
    if archetype is None:
        # Without WWR neither wall nor window convection is known to be active.
        excluded.update(
            f"convection_coefficient_{facet}_{side}"
            for facet in ("wall", "window")
            for side in ("internal", "external")
        )
    elif wwr in {0, 1}:
        facet = "window" if wwr == 0 else "wall"
        excluded.update({
            f"convection_coefficient_{facet}_internal",
            f"convection_coefficient_{facet}_external",
            f"emissivity_{facet}_external",
            f"emissivity_{facet}_internal",
            f"transmissivity_{facet}_external",
            f"absorptivity_{facet}_external",
            f"reflectivity_{facet}_external",
            f"thickness_{facet}",
            f"conductivity_{facet}",
            f"density_{facet}",
            f"specific_heat_capacity_{facet}",
        })
    if stebbs is not None and stebbs.get("daylight_control") == 0:
        excluded.add("threshold_lighting_illuminance")
    if shading in {0, 1, 2}:
        excluded.update(
            STEBBS_SHADING_REQUIRED_MODES.keys()
            - stebbs_shading_requirements(shading).keys()
        )
    excluded.update(_unused_air_setpoints(setpoint))

    required = list(ARCHETYPE_REQUIRED_PARAMS)
    if capacitance is None and not include_covered:
        excluded.add("fraction_heat_capacity_wall_external")
    elif capacitance == 1:
        required.append("fraction_heat_capacity_roof_external")
    elif capacitance == 2:
        # Both outer layers and wall bulk inputs are consumed even at WWR = 1.
        required.extend(_OUTER_FIELDS)
        excluded.difference_update(STEBBS_PARAMETERISED_WALL_BULK_REQUIRED)

    missing: list[str] = []
    missing_paths: list[str] = []
    entries: list[tuple[str, str, str, str]] = []
    for name, block, fields in (
        ("stebbs", stebbs, STEBBS_REQUIRED_PARAMS),
        ("building_archetype", archetype, required),
    ):
        if block is None:
            continue
        for key in fields:
            if key in excluded or block.get(key) is not None:
                continue
            covered = _covered_missing_entry(key, capacitance, shading)
            if covered is None:
                missing.append(key)
                missing_paths.append(f"{name}.{key}")
            elif include_covered:
                entries.append((*covered, absent_field_code(covered[1])))
    if missing:
        sections = {p.partition(".")[0] for p in missing_paths}
        summary_path = next(iter(sections)) if len(sections) == 1 else "properties"
        entries.append((
            "stebbs_required_parameters",
            summary_path,
            f"Missing required STEBBS parameters: {', '.join(missing)} (required when STEBBS is enabled)",
            absent_fields_code(missing_paths),
        ))
    return entries


def check_stebbs_required(
    stebbs: Mapping[str, Any] | None,
    archetype: Mapping[str, Any] | None,
    *,
    setpoint: int | None = 0,
    capacitance: int | None = None,
    include_covered: bool = True,
) -> list[str]:
    """Check presence independently of radiation sums, binary flow and metabolism values.

    Model callers also need the existing setpoint, shading, daylight and
    capacitance refusals. The catalogue emits those under their own rules.
    """
    return [
        message
        for _, _, message, _ in check_stebbs_required_findings(
            stebbs,
            archetype,
            setpoint=setpoint,
            capacitance=capacitance,
            include_covered=include_covered,
        )
    ]
