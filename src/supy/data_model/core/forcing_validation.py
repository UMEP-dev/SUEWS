"""Cross-checks between physics options and loaded forcing columns (gh#1372).

The helper is intentionally a plain function rather than a Pydantic
``model_validator`` because Pydantic validators run at config-construction
time, before the forcing file has been loaded. Call this helper from the
simulation orchestration layer once both the resolved physics options and
the forcing column set are available.
"""

from __future__ import annotations

from enum import Enum
from typing import Any

from ..forcing import FORCING_REGISTRY
from .field_names import bridge_columns
from .physics_families import read_physics_key
from .physics_written import model_physics_setting, option_code

_PHYSICS_REQUIRED_FORCING = FORCING_REGISTRY.current_requirements

LAI_VEG_COLUMNS = FORCING_REGISTRY.per_landcover_columns["lai"]
# Per-land-cover external water-use forcing columns, named with the same
# `wuh_<suffix>` convention users write in their forcing files (see
# supy._load.WUH_LANDCOVER_SUFFIXES). Each falls back to the bulk `wuh`
# column when its per-surface column is absent, mirroring LAI_VEG_COLUMNS.
WUH_SURF_COLUMNS = FORCING_REGISTRY.per_landcover_columns["wuh"]


def _resolve(value: Any) -> Any:
    """Unwrap RefValue-style ``{value: ...}`` mappings and ``.value`` attributes."""
    if isinstance(value, dict) and "value" in value:
        return _resolve(value["value"])
    if isinstance(value, (list, tuple, set, frozenset)):
        return type(value)(_resolve(item) for item in value)
    if isinstance(value, Enum):
        return _resolve(value.value)
    if hasattr(value, "value"):
        inner = value.value
        if inner is value:
            return value
        return _resolve(inner)
    return value


def _option_values(value: Any) -> tuple[Any, ...]:
    """Return scalar or per-grid selector values as an aligned tuple."""
    resolved = _resolve(value)
    if isinstance(resolved, (list, tuple, set, frozenset)):
        return tuple(resolved)
    if hasattr(resolved, "tolist"):
        converted = resolved.tolist()
        if isinstance(converted, list):
            return tuple(converted)
    return (resolved,)


def matching_requirement_conditions(
    physics: Any,
    conditions: dict[str, tuple[int, ...]],
) -> dict[str, int] | None:
    """Return one same-grid condition match, broadcasting scalar selectors."""
    values_by_name: dict[str, tuple[Any, ...]] = {}
    for name in conditions:
        value = (
            physics.get(name)
            if isinstance(physics, dict)
            else getattr(physics, name, None)
        )
        if value is None:
            return None
        values_by_name[name] = _option_values(value)

    row_count = max(len(values) for values in values_by_name.values())
    if any(len(values) not in {1, row_count} for values in values_by_name.values()):
        return None

    for index in range(row_count):
        row = {
            name: values[0] if len(values) == 1 else values[index]
            for name, values in values_by_name.items()
        }
        if all(row[name] in allowed for name, allowed in conditions.items()):
            return row
    return None


def chosen_codes(
    physics: Any,
) -> tuple[dict[str, tuple[int | None, ...]], dict[str, str]]:
    """Return the number of each option that asks for observations.

    Parameters
    ----------
    physics : ModelPhysics or mapping
        Each option under any name that ``read_physics_key`` takes, in any form that
        is read. A list holds one value for each grid.

    Returns
    -------
    dict
        The numbers by the field of today. An option that is not there is left out.
    dict
        The old column name of each option that was read under it.
    """
    if hasattr(physics, "model_dump"):
        physics = physics.model_dump(mode="python")
    columns = bridge_columns("ModelPhysics")
    codes, old_names = {}, {}
    for field in {
        name for rule in FORCING_REGISTRY.requirement_rules for name in rule.conditions
    }:
        try:
            chosen = read_physics_key(physics, field)
        except ValueError:  # It names no method, which loading refuses.
            continue
        if chosen is None:
            continue
        codes[field] = tuple(
            option_code(field, value) for value in _option_values(chosen)
        )
        # The reader takes the old column name before any other, save that of the field.
        old = columns.get(field)
        if old in physics and field not in physics:
            old_names[field] = old
    return codes, old_names


def _forcing_columns(forcing: Any) -> set[str]:
    if hasattr(forcing, "columns"):
        return {str(col).lower() for col in forcing.columns}
    return {str(col).lower() for col in forcing}


def _columns_by_lower(forcing: Any) -> dict[str, Any]:
    if hasattr(forcing, "columns"):
        return {str(col).lower(): col for col in forcing.columns}
    return {str(col).lower(): col for col in forcing}


def valid_rows(series: Any) -> Any:
    """Return an array that is True for each row with a finite observation."""
    import numpy as np
    import pandas as pd

    from ...util._missing import as_floats, without_value

    numeric = as_floats(pd.to_numeric(series, errors="coerce"))
    return (~without_value(numeric) & np.isfinite(numeric)).to_numpy()


def _series_has_valid_data(series: Any) -> bool:
    """Return True only when every row is non-missing/non-sentinel."""
    return bool(valid_rows(series).all())


def _column_has_valid_data(forcing: Any, col: str) -> bool:
    """Return True if ``col`` exists and has no missing/sentinel rows."""
    if not hasattr(forcing, "columns"):
        return True

    columns_by_lower = _columns_by_lower(forcing)
    source_col = columns_by_lower.get(col)
    if source_col is None:
        return False

    return _series_has_valid_data(forcing[source_col])


#: Why a run can lack observed ``sm`` at its ends though the file has no gap.
SM_ONLY_BETWEEN = (
    "Observed sm is interpolated to the model time step only between valid observations "
    "and is never extrapolated, so model steps before the first or after the last valid "
    "observation have no value"
)


def _missing_rows_summary(forcing: Any, col: str) -> str:
    """Describe which rows of ``col`` are missing, for the mismatch message."""
    import numpy as np

    if not hasattr(forcing, "columns"):
        return ""
    source_col = _columns_by_lower(forcing).get(col)
    if source_col is None:
        return ""
    valid = valid_rows(forcing[source_col])
    missing_index = forcing.index[~valid]
    if len(missing_index) == 0:
        return ""
    if not valid.any():
        return " (every row is missing)"
    detail = (
        f" ({len(missing_index)} of {len(valid)} row(s) missing, first "
        f"{missing_index[0]}, last {missing_index[-1]})"
    )
    if col == "sm":
        first_valid = forcing.index[np.flatnonzero(valid)[0]]
        last_valid = forcing.index[np.flatnonzero(valid)[-1]]
        if not valid[0] or not valid[-1]:
            detail += (
                f". {SM_ONLY_BETWEEN}. Start "
                f"the run at or after {first_valid} and end it at or before "
                f"{last_valid}, or extend the forcing to cover the run period"
            )
        else:
            detail += (
                ". Observed sm must be gap-free over the run period; fill the gaps "
                "in the forcing before running"
            )
    return detail


def _lai_validity_issue(forcing: Any) -> str | None:
    """Return the validation issue reason for laimethod=0, or None."""
    columns_by_lower = _columns_by_lower(forcing)
    bulk_lai_col = columns_by_lower.get("lai")
    source_cols: list[Any] = []
    for lai_col in LAI_VEG_COLUMNS:
        source_col = columns_by_lower.get(lai_col, bulk_lai_col)
        if source_col is None:
            return "missing"
        source_cols.append(source_col)

    if not hasattr(forcing, "columns"):
        return None

    for source_col in dict.fromkeys(source_cols):
        if not _series_has_valid_data(forcing[source_col]):
            return "all_missing"
    return None


def _wuh_validity_issue(forcing: Any) -> str | None:
    """Return the validation issue reason for water_use=1, or None."""
    columns_by_lower = _columns_by_lower(forcing)
    bulk_wuh_col = columns_by_lower.get("wuh")
    source_cols: list[Any] = []
    for wuh_col in WUH_SURF_COLUMNS:
        source_col = columns_by_lower.get(wuh_col, bulk_wuh_col)
        if source_col is None:
            return "missing"
        source_cols.append(source_col)

    if not hasattr(forcing, "columns"):
        return None

    for source_col in dict.fromkeys(source_cols):
        if not _series_has_valid_data(forcing[source_col]):
            return "all_missing"
    return None


def validate_forcing_columns_against_physics(
    forcing_columns: Any,
    physics: Any,
) -> None:
    """Raise ``ValueError`` for forcing data missing from a physics path.

    The check runs after both the physics configuration and forcing columns
    have been resolved.

    Parameters
    ----------
    forcing_columns : Any
        Either the loaded forcing DataFrame or an iterable of column
        names. DataFrames allow both presence and all-missing sentinel
        checks; iterables only allow case-insensitive presence checks.
    physics : Any
        Object exposing ``.net_radiation`` (and other physics fields as
        the mapping grows). Each attribute may be a bare int, a
        RefValue-style mapping, or any object exposing ``.value``.

    Raises
    ------
    ValueError
        Lists every missing (column, physics field, value) triple found.
    """
    if missing := list_unmet_requirements(forcing_columns, physics):
        raise ValueError(f"physics/forcing mismatch: {'; '.join(missing)}")


def list_unmet_requirements(forcing_columns: Any, physics: Any) -> list[str]:
    """Return a text on each column that an option needs and that is not complete.

    The parameters are those of :func:`validate_forcing_columns_against_physics`.
    """
    available = _forcing_columns(forcing_columns)
    missing: list[tuple[str, str, str]] = []
    for rule in FORCING_REGISTRY.requirement_rules:
        matched = matching_requirement_conditions(physics, rule.conditions)
        if matched is None:
            continue
        condition = " and ".join(
            model_physics_setting(name, value) for name, value in matched.items()
        )
        required_cols = tuple(name.casefold() for name in rule.alternatives[0])
        for col in required_cols:
            if col.lower() == "lai":
                reason = _lai_validity_issue(forcing_columns)
                if reason is not None:
                    missing.append((condition, col, reason))
            elif col.lower() == "wuh":
                reason = _wuh_validity_issue(forcing_columns)
                if reason is not None:
                    missing.append((condition, col, reason))
            elif col.lower() not in available:
                missing.append((condition, col, "missing"))
            elif not _column_has_valid_data(forcing_columns, col.lower()):
                missing.append(
                    (
                        condition,
                        col,
                        "all_missing" + _missing_rows_summary(forcing_columns, col.lower()),
                    )
                )
    return [
        f"forcing column '{col}' is required when {condition}"
        if reason == "missing"
        else f"forcing column '{col}' must contain valid data when {condition}"
        + reason.removeprefix("all_missing")
        for condition, col, reason in missing
    ]
