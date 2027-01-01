# functions to check validity of forcing and state DataFrames
# import yaml
# yaml.warnings({'YAMLLoadWarning': False})
import json
from pathlib import Path
from typing import Dict, List, Tuple

import numpy as np
import pandas as pd

from ._env import logger_supy, trv_supy_module
from ._load import (
    CANONICAL_FORCING_COLUMNS,
    _is_per_landcover_column,
    dict_var_type_forcing,
    set_var_use,
)
from ._run_period import _forcing_step
from .data_model.core.forcing_validation import matching_requirement_conditions
from .data_model.core.physics_written import model_physics_setting
from .data_model.forcing import FORCING_REGISTRY

LAI_VEG_COLUMNS = FORCING_REGISTRY.per_landcover_columns["lai"]


# the check list file with ranges and logics
# path_rules_indiv = path_supy_module / "checker_rules_indiv.json"
path_rules_indiv = trv_supy_module.joinpath("checker_rules_indiv.json")


# opening the check list file
def load_rules(path_rules) -> Dict:
    with open(path_rules, encoding="utf-8") as cf:
        dict_rules = json.load(cf)

    # making the keys lowercase to be consistent with supy
    dict_rules_lower = {}
    for key in dict_rules.keys():
        # for some reason pop() did not work here!!
        dict_rules_lower[key.lower()] = dict_rules[key]

    return dict_rules_lower


# store rules as a dict
dict_rules_indiv = load_rules(path_rules_indiv)

_FORCING_RUNTIME_RULES = {
    name.casefold(): {
        "cat": "grid",
        "logic": "range",
        "optional": name not in FORCING_REGISTRY.baseline_driver_columns,
        "param": {
            "min": "-inf" if lower is None else lower,
            "max": "inf" if upper is None else upper,
        },
        "unit": unit or "unresolved",
    }
    for name, (lower, upper, unit) in FORCING_REGISTRY.runtime_validation_ranges.items()
}
_FORCING_RUNTIME_RULES.update({
    variable.name.casefold(): {
        "cat": "grid",
        "logic": "range",
        "optional": True,
        "param": {
            "min": (
                "-inf"
                if variable.validation_range[0] is None
                else variable.validation_range[0] * variable.runtime_scale
            ),
            "max": (
                "inf"
                if variable.validation_range[1] is None
                else variable.validation_range[1] * variable.runtime_scale
            ),
        },
        "unit": variable.runtime_unit or variable.unit or "unresolved",
    }
    for variable in FORCING_REGISTRY.variables
    if variable.fallback is not None and variable.validation_range is not None
})


_RUNTIME_SCALED_VARIABLES = {
    variable.name.casefold(): variable
    for variable in FORCING_REGISTRY.runtime_scaled_variables
}


def _is_water_use(var: str) -> bool:
    """Return True for observed water use, in which only -999 itself is missing."""
    return var.lower() == "wuh" or var.lower().startswith("wuh_")


# checking the range of each parameter
def check_range(ser_to_check: pd.Series, rule_var: dict) -> Tuple:
    var = ser_to_check.name.lower()

    min_v = rule_var[var]["param"]["min"]
    max_v = rule_var[var]["param"]["max"]
    min_v = -np.inf if isinstance(min_v, str) else min_v
    max_v = np.inf if isinstance(max_v, str) else max_v
    description = ""
    is_accepted_flag = True
    try:
        flag_optional = rule_var[var]["optional"]
    except KeyError:
        flag_optional = True

    # if the parameter is optional and not set, it is accepted
    from .util._missing import as_floats, without_value

    # Observed water use is consumed by the kernel with an exact -999
    # sentinel check. Do not let other large negative values pass as missing.
    is_wuh = _is_water_use(var)
    missing = without_value(ser_to_check, exact=is_wuh)
    numbers = as_floats(ser_to_check).mask(missing)
    flagged = ~numbers.between(min_v, max_v) | ~np.isfinite(numbers)
    if flag_optional or is_wuh:
        flagged &= ~missing
    n_flag = flagged.sum()
    if n_flag > 0:
        is_accepted_flag = False
        # The positions are those of the column as it was given.
        ind = np.flatnonzero(flagged).tolist()

        # Variables whose file unit differs from the in-memory unit (pressure:
        # kPa in a file, hPa here) are checked in the in-memory unit; the
        # message states both so a file author and a DataFrame author can each
        # read it (gh#1547).
        runtime_scaled = _RUNTIME_SCALED_VARIABLES.get(var)

        # Special message for wind speed, which speaks of low values alone
        is_low_wind = var == "u" and not (numbers > max_v).any()
        if is_low_wind:
            n_low = (numbers < min_v).sum()
            counts = [f"{n_low} values below {min_v} m/s"] if n_low else []
            if n_flag > n_low:
                counts.append(f"{n_flag - n_low} row(s) without a value")
            description = (
                f"Wind speed (`U`) must be >= {min_v} m/s to avoid division by zero "
                f"errors in atmospheric calculations. {' and '.join(counts)} "
                f"found at:\n {ind}"
            )
            suggestion = (
                f"Set all wind speed values < {min_v} m/s to {min_v} m/s. "
                f"This is required for numerical stability in SUEWS."
            )
        elif runtime_scaled is not None:
            file_min, file_max = (
                runtime_scaled.to_file_unit(bound) for bound in (min_v, max_v)
            )
            description = (
                f"`{var}` should be between [{min_v:g}, {max_v:g}] "
                f"{runtime_scaled.runtime_unit} in memory, which is "
                f"[{file_min:g}, {file_max:g}] {runtime_scaled.unit} in a forcing "
                f"file (converted on load); {n_flag} outliers are found at:\n {ind}"
            )
        else:
            description = (
                f"`{var}` should be between [{min_v}, {max_v}] but {n_flag} "
                f"outliers are found at:\n {ind}"
            )
    if not is_accepted_flag:
        is_accepted = is_accepted_flag
        if not is_low_wind:
            suggestion = "change the parameter to fall into the acceptable range"
    else:
        is_accepted = is_accepted_flag
        suggestion = ""

    return var, is_accepted, description, suggestion


def check_zd_zh(var, values, cr):
    return 0


# check if a valid method is set
def check_method(ser_to_check: pd.Series, rule_var: dict) -> Tuple:
    var = ser_to_check.name.lower()

    list_val = rule_var[var]["param"]["allowed"]
    description = ""

    is_accepted_flag = False
    for value in np.nditer(list(ser_to_check.values)):
        if value in list_val:
            is_accepted_flag = True
        else:
            description = f"`{var}` should be one of {list_val} but is set as `{value}`"

    if not is_accepted_flag:
        is_accepted = is_accepted_flag
        suggestion = "change the parameter to an allowed value"
    else:
        is_accepted = is_accepted_flag
        suggestion = ""

    return var, is_accepted, description, suggestion


# # checks for suews parameters
# def check_var_suews(var, values, cr, df_sum):

#     logic = cr[var]['logic']

#     if logic == 'range':
#         out_list = check_range(var, values, cr)
#     elif logic == 'zd-zh':
#         out_list = check_zd_zh(var, values, cr)

#     df_sum.loc[len(df_sum)] = out_list

#     return df_sum
list_col_forcing = list(dict_var_type_forcing.keys())


# Requirements mapping: links physics options to required forcing columns
# Format: (physics_option_name, option_value): [list of required columns]
# Reference: https://docs.suews.io/stable/inputs/tables/RunControl/RunControl.html
# and https://docs.suews.io/stable/inputs/forcing-data.html
FORCING_REQUIREMENTS = FORCING_REGISTRY.legacy_requirements


def _matches_option_value(actual_value, option_value) -> bool:
    """Return True if ``actual_value`` selects ``option_value``.

    ``actual_value`` is typically a scalar (single-grid or global config) but
    can also be an iterable of per-grid values produced by
    ``_physics_dict_from_df_state`` when the legacy multi-grid df_state path is
    validated. The trigger applies if any grid sets the option to the value
    that requires the forcing column.
    """
    if isinstance(actual_value, (list, tuple, set, frozenset)):
        return option_value in actual_value
    return actual_value == option_value


def _invalid_required_data_mask(series: pd.Series) -> pd.Series:
    """Return rows that cannot satisfy an active forcing requirement."""
    from .util._missing import as_floats, without_value

    numeric = as_floats(pd.to_numeric(series, errors="coerce"))
    return without_value(numeric) | ~np.isfinite(numeric)


def _observed_lai_source_columns(
    df_forcing: pd.DataFrame,
) -> tuple[list[tuple[str, str]], list[str]]:
    """Return effective observed-LAI source columns for EveTr, DecTr, Grass."""
    columns_by_lower = {str(col).lower(): col for col in df_forcing.columns}
    bulk_lai_col = columns_by_lower.get("lai")
    sources: list[tuple[str, str]] = []
    missing: list[str] = []
    for lai_col in LAI_VEG_COLUMNS:
        source_col = columns_by_lower.get(lai_col, bulk_lai_col)
        if source_col is None:
            missing.append(lai_col)
        else:
            sources.append((lai_col, source_col))
    return sources, missing


def _check_observed_lai_nonneg(
    df_forcing: pd.DataFrame, list_issues: list, lai_col: str = "lai"
) -> bool:
    """Reject missing or negative effective LAI rows for ``laimethod=0``.

    Under the observed-LAI path every timestep must carry a finite,
    non-negative observation (``lai >= 0``). A genuine zero observation
    is valid and passes through the runtime unchanged. Any missing value,
    strictly negative value, or sentinel placeholder — including ``NaN``
    and the ``-999`` missing sentinel
    (and anything at or below ``SUEWS_MISSING_THRESHOLD``) — is refused:
    users who cannot observe every timestep should use ``leaf_area_index: modelled``
    or gap-fill their forcing.

    Parameters
    ----------
    df_forcing : pd.DataFrame
        Forcing DataFrame. Must contain ``lai_col``.
    list_issues : list
        Issue accumulator; a single summary message is appended when
        invalid rows are present.

    Returns
    -------
    bool
        ``True`` when invalid rows were found and an issue was appended,
        ``False`` otherwise.
    """
    from .util._missing import SUEWS_MISSING_THRESHOLD, as_floats, without_value

    ser_lai = as_floats(pd.to_numeric(df_forcing[lai_col], errors="coerce"))

    # Each row counts under one heading only.
    mask_missing = ser_lai.isna()
    mask_nonfinite = ~np.isfinite(ser_lai) & ~mask_missing
    mask_sentinel = without_value(ser_lai) & np.isfinite(ser_lai)
    mask_negative = (ser_lai < 0.0) & np.isfinite(ser_lai) & ~mask_sentinel
    mask_invalid = mask_missing | mask_nonfinite | mask_sentinel | mask_negative
    n_invalid = int(mask_invalid.sum())
    if n_invalid == 0:
        return False

    n_missing = int(mask_missing.sum())
    n_sentinel = int(mask_sentinel.sum())
    n_physically_invalid = int(mask_negative.sum())

    parts = []
    if n_missing > 0:
        parts.append(f"{n_missing} row(s) with missing/NaN values")
    if mask_nonfinite.any():
        parts.append(f"{int(mask_nonfinite.sum())} row(s) with infinite values")
    if n_sentinel > 0:
        parts.append(
            f"{n_sentinel} row(s) with a missing sentinel (at or below "
            f"{SUEWS_MISSING_THRESHOLD:g})"
        )
    if n_physically_invalid > 0:
        parts.append(
            f"{n_physically_invalid} row(s) with negative values in "
            f"({SUEWS_MISSING_THRESHOLD:g}, 0)"
        )

    sample_rows = [
        f"{ts}={'nan' if pd.isna(val) else f'{val:g}'}"
        for ts, val in ser_lai[mask_invalid].head(5).items()
    ]
    sample_note = ", ".join(sample_rows)
    if n_invalid > len(sample_rows):
        sample_note += f", ... (+{n_invalid - len(sample_rows)} more)"

    setting = model_physics_setting("laimethod", 0)
    str_issue = (
        f"Physics option '{setting}' requires every '{lai_col}' forcing value "
        f"to be a non-missing, non-negative observation (>= 0); "
        f"NaN, -999 and other sentinels are not permitted on this path. "
        f"Found {n_invalid} invalid row(s): "
        f"{'; '.join(parts)}. First offenders: {sample_note}. "
        f"Use 'leaf_area_index: modelled' or gap-fill the effective LAI source with non-negative "
        f"observations. See documentation: "
        f"https://docs.suews.io/stable/inputs/tables/RunControl/scheme_options.html"
    )
    list_issues.append(str_issue)
    return True


class ForcingCadenceError(ValueError):
    """Prepared forcing cannot supply one interval per model step."""


def validate_forcing_cadence(index: pd.Index, tstep: int) -> None:
    """Check prepared forcing before slicing; never infer cadence from a median.

    One row without frequency metadata has no measurable interval, so retains
    the existing model-timestep fallback. Two rows suffice otherwise. Inspect
    the full prepared index so a one-row run cannot hide a stale cadence.
    """
    if not isinstance(index, pd.DatetimeIndex) or index.empty:
        # Leave invalid index types and empty forcing to their existing checks.
        return
    step = _forcing_step(index)
    guidance = (
        "Reload the original forcing with update_forcing(original_data_or_path) "
        "after updating model.control.tstep; do not reload already resampled forcing. "
        "If the original input is finer than the model timestep, reloading alone "
        "cannot resolve this: choose a matching timestep or explicitly aggregate "
        "the original data using appropriate rules for each variable before loading. "
        "No automatic aggregation is performed."
    )
    if step is None:
        if len(index) > 1:
            raise ForcingCadenceError(
                "Prepared forcing has irregular or non-increasing intervals; "
                f"configured model.control.tstep is {tstep} s. {guidance}"
            )
        return
    if step != pd.Timedelta(seconds=tstep):
        raise ForcingCadenceError(
            f"Prepared forcing interval is {step.total_seconds():g} s, but "
            f"configured model.control.tstep is {tstep} s. {guidance}"
        )


def _range_rules(var: str) -> dict | None:
    """Return the table of limits that holds a forcing column, None without one."""
    if var in {"iy", "id", "it", "imin", "isec"}:
        return None
    for rules in (_FORCING_RUNTIME_RULES, dict_rules_indiv):
        if var.lower() in rules:
            return rules
    return None


def _clipped(column: pd.Series, rules: dict) -> pd.Series:
    """Return a column with each value outside its limits set to the nearest limit.

    A row without a value stays one: there is nothing in it to clip. Every other row
    keeps what it holds, and the column its type if that can hold the limit.
    """
    from .util._missing import (  # ruff: ignore[import-outside-top-level]
        SUEWS_MISSING,
        as_dense,
        as_floats,
        without_value,
    )

    column = as_dense(column)
    limits = rules[column.name.lower()]["param"]
    is_wuh = _is_water_use(column.name)
    held = as_floats(column).to_numpy()
    # "-inf" and "inf" stand for no limit.
    clipped = np.clip(held, float(limits["min"]), float(limits["max"]))
    if is_wuh:
        # The model knows one mark only for observed water use.
        clipped[~np.isfinite(held)] = SUEWS_MISSING
    missing = without_value(column, exact=is_wuh).to_numpy()
    rows = np.flatnonzero(~missing & (clipped != held))
    values = clipped[rows]

    repaired = column.copy()
    type_held = getattr(column.dtype, "numpy_dtype", column.dtype)
    with np.errstate(invalid="ignore"):
        is_exact = (values.astype(type_held) == values).all()
    if not is_exact:
        is_nullable = pd.api.types.is_extension_array_dtype(column.dtype)
        repaired = repaired.astype("Float64" if is_nullable else float)
    repaired.iloc[rows] = values
    return repaired


def _clip_outliers(df_forcing: pd.DataFrame) -> pd.DataFrame:
    """Return a copy with the values outside the limits set to the nearest limit."""
    clipped = df_forcing.copy()
    for var in df_forcing.columns:
        rules = _range_rules(var)
        if rules is not None and not check_range(df_forcing[var], rules)[1]:
            clipped[var] = _clipped(df_forcing[var], rules)
    return clipped


def check_forcing(
    df_forcing: pd.DataFrame,
    fix=False,
    physics=None,
    lai_bounds=None,
):
    """Check forcing data, and with *fix* clip the values outside the limits.

    Parameters
    ----------
    df_forcing : pd.DataFrame
        Forcing in the units that the model uses.
    fix : bool, optional
        Return a copy in which each value outside the limits of its column is set to
        the nearest limit. A row without a value stays as it is, and the log says
        which faults are left. A column of whole numbers becomes one of floats where
        its type cannot hold the limit.
    physics : dict, optional
        Physics options. The observations that they need are then checked too.
    lai_bounds : optional
        Accepted for compatibility and not used.

    Returns
    -------
    list of str, pd.DataFrame or None
        With *fix*, the forcing. Without it, the faults, or None where there are none.
    """
    logger_supy.info("SuPy is validating `df_forcing`...")
    list_issues = _forcing_issues(df_forcing, physics)
    if not list_issues:
        logger_supy.info("All checks for `df_forcing` passed!")
        return df_forcing.copy() if fix else None
    if not fix:
        logger_supy.error("\n".join(["Issues found in `df_forcing`:", *list_issues]))
        return list_issues
    clipped = _clip_outliers(df_forcing)
    left = _forcing_issues(clipped, physics)
    if left:
        logger_supy.warning(
            "\n".join([
                "Each value outside its limits is set to the nearest limit, where there "
                "is one. These issues are left in the data returned:",
                *left,
            ])
        )
    else:
        logger_supy.info("detected issues have been fixed by clipping off outliers")
    return clipped


def _forcing_issues(df_forcing: pd.DataFrame, physics=None) -> list[str]:
    """Return what is wrong with forcing data, an empty list where nothing is."""
    from supy.data_model.core.field_names import bridge_columns  # ruff: ignore[import-outside-top-level]

    # Observed LAI is deliberately not compared against LAImin/LAImax:
    # under ``laimethod=0`` it passes through after non-negative validation.
    # collect issues
    list_issues = []
    # check the following:
    # 1. correct columns
    col_df = df_forcing.columns
    # 1.1 all canonical user-facing columns must be present (gh#1413).
    # The reference list is CANONICAL_FORCING_COLUMNS (24 names), not
    # ``list_col_forcing``: the latter is keyed off the internal
    # ``dict_var_type_forcing`` resampling table and inadvertently
    # included ``isec``, which the named-column reader does not produce.
    set_diff = set(CANONICAL_FORCING_COLUMNS).difference(col_df)
    if len(set_diff) > 0:
        str_issue = f"Missing columns found: {sorted(set_diff)}"
        list_issues.append(str_issue)
    # 1.2 forcing is matched by column name, not by position (gh#1372,
    # gh#1378). Per-landcover extras (``lai_<surface>``,
    # ``wuh_<surface>``) are appended after the canonical 24 columns,
    # so the legacy positional ``zip`` produced false negatives. Flag
    # any column that is neither canonical nor a whitelisted per-LC
    # extra.
    unknown_cols = [
        col
        for col in col_df
        if col not in CANONICAL_FORCING_COLUMNS
        and col != "isec"
        and not _is_per_landcover_column(col)
    ]
    if unknown_cols:
        str_issue = f"Unknown forcing columns: {unknown_cols}"
        list_issues.append(str_issue)

    # 2. valid timestamps:
    ind_df = df_forcing.index
    # 2.1 must be a temporal index
    if not isinstance(ind_df, pd.DatetimeIndex):
        str_issue = f"Index must be {pd.DatetimeIndex}"
        list_issues.append(str_issue)
    # 2.2 no duplicates
    if ind_df.has_duplicates:
        ind_dup = ind_df[ind_df.duplicated()]
        str_issue = f"Timestamps have duplicates: {ind_dup}"
        list_issues.append(str_issue)

    # 2.3 monotonically increasing
    if not ind_df.is_monotonic_increasing:
        str_issue = f"Timestamps must be monotonically increasing"
        list_issues.append(str_issue)

    # 2.4 must have a valid `freq` attribute
    if hasattr(ind_df, "freq"):
        if ind_df.freq is None:
            str_issue = f"Temporal index must have a valid `freq`"
            list_issues.append(str_issue)
    else:
        str_issue = f"Temporal index must have `freq` attribute"
        list_issues.append(str_issue)

    # 3. valid physical ranges
    for var in col_df:
        # gh#1372 review: skip the time columns and any column that does not have
        # a range rule registered, such as one that the model does not know.
        rules = _range_rules(var)
        if rules is None:
            continue
        res_check = check_range(df_forcing[var], rules)
        if not res_check[1]:
            list_issues.append(res_check[2])

    # 4. check physics-specific requirements if physics dict is provided
    if physics is not None:
        for (option_name, option_value), required_cols in FORCING_REQUIREMENTS.items():
            # Get the actual value from physics dict
            if option_name in physics:
                actual_value = physics[option_name]

                # Handle dict with 'value' key (YAML structure)
                if isinstance(actual_value, dict) and "value" in actual_value:
                    actual_value = actual_value["value"]

                # Handle RefValue wrappers (objects with .value attribute)
                if hasattr(actual_value, "value"):
                    actual_value = actual_value.value

                # Handle enum types
                if hasattr(actual_value, "__class__") and hasattr(
                    actual_value.__class__, "__name__"
                ):
                    if "Enum" in str(actual_value.__class__.__bases__):
                        actual_value = actual_value.value

                # Check if this physics option requires specific columns.
                # ``actual_value`` is a scalar for single-grid configs but can be
                # an iterable of per-grid values on the legacy df_state path —
                # treat the requirement as active if any grid selects the
                # option value that triggers it.
                if _matches_option_value(actual_value, option_value):
                    is_observed_lai = option_name == "laimethod" and option_value == 0
                    # Under laimethod=0 the completeness/non-negative check
                    # is strictly stronger than the generic "all-missing"
                    # rejection — it runs first and shadows the per-column
                    # loop for the ``lai`` column.
                    if is_observed_lai:
                        lai_sources, missing_lai = _observed_lai_source_columns(
                            df_forcing
                        )
                        if missing_lai:
                            str_issue = (
                                "Physics option "
                                f"'{model_physics_setting(option_name, option_value)}' "
                                "requires an effective LAI source for every vegetation "
                                "class (lai_evetr, lai_dectr, lai_grass), "
                                "using a per-vegetation column when present "
                                "and bulk 'lai' otherwise. Missing source(s): "
                                f"{missing_lai}."
                            )
                            list_issues.append(str_issue)
                        checked_sources = set()
                        for _, lai_col in lai_sources:
                            if lai_col in checked_sources:
                                continue
                            checked_sources.add(lai_col)
                            _check_observed_lai_nonneg(
                                df_forcing, list_issues, lai_col=lai_col
                            )
                    for col in required_cols:
                        if col in df_forcing.columns:
                            # Under laimethod=0 the completeness/non-negative
                            # helper already diagnoses the ``lai`` column —
                            # skip the generic "all-missing" check to avoid
                            # duplicate issues.
                            if is_observed_lai and col == "lai":
                                continue
                            invalid_mask = _invalid_required_data_mask(df_forcing[col])
                            n_invalid = int(invalid_mask.sum())

                            if n_invalid:
                                # Add helpful note for emissionsmethod about setting to zero
                                if (
                                    option_name == bridge_columns("ModelPhysics")["emissions"]
                                    and option_value == 0
                                ):
                                    extra_help = " If you do not want to include QF in the surface energy balance calculation, set values to zero in the forcing file instead of -999."
                                else:
                                    extra_help = ""

                                str_issue = (
                                    f"Physics option '{option_name}={option_value}' requires "
                                    f"valid data in every row of column '{col}', but "
                                    f"{n_invalid} row(s) contain missing, non-numeric, or "
                                    f"sentinel values. Please provide valid forcing data or change "
                                    f"the physics option.{extra_help} "
                                    f"See documentation: "
                                    f"https://docs.suews.io/stable/inputs/tables/RunControl/scheme_options.html"
                                )
                                list_issues.append(str_issue)

        # Compound requirements cannot be represented by the historical
        # FORCING_REQUIREMENTS mapping. Evaluate them directly from the same
        # registry while preserving that public compatibility projection.
        for rule in FORCING_REGISTRY.requirement_rules:
            if len(rule.legacy_conditions) < 2:
                continue
            matched = matching_requirement_conditions(physics, rule.legacy_conditions)
            if matched is None:
                continue
            condition = " and ".join(
                f"{name}={value}" for name, value in matched.items()
            )
            for col in rule.alternatives[0]:
                if col not in df_forcing.columns:
                    str_issue = (
                        f"Physics options '{condition}' require column '{col}', "
                        "but it is missing."
                    )
                    list_issues.append(str_issue)
                    continue
                invalid_mask = _invalid_required_data_mask(df_forcing[col])
                n_invalid = int(invalid_mask.sum())
                if n_invalid:
                    str_issue = (
                        f"Physics options '{condition}' require valid data in every "
                        f"row of column '{col}', but {n_invalid} row(s) contain "
                        "missing, non-numeric, or sentinel values."
                    )
                    list_issues.append(str_issue)

    return list_issues


def _uses_heat_of_people(state: pd.Series) -> bool:
    """Return whether the run of one grid uses the heat of human metabolism.

    It does with modelled CO2, with a detailed method, and with any modelled heat
    under the storage heat scheme EHC. A table that does not say is taken to.
    """
    from supy.data_model.core.field_names import bridge_columns  # ruff: ignore[import-outside-top-level]

    columns = bridge_columns("ModelPhysics")
    codes = []
    for option in ("emissions", "storage_heat"):
        found = state.get(columns[option])
        code = found.iloc[0] if isinstance(found, pd.Series) else found
        if isinstance(code, bool) or not isinstance(code, (int, float, np.number)):
            code = np.nan
        codes.append(float(code))
    emissions, storage_heat = codes
    if emissions in {0.0, 7.0}:
        return False
    return emissions not in {1.0, 2.0, 3.0} or storage_heat == 5.0 or np.isnan(
        storage_heat
    )


def check_state(df_state: pd.DataFrame, fix=True) -> List:
    from supy.data_model.core.field_names import bridge_columns  # ruff: ignore[import-outside-top-level]

    logger_supy.info("SuPy is validating `df_state`...")
    # collect issues
    list_issues = []
    flag_valid = True

    # these variables dont have to be checked
    list_var_exclude = [
        "ts5mindata_ir",
        "metforcingblock",
        "len_sim",
    ]

    # variables defined in the rule json file:
    list_col_rule = set(dict_rules_indiv.keys()).difference([
        x.lower() for x in list_col_forcing
    ])

    # check the following:
    # 0. mandatory variables for the Fortran interface
    set_diff = set_var_use.difference(set(list_col_rule).union(set(list_var_exclude)))
    if len(set_diff) > 0:
        str_issue = f"Mandatory parameters missing from rule file: {set_diff}"
        list_issues.append(str_issue)
        flag_valid = False

    # 1. correct columns
    col_df_state = df_state.columns.get_level_values("var")
    # 1.1 if all columns are present
    set_diff = set(list_col_rule).difference(col_df_state)
    if len(set_diff) > 0:
        str_issue = f"Mandatory columns missing from df_state: {set_diff}"
        list_issues.append(str_issue)
        flag_valid = False
    # 1.2 if all columns are included in the checking list
    set_diff = set(col_df_state).difference(list_col_rule)
    if len(set_diff) > 0:
        str_issue = f"Columns not included in checking list: {set_diff}"
        list_issues.append(str_issue)
        flag_valid = False

    # 2. check based on logic types
    list_to_check = set(col_df_state).intersection(list_col_rule)
    for var in list_to_check:
        # pack
        val = dict_rules_indiv[var]
        df_var = df_state[var]
        # 'NA' implies no checking required
        if val["logic"] != "NA":
            pass
        if val["logic"] == "range":
            for ind in df_var.index:
                # A value that the grid does not give is None in the table.
                ser_var = df_var.loc[ind].rename(var).astype(float)
                if var in {
                    "popprof_24hr",
                    bridge_columns("CO2Params")["profile_human_activity_24hr"],
                }:
                    # A run without the heat of human metabolism may leave these
                    # profiles out (NaN, or -999 in an older table). A number
                    # outside [1, 2], +/-inf included, is refused in every run.
                    from .util._missing import SUEWS_MISSING  # noqa: PLC0415

                    if not _uses_heat_of_people(df_state.loc[ind]):
                        ser_var = ser_var.loc[
                            ser_var.notna() & (ser_var != SUEWS_MISSING)
                        ]
                res_check = check_range(ser_var, dict_rules_indiv)
                if not res_check[1]:
                    str_issue = res_check[2] + f" at index `{ind}`"
                    list_issues.append(str_issue)
                    flag_valid = False
        if val["logic"] == "method":
            for ind in df_var.index:
                ser_var = df_var.loc[ind].rename(var)
                res_check = check_method(ser_var, dict_rules_indiv)
                if not res_check[1]:
                    str_issue = res_check[2] + f" at index `{ind}`"
                    list_issues.append(str_issue)
                    flag_valid = False

    if not flag_valid:
        str_issue = "\n".join(["Issues found in `df_state`:"] + list_issues)
        logger_supy.error(str_issue)
        if not fix:
            return list_issues
        else:
            logger_supy.info(
                "Any issue detected will be fixed by filling dummy values: please check the results with caution!"
            )
            return upgrade_df_state(df_state)
    else:
        logger_supy.info("All checks for `df_state` passed!")


# upgrade df_state from earlier versions of SuPy
def upgrade_df_state(df_state: pd.DataFrame) -> pd.DataFrame:
    """
    Upgrades the input DataFrame `df_state` if it contains deprecated columns.
    If the DataFrame is already up to date, it returns a copy of the input DataFrame.

    Parameters:
    - df_state (pd.DataFrame): The DataFrame to be upgraded.

    Returns:
    - pd.DataFrame: The upgraded DataFrame if it contains deprecated columns, otherwise a copy of the input DataFrame.
    """
    from supy.data_model.core.field_names import bridge_columns  # ruff: ignore[import-outside-top-level]

    df_state_deprecated = df_state.copy()
    df_state_deprecated.columns = df_state_deprecated.columns.remove_unused_levels()

    # columns to rename
    dict_col_rename = {
        # these columns are renamed since v2021a7
        "sfr": "sfr_surf",
        bridge_columns("SurfaceProperties")["wet_threshold"]: "wetthresh_surf",
        "soilstore_id": "soilstore_surf",
        bridge_columns("SurfaceProperties")["soil_store_capacity"]: "soilstorecap_surf",
        "state_id": "state_surf",
        bridge_columns("SurfaceProperties")["state_limit"]: "statelimit_surf",
        "qn1_av": "qn_av",
        "qn1_s_av": "qn_s_av",
        # these columns are renamed since v2022.4.13
        "g1": "g_max",
        "g2": "g_k",
        "g3": "g_q_base",
        "g4": "g_q_shape",
        "g5": "g_t",
        "g6": "g_sm",
    }

    # columns to remove
    list_col_remove = ["aerodynamicresistancemethod"]

    # list of deprecated columns
    list_col_deprecated = list(dict_col_rename.keys()) + list_col_remove

    # check if a df_state is before v2021a7
    flag_deprecated = False
    list_col_deprecated_use = df_state_deprecated.columns.levels[0].tolist()
    set_col_deprecated_use = sorted(
        set(list_col_deprecated_use).intersection(set(list_col_deprecated))
    )

    # check if a df_state is before v2023.7.3
    set_col_rule = set(dict_rules_indiv.keys()).difference([
        x.lower() for x in list_col_forcing
    ])
    set_col_new = set_col_rule.difference(set(df_state_deprecated.columns.levels[0]))
    if len(set_col_new) > 0:
        logger_supy.info("A deprecated df_state is detected.")
        logger_supy.info(
            f"The following columns are missing: {sorted(set_col_new)} - need to be added."
        )
        flag_to_add = True
    else:
        flag_to_add = False

    if set_col_deprecated_use:
        logger_supy.info("A deprecated df_state is detected.")
        logger_supy.info(
            f"The following columns are deprecated: {set_col_deprecated_use} - need to be removed."
        )
        flag_to_remove = True
    else:
        flag_to_remove = False

    if any([flag_to_add, flag_to_remove]):
        flag_deprecated = True
        logger_supy.info("Upgrading...")
    else:
        logger_supy.info("The df_state is up to date. No columns to be dropped.")
        flag_deprecated = False

    # if so, upgrade it
    if flag_deprecated:
        from ._supy_module import _load_namelist_state

        # load base df_state
        path_SampleData = trv_supy_module.joinpath("sample_data")
        path_runcontrol = path_SampleData / "RunControl.nml"
        df_state_base = _load_namelist_state(path_runcontrol, force_reload=False)

        # rename columns
        list_col_rename = [
            c for c in set_col_deprecated_use if c in dict_col_rename.keys()
        ]
        for c_old in list_col_rename:
            c_new = dict_col_rename[c_old]
            logger_supy.info(f"Column `{c_old}` is renamed to: `{c_new}`")
        df_state_upgrade = df_state_deprecated.rename(columns=dict_col_rename)

        # remove columns
        for c in set_col_deprecated_use:
            if c in list_col_remove:
                logger_supy.debug(
                    "Removing deprecated column: %s\n%s", c, df_state_upgrade[c]
                )
                logger_supy.info("Column `%s` is removed", c)
                df_state_upgrade = df_state_upgrade.drop(columns=c, level=0)

        # expand df_state_init to match df_state_init_test
        n_row, n_col = df_state_upgrade.shape
        df_state_init_base = df_state_base.loc[df_state_base.index.repeat(n_row)].copy()
        df_state_init_base.index = df_state_upgrade.index

        # add missing columns from sample data
        dict_col_add = {}
        for c in df_state_init_base.columns:
            if c in df_state_upgrade.columns:
                continue
            elif c[0] in set_col_new:
                dict_col_add[c] = df_state_init_base[c]
                logger_supy.info(
                    f"A new column `{c}` is added with values: {dict_col_add[c].values}"
                )
            else:
                logger_supy.info(f"Column `{c}` is not added - internal testing only.")

        # merge processed dataframes
        if len(dict_col_add) > 0:
            df_state_init_add = pd.concat(dict_col_add, axis=1)
            df_state_upgrade = pd.concat([df_state_init_add, df_state_upgrade], axis=1)

        # add column levels
        df_state_upgrade.columns = df_state_upgrade.columns.set_names([
            "var",
            "ind_dim",
        ])

        return df_state_upgrade
    else:
        return df_state_deprecated
