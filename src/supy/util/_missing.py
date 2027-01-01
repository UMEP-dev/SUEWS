"""Utilities for handling SUEWS missing values."""

import pandas as pd
import numpy as np

# SUEWS missing value indicator emitted by SuPy / forcing IO.
SUEWS_MISSING = -999.0

# Defensive threshold matching the Fortran runtime convention (e.g. the
# observed-LAI override in ``update_GDDLAI``): any value at or below this
# sentinel is treated as "missing". This tolerates floating-point drift in
# user-supplied forcing files (-999.0001, -950, etc.) while still accepting
# genuine physical values such as Tair = -60 C or LAI = 0.
SUEWS_MISSING_THRESHOLD = -900.0


def as_floats(column: pd.Series) -> pd.Series:
    """Return the numbers of a column as plain floats, NaN where there is none.

    A nullable pandas type (``Float64``, ``Int64``) marks an empty row with
    ``pd.NA``. A comparison with it is neither true nor false, so that such a row
    passes every check that only looks for True.

    Floats keep their precision: 0.01 in a ``float32`` column is a little less than
    0.01, and counts as 0.01 only among numbers of its own precision.

    Raises
    ------
    TypeError
        If the column holds text or anything else that is not stored as real numbers.
    """
    is_number = pd.api.types.is_numeric_dtype(column.dtype)
    if not is_number or pd.api.types.is_complex_dtype(column.dtype):
        raise TypeError(
            f"forcing column '{column.name}' is of type '{column.dtype}', which holds "
            "text, mixed or complex values. Give it real numbers only"
        )
    held = getattr(column.dtype, "numpy_dtype", column.dtype)
    is_float = isinstance(held, np.dtype) and held.kind == "f"
    numbers = column.to_numpy(dtype=held if is_float else float, na_value=np.nan)
    return pd.Series(numbers, index=column.index, name=column.name)


def without_value(column: pd.Series, *, exact: bool = False) -> pd.Series:
    """Return True for each row of a column that holds no value.

    This is the one place that says which rows of a forcing column are missing,
    whatever its type: NaN, ``None``, ``pd.NA`` and any number at or below
    ``SUEWS_MISSING_THRESHOLD``. With *exact*, only the mark -999 itself: the model
    compares observed water use with that number, and anything else counts as a value.
    """
    numbers = as_floats(column)
    if exact:
        return numbers == SUEWS_MISSING
    return numbers.isna() | (numbers <= SUEWS_MISSING_THRESHOLD)


def to_nan(data):
    """Convert SUEWS missing values to NaN.

    Any value at or below ``SUEWS_MISSING_THRESHOLD`` (-900) is treated as
    missing, matching the Fortran runtime's defensive sentinel handling.

    Parameters
    ----------
    data : pd.DataFrame or pd.Series
        Data containing SUEWS missing value indicators.

    Returns
    -------
    pd.DataFrame or pd.Series
        Data with missing sentinels replaced by NaN.
    """
    return data.mask(data <= SUEWS_MISSING_THRESHOLD, np.nan)


def from_nan(data):
    """Convert NaN to SUEWS missing values.

    Parameters
    ----------
    data : pd.DataFrame or pd.Series
        Data containing NaN values

    Returns
    -------
    pd.DataFrame or pd.Series
        Data with NaN replaced by -999
    """
    return data.fillna(SUEWS_MISSING)
