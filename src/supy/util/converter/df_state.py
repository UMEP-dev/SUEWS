"""df_state format converter for version migrations.

This module handles conversion of df_state between different SuPy versions,
particularly for migrating from pre-2025 format to current format.
"""

from functools import lru_cache
import logging
from pathlib import Path

import pandas as pd

from ...data_model.core.config import _warn_retired_anohm_columns
from ...data_model.core.field_names import bridge_columns

logger = logging.getLogger(__name__)


@lru_cache(maxsize=1)
def _get_current_df_state_template() -> pd.DataFrame:
    """Get the current df_state template structure.

    This is cached to avoid repeated loading of sample data.

    Returns
    -------
        DataFrame with current df_state structure
    """
    from ...suews_sim import SUEWSSimulation

    logger.debug("Loading current df_state template from sample data")
    return SUEWSSimulation.from_sample_data().state_init


def load_df_state_file(file_path: Path) -> pd.DataFrame:
    """Load df_state from a specific CSV or pickle file.

    Args:
        file_path: Path to df_state file

    Returns
    -------
        DataFrame with df_state data

    Raises
    ------
        ValueError: If file is not valid df_state format
    """
    logger.info(f"Loading df_state from: {file_path}")

    try:
        if file_path.suffix.lower() in {".pkl", ".pickle"}:
            df = pd.read_pickle(file_path)
        else:  # CSV
            # Try multi-index header format first (standard df_state)
            df = pd.read_csv(file_path, header=[0, 1], index_col=0)

        # Validate it's a df_state structure
        if not isinstance(df.columns, pd.MultiIndex):
            raise ValueError("Invalid df_state: expected MultiIndex columns")

        logger.info(f"  Loaded {df.shape[0]} grids with {len(df.columns)} columns")
        return df

    except Exception as e:
        raise ValueError(
            f"Failed to load df_state from {file_path}: {e}\n"
            f"Ensure file is a valid df_state CSV (with multi-level headers) or pickle"
        ) from e


def detect_df_state_version(df: pd.DataFrame) -> str:
    """Detect df_state format version by comparing with current template.

    Returns
    -------
        'current': Matches current SuPy version exactly
        'old': Different from current version (needs conversion)
    """
    # Get current template
    df_template = _get_current_df_state_template()

    # Compare column sets
    input_cols = set(df.columns)
    template_cols = set(df_template.columns)

    # If columns match exactly, it's current
    if input_cols == template_cols:
        logger.info("Detected current df_state format")
        return "current"

    # Otherwise it's old/different and needs conversion
    missing_cols = template_cols - input_cols
    extra_cols = input_cols - template_cols
    common_cols = input_cols & template_cols

    logger.info(f"Detected old/different df_state format:")
    logger.info(f"  - {len(common_cols)} common columns")
    logger.info(f"  - {len(missing_cols)} missing columns (will add defaults)")
    logger.info(f"  - {len(extra_cols)} extra columns (will be removed)")

    return "old"


def _map_legacy_wuday_id(df: pd.DataFrame) -> pd.DataFrame:
    """Carry legacy ``wuday_id`` values into the per-surface ``wu_day_*`` columns.

    Before gh#243 the daily irrigation budget was one nine-slot column,
    ordered total, automatic, manual for each of evetr, dectr and grass
    (surface indices 2, 3, 4). Mapping the values rather than dropping the
    old columns keeps any non-zero value visible to the DFState validation,
    which refuses irrigation memory in a DFState.

    Returns
    -------
        Copy of ``df`` with ``wuday_id`` replaced by ``wu_day_*`` columns, or
        ``df`` unchanged when it holds no ``wuday_id`` column.
    """
    from ...data_model.core.state import (  # noqa: PLC0415 - avoid import cycle
        LEGACY_WUDAY_ID_SLOTS,
        WU_DAY_STATE_NAMES,
    )

    legacy_cols = [c for c in df.columns if isinstance(c, tuple) and c[0] == "wuday_id"]
    if not legacy_cols:
        return df

    df_new = df.drop(columns=legacy_cols)
    n_budgets = len(WU_DAY_STATE_NAMES)
    for slot in range(LEGACY_WUDAY_ID_SLOTS):
        col_old = ("wuday_id", f"({slot},)")
        if col_old not in df.columns:
            continue
        veg_idx, budget_idx = divmod(slot, n_budgets)
        col_new = (WU_DAY_STATE_NAMES[budget_idx], f"({veg_idx + 2},)")
        if col_new in df.columns and not df[col_new].equals(df[col_old]):
            # A frame carrying both layouts must agree; overwriting either
            # one would silently discard a value (gh#243).
            raise ValueError(
                f"DFState holds both {col_old[0]}{col_old[1]} and "
                f"{col_new[0]}{col_new[1]} with different values; keep one "
                "layout of the daily irrigation budget."
            )
        df_new[col_new] = df[col_old]
    logger.info(
        "Mapped %d legacy wuday_id columns to per-surface wu_day_* columns",
        len(legacy_cols),
    )
    return df_new


def convert_df_state_format(df_old: pd.DataFrame) -> pd.DataFrame:
    """Convert old/different df_state format to current format.

    Approach:
    - Compare input with current template
    - Keep all common columns with their values
    - Add missing columns with sensible defaults
    - Remove extra columns not in current format
    - Add version column with current SuPy version

    Args:
        df_old: DataFrame in old/different df_state format

    Returns
    -------
        DataFrame in current df_state format (includes version column)
    """
    logger.info("Converting df_state to current format...")

    # Get template for current version
    df_template = _get_current_df_state_template()

    # Renamed columns are carried over before the generic column diff, so
    # their values are kept rather than dropped as extras.
    df_old = _map_legacy_wuday_id(df_old)

    # Import version here to match runtime behaviour
    from ..._version import __version__ as sp_version

    # Identify column differences
    common_cols = set(df_old.columns) & set(df_template.columns)
    missing_cols = set(df_template.columns) - set(df_old.columns)
    extra_cols = set(df_old.columns) - set(df_template.columns)
    _warn_retired_anohm_columns(df_old)

    # Build all column data in a dictionary first to avoid DataFrame fragmentation
    # (pandas PerformanceWarning from repeated column insertions)
    data_dict: dict = {}
    n_rows = len(df_old)

    # Copy all common columns - preserve existing data
    logger.info(f"Preserving {len(common_cols)} common columns...")
    for col in common_cols:
        try:
            # Direct assignment preserves data exactly
            data_dict[col] = df_old[col].values
        except Exception as e:
            logger.warning(f"Failed to copy column {col}: {e}, using template default")
            # Fall back to template value if copy fails
            template_val = df_template[col].iloc[0]
            data_dict[col] = [template_val] * n_rows if n_rows > 1 else template_val

    # Add missing columns with appropriate defaults
    logger.info(f"Adding {len(missing_cols)} missing columns with defaults...")
    for col in missing_cols:
        template_value = df_template[col].iloc[0]
        col_name = col[0] if isinstance(col, tuple) else col

        # Smart defaults based on column name
        if bridge_columns("ArchetypeProperties")["archetype_name"].lower() in str(col_name).lower():
            default_val = "building_1"
        elif "buildingtype" in str(col_name).lower():
            default_val = "residential"
        elif "description" in str(col_name).lower():
            default_val = "Converted from previous df_state format"
        elif "config" in str(col_name).lower():
            default_val = "default"
        else:
            # Use template default
            default_val = template_value

        data_dict[col] = [default_val] * n_rows if n_rows > 1 else [default_val]

    # Add version column to match runtime behaviour (added in _run.py)
    data_dict[("version", "0")] = [sp_version] * n_rows if n_rows > 1 else [sp_version]
    logger.info(f"Added version column: {sp_version}")

    # Create DataFrame all at once from dictionary (avoids fragmentation)
    df_new = pd.DataFrame(data_dict, index=df_old.index)

    # Reorder columns to match template order, plus version column
    template_cols_list = list(df_template.columns)
    version_col = ("version", "0")
    ordered_cols = [c for c in template_cols_list if c in df_new.columns]
    if version_col in df_new.columns and version_col not in ordered_cols:
        ordered_cols.append(version_col)
    df_new = df_new[ordered_cols]
    # Building the frame from a dict of tuple keys drops the column level
    # names; consumers select by level name (``var``), so restore them
    df_new.columns = pd.MultiIndex.from_tuples(
        df_new.columns, names=df_template.columns.names
    )

    if hasattr(df_template.index, "name"):
        df_new.index.name = df_template.index.name

    # Ensure data types match template where possible
    logger.info("Aligning data types...")
    for col in df_new.columns:
        if col == ("version", "0"):
            continue  # Skip version column
        try:
            target_dtype = df_template[col].dtype
            if df_new[col].dtype != target_dtype:
                df_new[col] = df_new[col].astype(target_dtype)
        except (ValueError, TypeError):
            pass  # Keep original dtype if conversion fails

    # Log what was changed
    if extra_cols:
        # Extract column names for logging
        removed_names = []
        for col in list(extra_cols)[:10]:  # Show first 10
            if isinstance(col, tuple):
                removed_names.append(f"{col[0]}[{col[1]}]")
            else:
                removed_names.append(str(col))

        logger.info(
            f"Removed {len(extra_cols)} extra columns including: {', '.join(removed_names)}"
        )
        if len(extra_cols) > 10:
            logger.info(f"  ... and {len(extra_cols) - 10} more")

    logger.info("Conversion complete")
    return df_new


def validate_converted_df_state(df_state: pd.DataFrame) -> tuple[bool, str]:
    """Validate converted df_state using SuPy's check_state.

    Args:
        df_state: DataFrame to validate

    Returns
    -------
        Tuple of (is_valid, message)
    """
    try:
        import supy as sp  # noqa: PLC0415 - Late import to avoid circular dependency

        sp.check_state(df_state)
        return True, "Validation passed"
    except Exception as e:
        return False, f"Validation warning: {e!s}"
