"""Registry of legacy -> new DataFrame column names (gh#1325, Tier C).

Tier A (#1308) renamed the Pydantic/YAML field names to snake_case but
deliberately kept DataFrame state columns under the legacy fused
spellings so the Fortran bridge and its JSON registries would keep
working. Tier B (#1331) aligned the Rust-internal codec field names.

Tier C (gh#1325) renames the DataFrame column names in a phased rollout.
This module is the Phase 1 + Phase 2 deliverable:

* ``ALL_DF_COLUMN_RENAMES`` -- the closed set of legacy -> new DataFrame
  column names, derived from the single field-name ledger in
  ``field_names.py`` (#2690) so the DataFrame column map carries no rename
  table of its own.
* ``read_df_column`` -- the dual-read helper that every subsequent
  consumer migration will route through. Reads a column by its new name;
  falls back to the legacy name with a ``DeprecationWarning`` when the
  DataFrame still carries the old spelling.
"""

from __future__ import annotations

import warnings
from typing import Any, Dict

import pandas as pd

from .field_names import bridge_renames, unguarded_renames


# AnOHM columns predate the first YAML release and the 2026.4 bridge registry.
# AnOHM and these fields were retired in schema 2026.6.dev30 (gh#2907); the
# map keeps the DataFrame column names so a legacy ``df_state`` carrying them
# can be recognised and warned about rather than silently ignored.
ANOHM_COLUMNS = {
    current: old
    for old, current in unguarded_renames(
        "SurfaceProperties", own_only=True, version="2026.6.dev29"
    ).items()
    if current in {"rho_cp_anohm", "ch_anohm", "k_anohm"}
}


# -- Per-domain DataFrame column rename maps ---------------------------------
#
# Each dict is keyed by the legacy 2026.4 DataFrame column name (as emitted by
# each class's ``to_df_state``) and maps to the current snake_case attribute
# name, derived directly from the field-name ledger (#2690).

MODELPHYSICS_DF_RENAMES: Dict[str, str] = dict(
    bridge_renames("ModelPhysics", own_only=True)
)
SURFACEPROPERTIES_DF_RENAMES: Dict[str, str] = dict(
    bridge_renames("SurfaceProperties", own_only=True)
)
LAIPARAMS_DF_RENAMES: Dict[str, str] = dict(
    bridge_renames("LAIParams", own_only=True)
)
VEGETATEDSURFACEPROPERTIES_DF_RENAMES: Dict[str, str] = dict(
    bridge_renames("VegetatedSurfaceProperties", own_only=True)
)
EVETRPROPERTIES_DF_RENAMES: Dict[str, str] = dict(
    bridge_renames("EvetrProperties", own_only=True)
)
DECTRPROPERTIES_DF_RENAMES: Dict[str, str] = dict(
    bridge_renames("DectrProperties", own_only=True)
)
SNOWPARAMS_DF_RENAMES: Dict[str, str] = dict(
    bridge_renames("SnowParams", own_only=True)
)
CO2PARAMS_DF_RENAMES: Dict[str, str] = dict(
    bridge_renames("CO2Params", own_only=True)
)

# ``ArchetypeProperties`` and ``StebbsProperties``: ``to_df_state`` lowercases
# the PascalCase 2026.4 bridge column name before writing it into the
# DataFrame (see ``site.py`` ``_ARCHETYPE_LEGACY_COL_NAMES`` and
# ``_STEBBS_LEGACY_COL_NAMES``). Self-mappings where lowercasing collapses
# both sides to the same string (e.g. ``Occupants`` -> ``occupants``) are
# filtered out because the DataFrame column name is already identical.
ARCHETYPEPROPERTIES_DF_RENAMES: Dict[str, str] = {
    pascal.lower(): final.lower()
    for pascal, final in bridge_renames(
        "ArchetypeProperties", own_only=True
    ).items()
    if pascal.lower() != final.lower()
}

STEBBSPROPERTIES_DF_RENAMES: Dict[str, str] = {
    pascal.lower(): final.lower()
    for pascal, final in bridge_renames(
        "StebbsProperties", own_only=True
    ).items()
    if pascal.lower() != final.lower()
}


# -- Combined -----------------------------------------------------------------

ALL_DF_COLUMN_RENAMES: Dict[str, str] = {
    **MODELPHYSICS_DF_RENAMES,
    **SURFACEPROPERTIES_DF_RENAMES,
    **LAIPARAMS_DF_RENAMES,
    **VEGETATEDSURFACEPROPERTIES_DF_RENAMES,
    **EVETRPROPERTIES_DF_RENAMES,
    **DECTRPROPERTIES_DF_RENAMES,
    **ARCHETYPEPROPERTIES_DF_RENAMES,
    **STEBBSPROPERTIES_DF_RENAMES,
    **SNOWPARAMS_DF_RENAMES,
    **CO2PARAMS_DF_RENAMES,
}

# Reverse map: new -> legacy. Required by ``read_df_column`` when the
# caller passes the new name but the DataFrame still carries the legacy
# spelling.
_REVERSE_DF_COLUMN_RENAMES: Dict[str, str] = {
    new: old for old, new in ALL_DF_COLUMN_RENAMES.items()
}


# -- Registry integrity (import-time assertions) -----------------------------
#
# Checks one-to-one invariants on the bridge column views derived from
# ``field_names.tsv`` so drift fails at import time rather than at simulation
# time.

def _assert_registry_invariants() -> None:
    per_class_total = (
        len(MODELPHYSICS_DF_RENAMES)
        + len(SURFACEPROPERTIES_DF_RENAMES)
        + len(LAIPARAMS_DF_RENAMES)
        + len(VEGETATEDSURFACEPROPERTIES_DF_RENAMES)
        + len(EVETRPROPERTIES_DF_RENAMES)
        + len(DECTRPROPERTIES_DF_RENAMES)
        + len(ARCHETYPEPROPERTIES_DF_RENAMES)
        + len(STEBBSPROPERTIES_DF_RENAMES)
        + len(SNOWPARAMS_DF_RENAMES)
        + len(CO2PARAMS_DF_RENAMES)
    )
    if len(ALL_DF_COLUMN_RENAMES) != per_class_total:
        raise RuntimeError(
            "ALL_DF_COLUMN_RENAMES size mismatch: "
            f"expected {per_class_total}, got {len(ALL_DF_COLUMN_RENAMES)}. "
            "A legacy DataFrame column appears in more than one per-class dict."
        )
    new_names = list(ALL_DF_COLUMN_RENAMES.values())
    if len(set(new_names)) != len(new_names):
        raise RuntimeError(
            "Duplicate new DataFrame column names detected in the registry."
        )
    legacy_names = set(ALL_DF_COLUMN_RENAMES.keys())
    shared = legacy_names & set(new_names)
    if shared:
        raise RuntimeError(
            "Legacy and new DataFrame column name sets overlap: "
            f"{sorted(shared)}"
        )


_assert_registry_invariants()


# -- Dual-read helper --------------------------------------------------------

_MISSING = object()


def _has_top_level_column(df: pd.DataFrame, name: str) -> bool:
    """Return True if ``name`` sits at level 0 of ``df.columns``.

    SUEWS DataFrame state uses a ``MultiIndex`` with the field name at
    level 0 (``("netradiationmethod", "0")`` etc.). Plain
    ``name in df.columns`` tests the full tuple on a ``MultiIndex`` and
    never matches a single-string ``name``, so the top level is walked
    explicitly.
    """
    if isinstance(df.columns, pd.MultiIndex):
        return name in df.columns.get_level_values(0)
    return name in df.columns


def read_df_column(
    df: pd.DataFrame,
    new_name: str,
    *,
    default: Any = _MISSING,
) -> Any:
    """Read a DataFrame column by its new snake_case name.

    Falls back to the legacy fused spelling with a ``DeprecationWarning``
    when the DataFrame still carries the old column. This is the single
    seam consumer code migrated in gh#1325 Phase 4 routes through, so the
    consumer can be written against the new spelling today while still
    reading DataFrames emitted by unmigrated code paths.

    Parameters
    ----------
    df : pandas.DataFrame
        State DataFrame whose columns are addressed by a top-level name
        (either a plain ``Index`` or a ``MultiIndex`` with the field name
        at level 0).
    new_name : str
        Target snake_case column name to read.
    default : Any, optional
        Returned when neither ``new_name`` nor its legacy alias is
        present. If omitted, a missing column raises ``KeyError``.

    Returns
    -------
    pandas.Series or pandas.DataFrame
        ``df[new_name]`` when present, otherwise ``df[legacy_name]`` with
        a deprecation warning, otherwise ``default``.

    Raises
    ------
    KeyError
        If neither spelling is present and no ``default`` was provided.
    """
    if _has_top_level_column(df, new_name):
        return df[new_name]

    legacy_name = _REVERSE_DF_COLUMN_RENAMES.get(new_name)
    if legacy_name is not None and _has_top_level_column(df, legacy_name):
        warnings.warn(
            f"DataFrame column '{legacy_name}' is deprecated; "
            f"use '{new_name}' instead (gh#1325 Tier C).",
            DeprecationWarning,
            stacklevel=2,
        )
        return df[legacy_name]

    if default is _MISSING:
        raise KeyError(
            f"DataFrame column '{new_name}' (legacy alias '{legacy_name}') "
            "not found."
        )
    return default
