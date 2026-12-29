"""DataFrame column names of retired fields.

A legacy ``df_state`` can still carry their columns, so the names are kept here
for the readers that warn about them rather than ignore them silently.
"""

from __future__ import annotations

from .field_names import unguarded_renames

# Retired with AnOHM in schema 2026.6.dev30 (gh#2907).
ANOHM_COLUMNS = {
    current: old
    for old, current in unguarded_renames(
        "SurfaceProperties", own_only=True, version="2026.5"
    ).items()
    if current in {"rho_cp_anohm", "ch_anohm", "k_anohm"}
}

# Retired in schema 2026.6.dev35 (gh#3517).
LUMPS_RAIN_COLUMNS = ("raincover", "rainmaxres", "drainrt")

# Each group of retired columns, with the reason given to the user.
RETIRED_COLUMNS = (
    (
        tuple(ANOHM_COLUMNS.values()),
        "AnOHM (storage-heat method 3) was retired (gh#2907) and nothing reads "
        "these columns.",
    ),
    (
        LUMPS_RAIN_COLUMNS,
        "these LUMPS rain settings never affected any result and were removed "
        "(gh#3517).",
    ),
)
