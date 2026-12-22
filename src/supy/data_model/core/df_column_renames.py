"""DataFrame column names of the fields retired with AnOHM.

The fields went in schema 2026.6.dev30 (gh#2907). A legacy ``df_state`` can
still carry their columns, so the names are kept here for the readers that warn
about them rather than ignore them silently.
"""

from __future__ import annotations

from .field_names import unguarded_renames

ANOHM_COLUMNS = {
    current: old
    for old, current in unguarded_renames(
        "SurfaceProperties", own_only=True, version="2026.5"
    ).items()
    if current in {"rho_cp_anohm", "ch_anohm", "k_anohm"}
}
