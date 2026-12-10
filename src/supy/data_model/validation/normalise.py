"""The validator's single normalise stage.

Every validator path that inspects a raw configuration mapping (the
in-memory engine's structural and scientific checks, the staged scientific
check, phase C and the CLI dry-run) brings it to one canonical layout
through :func:`normalise_config`, so the steps live in one place and run in
one order.

The stage applies only the current readable forms that the loader itself
accepts in a current document: canonical profile keys and collapsed
readable physics names, and with ``repair=True`` the padding of sparse
ten-minute profiles and the vertical-layer optical keys the loader strips.
It never renames an older field spelling or moves an older shape: a
document labelled with an older schema is brought to the current schema by
the converter (``to_current_schema``) before any check sees it, and in a
current document the loader refuses older spellings, so the checks report
them as the loader does (gh#2671).
"""

from __future__ import annotations

from collections.abc import Mapping
from dataclasses import dataclass
from typing import Any

from ..core.physics_families import flatten_physics_in_config
from ..core.profile import (
    normalise_hourly_profile_keys_in_raw_config,
    normalise_ten_minute_profile_keys_in_raw_config,
)
from .pipeline import structure_checks as phase_a
from .pipeline.document import thaw_copy


@dataclass(frozen=True)
class NormalisedConfig:
    """A configuration mapping after the normalise stage.

    Attributes
    ----------
    data : Any
        A private copy of the input, with profile keys made canonical and
        readable physics names collapsed; with ``repair=True``, sparse
        ten-minute profiles padded and vertical-layer optical keys handled
        as the loader handles them. Non-mapping input is returned as is.
    """

    data: Any


def normalise_config(raw_data: Any, *, repair: bool = False) -> NormalisedConfig:
    """Bring a raw configuration mapping to the canonical layout.

    Parameters
    ----------
    raw_data : Any
        A configuration as loaded from YAML, already at the current schema.
        The input is never modified.
    repair : bool, default False
        Also apply the forms the structural check fills in (sparse
        ten-minute profiles, vertical-layer optical keys). Other checks leave
        this off, so they see the input as given.

    Returns
    -------
    NormalisedConfig
        The normalised copy.
    """
    if not isinstance(raw_data, Mapping):
        return NormalisedConfig(data=raw_data)

    working = thaw_copy(raw_data)
    if repair:
        working = phase_a._normalise_phase_a_compatibility(working)
    else:
        working, _ = normalise_hourly_profile_keys_in_raw_config(working)
        working, _ = normalise_ten_minute_profile_keys_in_raw_config(working)
    flatten_physics_in_config(working)
    return NormalisedConfig(data=working)
