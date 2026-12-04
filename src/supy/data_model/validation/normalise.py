"""The validator's single normalise stage.

Every validator path that inspects a raw configuration mapping (the
in-memory engine's structural and scientific checks, the staged scientific
check, phase C and the CLI dry-run) brings it to the current field spellings
through :func:`normalise_config`, so the steps live in one place and run in
one order.

The stage has two modes, because the checks need two different things:

- The structural check (``repair=True``) renames legacy spellings, records
  each rename for the report, and repairs legacy shapes (control
  sub-objects, STEBBS switches, profile keys, vertical-layer optical keys).
  Reporting and repairing those shapes is its job.
- Every other check (the default) renames legacy spellings and makes profile
  keys canonical, but repairs nothing: a malformed or ambiguous shape is left
  for the check to reject, and an ambiguous STEBBS form raises here, so that
  a check run on its own never passes input the structural check would have
  had to repair.

The stage does not upgrade a configuration across schema versions; that stays
with ``suews convert`` (``supy.util.converter.yaml_upgrade``).
"""

from __future__ import annotations

from collections.abc import Mapping
from dataclasses import dataclass
from typing import Any

from ..core.field_renames import normalise_yaml_renames
from ..core.physics_families import flatten_physics_in_config
from ..core.profile import (
    normalise_hourly_profile_keys_in_raw_config,
    normalise_ten_minute_profile_keys_in_raw_config,
)
from .pipeline import phase_a
from .pipeline.document import thaw_copy


@dataclass(frozen=True)
class NormalisedConfig:
    """A configuration mapping after the normalise stage.

    Attributes
    ----------
    data : Any
        A private copy of the input, with legacy spellings renamed, profile
        keys made canonical and readable physics names collapsed; with
        ``repair=True``, legacy shapes repaired too. Non-mapping input is
        returned as is.
    replacements : tuple of (str, str)
        With ``repair=True``: the ``(old, new)`` key renames, one entry per
        renamed occurrence in the order applied, followed by each legacy
        control or STEBBS fold not already listed. Profile-key changes and
        collapsed physics names are not recorded. Empty without ``repair``.
    """

    data: Any
    replacements: tuple[tuple[str, str], ...] = ()


def normalise_config(raw_data: Any, *, repair: bool = False) -> NormalisedConfig:
    """Bring a raw configuration mapping to the current spellings.

    Parameters
    ----------
    raw_data : Any
        A configuration as loaded from YAML. The input is never modified.
    repair : bool, default False
        Also repair legacy shapes and record the renames, as the structural
        check does. Other checks leave this off, so they see malformed input
        as given.

    Returns
    -------
    NormalisedConfig
        The normalised copy and, with ``repair``, the renames applied.

    Raises
    ------
    ValueError
        Without ``repair``: if ``model.physics`` gives STEBBS switches both
        nested and flat, or two flat spellings map to one switch (the model
        loader's own check, ``fold_stebbs_physics``).

    Notes
    -----
    With ``repair``, a configuration that selects observed soil moisture the
    legacy way keeps its legacy soil selectors: that YAML and its forcing
    must be converted together, so renaming the selector alone would hide the
    problem.
    """
    if not isinstance(raw_data, Mapping):
        return NormalisedConfig(data=raw_data)

    if not repair:
        working = normalise_yaml_renames(thaw_copy(raw_data))
        working, _ = normalise_hourly_profile_keys_in_raw_config(working)
        working, _ = normalise_ten_minute_profile_keys_in_raw_config(working)
        flatten_physics_in_config(working)
        return NormalisedConfig(data=working)

    from ..core.config import _uses_legacy_observed_soil  # ruff: ignore[import-outside-top-level]

    working = thaw_copy(raw_data)
    skip = phase_a.LEGACY_SOIL_SELECTORS if _uses_legacy_observed_soil(working) else ()
    replacements = phase_a.handle_renamed_parameters_in_parsed_yaml(working, skip=skip)
    working, compat_replacements = phase_a._normalise_phase_a_compatibility(working)
    seen = set(replacements)
    for replacement in compat_replacements:
        if replacement not in seen:
            replacements.append(replacement)
            seen.add(replacement)
    flatten_physics_in_config(working)
    return NormalisedConfig(data=working, replacements=tuple(replacements))
