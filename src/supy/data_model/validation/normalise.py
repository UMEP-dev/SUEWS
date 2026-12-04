"""The validator's single normalise stage.

Every validator path that inspects a raw configuration mapping (the
in-memory engine's structural and scientific checks, the staged scientific
check, and the CLI dry-run) brings it to the current field spellings and
shapes through :func:`normalise_config`, so a legacy spelling is folded once,
in one order, whichever path reads it.

The stage does not upgrade a configuration across schema versions; that stays
with ``suews convert`` (``supy.util.converter.yaml_upgrade``).
"""

from __future__ import annotations

from collections.abc import Mapping
from copy import deepcopy
from dataclasses import dataclass
from typing import Any

from ..core.field_renames import fold_stebbs_physics
from ..core.physics_families import flatten_physics_in_config
from .pipeline import phase_a
from .pipeline.document import thaw_copy


@dataclass(frozen=True)
class NormalisedConfig:
    """A configuration mapping after the normalise stage.

    Attributes
    ----------
    data : Any
        A private copy of the input, with legacy spellings renamed, legacy
        STEBBS and control shapes folded, profile keys made canonical and
        readable physics names collapsed. Non-mapping input is returned as is.
    replacements : tuple of (str, str)
        The ``(old, new)`` key renames, one entry per renamed occurrence in
        the order applied, followed by each legacy STEBBS, control or profile
        fold not already listed. Collapsing readable physics names is not
        recorded.
    """

    data: Any
    replacements: tuple[tuple[str, str], ...] = ()


def _reject_ambiguous_stebbs(config: Mapping) -> None:
    """Raise if ``model.physics`` gives STEBBS switches in two conflicting forms.

    The compatibility repair below keeps a nested ``stebbs`` value and drops a
    flat sibling silently. The model loader rejects that combination, so the
    check is delegated to it (``fold_stebbs_physics``) on a copy.
    """
    model = config.get("model")
    physics = model.get("physics") if isinstance(model, Mapping) else None
    if isinstance(physics, dict):
        fold_stebbs_physics(deepcopy(physics), "ModelPhysics", warn=False)


def normalise_config(
    raw_data: Any, *, reject_ambiguous_stebbs: bool = True
) -> NormalisedConfig:
    """Bring a raw configuration mapping to the current spellings and shapes.

    Parameters
    ----------
    raw_data : Any
        A configuration as loaded from YAML. The input is never modified.
    reject_ambiguous_stebbs : bool, default True
        Raise when a nested ``model.physics.stebbs`` block sits beside flat
        STEBBS switches, as the model loader does. The in-memory structural
        check passes ``False`` to keep its existing repair (nested value kept,
        flat value dropped); that difference predates this stage.

    Returns
    -------
    NormalisedConfig
        The normalised copy and the renames applied.

    Raises
    ------
    ValueError
        If ``reject_ambiguous_stebbs`` is set and the STEBBS switches are
        given both nested and flat, or two flat spellings map to one switch.

    Notes
    -----
    A configuration that selects observed soil moisture the legacy way keeps
    its legacy soil selectors: that YAML and its forcing must be converted
    together, so renaming the selector alone would hide the problem.
    """
    if not isinstance(raw_data, Mapping):
        return NormalisedConfig(data=raw_data)

    from ..core.config import _uses_legacy_observed_soil  # ruff: ignore[import-outside-top-level]

    working = thaw_copy(raw_data)
    skip = phase_a.LEGACY_SOIL_SELECTORS if _uses_legacy_observed_soil(working) else ()
    replacements = phase_a.handle_renamed_parameters_in_parsed_yaml(working, skip=skip)
    if reject_ambiguous_stebbs:
        _reject_ambiguous_stebbs(working)
    working, compat_replacements = phase_a._normalise_phase_a_compatibility(working)
    seen = set(replacements)
    for replacement in compat_replacements:
        if replacement not in seen:
            replacements.append(replacement)
            seen.add(replacement)
    flatten_physics_in_config(working)
    return NormalisedConfig(data=working, replacements=tuple(replacements))
