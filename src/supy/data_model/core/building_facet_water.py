"""Relation between the water properties of a building and of its roofs and walls.

With EHC storage heat, SPARTACUS radiation and snow off, the kernel keeps the
building's water on its roof and wall layers and does not use ``state_limit``
or ``wet_threshold`` of ``land_cover.bldgs`` for the fluxes. This relation
(gh#2933) makes the two descriptions one: a layer without its own value takes
the building value, and the building then takes the area-weighted mean of the
layers. The rule ``building_facet_water_agree`` reports a building value that
no layer uses.
"""

from __future__ import annotations

from functools import reduce
import re
from typing import TYPE_CHECKING, Any

from ..validation.rules.facet_water_kernels import (
    FACET_WATER_FIELDS,
    layers_carry_building_water,
    settle,
)
from .resolution import (
    DerivedValue,
    ParameterRelation,
    RelationOutcome,
    ResolutionContext,
)
from .type import (
    RefValue,
    resolve_net_radiation_code,
    resolve_snow_use_code,
    resolve_storage_heat_code,
)

if TYPE_CHECKING:
    from .config import SUEWSConfig
    from .site import Site

RELATION_ID = "building_facet_water"
_FACET_VALUE = "sites.*.properties.vertical_layers.{}.*.{}"
_BUILDING_VALUE = "sites.*.properties.land_cover.bldgs.{}"
_WATER_PATHS = tuple(
    path
    for field in FACET_WATER_FIELDS
    for path in (
        _BUILDING_VALUE.format(field),
        _FACET_VALUE.format("roofs", field),
        _FACET_VALUE.format("walls", field),
    )
)


def _applies(config: SUEWSConfig) -> bool:
    """Whether the run keeps the building's water on its roof and wall layers."""
    physics = config.model.physics
    return layers_carry_building_water(
        resolve_storage_heat_code(physics),
        resolve_net_radiation_code(physics),
        resolve_snow_use_code(physics.snow_use),
    )


def _write(site: Site, path: str, value: float) -> Any:
    """Set the value at a site-relative *path* and return the one it replaces."""
    *parents, field = re.findall(r"\w+", path)
    owner = reduce(
        lambda node, key: node[int(key)] if key.isdigit() else getattr(node, key),
        parents,
        site,
    )
    previous = getattr(owner, field)
    # A new value: the reference of the one it replaces does not describe it.
    setattr(owner, field, RefValue(value))
    return previous.value if isinstance(previous, RefValue) else previous


def _apply(ctx: ResolutionContext) -> RelationOutcome:
    # Lazy: the catalogue imports the data model.
    from ..validation.catalogue.spartacus_ehc_rules import layer_site
    from ..validation.model_judge import model_context

    derived: list[DerivedValue] = []
    view = model_context(ctx.config, ("building_facet_water_agree",)).view
    for site_view in view.sites:
        index, site = site_view.index, ctx.config.sites[site_view.index]
        inputs = layer_site(site_view, user_set_paths=ctx.provenance.user_set_paths)
        prefix = f"sites[{index}]."
        for field in FACET_WATER_FIELDS:
            settled = settle(inputs, field)
            if settled is None:
                continue
            building = f"properties.land_cover.bldgs.{field}"
            writes = [
                (path, settled.building, (building,)) for path in settled.inheriting
            ]
            if not settled.agrees:
                writes.append((building, settled.mean, settled.layers))
            for path, value, sources in writes:
                derived.append(
                    DerivedValue(
                        relation_id=RELATION_ID,
                        site_index=index,
                        site_gridid=site.gridiv,
                        target_path=prefix + path,
                        source_paths=tuple(prefix + source for source in sources),
                        previous_value=_write(site, path, value),
                        resolved_value=value,
                        was_user_set=ctx.is_user_set(prefix + path),
                    )
                )
    return RelationOutcome(derived=tuple(derived))


BUILDING_FACET_WATER = ParameterRelation(
    relation_id=RELATION_ID,
    rule_id="building_facet_water_agree",
    description=(
        "With EHC storage heat, SPARTACUS radiation and snow off, a roof or wall "
        "layer without a value takes the building value, and the building takes "
        "the area-weighted mean of its layers"
    ),
    reads=(
        "sites.*.properties.land_cover.bldgs.sfr",
        "sites.*.properties.vertical_layers.building_frac",
        "sites.*.properties.vertical_layers.building_scale",
        "sites.*.properties.vertical_layers.height",
        "sites.*.properties.vertical_layers.nlayer",
        "model.physics.net_radiation",
        "model.physics.snow_use",
        "model.physics.storage_heat",
        *_WATER_PATHS,
    ),
    writes=_WATER_PATHS,
    depends_on=(),
    apply=_apply,
    applies=_applies,
)
