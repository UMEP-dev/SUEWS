"""Relations between the building envelope and the layers EHC solves.

With EHC storage heat and SPARTACUS radiation the kernel solves conduction
through the five ``thermal_layers`` of every roof and wall in
``vertical_layers``. Without SPARTACUS it solves conduction through one slab for
the whole building, ``land_cover.bldgs.thermal_layers``. Where
``building_archetype.envelope`` gives the construction, two relations derive
those layers from it: one the roofs and walls (gh#3319), one the slab (gh#3320).
The rules ``envelope_facet_layers_agree`` and ``envelope_building_slab`` report
layers that the user wrote and the run does not use.
"""

from __future__ import annotations

from functools import partial
from typing import TYPE_CHECKING, Any

from ..validation.required_fields import EHC_STORAGE_HEAT_METHOD, THERMAL_LAYER_FIELDS
from ..validation.rules.envelope_kernels import (
    ELEMENT_OF,
    WALL_RATIO_FIELDS,
    building_slab_issues,
    envelope_building_slab,
    envelope_layers,
    facet_construction,
)
from .resolution import (
    DerivedValue,
    ParameterRelation,
    RelationOutcome,
    ResolutionConflict,
    ResolutionContext,
)
from .surface import ThermalLayers
from .type import resolve_net_radiation_code, resolve_storage_heat_code

if TYPE_CHECKING:
    from collections.abc import Iterator

    from ..validation.rules.spartacus_ehc_kernels import LayerSite
    from .config import SUEWSConfig

_FACETS_ID = "envelope_facet_layers"
_SLAB_ID = "envelope_building_slab"
_ARCHETYPE = "properties.building_archetype"
_ENVELOPE = f"{_ARCHETYPE}.envelope"
_AREAS = tuple(f"{_ARCHETYPE}.{field}" for field in WALL_RATIO_FIELDS)
_SWITCHES = ("model.physics.net_radiation", "model.physics.storage_heat")
_SPARTACUS_ABOVE = 1000


def _applies(config: SUEWSConfig, *, spartacus: bool) -> bool:
    """Whether EHC runs with, or without, SPARTACUS and a site has an envelope."""
    physics = config.model.physics
    net_radiation = resolve_net_radiation_code(physics)
    return (
        resolve_storage_heat_code(physics) == EHC_STORAGE_HEAT_METHOD
        and net_radiation is not None
        and (net_radiation > _SPARTACUS_ABOVE) == spartacus
        and any(
            getattr(site.properties.building_archetype, "envelope", None) is not None
            for site in config.sites
        )
    )


def _stop(
    ctx: ResolutionContext,
    relation_id: str,
    rule_id: str,
    index: int,
    path: str,
    message: str,
    code: str = "value.out_of_range",
) -> ResolutionConflict:
    """Stop the run where the envelope is given and cannot be used."""
    return ResolutionConflict(
        relation_id=relation_id,
        rule_id=rule_id,
        code=code,
        severity="ERROR",
        site_index=index,
        site_gridid=ctx.config.sites[index].gridiv,
        yaml_path=path,
        related_paths=(),
        authored_value=None,
        derived_value=None,
        message=message,
    )


def _unusable(
    ctx: ResolutionContext, index: int, place: str, facets: list[str]
) -> ResolutionConflict:
    """Stop where no layers come from what the envelope gives at *place*."""
    path = f"sites[{index}].{_ENVELOPE}.{place}".rstrip(".")
    message = (
        f"{path}: no thermal layers can be computed for {', '.join(facets)} from "
        "what is given here. Give a list of layers, each with a thickness, "
        "conductivity, density and specific heat capacity of ordinary size."
    )
    return _stop(ctx, _FACETS_ID, "building_envelope_layers", index, path, message)


def _layer_sites(ctx: ResolutionContext, rule_id: str) -> Iterator[LayerSite]:
    """Give every site as the rule *rule_id* sees it."""
    # Lazy: the catalogue imports the data model.
    from ..validation.catalogue.spartacus_ehc_rules import layer_site
    from ..validation.model_judge import model_context

    user_set = ctx.provenance.user_set_paths
    for site in model_context(ctx.config, (rule_id,)).view.sites:
        yield layer_site(site, user_set_paths=user_set)


def _replace(
    ctx: ResolutionContext,
    relation_id: str,
    index: int,
    owner: Any,
    place: str,
    layers: dict[str, list[float]] | None,
    sources: tuple[str, ...] = (_ENVELOPE,),
) -> Iterator[DerivedValue]:
    """Give *owner*, at *place* of a site, the derived *layers*.

    *owner* is a copy: in a configuration built in Python one roof, one wall or
    one block of layers can stand for several.
    """
    if layers is None:
        return
    # A new block: the references of the old one do not describe it.
    previous, owner.thermal_layers = owner.thermal_layers, ThermalLayers(**layers)
    for field, values in layers.items():
        replaced = getattr(previous, field, None)
        target = f"sites[{index}].properties.{place}.thermal_layers.{field}"
        yield DerivedValue(
            relation_id=relation_id,
            site_index=index,
            site_gridid=ctx.config.sites[index].gridiv,
            target_path=target,
            source_paths=tuple(f"sites[{index}].{source}" for source in sources),
            previous_value=getattr(replaced, "value", replaced),
            resolved_value=values,
            was_user_set=ctx.is_user_set(target),
        )


def _derive_facets(ctx: ResolutionContext) -> RelationOutcome:
    derived: list[DerivedValue] = []
    conflicts: list[ResolutionConflict] = []
    for inputs in _layer_sites(ctx, "envelope_facet_layers_agree"):
        properties = ctx.config.sites[inputs.index].properties
        vertical = properties.vertical_layers.model_copy()
        for kind in ELEMENT_OF:
            facets = [facet.model_copy() for facet in getattr(vertical, kind) or []]
            unusable: dict[str, list[str]] = {}
            for number, facet in enumerate(facets):
                layers = envelope_layers(inputs, kind, number)
                given = facet_construction(inputs, kind, number)
                if given and layers is None:
                    unusable.setdefault(given.place, []).append(f"{kind}[{number}]")
                derived += _replace(
                    ctx,
                    _FACETS_ID,
                    inputs.index,
                    facet,
                    f"vertical_layers.{kind}[{number}]",
                    layers,
                )
            if facets:
                setattr(vertical, kind, facets)
            conflicts.extend(
                _unusable(ctx, inputs.index, place, names)
                for place, names in unusable.items()
            )
        properties.vertical_layers = vertical
    return RelationOutcome(derived=tuple(derived), conflicts=tuple(conflicts))


def _derive_slab(ctx: ResolutionContext) -> RelationOutcome:
    derived: list[DerivedValue] = []
    conflicts: list[ResolutionConflict] = []
    for inputs in _layer_sites(ctx, "envelope_building_slab"):
        properties = ctx.config.sites[inputs.index].properties
        cover = properties.land_cover.model_copy()
        cover.bldgs = cover.bldgs.model_copy()
        derived += _replace(
            ctx,
            _SLAB_ID,
            inputs.index,
            cover.bldgs,
            "land_cover.bldgs",
            envelope_building_slab(inputs),
            sources=(_ENVELOPE, *_AREAS),
        )
        properties.land_cover = cover
        # Every export stops at these, also one that does not ask the rules.
        conflicts.extend(
            _stop(
                ctx,
                _SLAB_ID,
                "envelope_building_slab",
                inputs.index,
                f"sites[{inputs.index}].{finding.path}",
                finding.message,
                finding.code,
            )
            for severity, finding in building_slab_issues(inputs)
            if severity == "ERROR"
        )
    return RelationOutcome(derived=tuple(derived), conflicts=tuple(conflicts))


ENVELOPE_FACET_LAYERS = ParameterRelation(
    relation_id=_FACETS_ID,
    rule_id="envelope_facet_layers_agree",
    description=(
        "With EHC storage heat and SPARTACUS radiation, the five thermal layers "
        "of every roof and wall come from the building envelope where it gives "
        "their construction"
    ),
    reads=(
        *(
            f"sites.*.{_ENVELOPE}.{name}"
            for element in ELEMENT_OF.values()
            for name in (element, f"{element}_by_height")
        ),
        *_SWITCHES,
    ),
    writes=tuple(
        f"sites.*.properties.vertical_layers.{kind}.*.thermal_layers.{field}"
        for kind in ELEMENT_OF
        for field in THERMAL_LAYER_FIELDS
    ),
    depends_on=(),
    apply=_derive_facets,
    applies=partial(_applies, spartacus=True),
)

ENVELOPE_BUILDING_SLAB = ParameterRelation(
    relation_id=_SLAB_ID,
    rule_id="envelope_building_slab",
    description=(
        "With EHC storage heat and no SPARTACUS radiation, the thermal layers of "
        "the buildings come from the building envelope where it gives the "
        "construction of both the wall and the roof"
    ),
    reads=(
        *(f"sites.*.{_ENVELOPE}.{element}" for element in ELEMENT_OF.values()),
        *(f"sites.*.{area}" for area in _AREAS),
        *_SWITCHES,
        "sites.*.properties.land_cover.bldgs.sfr",
    ),
    writes=tuple(
        f"sites.*.properties.land_cover.bldgs.thermal_layers.{field}"
        for field in THERMAL_LAYER_FIELDS
    ),
    depends_on=(),
    counts_if_given=tuple(f"sites.*.{area}" for area in _AREAS),
    apply=_derive_slab,
    applies=partial(_applies, spartacus=False),
)
