"""Relation between the building envelope and the layers EHC solves.

With EHC storage heat and SPARTACUS radiation the kernel solves conduction
through the five ``thermal_layers`` of every roof and wall in
``vertical_layers``. Where ``building_archetype.envelope`` gives the
construction of the roof or the wall, this relation (gh#3319) derives those
five layers from it. The rule ``envelope_facet_layers_agree`` reports layers
that the user wrote and the run does not use.
"""

from __future__ import annotations

from typing import TYPE_CHECKING

from ..validation.required_fields import EHC_STORAGE_HEAT_METHOD, THERMAL_LAYER_FIELDS
from ..validation.rules.envelope_kernels import (
    ELEMENT_OF,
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
    from .config import SUEWSConfig

RELATION_ID = "envelope_facet_layers"
_ENVELOPE = "properties.building_archetype.envelope"
_SPARTACUS_ABOVE = 1000


def _applies(config: SUEWSConfig) -> bool:
    """Whether the run solves roof and wall layers and a site has an envelope."""
    physics = config.model.physics
    net_radiation = resolve_net_radiation_code(physics)
    return (
        resolve_storage_heat_code(physics) == EHC_STORAGE_HEAT_METHOD
        and net_radiation is not None
        and net_radiation > _SPARTACUS_ABOVE
        and any(
            getattr(site.properties.building_archetype, "envelope", None) is not None
            for site in config.sites
        )
    )


def _unusable(
    index: int, gridid: int | None, place: str, facets: list[str]
) -> ResolutionConflict:
    """Stop the run where the envelope is given at *place* and cannot be used."""
    path = f"sites[{index}].{_ENVELOPE}.{place}".rstrip(".")
    return ResolutionConflict(
        relation_id=RELATION_ID,
        rule_id="building_envelope_layers",
        code="value.out_of_range",
        severity="ERROR",
        site_index=index,
        site_gridid=gridid,
        yaml_path=path,
        related_paths=(),
        authored_value=None,
        derived_value=None,
        message=(
            f"{path}: no thermal layers can be computed for {', '.join(facets)} from "
            "what is given here. Give a list of layers, each with a thickness, "
            "conductivity, density and specific heat capacity of ordinary size."
        ),
    )


def _apply(ctx: ResolutionContext) -> RelationOutcome:
    # Lazy: the catalogue imports the data model.
    from ..validation.catalogue.spartacus_ehc_rules import layer_site
    from ..validation.model_judge import model_context

    derived: list[DerivedValue] = []
    conflicts: list[ResolutionConflict] = []
    view = model_context(ctx.config, ("envelope_facet_layers_agree",)).view
    for site_view in view.sites:
        index, site = site_view.index, ctx.config.sites[site_view.index]
        inputs = layer_site(site_view)
        # Written to copies: in a configuration built in Python one roof or wall,
        # or one block of layers, can stand for several.
        vertical = site.properties.vertical_layers.model_copy()
        for kind in ELEMENT_OF:
            facets = list(getattr(vertical, kind) or [])
            unusable: dict[str, list[str]] = {}
            for number, facet in enumerate(facets):
                layers = envelope_layers(inputs, kind, number)
                if layers is None:
                    if given := facet_construction(inputs, kind, number):
                        unusable.setdefault(given.place, []).append(f"{kind}[{number}]")
                    continue
                place = (
                    f"sites[{index}].properties.vertical_layers.{kind}[{number}]"
                    ".thermal_layers"
                )
                # A new block: the references of the old one do not describe it.
                previous = facet.thermal_layers
                facets[number] = facet.model_copy(
                    update={"thermal_layers": ThermalLayers(**layers)}
                )
                for field, values in layers.items():
                    replaced = getattr(previous, field, None)
                    derived.append(
                        DerivedValue(
                            relation_id=RELATION_ID,
                            site_index=index,
                            site_gridid=site.gridiv,
                            target_path=f"{place}.{field}",
                            source_paths=(f"sites[{index}].{_ENVELOPE}",),
                            previous_value=getattr(replaced, "value", replaced),
                            resolved_value=values,
                            was_user_set=ctx.is_user_set(f"{place}.{field}"),
                        )
                    )
            if facets:
                setattr(vertical, kind, facets)
            conflicts.extend(
                _unusable(index, site.gridiv, place, names)
                for place, names in unusable.items()
            )
        site.properties.vertical_layers = vertical
    return RelationOutcome(derived=tuple(derived), conflicts=tuple(conflicts))


ENVELOPE_FACET_LAYERS = ParameterRelation(
    relation_id=RELATION_ID,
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
        "model.physics.net_radiation",
        "model.physics.storage_heat",
    ),
    writes=tuple(
        f"sites.*.properties.vertical_layers.{kind}.*.thermal_layers.{field}"
        for kind in ELEMENT_OF
        for field in THERMAL_LAYER_FIELDS
    ),
    depends_on=(),
    apply=_apply,
    applies=_applies,
)
