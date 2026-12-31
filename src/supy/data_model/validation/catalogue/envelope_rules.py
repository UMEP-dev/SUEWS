"""Rules for ``building_archetype.envelope`` (gh#3318 to gh#3320)."""

from collections.abc import Iterator, Mapping, Sequence
from typing import Any

from ..read_conditions import compile_activation_graph
from ..required_fields import EHC_STORAGE_HEAT_METHOD
from ..rules.envelope_kernels import building_slab_issues, unused_facet_layers
from ..rules.spartacus_ehc_kernels import valid_count
from ..rules.typed_view import SiteView, TypedConfigView, model_bool
from .field_paths import (
    ENVELOPE_AREA_PATHS,
    ENVELOPE_FACET_PATHS,
    field_paths,
    property_paths,
)
from .rules_core import RulesRegistry, ValidationResult
from .spartacus_ehc_rules import layer_site

_BLOCK = "properties.building_archetype.envelope"
_ELEMENTS = ("wall", "roof", "window", "ground_floor")
_BY_HEIGHT = ("wall_by_height", "roof_by_height")
_ALL = (*_ELEMENTS, *_BY_HEIGHT, "internal_mass")
_LABELS = field_paths("sites.*.{name,gridiv}")
#: The schemes that decide whether an element is read.
_SWITCHES = field_paths("model.physics.{net_radiation,storage_heat}")


def _envelope(site: SiteView) -> Mapping[str, Any] | None:
    """Return the envelope block of *site*, or None where it gives none."""
    block = site.building_archetype.get("envelope")
    return block if isinstance(block, Mapping) else None


def _has_envelope(view: TypedConfigView) -> bool:
    return any(_envelope(site) is not None for site in view.sites)


def _items(value: Any) -> Sequence[Any]:
    return value if isinstance(value, (list, tuple)) else ()


def _element_lists(envelope: Mapping[str, Any]) -> Iterator[tuple[str, Any]]:
    """Give each list of layers in *envelope* with its path below the block."""
    for name in _ELEMENTS:
        yield name, envelope.get(name)
    for name in _BY_HEIGHT:
        for index, layers in enumerate(_items(envelope.get(name))):
            yield f"{name}[{index}]", layers


def _result(
    site: SiteView, field: str, code: str, message: str, *, severity: str = "ERROR"
) -> ValidationResult:
    place = f"building_archetype.envelope.{field}".rstrip(".")
    return ValidationResult(
        status=severity,
        category="STRUCTURE",
        parameter=place,
        path=f"sites[{site.index}].properties.{place}",
        site_index=site.index,
        site_gridid=site.model_gridiv,
        message=f"{site.model_name}: {place} {message}",
        code=code,
        verdict="needs_input" if severity == "ERROR" else "notice",
    )


@RulesRegistry.add_rule(
    "building_envelope_layers",
    title="Building envelope layers",
    category="STRUCTURE",
    blocking_class="invariant",
    reads=(*_LABELS, *_SWITCHES),
    judges_together=property_paths(
        f"building_archetype.envelope.{{{','.join(_ELEMENTS)}}}.*.insulation",
        f"building_archetype.envelope.{{{','.join(_BY_HEIGHT)}}}.*.*.insulation",
        "vertical_layers.nlayer",
    ),
    switch_paths=_SWITCHES,
    when=_has_envelope,
    when_description="sites that give building_archetype.envelope",
    codes=("value.out_of_range",),
    own_codes={
        "building.envelope_height_mismatch": (
            "A list of envelope layers by height does not have one entry for each "
            "vertical layer."
        ),
        "building.several_insulation_layers": (
            "More than one layer of a building element is marked as insulation."
        ),
    },
)
def validate_envelope_layers(context) -> list[ValidationResult]:
    """Check the layers that ``building_archetype.envelope`` gives.

    Every layer gives its thickness, conductivity, density and specific heat
    capacity, all above zero. Internal mass gives its density and specific heat
    capacity, both above zero. With EHC storage heat and SPARTACUS radiation,
    ``wall_by_height`` and ``roof_by_height`` have one entry for each vertical
    layer. An element with more than one layer marked as insulation gives a
    warning.

    Notes
    -----
    - No other scheme reads the lists by height, so their length does not matter
      there.
    - No scheme reads the mark for insulation yet, so the run goes ahead.
    - Where the run takes thermal layers from the envelope, numbers from which none
      can be computed, such as a thickness of 1e300, are an error as well.
    """
    results = []
    for site in context.view.sites:
        envelope = _envelope(site)
        if envelope is None:
            continue
        for name, layers in _element_lists(envelope):
            marked = [
                number
                for number, layer in enumerate(_items(layers), start=1)
                if isinstance(layer, Mapping)
                and model_bool(layer.get("insulation"), default=False)
            ]
            if len(marked) > 1:
                numbers = ", ".join(map(str, marked))
                results.append(
                    _result(
                        site,
                        name,
                        "building.several_insulation_layers",
                        f"marks layers {numbers} (counted from outside) as "
                        "insulation. Mark at most one layer of an element.",
                        severity="WARNING",
                    )
                )
        count = layer_site(site).count
        for name in _BY_HEIGHT if _solves_facet_layers(context.view) else ():
            entries = envelope.get(name)
            if (
                isinstance(entries, (list, tuple))
                and valid_count(count)
                and len(entries) != count
            ):
                given = f"{len(entries)} {'entry' if len(entries) == 1 else 'entries'}"
                results.append(
                    _result(
                        site,
                        name,
                        "building.envelope_height_mismatch",
                        f"has {given}, but vertical_layers.nlayer is "
                        f"{count}. Give one list of layers for each vertical layer.",
                    )
                )
    return results


@RulesRegistry.add_rule(
    "building_envelope_unused",
    title="Building envelope not used by the run",
    category="STRUCTURE",
    blocking_class="advisory",
    reads=(
        *_LABELS,
        *_SWITCHES,
        *property_paths(
            "building_archetype.envelope",
            f"building_archetype.envelope.{{{','.join(_ALL)}}}",
        ),
    ),
    judges_alone=property_paths("building_archetype.envelope"),
    switch_paths=_SWITCHES,
    when=_has_envelope,
    when_description="sites that give building_archetype.envelope",
    codes=("field.unused_value",),
)
def validate_envelope_used(context) -> list[ValidationResult]:
    """Tell the user when the run does not use ``building_archetype.envelope``.

    This is so when no scheme chosen for the run reads an element that the block
    gives. The run goes ahead with the thermal inputs given elsewhere.

    Notes
    -----
    - EHC storage heat reads the roof and the wall, with SPARTACUS radiation also
      by height. No scheme reads the other elements yet.
    """
    graph = compile_activation_graph()
    results = []
    for site in context.view.sites:
        envelope = _envelope(site)
        if envelope is None:
            continue
        given = [name for name in _ALL if envelope.get(name) is not None]
        block = f"sites[{site.index}].{_BLOCK}"
        if not any(graph.is_read(context.view.raw, f"{block}.{n}") for n in given):
            results.append(
                _result(
                    site,
                    "",
                    "field.unused_value",
                    "is given, but no scheme chosen for this run reads it, so it has "
                    "no effect on the results.",
                    severity="WARNING",
                )
            )
    return results


def _ehc_with_envelope(view: TypedConfigView) -> bool:
    return view.physics.code(
        "storage_heat", 1
    ) == EHC_STORAGE_HEAT_METHOD and _has_envelope(view)


def _solves_facet_layers(view: TypedConfigView) -> bool:
    return view.physics.is_spartacus_enabled and _ehc_with_envelope(view)


def _solves_building_slab(view: TypedConfigView) -> bool:
    return not view.physics.is_spartacus_enabled and _ehc_with_envelope(view)


@RulesRegistry.add_rule(
    "envelope_facet_layers_agree",
    title="Roof and wall layers agree with the envelope",
    category="STRUCTURE",
    blocking_class="advisory",
    reads=(*_LABELS, *_SWITCHES),
    judges_together=(
        *ENVELOPE_FACET_PATHS,
        *property_paths("vertical_layers.{roofs,walls}.*.thermal_layers.{dz,k,rho_cp}"),
    ),
    switch_paths=_SWITCHES,
    when=_solves_facet_layers,
    when_description=(
        "EHC storage heat with SPARTACUS radiation, at sites that give "
        "building_archetype.envelope"
    ),
    own_codes={
        "building.facet_layers_mismatch": (
            "Thermal layers given for the roofs or walls are not used, because the "
            "building envelope gives other ones."
        ),
    },
)
def validate_facet_layers(context) -> list[ValidationResult]:
    """Warn when the envelope replaces thermal layers given for a roof or wall.

    With EHC storage heat and SPARTACUS radiation, the model solves heat
    conduction through the five ``thermal_layers`` of every roof and wall in
    ``vertical_layers``. Where ``building_archetype.envelope`` gives the layers of
    the roof or the wall, the five are derived from them (#3319), and the
    ``thermal_layers`` in ``vertical_layers`` can be left out. Values given there
    that differ by more than one part in a million are not used, and the validator
    warns. The run is not stopped.

    Notes
    -----
    - There is one finding for the roofs and one for the walls, which names the
      layers of ``vertical_layers`` concerned.
    - ``wall_by_height`` and ``roof_by_height`` give each height its own layers.
      They take the place of ``wall`` and ``roof``.
    - With up to five layers, every boundary between them is kept, and the layers
      that resolve the daily heat wave least are cut into thinner ones. With more,
      neighbouring layers are merged first, those whose merging changes the daily
      heat flux least. Total resistance and heat capacity do not change.
    - Where the envelope does not give the roof, or the wall, ``vertical_layers``
      is used and nothing is reported.
    - A list that is missing, too short or holds a value that is no number is not
      compared.
    """
    return [
        ValidationResult(
            status="WARNING",
            category="STRUCTURE",
            parameter=finding.path,
            path=f"sites[{site.index}].{finding.path}",
            site_index=site.index,
            site_gridid=site.model_gridiv,
            message=finding.message,
            code=finding.code,
            verdict="notice",
        )
        for site in context.view.sites
        for finding in unused_facet_layers(layer_site(site))
    ]


@RulesRegistry.add_rule(
    "envelope_building_slab",
    title="Building slab from the envelope",
    category="STRUCTURE",
    blocking_class="invariant",
    reads=(*_LABELS, *_SWITCHES, *property_paths("land_cover.bldgs.sfr")),
    judges_together=(
        *ENVELOPE_AREA_PATHS,
        *property_paths(
            "building_archetype.envelope.{wall,roof}.*.{thickness,conductivity,"
            "density,specific_heat_capacity}",
            "land_cover.bldgs.thermal_layers.{dz,k,rho_cp}",
        ),
    ),
    switch_paths=_SWITCHES,
    when=_solves_building_slab,
    when_description=(
        "EHC storage heat without SPARTACUS radiation, at sites with buildings that "
        "give the wall or the roof in building_archetype.envelope"
    ),
    codes=("field.needed_by_scheme", "value.out_of_range", "value.wrong_type"),
    own_codes={
        "building.envelope_incomplete": (
            "The building envelope gives only one of the wall and the roof, so the "
            "slab of the building cannot be derived from it."
        ),
        "building.slab_layers_mismatch": (
            "Thermal layers given for the buildings are not used, because the "
            "building envelope gives other ones."
        ),
    },
)
def validate_building_slab(context) -> list[ValidationResult]:
    """Check what the envelope gives for the slab of the building.

    With EHC storage heat and no SPARTACUS radiation, the model solves heat
    conduction through one five-layer slab for the whole building. Where
    ``building_archetype.envelope`` gives the layers of both the wall and the
    roof, the slab is derived from them (#3320), and
    ``land_cover.bldgs.thermal_layers`` can be left out. Values given there that
    differ by more than one part in a million are not used, and the validator
    warns.

    The slab weights the wall by ``area_wall_external / area_footprint`` of
    ``building_archetype``. An area that is left out, or not a number above zero, is
    an error.

    Notes
    -----
    - A site without buildings keeps its ``land_cover.bldgs.thermal_layers``.
    - Where the envelope gives only one of the wall and the roof, the run keeps
      ``land_cover.bldgs.thermal_layers``, and the validator names what is missing.
    - Wall and roof are each cut into five layers. Their first layers act in
      parallel, and so do the second ones and so on. The heat capacity per building
      plan area does not change. The cuts are those with which the daily heat flux
      and the steady heat loss come closest to the wall and the roof added up.
    - Numbers from which no slab can be computed, such as a thickness of 1e300, are
      an error at the envelope.
    - ``wall_by_height`` and ``roof_by_height`` are not used for the slab.
    - ``area_wall_external`` includes the windows. The whole of it counts as wall.
    - A list that is missing, too short or holds a value that is no number is not
      compared.
    """
    return [
        ValidationResult(
            status=severity,
            category="STRUCTURE",
            parameter=finding.path,
            path=f"sites[{site.index}].{finding.path}",
            site_index=site.index,
            site_gridid=site.model_gridiv,
            message=finding.message,
            code=finding.code,
            verdict="needs_input" if severity == "ERROR" else "notice",
        )
        for site in context.view.sites
        for severity, finding in building_slab_issues(
            layer_site(site, user_set_paths=context.user_set_paths)
        )
    ]
