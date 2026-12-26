"""Rules for ``building_archetype.envelope`` (gh#3318)."""

from collections.abc import Iterator, Mapping, Sequence
from typing import Any

from ..read_conditions import compile_activation_graph
from ..rules.spartacus_ehc_kernels import valid_count
from ..rules.typed_view import SiteView, TypedConfigView, model_bool
from .field_paths import field_paths, property_paths
from .rules_core import RulesRegistry, ValidationResult
from .spartacus_ehc_rules import layer_site

_BLOCK = "properties.building_archetype.envelope"
_ELEMENTS = ("wall", "roof", "window", "ground_floor")
_BY_HEIGHT = ("wall_by_height", "roof_by_height")
_LABELS = field_paths("sites.*.{name,gridiv}")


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
    reads=_LABELS,
    judges_together=property_paths(
        f"building_archetype.envelope.{{{','.join(_ELEMENTS)}}}.*.insulation",
        f"building_archetype.envelope.{{{','.join(_BY_HEIGHT)}}}.*.*.insulation",
        "vertical_layers.nlayer",
    ),
    when=_has_envelope,
    when_description="sites that give building_archetype.envelope",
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
    capacity, both above zero. An element has at most one layer marked as
    insulation. ``wall_by_height`` and ``roof_by_height`` have one entry for
    each vertical layer.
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
                    )
                )
        count = layer_site(site).count
        for name in _BY_HEIGHT:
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
    reads=(*_LABELS, *property_paths("building_archetype.envelope")),
    judges_alone=property_paths("building_archetype.envelope"),
    when=_has_envelope,
    when_description="sites that give building_archetype.envelope",
    codes=("field.unused_value",),
)
def validate_envelope_used(context) -> list[ValidationResult]:
    """Tell the user when the run does not use ``building_archetype.envelope``.

    This is so when no scheme chosen for the run reads the block. No scheme reads
    it yet, so every run that has one gets the warning. The run goes ahead with
    the thermal inputs given elsewhere.
    """
    graph = compile_activation_graph()
    return [
        _result(
            site,
            "",
            "field.unused_value",
            "is given, but no scheme chosen for this run reads it, so it has no "
            "effect on the results.",
            severity="WARNING",
        )
        for site in context.view.sites
        if _envelope(site) is not None
        and not any(
            graph.is_read(context.view.raw, f"sites[{site.index}].{_BLOCK}.{name}")
            for name in (*_ELEMENTS, *_BY_HEIGHT, "internal_mass")
        )
    ]
