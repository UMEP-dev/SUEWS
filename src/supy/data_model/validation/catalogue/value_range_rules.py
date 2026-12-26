"""Numbers that cannot be negative, wherever the run uses them.

The model does not stop at a negative rate, depth or fraction: it calculates on
and gives a wrong result.

Left out of the list are

- the coefficients of fitted equations, which may be negative (``ie_a``, ``ie_m``,
  ``resp_b``, ``s1``, ``s2``);
- numbers that a run asks for also where it does not use them, such as the traffic
  profile, the depths of snow clearing and the irrigated fraction of a surface;
  there a file from old tables can hold ``-999``;
- numbers for which ``-999`` has a meaning: in ``veg_ext`` that the model
  calculates the value, at all hours of an irrigation profile an even one;
- numbers that the model takes as 0 when they are negative (``min_res_bioco2``,
  ``emission_co2_point_source``, ``veg_contact_fraction_const``,
  ``snowpack_limit``);
- numbers with a limit on their field, and numbers that another rule judges.
"""

from __future__ import annotations

from collections.abc import Iterator, Mapping, Sequence
from typing import Any

from ...core.physics_families import read_renamed_key
from ..rules.land_cover_kernels import format_site_label
from ..rules.typed_view import SiteView, as_float, unwrap_entry
from .field_paths import field_paths, property_paths
from .rules_core import RulesRegistry, ValidationContext, ValidationResult
from .waiting import what_decides

#: The numbers the rule judges. Each says in the data model when the run needs it.
NOT_NEGATIVE = property_paths(
    "conductance.{g_max,g_k,g_q_base,g_q_shape,g_sm,kmax}",
    "land_cover.<land>.{wet_threshold,soil_depth,saturated_hydraulic_conductivity}",
    "land_cover.<land>.storage_drain_params.{drain_coef_1,drain_coef_2}",
    "land_cover.<vegetated>.{max_conductance,alpha_bio_co2,beta_bio_co2,"
    "theta_bio_co2,resp_a}",
    "land_cover.water.state_limit",
    "vertical_layers.{roofs,walls}.*.soil_store_capacity",
    "vertical_layers.walls.*.wall_specular_frac",
    "spartacus.{air_ext_lw,air_ext_sw}",
    "snow.{snow_density_min,snow_density_max,tau_cold_snow,tau_melting_snow,"
    "tau_refreezing_snow,temperature_melt_factor,radiation_melt_factor}",
    "irrigation.internalwateruse_h",
    "irrigation.daywatper.<weekday>",
    "anthropogenic_emissions.heat.{qf_a,ah_min,popdensdaytime,ahprof_24hr}.<day>",
    "anthropogenic_emissions.co2.{emission_factor_co2_fuel,"
    "emission_factor_energy_vehicle,emission_co2_metabolism_max,"
    "emission_co2_metabolism_min}",
    "anthropogenic_emissions.co2.{emission_factor_co2_vehicle,traffic_rate}.<day>",
    "stebbs.profile_appliance.<day>",
    "building_archetype.profile_metabolism.<day>",
)


def _entries(block: Any, names: Sequence[str], place: str) -> Iterator[tuple[str, Any]]:
    """Give each entry that *names* stands for below *block*, with its place."""
    if not names:
        yield place, block
        return
    name, *below = names
    if name == "*":
        if isinstance(block, (list, tuple)):
            for position, entry in enumerate(block):
                yield from _entries(entry, below, f"{place}[{position}]")
    elif isinstance(block, Mapping):
        entry = read_renamed_key(block, name)
        if entry is not None:
            yield from _entries(entry, below, f"{place}.{name}")


def _negative_numbers(site: SiteView, pattern: str) -> Iterator[tuple[str, list[str]]]:
    """Give each place of *pattern* that holds negative numbers, and these in words."""
    names = pattern.removeprefix("sites.*.properties.").split(".")
    if names[0] == "land_cover" and site.surface_sfr(names[1]) == 0:
        # Some CO2 methods ask for the values of all plants, but calculate with those
        # of the plants that have an area. There ``-999`` stands for no value.
        return
    top = f"sites[{site.index}].properties"
    for place, entry in _entries(site.properties, names, top):
        held = unwrap_entry(entry)
        profile = isinstance(held, Mapping)
        found = [
            f"{number:g} at {key}" if profile else f"{number:g}"
            for key, value in (held.items() if profile else [("", held)])
            if (number := as_float(value)) is not None and number < 0
        ]
        if found:
            yield place, found


def _is_negative(site: SiteView, pattern: str) -> bool:
    return any(True for _ in _negative_numbers(site, pattern))


@RulesRegistry.add_rule(
    "numbers_not_negative",
    title="Numbers that cannot be negative",
    category="PHYSICS",
    reads=(
        *field_paths("sites.*.{name,gridiv}"),
        *property_paths("land_cover.<surface>.sfr"),
    ),
    needs=NOT_NEGATIVE,
    waits_for=what_decides(NOT_NEGATIVE, reported=_is_negative),
    when_description="always; each number only where the run uses it",
    codes=("value.out_of_range",),
)
def validate_numbers_not_negative(context: ValidationContext) -> list[ValidationResult]:
    """Refuse a negative number where only zero and above has a meaning.

    These are conductances, depths, storage capacities, drainage and respiration
    coefficients, population densities, emission factors, profile values and
    fractions. The model does not stop at a negative one: it calculates on and
    gives a wrong result.

    Notes
    -----
    - A number that the run does not use is not judged, such as a plant value on a
      site without that plant, or a snow value without the snow scheme.
    - A profile is judged value by value, and named once.
    - ``-999`` counts as any other negative number.
    - A missing or null value, or one that is no finite number, is left to other
      checks.
    """
    results: list[ValidationResult] = []
    for site in context.view.sites:
        label = format_site_label(site.model_name, site.model_gridiv, site.index)
        for pattern in NOT_NEGATIVE:
            for path, found in _negative_numbers(site, pattern):
                if not context.needs(path):
                    continue
                field = path.partition(".properties.")[2]
                got = ", ".join(found[:3])
                if len(found) > 3:
                    got += f" and {len(found) - 3} more"
                results.append(
                    ValidationResult(
                        status="ERROR",
                        category="PHYSICS",
                        parameter=field,
                        path=path,
                        site_index=site.index,
                        site_gridid=site.model_gridiv,
                        message=f"{label}: {field} cannot be negative, got {got}",
                        code="value.out_of_range",
                    )
                )
    return results
