"""Short patterns for the exact fields a check reads.

A check names every field it reads in its ``reads`` declaration. Many of those
fields differ only in the surface or the day, so a declaration is written as a
few patterns and expanded here. Each expanded path names one field; ``*`` is
left for list positions only (``sites.*``, ``vertical_layers.roofs.*``).

A declaration names a whole block (``properties.lumps``) only where the check
asks whether the block is there and reads nothing in it.
"""

from collections.abc import Iterable
from itertools import chain
import re

from ...core.read_when import IRRIGATION_WEEKDAYS
from ..rules.land_cover_kernels import NON_WATER_SURFACE_NAMES, VEGETATED_SURFACES

_GROUPS: dict[str, tuple[str, ...]] = {
    "<surface>": (*NON_WATER_SURFACE_NAMES, "water"),
    "<land>": NON_WATER_SURFACE_NAMES,
    "<vegetated>": tuple(name for name, _ in VEGETATED_SURFACES),
    "<day>": ("working_day", "holiday"),
    "<weekday>": IRRIGATION_WEEKDAYS,
}
_GROUP = re.compile(r"<\w+>|\{[^{}]*\}")


def _expand(pattern: str) -> Iterable[str]:
    match = _GROUP.search(pattern)
    if match is None:
        yield pattern
        return
    group = match.group()
    names = _GROUPS[group] if group[0] == "<" else group[1:-1].split(",")
    for name in names:
        yield from _expand(pattern[: match.start()] + name + pattern[match.end() :])


def field_paths(*patterns: str) -> tuple[str, ...]:
    """Return the field paths that *patterns* stand for.

    Parameters
    ----------
    *patterns : str
        Configuration paths. ``{a,b}`` stands for each listed name;
        ``<surface>`` for the seven land covers, ``<land>`` for the six that
        are not water, ``<vegetated>`` for evergreen trees, deciduous trees and
        grass, ``<day>`` for working days and holidays, and ``<weekday>`` for
        the seven days of the week.

    Returns
    -------
    tuple of str
        Each path once, in the order the patterns give them.

    Raises
    ------
    KeyError
        If a pattern uses an unknown ``<name>``.

    Examples
    --------
    >>> field_paths("sites.*.{name,gridiv}")
    ('sites.*.name', 'sites.*.gridiv')
    """
    return tuple(dict.fromkeys(chain.from_iterable(map(_expand, patterns))))


def property_paths(*patterns: str) -> tuple[str, ...]:
    """Return ``field_paths`` for patterns written below ``sites.*.properties``."""
    return field_paths(*(f"sites.*.properties.{pattern}" for pattern in patterns))


def _parameter_paths(block: str, names: Iterable[str]) -> tuple[str, ...]:
    """Return one path per parameter; a profile holds one field per day."""
    return property_paths(
        *(
            f"{block}.{name}.<day>"
            if name.startswith("profile_")
            else f"{block}.{name}"
            for name in names
        )
    )


#: The fields of the ``stebbs`` block that the kernel can read, in reporting order.
_STEBBS_PARAMETERS: tuple[str, ...] = (
    "convection_coefficient_wall_internal",
    "convection_coefficient_roof_internal",
    "convection_coefficient_internal_mass",
    "convection_coefficient_ground_floor_internal",
    "convection_coefficient_window_internal",
    "convection_coefficient_wall_external",
    "convection_coefficient_roof_external",
    "convection_coefficient_window_external",
    "depth_ground",
    "thermal_conductivity_ground",
    "threshold_metabolism",
    "ratio_latent_sensible",
    "daylight_control",
    "threshold_lighting_illuminance",
    "internal_shading",
    "reduction_factor_shading",
    "temperature_threshold_shading",
    "radiation_threshold_shading",
    "profile_appliance",
    "power_density_lighting",
    "efficiency_heating_system_air",
    "destination_waste_heat",
    "fraction_convective_heating",
    "max_power_cooling_system_air",
    "efficiency_cooling_system_air",
    "rate_ventilation",
    "temperature_air_outdoor_initial",
    "temperature_air_indoor_initial",
    "thickness_hot_water_tank_wall",
    "temperature_mains_water",
    "surface_area_hot_water_tank",
    "setpoint_temperature_heating_water",
    "emissivity_hot_water_tank_wall",
    "thickness_hot_water_vessel_wall",
    "volume_hot_water",
    "surface_area_hot_water",
    "rate_flow_hot_water",
    "profile_flow_hot_water",
    "specific_heat_capacity_hot_water",
    "specific_heat_capacity_hot_water_tank_wall",
    "specific_heat_capacity_hot_water_vessel_wall",
    "density_hot_water",
    "density_hot_water_tank_wall",
    "density_hot_water_vessel_wall",
    "conductivity_hot_water_tank_wall",
    "convection_coefficient_hot_water_tank_wall_internal",
    "convection_coefficient_hot_water_tank_wall_external",
    "conductivity_hot_water_vessel_wall",
    "convection_coefficient_hot_water_tank_vessel_internal",
    "convection_coefficient_hot_water_tank_vessel_external",
    "emissivity_hot_water_vessel_wall",
    "efficiency_heating_system_water",
)

#: Those of the ``building_archetype`` block.
_ARCHETYPE_PARAMETERS: tuple[str, ...] = (
    "archetype_name",
    "archetype_building_count",
    "occupants",
    "profile_metabolism",
    "archetype_height",
    "area_footprint",
    "area_wall_external",
    "ratio_internal_mass_volume",
    "area_internal_mass",
    "ratio_window_to_wall",
    "thickness_wall",
    "conductivity_wall",
    "density_wall",
    "specific_heat_capacity_wall",
    "fraction_heat_capacity_wall_external",
    "emissivity_wall_external",
    "emissivity_wall_internal",
    "transmissivity_wall_external",
    "absorptivity_wall_external",
    "reflectivity_wall_external",
    "thickness_roof",
    "conductivity_roof",
    "density_roof",
    "specific_heat_capacity_roof",
    "emissivity_roof_external",
    "emissivity_roof_internal",
    "transmissivity_roof_external",
    "absorptivity_roof_external",
    "reflectivity_roof_external",
    "thickness_ground_floor",
    "conductivity_ground_floor",
    "density_ground_floor",
    "specific_heat_capacity_ground_floor",
    "thickness_window",
    "conductivity_window",
    "density_window",
    "specific_heat_capacity_window",
    "emissivity_window_external",
    "emissivity_window_internal",
    "transmissivity_window_external",
    "absorptivity_window_external",
    "reflectivity_window_external",
    "density_internal_mass",
    "specific_heat_capacity_internal_mass",
    "emissivity_internal_mass",
    "max_power_heating_system_air",
    "volume_hot_water_tank",
    "max_power_heating_system_water",
    "setpoint_temperature_heating_air",
    "setpoint_temperature_cooling_air",
    "profile_setpoint_temperature_heating_air",
    "profile_setpoint_temperature_cooling_air",
    "fraction_heat_capacity_roof_external",
    "thickness_roof_outer",
    "conductivity_roof_outer",
    "density_roof_outer",
    "specific_heat_capacity_roof_outer",
    "thickness_wall_outer",
    "conductivity_wall_outer",
    "density_wall_outer",
    "specific_heat_capacity_wall_outer",
)

#: The areas that weight wall and roof in the slab of the building (gh#3320).
ENVELOPE_AREA_PATHS: tuple[str, ...] = property_paths(
    "building_archetype.{area_wall_external,area_footprint}"
)
#: What the building envelope says of the roofs and walls (gh#3319).
ENVELOPE_FACET_PATHS: tuple[str, ...] = property_paths(
    "building_archetype.envelope.{wall,roof}.*.{thickness,conductivity,density,"
    "specific_heat_capacity}",
    "building_archetype.envelope.{wall_by_height,roof_by_height}.*.*.{thickness,"
    "conductivity,density,specific_heat_capacity}",
)

#: Every field of the ``stebbs`` and ``building_archetype`` site blocks.
STEBBS_PARAMETER_PATHS: tuple[str, ...] = (
    *_parameter_paths("stebbs", _STEBBS_PARAMETERS),
    *_parameter_paths("building_archetype", _ARCHETYPE_PARAMETERS),
)
