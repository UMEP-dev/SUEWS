"""What the model makes of the vertical layers, walls and roofs (``value_use``).

``VerticalLayers``, ``LandCover`` and ``ArchetypeProperties`` declare these uses. A rule
finds a result by the name of the block that declares it, such as
``vertical_layers.mean_building_height``.
"""

from __future__ import annotations

from .read_when import (
    NET_RADIATION,
    SNOW_USE,
    SPARTACUS_NET_RADIATION,
    STEBBS_ENABLED,
    STORAGE_HEAT,
    gt,
    is_in,
    land_cover_sfr,
    not_in,
    read_when,
)
from .value_use import WRITTEN, Each, ValueUse

__all__ = ["archetype_uses", "building_uses", "layer_uses"]

_PROPERTIES = "sites.*.properties"
_COVER = f"{_PROPERTIES}.land_cover"
_TREE_HEIGHTS = ("evetr.height_evergreen_tree", "dectr.height_deciduous_tree")
_TREE_COVER = ("evetr.sfr", "dectr.sfr")
_ARCHETYPE = f"{_PROPERTIES}.building_archetype"
_SPARTACUS = "src/suews/src/suews_phys_spartacus.f95:SPARTACUS"
_FACETS = {"wall": "walls", "roof": "roofs"}
_COLUMNS = ("dz", "k", "rho_cp")
#: What the heat capacity of a wall or roof, or of a layer of it, follows from.
_HEAT_CAPACITY = ("thickness", "density", "specific_heat_capacity")
_LAYER_NUMBERS = (*_HEAT_CAPACITY, "conductivity")

_WITH_SPARTACUS = is_in(NET_RADIATION, *SPARTACUS_NET_RADIATION)
_WITH_EHC = is_in(STORAGE_HEAT, "ehc")
_HAS_BUILDINGS = gt(land_cover_sfr("bldgs"), 0.0)
#: EHC then solves one slab for the whole building.
_ONE_SLAB = (
    _WITH_EHC,
    not_in(NET_RADIATION, *SPARTACUS_NET_RADIATION),
    _HAS_BUILDINGS,
)


def _envelope(part: str) -> Each:
    """Return the numbers of the layers that the envelope gives for a wall or roof."""
    return Each(f"{_ARCHETYPE}.envelope.{part}.{{each}}", _LAYER_NUMBERS)


def _slab_from() -> dict[str, str | Each]:
    """Return what the slab of the building follows from."""
    return {
        "wall": _envelope("wall.*"),
        "roof": _envelope("roof.*"),
        # An area that is left out has no default here.
        "areas": Each(
            f"{_ARCHETYPE}.{{each}}@{WRITTEN}", ("area_wall_external", "area_footprint")
        ),
    }


def _geometry() -> tuple[ValueUse, ...]:
    return (
        *(
            ValueUse(
                f"@{result}",
                {"height": ".height"},
                by=f"layer_kernels:{result}",
                when=read_when(_WITH_SPARTACUS),
                at=_SPARTACUS,
                unit="m",
            )
            for result in ("distance_from_ground", "top", "highest")
        ),
        # SPARTACUS divides the fraction by the scale. It has no use for that of a
        # layer without buildings, or without vegetation.
        *(
            ValueUse(
                f"@smallest_{kind}_scale",
                {"fraction": f".{kind}_frac", "scale": f".{kind}_scale"},
                by="layer_kernels:smallest_scale",
                when=read_when(_WITH_SPARTACUS),
                at=_SPARTACUS,
                unit="m",
            )
            for kind in ("building", "veg")
        ),
        ValueUse(
            "@lowest_vegetation",
            {"fraction": ".veg_frac"},
            by="layer_kernels:lowest_vegetation",
            at=_SPARTACUS,
            unit="1",
        ),
        # The vegetation in the layers ends with it.
        ValueUse(
            "@end_of_trees",
            {
                "height": ".height",
                "tallest": f"{_COVER}@tallest_tree",
                "trees": Each(f"{_COVER}.{{each}}", _TREE_HEIGHTS),
                "cover": Each(f"{_COVER}.{{each}}", _TREE_COVER),
            },
            by="layer_kernels:end_of_trees",
            when=read_when(_WITH_SPARTACUS),
            at=_SPARTACUS,
            unit="m",
        ),
        *(
            ValueUse(
                f"@{field}_above_trees",
                {"height": ".height", **fields, "tree": "@end_of_trees"},
                by=f"layer_kernels:{kernel}_above_trees",
                at=_SPARTACUS,
                unit="1",
            )
            for field, kernel, fields in (
                ("veg_frac", "vegetation", {"fraction": ".veg_frac"}),
                (
                    "veg_scale",
                    "scale",
                    {"fraction": ".veg_frac", "scale": ".veg_scale"},
                ),
            )
        ),
    )


def _said_twice() -> tuple[ValueUse, ...]:
    """Return what the layers say of things that other fields give too."""
    return (
        ValueUse(
            "@vegetation_top",
            {"height": ".height", "fraction": ".veg_frac"},
            by="layer_kernels:vegetation_top",
            unit="m",
        ),
        ValueUse(
            "@mean_building_height",
            {"height": ".height", "fraction": ".building_frac"},
            by="layer_kernels:mean_building_height",
            unit="m",
        ),
        *(
            ValueUse(
                f"@lowest_{result}",
                {"fraction": f".{kind}_frac", "cover": cover},
                by="layer_kernels:lowest_fraction",
                when=read_when(_WITH_SPARTACUS),
                unit="1",
            )
            for result, kind, cover in (
                ("building_fraction", "building", f"{_COVER}.bldgs.sfr"),
                ("tree_fraction", "veg", f"{_COVER}@tree_cover"),
            )
        ),
        *(
            ValueUse(
                f"@mean_{field}",
                {
                    "values": Each(
                        f".{{each}}.*.{field}@{WRITTEN}", ("roofs", "walls")
                    ),
                    "height": ".height",
                    "fraction": ".building_frac",
                    "scale": ".building_scale",
                },
                by="layer_kernels:mean_water_depth",
                when=read_when([
                    _WITH_EHC,
                    _WITH_SPARTACUS,
                    is_in(SNOW_USE, "disabled"),
                    _HAS_BUILDINGS,
                ]),
                at="src/suews/src/suews_phys_waterdist.f95:use_building_facet_hydrology",
                unit="mm",
            )
            for field in ("state_limit", "wet_threshold")
        ),
        *(
            ValueUse(
                f"@{element}_layers_off_envelope",
                {
                    "given": Each(
                        f".{facets}.*.thermal_layers.{{each}}@{WRITTEN}", _COLUMNS
                    ),
                    "layers": _envelope(f"{element}.*"),
                    "by_height": _envelope(f"{element}_by_height.*.*"),
                },
                by="layer_kernels:facets_off_envelope",
                when=read_when([_WITH_EHC, _WITH_SPARTACUS]),
                at="src/supy/data_model/core/envelope_thermal_layers.py:_unusable",
                unit="1",
            )
            for element, facets in _FACETS.items()
        ),
    )


def layer_uses() -> tuple[ValueUse, ...]:
    """Return the uses that ``VerticalLayers`` declares."""
    return (
        *_geometry(),
        *_said_twice(),
        ValueUse(
            "@lowest_wall_specular_frac",
            {"parts": ".walls.*.wall_specular_frac"},
            by="layer_kernels:lowest",
            when=read_when([_WITH_SPARTACUS, _HAS_BUILDINGS], [_WITH_SPARTACUS, _WITH_EHC]),
            at=_SPARTACUS,
            unit="1",
        ),
        ValueUse(
            "@highest_direct_roof_albedo",
            {
                "fraction": ".building_frac",
                "albedo": ".roofs.*.alb",
                "factor": ".roofs.*.roof_albedo_dir_mult_fact",
                "switch": f"{_PROPERTIES}.spartacus.use_sw_direct_albedo",
            },
            by="layer_kernels:highest_direct_roof_albedo",
            when=read_when(_WITH_SPARTACUS),
            at=_SPARTACUS,
            unit="1",
        ),
    )


def building_uses() -> tuple[ValueUse, ...]:
    """Return the uses about buildings and trees that ``LandCover`` declares."""
    tree_heights = Each(".{each}", _TREE_HEIGHTS)
    return (
        ValueUse(
            "@tallest_tree",
            {"heights": tree_heights},
            by="layer_kernels:tallest",
            when=read_when(_WITH_SPARTACUS),
            unit="m",
        ),
        ValueUse(
            "@tallest_tree_present",
            {
                "heights": tree_heights,
                "cover": Each(".{each}", _TREE_COVER),
            },
            by="layer_kernels:tallest_present",
            when=read_when(_WITH_SPARTACUS),
            unit="m",
        ),
        ValueUse(
            "@tree_cover",
            {"parts": Each(".{each}.sfr", ("evetr", "dectr"))},
            by="layer_kernels:sum_of_parts",
            unit="1",
        ),
        *(
            ValueUse(
                f"@bldgs.{field}_given",
                {"value": f".bldgs.{field}@{WRITTEN}"},
                by="land_surface_kernels:if_number",
                when=read_when(_HAS_BUILDINGS),
                unit="mm",
            )
            for field in ("state_limit", "wet_threshold")
        ),
        ValueUse(
            "@bldgs.layers_off_envelope",
            {
                "given": Each(f".bldgs.thermal_layers.{{each}}@{WRITTEN}", _COLUMNS),
                **_slab_from(),
            },
            by="layer_kernels:slab_off_envelope",
            when=read_when([*_ONE_SLAB]),
            at="src/supy/data_model/core/envelope_thermal_layers.py:_unusable",
            unit="1",
        ),
    )


def archetype_uses() -> tuple[ValueUse, ...]:
    """Return the uses about walls and roof that ``ArchetypeProperties`` declares."""
    return (
        *(
            ValueUse(
                f"@radiation_total.{facet}",
                {
                    "parts": Each(
                        f".{{each}}_{facet}_external",
                        ("reflectivity", "absorptivity", "transmissivity"),
                    )
                },
                by="layer_kernels:sum_of_parts",
                when=read_when(is_in(STEBBS_ENABLED, True)),
                unit="1",
            )
            for facet in _FACETS
        ),
        # Without ``capacitance: parameterise`` the outer layers are not read, and the
        # share is given.
        *(
            ValueUse(
                f"@outer_capacity_share.{facet}",
                {
                    "whole": Each(f".{{each}}_{facet}", _HEAT_CAPACITY),
                    "outer": Each(f".{{each}}_{facet}_outer", _LAYER_NUMBERS),
                },
                by="layer_kernels:outer_capacity_share",
                when=read_when(is_in(STEBBS_ENABLED, True)),
                at="src/suews/src/suews_phys_stebbs.f95:calculate_x1",
                unit="1",
            )
            for facet in _FACETS
        ),
        ValueUse(
            "@slab_layers",
            _slab_from(),
            by="layer_kernels:slab_layers",
            when=read_when([*_ONE_SLAB]),
            at="src/supy/data_model/core/envelope_thermal_layers.py:_unusable",
            unit="1",
        ),
    )
