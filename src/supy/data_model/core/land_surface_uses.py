"""What the model makes of the soil, water and albedo of the land covers (``value_use``).

``LandCover`` declares these uses, as each needs values of more than one block. A rule
finds the results of a surface by its name, such as
``land_cover.paved.soil_water_that_stays``.
"""

from __future__ import annotations

from .hydro import WATER_DISTRIBUTION_REQUIRED, WaterDistribution
from .read_when import (
    NET_RADIATION,
    NON_WATER_SURFACES,
    SNOW_USE,
    SOIL_MOISTURE,
    SPARTACUS_NET_RADIATION,
    STORAGE_HEAT,
    gt,
    is_in,
    land_cover_sfr,
    not_in,
    read_when,
)
from .value_use import SAVED, WRITTEN, Each, ValueUse

__all__ = ["land_surface_uses"]

_SURFACES = (*NON_WATER_SURFACES, "water")
_VEGETATED = ("evetr", "dectr", "grass")
_STATE = "sites.*.initial_states"
_SPARTACUS_BLOCK = "sites.*.properties.spartacus"
_DESTINATIONS = tuple(n for n in WaterDistribution.model_fields if n.startswith("to_"))


def _started_with(surface: str, field: str, gives: str, unit: str) -> ValueUse:
    """Return the use of a value that a surface with area starts with."""
    value = f"{_STATE}.{surface}.{field}"
    return ValueUse(
        f"@{surface}.{gives}",
        {"saved": f"{value}@{SAVED}", "fresh": value},
        select="continued",
        when=read_when(gt(land_cover_sfr(surface), 0.0)),
        at="src/suews_bridge/src/sim.rs:apply_and_validate_checkpoint",
        unit=unit,
    )


def _new(surface: str, field: str, gives: str, unit: str) -> tuple[ValueUse, ValueUse]:
    """Return the uses of a value that only a new run starts with, and of the saved one.

    What an earlier run reached cannot be changed in the file, so a rule that asks the
    user to look at the value is for new runs.
    """
    value = f"{_STATE}.{surface}.{field}"
    return (
        ValueUse(
            f"@{surface}.saved_{gives}",
            {"saved": f"{value}@{SAVED}", "fresh": "@nothing"},
            select="continued",
            at="src/suews_bridge/src/sim.rs:apply_and_validate_checkpoint",
            unit=unit,
        ),
        ValueUse(
            f"@{surface}.new_{gives}",
            {"value": value, "saved": Each(f"@{{each}}.saved_{gives}", (surface,))},
            by="land_surface_kernels:if_new",
            when=read_when(gt(land_cover_sfr(surface), 0.0)),
            unit=unit,
        ),
    )


def _soil_water(surface: str) -> tuple[ValueUse, ...]:
    """Return the uses of the soil water that a surface starts with.

    The model moves what is above the capacity to runoff before the surfaces exchange
    soil water, but not on paved surfaces and buildings, nor under full snow cover.
    With EHC and SPARTACUS the roofs and walls hold the water of the buildings.
    """
    here, snow = gt(land_cover_sfr(surface), 0.0), is_in(SNOW_USE, "enabled")
    ways = {
        "paved": [[here]],
        "bldgs": [
            [here, snow],
            [here, not_in(STORAGE_HEAT, "ehc")],
            [here, not_in(NET_RADIATION, *SPARTACUS_NET_RADIATION)],
        ],
    }
    snow_cover = Each(
        f"{_STATE}.{surface}.{{each}}", () if surface in ways else ("snowfrac",)
    )
    store = f"{_STATE}.{surface}.soilstore"
    return (
        *_new(surface, "soilstore", "soil_water", "kg m-2"),
        # What the file gives counts, also where roofs and walls hold the water.
        ValueUse(
            f"@{surface}.soil_capacity_given",
            {"value": f".{surface}.soil_store_capacity@{WRITTEN}"},
            by="land_surface_kernels:if_number",
            when=read_when(here),
            unit="kg m-2",
        ),
        ValueUse(
            f"@{surface}.soil_water_that_stays",
            {
                "store": store,
                "saved": Each("@{each}.saved_soil_water", (surface,)),
                "capacity": f".{surface}.soil_store_capacity",
                "snow_cover": snow_cover,
            },
            by="land_surface_kernels:soil_water_that_stays",
            when=read_when(*ways.get(surface, [[here, snow]])),
            at="src/suews/src/suews_phys_waterdist.f95:cal_water_storage",
            unit="kg m-2",
        ),
    )


def _measured_soil(surface: str) -> tuple[ValueUse, ...]:
    """Return the uses of the soil that a measured moisture is taken for."""
    depth = f".{surface}.soil_depth"
    when = read_when([
        gt(land_cover_sfr(surface), 0.0),
        is_in(SOIL_MOISTURE, "observed"),
    ])
    return (
        ValueUse(
            f"@{surface}.measured_soil_depth",
            {"depth": depth},
            by="land_surface_kernels:in_metres",
            when=when,
            unit="m",
        ),
        ValueUse(
            f"@{surface}.water_at_field_capacity",
            {"share": f".{surface}.soil_field_capacity", "depth": depth},
            by="land_surface_kernels:water_in_soil",
            when=when,
            unit="kg m-2",
        ),
    )


def _water_shares(surface: str) -> tuple[ValueUse, ...]:
    """Return the uses of the shares in which water leaves a surface."""
    owned = WATER_DISTRIBUTION_REQUIRED.get(surface, ())
    others = tuple(name for name in _DESTINATIONS if name not in owned)
    shares = f".{surface}.waterdist.{{each}}"
    return (
        ValueUse(
            f"@{surface}.water_shares_total",
            {"shares": Each(shares, owned)},
            by="land_surface_kernels:total",
            when=read_when(gt(land_cover_sfr(surface), 0.0)),
            unit="1",
        ),
        # What the file gives counts, as the run does not read these.
        ValueUse(
            f"@{surface}.water_shares_given",
            {"shares": Each(f"{shares}@{WRITTEN}", owned)},
            by="land_surface_kernels:total",
            unit="1",
        ),
        ValueUse(
            f"@{surface}.water_shares_out_of_place",
            {"shares": Each(f"{shares}@{WRITTEN}", others)},
            by="land_surface_kernels:number_above_none",
            unit="1",
        ),
    )


def _wet_above(surface: str) -> ValueUse:
    """Return the use of the water depth above which a surface counts as fully wet.

    Open water always does.
    """
    return ValueUse(
        f"@{surface}.wet_above",
        {"depth": f".{surface}.wet_threshold"},
        when=read_when(gt(land_cover_sfr(surface), 0.0)),
        unit="mm",
    )


def _albedo(surface: str) -> tuple[ValueUse, ...]:
    """Return the uses of the albedo that a surface with leaves starts with and reaches."""
    return (
        _started_with(surface, "alb_id", "start_albedo", "1"),
        *_new(surface, "alb_id", "albedo", "1"),
        ValueUse(
            f"@{surface}.highest_albedo",
            {
                "start": Each("@{each}.start_albedo", (surface,)),
                "leaves": Each("@{each}.start_leaf_area", (surface,)),
                "lai_min": f".{surface}.lai.lai_min",
                "lai_max": f".{surface}.lai.lai_max",
                "alb_min": f".{surface}.alb_min",
                "alb_max": f".{surface}.alb_max",
            },
            by="land_surface_kernels:highest_albedo",
            when=read_when(gt(land_cover_sfr(surface), 0.0)),
            at="src/suews/src/suews_phys_dailystate.f95:update_Veg",
            unit="1",
        ),
    )


def land_surface_uses() -> tuple[ValueUse, ...]:
    """Return the uses that ``LandCover`` declares."""
    return (
        # What a new run has in place of a value that another run left behind.
        ValueUse("@nothing", {}, by="land_surface_kernels:nothing"),
        *(use for surface in NON_WATER_SURFACES for use in _soil_water(surface)),
        *(use for surface in NON_WATER_SURFACES for use in _measured_soil(surface)),
        *(use for surface in NON_WATER_SURFACES for use in _water_shares(surface)),
        *map(_wet_above, NON_WATER_SURFACES),
        *(
            _started_with(surface, "lai_id", "start_leaf_area", "m2 m-2")
            for surface in _VEGETATED
        ),
        *(use for surface in _VEGETATED for use in _albedo(surface)),
        *(
            ValueUse(
                f"@{surface}.largest_usual_frontal_area",
                {"fraction": f".{surface}.sfr"},
                by="land_surface_kernels:largest_usual_frontal_area",
                unit="1",
            )
            for surface in ("evetr", "dectr")
        ),
        ValueUse(
            "@highest_direct_albedo",
            {
                "fractions": Each(".{each}.sfr", _SURFACES),
                "fixed": Each(".{each}.alb", ("paved", "bldgs", "bsoil", "water")),
                "leafy": Each("@{each}.highest_albedo", _VEGETATED),
                "factor": f"{_SPARTACUS_BLOCK}.ground_albedo_dir_mult_fact",
                "switch": f"{_SPARTACUS_BLOCK}.use_sw_direct_albedo",
            },
            by="land_surface_kernels:highest_direct_albedo",
            at="src/suews/src/suews_phys_spartacus.f95:SPARTACUS",
            unit="1",
        ),
    )
