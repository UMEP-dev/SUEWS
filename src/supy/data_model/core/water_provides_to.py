"""What the area, the soil and the water of the land covers provide to.

The same field serves seven surfaces, and the model treats them differently: only
plants are irrigated, there is no soil below water, water does not drain, and the
water of the buildings may stand on their roof and wall layers instead. The functions
here return the entries of ``provides_to`` for one surface. The fields that hold a
surface or its starting state use them (``provides_to_fields``); a field that means the
same for all surfaces declares its own.

``core.provides_to`` explains the entries. The kernel files named below are in
``src/suews/src``.
"""

from __future__ import annotations

from collections.abc import Iterable
import math
from typing import Any

from .human_activity import _modelled_irrigation_read_when
from . import links_outputs as o
from .provides_to import NONE, demanded_for, goes_into, nothing, only, replacing
from .read_when import (
    EMISSIONS,
    EVAPORATION,
    NET_RADIATION,
    NON_WATER_SURFACES,
    SNOW_USE,
    SOIL_MOISTURE,
    SPARTACUS_NET_RADIATION,
    STORAGE_HEAT,
    WATER_USE,
    any_surface_present,
    gt,
    is_in,
    land_cover_sfr,
    lt,
    not_in,
    read_when,
)

Test = dict[str, Any]
Entries = list[dict[str, Any]]

_IRRIGATION = "sites.*.properties.irrigation"
_HEAT_ROUGHNESS = "model.physics.roughness_length_heat"
_PLANTS = ("evetr", "dectr", "grass")
_PERVIOUS = (*_PLANTS, "bsoil")
_ROUGH = ("bldgs", "evetr", "dectr")

#: The surface that the field belongs to has an area.
_PRESENT = gt(land_cover_sfr("{surface}"), 0.0)
#: It has none. An area is not negative, so "below the smallest number" is zero.
_ABSENT = lt(land_cover_sfr("{surface}"), math.ulp(0.0))
_NO_SNOW = is_in(SNOW_USE, "disabled")
_SPARTACUS = is_in(NET_RADIATION, *SPARTACUS_NET_RADIATION)
_RUTTER = is_in(EVAPORATION, 1)
_SHUTTLEWORTH = is_in(EVAPORATION, 2)
_MODELLED_SOIL = is_in(SOIL_MOISTURE, "modelled")

#: Any of these keeps the water of the buildings on the building surface. Otherwise
#: their roof and wall layers carry it (``use_building_facet_hydrology``).
_NOT_ON_LAYERS = (
    not_in(STORAGE_HEAT, "ehc"),
    not_in(NET_RADIATION, *SPARTACUS_NET_RADIATION),
    is_in(SNOW_USE, "enabled"),
    _ABSENT,
)


def _own(surface: str, *alternatives: Iterable[Test]) -> dict[str, Any]:
    """Condition: one of the *alternatives* holds and *surface* carries its own water."""
    if surface != "bldgs":
        return read_when(*map(list, alternatives))
    return read_when(
        *(
            [*tests, reason]
            for tests in alternatives
            for reason in _NOT_ON_LAYERS
            if not (reason is _ABSENT and _PRESENT in tests)
        )
    )


def _evaporates(*tests: Test) -> tuple[list[Test], list[Test]]:
    """Where the evaporation of a surface is worked out, together with *tests*.

    Without snow the model works it out for all seven surfaces, with snow for those
    with an area (``SUEWS_cal_QE`` and ``SUEWS_cal_snow``).
    """
    return [*tests, _NO_SNOW], [*tests, _PRESENT]


def _deficit(surface: str, *, initial=False) -> dict[str, Any]:
    """Entry for the water in the soil of a land *surface*.

    Its area gives it a share in the mean of the grid cell. The model also prints the
    modelled deficit of each surface, even of one without an area.
    """
    return goes_into(
        "soil_moisture",
        when=_own(surface, [_PRESENT], [_MODELLED_SOIL]),
        outputs=o.soil_deficit(surface, initial=initial),
    )


def _irrigated(*tests: Test) -> dict[str, Any]:
    """Condition: the model irrigates on at least one day of the week, and *tests*."""
    days = _modelled_irrigation_read_when(daywat=f"{_IRRIGATION}.daywat")
    return read_when(*([*day, *tests] for day in days["any_of"]))


# ----------------------------------------------------------------------------------
# The land cover


def beers_entry(outputs=o.BEERS_LOCATION) -> dict[str, Any]:
    """Entry of a value that BEERS takes, whichever surface or site value it is.

    The whole calculation stands behind a test on the area of the buildings, also for
    what it takes of the paved surface (``BEERS_cal_main``).
    """
    return goes_into("beers", outputs=outputs, when=any_surface_present("bldgs"))


def _area(surface: str) -> Entries:
    """Return what the area of *surface* goes into, as a weight.

    It also decides whether many processes do anything for a surface at all; the
    conditions on the entries say that.
    """
    # The model loops over the surfaces of the land and skips those without an area.
    land = any_surface_present(*NON_WATER_SURFACES)
    wetness, soil = o.RATE_BALANCE, o.SOIL_EXCHANGE
    if surface == "bldgs":
        # With facet hydrology cal_building_facet_aggregate also divides
        # both initial stores by the building area before the snapshot.
        wetness = only(*wetness.patterns, "debug.st_Bldgs_prev")
        soil = only(*soil.patterns, "debug.ss_Bldgs_prev")
    entries = [
        # Every surface has a share in the balance of the grid cell.
        goes_into("net_radiation.narp", outputs=NONE),
        # For the buildings and trees also through the mean albedo of ``SPARTACUSParams``.
        goes_into("net_radiation.spartacus", outputs=o.RADIATION),
        goes_into("storage_heat.ohm", outputs=o.OHM),
        goes_into("storage_heat.ehc"),
        goes_into("storage_heat.ehc.implicit"),
        goes_into("energy_balance"),
        goes_into("evaporation", outputs=o.EVAP),
        goes_into("surface_water", outputs=wetness),
        # The means of the land divide by its area, one less that of water.
        goes_into("drainage", when=land, outputs=o.drain(surface)),
        goes_into("soil_moisture", outputs=soil),
        goes_into("snow", outputs=o.snow_cover(surface, "SUEWS.QMRain")),
        # The buildings and trees through the area they cover, the others through
        # the roughness of the ground.
        goes_into("roughness", outputs=o.roughness_area(surface)),
    ]
    if surface in _PLANTS:
        entries += [
            goes_into("water_use"),
            goes_into("leaf_area", outputs=only("SUEWS.LAI"), affects=()),
            goes_into("lumps", outputs=o.PHENOLOGY),
            goes_into("surface_conductance", outputs=o.LAI_RS),
            # Two of the methods take the share of the plants (``cal_z0V``).
            goes_into(
                "roughness_length_heat",
                when=read_when(is_in(_HEAT_ROUGHNESS, "kawai", "adaptive")),
            ),
        ]
    else:
        # The model irrigates plants only; measured water use can be on any surface.
        entries.append(
            goes_into("water_use", when=read_when(is_in(WATER_USE, "observed")))
        )
    if surface in _PERVIOUS:
        entries.append(goes_into("biogenic_co2"))
    if surface in NON_WATER_SURFACES:
        entries.append(goes_into("soil_moisture.observed"))
    if surface in {"paved", "bldgs"}:
        entries.append(beers_entry(o.BEERS_VIEW))
    if surface == "bldgs":
        entries += [
            goes_into("surface_water.facets", when=any_surface_present("bldgs")),
            # STEBBS gives both per area of the building (``SUEWS_cal_Qs``).
            goes_into("storage_heat", when=read_when(is_in(STORAGE_HEAT, "stebbs"))),
            goes_into("anthropogenic_heat", when=read_when(is_in(EMISSIONS, "stebbs"))),
        ]
    return entries


def _soil_water(surface):
    """Infiltration precedes redistribution. SnowCalc sends the excess to runoff."""
    return [
        goes_into(
            "surface_water",
            when=read_when([_PRESENT, _NO_SNOW]),
            outputs=o.redistributed(surface),
        ),
        goes_into(
            "snow",
            when=read_when(_PRESENT),
            outputs=NONE,
            affects=(
                "soil_store_surf",
                "soil_store_surf at step start",
                "soil_store_surf under vegetation",
                "Previous pervious soil store",
                "Vegetation surface and soil stores after SnowCalc",
                "runoff_snowfree, runoffPipes",
                "runoff_tot",
                "ev_tot, qe_tot",
                "surf_chang_tot",
                "Snow contribution to QE",
                "qm, qm_freeze, qm_rain, qe",
            ),
        ),
    ]


def _soil(surface: str) -> dict[str, Entries]:
    """Return what the soil below a land *surface* provides to, by field."""
    exchange = goes_into(
        "soil_moisture",
        when=_own(surface, [_PRESENT, _NO_SNOW]),
        outputs=o.SOIL_EXCHANGE,
    )
    observed = goes_into("soil_moisture.observed", when=read_when(_PRESENT))
    capacity = [_deficit(surface), observed]
    if surface in _PERVIOUS:
        present = read_when(_PRESENT)
        capacity += [
            *_soil_water(surface),
            goes_into("storage_heat.ohm", when=present, outputs=o.OHM),
        ]
    if surface in _PLANTS:
        capacity.append(
            goes_into(
                "water_use.modelled",
                when=_irrigated(),
                outputs=o.automatic_water(surface),
            )
        )
    return {
        "soil_store_capacity": capacity,
        "soil_depth": [exchange, observed],
        "saturated_hydraulic_conductivity": [exchange],
    }


def land_cover_entries(surface: str) -> dict[str, Entries]:
    """Return the entries of *surface* that depend on which surface it is."""
    entries = {"sfr": _area(surface), "wet_threshold": wet_threshold_entries(surface)}
    if surface in _PLANTS:
        albedo = only(f"DailyState.Alb{o.SURFACE[surface]}")
        entries.update(
            dict.fromkeys(
                ("alb_min", "alb_max"),
                [
                    goes_into(
                        "vegetation_state",
                        outputs=albedo,
                        affects=(f"alb{o.SURFACE[surface]}_id",),
                    )
                ],
            )
        )
    if surface != "water":
        entries["snowpack_limit"] = [
            goes_into("snow", when=read_when(_PRESENT), outputs=o.snow_cover(surface))
        ]
    if surface not in _PLANTS:
        entries["irrigation_fraction"] = replacing(
            nothing("the model irrigates plants only"), goes_into("water_use")
        )
    if surface == "water":
        no_soil = nothing("there is no soil below water")
        return entries | {
            **dict.fromkeys(
                (
                    "soil_store_capacity",
                    "soil_depth",
                    "saturated_hydraulic_conductivity",
                ),
                no_soil,
            ),
            "soil_field_capacity": replacing(
                no_soil, goes_into("soil_moisture.observed")
            ),
            "waterdist": nothing("water does not drain to other surfaces"),
        }
    entries |= _soil(surface)
    if surface == "bldgs":
        # A roof or wall layer without its own limit takes the one of the building
        # (``core.building_facet_water``), as the capacity that evaporation asks for.
        entries["state_limit"] = [
            goes_into(
                "evaporation",
                when=read_when([
                    _RUTTER,
                    _PRESENT,
                    is_in(STORAGE_HEAT, "ehc"),
                    _SPARTACUS,
                    _NO_SNOW,
                ]),
                outputs=o.EVAP_FACETS,
            )
        ]
    return entries


def field_capacity_entries() -> Entries:
    """Return what the field capacity of the soil provides to."""
    return [goes_into("soil_moisture.observed", when=read_when(_PRESENT))]


def irrigated_part_entries() -> Entries:
    """Return what the irrigated part of the plants provides to.

    The model prints the irrigation of each kind of plant, also without an area.
    """
    return [
        goes_into(
            "water_use",
            when=read_when(is_in(WATER_USE, "modelled")),
            outputs=o.VEG_WATER,
        )
    ]


def irrigation_coefficient_entries(*, automatic: bool) -> Entries:
    """Return what the coefficients of *automatic* or of manual irrigation provide to.

    The automatic part of the irrigation multiplies the one, the rest the other. The
    reader asks for both.
    """
    part = f"{_IRRIGATION}.faut"
    used = gt(part, 0.0) if automatic else lt(part, 1.0)
    return [
        goes_into(
            "water_use.modelled",
            when=_irrigated(used),
            outputs=o.AUTO_WATER if automatic else o.MANUAL_WATER,
        ),
        demanded_for("input.configuration", when=_irrigated()),
    ]


def wet_threshold_entries(surface) -> Entries:
    """Return what the depth of water that wets a whole surface provides to.

    That of the buildings also serves the roof and wall layers without their own.
    The reader asks for it whatever the evaporation method.
    """
    return [
        goes_into(
            "evaporation",
            when=read_when(*_evaporates(_SHUTTLEWORTH)),
            outputs=o.evaporation(surface),
        ),
        demanded_for("input.configuration", when=read_when(*_evaporates())),
    ]


def water_body_entries(*, printed: bool = False) -> Entries:
    """Return what a property of the water body provides to.

    One that is *printed* at each step has to be there even without open water.
    """
    present = read_when(_PRESENT)
    balance = goes_into(
        "surface_water",
        when=present,
        outputs=o.WATER_RUNOFF,
        affects=(
            "state_surf",
            "state_surf(WaterSurf)",
            "Saved surface wetness",
            "Water-limited evaporation",
            "surf_chang_per_tstep",
        ),
    )
    entries = [
        balance,
        goes_into("snow", when=present, outputs=NONE),
    ]
    if printed:
        return [
            balance,
            goes_into("snow", when=present, outputs=NONE),
            goes_into("input.configuration", outputs=only("SUEWS.FlowCh")),
            demanded_for("input.configuration"),
        ]
    return entries


# ----------------------------------------------------------------------------------
# Storage and drainage

_DRAIN_EQUATION = ".drain_eq"


def drainage_entries(kind: str = "land") -> dict[str, Entries]:
    """Return what storage and drainage provide to, on *kind*: land, bldgs or water.

    Equation 1 drains what exceeds the capacity; 2 and 3 do not ask for it. Water
    does not drain, but the Rutter evaporation takes the capacity of every surface,
    that of the buildings also if their layers carry the water; the result is then
    printed only. The layers drain with the coefficients of the building.
    """
    evaporation = goes_into(
        "evaporation",
        when=read_when(*_evaporates(_RUTTER)),
        outputs=o.evaporation(kind, resistance=False) if kind != "land" else None,
    )
    if kind == "water":
        does_not_drain = replacing(
            nothing("water does not drain"), goes_into("drainage")
        )
        return {
            "store_cap": replacing([evaporation], goes_into("drainage")),
            "store_max": replacing([evaporation], goes_into("drainage")),
            **dict.fromkeys(
                ("drain_eq", "drain_coef_1", "drain_coef_2"), does_not_drain
            ),
        }

    def drains(*tests: Test) -> Entries:
        entries = [
            goes_into(
                "drainage",
                when=_own(kind, [_PRESENT, *tests]),
                outputs=o.drain(kind) if kind != "land" else None,
            )
        ]
        if kind == "bldgs":
            entries.append(
                goes_into("surface_water.facets", when=read_when([_PRESENT, *tests]))
            )
        return entries

    capacity = [*drains(is_in(_DRAIN_EQUATION, 1)), evaporation]
    coefficient = drains(is_in(_DRAIN_EQUATION, 1, 2, 3))
    return {
        "store_cap": capacity,
        "store_max": capacity,
        "drain_eq": drains(),
        "drain_coef_1": coefficient,
        "drain_coef_2": coefficient,
    }


def water_distribution_entries(
    surface: str, destinations: Iterable[str], applicable: Iterable[str]
) -> dict[str, Any]:
    """Return what the shares of the draining water of *surface* provide to.

    Only the *applicable* ones of all *destinations* exist for a surface. With snow
    the model adds them up again and lets the whole run off, but still asks for them.
    """
    shares = [
        goes_into(
            "surface_water",
            when=_own(surface, [_PRESENT, _NO_SNOW]),
            outputs=o.RATE_BALANCE,
        ),
        demanded_for("input.configuration", when=read_when(_PRESENT)),
    ]
    applicable = set(applicable)
    return {
        "provides_to": shares,
        "provides_to_fields": {
            name: replacing(
                nothing("this surface sends no water there"),
                goes_into("surface_water"),
                demanded_for("input.configuration"),
            )
            for name in destinations
            if name not in applicable
        },
    }


# ----------------------------------------------------------------------------------
# The starting state


def starting_water_entries(surface: str) -> dict[str, Entries]:
    """Return what the water on and below *surface* at the start provides to.

    The model asks for both on every surface. If the layers of the buildings carry
    their water, theirs replaces that of the building (``reconcile_building_facet_ledger``).
    """
    asked_for = demanded_for("input.configuration")
    own = _own(surface, [_PRESENT])
    state = [
        goes_into(
            "evaporation",
            when=_own(surface, *_evaporates()),
            outputs=o.evaporation(surface),
        ),
        goes_into("surface_water", when=own, outputs=o.wetness(surface, initial=True)),
        # With snow, what stands on a surface without an area stays there and is printed.
        goes_into("snow", outputs=o.snow_cover(surface)),
    ]
    # STEBBS replaces the storage heat of the buildings.
    ohm = [_PRESENT] + [not_in(STORAGE_HEAT, "stebbs")] * (surface == "bldgs")
    state.append(goes_into("storage_heat.ohm", when=read_when(ohm), outputs=o.OHM))
    if surface == "water":
        # A deep water body mixes heat over its depth (``ehc_seb_linearisation``).
        state.append(goes_into("storage_heat.ehc.implicit", when=read_when(_SPARTACUS)))
        return {
            "state": [*state, asked_for],
            "soilstore": [
                asked_for,
                goes_into(
                    "soil_moisture",
                    outputs=only("debug.ss_Water_prev", "debug.ss_Water_next"),
                    affects=("soil_store_surf snapshot",),
                ),
            ],
        }
    state.append(goes_into("drainage", when=own, outputs=o.drain(surface)))

    soil = [_deficit(surface, initial=True)]
    if surface in _PERVIOUS:
        present = read_when(_PRESENT)
        soil += [
            *_soil_water(surface),
            goes_into("storage_heat.ohm", when=present, outputs=o.OHM),
        ]
    if surface in _PLANTS:
        # Automatic irrigation fills up to a depth of water on and in the soil.
        filled = goes_into(
            "water_use.modelled", when=_irrigated(), outputs=o.automatic_water(surface)
        )
        state.append(filled)
        soil.append(filled)
    return {"state": [*state, asked_for], "soilstore": [*soil, asked_for]}
