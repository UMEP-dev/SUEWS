"""Behavioural witnesses for scheme-gated nullable entries in the schema ledger.

gh#2309: ``schema_contract_baseline.json`` classifies some ``Optional``-with-default
fields as ``legitimately_optional_nullable`` because ``SUEWSConfig`` rejects an
explicit null wherever the selected scheme reads the field and accepts it where
nothing reads it. A ledger label cannot show that on its own, so each such group
is listed in ``WITNESS_GROUPS`` below with the YAML positions and physics settings
that exercise it:

- every ledger entry in a witnessed group must produce at least one case, and a
  group whose fields are read somewhere must reject null in at least one case;
- every case loads a real configuration through ``SUEWSConfig.from_dict`` and
  checks that an explicit null is rejected (naming the field) or accepted.

Removing the validator behind a group therefore fails here rather than leaving a
debt field silently relabelled as nullable.
"""

from __future__ import annotations

from collections.abc import Callable
import copy
from dataclasses import dataclass
from importlib import import_module
import json
from pathlib import Path
import re
import sys
from typing import Any

from pydantic import ValidationError
import pytest

from supy.data_model.core import SUEWSConfig
from supy.data_model.validation.derived_fields import unused_when_omitted
from supy.data_model.core.physics_written import WRITTEN_FORMS

_DATA_MODEL_DIR = Path(__file__).resolve().parent
if str(_DATA_MODEL_DIR) not in sys.path:
    sys.path.insert(0, str(_DATA_MODEL_DIR))
build_anchor_dict = import_module("_physics_anchors").build_anchor_dict

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-SCHEMA", "C-VALID"),
]

BASELINE_PATH = Path(__file__).resolve().parent / "schema_contract_baseline.json"
NULLABLE = "legitimately_optional_nullable"
BASE = "all_surfaces_baseline"
SNOW = "snow_cold"
EHC_SPARTACUS = "spartacus_ehc_stebbs"
IRRIGATION = "irrigation_and_dls"

LAND_COVER = {
    "PavedProperties": ("paved",),
    "BldgsProperties": ("bldgs",),
    "EvetrProperties": ("evetr",),
    "DectrProperties": ("dectr",),
    "GrassProperties": ("grass",),
    "BsoilProperties": ("bsoil",),
    "WaterProperties": ("water",),
    "SurfaceProperties": (
        "paved",
        "bldgs",
        "evetr",
        "dectr",
        "grass",
        "bsoil",
        "water",
    ),
    "NonVegetatedSurfaceProperties": ("paved", "bldgs", "bsoil", "water"),
    "VegetatedSurfaceProperties": ("evetr", "dectr", "grass"),
}
INITIAL_STATES = {
    "InitialStatePaved": ("paved",),
    "InitialStateBldgs": ("bldgs",),
    "InitialStateEvetr": ("evetr",),
    "InitialStateDectr": ("dectr",),
    "InitialStateGrass": ("grass",),
    "InitialStateBsoil": ("bsoil",),
    "InitialStateWater": ("water",),
    "InitialStateVeg": ("evetr", "dectr", "grass"),
}
# gen_building() reads these only under the named capacitance method.
CAPACITANCE_ONLY = {
    "fraction_heat_capacity_roof_external": 1,
    "fraction_heat_capacity_wall_external": 1,
    **dict.fromkeys(
        (
            "thickness_roof_outer",
            "conductivity_roof_outer",
            "density_roof_outer",
            "specific_heat_capacity_roof_outer",
            "thickness_wall_outer",
            "conductivity_wall_outer",
            "density_wall_outer",
            "specific_heat_capacity_wall_outer",
        ),
        2,
    ),
}


# Temperatures the kernel reads with STEBBS off, stated from
# the read site (ehc_implicit_boundaries in suews_ctrl_driver.f95, storage
# heat 5) rather than from the validator's own table, so removing the guard
# fails here.
EHC_READS_WITH_STEBBS_OFF = frozenset({
    "temperature_air_indoor_initial",
    "temperature_air_month_mean_diffmax",
})

Mutator = Callable[[dict[str, Any]], None]


@dataclass(frozen=True)
class Case:
    """One explicit-null load with its expected outcome."""

    key: str
    label: str
    anchor: str
    mutate: Mutator | None
    path: tuple[Any, ...]
    rejected: bool
    bare_null: bool = False

    @property
    def fragment(self) -> str:
        """Dotted YAML position the rejection message must name."""
        if self.path[2] == "initial_states":
            if isinstance(self.path[4], int):
                return f"initial_states.{self.path[3]}[{self.path[4]}].{self.path[5]}"
            return f"initial_states.{self.path[3]}.{self.path[4]}"
        if self.path[3] == "land_cover":
            return f"land_cover.{self.path[4]}.{self.path[5]}"
        if self.path[3] in {"anthropogenic_emissions", "irrigation"}:
            return ".".join(str(part) for part in self.path[3:])
        # STEBBS messages name the field within its block.
        return str(self.path[-1])


def _physics(**options: Any) -> Mutator:
    def mutate(data: dict[str, Any]) -> None:
        data["model"]["physics"].update(options)

    return mutate


def _chain(*mutators: Mutator) -> Mutator:
    def mutate(data: dict[str, Any]) -> None:
        for mutator in mutators:
            mutator(data)

    return mutate


def _stebbs(*, enabled: bool, capacitance: int = 0) -> Mutator:
    def mutate(data: dict[str, Any]) -> None:
        physics = data["model"]["physics"]
        physics.pop("stebbsmethod", None)
        physics["stebbs"] = {
            "enabled": enabled,
            "capacitance": WRITTEN_FORMS["capacitance"][capacitance],
            "setpoint": "constant",
            "same_albedo_wall": "disabled",
            "same_albedo_roof": "disabled",
            "same_emissivity_wall": "disabled",
            "same_emissivity_roof": "disabled",
        }

    return mutate


def _point_source(data: dict[str, Any]) -> None:
    # Every biogenic method also requires the CO2 point source.
    data["sites"][0]["properties"]["anthropogenic_emissions"]["co2"][
        "emission_co2_point_source"
    ] = {"value": 0.0}


def _lc(surface: str, field: str) -> tuple[Any, ...]:
    return ("sites", 0, "properties", "land_cover", surface, field)


def _irrigation_fraction(key: str) -> list[Case]:
    cls, field = key.split(".")
    cases = []
    for surf in LAND_COVER[cls]:
        cases += [
            Case(
                key,
                f"{surf}, modelled water use",
                BASE,
                None,
                _lc(surf, field),
                surf in {"evetr", "dectr", "grass"},
            ),
            Case(
                key,
                f"{surf}, observed water use",
                BASE,
                _physics(water_use="observed"),
                _lc(surf, field),
                False,
            ),
        ]
    return cases


def _snowpack_limit(key: str) -> list[Case]:
    cls, field = key.split(".")
    cases = []
    for surf in LAND_COVER[cls]:
        cases += [
            Case(
                key, f"{surf}, snow on", SNOW, None, _lc(surf, field), surf != "water"
            ),
            Case(key, f"{surf}, snow off", BASE, None, _lc(surf, field), False),
        ]
    return cases


def _unread_at_position(key: str) -> list[Case]:
    cls, field = key.split(".")
    if field == "snowpack_limit":
        return [Case(key, "water, snow on", SNOW, None, _lc("water", field), False)]
    if field == "irrigation_fraction":
        return _irrigation_fraction(key)
    if cls == "SnowParams":
        path = ("sites", 0, "properties", "snow", field)
        return [
            Case(
                key,
                f"snow on, storage heat {sh}",
                SNOW,
                _physics(storage_heat=WRITTEN_FORMS["storage_heat"][sh]),
                path,
                False,
            )
            for sh in (1, 6)
        ]
    return [
        Case(
            key,
            f"{surf}, storage heat {sh}",
            BASE,
            _physics(storage_heat=WRITTEN_FORMS["storage_heat"][sh]),
            _lc(surf, field),
            False,
        )
        for surf in LAND_COVER[cls]
        for sh in (1, 6)
    ]


def _bioco2_fallback_mutator(surf: str, *, sentinel: bool) -> Mutator:
    """Zero out earlier vegetated surface(s), optionally adding a ``-999`` sentinel."""

    def mutate(data: dict[str, Any]) -> None:
        lc = data["sites"][0]["properties"]["land_cover"]
        evetr_sfr = lc["evetr"]["sfr"]["value"]
        lc["evetr"]["sfr"]["value"] = 0.0
        lc["paved"]["sfr"]["value"] += evetr_sfr
        if surf == "grass":
            dectr_sfr = lc["dectr"]["sfr"]["value"]
            lc["dectr"]["sfr"]["value"] = 0.0
            lc["paved"]["sfr"]["value"] += dectr_sfr
        if sentinel:
            lc["evetr"]["alpha_bio_co2"] = {"value": -999.0}

    return mutate


def _bioco2_enh_vegetated(key: str) -> list[Case]:
    cls, field = key.split(".")
    cases = []
    for surf in LAND_COVER[cls]:
        if surf == "evetr":
            continue
        path = _lc(surf, field)
        cases.extend([
            Case(
                key,
                f"{surf}, general model (32) absent evergreen with -999 sentinel",
                BASE,
                _chain(
                    _point_source,
                    _physics(emissions={"heat": "J11", "co2": {"anthropogenic": "qf_linked", "biogenic": "bellucco_general"}}),
                    _bioco2_fallback_mutator(surf, sentinel=True),
                ),
                path,
                True,
            ),
            Case(
                key,
                f"{surf}, general model (32) absent evergreen with valid legacy coefficients",
                BASE,
                _chain(
                    _point_source,
                    _physics(emissions={"heat": "J11", "co2": {"anthropogenic": "qf_linked", "biogenic": "bellucco_general"}}),
                    _bioco2_fallback_mutator(surf, sentinel=False),
                ),
                path,
                False,
            ),
            Case(
                key,
                f"{surf}, rectangular hyperbola (12)",
                BASE,
                _chain(_point_source, _physics(emissions={"heat": "J11", "co2": {"anthropogenic": "qf_linked", "biogenic": "rectangular"}})),
                path,
                False,
            ),
        ])
    return cases


def _ohm_thresholds_gated(key: str) -> list[Case]:
    cls, field = key.split(".")
    wet_dry_surfaces = {"evetr", "dectr", "grass", "bsoil"}
    cases = []
    for surf in LAND_COVER[cls]:
        if field == "ohm_threshold_wet_dry" and surf not in wet_dry_surfaces:
            continue
        path = _lc(surf, field)
        # Rejected under OHM (1) and DyOHM (6); accepted under observed (0) and EHC (5).
        cases.append(
            Case(
                key,
                f"{surf}, OHM (1)",
                BASE,
                _physics(storage_heat={"value": "ohm"}),
                path,
                True,
            )
        )
        cases.append(
            Case(
                key,
                f"{surf}, DyOHM (6)",
                BASE,
                _physics(storage_heat={"value": "dyohm"}),
                path,
                True,
            )
        )
        cases.append(
            Case(
                key,
                f"{surf}, observed (0)",
                BASE,
                _physics(storage_heat={"value": "observed"}),
                path,
                False,
            )
        )
        cases.append(
            Case(
                key,
                f"{surf}, EHC (5)",
                EHC_SPARTACUS,
                _physics(storage_heat={"value": "ehc"}),
                path,
                False,
            )
        )
        if surf == "bldgs" and field == "ohm_threshold_summer_winter":
            cases.append(
                Case(
                    key,
                    "bldgs, STEBBS storage heat (7)",
                    EHC_SPARTACUS,
                    _physics(storage_heat={"value": "stebbs"}),
                    path,
                    False,
                )
            )
    return cases


def _bioco2_enh_evergreen(key: str) -> list[Case]:
    _, field = key.split(".")
    path = _lc("evetr", field)
    return [
        Case(
            key,
            "general model (32)",
            BASE,
            _chain(_point_source, _physics(emissions={"heat": "J11", "co2": {"anthropogenic": "qf_linked", "biogenic": "bellucco_general"}})),
            path,
            True,
        ),
        Case(
            key,
            "rectangular hyperbola (12)",
            BASE,
            _chain(_point_source, _physics(emissions={"heat": "J11", "co2": {"anthropogenic": "qf_linked", "biogenic": "rectangular"}})),
            path,
            False,
        ),
    ]


def _initial_temperature(key: str) -> list[Case]:
    cls, field = key.split(".")
    if cls == "SurfaceInitialState":
        # Roof and wall facets: tsfc read by SPARTACUS, tin by EHC beside it when it
        # couples the surfaces explicitly.
        cases = []
        for facet in ("roofs", "walls"):
            path = ("sites", 0, "initial_states", facet, 0, field)
            for coupling in ("explicit", "implicit"):
                cases.append(
                    Case(
                        key,
                        f"{facet}, SPARTACUS + EHC, {coupling}",
                        EHC_SPARTACUS,
                        _physics(ehc_surface_coupling=coupling),
                        path,
                        field == "tsfc" or coupling == "explicit",
                    )
                )
            cases.append(Case(key, f"{facet}, NARP + OHM", BASE, None, path, False))
            if field == "tin":
                cases.append(
                    Case(
                        key,
                        f"{facet}, SPARTACUS + STEBBS (7)",
                        EHC_SPARTACUS,
                        _physics(storage_heat={"value": "stebbs"}),
                        path,
                        False,
                    )
                )
        return cases
    cases = []
    for surf in INITIAL_STATES[cls]:
        path = ("sites", 0, "initial_states", surf, field)
        # The explicit coupling of EHC reads it, that of buildings without SPARTACUS.
        narp = _physics(
            ehc_surface_coupling="explicit", net_radiation={"narp": {"ldown": "air"}}
        )
        cases += [
            Case(key, f"{surf}, explicit EHC", EHC_SPARTACUS, narp, path, True),
            Case(key, f"{surf}, implicit EHC", EHC_SPARTACUS, None, path, False),
            Case(
                key,
                f"{surf}, explicit EHC + SPARTACUS",
                EHC_SPARTACUS,
                _physics(ehc_surface_coupling="explicit"),
                path,
                surf != "bldgs",
            ),
        ]
        cases.append(Case(key, f"{surf}, OHM", BASE, None, path, False))
    return cases


def _stebbs_cases(key: str, *section: str) -> list[Case]:
    """Cases for a field of a *section* of ``properties``, or of ``properties``."""
    _, field = key.split(".")
    path = ("sites", 0, "properties", *section, field)
    capacitance = CAPACITANCE_ONLY.get(field, 0)
    if field == "temperature_air_annual_mean":
        cases = [
            Case(
                key,
                "STEBBS on, OHM",
                BASE,
                _stebbs(enabled=True, capacitance=0),
                path,
                True,
            ),
            Case(
                key,
                "STEBBS off, observed (0, reads the deep-soil temperature)",
                BASE,
                _chain(_stebbs(enabled=False), _physics(storage_heat={"value": "observed"})),
                path,
                True,
            ),
            Case(
                key,
                "STEBBS off, EHC explicit (5, coupling=0)",
                BASE,
                _chain(
                    _stebbs(enabled=False),
                    _physics(
                        storage_heat={"value": "ehc"},
                        ehc_surface_coupling={"value": "explicit"},
                    ),
                ),
                path,
                True,
            ),
            Case(
                key,
                "STEBBS off, EHC implicit (5, coupling=1)",
                BASE,
                _chain(
                    _stebbs(enabled=False),
                    _physics(
                        storage_heat={"value": "ehc"},
                        ehc_surface_coupling={"value": "implicit"},
                    ),
                ),
                path,
                True,
            ),
            Case(
                key,
                "STEBBS off, ordinary OHM (1, skips Ts_*_dyohm)",
                BASE,
                _stebbs(enabled=False),
                path,
                False,
            ),
            Case(
                key,
                "STEBBS off, DyOHM-building (8)",
                BASE,
                _chain(_stebbs(enabled=False), _physics(storage_heat={"value": "dyohm_building"})),
                path,
                False,
            ),
        ]
        return cases
    cases = [
        Case(
            key,
            f"STEBBS on, capacitance {capacitance}",
            BASE,
            _stebbs(enabled=True, capacitance=capacitance),
            path,
            True,
        ),
        Case(key, "STEBBS off, OHM", BASE, _stebbs(enabled=False), path, False),
    ]
    if field in EHC_READS_WITH_STEBBS_OFF:
        cases.append(
            Case(
                key,
                "STEBBS off, EHC reads the shared temperature",
                BASE,
                _chain(_stebbs(enabled=False), _physics(storage_heat={"value": "ehc"})),
                path,
                True,
            )
        )
    if capacitance:
        cases.append(
            Case(
                key,
                "STEBBS on, capacitance 0",
                BASE,
                _stebbs(enabled=True),
                path,
                False,
            )
        )
    return cases


def _day_profile(key: str) -> list[Case]:
    """Witness every DayProfile field against apply_anthro_emis_overrides gates.

    Gates are stated directly from the engine bridge (yaml_config.rs) rather
    than imported from required_fields.py so removing a guard fails here.
    """
    _, day = key.split(".")

    def _path(section: str, field: str) -> tuple[Any, ...]:
        return (
            "sites",
            0,
            "properties",
            "anthropogenic_emissions",
            section,
            field,
            day,
        )

    def _case(
        section: str,
        field: str,
        label: str,
        anchor: str,
        mutate: Mutator | None,
        rejected: bool,
    ) -> Case:
        return Case(
            key,
            f"{section}.{field}, {label}",
            anchor,
            mutate,
            _path(section, field),
            rejected,
            bare_null=True,
        )

    cases: list[Case] = []
    # Degree-day base temperatures: read where heat is modelled.
    for field in ("baset_cooling", "baset_heating"):
        cases += [
            _case(
                "heat",
                field,
                "emissions 0",
                BASE,
                _physics(emissions={"value": "observed"}),
                False,
            ),
            _case("heat", field, "emissions 2", BASE, None, True),
            _case(
                "heat",
                field,
                "emissions 7 (STEBBS)",
                EHC_SPARTACUS,
                _physics(emissions={"value": "stebbs"}, storage_heat={"value": "stebbs"}),
                False,
            ),
        ]
    # Read with the heat of human metabolism; the population density with J11 too.
    for field in ("qf0_beu", "popdensdaytime"):
        cases += [
            _case(
                "heat",
                field,
                "emissions 5 (J11 detailed)",
                BASE,
                _physics(emissions={"heat": "J11", "co2": {"anthropogenic": "detailed"}}),
                True,
            ),
            _case("heat", field, "emissions 2", BASE, None, field == "popdensdaytime"),
            _case(
                "heat",
                field,
                "emissions 0",
                BASE,
                _physics(emissions={"value": "observed"}),
                False,
            ),
            _case(
                "heat",
                field,
                "emissions 7 (STEBBS)",
                EHC_SPARTACUS,
                _physics(emissions={"value": "stebbs"}, storage_heat={"value": "stebbs"}),
                False,
            ),
        ]
    # Jarvi et al. (2011) heat basis: units digit 2 or 5.
    for field in ("qf_a", "qf_b", "qf_c"):
        cases += [
            _case("heat", field, "emissions 2 (J11)", BASE, None, True),
            _case(
                "heat",
                field,
                "emissions 5 (J11 detailed)",
                BASE,
                _physics(emissions={"heat": "J11", "co2": {"anthropogenic": "detailed"}}),
                True,
            ),
            _case(
                "heat",
                field,
                "emissions 1 (L11)",
                BASE,
                _physics(emissions={"heat": "L11"}),
                False,
            ),
            _case(
                "heat",
                field,
                "emissions 0",
                BASE,
                _physics(emissions={"value": "observed"}),
                False,
            ),
        ]
    # Loridan et al. (2011) / updated heat basis: units digit 1, 3, 4 or 6.
    for field in ("ah_min", "ah_slope_heating"):
        cases += [
            _case(
                "heat",
                field,
                "emissions 1 (L11)",
                BASE,
                _physics(emissions={"heat": "L11"}),
                True,
            ),
            _case(
                "heat",
                field,
                "emissions 4 (L11 detailed)",
                BASE,
                _physics(emissions={"heat": "L11", "co2": {"anthropogenic": "detailed"}}),
                True,
            ),
            _case("heat", field, "emissions 2 (J11)", BASE, None, False),
            _case(
                "heat",
                field,
                "emissions 0",
                BASE,
                _physics(emissions={"value": "observed"}),
                False,
            ),
        ]
    # Updated L11 cooling slope: units digit 3 or 6.
    cases += [
        _case(
            "heat",
            "ah_slope_cooling",
            "emissions 3",
            BASE,
            _physics(emissions={"heat": "L11_UPDATED"}),
            True,
        ),
        _case(
            "heat",
            "ah_slope_cooling",
            "emissions 6",
            BASE,
            _physics(emissions={"heat": "L11_UPDATED", "co2": {"anthropogenic": "detailed"}}),
            True,
        ),
        _case(
            "heat",
            "ah_slope_cooling",
            "emissions 1",
            BASE,
            _physics(emissions={"heat": "L11"}),
            False,
        ),
        _case("heat", "ah_slope_cooling", "emissions 2", BASE, None, False),
    ]
    # CO2 vehicle emission factor: CO2 methods >= 11.
    cases += [
        _case(
            "co2",
            "emission_factor_co2_vehicle",
            "emissions 12 (CO2)",
            BASE,
            _chain(_point_source, _physics(emissions={"heat": "J11", "co2": {"anthropogenic": "qf_linked", "biogenic": "rectangular"}})),
            True,
        ),
        _case("co2", "emission_factor_co2_vehicle", "emissions 2", BASE, None, False),
    ]
    # Detailed traffic rate: units digit 4, 5 or 6.
    cases += [
        _case(
            "co2",
            "traffic_rate",
            "emissions 4 (detailed)",
            BASE,
            _physics(emissions={"heat": "L11", "co2": {"anthropogenic": "detailed"}}),
            True,
        ),
        _case(
            "co2",
            "traffic_rate",
            "emissions 15 (CO2 detailed)",
            BASE,
            _chain(_point_source, _physics(emissions={"heat": "J11", "co2": {"anthropogenic": "detailed", "biogenic": "rectangular"}})),
            True,
        ),
        _case("co2", "traffic_rate", "emissions 2", BASE, None, False),
        _case(
            "co2",
            "traffic_rate",
            "emissions 12 (CO2 non-detailed)",
            BASE,
            _chain(_point_source, _physics(emissions={"heat": "J11", "co2": {"anthropogenic": "qf_linked", "biogenic": "rectangular"}})),
            False,
        ),
    ]
    return cases


def _weekly_profile(key: str) -> list[Case]:
    """Witness every WeeklyProfile day against apply_irrigation_overrides gates."""
    _, day = key.split(".")
    daywat_path = ("sites", 0, "properties", "irrigation", "daywat", day)
    daywatper_path = ("sites", 0, "properties", "irrigation", "daywatper", day)
    return [
        Case(
            key,
            "daywat, modelled water use",
            BASE,
            None,
            daywat_path,
            True,
            bare_null=True,
        ),
        Case(
            key,
            "daywat, observed water use",
            BASE,
            _physics(water_use="observed"),
            daywat_path,
            False,
            bare_null=True,
        ),
        Case(
            key,
            "daywatper, active watering day",
            IRRIGATION,
            None,
            daywatper_path,
            True,
            bare_null=True,
        ),
        Case(
            key,
            "daywatper, non-watering day",
            BASE,
            None,
            daywatper_path,
            False,
            bare_null=True,
        ),
        Case(
            key,
            "daywatper, observed water use",
            BASE,
            _physics(water_use="observed"),
            daywatper_path,
            False,
            bare_null=True,
        ),
    ]


def _stebbs_archetype_name(key: str) -> list[Case]:
    """Witness bare null on ArchetypeProperties.archetype_name under STEBBS on/off."""
    path = ("sites", 0, "properties", "building_archetype", "archetype_name")
    return [
        Case(
            key,
            "STEBBS on",
            BASE,
            _stebbs(enabled=True),
            path,
            True,
            bare_null=True,
        ),
        Case(
            key,
            "STEBBS off",
            BASE,
            _stebbs(enabled=False),
            path,
            False,
            bare_null=True,
        ),
    ]


def _store_max_optional(key: str) -> list[Case]:
    """Witness wrapped and bare null on unread StorageDrainParams.store_max."""
    path = (
        "sites",
        0,
        "properties",
        "land_cover",
        "paved",
        "storage_drain_params",
        "store_max",
    )
    return [
        Case(key, "wrapped null", BASE, None, path, False, bare_null=False),
        Case(key, "bare null", BASE, None, path, False, bare_null=True),
    ]


def _deprecated_stebbs_same_switches(key: str) -> list[Case]:
    _, field = key.split(".")
    path = ("model", "physics", "stebbs", field)
    return [
        Case(
            key,
            "stebbs on, wrapped null",
            EHC_SPARTACUS,
            _stebbs(enabled=True),
            path,
            False,
        ),
        Case(
            key,
            "stebbs on, bare null",
            EHC_SPARTACUS,
            _stebbs(enabled=True),
            path,
            False,
            bare_null=True,
        ),
        Case(
            key,
            "stebbs off, wrapped null",
            BASE,
            _stebbs(enabled=False),
            path,
            False,
        ),
        Case(
            key,
            "stebbs off, bare null",
            BASE,
            _stebbs(enabled=False),
            path,
            False,
            bare_null=True,
        ),
    ]


# group -> (ledger section, case builder, whether some case must reject null)
WITNESS_GROUPS: dict[str, tuple[str, Callable[[str], list[Case]], bool]] = {
    "nullable_irrigation_fraction_gated": (
        "optional_ref_with_default",
        _irrigation_fraction,
        True,
    ),
    "nullable_snowpack_limit_gated": (
        "optional_ref_with_default",
        _snowpack_limit,
        True,
    ),
    "nullable_unread_at_position": (
        "optional_ref_with_default",
        _unread_at_position,
        False,
    ),
    "nullable_bioco2_enh_evergreen": (
        "optional_ref_with_default",
        _bioco2_enh_evergreen,
        True,
    ),
    "nullable_bioco2_enh_vegetated": (
        "optional_ref_with_default",
        _bioco2_enh_vegetated,
        True,
    ),
    "nullable_ohm_thresholds_gated": (
        "optional_ref_with_default",
        _ohm_thresholds_gated,
        True,
    ),
    "nullable_initial_temperature_gated": (
        "optional_ref_with_default",
        _initial_temperature,
        True,
    ),
    "nullable_stebbs_archetype_gated": (
        "optional_ref_with_default",
        lambda key: _stebbs_cases(key, "building_archetype"),
        True,
    ),
    "nullable_stebbs_props_gated": (
        "optional_ref_with_default",
        lambda key: _stebbs_cases(key, "stebbs"),
        True,
    ),
    "nullable_site_air_temperature_gated": (
        "optional_ref_with_default",
        _stebbs_cases,
        True,
    ),
    "nullable_weekly_profile_gated": (
        "optional_plain_with_default",
        _weekly_profile,
        True,
    ),
    "nullable_stebbs_archetype_name_gated": (
        "optional_plain_with_default",
        _stebbs_archetype_name,
        True,
    ),
    "nullable_deprecated_stebbs_same_switches": (
        "optional_ref_with_default",
        _deprecated_stebbs_same_switches,
        False,
    ),
}

# Fields documented as unused when omitted (gh#2076) left the
# ``status_no_default`` ledger section, so their null witnesses are sourced
# from that registry instead: model.field -> case builder.
UNUSED_WHEN_OMITTED_WITNESSES: dict[str, Callable[[str], list[Case]]] = {
    "StorageDrainParams.store_max": _store_max_optional,
}


#: The two values of a day profile have no default, so no ledger holds them.
DAY_VALUES = ("DayProfile.holiday", "DayProfile.working_day")


def _ledger_members() -> dict[str, list[str]]:
    """Return the ledger keys of each witnessed group."""
    baseline = json.loads(BASELINE_PATH.read_text(encoding="utf-8"))
    members: dict[str, list[str]] = {group: [] for group in WITNESS_GROUPS}
    for group, (section, _, _) in WITNESS_GROUPS.items():
        for key, tag in baseline[section][NULLABLE].items():
            if tag == group:
                members[group].append(key)
    return members


def _all_cases() -> list[Case]:
    cases: list[Case] = []
    for group, keys in _ledger_members().items():
        builder = WITNESS_GROUPS[group][1]
        for key in sorted(keys):
            cases.extend(builder(key))
    for key, builder in sorted(UNUSED_WHEN_OMITTED_WITNESSES.items()):
        cases.extend(builder(key))
    for key in DAY_VALUES:
        cases.extend(_day_profile(key))
    return cases


ALL_CASES = _all_cases()


@pytest.fixture(scope="module")
def anchors() -> dict[str, dict[str, Any]]:
    return {
        name: build_anchor_dict(name)
        for name in (BASE, SNOW, EHC_SPARTACUS, IRRIGATION)
    }


def test_every_witnessed_ledger_entry_has_cases() -> None:
    """Each witnessed group exists, is non-empty, and every member has cases."""
    # ARRANGE
    baseline = json.loads(BASELINE_PATH.read_text(encoding="utf-8"))
    members = _ledger_members()

    # ACT / ASSERT
    for group, (_, builder, must_reject) in WITNESS_GROUPS.items():
        assert group in baseline["groups"], f"{group} missing from ledger groups"
        assert members[group], f"{group} has no ledger members"
        for key in members[group]:
            cases = builder(key)
            assert cases, f"{key} ({group}) has no witness case"
            assert any(not case.rejected for case in cases), (
                f"{key} ({group}) has no case where null is accepted"
            )
            if must_reject:
                assert any(case.rejected for case in cases), (
                    f"{key} ({group}) has no case where null is rejected"
                )


def test_unused_when_omitted_witnesses_are_registered() -> None:
    """Each registry-sourced witness names a documented-unused field and has cases.

    These witnesses moved out of the ledger groups, so they keep the same
    coverage guard as ``test_every_witnessed_ledger_entry_has_cases``: at
    least one case, including one where null is accepted.
    """
    # ARRANGE / ACT
    unregistered = [
        key
        for key in UNUSED_WHEN_OMITTED_WITNESSES
        if not unused_when_omitted(*key.split("."))
    ]
    without_cases = []
    without_accepted_null = []
    for key, builder in UNUSED_WHEN_OMITTED_WITNESSES.items():
        cases = builder(key)
        if not cases:
            without_cases.append(key)
        elif all(case.rejected for case in cases):
            without_accepted_null.append(key)

    # ASSERT
    assert not unregistered
    assert not without_cases, f"no witness case: {without_cases}"
    assert not without_accepted_null, (
        f"no case where null is accepted: {without_accepted_null}"
    )


@pytest.mark.parametrize(
    "case",
    ALL_CASES,
    ids=[f"{case.key}-{case.label}" for case in ALL_CASES],
)
def test_explicit_null_outcome_matches_ledger_classification(
    anchors: dict[str, dict[str, Any]], case: Case
) -> None:
    """Null is rejected where the scheme reads the field and accepted elsewhere."""
    # ARRANGE
    data = copy.deepcopy(anchors[case.anchor])
    if case.mutate is not None:
        case.mutate(data)
    parent: Any = data
    for step in case.path[:-1]:
        parent = parent[step]
    parent[case.path[-1]] = None if case.bare_null else {"value": None}

    # ACT / ASSERT
    if case.rejected:
        with pytest.raises(
            (ValidationError, ValueError), match=re.escape(case.fragment)
        ):
            SUEWSConfig.from_dict(data)
    else:
        cfg = SUEWSConfig.from_dict(data)
        if case.key == "StorageDrainParams.store_max":
            cfg.validate_for_engine()
