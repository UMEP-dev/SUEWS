"""One ledger of YAML field names, keyed by the schema version lineage (#2690).

Every YAML field rename, public alias, flat-to-nested fold and retirement is
written here once, as a dated :class:`Event`. ``at`` is a key of
:data:`~supy.data_model.configuration.version.SCHEMA_VERSIONS`; the lineage
order of that mapping, then the position in :data:`EVENTS`, orders the events.
The ``2026.5.devN`` cycle was collapsed into ``2026.5`` at release, so every
event from that cycle carries ``at="2026.5"`` and keeps its relative order by
list position (the order the ``(2026.4 -> 2026.5)`` handler applies them in).
A release that collapses a later cycle must relabel these events too.

The rename tables that readers and writers use today
(``field_renames.py``, ``physics_families.py``, ``yaml_upgrade.py`` and the
Phase A validator) are meant to become views computed from these events
(#2690 PR 2). This module therefore imports nothing from them.

Event kinds
-----------
``add``
    The field first appears at ``at``, spelled ``new``; ``old`` is ``None``.
    Upgrading past ``at`` changes nothing in a document. Recorded only where
    it tells an addition from a rename (a reader accepts another spelling
    for the new field); other additions are not listed.
``rename``
    The field's name changes at ``at``; upgrading a document past ``at``
    applies it.
``alias``
    A public spelling for an attribute that keeps its internal name
    (``snow`` -> ``snow_use``); also accepted in current-version documents.
``fold``
    A flat key moves under a nested block; ``new`` is the dotted path inside
    the owner (``capacitance`` -> ``stebbs.capacitance``).
``retire``
    The field is dropped; ``reason`` says why and ``new`` is ``None``.

The kind and the version decide who acts on an event; no event carries a
per-reader switch. Today's readers do not all follow that rule (the loader
takes some old spellings and not others, the converter skips the collapsed
``daylight_control`` hop, ``BuildingLayer`` reuses the surface table); this
module makes no claim that its views equal them. #2690 PR 2 settles each
difference when the readers switch to the views.

``owner`` is the Pydantic model class the name lives in. ``guard`` names a
value-dependent migration check that stays as handler code in
``util/converter/yaml_upgrade.py``; the key mapping itself is recorded here.

``owner`` also covers the model classes that inherit from it: the views of
``GrassProperties`` include the ``SurfaceProperties`` events. A class that
reuses another's names without inheriting them gets events of its own
(``BuildingLayer``).

Scope
-----
Recorded: renames, public aliases, folds and retirements of YAML field names
from the lineage root to the current schema, each with the schema version
whose handler or release introduced it. Not recorded:

- Fortran-internal TYPE member renames (``FORTRAN_INTERNAL_RENAMES``); they
  never reach the YAML surface.
- The spellings the Fortran/Rust bridge keys state on (legacy column names
  such as ``cpanohm``); they belong with the bridge consumer, not here.
- Changes to accepted *values* (selector strings such as the retired
  ``frontal_area_index`` synonyms at ``2026.6.dev14``, profile key forms);
  those stay in the handlers.
- Nested physics-family input forms (``storage_heat.ohm.include_qf``); they
  are value forms read by ``physics_families``.
- Fields still accepted but ignored ahead of removal (``gdd_full``,
  ``sdd_full``, ``lai_type`` at ``2026.6.dev23``); they get a ``retire`` when
  a schema drops them.
"""

from dataclasses import dataclass
from functools import cache, lru_cache
from importlib import import_module

from pydantic import BaseModel

from ..configuration.version import CURRENT_SCHEMA_VERSION, SCHEMA_VERSIONS

KINDS: tuple[str, ...] = ("add", "rename", "alias", "fold", "retire")

# ``rank`` components. A nested spelling outranks a flat one; within a shape a
# public alias outranks the current name, which outranks a legacy spelling.
# ``10 * shape + role`` reproduces the hand scores nested +10, public 3,
# current 2, legacy 1.
SHAPE_FLAT = 0
SHAPE_NESTED = 1
ROLE_UNKNOWN = 0
ROLE_LEGACY = 1
ROLE_CURRENT = 2
ROLE_PUBLIC = 3


class LedgerError(ValueError):
    """Raised when the events contradict each other."""


@dataclass(frozen=True)
class Event:
    """One dated change to a YAML field name.

    Parameters
    ----------
    owner : str
        Pydantic model class the name lives in, e.g. ``"ModelPhysics"``.
    at : str
        Key of ``SCHEMA_VERSIONS`` at which the change takes effect.
    kind : str
        One of ``add``, ``rename``, ``alias``, ``fold``, ``retire``.
    old : str or None
        Spelling before the change (the public spelling for ``alias``);
        ``None`` for ``add``.
    new : str or None
        Spelling after the change (the internal name for ``alias``, a dotted
        path for ``fold``); ``None`` for ``retire``.
    guard : str or None
        Name of a value-dependent migration check kept as handler code.
    reason : str or None
        Why the field was dropped; required for ``retire``.
    ref : str or None
        Issue or pull request, when the repository records one.
    """

    owner: str
    at: str
    kind: str
    old: str | None
    new: str | None
    guard: str | None = None
    reason: str | None = None
    ref: str | None = None

    def __post_init__(self) -> None:
        """Reject an event whose fields do not fit its kind."""
        if self.kind not in KINDS:
            raise LedgerError(f"{self}: kind must be one of {KINDS}")
        if self.kind == "add":
            if self.old is not None or not self.new or "." in self.new:
                raise LedgerError(f"{self}: an add has no old name and a flat new one")
            return
        if not self.old:
            raise LedgerError(f"{self}: needs an old name")
        if self.kind == "retire":
            if self.new is not None or not self.reason:
                raise LedgerError(
                    f"{self}: a retire has no new name and needs a reason"
                )
            return
        if not self.new or self.new == self.old:
            raise LedgerError(f"{self}: needs a new name that differs from old")
        if (self.kind == "fold") != ("." in self.new):
            raise LedgerError(f"{self}: only a fold targets a dotted nested path")


def _adds(owner, at, ref, names):
    return tuple(Event(owner, at, "add", None, new, ref=ref) for new in names)


def _renames(owner, at, ref, pairs, *, guard=None):
    return tuple(
        Event(owner, at, "rename", old, new, guard=guard, ref=ref) for old, new in pairs
    )


def _aliases(owner, at, ref, pairs):
    return tuple(Event(owner, at, "alias", old, new, ref=ref) for old, new in pairs)


def _folds(owner, at, ref, pairs, *, guard=None):
    return tuple(
        Event(owner, at, "fold", old, new, guard=guard, ref=ref) for old, new in pairs
    )


def _retires(owner, at, ref, pairs, *, guard=None):
    return tuple(
        Event(owner, at, "retire", old, None, guard=guard, reason=reason, ref=ref)
        for old, reason in pairs
    )


_CONTINUATION = (
    "continuation state: formed internally on a cold start and restored only "
    "from a complete checkpoint"
)

EVENTS: tuple[Event, ...] = (
    # -- 2025.12 (lineage root) ---------------------------------------------------
    # AnOHM spellings (gh#1723 added the loader shim). DATE NOT SETTLED: the rename
    # predates the first formal schema -- the 2025.10.15 release fixture already
    # spells ch_anohm / rho_cp_anohm / k_anohm, and the fused forms come from the
    # pre-YAML table era -- so it is recorded at the lineage root.
    *_renames(
        "SurfaceProperties",
        "2025.12",
        "#1723",
        (
            ("chanohm", "ch_anohm"),
            ("cpanohm", "rho_cp_anohm"),
            ("kkanohm", "k_anohm"),
        ),
    ),
    # Thermal-layer heat capacity. DATE NOT SETTLED: every release fixture from
    # 2025.10.15 on already spells rho_cp, so the rename predates the first
    # formal schema. Only the Phase A validator accepts cp today, and it does so
    # at any depth; scoping it to thermal layers is settled in #2690 PR 2
    # (Ting Sun, 6 Dec 2026).
    *_renames("ThermalLayers", "2025.12", None, (("cp", "rho_cp"),)),
    # -- 2026.1 (2026.1.28 release; #879 STEBBS clean-up) -------------------------
    # Source: yaml_upgrade._migrate_2025_12_to_2026_1 and SCHEMA_VERSIONS["2026.1"];
    # release fixtures 2025.11.20 (Wallx1) and 2026.1.28 (WallOuterCapFrac).
    *_renames(
        "ArchetypeProperties",
        "2026.1",
        "#879",
        (
            ("Wallx1", "WallOuterCapFrac"),
            ("Roofx1", "RoofOuterCapFrac"),
        ),
    ),
    *_renames(
        "StebbsProperties",
        "2026.1",
        "#879",
        (
            ("IndoorAirStartTemperature", "InitialIndoorTemperature"),
            ("OutdoorAirStartTemperature", "InitialOutdoorTemperature"),
        ),
    ),
    # Drops in the same handler; each reason names its source. The first was a
    # commit with no issue or pull request.
    *_retires(
        "StebbsProperties",
        "2026.1",
        None,
        (
            (
                "DHWVesselEmissivity",
                "removed during STEBBS clean-up Nov 2025 (commit ae53cd31d)",
            ),
        ),
    ),
    *_retires(
        "StebbsProperties",
        "2026.1",
        "#879",
        (
            ("IndoorAirDensity", "moved to internal constant (#879)"),
            ("IndoorAirCp", "moved to internal constant (#879)"),
            ("WallBuildingViewFactor", "moved to runtime solver state (#879)"),
            ("WallGroundViewFactor", "moved to runtime solver state (#879)"),
            ("WallSkyViewFactor", "moved to runtime solver state (#879)"),
            (
                "IndoorMassStartTemperature",
                "merged into InitialIndoorTemperature (#879)",
            ),
            ("WallIndoorSurfaceTemperature", "moved to runtime solver state (#879)"),
            ("WallOutdoorSurfaceTemperature", "moved to runtime solver state (#879)"),
            ("RoofIndoorSurfaceTemperature", "moved to runtime solver state (#879)"),
            ("RoofOutdoorSurfaceTemperature", "moved to runtime solver state (#879)"),
            (
                "GroundFloorIndoorSurfaceTemperature",
                "moved to runtime solver state (#879)",
            ),
            (
                "GroundFloorOutdoorSurfaceTemperature",
                "moved to runtime solver state (#879)",
            ),
            ("WindowIndoorSurfaceTemperature", "moved to runtime solver state (#879)"),
            ("WindowOutdoorSurfaceTemperature", "moved to runtime solver state (#879)"),
            (
                "InternalWallDHWVesselTemperature",
                "moved to runtime solver state (#879)",
            ),
            (
                "ExternalWallDHWVesselTemperature",
                "moved to runtime solver state (#879)",
            ),
            (
                "InternalWallWaterTankTemperature",
                "moved to runtime solver state (#879)",
            ),
            (
                "ExternalWallWaterTankTemperature",
                "moved to runtime solver state (#879)",
            ),
            ("WaterTankTemperature", "moved to runtime solver state (#879)"),
            (
                "DomesticHotWaterTemperatureInUseInBuilding",
                "removed during STEBBS clean-up (#879)",
            ),
            ("OutdoorAirAnnualTemperature", "no longer a user input (#879)"),
        ),
    ),
    *_retires(
        "StebbsProperties",
        "2026.1",
        "#1038",
        (
            ("ApplianceUsageFactor", "replaced by ApplianceProfile (#1038)"),
            ("TotalNumberofAppliances", "replaced by ApplianceProfile (#1038)"),
            ("DHWDrainFlowRate", "replaced by HotWaterFlowProfile (#1038)"),
        ),
    ),
    # Vegetated surfaces (evetr, dectr, grass) lost `alb` in the same handler.
    # No issue or pull request is recorded for it.
    *_retires(
        "VegetatedSurfaceProperties",
        "2026.1",
        None,
        (("alb", "replaced by alb_min/alb_max and initial-state alb_id"),),
    ),
    # -- 2026.4 (2026.4.3 release) -----------------------------------------------
    # Source: yaml_upgrade._migrate_2026_1_to_current and SCHEMA_VERSIONS["2026.4"];
    # release fixtures 2026.1.28 (DeepSoilTemperature) and 2026.4.3.
    *_renames(
        "StebbsProperties",
        "2026.4",
        "#1240",
        (("DeepSoilTemperature", "AnnualMeanAirTemperature"),),
    ),
    *_retires(
        "StebbsProperties",
        "2026.4",
        "#1242",
        (
            ("MinimumVolumeOfDHWinUse", "removed in #1242"),
            ("MaximumVolumeOfDHWinUse", "removed in #1242"),
        ),
    ),
    # The yaml_upgrade table comment mentions #1245 for the next three drops but
    # does not tie it to them, so no ref is recorded.
    *_retires(
        "StebbsProperties",
        "2026.4",
        None,
        (
            ("ApplianceRating", "replaced by lighting/metabolism profiles"),
            ("MetabolicRate", "replaced by MetabolismProfile"),
        ),
    ),
    *_retires(
        "ArchetypeProperties",
        "2026.4",
        None,
        (("OccupantsProfile", "replaced by MetabolismProfile"),),
    ),
    # -- 2026.5 (collapsed 2026.5.dev1..dev14 cycle; 2026.6.5 release) -----------
    # List position reproduces the order the (2026.4 -> 2026.5) handler applies
    # the deltas in (yaml_upgrade._migrate_2026_4_to_2026_5, then
    # _migrate_2026_5_to_current); SCHEMA_VERSIONS["2026.5"] lists the deltas.
    #
    # #1256 Category 1: fused -> snake_case (59 names). ModelPhysics and SnowParams
    # stop at the Category 1 spelling (yaml_upgrade._MODELPHYSICS_CAT1_RENAMES,
    # _SNOWPARAMS_CAT1_RENAMES); `setpointmethod` was missed and renamed in #1321.
    *_renames(
        "ModelPhysics",
        "2026.5",
        "#1256",
        (
            ("netradiationmethod", "net_radiation_method"),
            ("emissionsmethod", "emissions_method"),
            ("storageheatmethod", "storage_heat_method"),
            ("ohmincqf", "ohm_inc_qf"),
            ("roughlenmommethod", "roughness_length_momentum_method"),
            ("roughlenheatmethod", "roughness_length_heat_method"),
            ("stabilitymethod", "stability_method"),
            ("smdmethod", "smd_method"),
            ("waterusemethod", "water_use_method"),
            ("rslmethod", "rsl_method"),
            ("faimethod", "fai_method"),
            ("rsllevel", "rsl_level"),
            ("gsmodel", "gs_model"),
            ("snowuse", "snow_use"),
            ("stebbsmethod", "stebbs_method"),
            ("rcmethod", "rc_method"),
        ),
    ),
    *_renames(
        "SurfaceProperties",
        "2026.5",
        "#1256",
        (
            ("soildepth", "soil_depth"),
            ("soilstorecap", "soil_store_capacity"),
            ("statelimit", "state_limit"),
            ("wetthresh", "wet_threshold"),
            ("sathydraulicconduct", "saturated_hydraulic_conductivity"),
            ("soildensity", "soil_density"),
            ("storedrainprm", "storage_drain_params"),
            ("snowpacklimit", "snowpack_limit"),
            ("irrfrac", "irrigation_fraction"),
            ("ohm_threshsw", "ohm_threshold_summer_winter"),
            ("ohm_threshwd", "ohm_threshold_wet_dry"),
        ),
    ),
    *_renames(
        "LAIParams",
        "2026.5",
        "#1256",
        (
            ("baset", "base_temperature"),
            ("gddfull", "gdd_full"),
            ("basete", "base_temperature_senescence"),
            ("sddfull", "sdd_full"),
            ("laimin", "lai_min"),
            ("laimax", "lai_max"),
            ("laipower", "lai_power"),
            ("laitype", "lai_type"),
        ),
    ),
    *_renames(
        "VegetatedSurfaceProperties",
        "2026.5",
        "#1256",
        (
            ("maxconductance", "max_conductance"),
            ("beta_bioco2", "beta_bio_co2"),
            ("alpha_bioco2", "alpha_bio_co2"),
            ("theta_bioco2", "theta_bio_co2"),
        ),
    ),
    *_renames(
        "EvetrProperties",
        "2026.5",
        "#1256",
        (
            ("faievetree", "fai_evergreen_tree"),
            ("evetreeh", "height_evergreen_tree"),
        ),
    ),
    *_renames(
        "DectrProperties",
        "2026.5",
        "#1256",
        (
            ("faidectree", "fai_deciduous_tree"),
            ("dectreeh", "height_deciduous_tree"),
            ("pormin_dec", "porosity_min_deciduous"),
            ("pormax_dec", "porosity_max_deciduous"),
            ("capmax_dec", "capacity_max_deciduous"),
            ("capmin_dec", "capacity_min_deciduous"),
        ),
    ),
    *_renames(
        "SnowParams",
        "2026.5",
        "#1256",
        (
            ("crwmax", "water_holding_capacity_max"),
            ("crwmin", "water_holding_capacity_min"),
            ("preciplimit", "precip_limit"),
            ("preciplimitalb", "precip_limit_albedo"),
            ("snowalbmax", "snow_albedo_max"),
            ("snowalbmin", "snow_albedo_min"),
            ("snowdensmin", "snow_density_min"),
            ("snowdensmax", "snow_density_max"),
            ("snowlimbldg", "snow_limit_building"),
            ("snowlimpaved", "snow_limit_paved"),
            ("tempmeltfact", "temp_melt_factor"),
            ("radmeltfact", "rad_melt_factor"),
        ),
    ),
    # #1327 Category 5: archetype `ext` spelt out (yaml_upgrade
    # _ARCH_EXT_RENAMES_2026_5_TO_DEV1).
    *_renames(
        "ArchetypeProperties",
        "2026.5",
        "#1327",
        (
            ("WallextThickness", "WallExternalThickness"),
            ("WallextEffectiveConductivity", "WallExternalEffectiveConductivity"),
            ("WallextDensity", "WallExternalDensity"),
            ("WallextCp", "WallExternalCp"),
            ("RoofextThickness", "RoofExternalThickness"),
            ("RoofextEffectiveConductivity", "RoofExternalEffectiveConductivity"),
            ("RoofextDensity", "RoofExternalDensity"),
            ("RoofextCp", "RoofExternalCp"),
        ),
    ),
    # #1321 Categories 2+3: suffix dropped and abbreviations expanded. The soil
    # selector became `soil_moisture_deficit` here (renamed again at 2026.6.dev9)
    # and `rc_method` became `outer_cap_fraction` (renamed again by #1452).
    *_renames(
        "ModelPhysics",
        "2026.5",
        "#1321",
        (
            ("net_radiation_method", "net_radiation"),
            ("emissions_method", "emissions"),
            ("storage_heat_method", "storage_heat"),
            ("roughness_length_momentum_method", "roughness_length_momentum"),
            ("roughness_length_heat_method", "roughness_length_heat"),
            ("stability_method", "stability"),
            ("water_use_method", "water_use"),
            ("stebbs_method", "stebbs"),
            ("smd_method", "soil_moisture_deficit"),
            ("rsl_method", "roughness_sublayer"),
            ("rsl_level", "roughness_sublayer_level"),
            ("fai_method", "frontal_area_index"),
            ("rc_method", "outer_cap_fraction"),
            ("gs_model", "surface_conductance"),
            ("setpointmethod", "setpoint"),
        ),
    ),
    # #1334: STEBBS, archetype and snow PascalCase -> snake_case. The snake
    # spellings are the keys of the later step tables in field_renames.py
    # (ARCHETYPEPROPERTIES_DEV6/DEV7/DEV3_RENAMES, STEBBSPROPERTIES_DEV3_RENAMES,
    # SNOWPARAMS_INTERMEDIATE_RENAMES); BuildingType and the two tank view factors
    # come from the yaml_upgrade drop tables, which list both spellings.
    *_renames(
        "ArchetypeProperties",
        "2026.5",
        "#1334",
        (
            ("BuildingName", "building_name"),
            ("BuildingCount", "building_count"),
            ("Occupants", "occupants"),
            ("stebbs_Height", "building_height"),
            ("FootprintArea", "footprint_area"),
            ("WallExternalArea", "wall_external_area"),
            ("RatioInternalVolume", "internal_volume_ratio"),
            ("InternalMassArea", "internal_mass_area"),
            ("WWR", "window_to_wall_ratio"),
            ("WallThickness", "wall_thickness"),
            ("WallEffectiveConductivity", "wall_effective_conductivity"),
            ("WallDensity", "wall_density"),
            ("WallCp", "wall_specific_heat_capacity"),
            ("WallOuterCapFrac", "wall_outer_heat_capacity_fraction"),
            ("WallExternalEmissivity", "wall_external_emissivity"),
            ("WallInternalEmissivity", "wall_internal_emissivity"),
            ("WallTransmissivity", "wall_transmissivity"),
            ("WallAbsorbtivity", "wall_absorptivity"),
            ("WallReflectivity", "wall_reflectivity"),
            ("RoofThickness", "roof_thickness"),
            ("RoofEffectiveConductivity", "roof_effective_conductivity"),
            ("RoofDensity", "roof_density"),
            ("RoofCp", "roof_specific_heat_capacity"),
            ("RoofOuterCapFrac", "roof_outer_heat_capacity_fraction"),
            ("RoofExternalEmissivity", "roof_external_emissivity"),
            ("RoofInternalEmissivity", "roof_internal_emissivity"),
            ("RoofTransmissivity", "roof_transmissivity"),
            ("RoofAbsorbtivity", "roof_absorptivity"),
            ("RoofReflectivity", "roof_reflectivity"),
            ("FloorThickness", "ground_floor_thickness"),
            ("GroundFloorEffectiveConductivity", "ground_floor_effective_conductivity"),
            ("GroundFloorDensity", "ground_floor_density"),
            ("GroundFloorCp", "ground_floor_specific_heat_capacity"),
            ("WindowThickness", "window_thickness"),
            ("WindowEffectiveConductivity", "window_effective_conductivity"),
            ("WindowDensity", "window_density"),
            ("WindowCp", "window_specific_heat_capacity"),
            ("WindowExternalEmissivity", "window_external_emissivity"),
            ("WindowInternalEmissivity", "window_internal_emissivity"),
            ("WindowTransmissivity", "window_transmissivity"),
            ("WindowAbsorbtivity", "window_absorptivity"),
            ("WindowReflectivity", "window_reflectivity"),
            ("InternalMassDensity", "internal_mass_density"),
            ("InternalMassCp", "internal_mass_specific_heat_capacity"),
            ("InternalMassEmissivity", "internal_mass_emissivity"),
            ("MaxHeatingPower", "max_heating_power"),
            ("WaterTankWaterVolume", "water_tank_water_volume"),
            ("MaximumHotWaterHeatingPower", "maximum_hot_water_heating_power"),
            ("HeatingSetpointTemperature", "heating_setpoint_temperature"),
            ("CoolingSetpointTemperature", "cooling_setpoint_temperature"),
            (
                "HeatingSetpointTemperatureProfile",
                "heating_setpoint_temperature_profile",
            ),
            (
                "CoolingSetpointTemperatureProfile",
                "cooling_setpoint_temperature_profile",
            ),
            ("MetabolismProfile", "metabolism_profile"),
            ("WallExternalThickness", "wall_external_thickness"),
            (
                "WallExternalEffectiveConductivity",
                "wall_external_effective_conductivity",
            ),
            ("WallExternalDensity", "wall_external_density"),
            ("WallExternalCp", "wall_external_specific_heat_capacity"),
            ("RoofExternalThickness", "roof_external_thickness"),
            (
                "RoofExternalEffectiveConductivity",
                "roof_external_effective_conductivity",
            ),
            ("RoofExternalDensity", "roof_external_density"),
            ("RoofExternalCp", "roof_external_specific_heat_capacity"),
            ("BuildingType", "building_type"),
        ),
    ),
    *_renames(
        "StebbsProperties",
        "2026.5",
        "#1334",
        (
            (
                "WallInternalConvectionCoefficient",
                "wall_internal_convection_coefficient",
            ),
            (
                "RoofInternalConvectionCoefficient",
                "roof_internal_convection_coefficient",
            ),
            (
                "InternalMassConvectionCoefficient",
                "internal_mass_convection_coefficient",
            ),
            (
                "FloorInternalConvectionCoefficient",
                "floor_internal_convection_coefficient",
            ),
            (
                "WindowInternalConvectionCoefficient",
                "window_internal_convection_coefficient",
            ),
            (
                "WallExternalConvectionCoefficient",
                "wall_external_convection_coefficient",
            ),
            (
                "RoofExternalConvectionCoefficient",
                "roof_external_convection_coefficient",
            ),
            (
                "WindowExternalConvectionCoefficient",
                "window_external_convection_coefficient",
            ),
            ("GroundDepth", "ground_depth"),
            ("ExternalGroundConductivity", "external_ground_conductivity"),
            ("MonthMeanAirTemperature_diffmax", "month_mean_air_temperature_diffmax"),
            ("AnnualMeanAirTemperature", "annual_mean_air_temperature"),
            ("MetabolismThreshold", "metabolism_threshold"),
            ("LatentSensibleRatio", "latent_sensible_ratio"),
            ("DaylightControl", "daylight_control"),
            ("LightingIlluminanceThreshold", "lighting_illuminance_threshold"),
            ("HeatingSystemEfficiency", "heating_system_efficiency"),
            ("MaxCoolingPower", "max_cooling_power"),
            ("CoolingSystemCOP", "cooling_system_cop"),
            ("VentilationRate", "ventilation_rate"),
            ("InitialOutdoorTemperature", "initial_outdoor_temperature"),
            ("InitialIndoorTemperature", "initial_indoor_temperature"),
            ("WaterTankWallThickness", "water_tank_wall_thickness"),
            ("MainsWaterTemperature", "mains_water_temperature"),
            ("WaterTankSurfaceArea", "water_tank_surface_area"),
            (
                "HotWaterHeatingSetpointTemperature",
                "hot_water_heating_setpoint_temperature",
            ),
            ("HotWaterTankWallEmissivity", "hot_water_tank_wall_emissivity"),
            ("DHWVesselWallThickness", "dhw_vessel_wall_thickness"),
            ("DHWWaterVolume", "dhw_water_volume"),
            ("DHWSurfaceArea", "dhw_surface_area"),
            ("HotWaterFlowRate", "hot_water_flow_rate"),
            ("HotWaterFlowProfile", "hot_water_flow_profile"),
            ("DHWSpecificHeatCapacity", "dhw_specific_heat_capacity"),
            (
                "HotWaterTankSpecificHeatCapacity",
                "hot_water_tank_specific_heat_capacity",
            ),
            ("DHWVesselSpecificHeatCapacity", "dhw_vessel_specific_heat_capacity"),
            ("DHWDensity", "dhw_density"),
            ("HotWaterTankWallDensity", "hot_water_tank_wall_density"),
            ("DHWVesselDensity", "dhw_vessel_density"),
            ("HotWaterTankWallConductivity", "hot_water_tank_wall_conductivity"),
            (
                "HotWaterTankInternalWallConvectionCoefficient",
                "hot_water_tank_internal_wall_convection_coefficient",
            ),
            (
                "HotWaterTankExternalWallConvectionCoefficient",
                "hot_water_tank_external_wall_convection_coefficient",
            ),
            ("DHWVesselWallConductivity", "dhw_vessel_wall_conductivity"),
            (
                "DHWVesselInternalWallConvectionCoefficient",
                "dhw_vessel_internal_wall_convection_coefficient",
            ),
            (
                "DHWVesselExternalWallConvectionCoefficient",
                "dhw_vessel_external_wall_convection_coefficient",
            ),
            ("DHWVesselWallEmissivity", "dhw_vessel_wall_emissivity"),
            ("HotWaterHeatingEfficiency", "hot_water_heating_efficiency"),
            ("ApplianceProfile", "appliance_profile"),
            ("LightingPowerDensity", "lighting_power_density"),
            (
                "HotWaterTankBuildingWallViewFactor",
                "hot_water_tank_building_wall_view_factor",
            ),
            (
                "HotWaterTankInternalMassViewFactor",
                "hot_water_tank_internal_mass_view_factor",
            ),
        ),
    ),
    *_renames(
        "SnowParams",
        "2026.5",
        "#1334",
        (
            ("precip_limit", "temperature_rain_snow_threshold"),
            ("precip_limit_albedo", "precipitation_threshold_albedo_reset"),
            ("snow_limit_building", "snow_depth_limit_building"),
            ("snow_limit_paved", "snow_depth_limit_paved"),
            ("temp_melt_factor", "temperature_melt_factor"),
            ("rad_melt_factor", "radiation_melt_factor"),
            ("tau_a", "tau_cold_snow"),
            ("tau_f", "tau_melting_snow"),
            ("tau_r", "tau_refreezing_snow"),
            ("snowprof_24hr", "snow_profile_24hr"),
            ("narp_emis_snow", "narp_emissivity_snow"),
        ),
    ),
    # #1337: hot-water prefix unification (dhw_* / water_tank_* -> hot_water_*).
    *_renames(
        "ArchetypeProperties",
        "2026.5",
        "#1337",
        (("water_tank_water_volume", "hot_water_tank_volume"),),
    ),
    *_renames(
        "StebbsProperties",
        "2026.5",
        "#1337",
        (
            ("water_tank_wall_thickness", "hot_water_tank_wall_thickness"),
            ("water_tank_surface_area", "hot_water_tank_surface_area"),
            ("dhw_vessel_wall_thickness", "hot_water_vessel_wall_thickness"),
            ("dhw_water_volume", "hot_water_volume"),
            ("dhw_surface_area", "hot_water_surface_area"),
            ("dhw_specific_heat_capacity", "hot_water_specific_heat_capacity"),
            (
                "dhw_vessel_specific_heat_capacity",
                "hot_water_vessel_specific_heat_capacity",
            ),
            ("dhw_density", "hot_water_density"),
            ("dhw_vessel_density", "hot_water_vessel_density"),
            ("dhw_vessel_wall_conductivity", "hot_water_vessel_wall_conductivity"),
            (
                "dhw_vessel_internal_wall_convection_coefficient",
                "hot_water_vessel_internal_wall_convection_coefficient",
            ),
            (
                "dhw_vessel_external_wall_convection_coefficient",
                "hot_water_vessel_external_wall_convection_coefficient",
            ),
            ("dhw_vessel_wall_emissivity", "hot_water_vessel_wall_emissivity"),
        ),
    ),
    # #1395 (issue gh#1390): naming-convention Rule 2 on archetype materials and
    # optics. The heat-capacity fractions first became fraction_*_heat_capacity_outer
    # (the "gh#1390 final spelling" in ARCHETYPEPROPERTIES_DEV7_RENAMES); #1392 moved
    # them on. field_renames.py dates this step dev6 -> dev7 and dev8 -> dev9 in
    # two comments; after the collapse only its position matters.
    *_renames(
        "ArchetypeProperties",
        "2026.5",
        "#1395",
        (
            ("wall_thickness", "thickness_wall"),
            ("wall_effective_conductivity", "conductivity_wall"),
            ("wall_density", "density_wall"),
            ("wall_specific_heat_capacity", "specific_heat_capacity_wall"),
            ("wall_external_thickness", "thickness_wall_outer"),
            ("wall_external_effective_conductivity", "conductivity_wall_outer"),
            ("wall_external_density", "density_wall_outer"),
            (
                "wall_external_specific_heat_capacity",
                "specific_heat_capacity_wall_outer",
            ),
            ("wall_outer_heat_capacity_fraction", "fraction_wall_heat_capacity_outer"),
            ("wall_external_emissivity", "emissivity_wall_external"),
            ("wall_internal_emissivity", "emissivity_wall_internal"),
            ("wall_transmissivity", "transmissivity_wall_external"),
            ("wall_absorptivity", "absorptivity_wall_external"),
            ("wall_reflectivity", "reflectivity_wall_external"),
            ("roof_thickness", "thickness_roof"),
            ("roof_effective_conductivity", "conductivity_roof"),
            ("roof_density", "density_roof"),
            ("roof_specific_heat_capacity", "specific_heat_capacity_roof"),
            ("roof_external_thickness", "thickness_roof_outer"),
            ("roof_external_effective_conductivity", "conductivity_roof_outer"),
            ("roof_external_density", "density_roof_outer"),
            (
                "roof_external_specific_heat_capacity",
                "specific_heat_capacity_roof_outer",
            ),
            ("roof_outer_heat_capacity_fraction", "fraction_roof_heat_capacity_outer"),
            ("roof_external_emissivity", "emissivity_roof_external"),
            ("roof_internal_emissivity", "emissivity_roof_internal"),
            ("roof_transmissivity", "transmissivity_roof_external"),
            ("roof_absorptivity", "absorptivity_roof_external"),
            ("roof_reflectivity", "reflectivity_roof_external"),
            ("window_thickness", "thickness_window"),
            ("window_effective_conductivity", "conductivity_window"),
            ("window_density", "density_window"),
            ("window_specific_heat_capacity", "specific_heat_capacity_window"),
            ("window_external_emissivity", "emissivity_window_external"),
            ("window_internal_emissivity", "emissivity_window_internal"),
            ("window_transmissivity", "transmissivity_window_external"),
            ("window_absorptivity", "absorptivity_window_external"),
            ("window_reflectivity", "reflectivity_window_external"),
            ("ground_floor_thickness", "thickness_ground_floor"),
            ("ground_floor_effective_conductivity", "conductivity_ground_floor"),
            ("ground_floor_density", "density_ground_floor"),
            (
                "ground_floor_specific_heat_capacity",
                "specific_heat_capacity_ground_floor",
            ),
            ("internal_mass_density", "density_internal_mass"),
            (
                "internal_mass_specific_heat_capacity",
                "specific_heat_capacity_internal_mass",
            ),
            ("internal_mass_emissivity", "emissivity_internal_mass"),
        ),
    ),
    # #1392 Tier 1 completion: archetype_* namespace, quantity-first geometry and
    # HVAC names; building_type dropped (yaml_upgrade._ARCH_DROPS_TO_DEV11).
    *_renames(
        "ArchetypeProperties",
        "2026.5",
        "#1392",
        (
            ("building_name", "archetype_name"),
            ("building_count", "archetype_building_count"),
            ("building_height", "archetype_height"),
            ("footprint_area", "area_footprint"),
            ("wall_external_area", "area_wall_external"),
            ("internal_mass_area", "area_internal_mass"),
            ("internal_volume_ratio", "ratio_internal_mass_volume"),
            ("window_to_wall_ratio", "ratio_window_to_wall"),
            ("max_heating_power", "power_air_heating_max"),
            ("maximum_hot_water_heating_power", "power_water_heating_max"),
            ("hot_water_tank_volume", "volume_hot_water_tank"),
            ("heating_setpoint_temperature", "temperature_air_heating_setpoint"),
            ("cooling_setpoint_temperature", "temperature_air_cooling_setpoint"),
            (
                "heating_setpoint_temperature_profile",
                "profile_temperature_air_heating_setpoint",
            ),
            (
                "cooling_setpoint_temperature_profile",
                "profile_temperature_air_cooling_setpoint",
            ),
            ("metabolism_profile", "profile_metabolism"),
            (
                "fraction_wall_heat_capacity_outer",
                "fraction_heat_capacity_wall_external",
            ),
            (
                "fraction_roof_heat_capacity_outer",
                "fraction_heat_capacity_roof_external",
            ),
        ),
    ),
    *_retires(
        "ArchetypeProperties",
        "2026.5",
        "#1392",
        (
            (
                "building_type",
                "unused by the STEBBS kernel (hardcoded to 'None'); removed per the Reading STEBBS team review (gh#1392)",
            ),
        ),
    ),
    # Rule 2 on StebbsProperties (yaml_upgrade._STEBBS_RENAMES_RULE2_TO_DEV11).
    # The ref is not settled: SCHEMA_VERSIONS cites "#1395 and gh#1392 / gh#1394"
    # for both classes and yaml_upgrade pairs Stebbs with gh#1394. It includes
    # daylight_control -> control_daylight, which #1452 reverses.
    *_renames(
        "StebbsProperties",
        "2026.5",
        "#1394",
        (
            (
                "wall_internal_convection_coefficient",
                "convection_coefficient_wall_internal",
            ),
            (
                "roof_internal_convection_coefficient",
                "convection_coefficient_roof_internal",
            ),
            (
                "internal_mass_convection_coefficient",
                "convection_coefficient_internal_mass",
            ),
            (
                "floor_internal_convection_coefficient",
                "convection_coefficient_ground_floor_internal",
            ),
            (
                "window_internal_convection_coefficient",
                "convection_coefficient_window_internal",
            ),
            (
                "wall_external_convection_coefficient",
                "convection_coefficient_wall_external",
            ),
            (
                "roof_external_convection_coefficient",
                "convection_coefficient_roof_external",
            ),
            (
                "window_external_convection_coefficient",
                "convection_coefficient_window_external",
            ),
            ("external_ground_conductivity", "thermal_conductivity_ground"),
            ("metabolism_threshold", "threshold_metabolism"),
            ("latent_sensible_ratio", "ratio_latent_sensible"),
            ("daylight_control", "control_daylight"),
            ("lighting_illuminance_threshold", "threshold_lighting_illuminance"),
            ("heating_system_efficiency", "efficiency_heating_system_air"),
            ("max_cooling_power", "power_air_cooling_max"),
            ("cooling_system_cop", "efficiency_cooling_system_air"),
            ("initial_outdoor_temperature", "temperature_air_outdoor_initial"),
            ("initial_indoor_temperature", "temperature_air_indoor_initial"),
            ("annual_mean_air_temperature", "temperature_air_annual_mean"),
            ("hot_water_tank_wall_thickness", "thickness_hot_water_tank_wall"),
            ("mains_water_temperature", "temperature_water_mains"),
            ("hot_water_tank_surface_area", "area_hot_water_tank_surface"),
            (
                "hot_water_heating_setpoint_temperature",
                "temperature_water_heating_setpoint",
            ),
            ("hot_water_tank_wall_emissivity", "emissivity_hot_water_tank_wall"),
            ("hot_water_tank_wall_conductivity", "conductivity_hot_water_tank_wall"),
            ("hot_water_tank_wall_density", "density_hot_water_tank_wall"),
            (
                "hot_water_tank_specific_heat_capacity",
                "specific_heat_capacity_hot_water_tank_wall",
            ),
            (
                "hot_water_tank_internal_wall_convection_coefficient",
                "convection_coefficient_hot_water_tank_wall_internal",
            ),
            (
                "hot_water_tank_external_wall_convection_coefficient",
                "convection_coefficient_hot_water_tank_wall_external",
            ),
            ("hot_water_vessel_wall_thickness", "thickness_hot_water_vessel_wall"),
            (
                "hot_water_vessel_wall_conductivity",
                "conductivity_hot_water_vessel_wall",
            ),
            ("hot_water_vessel_density", "density_hot_water_vessel_wall"),
            (
                "hot_water_vessel_specific_heat_capacity",
                "specific_heat_capacity_hot_water_vessel_wall",
            ),
            (
                "hot_water_vessel_internal_wall_convection_coefficient",
                "convection_coefficient_hot_water_vessel_wall_internal",
            ),
            (
                "hot_water_vessel_external_wall_convection_coefficient",
                "convection_coefficient_hot_water_vessel_wall_external",
            ),
            ("hot_water_vessel_wall_emissivity", "emissivity_hot_water_vessel_wall"),
            ("hot_water_volume", "volume_hot_water"),
            ("hot_water_surface_area", "area_hot_water_surface"),
            ("hot_water_flow_rate", "rate_hot_water_flow"),
            ("hot_water_density", "density_hot_water"),
            ("hot_water_specific_heat_capacity", "specific_heat_capacity_hot_water"),
            ("hot_water_heating_efficiency", "efficiency_heating_system_water"),
            ("hot_water_flow_profile", "profile_hot_water_flow"),
            ("appliance_profile", "profile_appliance"),
        ),
    ),
    # Tank view factors dropped in the same step (yaml_upgrade
    # _STEBBS_DROPS_TO_DEV11).
    *_retires(
        "StebbsProperties",
        "2026.5",
        "#1392",
        (
            (
                "hot_water_tank_building_wall_view_factor",
                "dead input - STEBBS radiative transfer hardcodes the tank-wall view factor (BVF_tank=0.0); never consumed (gh#1392)",
            ),
            (
                "hot_water_tank_internal_mass_view_factor",
                "dead input - STEBBS radiative transfer hardcodes the tank-internal-mass view factor (MVF_tank=1.0); never consumed (gh#1392)",
            ),
        ),
    ),
    # #1452 Reading STEBBS review "Column D" alignment.
    *_renames(
        "ArchetypeProperties",
        "2026.5",
        "#1452",
        (
            ("power_air_heating_max", "max_power_heating_system_air"),
            ("power_water_heating_max", "max_power_heating_system_water"),
            ("temperature_air_heating_setpoint", "setpoint_temperature_heating_air"),
            ("temperature_air_cooling_setpoint", "setpoint_temperature_cooling_air"),
            (
                "profile_temperature_air_heating_setpoint",
                "profile_setpoint_temperature_heating_air",
            ),
            (
                "profile_temperature_air_cooling_setpoint",
                "profile_setpoint_temperature_cooling_air",
            ),
        ),
    ),
    *_renames(
        "StebbsProperties",
        "2026.5",
        "#1452",
        (
            ("ground_depth", "depth_ground"),
            ("ventilation_rate", "rate_ventilation"),
            ("lighting_power_density", "power_density_lighting"),
            (
                "month_mean_air_temperature_diffmax",
                "temperature_air_month_mean_diffmax",
            ),
            ("power_air_cooling_max", "max_power_cooling_system_air"),
            (
                "temperature_water_heating_setpoint",
                "setpoint_temperature_heating_water",
            ),
            ("temperature_water_mains", "temperature_mains_water"),
            ("area_hot_water_tank_surface", "surface_area_hot_water_tank"),
            ("area_hot_water_surface", "surface_area_hot_water"),
            ("rate_hot_water_flow", "rate_flow_hot_water"),
            ("profile_hot_water_flow", "profile_flow_hot_water"),
            ("control_daylight", "daylight_control"),
            (
                "convection_coefficient_hot_water_vessel_wall_internal",
                "convection_coefficient_hot_water_tank_vessel_internal",
            ),
            (
                "convection_coefficient_hot_water_vessel_wall_external",
                "convection_coefficient_hot_water_tank_vessel_external",
            ),
        ),
    ),
    *_renames(
        "ModelPhysics",
        "2026.5",
        "#1452",
        (("outer_cap_fraction", "capacitance"),),
    ),
    # #1456: STEBBS switches folded under model.physics.stebbs. The tri-state
    # master toggle splits by value into stebbs.enabled + stebbs.parameters; that
    # split stays as code (field_renames.fold_stebbs_physics and
    # yaml_upgrade._apply_stebbs_physics_fold).
    *_folds(
        "ModelPhysics",
        "2026.5",
        "#1456",
        (("stebbs", "stebbs.enabled"),),
        guard="stebbs_master_toggle",
    ),
    *_folds(
        "ModelPhysics",
        "2026.5",
        "#1456",
        (
            ("capacitance", "stebbs.capacitance"),
            ("setpoint", "stebbs.setpoint"),
            ("same_albedo_wall", "stebbs.same_albedo_wall"),
            ("same_albedo_roof", "stebbs.same_albedo_roof"),
            ("same_emissivity_wall", "stebbs.same_emissivity_wall"),
            ("same_emissivity_roof", "stebbs.same_emissivity_roof"),
        ),
    ),
    # #1483 public spellings (CHANGELOG, 1 Jun 2026, before the 5 Jun 2026
    # collapse into 2026.5).
    *_aliases(
        "ModelPhysics",
        "2026.5",
        "#1483",
        (
            ("leaf_area_index", "laimethod"),
            ("snow", "snow_use"),
        ),
    ),
    *_aliases(
        "StebbsPhysics",
        "2026.5",
        "#1483",
        (("parameter_source", "parameters"),),
    ),
    # BuildingLayer reuses the SurfaceProperties renames for its own copies of
    # these three fields (surface.py, _rename_building_layer_fields); the
    # released fixtures show the roof and wall spellings moving at 2026.5.
    *_renames(
        "BuildingLayer",
        "2026.5",
        "#1256",
        (
            ("soilstorecap", "soil_store_capacity"),
            ("statelimit", "state_limit"),
            ("wetthresh", "wet_threshold"),
        ),
    ),
    # -- 2026.6.devN --------------------------------------------------------------
    # Source: SCHEMA_VERSIONS and the matching _HANDLERS steps.
    # #1688: CO2Params naming completion (2026.6.dev3).
    *_renames(
        "CO2Params",
        "2026.6.dev3",
        "#1688",
        (
            ("co2pointsource", "emission_co2_point_source"),
            ("ef_umolco2perj", "emission_factor_co2_fuel"),
            ("enef_v_jkm", "emission_factor_energy_vehicle"),
            ("fcef_v_kgkm", "emission_factor_co2_vehicle"),
            ("frfossilfuel_heat", "fraction_fossil_fuel_heating"),
            ("frfossilfuel_nonheat", "fraction_fossil_fuel_non_heating"),
            ("maxfcmetab", "emission_co2_metabolism_max"),
            ("maxqfmetab", "emission_heat_metabolism_max"),
            ("minfcmetab", "emission_co2_metabolism_min"),
            ("minqfmetab", "emission_heat_metabolism_min"),
            ("trafficrate", "traffic_rate"),
            ("trafficunits", "type_traffic_rate"),
            ("traffprof_24hr", "profile_traffic_24hr"),
            ("humactivity_24hr", "profile_human_activity_24hr"),
        ),
    ),
    # #1830: STEBBS shading and heating controls (2026.6.dev4), added in
    # snake_case; the (dev3 -> dev4) handler leaves documents unchanged. The
    # loader also accepts their PascalCase bridge column names, which no YAML
    # schema ever used; #2690 PR 2 settles that.
    *_adds(
        "StebbsProperties",
        "2026.6.dev4",
        "#1830",
        (
            "internal_shading",
            "reduction_factor_shading",
            "temperature_threshold_shading",
            "radiation_threshold_shading",
            "destination_waste_heat",
            "fraction_convective_heating",
        ),
    ),
    # #1422: observed soil-water contract (2026.6.dev9). Value 2 is retired and
    # the observation bounds are migrated by the guarded handler
    # (yaml_upgrade._migrate_2026_6_dev8_to_2026_6_dev9).
    *_renames(
        "ModelPhysics",
        "2026.6.dev9",
        "#1422",
        (("soil_moisture_deficit", "soil_moisture"),),
        guard="soil_observed_contract",
    ),
    # #2003: continuation-only initial states leave fresh-run YAML. Legacy
    # placeholder values are dropped and any other value is refused; that value
    # check stays in the handlers (yaml_upgrade._drop_legacy_radiation_memory_zeros
    # and the dev13 -> dev14 step).
    *_retires(
        "InitialStates",
        "2026.6.dev13",
        "#2003",
        tuple((name, _CONTINUATION) for name in ("qn_surfs", "dqndt_surf")),
        guard="radiation_memory_placeholder",
    ),
    *_retires(
        "InitialStates",
        "2026.6.dev14",
        "#2003",
        tuple(
            (name, _CONTINUATION)
            for name in (
                "dt_since_start",
                "tair_av",
                "tstep_prev",
                "l_mod",
                "ustar",
                "ra_h",
                "rb",
                "rs",
            )
        ),
        guard="continuation_placeholder",
    ),
    *_retires(
        "InitialStateVeg",
        "2026.6.dev14",
        "#2003",
        (("wu", _CONTINUATION),),
        guard="continuation_placeholder",
    ),
    # #2085: each SPARTACUS optical multiplier belongs to one facet; the
    # cross-facet copy is dropped (2026.6.dev22).
    *_retires(
        "RoofLayer",
        "2026.6.dev22",
        "#2085",
        (("wall_specular_frac", "belongs to walls only (#2085)"),),
    ),
    *_retires(
        "WallLayer",
        "2026.6.dev22",
        "#2085",
        (("roof_albedo_dir_mult_fact", "belongs to roofs only (#2085)"),),
    ),
)

_LINEAGE: tuple[str, ...] = tuple(SCHEMA_VERSIONS)


def _index(version: str) -> int:
    """Return the lineage position of *version*."""
    try:
        return _LINEAGE.index(version)
    except ValueError:
        raise LedgerError(f"unknown schema version {version!r}") from None


@lru_cache(maxsize=1)
def _ordered() -> tuple[Event, ...]:
    """Return the events in lineage order, keeping list order within a version."""
    return tuple(sorted(EVENTS, key=lambda event: _index(event.at)))


@cache
def _model_classes() -> dict[str, type]:
    """Map each data-model class name to its class, for inherited owners.

    Imported lazily: the data-model modules may come to read this ledger, so
    importing them at module level would make an import cycle.
    """
    import_module(".config", __package__)  # defines every model class
    found: dict[str, list[type]] = {}
    pending = [BaseModel]
    while pending:
        cls = pending.pop()
        for sub in cls.__subclasses__():
            pending.append(sub)
            if sub.__module__.startswith("supy.data_model."):
                found.setdefault(sub.__name__, []).append(sub)
    clashes = {
        name: classes for name, classes in found.items() if len(set(classes)) > 1
    }
    if clashes:
        raise LedgerError(f"model class names are not unique: {sorted(clashes)}")
    return {name: classes[0] for name, classes in found.items()}


@cache
def _scope(owner: str) -> frozenset[str]:
    """Return *owner* and every base class of it that owns events.

    A model class accepts the names its base classes accept (``GrassProperties``
    inherits the ``SurfaceProperties`` renames), so the views of an owner
    replay the events of its bases too. An owner that is not a data-model
    class (a test fixture) stands alone.
    """
    cls = _model_classes().get(owner)
    if cls is None:
        return frozenset({owner})
    recorded = {event.owner for event in EVENTS}
    return frozenset({owner} | {base.__name__ for base in cls.__mro__} & recorded)


@dataclass(frozen=True)
class _Replay:
    """The names in one owner after replaying its events up to a version."""

    names: dict[str, str | None]  # spelling -> name at version (None: retired)
    fields: dict[str, int]  # spelling -> field identity
    public: frozenset[str]  # live public alias spellings
    reasons: dict[str, str]  # retired spelling -> reason


def _live(names: dict[str, str | None], spelling: str) -> bool:
    return names.get(spelling, spelling) == spelling


def _replay_events(
    events: tuple[Event, ...], owner: str, version: str, *, folds: bool
) -> _Replay:
    """Replay *events* of *owner* up to *version*, checking they agree.

    Raises
    ------
    LedgerError
        If an event changes a spelling that no longer names a field, or gives
        a field a spelling that already names another field.
    """
    stop = _index(version)
    names: dict[str, str | None] = {}
    fields: dict[str, int] = {}
    public: set[str] = set()
    reasons: dict[str, str] = {}
    scope = _scope(owner)
    for event in events:
        if event.owner not in scope or _index(event.at) > stop:
            continue
        if event.kind == "fold" and not folds:
            continue
        if event.kind == "add":
            if event.new in names:
                raise LedgerError(f"{event}: {event.new!r} already names a field")
            names[event.new] = event.new
            fields[event.new] = len(fields)
            continue
        if event.kind == "alias":
            if not _live(names, event.new) or event.old in names:
                raise LedgerError(f"{event}: alias clashes with an existing spelling")
            names.setdefault(event.new, event.new)
            field = fields.setdefault(event.new, len(fields))
            names[event.old] = event.new
            fields[event.old] = field
            public.add(event.old)
            continue
        if not _live(names, event.old):
            raise LedgerError(f"{event}: {event.old!r} no longer names a field")
        field = fields.setdefault(event.old, len(fields))
        if event.kind == "retire":
            for spelling, name in names.items():
                if name == event.old:
                    names[spelling] = None
                    reasons[spelling] = event.reason
            names[event.old] = None
            reasons[event.old] = event.reason
            continue
        held = names.get(event.new, event.old)
        if held != event.old:
            raise LedgerError(f"{event}: {event.new!r} already names another field")
        for spelling, name in names.items():
            if name == event.old:
                names[spelling] = event.new
        names[event.old] = event.new
        names[event.new] = event.new
        fields[event.new] = field
        public.discard(event.new)
    return _Replay(names, fields, frozenset(public), reasons)


@cache
def _replay(owner: str, version: str, folds: bool) -> _Replay:
    return _replay_events(_ordered(), owner, version, folds=folds)


def owners() -> tuple[str, ...]:
    """Return every owner the ledger records, sorted."""
    return tuple(sorted({event.owner for event in EVENTS}))


def renames_for(
    owner: str | None = None, version: str = CURRENT_SCHEMA_VERSION
) -> dict[str, str]:
    """Map every older or public spelling to its name at *version*.

    Renames and public aliases are followed; folds are not (see
    :func:`folds_for`), so a folded key maps to its flat name. Retired
    spellings are left out. With ``owner=None`` the owners are merged.

    Raises
    ------
    LedgerError
        If, when merging owners, one spelling maps to two names.
    """
    if owner is None:
        merged: dict[str, str] = {}
        for name in owners():
            for spelling, target in renames_for(name, version).items():
                if merged.setdefault(spelling, target) != target:
                    raise LedgerError(
                        f"{spelling!r} maps to {merged[spelling]!r} and {target!r}"
                    )
        return merged
    names = _replay(owner, version, False).names
    return {
        spelling: name
        for spelling, name in names.items()
        if name is not None and spelling != name
    }


def folds_for(owner: str, version: str = CURRENT_SCHEMA_VERSION) -> dict[str, str]:
    """Map every spelling of a folded field to its nested path at *version*."""
    names = _replay(owner, version, True).names
    return {
        spelling: name
        for spelling, name in names.items()
        if name is not None and spelling != name and "." in name
    }


def retired(owner: str, version: str = CURRENT_SCHEMA_VERSION) -> dict[str, str]:
    """Map every spelling of a field retired by *version* to the reason."""
    return dict(_replay(owner, version, True).reasons)


def name_at(
    owner: str, spelling: str, version: str = CURRENT_SCHEMA_VERSION
) -> str | None:
    """Return the name *spelling* denotes at *version*, folds included.

    Returns ``None`` for a retired field. A spelling the ledger does not know
    is returned unchanged: the ledger records only names with a history.
    """
    return _replay(owner, version, True).names.get(spelling, spelling)


def step(v_from: str, v_to: str, owner: str | None = None) -> tuple[Event, ...]:
    """Return the events after *v_from* up to *v_to*, in the order they apply.

    The events are returned as recorded, not composed: replaying them one by
    one takes a *v_from* document to *v_to*. Composing a chain straight to its
    final spelling is not equivalent, because a field retired or folded later
    in the interval would become a rename without a valid target, and because
    when a document supplies two spellings of one field, which value survives
    depends on the order the steps run in. That choice belongs to the consumer
    applying the events. With *owner* the events of the owner and of the
    model classes it inherits from are returned.
    """
    start, stop = _index(v_from), _index(v_to)
    if start >= stop:
        raise LedgerError(f"{v_from!r} does not precede {v_to!r}")
    scope = None if owner is None else _scope(owner)
    return tuple(
        event
        for event in _ordered()
        if (scope is None or event.owner in scope) and start < _index(event.at) <= stop
    )


def _changed_later(owner: str, spelling: str, version: str) -> bool:
    """Whether a later event changes *spelling*, which no earlier event named.

    Such a spelling is the field's name at *version*: the ledger records a
    name only from its first change, so the root spelling of a field
    (``Wallx1`` before 2026.1) has no event of its own.
    """
    stop, scope = _index(version), _scope(owner)
    return any(
        event.owner in scope and event.old == spelling and _index(event.at) > stop
        for event in _ordered()
    )


def rank(
    owner: str, spelling: str, version: str = CURRENT_SCHEMA_VERSION
) -> tuple[int, int]:
    """Return ``(shape, role)`` for *spelling*; larger tuples are preferred.

    ``shape`` is :data:`SHAPE_NESTED` for a dotted path, else
    :data:`SHAPE_FLAT`. ``role`` is :data:`ROLE_PUBLIC` for a public alias,
    :data:`ROLE_CURRENT` for the name at *version*, :data:`ROLE_LEGACY` for an
    older accepted spelling and :data:`ROLE_UNKNOWN` for a retired spelling or
    one the ledger does not know.
    """
    replayed = _replay(owner, version, True)
    shape = SHAPE_NESTED if "." in spelling else SHAPE_FLAT
    name = replayed.names.get(spelling)
    if spelling not in replayed.names and _changed_later(owner, spelling, version):
        role = ROLE_CURRENT
    elif name is None:
        role = ROLE_UNKNOWN
    elif spelling in replayed.public:
        role = ROLE_PUBLIC
    elif name == spelling:
        role = ROLE_CURRENT
    else:
        role = ROLE_LEGACY
    return shape, role


def history(owner: str, spelling: str) -> tuple[Event, ...]:
    """Return, in lineage order, every event of the field *spelling* names."""
    fields = _replay(owner, _LINEAGE[-1], True).fields
    field = fields.get(spelling)
    if field is None:
        return ()
    return tuple(
        event
        for event in _ordered()
        if event.owner in _scope(owner)
        and fields.get(event.new if event.old is None else event.old) == field
    )
