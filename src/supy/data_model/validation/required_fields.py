"""Registry of conditionally required configuration fields.

A number of parameters are declared ``Optional[...] = None`` on their Pydantic
model so that a partial configuration still loads and the validation layer can
report what is missing. Whether such a parameter must actually be supplied
depends on the configuration: which surface types have a non-zero fraction, and
which physics options are selected.

That knowledge used to live only as local dictionary literals inside
``SUEWSConfig._iter_critical_null_site_param_issues``, where nothing but the
validator itself could reach it. It is hoisted here so the documentation
generator can describe the same conditions to readers instead of reporting that
these parameters have no default and leaving the reader to guess.

This module contains:

- The ``*_REQUIRED`` tables, which map a field name to the
  ``(message, fix)`` pair emitted in annotated-YAML feedback. These are
  consumed by ``SUEWSConfig._iter_critical_null_site_param_issues``.
- ``RSL_VARIABLE_BLDGS_REQUIRED`` and the ``DYOHM_BUILDING_*`` constants,
  which ``SUEWSConfig._validate_rsl`` and ``SUEWSConfig._validate_storage``
  consume for their physics-dependent checks.
- ``CO2_POINT_SOURCE_REQUIRED`` and the ``CO2_POINT_SOURCE_METHOD_*``
  constants, the CO2 point source demanded whenever the emissions method adds
  it to the CO2 flux, consumed by
  ``SUEWSConfig._iter_critical_null_site_param_issues``.
- ``CO2_*``, ``QF_STATISTICAL_HEAT_DIGITS``, ``HEAT_METABOLISM_SCALARS`` and
  ``OHM_COEF_*``, the anthropogenic CO2 scalars and land-cover OHM
  coefficients with the methods that read them, consumed by
  ``SUEWSConfig._iter_active_ohm_co2_scalar_issues`` (gh#2309) and described
  in ``DOC_REQUIRED_WHEN``.
- The scheme-gated tables for the biogenic CO2 parameters
  (``BIOGENIC_CO2_*``), the modelled-LAI power coefficients
  (``LAI_POWER_REQUIRED``) and the land-cover OHM thresholds and AnOHM
  parameters (``OHM_*``, ``ANOHM_*``), each recording which method codes read
  the field in the kernel (gh#2309). The no-default biogenic CO2 and LAI-power
  parameters are described in ``DOC_REQUIRED_WHEN``; defaulted OHM thresholds
  and AnOHM parameters carry defaults and are not listed there.
- The snow and modelled-irrigation tables (``SNOW_*``, ``IRRIGATION_*``),
  mirroring the engine bridge's own requirements (gh#2309), consumed by
  ``SUEWSConfig.validate_snow_parameters`` and
  ``SUEWSConfig.validate_scheme_gated_parameters``.
- The thermal-layer and initial-temperature constants (``THERMAL_LAYER_*``,
  ``EHC_STORAGE_HEAT_METHOD``), mirroring the engine bridge (gh#2309),
  consumed by ``SUEWSConfig._iter_active_thermal_issues``.
- ``FACET_SOIL_REQUIRED``, the roof and wall soil store capacity read when
  EHC resolves the facets (gh#2575), consumed by
  ``SUEWSConfig._iter_active_facet_soil_issues``.
- The ``DAY_PROFILE_*`` tables, the anthropogenic ``DayProfile`` fields
  with the methods under which the engine bridge reads each (gh#2309),
  consumed by ``SUEWSConfig._iter_active_day_profile_null_issues``, and
  ``HOURLY_PROFILE_NULL_SLOT_DIGITS``, consumed by
  ``SUEWSConfig.validate_hourly_profile_hours``.
- ``WATER_DISTRIBUTION_REQUIRED``, the destinations each surface must route
  water to, consumed by ``WaterDistribution.validate_distribution``. A failure
  there raises a validation error when a configuration loads, matching the
  documented requirement.
- ``DOC_REQUIRED_WHEN``, which maps a model class name to a reader-facing
  description of when each field is required. This is consumed by the
  documentation generator. Most entries are derived from the constants above;
  the ``AnthropogenicEmissions`` entry mirrors the DLS checks in
  ``SUEWSConfig.validate_model_output_timestamp_reference`` and
  ``SUEWSConfig.validate_dls_parameters``, and the ``IrrigationParams``
  entry mirrors the scheme-gated irrigation-window check enforced by both
  ``SUEWSConfig.validate_irrigation_parameters`` / ``validate_doy_parameters``
  and the rule catalogue (``validation.catalogue.other_rules``) via
  ``validation.rules.hard_invariants``.
- ``STEBBS_SHADING_REQUIRED_MODES`` and ``stebbs_shading_requirements``,
  which share shading requirements across parameter models, full
  configurations and raw YAML diagnostics.
- ``STEBBS_PARAMETERISED_WALL_BULK_REQUIRED``, the wall bulk-material fields
  the kernel reads whenever ``capacitance`` is ``parameterise`` (gh#2661),
  consumed by ``SUEWSConfig`` and by the window-to-wall cleanup planner
  (``pipeline.patches.plan_stebbsmethod_wwr_patches``) so the planner never
  proposes clearing a field the typed check demands.

Only requirements that a configuration can fail are recorded. A parameter that
carries a default never has to be supplied, so a validator that merely rejects
an explicit null on it is not a requirement on the reader; the shading
parameters are listed because ``StebbsProperties`` demands they be given
explicitly even though they carry defaults. Every other parameter is described
as optional when it carries a default, and otherwise as having no default and
needing a value.

.. warning::

   The ``message`` and ``fix`` strings are user-facing annotated-YAML output.
   Rewording either changes validation feedback without failing any type check.
   A freeze test guards every pair; update it deliberately when changing this
   public feedback contract.
"""

from __future__ import annotations

import struct

# (message, fix) keyed by field name.
RequirementTable = dict[str, tuple[str, str]]

# Fixed shading inputs that must be explicitly supplied in each active mode.
STEBBS_SHADING_REQUIRED_MODES: dict[str, tuple[int, ...]] = {
    "reduction_factor_shading": (1, 2),
    "temperature_threshold_shading": (2,),
    "radiation_threshold_shading": (2,),
}


def stebbs_shading_requirements(mode: int | None) -> dict[str, str]:
    """Return required shading fields and their missing-value messages.

    Parameters
    ----------
    mode : int or None
        Validated shading mode; disabled or absent modes require no fields.

    Returns
    -------
    dict of str to str
        Required field names mapped to messages shared by model and YAML checks.
    """
    return {
        field: f"{field} must be provided when internal_shading is "
        + " or ".join(str(value) for value in modes)
        for field, modes in STEBBS_SHADING_REQUIRED_MODES.items()
        if mode in modes
    }


# Wall bulk-material fields ``gen_building`` passes to ``calculate_x1`` whenever
# ``capacitance`` is ``parameterise`` (``RCMethod.PARAMETERISE``), at every
# window-to-wall ratio including 1 (``suews_phys_stebbs.f95``,
# ``RC_PARAMETERISE`` branch).
STEBBS_PARAMETERISED_WALL_BULK_REQUIRED: tuple[str, ...] = (
    "thickness_wall",
    "density_wall",
    "specific_heat_capacity_wall",
)


LAI_REQUIRED: RequirementTable = {
    "lai_max": (
        "Maximum LAI is required for active vegetation",
        "Add maximum leaf area index for full leaf-on conditions",
    ),
}

# Required only when leaf area index is modelled rather than observed.
LAI_CALCULATED_ONLY_REQUIRED: RequirementTable = {
    "base_temperature": (
        "Base temperature is required for active vegetation",
        "Add the base temperature for growing degree day accumulation",
    ),
    "base_temperature_senescence": (
        "Senescence base temperature is required for active vegetation",
        "Add the base temperature for senescence degree day accumulation",
    ),
    "gdd_full": (
        "Growing degree days for full LAI are required for active vegetation",
        "Add the growing degree day threshold for full leaf-on conditions",
    ),
    "sdd_full": (
        "Senescence degree days are required for active vegetation",
        "Add the senescence degree day threshold for leaf-off conditions",
    ),
}

CONDUCTANCE_REQUIRED: RequirementTable = {
    "g_max": (
        "Surface conductance scaling coefficient is required for active vegetation",
        "Add g_max for evapotranspiration calculations",
    ),
    "g_k": (
        "Solar radiation response parameter is required for active vegetation",
        "Add g_k for evapotranspiration calculations",
    ),
    "g_q_base": (
        "Vapour pressure deficit base parameter is required for active vegetation",
        "Add g_q_base for evapotranspiration calculations",
    ),
    "g_q_shape": (
        "Vapour pressure deficit shape parameter is required for active vegetation",
        "Add g_q_shape for evapotranspiration calculations",
    ),
    "g_t": (
        "Temperature response parameter is required for active vegetation",
        "Add g_t for evapotranspiration calculations",
    ),
    "g_sm": (
        "Soil moisture response parameter is required for active vegetation",
        "Add g_sm for evapotranspiration calculations",
    ),
    "kmax": (
        "Maximum shortwave radiation parameter is required for active vegetation",
        "Add kmax for evapotranspiration calculations",
    ),
    "s1": (
        "Lower soil moisture threshold is required for active vegetation",
        "Add s1 for evapotranspiration calculations",
    ),
    "s2": (
        "Soil moisture dependence parameter is required for active vegetation",
        "Add s2 for evapotranspiration calculations",
    ),
    "tl": (
        "Lower temperature threshold is required for active vegetation",
        "Add tl for evapotranspiration calculations",
    ),
    "th": (
        "Upper temperature threshold is required for active vegetation",
        "Add th for evapotranspiration calculations",
    ),
}

BUILDING_REQUIRED: RequirementTable = {
    "bldgh": (
        "Building height is required when buildings are active",
        "Add building height in meters",
    ),
}

# Added to BUILDING_REQUIRED only when frontal area index comes from site input.
BUILDING_REQUIRED_PROVIDED_FAI: RequirementTable = {
    "faibldg": (
        "Building frontal area index is required when buildings are active",
        "Add frontal area index for wind and roughness calculations",
    ),
}

EVERGREEN_REQUIRED: RequirementTable = {
    "height_evergreen_tree": (
        "Evergreen tree height is required when evergreen vegetation is active",
        "Add evergreen tree height in meters",
    ),
}

EVERGREEN_REQUIRED_PROVIDED_FAI: RequirementTable = {
    "fai_evergreen_tree": (
        "Evergreen tree frontal area index is required when evergreen vegetation is active",
        "Add evergreen tree frontal area index",
    ),
}

DECIDUOUS_REQUIRED: RequirementTable = {
    "height_deciduous_tree": (
        "Deciduous tree height is required when deciduous vegetation is active",
        "Add deciduous tree height in meters",
    ),
}

DECIDUOUS_REQUIRED_PROVIDED_FAI: RequirementTable = {
    "fai_deciduous_tree": (
        "Deciduous tree frontal area index is required when deciduous vegetation is active",
        "Add deciduous tree frontal area index",
    ),
}


# Physics-dependent requirements checked by SUEWSConfig._validate_rsl: when
# model.physics.roughness_sublayer is explicitly 2 (VARIABLE), a site with
# buildings must give these BldgsProperties fields.
RSL_VARIABLE_BLDGS_REQUIRED: tuple[str, ...] = ("faibldg",)

# Physics-dependent requirements checked by SUEWSConfig._validate_storage: the
# building DyOHM storage-heat methods need the building thermal layers.
DYOHM_BUILDING_METHODS: tuple[int, ...] = (6, 8)
DYOHM_BUILDING_LAYERS_REQUIRED: tuple[str, ...] = ("dz", "k", "rho_cp")

# SPARTACUS storage-heat compatibility (gh#1834), checked by both
# SUEWSConfig._validate_spartacus_storage_heat_method_dependency and the
# Phase B rule validate_spartacus_dependencies. Observed storage heat
# (method 0) is never accepted with SPARTACUS. Where any building fraction
# exceeds the tolerance, storage heat must resolve roof and wall facets:
# EHC (5) or STEBBS (7); DyOHM (6) drives building surface temperatures to
# unrealistic values with SPARTACUS.
SPARTACUS_OBSERVED_STORAGE_METHOD: int = 0
SPARTACUS_BUILDING_STORAGE_METHODS: tuple[int, ...] = (5, 7)
BUILDING_PRESENT_SFR_TOL: float = 1e-6

# Emission methods whose CO2 flux includes the point source: the biogenic
# families (tens digit 1-4) with a heat method 1-6 (suews_phys_anthro.f95).
# Methods 0-6 compute it too, but SUEWS_cal_AnthropogenicEmission then
# discards every CO2 flux for them, so the value has no effect there. Checked
# by SUEWSConfig._iter_critical_null_site_param_issues for user YAML (gh#2001).
CO2_POINT_SOURCE_METHOD_FAMILIES: tuple[int, ...] = (1, 2, 3, 4)
CO2_POINT_SOURCE_METHOD_DIGITS: tuple[int, ...] = (1, 2, 3, 4, 5, 6)
CO2_POINT_SOURCE_REQUIRED: RequirementTable = {
    "emission_co2_point_source": (
        "CO2 point source is required when the emissions method uses it",
        "Add the whole-grid CO2 point source in kg C per day (0 if there is none)",
    ),
}

# Anthropogenic CO2 scalars, each with the emissions methods under which
# suews_phys_anthro.f95 reads it and the engine bridge
# (``apply_anthro_emis_overrides``) requires it (gh#2309, gh#2470):
# - the fuel emission factor, the fossil-fuel fractions and the CO2
#   metabolism bounds build the CO2 flux only under a CO2 method
#   (``EmissionsMethod >= 11``, ``calc_co2``);
# - the vehicle energy factor converts traffic QF to CO2 under a CO2 method
#   and builds QF itself under the statistical heat methods (units digit 4-6);
# - the heat metabolism bounds set ``QF_metab`` under every method except 0
#   and 7 (STEBBS heat never enters ``AnthropogenicEmissions``).
# Omitted or null, each was dropped from the engine YAML and refused only at
# run time. Checked by SUEWSConfig._iter_active_ohm_co2_scalar_issues.
CO2_ANTHROPOGENIC_MIN_METHOD: int = 11
CO2_ONLY_SCALARS: tuple[str, ...] = (
    "emission_factor_co2_fuel",
    "fraction_fossil_fuel_heating",
    "fraction_fossil_fuel_non_heating",
    "emission_co2_metabolism_max",
    "emission_co2_metabolism_min",
)
CO2_VEHICLE_ENERGY_SCALAR: str = "emission_factor_energy_vehicle"
CO2_TRAFFIC_TYPE_SCALAR: str = "type_traffic_rate"
QF_STATISTICAL_HEAT_DIGITS: tuple[int, ...] = (4, 5, 6)
HEAT_METABOLISM_SCALARS: tuple[str, ...] = (
    "emission_heat_metabolism_max",
    "emission_heat_metabolism_min",
)

# Biogenic CO2 parameters on each vegetated surface with ``sfr > 0``, keyed by
# the tens digit (family) of the biogenic emissions methods that read them in
# suews_phys_biogenco2.f95: the rectangular hyperbola (1x) uses alpha and beta,
# the Bellucco local and general models (2x, 3x) add the curvature theta, the
# conductance model (4x) uses beta alone, and every family uses the
# respiration coefficients, but only on a surface above
# ``BIOGENIC_RESPIRATION_SFR_MIN`` when all vegetation together exceeds
# ``BIOGENIC_RESPIRATION_VEG_SUM_MIN``. Omitted, each was dropped from the
# engine YAML, so the configuration loaded and was refused only by the engine
# bridge at run time (gh#2309). These gates never exceed the bridge's own
# (``suews_bridge`` ``yaml_config.rs``). Checked by
# SUEWSConfig._iter_critical_null_site_param_issues.
BIOGENIC_CO2_SURFACES: tuple[str, ...] = ("evetr", "dectr", "grass")
BIOGENIC_CO2_REQUIRED: RequirementTable = {
    "alpha_bio_co2": (
        "Quantum yield is required when the biogenic CO2 method uses it",
        "Add the mean apparent ecosystem quantum yield in umol umol-1",
    ),
    "beta_bio_co2": (
        "Light-saturated photosynthesis rate is required when the biogenic CO2 method uses it",
        "Add the light-saturated gross photosynthesis rate in umol m-2 s-1",
    ),
    "theta_bio_co2": (
        "Light-response curvature is required when the biogenic CO2 method uses it",
        "Add the curvature of the non-rectangular hyperbola (0-1)",
    ),
    "resp_a": (
        "Base respiration rate is required when biogenic CO2 is active",
        "Add the base respiration rate coefficient in umol m-2 s-1",
    ),
    "resp_b": (
        "Respiration temperature sensitivity is required when biogenic CO2 is active",
        "Add the respiration temperature sensitivity in K-1",
    ),
}
BIOGENIC_RESPIRATION_FIELDS: tuple[str, ...] = ("resp_a", "resp_b")
# The kernel compares against default-real (single-precision) literals and the
# bridge mirrors them as ``0.005_f32 as f64``; the same widened values are used
# here so an ``sfr`` of exactly 0.005 (or a vegetation total of exactly 0.01)
# counts as read, as it does there.
BIOGENIC_RESPIRATION_SFR_MIN: float = struct.unpack("f", struct.pack("f", 0.005))[0]
BIOGENIC_RESPIRATION_VEG_SUM_MIN: float = struct.unpack("f", struct.pack("f", 0.01))[0]
BIOGENIC_CO2_REQUIRED_FAMILIES: dict[str, tuple[int, ...]] = {
    "alpha_bio_co2": (1, 2, 3),
    "beta_bio_co2": (1, 2, 3, 4),
    "theta_bio_co2": (2, 3),
    "resp_a": (1, 2, 3, 4),
    "resp_b": (1, 2, 3, 4),
}
# Defaulted biogenic parameters that must not be set to null where read.
# The minimum respiration is checked on every active vegetated surface under
# every family (gh#2087). Under the general model (3x), the engine bridge
# unconditionally requires the evergreen enhancement pair whenever any
# vegetation is present, and the kernel reads evergreen whenever all three
# vegetated surfaces are present or every legacy biogenic coefficient across
# all three surfaces (alpha/beta/theta_bio_co2 on all three, plus evergreen
# alpha/beta_enh_bioco2) is a valid finite non-sentinel. When a vegetated
# surface is absent and any of those coefficients is missing, non-finite, or
# -999, Fortran falls back to the first present vegetated surface (iv_first),
# and defaulted_null_issues rejects explicit null on that fallback surface as
# well (gh#2309, gh#2363). Omitting them keeps the default.
BIOGENIC_CO2_NON_NULL_FAMILIES: dict[str, tuple[int, ...]] = {
    "min_res_bioco2": (1, 2, 3, 4),
}
BIOGENIC_CO2_ENH_FIELDS: tuple[str, ...] = ("alpha_enh_bioco2", "beta_enh_bioco2")
BIOGENIC_CO2_ENH_FAMILIES: tuple[int, ...] = (3,)
BIOGENIC_CO2_ENH_SURFACE: str = "evetr"

# Modelled-LAI power coefficients on each vegetated surface with ``sfr > 0``
# (suews_phys_lai.f95). Omitted, each was dropped from the engine YAML and
# refused only by the engine bridge at run time (gh#2309).
LAI_POWER_REQUIRED: RequirementTable = {
    "growth_lai": (
        "LAI growth power coefficient is required for modelled LAI",
        "Add the LAI growth power coefficient",
    ),
    "growth_gdd": (
        "GDD growth power coefficient is required for modelled LAI",
        "Add the GDD growth power coefficient in K-1 d-1",
    ),
    "senescence_lai": (
        "LAI senescence power coefficient is required for modelled LAI",
        "Add the LAI senescence power coefficient",
    ),
    "senescence_sdd": (
        "SDD senescence power coefficient is required for modelled LAI",
        "Add the SDD senescence power coefficient in K-1 d-1",
    ),
}

# Storage-heat methods whose QS reads the land-cover OHM coefficients and the
# thresholds that weight their regimes (suews_phys_ohm.f95): grid OHM (1), the
# AnOHM spin-up fallback (3), building-only DyOHM (8), which keeps grid OHM
# for every surface before replacing the building term, and full DyOHM (6) and
# DyOHM with STEBBS (7), which use them until their running means cover a full
# day (gh#2810). An unresolved method counts as reading them. The engine bridge
# (``apply_ohm_overrides``) requires every season and term on all seven
# surfaces under these methods, whatever their ``sfr``, because
# ``OHM_coef_cal`` loops over every surface (gh#2309).
OHM_COEF_STORAGE_HEAT_METHODS: tuple[int, ...] = (1, 3, 6, 7, 8)
# Surfaces whose OHM coefficients and summer/winter threshold a method in
# OHM_COEF_STORAGE_HEAT_METHODS still never reads: under DyOHM with STEBBS (7)
# STEBBS supplies the building storage heat and OHM zeroes the building row.
OHM_COEF_UNREAD_SURFACES: dict[int, tuple[str, ...]] = {7: ("bldgs",)}


def ohm_coef_read(method: int | None, surface: str) -> bool:
    """Whether storage heat ``method`` reads ``surface``'s OHM coefficients.

    An unresolved method (``None``) counts as reading them.
    """
    if method is None:
        return True
    return method in OHM_COEF_STORAGE_HEAT_METHODS and surface not in (
        OHM_COEF_UNREAD_SURFACES.get(method, ())
    )


OHM_COEF_SEASONS: tuple[str, ...] = (
    "summer_dry",
    "summer_wet",
    "winter_dry",
    "winter_wet",
)
OHM_COEF_TERMS: tuple[str, ...] = ("a1", "a2", "a3")
LAND_COVER_SURFACES: tuple[str, ...] = (
    "paved",
    "bldgs",
    "evetr",
    "dectr",
    "grass",
    "bsoil",
    "water",
)
# The wet/dry threshold compares the soil store with its capacity, so
# OHM_coef_surface reads it only for vegetated and bare-soil surfaces with a
# positive soil store capacity (never paved, buildings or water).
OHM_WET_DRY_SURFACES: tuple[str, ...] = ("evetr", "dectr", "grass", "bsoil")
# AnOHM reads its thermal parameters only under storage-heat method 3.
ANOHM_STORAGE_HEAT_METHODS: tuple[int, ...] = (3,)
ANOHM_FIELDS: tuple[str, ...] = ("ch_anohm", "k_anohm", "rho_cp_anohm")

# Snow scalars with no default that the snow scheme reads whenever snow is
# enabled (``snow_use != 0``): the rain/snow threshold and the density bounds
# (suews_phys_snow.f95). Omitted or null, each was dropped from the engine
# YAML and refused only by the engine bridge at run time (``suews_bridge``
# ``yaml_config.rs`` ``apply_snow_overrides``; gh#1982, gh#2309).
SNOW_ACTIVE_REQUIRED_FIELDS: tuple[str, ...] = (
    "temperature_rain_snow_threshold",
    "snow_density_min",
    "snow_density_max",
)
# Snow storage heat reads the ``winter_wet`` OHM coefficients of the snow
# surface when ``snow_use == 1`` and QS calls OHM: storage-heat methods 1, 6,
# 7 and 8, and the AnOHM (3) spin-up (``snow_ohm_is_read`` in the bridge).
SNOW_OHM_STORAGE_HEAT_METHODS: tuple[int, ...] = (1, 3, 6, 7, 8)
SNOW_OHM_SEASON: str = "winter_wet"
SNOW_OHM_COEFFICIENTS: tuple[str, ...] = ("a1", "a2", "a3")

# Water-use parameters, each with the condition under which the engine
# bridge requires it (``apply_irrigation_overrides``) because the kernel reads
# it (suews_phys_dailystate.f95, suews_phys_waterdist.f95). Omitted or null,
# each was dropped from the engine YAML and refused only at run time (gh#2309):
# - ``h_maintain``: modelled irrigation, i.e. ``water_use`` modelled (0) with
#   at least one ``daywat == 1``;
# - ``internalwateruse_h``: whenever water use can be non-zero, i.e. modelled
#   irrigation or observed water use (``water_use`` 1);
# - each surface's ``irrigation_fraction``: whenever ``water_use`` is
#   modelled, whatever the ``daywat`` flags.
IRRIGATION_MODELLED_REQUIRED_FIELDS: tuple[str, ...] = ("h_maintain",)
IRRIGATION_WATER_USE_REQUIRED_FIELDS: tuple[str, ...] = ("internalwateruse_h",)
WATER_USE_OBSERVED: int = 1
WATER_USE_MODELLED: int = 0

# ``DayProfile`` fields under ``anthropogenic_emissions``, each with the
# emissions methods under which the engine bridge
# (``apply_anthro_emis_overrides``) requires both day values because
# suews_phys_anthro.f95 or the daily state reads them (gh#2309). A ``working_day``
# or ``holiday`` set to null used to be dropped from the engine YAML and
# refused only at run time; omitting it keeps the field's default.
# - ``baset_cooling``/``baset_heating``: every method, 0 included
#   (``update_DailyState_Day`` reads them for the degree days);
# - ``qf0_beu``/``popdensdaytime``: every method except 0 and 7;
# - the other heat fields: the units digit of the method selects the heat
#   basis (``DAY_PROFILE_HEAT_DIGITS``);
# - ``co2.emission_factor_co2_vehicle``: the CO2 methods (11 and above);
# - ``co2.traffic_rate``: the detailed methods (units digit 4-6).
# The irrigation ``WeeklyProfile`` flags follow the same pattern:
# ``daywat.<day>`` is read whenever water use is modelled, ``daywatper.<day>``
# only when that day's ``daywat`` is 1 (``apply_irrigation_overrides``).
DAY_PROFILE_HEAT_ALWAYS: tuple[str, ...] = ("baset_cooling", "baset_heating")
DAY_PROFILE_HEAT_EMISSIONS_ON: tuple[str, ...] = ("qf0_beu", "popdensdaytime")
DAY_PROFILE_HEAT_DIGITS: dict[str, tuple[int, ...]] = {
    "qf_a": (2, 5),
    "qf_b": (2, 5),
    "qf_c": (2, 5),
    "ah_min": (1, 3, 4, 6),
    "ah_slope_heating": (1, 3, 4, 6),
    "ah_slope_cooling": (3, 6),
}
DAY_PROFILE_CO2_MIN_METHOD: dict[str, int] = {"emission_factor_co2_vehicle": 11}
DAY_PROFILE_CO2_DIGITS: dict[str, tuple[int, ...]] = {"traffic_rate": (4, 5, 6)}

# Hourly profiles whose slots suews_phys_anthro.f95 reads only under some
# emissions units digits, so that a null slot is rejected at load only there
# (gh#2309). ``TraffProf_24hr`` is read only under ``use_detailed_qf`` (units
# digit 4-6), and under emissions 1-3 the validator's science fixes null it
# (``_CO2_BLOCK_QF_FIELDS_4_TO_6`` in ``pipeline/patches.py``). The engine
# bridge follows the same read condition (gh#2491), so a null slot under units
# digit 1-3 (emissions 1-3, 11-13, ...) is accepted at load and by the bridge.
# Presence and hour coverage keep the owning scheme's wider gate.
HOURLY_PROFILE_NULL_SLOT_DIGITS: dict[str, tuple[int, ...]] = {
    "anthropogenic_emissions.co2.profile_traffic_24hr": (4, 5, 6),
}
DAY_PROFILE_DAYS: tuple[str, ...] = ("working_day", "holiday")

# Thermal layers and initial temperatures, each with the condition under which
# the engine bridge reads it (``apply_ehc_overrides`` and
# ``apply_state_overrides`` in ``yaml_config.rs``; gh#2309):
# - a land-cover ``thermal_layers`` array the scheme reads must hold one entry
#   per material layer (``ThermalLayers`` holds five and
#   ``vertical_layers.ndepth`` must be 5), because an omitted entry shifts the
#   deeper layers up. EHC (5) reads every layer of ``dz``, ``k`` and
#   ``rho_cp``; the DyOHM family (6, 7 outside the buildings, 8 on the
#   buildings) reads the first; every other method reads the first ``k`` and
#   ``rho_cp`` when they are given, for the diagnostic surface temperature
#   (``suews_update_tsurf_dyohm``). Which surfaces each method reads is
#   ``SUEWSConfig._surface_thermal_layer_contract``. A missing array is
#   refused under EHC; under the DyOHM family only the building arrays are
#   required so far (``DYOHM_BUILDING_LAYERS_REQUIRED``);
# - the roof and wall ``thermal_layers`` when EHC resolves the facets (EHC
#   with SPARTACUS), every layer;
# - ``initial_states.<surface>.tsfc`` under every method (the surface energy
#   balance starts from it), ``initial_states.<surface>.tin`` under EHC, the
#   roof and wall ``tsfc`` under SPARTACUS and their ``tin`` when EHC resolves
#   the facets. These have defaults, so only an explicit null is refused.
THERMAL_LAYER_COUNT: int = 5
THERMAL_LAYER_FIELDS: tuple[str, ...] = ("dz", "k", "rho_cp")
THERMAL_LAYER_DIAGNOSTIC_FIELDS: tuple[str, ...] = ("k", "rho_cp")
EHC_STORAGE_HEAT_METHOD: int = 5

# Roof and wall ``soil_store_capacity``, which the engine bridge reads for every
# building layer when EHC resolves the facets (EHC with SPARTACUS;
# ``yaml_config.rs`` ``apply_ehc_overrides`` through ``require_numeric``). The
# field has no default, so before this check an omitted or null value passed
# validation and only the run refused it (gh#2575). Checked by
# SUEWSConfig._iter_active_facet_soil_issues at load and at the engine handoff.
FACET_SOIL_REQUIRED: RequirementTable = {
    "soil_store_capacity": (
        "Soil store capacity is required for each roof and wall layer when "
        "EHC resolves the facets",
        "Add the maximum water storage capacity of this layer in kg m-2",
    ),
}

# Non-water land covers carry an active soil store in the water-balance kernel
# (suews_phys_waterdist.f95 loops over 1..nsurf-1 and excludes WaterSurf).
# Checked by SUEWSConfig._iter_critical_null_site_param_issues (gh#2077, gh#2001).
NON_WATER_SURFACES: tuple[str, ...] = (
    "paved",
    "bldgs",
    "evetr",
    "dectr",
    "grass",
    "bsoil",
)
SOIL_REQUIRED: RequirementTable = {
    "soil_depth": (
        "Soil depth is required for active non-water surfaces",
        "Add soil depth in millimetres beneath this surface",
    ),
    "soil_store_capacity": (
        "Soil store capacity is required for active non-water surfaces",
        "Add maximum water storage capacity of the soil layer in kg m-2",
    ),
    "saturated_hydraulic_conductivity": (
        "Saturated hydraulic conductivity is required for active non-water surfaces",
        "Add saturated hydraulic conductivity of the soil layer in mm s-1",
    ),
}
# Enforced unconditionally by SUEWSConfig._validate_soil_observation when
# observed soil moisture is selected.
SOIL_OBSERVED_REQUIRED: tuple[str, ...] = ("soil_field_capacity",)

# Water-distribution destinations each active surface (sfr > 0) must give when
# its waterdist block is supplied; an omitted block takes surface-specific
# defaults, and inactive surfaces (sfr == 0) may omit applicable destinations
# (raising sfr from 0 to > 0 without them fails before execution). Keyed by
# surface type value; the water surface has no distribution. Any destination
# outside a surface's tuple (self-routing or the opposite terminal field) is
# inapplicable: omit or set null (explicit numeric 0 is normalised to absent
# at YAML/model load; non-zero values or post-load mutations fail).
WATER_DISTRIBUTION_REQUIRED: dict[str, tuple[str, ...]] = {
    "paved": (
        "to_bldgs", "to_dectr", "to_evetr", "to_grass", "to_bsoil", "to_water",
        "to_runoff",
    ),
    "bldgs": (
        "to_paved", "to_dectr", "to_evetr", "to_grass", "to_bsoil", "to_water",
        "to_runoff",
    ),
    "dectr": (
        "to_paved", "to_bldgs", "to_evetr", "to_grass", "to_bsoil", "to_water",
        "to_soilstore",
    ),
    "evetr": (
        "to_paved", "to_bldgs", "to_dectr", "to_grass", "to_bsoil", "to_water",
        "to_soilstore",
    ),
    "grass": (
        "to_paved", "to_bldgs", "to_dectr", "to_evetr", "to_bsoil", "to_water",
        "to_soilstore",
    ),
    "bsoil": (
        "to_paved", "to_bldgs", "to_dectr", "to_evetr", "to_grass", "to_water",
        "to_soilstore",
    ),
}


# Active non-water drainage equations and coefficients enforced by
# SUEWSConfig._iter_drainage_coefficient_issues.
DRAINAGE_REQUIRED_EQUATIONS: tuple[int, ...] = (1, 2, 3)
DRAINAGE_COEFFICIENTS_REQUIRED: tuple[str, ...] = ("drain_coef_1", "drain_coef_2")


def _option(path: str, codes: tuple[int, ...], names: tuple[str, ...]) -> str:
    """Name a physics option and the codes that trigger a requirement."""
    choices = " or ".join(
        f"``{code}`` ({name})" for code, name in zip(codes, names)
    )
    return f"``{path}`` is {choices}"


_VEGETATION_PRESENT = (
    "a vegetated surface using these parameters is present "
    "(``sfr`` above zero for ``grass``, ``dectr`` or ``evetr``)"
)
_LAI_MODELLED = _option("model.physics.laimethod", (1,), ("MODELLED",))
_PROVIDED_FAI = _option("model.physics.frontal_area_index", (0,), ("OBSERVED",))
# _validate_rsl runs only when the option is set explicitly, and VARIABLE is
# also the default, so the condition says "set explicitly".
_RSL_VARIABLE = (
    "``model.physics.roughness_sublayer`` is set explicitly to ``2`` (VARIABLE)"
)
_DYOHM_BUILDING = _option(
    "model.physics.storage_heat", DYOHM_BUILDING_METHODS, ("DyOHM", "DyOHM_BUILDING")
)
_SNOW_ENABLED = _option("model.physics.snow_use", (1,), ("ENABLED",))
_FACETS_RESOLVED = (
    _option("model.physics.storage_heat", (EHC_STORAGE_HEAT_METHOD,), ("EHC",))
    + " and ``model.physics.net_radiation`` selects SPARTACUS (a code above "
    "``1000``), so EHC resolves the roof and wall facets"
)
_OHM_LAND_COVER_STORAGE_HEAT = _option(
    "model.physics.storage_heat",
    OHM_COEF_STORAGE_HEAT_METHODS,
    ("OHM_WITHOUT_QF", "ANOHM", "DyOHM", "STEBBS", "DyOHM_BUILDING"),
)
_OHM_SNOW_STORAGE_HEAT = _option(
    "model.physics.storage_heat",
    SNOW_OHM_STORAGE_HEAT_METHODS,
    ("OHM_WITHOUT_QF", "ANOHM", "DyOHM", "STEBBS", "DyOHM_BUILDING"),
)
_MODELLED_IRRIGATION = (
    "modelled irrigation is active (``model.physics.water_use`` is ``0`` / "
    "``modelled`` and at least one weekday in ``irrigation.daywat`` is ``1.0``)"
)
_OBSERVED_WATER_USE = (
    "water use is observed (``model.physics.water_use`` is ``1`` / ``observed``)"
)
_CO2_METHODS = (
    "``model.physics.emissions`` is a CO2 method "
    "(``11``-``16``, ``21``-``26``, ``31``-``36`` or ``41``-``46``)"
)
_HANDOFF_OMISSION_NOTE = (
    "(explicit null is rejected at load; omission is rejected at "
    "``validate_for_engine()`` / ``to_df_state()`` so older sparse configs "
    "still load)"
)
_OHM_COEF_CONDITION = (
    "used on ``land_cover.<surface>.ohm_coef`` (all seven surfaces and all "
    "four seasons, regardless of ``sfr``; ``bldgs`` is not read under ``7``, "
    "where STEBBS supplies the building storage heat) with "
    f"{_OHM_LAND_COVER_STORAGE_HEAT} "
    f"{_HANDOFF_OMISSION_NOTE}, or on ``snow.ohm_coef.winter_wet`` when "
    f"{_SNOW_ENABLED} and {_OHM_SNOW_STORAGE_HEAT} (rejected at load and "
    "engine handoff)"
)
_DRAINAGE_COEF_CONDITION = (
    "used on an active non-water surface (``sfr > 0`` for ``paved``, "
    "``bldgs``, ``evetr``, ``dectr``, ``grass`` or ``bsoil``) with "
    "``drain_eq`` set to ``1``, ``2`` or ``3`` (an omitted "
    "``storage_drain_params`` block is accepted at load and rejected at "
    "engine handoff; explicit ``0.0`` is allowed)"
)


def _present(surface: str, label: str) -> str:
    """Describe a land cover whose surface fraction is above zero."""
    return f"{label} are present (``land_cover.{surface}.sfr`` above zero)"


_BUILDINGS_PRESENT = _present("bldgs", "buildings")
_EVERGREEN_PRESENT = _present("evetr", "evergreen trees")
_DECIDUOUS_PRESENT = _present("dectr", "deciduous trees")
_PAVED_PRESENT = _present("paved", "paved surfaces")
_GRASS_PRESENT = _present("grass", "grass")
_BSOIL_PRESENT = _present("bsoil", "bare soil")
_NON_WATER_PRESENT = (
    "a non-water surface using these parameters is present "
    "(``sfr`` above zero for ``paved``, ``bldgs``, ``evetr``, ``dectr``, "
    "``grass`` or ``bsoil``)"
)
_NON_VEGETATED_LAND_PRESENT = (
    "a non-vegetated land surface using these parameters is present "
    "(``sfr`` above zero for ``paved``, ``bldgs`` or ``bsoil``)"
)
_SOIL_OBSERVED = _option("model.physics.soil_moisture", (1,), ("OBSERVED",))


def _soil_conditions(present: str) -> dict[str, str]:
    """Describe when soil properties must be supplied for a non-water surface."""
    return {
        **dict.fromkeys(SOIL_REQUIRED, present),
        **dict.fromkeys(SOIL_OBSERVED_REQUIRED, f"{present} and {_SOIL_OBSERVED}"),
    }


def _biogenic_family_clause(families: tuple[int, ...]) -> str:
    """Describe the biogenic CO2 emissions methods for *families*."""
    ranges = [f"``{family}1``-``{family}6``" for family in families]
    listed = " or ".join(filter(None, (", ".join(ranges[:-1]), ranges[-1])))
    return f"``model.physics.emissions`` is a biogenic CO2 method ({listed})"


def _biogenic_respiration_present(surface: str | None = None, label: str = "") -> str:
    """Describe when biogenic respiration fraction thresholds are exceeded."""
    if surface is None:
        return (
            "a vegetated surface using these parameters exceeds the "
            "respiration thresholds (``sfr`` exceeds the single-precision "
            "``0.005`` threshold -- including exact ``0.005`` -- for "
            "``grass``, ``dectr`` or ``evetr``, and total vegetated ``sfr`` "
            "exceeds the single-precision ``0.01`` threshold -- including "
            "exact ``0.01``)"
        )
    return (
        f"{label} exceed the respiration thresholds "
        f"(``land_cover.{surface}.sfr`` exceeds the single-precision ``0.005`` "
        "threshold -- including exact ``0.005`` -- and total vegetated ``sfr`` "
        "exceeds the single-precision ``0.01`` threshold -- including exact "
        "``0.01``)"
    )


def _biogenic_co2_conditions(present: str, respiration_present: str) -> dict[str, str]:
    """Describe when biogenic CO2 fields must be supplied for a vegetated surface."""
    return {
        field: (
            f"{respiration_present if field in BIOGENIC_RESPIRATION_FIELDS else present} "
            f"and {_biogenic_family_clause(families)}"
        )
        for field, families in BIOGENIC_CO2_REQUIRED_FAMILIES.items()
    }


# Mirrors two SUEWSConfig validators: validate_model_output_timestamp_reference
# rejects a daylight output clock unless both ends of the DLS window are
# supplied, and validate_dls_parameters rejects a window with only one end.
_DAYLIGHT_OUTPUT = (
    "saved output uses the daylight-saving clock "
    "(``model.control.output.timestamp_reference: daylight``)"
)


def _dls_condition(other_end: str) -> str:
    """Describe when one end of the DLS window must be supplied."""
    return f"{_DAYLIGHT_OUTPUT}, or when ``{other_end}`` is given"


def _irrigation_condition(other_end: str) -> str:
    """Describe when one end of the irrigation window must be supplied."""
    return (
        f"{_MODELLED_IRRIGATION} and ``{other_end}`` is set to a day of year "
        "(not ``0`` or null): the irrigation window needs both ends, or neither"
    )


def _shading_condition(modes: tuple[int, ...]) -> str:
    """Describe the internal shading modes that need a field given explicitly."""
    choices = " or ".join(f"``{mode}``" for mode in modes)
    return (
        f"``internal_shading`` is {choices}; the default does not count, so give "
        "a value explicitly"
    )


def _water_distribution_conditions() -> dict[str, str]:
    """Describe, per destination, the surfaces whose waterdist must give it."""
    destinations = sorted(
        {field for fields in WATER_DISTRIBUTION_REQUIRED.values() for field in fields}
    )
    conditions = {}
    for field in destinations:
        surfaces = [
            f"``{surface}``"
            for surface, fields in WATER_DISTRIBUTION_REQUIRED.items()
            if field in fields
        ]
        listed = " or ".join(
            filter(None, (", ".join(surfaces[:-1]), surfaces[-1]))
        )
        conditions[field] = (
            f"``waterdist`` is given for an active {listed} surface "
            "(``sfr > 0``); an omitted ``waterdist`` block takes "
            "surface-specific defaults, inactive surfaces (``sfr == 0``) may "
            "omit applicable destinations (activating ``sfr`` from ``0`` to "
            "``> 0`` without them fails before execution), and inapplicable "
            "destinations (self-routing or the opposite terminal field) should "
            "be omitted or null -- explicit ``0.0`` is normalised to absent at "
            "YAML/model load, while non-zero values or post-load mutations fail"
        )
    return conditions


def _fai_condition(present: str, rsl_applies: bool = False) -> str:
    """Describe when a frontal area index must be supplied."""
    if rsl_applies:
        return f"{present} and either {_PROVIDED_FAI} or {_RSL_VARIABLE}"
    return f"{present} and {_PROVIDED_FAI}"


# Reader-facing conditions, keyed by the model class that declares the field.
# Consumed by the documentation generator; see docs/generate_datamodel_rst.py.
DOC_REQUIRED_WHEN: dict[str, dict[str, str]] = {
    "Conductance": dict.fromkeys(CONDUCTANCE_REQUIRED, _VEGETATION_PRESENT),
    "LAIParams": {
        **dict.fromkeys(LAI_REQUIRED, _VEGETATION_PRESENT),
        **dict.fromkeys(
            LAI_CALCULATED_ONLY_REQUIRED,
            f"{_VEGETATION_PRESENT} and {_LAI_MODELLED}",
        ),
    },
    "LAIPowerCoefficients": dict.fromkeys(
        LAI_POWER_REQUIRED,
        f"{_VEGETATION_PRESENT} and {_LAI_MODELLED}",
    ),
    "SurfaceProperties": _soil_conditions(_NON_WATER_PRESENT),
    # Shared base models, documented on their own reference pages: the soil
    # conditions match those of the concrete non-water subclasses (gh#2076).
    "NonVegetatedSurfaceProperties": _soil_conditions(_NON_VEGETATED_LAND_PRESENT),
    "VegetatedSurfaceProperties": {
        **_soil_conditions(_VEGETATION_PRESENT),
        **_biogenic_co2_conditions(
            _VEGETATION_PRESENT, _biogenic_respiration_present()
        ),
    },
    "PavedProperties": _soil_conditions(_PAVED_PRESENT),
    "BldgsProperties": {
        **_soil_conditions(_BUILDINGS_PRESENT),
        "bldgh": _BUILDINGS_PRESENT,
        "faibldg": _fai_condition(_BUILDINGS_PRESENT, rsl_applies=True),
    },
    "EvetrProperties": {
        **_soil_conditions(_EVERGREEN_PRESENT),
        **_biogenic_co2_conditions(
            _EVERGREEN_PRESENT,
            _biogenic_respiration_present("evetr", "evergreen trees"),
        ),
        "height_evergreen_tree": _EVERGREEN_PRESENT,
        "fai_evergreen_tree": _fai_condition(_EVERGREEN_PRESENT),
    },
    "DectrProperties": {
        **_soil_conditions(_DECIDUOUS_PRESENT),
        **_biogenic_co2_conditions(
            _DECIDUOUS_PRESENT,
            _biogenic_respiration_present("dectr", "deciduous trees"),
        ),
        "height_deciduous_tree": _DECIDUOUS_PRESENT,
        "fai_deciduous_tree": _fai_condition(_DECIDUOUS_PRESENT),
    },
    "GrassProperties": {
        **_soil_conditions(_GRASS_PRESENT),
        **_biogenic_co2_conditions(
            _GRASS_PRESENT,
            _biogenic_respiration_present("grass", "grass"),
        ),
    },
    "BsoilProperties": _soil_conditions(_BSOIL_PRESENT),
    "ThermalLayers": dict.fromkeys(
        DYOHM_BUILDING_LAYERS_REQUIRED,
        "used as the building layers (``land_cover.bldgs.thermal_layers``) "
        f"and {_DYOHM_BUILDING}",
    ),
    # Roof and wall layers share the base model's field, so the condition is
    # recorded on all three reference pages (gh#2575).
    **{
        model_name: dict.fromkeys(FACET_SOIL_REQUIRED, _FACETS_RESOLVED)
        for model_name in ("BuildingLayer", "RoofLayer", "WallLayer")
    },
    "OHMCoefficients": dict.fromkeys(OHM_COEF_TERMS, _OHM_COEF_CONDITION),
    "SnowParams": dict.fromkeys(SNOW_ACTIVE_REQUIRED_FIELDS, _SNOW_ENABLED),
    "StorageDrainParams": dict.fromkeys(
        DRAINAGE_COEFFICIENTS_REQUIRED, _DRAINAGE_COEF_CONDITION
    ),
    "StebbsProperties": {
        field: _shading_condition(modes)
        for field, modes in STEBBS_SHADING_REQUIRED_MODES.items()
    },
    "WaterDistribution": _water_distribution_conditions(),
    "IrrigationParams": {
        "ie_start": _irrigation_condition("ie_end"),
        "ie_end": _irrigation_condition("ie_start"),
        **dict.fromkeys(IRRIGATION_MODELLED_REQUIRED_FIELDS, _MODELLED_IRRIGATION),
        **dict.fromkeys(
            IRRIGATION_WATER_USE_REQUIRED_FIELDS,
            f"{_MODELLED_IRRIGATION} or {_OBSERVED_WATER_USE}",
        ),
    },
    "CO2Params": {
        **dict.fromkeys(
            CO2_POINT_SOURCE_REQUIRED,
            "``model.physics.emissions`` is a biogenic CO2 method (``11``-``16``, "
            "``21``-``26``, ``31``-``36`` or ``41``-``46``); give ``0`` for a site "
            "without a point source. Methods ``0``-``6`` do not use it",
        ),
        **dict.fromkeys(
            CO2_ONLY_SCALARS,
            f"{_CO2_METHODS} {_HANDOFF_OMISSION_NOTE}",
        ),
        CO2_VEHICLE_ENERGY_SCALAR: (
            f"{_CO2_METHODS} or a statistical heat method (units digit "
            "``4``-``6``, i.e. ``4``-``6``, ``14``-``16``, ``24``-``26``, "
            f"``34``-``36`` or ``44``-``46``) {_HANDOFF_OMISSION_NOTE}"
        ),
        CO2_TRAFFIC_TYPE_SCALAR: (
            "a statistical heat method (units digit ``4``-``6``, i.e. "
            "``4``-``6``, ``14``-``16``, ``24``-``26``, ``34``-``36`` or "
            f"``44``-``46``) {_HANDOFF_OMISSION_NOTE}"
        ),
        **dict.fromkeys(
            HEAT_METABOLISM_SCALARS,
            "``model.physics.emissions`` models anthropogenic heat (any "
            f"method except ``0`` / observed and ``7`` / STEBBS) "
            f"{_HANDOFF_OMISSION_NOTE}",
        ),
    },
    "AnthropogenicEmissions": {
        "startdls": _dls_condition("enddls"),
        "enddls": _dls_condition("startdls"),
    },
    "SiteProperties": {
        **dict.fromkeys(
            ("lat", "lng", "alt", "timezone", "surfacearea", "z"),
            "every site in ``sites[*]`` (no default site values; gh#2856)",
        ),
        "z0m_in": (
            "``model.physics.roughness_length_momentum`` is ``1`` (fixed) or "
            "``model.physics.roughness_sublayer`` is not ``1`` (non-RST; "
            "gh#2856)"
        ),
        "zdm_in": (
            "``model.physics.roughness_length_momentum`` is ``1`` (fixed) or "
            "``model.physics.roughness_sublayer`` is not ``1`` (non-RST; "
            "gh#2856)"
        ),
        "pipecapacity": f"{_NON_WATER_PRESENT} (gh#2856)",
        "runofftowater": (
            f"{_NON_WATER_PRESENT} and open water is present "
            "(``land_cover.water.sfr > 1e-7``; gh#2856)"
        ),
    },
}


def required_when(model_name: str, field_name: str) -> str:
    """Return the condition under which a field must be supplied.

    Parameters
    ----------
    model_name : str
        Name of the Pydantic model class declaring the field.
    field_name : str
        Name of the field.

    Returns
    -------
    str
        A reader-facing condition, or an empty string when the field has no
        recorded requirement condition.
    """
    return DOC_REQUIRED_WHEN.get(model_name, {}).get(field_name, "")
