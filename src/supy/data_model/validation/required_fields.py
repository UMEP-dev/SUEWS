"""Registry of conditionally required configuration fields.

A number of parameters are declared ``Optional[...] = None`` on their Pydantic
model so that a partial configuration still loads and the validation layer can
report what is missing. Whether such a parameter must actually be supplied
depends on the configuration: which surface types have a non-zero fraction, and
which physics options are selected.

When a value is needed stands on its field (``required_when`` and ``read_when``),
and the catalogue rules ask the field. They take from here what to say of a
missing value. The documentation generator takes from here how to describe the
condition to readers, instead of reporting that these parameters have no default
and leaving the reader to guess.

This module contains:

- The ``*_REQUIRED`` tables, which map a field name to a pair: why it is
  required, and the fix that the annotated YAML suggests.
- The ``DYOHM_BUILDING_*`` constants, consumed by the rules that ask for
  thermal layers.
- ``CO2_POINT_SOURCE_REQUIRED``, the CO2 point source demanded whenever the
  emissions method adds it to the CO2 flux.
- ``ANTHROPOGENIC_HEAT_REQUIRED`` and ``ANTHROPOGENIC_TRAFFIC_REQUIRED``, the day
  values, night population density and hourly profiles of the anthropogenic
  emissions, consumed by the rule ``anthropogenic_heat_inputs_present``.
- ``CO2_*``, ``HEAT_METABOLISM_SCALARS`` and ``OHM_COEF_*``, the anthropogenic
  CO2 scalars and land-cover OHM coefficients (gh#2309), described in
  ``DOC_REQUIRED_WHEN``.
- The biogenic CO2 parameters (``BIOGENIC_CO2_*``) and the modelled-LAI power
  coefficients (``LAI_POWER_REQUIRED``) (gh#2309), described in
  ``DOC_REQUIRED_WHEN``.
- The snow and modelled-irrigation tables (``SNOW_*``, ``IRRIGATION_*``),
  mirroring the engine bridge's own requirements (gh#2309), consumed by the
  catalogue rules ``snow_engine_inputs_present`` and
  ``irrigation_engine_inputs_present``.
- The thermal-layer constants (``THERMAL_LAYER_*``, ``EHC_STORAGE_HEAT_METHOD``),
  consumed by the catalogue rule ``ehc_facet_inputs_present``.
- ``FACET_SOIL_REQUIRED``, the messages about a missing soil store capacity of a
  roof or wall (gh#2575), consumed by the same rule.
- ``WATER_DISTRIBUTION_REQUIRED``, the destinations each surface must route
  water to, consumed by ``WaterDistribution.validate_distribution``. A failure
  there raises a validation error when a configuration loads, matching the
  documented requirement. The table stands beside that class, in ``core.hydro``,
  because the land-cover models read it while they are being defined.
- ``DOC_REQUIRED_WHEN``, which maps a model class name to a reader-facing
  description of when each field is required. This is consumed by the
  documentation generator. The texts are written by hand, and
  ``test_documented_conditions.py`` compares the options, choices and surfaces
  that they name with the conditions of the fields;
  the ``AnthropogenicEmissions`` entry mirrors the catalogue rules
  ``output_daylight_timezone`` and ``geographic``, and the
  ``IrrigationParams`` entry mirrors the scheme-gated irrigation window of the
  rule ``irrigation`` (``validation.catalogue.other_rules``).
- ``STEBBS_PARAMETERISED_WALL_BULK_REQUIRED``, the wall bulk-material fields
  the kernel reads whenever ``capacitance`` is ``parameterise`` (gh#2661),
  consumed by the window-to-wall cleanup planner
  (``pipeline.patches.plan_stebbsmethod_wwr_patches``) so the planner never
  proposes clearing a field that the rule ``stebbs_required_parameters`` demands.

Only requirements that a configuration can fail are recorded. A parameter that
carries a default never has to be supplied, so a validator that merely rejects
an explicit null on it is not a requirement on the reader. Every other parameter
is described as optional when it carries a default, and otherwise as having no
default and needing a value.

.. warning::

   The ``message`` and ``fix`` strings are user-facing annotated-YAML output.
   Rewording either changes validation feedback without failing any type check.
   A freeze test guards every pair; update it deliberately when changing this
   public feedback contract.
"""

from __future__ import annotations

from ..core.hydro import WATER_DISTRIBUTION_REQUIRED

# (message, fix) keyed by field name.
RequirementTable = dict[str, tuple[str, str]]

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
    "lai_min": (
        "Minimum LAI is required for active vegetation",
        "Add the leaf area index of the leaf-off season",
    ),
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
    "gdd_base": (
        "The growing degree days that start leaf growth are required",
        "Add the growing degree days at which leaves start to grow (0 for no threshold)",
    ),
    "sdd_base": (
        "The senescence degree days that start leaf off are required",
        "Add the senescence degree days at which leaves start to fall "
        "(0 for no threshold, otherwise negative)",
    ),
}

# The albedo of a vegetated surface follows its LAI between two limits, and its
# conductance is a share of the largest one (update_Veg, SurfaceResistance).
VEGETATION_REQUIRED: RequirementTable = {
    "alb_min": (
        "The lowest albedo is required for active vegetation",
        "Add the lowest albedo the surface has in a year (0 to 1)",
    ),
    "alb_max": (
        "The highest albedo is required for active vegetation",
        "Add the highest albedo the surface has in a year (0 to 1)",
    ),
    "max_conductance": (
        "The maximum surface conductance is required for active vegetation",
        "Add the maximum surface conductance in mm s-1",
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
    "porosity_min_deciduous": (
        "The lowest porosity is required when deciduous vegetation is active",
        "Add the porosity of the trees in full leaf (0.1 to 0.9)",
    ),
    "porosity_max_deciduous": (
        "The highest porosity is required when deciduous vegetation is active",
        "Add the porosity of the trees without leaves (0.1 to 0.9)",
    ),
    "capacity_max_deciduous": (
        "The largest storage capacity is required when deciduous vegetation is active",
        "Add the water the trees hold in full leaf, in mm",
    ),
    "capacity_min_deciduous": (
        "The smallest storage capacity is required when deciduous vegetation is active",
        "Add the water the trees hold without leaves, in mm",
    ),
}

DECIDUOUS_REQUIRED_PROVIDED_FAI: RequirementTable = {
    "fai_deciduous_tree": (
        "Deciduous tree frontal area index is required when deciduous vegetation is active",
        "Add deciduous tree frontal area index",
    ),
}


# Requirements of the catalogue rule dyohm_storage_inputs: the
# building DyOHM storage-heat methods need the building thermal layers.
DYOHM_BUILDING_METHODS: tuple[int, ...] = (6, 8)
DYOHM_BUILDING_LAYERS_REQUIRED: tuple[str, ...] = ("dz", "k", "rho_cp")

# SPARTACUS storage-heat compatibility (gh#1834), checked by the catalogue
# rule option_dependencies. Observed storage heat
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
# discards every CO2 flux for them, so the value has no effect there. The field
# says so; the rule co2_parameters_present asks it (gh#2001).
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
# - the heat metabolism bounds set ``QF_metab``, which is part of QF under the
#   methods with units digit 4-6 and of the traffic CO2 under a CO2 method.
#   Otherwise it only sets the heat of buildings in the EHC output (gh#3369).
#   STEBBS heat never enters ``AnthropogenicEmissions``.
# Omitted or null, each was dropped from the engine YAML and refused only at
# run time. Checked by the rule co2_parameters_present.
CO2_ONLY_SCALARS: tuple[str, ...] = (
    "emission_factor_co2_fuel",
    "fraction_fossil_fuel_heating",
    "fraction_fossil_fuel_non_heating",
    "emission_co2_metabolism_max",
    "emission_co2_metabolism_min",
)
CO2_VEHICLE_ENERGY_SCALAR: str = "emission_factor_energy_vehicle"
CO2_TRAFFIC_TYPE_SCALAR: str = "type_traffic_rate"
HEAT_METABOLISM_SCALARS: tuple[str, ...] = (
    "emission_heat_metabolism_max",
    "emission_heat_metabolism_min",
)

# Values of the anthropogenic emissions that differ between a working day and a
# holiday or by the hour, and the population density. The fields say with which
# methods suews_phys_anthro.f95 reads them. Checked by the rule
# anthropogenic_heat_inputs_present.
DAY_VALUES: tuple[str, ...] = ("working_day", "holiday")
ANTHROPOGENIC_DAY_PROFILES: RequirementTable = {
    "popdensdaytime": (
        "Daytime population density is required when the emissions method uses it",
        "Add the daytime population density in people per hectare",
    ),
    "baset_heating": (
        "Heating base temperature is required when anthropogenic heat is modelled",
        "Add the base temperature for heating degree days in degC",
    ),
    "baset_cooling": (
        "Cooling base temperature is required when the heat method models cooling",
        "Add the base temperature for cooling degree days in degC",
    ),
    "qf_a": (
        "Base heat per person is required when the heat method is J11",
        "Add the base heat flux per unit population density in W m-2 ha",
    ),
    "qf_b": (
        "Cooling coefficient per person is required when the heat method is J11",
        "Add the cooling coefficient per unit population density in W m-2 K-1 ha",
    ),
    "qf_c": (
        "Heating coefficient per person is required when the heat method is J11",
        "Add the heating coefficient per unit population density in W m-2 K-1 ha",
    ),
    "ah_min": (
        "Base heat flux is required when the heat method is L11 or L11_UPDATED",
        "Add the temperature-independent heat flux in W m-2",
    ),
    "ah_slope_heating": (
        "Heating slope is required when the heat method is L11 or L11_UPDATED",
        "Add the increase of heat per degree below baset_heating in W m-2 K-1",
    ),
    "ah_slope_cooling": (
        "Cooling slope is required when the heat method is L11_UPDATED",
        "Add the increase of heat per degree above baset_cooling in W m-2 K-1",
    ),
    "qf0_beu": (
        "Building share of the base heat is required when the run splits heat",
        "Add the fraction of the base heat that comes from buildings (0-1)",
    ),
    "traffic_rate": (
        "Traffic rate is required when traffic is modelled in detail",
        "Add the distance driven per day, on the basis of type_traffic_rate",
    ),
    "emission_factor_co2_vehicle": (
        "Vehicle CO2 emission factor is required when CO2 is modelled",
        "Add the CO2 emitted per distance driven in kg km-1",
    ),
}
_HOURLY_FIX = "Add a number for each of the 24 hours of a working day and a holiday"
ANTHROPOGENIC_HEAT_REQUIRED: RequirementTable = {
    **{
        name: row
        for name, row in ANTHROPOGENIC_DAY_PROFILES.items()
        if name not in {"traffic_rate", "emission_factor_co2_vehicle"}
    },
    "popdensnighttime": (
        "Nighttime population density is required when the emissions method uses it",
        "Add the nighttime population density in people per hectare",
    ),
    "ahprof_24hr": (
        "Hourly heat profile is required when the emissions method uses it",
        _HOURLY_FIX,
    ),
    "popprof_24hr": (
        "Hourly population profile is required when the heat of people is used",
        f"{_HOURLY_FIX}, from 1 (night) to 2 (day)",
    ),
}
ANTHROPOGENIC_TRAFFIC_REQUIRED: RequirementTable = {
    "traffic_rate": ANTHROPOGENIC_DAY_PROFILES["traffic_rate"],
    "emission_factor_co2_vehicle": ANTHROPOGENIC_DAY_PROFILES[
        "emission_factor_co2_vehicle"
    ],
    "profile_traffic_24hr": (
        "Hourly traffic profile is required when traffic is modelled in detail",
        _HOURLY_FIX,
    ),
    "profile_human_activity_24hr": (
        "Hourly activity profile is required when the heat of people is used",
        f"{_HOURLY_FIX}, from 1 (night) to 2 (day)",
    ),
}

# Biogenic CO2 parameters of the vegetated surfaces (gh#2309). The fields say
# with which emissions methods and surface fractions suews_phys_biogenco2.f95
# reads them. Checked by the rule biogenic_co2_inputs_present.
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
# The pair that raises the light response, with defaults, and the plants whose pair
# the general model (3x) takes first.
BIOGENIC_CO2_ENH_FIELDS: tuple[str, ...] = ("alpha_enh_bioco2", "beta_enh_bioco2")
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

# Land-cover OHM coefficients: every season and term of a surface that the
# storage heat method reads (gh#2810). The fields say with which methods.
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
# Snow storage heat reads the ``winter_wet`` OHM coefficients of the snow surface.
SNOW_OHM_SEASON: str = "winter_wet"
SNOW_OHM_COEFFICIENTS: tuple[str, ...] = ("a1", "a2", "a3")

WATER_USE_OBSERVED: int = 1
WATER_USE_MODELLED: int = 0

# Thermal layers. A ``thermal_layers`` array that the scheme reads must hold one
# entry per material layer (``ThermalLayers`` holds five and
# ``vertical_layers.ndepth`` must be 5), because an omitted entry shifts the
# deeper layers up (gh#2309). EHC (5) reads every layer; the DyOHM family (6, 7
# and 8) reads the first; every other method reads the first ``k`` and ``rho_cp``
# when they are given, for the diagnostic surface temperature
# (``suews_update_tsurf_dyohm``). The fields say which method needs which array
# (``core.read_when``).
THERMAL_LAYER_COUNT: int = 5
THERMAL_LAYER_FIELDS: tuple[str, ...] = ("dz", "k", "rho_cp")
EHC_STORAGE_HEAT_METHOD: int = 5

# What to say of a missing roof or wall ``soil_store_capacity`` (gh#2575). Checked
# by the catalogue rule ehc_facet_inputs_present.
FACET_SOIL_REQUIRED: RequirementTable = {
    "soil_store_capacity": (
        "Soil store capacity is required for each roof and wall layer when "
        "EHC resolves the facets",
        "Add the maximum water storage capacity of this layer in kg m-2",
    ),
}

# What SPARTACUS reads of the vertical layers and has no default. The fields say
# when: the albedo and emissivity of roofs and walls and the diameter of the
# buildings only where there are buildings, the vegetation only where there are
# trees. Checked by the rule layer_inputs_present.
FACET_RADIATION_REQUIRED: RequirementTable = {
    "alb": (
        "Albedo is required for each roof and wall layer of a site with buildings",
        "Add the shortwave albedo of this layer (0 to 1)",
    ),
    "emis": (
        "Emissivity is required for each roof and wall layer of a site with buildings",
        "Add the longwave emissivity of this layer (0 to 1)",
    ),
}
LAYER_REQUIRED: RequirementTable = {
    "height": (
        "Layer boundaries are required for SPARTACUS",
        "Add the heights of the layer boundaries in m, from 0 upward (nlayer + 1)",
    ),
    "building_frac": (
        "Building fractions are required for SPARTACUS",
        "Add the building plan area fraction of each layer, 0 where it has none",
    ),
    "building_scale": (
        "Building diameters are required for a site with buildings",
        "Add the building diameter in m of each layer",
    ),
    "veg_frac": (
        "Vegetation fractions are required for a site with trees",
        "Add the vegetation plan area fraction of each layer, 0 where it has none",
    ),
    "veg_scale": (
        "Vegetation scales are required for a site with trees",
        "Add the horizontal vegetation scale in m of each layer",
    ),
    "roofs": (
        "Roof properties are required for each layer",
        "Add one entry per layer to roofs, from the lowest layer upward",
    ),
    "walls": (
        "Wall properties are required for each layer",
        "Add one entry per layer to walls, from the lowest layer upward",
    ),
}
SPARTACUS_VEGETATION_REQUIRED: RequirementTable = {
    "veg_contact_fraction_const": (
        "The contact fraction is required for a site with trees and buildings",
        "Add the fraction of the vegetation edge that touches walls (0 to 1)",
    ),
    "veg_fsd_const": (
        "The variability of the vegetation is required for two vegetation regions",
        "Add the fractional standard deviation of the vegetation extinction",
    ),
}

# Non-water land covers carry an active soil store in the water-balance kernel
# (suews_phys_waterdist.f95 loops over 1..nsurf-1 and excludes WaterSurf).
# Checked by the rule surface_inputs_present (gh#2077, gh#2001).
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
# Values of every land cover, water included, that no default can stand in for:
# they are those of the site. Checked by the rule surface_inputs_present.
FRACTION_REQUIRED: RequirementTable = {
    "sfr": (
        "The area fraction of every surface is required",
        "Add the share of the site that this surface covers, 0 where it has none",
    ),
}
EMISSIVITY_REQUIRED: RequirementTable = {
    "emis": (
        "Emissivity is required for active surfaces",
        "Add the longwave emissivity of this surface, between 0 and 1",
    ),
}
# Vegetation takes its albedo from ``alb_min``, ``alb_max`` and the initial state.
ALBEDO_REQUIRED: RequirementTable = {
    "alb": (
        "Albedo is required for active non-vegetated surfaces",
        "Add the shortwave albedo of this surface, between 0 and 1",
    ),
}
WATER_REQUIRED: RequirementTable = {
    "state_limit": (
        "The depth of water that can be stored is required for open water",
        "Add the depth above which open water runs off, in mm",
    ),
}
# Enforced unconditionally by the rule soil_observation_consistency when
# observed soil moisture is selected.
SOIL_OBSERVED_REQUIRED: tuple[str, ...] = ("soil_field_capacity",)

# Active non-water drainage equations and coefficients enforced by
# the rule ``drainage_coefficients``.
DRAINAGE_REQUIRED_EQUATIONS: tuple[int, ...] = (1, 2, 3)
DRAINAGE_COEFFICIENTS_REQUIRED: tuple[str, ...] = ("drain_coef_1", "drain_coef_2")


def _option(field: str, *names: str) -> str:
    """Name a physics option and the choices that trigger a requirement."""
    choices = " or ".join(f"``{name}``" for name in names)
    return f"``model.physics.{field}`` is {choices}"


_VEGETATION_PRESENT = (
    "a vegetated surface using these parameters is present "
    "(``sfr`` above zero for ``grass``, ``dectr`` or ``evetr``)"
)
_LAI_MODELLED = _option("laimethod", "modelled")
_PROVIDED_FAI = _option("frontal_area_index", "observed")
# rsl_building_frontal_area applies only when the option is set explicitly, and
# VARIABLE is also the default, so the condition says "set explicitly".
_RSL_VARIABLE = (
    "``model.physics.roughness_sublayer`` is set explicitly to ``variable``"
)
_SNOW_ENABLED = _option("snow_use", "enabled")
_FACETS_RESOLVED = (
    _option("storage_heat", "ehc")
    + " and ``model.physics.net_radiation`` selects ``spartacus``, so EHC "
    "resolves the roof and wall facets"
)
_OHM_STORAGE_HEAT = _option(
    "storage_heat", "ohm", "dyohm", "stebbs", "dyohm_building"
)
_MODELLED_IRRIGATION = (
    "modelled irrigation is active (``model.physics.water_use`` is "
    "``modelled`` and at least one weekday in ``irrigation.daywat`` is ``1.0``)"
)
_OBSERVED_WATER_USE = (
    "water use is observed (``model.physics.water_use`` is ``observed``)"
)
_HANDOFF_OMISSION_NOTE = (
    "(explicit null is rejected at load; omission is rejected at "
    "``validate_for_engine()`` / ``to_df_state()`` so older sparse configs "
    "still load)"
)
_OHM_COEF_CONDITION = (
    "used on ``land_cover.<surface>.ohm_coef`` (all four seasons of each "
    "surface with ``sfr`` above zero; ``bldgs`` is not read under "
    "``stebbs``, where STEBBS supplies the building storage heat) with "
    f"{_OHM_STORAGE_HEAT} "
    f"{_HANDOFF_OMISSION_NOTE}, or on ``snow.ohm_coef.winter_wet`` when "
    f"{_SNOW_ENABLED} and {_OHM_STORAGE_HEAT} (rejected at load and "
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
_WATER_PRESENT = _present("water", "open water surfaces")
_SURFACE_PRESENT = (
    "a surface using these parameters is present (``sfr`` above zero for ``paved``, "
    "``bldgs``, ``evetr``, ``dectr``, ``grass``, ``bsoil`` or ``water``)"
)
_NON_VEGETATED_PRESENT = (
    "a surface using these parameters is present (``sfr`` above zero for ``paved``, "
    "``bldgs``, ``bsoil`` or ``water``)"
)
_NON_WATER_PRESENT = (
    "a non-water surface using these parameters is present "
    "(``sfr`` above zero for ``paved``, ``bldgs``, ``evetr``, ``dectr``, "
    "``grass`` or ``bsoil``)"
)
_NON_VEGETATED_LAND_PRESENT = (
    "a non-vegetated land surface using these parameters is present "
    "(``sfr`` above zero for ``paved``, ``bldgs`` or ``bsoil``)"
)
_SOIL_OBSERVED = _option("soil_moisture", "observed")


_SNOW_DISABLED = _option("snow_use", "disabled")
_BUILDINGS_ON_THE_GROUND = (
    "either ``model.physics.storage_heat`` is not ``ehc`` or "
    "``model.physics.net_radiation`` is not ``spartacus`` (together they give the "
    "water of buildings to the roofs and walls)"
)


def _soil_conditions(
    present: str, *, buildings: bool = False, others: bool = True
) -> dict[str, str]:
    """Describe when soil properties must be supplied for a non-water surface.

    *buildings* says whether the page is about ``bldgs``, and *others* whether it
    is about other surfaces: a page may be about both.
    """
    land = {
        "soil_depth": f"{present} and either {_SNOW_DISABLED} or {_SOIL_OBSERVED}",
        "soil_store_capacity": present,
        "saturated_hydraulic_conductivity": f"{present} and {_SNOW_DISABLED}",
    }
    with_ground = {
        "soil_depth": f"{_SOIL_OBSERVED}, or {_SNOW_DISABLED} and "
        f"{_BUILDINGS_ON_THE_GROUND}",
        "soil_store_capacity": f"{_SOIL_OBSERVED}, {_SNOW_ENABLED}, or "
        f"{_BUILDINGS_ON_THE_GROUND}",
        "saturated_hydraulic_conductivity": f"{_SNOW_DISABLED} and "
        f"{_BUILDINGS_ON_THE_GROUND}",
    }
    texts = land
    if buildings:
        texts = {
            field: f"{land[field]}; for ``bldgs`` only when {ground}"
            if others
            else f"{present}, and {ground}"
            for field, ground in with_ground.items()
        }
    return {
        **texts,
        **dict.fromkeys(SOIL_OBSERVED_REQUIRED, f"{present} and {_SOIL_OBSERVED}"),
    }


_LONGWAVE_READ = (
    f"either {_option('net_radiation', 'narp', 'spartacus')} or {_SNOW_ENABLED}"
)
_WITH_BUILDINGS = (
    "; at a site with buildings also without a paved surface, because the ground "
    "between them counts as paved"
)
_BUILT_SITE = "; at a site with buildings that of {} in any case"


def _emissivity_condition(present: str, in_any_case: str = "") -> dict[str, str]:
    """Describe when the emissivity of a surface must be supplied.

    *in_any_case* names the surfaces that need it at every site with buildings.
    """
    built = _BUILT_SITE.format(in_any_case) if in_any_case else ""
    return {"emis": f"{present} and {_LONGWAVE_READ}{built}"}


# The area fractions decide which of the other values of a surface are needed.
_EVERY_RUN = dict.fromkeys(FRACTION_REQUIRED, "the model is run")


def _biogenic_methods(*names: str) -> str:
    """Name the biogenic CO2 methods that trigger a requirement."""
    choices = [f"``{name}``" for name in names]
    listed = " or ".join((", ".join(choices[:-1]), choices[-1]))
    return f"``model.physics.emissions`` has ``co2.biogenic`` set to {listed}"


_CO2_METHODS = _biogenic_methods(
    "rectangular", "bellucco_local", "bellucco_general", "conductance"
)
_DETAILED_EMISSIONS = "``co2.anthropogenic`` set to ``detailed``"
_MODELLED_HEAT = (
    "``model.physics.emissions`` models anthropogenic heat (any "
    "method except ``observed`` and ``stebbs``)"
)
_METABOLIC_HEAT = (
    f"{_MODELLED_HEAT} and {_option('storage_heat', 'ehc')}, or "
    "``model.physics.emissions`` has ``co2.anthropogenic`` set to ``detailed`` or "
    "``qf_linked``"
)


def _heat_methods(*names: str) -> str:
    """Name the heat methods that trigger a requirement."""
    listed = " or ".join(f"``{name}``" for name in names)
    return f"``model.physics.emissions`` takes its heat from {listed}"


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
    hyperbola = _biogenic_methods("rectangular", "bellucco_local", "bellucco_general")
    curved = _biogenic_methods("bellucco_local", "bellucco_general")
    return {
        "alpha_bio_co2": f"{present} and {hyperbola}",
        "beta_bio_co2": f"{present} and {_CO2_METHODS}",
        "theta_bio_co2": f"{present} and {curved}",
        "resp_a": f"{respiration_present} and {_CO2_METHODS}",
        "resp_b": f"{respiration_present} and {_CO2_METHODS}",
    }


# Mirrors two catalogue rules: output_daylight_timezone rejects a daylight
# output clock unless both ends of the DLS window are supplied, and geographic
# rejects a window with only one end.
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


_STEBBS_ON = "STEBBS is on (``model.physics.stebbs.enabled: true``)"
_HAS_WALLS = "``ratio_window_to_wall`` is below 1"
_PARAMETERISED = _option("stebbs.capacitance", "parameterise")
_ENVELOPE_AREA = (
    f"{_STEBBS_ON}; also, without SPARTACUS, at a site where EHC storage heat takes "
    "the walls and the roof from ``envelope``"
)


def _shading_condition(modes: tuple[int, ...]) -> str:
    """Describe the internal shading modes that need a field."""
    choices = " or ".join(f"``{mode}``" for mode in modes)
    return f"{_STEBBS_ON} and ``internal_shading`` is {choices}"


def _with_power(power: str) -> str:
    """Describe an input that is needed only where a system has power."""
    return f"{_STEBBS_ON} and ``{power}`` is above 0"


def _setpoint_condition(power: str) -> str:
    """Describe when a fixed heating or cooling setpoint must be supplied."""
    option = _option("stebbs.setpoint", "constant", "dependent")
    return f"{_with_power(power)}, and {option}"


def _materials(*elements: str) -> tuple[str, ...]:
    """Name the four material values of each of the building *elements*."""
    return tuple(
        f"{quantity}_{element}"
        for element in elements
        for quantity in (
            "thickness",
            "conductivity",
            "density",
            "specific_heat_capacity",
        )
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


_SPARTACUS_ON = "``model.physics.net_radiation`` selects ``spartacus``"
_TREES_PRESENT = (
    "trees are present (``land_cover.evetr.sfr`` or ``land_cover.dectr.sfr`` "
    "above zero)"
)
_FACETS_READ = (
    f"{_SPARTACUS_ON} and either {_BUILDINGS_PRESENT} or "
    f"{_option('storage_heat', 'ehc')}"
)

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
    "SurfaceProperties": {
        **_EVERY_RUN,
        **_emissivity_condition(_SURFACE_PRESENT, "``bldgs`` and ``paved``"),
        **_soil_conditions(_NON_WATER_PRESENT, buildings=True),
    },
    # Shared base models, documented on their own reference pages: the soil
    # conditions match those of the concrete non-water subclasses (gh#2076).
    "NonVegetatedSurfaceProperties": {
        **_EVERY_RUN,
        **_emissivity_condition(_NON_VEGETATED_PRESENT, "``bldgs`` and ``paved``"),
        "alb": _NON_VEGETATED_PRESENT + _BUILT_SITE.format("``paved``"),
        **_soil_conditions(_NON_VEGETATED_LAND_PRESENT, buildings=True),
    },
    "VegetatedSurfaceProperties": {
        **_EVERY_RUN,
        **_emissivity_condition(_VEGETATION_PRESENT),
        **_soil_conditions(_VEGETATION_PRESENT),
        **dict.fromkeys(VEGETATION_REQUIRED, _VEGETATION_PRESENT),
        **_biogenic_co2_conditions(
            _VEGETATION_PRESENT, _biogenic_respiration_present()
        ),
    },
    "PavedProperties": {
        **_EVERY_RUN,
        **_soil_conditions(_PAVED_PRESENT),
        "emis": f"{_PAVED_PRESENT} and {_LONGWAVE_READ}{_WITH_BUILDINGS}",
        "alb": f"{_PAVED_PRESENT}{_WITH_BUILDINGS}",
    },
    "BldgsProperties": {
        **_EVERY_RUN,
        **dict.fromkeys(("emis", "alb"), _BUILDINGS_PRESENT),
        **_soil_conditions(_BUILDINGS_PRESENT, buildings=True, others=False),
        "bldgh": _BUILDINGS_PRESENT,
        "faibldg": _fai_condition(_BUILDINGS_PRESENT, rsl_applies=True),
    },
    "EvetrProperties": {
        **_EVERY_RUN,
        **_emissivity_condition(_EVERGREEN_PRESENT),
        **_soil_conditions(_EVERGREEN_PRESENT),
        **dict.fromkeys(VEGETATION_REQUIRED, _EVERGREEN_PRESENT),
        **_biogenic_co2_conditions(
            _EVERGREEN_PRESENT,
            _biogenic_respiration_present("evetr", "evergreen trees"),
        ),
        "height_evergreen_tree": _EVERGREEN_PRESENT,
        "fai_evergreen_tree": _fai_condition(_EVERGREEN_PRESENT),
    },
    "DectrProperties": {
        **_EVERY_RUN,
        **_emissivity_condition(_DECIDUOUS_PRESENT),
        **_soil_conditions(_DECIDUOUS_PRESENT),
        **dict.fromkeys(VEGETATION_REQUIRED, _DECIDUOUS_PRESENT),
        **_biogenic_co2_conditions(
            _DECIDUOUS_PRESENT,
            _biogenic_respiration_present("dectr", "deciduous trees"),
        ),
        **dict.fromkeys(DECIDUOUS_REQUIRED, _DECIDUOUS_PRESENT),
        "fai_deciduous_tree": _fai_condition(_DECIDUOUS_PRESENT),
    },
    "GrassProperties": {
        **_EVERY_RUN,
        **_emissivity_condition(_GRASS_PRESENT),
        **_soil_conditions(_GRASS_PRESENT),
        **dict.fromkeys(VEGETATION_REQUIRED, _GRASS_PRESENT),
        **_biogenic_co2_conditions(
            _GRASS_PRESENT,
            _biogenic_respiration_present("grass", "grass"),
        ),
    },
    "BsoilProperties": {
        **_EVERY_RUN,
        **_soil_conditions(_BSOIL_PRESENT),
        **_emissivity_condition(_BSOIL_PRESENT),
        "alb": _BSOIL_PRESENT,
    },
    "WaterProperties": {
        **_EVERY_RUN,
        **_emissivity_condition(_WATER_PRESENT),
        "alb": _WATER_PRESENT,
        "state_limit": _WATER_PRESENT,
    },
    "ThermalLayers": dict.fromkeys(
        DYOHM_BUILDING_LAYERS_REQUIRED,
        "``model.physics.storage_heat`` reads the layers of the land-cover "
        "surface: ``ehc`` and ``dyohm`` read those of every surface, "
        "``dyohm_building`` those of ``bldgs`` only and ``stebbs`` those of every "
        "surface except ``bldgs``; for a roof or wall layer, when "
        f"{_FACETS_RESOLVED}",
    ),
    # Roof and wall layers share the base model's field, so the condition is
    # recorded on all three reference pages (gh#2575).
    **{
        model_name: {
            **dict.fromkeys(
                FACET_RADIATION_REQUIRED, f"{_SPARTACUS_ON} and {_BUILDINGS_PRESENT}"
            ),
            **dict.fromkeys(FACET_SOIL_REQUIRED, _FACETS_RESOLVED),
        }
        for model_name in ("BuildingLayer", "RoofLayer", "WallLayer")
    },
    "VerticalLayers": {
        "height": _SPARTACUS_ON,
        "building_frac": _SPARTACUS_ON,
        "building_scale": f"{_SPARTACUS_ON} and {_BUILDINGS_PRESENT}",
        "veg_frac": f"{_SPARTACUS_ON} and {_TREES_PRESENT}",
        "veg_scale": f"{_SPARTACUS_ON} and {_TREES_PRESENT}",
        "roofs": _FACETS_READ,
        "walls": _FACETS_READ,
    },
    "SPARTACUSParams": {
        "veg_contact_fraction_const": (
            f"{_SPARTACUS_ON}, {_TREES_PRESENT} and {_BUILDINGS_PRESENT}"
        ),
        "veg_fsd_const": (
            f"{_SPARTACUS_ON}, {_TREES_PRESENT} and their vegetation has two regions: "
            "``n_vegetation_region_urban`` is ``2`` where "
            f"{_BUILDINGS_PRESENT}, ``n_vegetation_region_forest`` is ``2`` elsewhere"
        ),
    },
    "OHMCoefficients": dict.fromkeys(OHM_COEF_TERMS, _OHM_COEF_CONDITION),
    "SnowParams": dict.fromkeys(SNOW_ACTIVE_REQUIRED_FIELDS, _SNOW_ENABLED),
    "StorageDrainParams": dict.fromkeys(
        DRAINAGE_COEFFICIENTS_REQUIRED, _DRAINAGE_COEF_CONDITION
    ),
    "ArchetypeProperties": {
        **dict.fromkeys(
            (
                "occupants",
                "archetype_height",
                "ratio_internal_mass_volume",
                "area_internal_mass",
                "ratio_window_to_wall",
                *_materials("roof", "ground_floor"),
                "emissivity_roof_external",
                "absorptivity_roof_external",
                "density_internal_mass",
                "specific_heat_capacity_internal_mass",
                "max_power_heating_system_air",
                "volume_hot_water_tank",
                "max_power_heating_system_water",
            ),
            _STEBBS_ON,
        ),
        **dict.fromkeys(("area_footprint", "area_wall_external"), _ENVELOPE_AREA),
        **dict.fromkeys(
            (
                "conductivity_wall",
                "emissivity_wall_external",
                "absorptivity_wall_external",
            ),
            f"{_STEBBS_ON} and {_HAS_WALLS}",
        ),
        **dict.fromkeys(
            STEBBS_PARAMETERISED_WALL_BULK_REQUIRED,
            f"{_STEBBS_ON} and either {_HAS_WALLS} or {_PARAMETERISED}",
        ),
        **dict.fromkeys(
            _materials("wall_outer", "roof_outer"),
            f"{_STEBBS_ON} and {_PARAMETERISED}",
        ),
        **dict.fromkeys(
            (
                *_materials("window"),
                "emissivity_window_external",
                "absorptivity_window_external",
                "transmissivity_window_external",
            ),
            f"{_STEBBS_ON} and ``ratio_window_to_wall`` is above 0",
        ),
        "setpoint_temperature_heating_air": _setpoint_condition(
            "max_power_heating_system_air"
        ),
        "setpoint_temperature_cooling_air": _setpoint_condition(
            "stebbs.max_power_cooling_system_air"
        ),
    },
    "StebbsProperties": {
        **dict.fromkeys(
            (
                "thermal_conductivity_ground",
                "max_power_cooling_system_air",
                "rate_ventilation",
                "power_density_lighting",
                "setpoint_temperature_heating_water",
                "rate_flow_hot_water",
                "volume_hot_water",
                "surface_area_hot_water",
                "surface_area_hot_water_tank",
                *(
                    f"{quantity}_hot_water_{part}_wall"
                    for part in ("tank", "vessel")
                    for quantity in (
                        "thickness",
                        "conductivity",
                        "density",
                        "specific_heat_capacity",
                        "emissivity",
                    )
                ),
            ),
            _STEBBS_ON,
        ),
        "efficiency_heating_system_air": _with_power(
            "building_archetype.max_power_heating_system_air"
        ),
        "efficiency_cooling_system_air": _with_power("max_power_cooling_system_air"),
        "efficiency_heating_system_water": _with_power(
            "building_archetype.max_power_heating_system_water"
        ),
        "reduction_factor_shading": _shading_condition((1, 2)),
        "temperature_threshold_shading": _shading_condition((2,)),
        "radiation_threshold_shading": _shading_condition((2,)),
    },
    "WaterDistribution": _water_distribution_conditions(),
    "IrrigationParams": {
        "ie_start": _irrigation_condition("ie_end"),
        "ie_end": _irrigation_condition("ie_start"),
        "h_maintain": _MODELLED_IRRIGATION,
        "internalwateruse_h": f"{_MODELLED_IRRIGATION} or {_OBSERVED_WATER_USE}",
    },
    "CO2Params": {
        **dict.fromkeys(
            CO2_POINT_SOURCE_REQUIRED,
            f"{_CO2_METHODS}; give ``0`` for a site without a point source. It is "
            "not used without a biogenic method",
        ),
        **dict.fromkeys(
            CO2_ONLY_SCALARS,
            f"{_CO2_METHODS} {_HANDOFF_OMISSION_NOTE}",
        ),
        CO2_VEHICLE_ENERGY_SCALAR: (
            f"{_CO2_METHODS}, or {_DETAILED_EMISSIONS} {_HANDOFF_OMISSION_NOTE}"
        ),
        CO2_TRAFFIC_TYPE_SCALAR: (
            f"``model.physics.emissions`` has {_DETAILED_EMISSIONS} "
            f"{_HANDOFF_OMISSION_NOTE}"
        ),
        **dict.fromkeys(
            HEAT_METABOLISM_SCALARS,
            f"{_METABOLIC_HEAT} {_HANDOFF_OMISSION_NOTE}",
        ),
        **dict.fromkeys(
            ("traffic_rate", "profile_traffic_24hr"),
            f"``model.physics.emissions`` has {_DETAILED_EMISSIONS}",
        ),
        "emission_factor_co2_vehicle": _CO2_METHODS,
        "profile_human_activity_24hr": _METABOLIC_HEAT,
    },
    "DayProfile": dict.fromkeys(
        DAY_VALUES, "the parameter that is given by day is required"
    ),
    "AnthropogenicHeat": {
        "baset_heating": _MODELLED_HEAT,
        "baset_cooling": _heat_methods("J11", "L11_UPDATED"),
        **dict.fromkeys(("qf_a", "qf_b", "qf_c"), _heat_methods("J11")),
        **dict.fromkeys(
            ("ah_min", "ah_slope_heating"), _heat_methods("L11", "L11_UPDATED")
        ),
        "ah_slope_cooling": _heat_methods("L11_UPDATED"),
        **dict.fromkeys(
            ("popdensdaytime", "popdensnighttime"),
            f"{_METABOLIC_HEAT}, or takes its heat from ``J11``",
        ),
        "popprof_24hr": _METABOLIC_HEAT,
        "ahprof_24hr": (
            "``model.physics.emissions`` is not ``observed``, ``stebbs`` or a method "
            f"with {_DETAILED_EMISSIONS}, or {_CO2_METHODS}"
        ),
        "qf0_beu": (
            f"{_option('storage_heat', 'ehc')} and ``model.physics.emissions`` is "
            "not ``stebbs``, or ``model.physics.emissions`` has "
            "``co2.anthropogenic`` set to ``detailed`` or ``qf_linked``"
        ),
    },
    "AnthropogenicEmissions": {
        "startdls": _dls_condition("enddls"),
        "enddls": _dls_condition("startdls"),
    },
    "SiteProperties": {
        **dict.fromkeys(
            ("lat", "lng", "alt", "timezone", "surfacearea", "z"),
            "every site in ``sites[*]`` (no default site values)",
        ),
        "z0m_in": (
            "``model.physics.roughness_length_momentum`` is ``fixed`` or "
            "``model.physics.roughness_sublayer`` is not ``HF08``"
        ),
        "zdm_in": (
            "``model.physics.roughness_length_momentum`` is ``fixed`` or "
            "``model.physics.roughness_sublayer`` is not ``HF08``"
        ),
        "pipecapacity": _NON_WATER_PRESENT,
        "runofftowater": (
            f"{_NON_WATER_PRESENT} and open water is present "
            "(``land_cover.water.sfr > 1e-7``)"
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
