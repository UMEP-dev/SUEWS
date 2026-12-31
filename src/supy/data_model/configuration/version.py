"""
SUEWS YAML Configuration Schema Version Management.

This module defines the configuration schema versioning for SUEWS YAML files.
Schema versions track structural changes to the configuration format, NOT
the SUEWS model version.

Schema Version Policy:
- Major version (1.0 -> 2.0): Breaking changes requiring migration
- Minor version (1.0 -> 1.1): Backward compatible additions
- Schema versions are independent of SUEWS release versions
"""

from functools import lru_cache
from typing import Optional
import warnings

# Current supported schema version (aligned with SUEWS CalVer: YYYY.MM).
#
# During a release cycle we carry a PEP 440 `.devN` suffix and only
# drop it in the release PR itself; see `.claude/rules/python/
# schema-versioning.md` (Dev-label convention). Every structural PR
# between releases bumps the dev counter instead of consuming a new
# CalVer label. The 2026.5 cycle (dev1..dev14) was collapsed to the
# plain `2026.5` label in the 2026.6.5 release PR.
CURRENT_SCHEMA_VERSION = "2026.6.dev40"

# Schema version history and descriptions.
#
# Retrospectively populated (gh#1304) after auditing structural changes to
# `src/supy/data_model/` between each formal supy release. Prior to that
# audit, `CURRENT_SCHEMA_VERSION` remained at "2025.12" through several
# breaking changes; the lineage below anchors each YAML shape to the release
# that shipped it, so the YAML-upgrade dispatcher can reason about real
# schema identities rather than synthetic labels.
SCHEMA_VERSIONS: dict[str, str] = {
    "2025.10": (
        "2025.10.15 release shape, the first formal YAML schema (pre-#879 "
        "STEBBS layout: the Wall* construction properties, Wallx1 among "
        "them, each describe walls and roof together and there are no "
        "Roof* fields; DHWVesselEmissivity, standalone "
        "appliance/occupant fields, explicit "
        "initial-state and runtime-state slots). Added retrospectively "
        "(gh#2733) so that each lineage label names exactly one shape; the "
        "release itself carried CURRENT_SCHEMA_VERSION 0.1."
    ),
    "2025.11": (
        "2025.11.20 release shape: the 2025.10 shape with 26 fields added "
        "and none removed, RoughnessMethod split into HeatRoughnessMethod "
        "and MomentumRoughnessMethod, the Wall* construction properties "
        "narrowed to walls with new Roof* fields for the roof, some bounds "
        "tightened and some defaults changed. No field moved or was "
        "removed, so the 2025.11 migration routes also serve 2025.10, but "
        "a 2025.10 file can hold values 2025.11 refuses, and those routes "
        "carry a 2025.10 Wall* value to the walls only, leaving the roof "
        "at its default (gh#2742; the two initial surface temperatures "
        "are dropped as runtime state). Renamed from 2025.12 (gh#2825) so "
        "that each formal release carries its own unshared YYYY.M lineage "
        "label without colliding with the historical 2025.12 file label "
        "written by 2026.1.28 and 2026.4.3; the 2025.11.20 release itself "
        "carried CURRENT_SCHEMA_VERSION 0.1."
    ),
    "2026.1": (
        "2026.1.28 release shape: #879 STEBBS clean-up landed "
        "(Wallx1/Roofx1 -> WallOuterCapFrac/RoofOuterCapFrac, "
        "IndoorAirStartTemperature/OutdoorAirStartTemperature -> "
        "InitialIndoorTemperature/InitialOutdoorTemperature, drop of "
        "DHWVesselEmissivity and the runtime-state temperature/view-factor "
        "fields), STEBBS hourly profiles added for setpoints/appliance/"
        "occupants/hot water (#1038), DeepSoilTemperature and volume bounds "
        "present."
    ),
    "2026.4": (
        "2026.4.3 release shape: DeepSoilTemperature renamed to "
        "AnnualMeanAirTemperature (#1240), MinimumVolumeOfDHWinUse / "
        "MaximumVolumeOfDHWinUse removed (#1242), STEBBS "
        "HeatingSetpointTemperature / CoolingSetpointTemperature split into "
        "scalar + *Profile siblings gated on model.physics.setpointmethod "
        "(#1261), daylight-control and lighting/metabolism fields added."
    ),
    "2026.5": (
        "Released schema for 2026.6.5 (collapsed from the 2026.5.dev1.."
        "dev14 cycle). Union of the #1256 naming convention sweep plus the "
        "STEBBS, forcing/output and physics-selector restructures landed "
        "between the 2026.4.3 and 2026.6.5 releases:\n"
        "  * #1256 Category 1: 59 fused compound field names in ModelPhysics, "
        "SurfaceProperties, LAIParams, the vegetated-surface classes and "
        "SnowParams rewritten to snake_case (netradiationmethod -> "
        "net_radiation_method, soildepth -> soil_depth, baset -> "
        "base_temperature, crwmax -> water_holding_capacity_max).\n"
        "  * #1327 Category 5: eight STEBBS ArchetypeProperties `ext` fields "
        "spelt out to `External`.\n"
        "  * #1321 Categories 2+3: 15 ModelPhysics fields stripped of the "
        "redundant `_method` / `_model` suffix and de-abbreviated "
        "(net_radiation, storage_heat, emissions, stability, water_use, "
        "roughness_sublayer, frontal_area_index, surface_conductance, ...).\n"
        "  * #1334 + follow-through (#1337): the full STEBBS + Snow YAML "
        "surface converted to snake_case (124 renames; retires the STEBBS "
        "PascalCase exception) and the hot-water subsystem unified under a "
        "single hot_water_* prefix (dhw_* dropped).\n"
        "  * #972: accept-only widening for nested physics sub-options "
        "(family-tagged shapes); canonical YAML still dumps flat.\n"
        "  * #1333: site-level completeness validator now raises (was warn) "
        "when an active surface omits physics-required phenology / "
        "conductance / morphology inputs.\n"
        "  * Naming-convention Rule 2 (#1395 and gh#1392 / gh#1394): "
        "ArchetypeProperties and StebbsProperties reordered "
        "quantity-first (thickness_wall_outer, emissivity_wall_external, ...), "
        "the archetype_* namespace prefix introduced, building_type dropped "
        "(logged), and the layer qualifier `external` -> `outer` for "
        "bulk-material rows.\n"
        "  * #1372: model.control restructured -- forcing_file -> "
        "forcing.file and output_file -> output (inner path -> dir, legacy "
        "string form dropped); forcing-file header columns are now read and "
        "per-land-cover lai_<surface> / wuh_<surface> extras accepted "
        "(#1420 adapter follow-up; laimethod=0 observed LAI no longer "
        "clipped to LAImin/LAImax).\n"
        "  * gh#1452 (Column D, Reading STEBBS review): qualifier-first "
        "powers / setpoints (max_power_heating_system_air, "
        "setpoint_temperature_heating_air, ...) and the four compound-noun "
        "stragglers reordered.\n"
        "  * gh#1456: the flat STEBBS-scoped physics switches folded under a "
        "nested model.physics.stebbs object (master toggle -> "
        "enabled + parameters; capacitance / setpoint / same_albedo_* / "
        "same_emissivity_* moved at their leaf names).\n"
        "  * gh#1495: model.physics.frontal_area_index reduced to the "
        "canonical observed/modelled pair; the provided / use_provided / "
        "simple_scheme string aliases retired.\n"
        "Full rename history lives in "
        "src/supy/data_model/core/field_names.tsv (queried via "
        "src/supy/data_model/core/field_names.py); the (2026.4 -> 2026.5) "
        "migration in src/supy/util/converter/yaml_upgrade.py::_HANDLERS "
        "applies the whole union in order."
    ),
    "2026.6.dev1": (
        "Development schema for the SPARTACUS direct/diffuse benchmark work: "
        "adds the model.physics.kdown_split_method selector with "
        "model.physics.kdown_split_method.constant.sw_dn_direct_frac for "
        "constant splits, forest-column SPARTACUS stream and vegetation-region "
        "controls, and the optional vertical_layers.veg_ext extinction override. "
        "Existing 2026.5 YAMLs remain compatible through a no-op migration "
        "because all new inputs have defaults and legacy "
        "sites[*].properties.spartacus.sw_dn_direct_frac input remains "
        "accepted at parse time and is copied into the model-owned value."
    ),
    "2026.6.dev2": (
        "Development schema adding storage_heat=dyohm_building "
        "(StorageHeatMethod=8): DyOHM determines building storage heat flux "
        "only, ordinary OHM remains active for other land-cover surfaces, and "
        "the DyOHM surface-temperature feedback to radiation stays disabled "
        "for this method. Existing 2026.6.dev1 YAMLs remain compatible through "
        "a no-op migration because the new selector is opt-in."
    ),
    "2026.6.dev3": (
        "Development schema completing the CO2Params naming-convention sweep "
        "(#1688): fourteen fused or unit-bearing anthropogenic-emissions keys "
        "renamed to quantity-first or category-prefixed identifiers. Existing "
        "2026.6.dev2 YAMLs remain compatible through an explicit rename "
        "migration; legacy df_state column names are unchanged."
    ),
    "2026.6.dev4": (
        "Development schema adding STEBBS internal_shading, "
        "reduction_factor_shading, temperature_threshold_shading, "
        "radiation_threshold_shading, destination_waste_heat and "
        "fraction_convective_heating inputs. Defaults disable shading, retain "
        "space-heating waste heat indoors and deliver all useful heating to "
        "indoor air. Existing 2026.6.dev3 YAMLs remain compatible through "
        "a no-op content migration that preserves explicit settings."
    ),
    "2026.6.dev5": (
        "Development schema renaming the model.physics.kdown_split_method "
        "text selector from epw to perez (#1832). The migration rewrites "
        "bare and RefValue-wrapped selectors while preserving reference "
        "metadata. Numeric option 3 and its default calculation are unchanged. "
        "The optional reindl selector (option 4) adds no required inputs."
    ),
    "2026.6.dev6": (
        "Development schema adding model.control.output.include_provisional "
        "(#1974), default false: output groups the output contract marks "
        "provisional (BEERS, EHC, NHood, SPARTACUS, STEBBS) are saved only "
        "when it is true. Existing 2026.6.dev5 YAMLs remain compatible "
        "through a no-op content migration; a YAML naming a provisional "
        "group still loads, with a warning, and needs the new setting to "
        "save that group."
    ),
    "2026.6.dev7": (
        "Development schema requiring "
        "anthropogenic_emissions.co2.emission_co2_point_source in a YAML "
        "whose model.physics.emissions is a biogenic CO2 method (11-16, "
        "21-26, 31-36, 41-46), the methods whose CO2 flux includes it "
        "(#2001). A missing value used to reach the model as 0. The "
        "(2026.6.dev6 -> 2026.6.dev7) migration writes that 0.0 explicitly "
        "wherever the point source is absent or null, so upgraded YAMLs run "
        "unchanged."
    ),
    "2026.6.dev8": (
        "Development schema rejecting a null initial_states.snowalb (#2001). "
        "suews validate --science-fixes apply used to write snowalb: null for "
        "a snow-free start, which reached the model as 0; the field now needs "
        "a number. The (2026.6.dev7 -> 2026.6.dev8) migration drops a null "
        "snowalb, so an upgraded YAML takes the default 0.5; a value the user "
        "gave is kept. Null vegetation sdd_id and water flowchange receive "
        "their former effective 0.0 explicitly."
    ),
    "2026.6.dev9": (
        "Observed soil-water configuration (#1422): soil_moisture source selector, "
        "explicit whole-store layer bounds in metres, optional SI density and "
        "surface field capacity; retire sensor saturation capacity. Active legacy "
        "observations require confirmed bounds and a completed forcing manifest."
    ),
    "2026.6.dev10": (
        "Surface water storage (#2018). The model reads the current capacity "
        "from store_cap and uses store_max when the capacity is omitted. "
        "Upgrading preserves both explicit values and their references."
    ),
    "2026.6.dev11": (
        "Development schema requiring soil_depth, soil_store_capacity and "
        "saturated_hydraulic_conductivity on every active (sfr > 0) non-water "
        "surface loaded from YAML or a dict (#2077, #2001, #2002). Omitting "
        "any of them used to reach the kernel as 0.0 via the Rust bridge. "
        "The (2026.6.dev10 -> 2026.6.dev11) migration requires the user to "
        "supply soil_depth (reporting each affected site and surface) when it "
        "is missing or null on an active surface with positive "
        "soil_store_capacity, preserves supplied values and inactive/water "
        "surfaces unchanged, and writes explicit 0.0 for other missing or null "
        "active soil parameters (preserving reference metadata)."
    ),
    "2026.6.dev12": (
        "Within-grid water routing (#2086, #2117). An explicit numeric zero "
        "in an unused destination is removed during migration. On paved and "
        "building surfaces it could previously override the supplied runoff "
        "fraction, changing the simulated runoff and water balance."
    ),
    "2026.6.dev13": (
        "Radiation memory is internal to cold starts (#2003). Fresh-run "
        "qn_surfs and dqndt_surf inputs are rejected; legacy seven-zero "
        "placeholders are removed with an explicit migration message. "
        "Nonzero legacy values require an explicit choice of cold start "
        "or complete checkpoint continuation. Numerical seeds are unchanged."
    ),
    "2026.6.dev14": (
        "Remaining continuation-only initial_states fields are internal to "
        "cold starts (#2003). Fresh-run evetr/dectr/grass.wu, dt_since_start, "
        "tair_av, tstep_prev, l_mod, ustar, ra_h, rb, and rs inputs are "
        "rejected; legacy cold-start placeholders are removed with an "
        "explicit migration message. Non-placeholder values require an "
        "explicit choice of cold start or complete checkpoint continuation. "
        "Numerical seeds and checkpoint payloads are unchanged."
    ),
    "2026.6.dev15": (
        "Require finite drain_coef_1 and drain_coef_2 for active non-water "
        "surfaces selecting drain_eq 1, 2 or 3 (#2101). Explicit zero remains "
        "accepted. Diagnose missing active drainage blocks and fractional "
        "native/mutable selectors without assigning new equation semantics. "
        "Migration preserves supplied values and refuses to invent missing "
        "blocks or coefficients; inactive surfaces and water are unchanged."
    ),
    "2026.6.dev16": (
        "Initial vegetation senescence degree days (sdd_id) must be finite for "
        "evergreen trees, deciduous trees and grass (#2001). Omission defaults "
        "to zero. Migration preserves signed finite values and references and "
        "reports each invalid site and vegetation type."
    ),
    "2026.6.dev17": (
        "Day-of-year fields for irrigation (ie_start, ie_end) and daylight "
        "saving time (startdls, enddls) require whole integers in 1..366 or "
        "null/omission to disable (#2101, #2001, #2002). The "
        "(2026.6.dev16 -> 2026.6.dev17) migration normalises exact "
        "whole-number floats (e.g. 86.0 -> 86), preserves null and disabled "
        "ref-only/empty mappings, and rejects fractional, boolean, non-finite "
        "or out-of-range values rather than truncating or zeroing them."
    ),
    "2026.6.dev18": (
        "Default storage_heat=5 (EHC) to implicit surface coupling (#2108). "
        "Adds optional model.physics controls ehc_surface_coupling (default "
        "implicit), control_ehc_stability (default off), "
        "control_ehc_initial_profile (default true), "
        "resistance_ehc_indoor_roof (default 0.10 m2 K W-1), and "
        "resistance_ehc_indoor_wall (default 0.13 m2 K W-1). Existing EHC "
        "YAMLs that omit ehc_surface_coupling now use implicit coupling; set "
        "ehc_surface_coupling: explicit to retain legacy explicit coupling."
    ),
    "2026.6.dev19": (
        "Align irrigation WeeklyProfile (daywat, daywatper) weekday slots with "
        "the Sunday-first calendar convention used by legacy SUEWS_Irrigation.txt "
        "tables, df_state arrays (0=sunday .. 6=saturday), and the Fortran kernel "
        "(#2049, #2324). Existing YAML files remain structurally valid and "
        "migration leaves weekday keys unchanged, logging an advisory when a "
        "site defines an asymmetric irrigation weekday schedule so users who "
        "converted from legacy tables under an earlier schema can verify their "
        "weekday assignments."
    ),
    "2026.6.dev20": (
        "Align Python TenMinuteProfile (HeatingSetpointProfile, "
        "CoolingSetpointProfile) and Rust apply_day_profile_overrides key "
        "validation for 10-minute STEBBS profiles (#2342). Step keys in "
        "working_day and holiday accept canonical strings '1'..'144', "
        "zero-padded ASCII-digit strings, and plain integers 1..144, "
        "normalising to canonical '1'..'144' strings while strictly rejecting "
        "malformed keys and canonical collisions. The (2026.6.dev19 -> "
        "2026.6.dev20) migration normalises valid non-canonical 10-minute "
        "profile keys and rejects malformed or colliding keys explicitly."
    ),
    "2026.6.dev21": (
        "Unify required physics options in core.model, enforce blocking "
        "Phase B validation for half-specified daylight saving (startdls/"
        "enddls), and apply the shared three-band land-cover surface fraction "
        "sum kernel across Phase B, Phase C, SUEWSConfig.validate_for_engine(), "
        "and SUEWSSimulation.run() (#2347). Sums within 1e-6 pass, drift "
        "between 1e-6 and 1e-4 is auto-normalisable under --science-fixes "
        "apply (or reported as a warning), and deviations exceeding 1e-4 (or "
        "all-zero/invalid fractions) are rejected while raw SUEWSConfig "
        "loading continues to accept off-sum configurations for inspection. "
        "The (2026.6.dev20 -> 2026.6.dev21) migration preserves values "
        "unchanged and logs advisories for off-sum land-cover fractions or "
        "half-specified daylight saving windows."
    ),
    "2026.6.dev22": (
        "Split SPARTACUS building-layer optical properties by facet: move "
        "roof_albedo_dir_mult_fact exclusively to RoofLayer (default 1.0) and "
        "wall_specular_frac exclusively to WallLayer (default 0.0) (#2085), "
        "removing both fields from BuildingLayer, aligning defaults with the "
        "Rust bridge, sample config, and legacy tables, and making each owning "
        "field non-optional FlexibleRefValue(float). The (2026.6.dev21 -> "
        "2026.6.dev22) migration drops legacy cross-facet keys "
        "(roofs[*].wall_specular_frac and walls[*].roof_albedo_dir_mult_fact) "
        "with explicit logs, rejects explicit null or {value: null} on the "
        "owning fields with YamlUpgradeError, and runtime loading strips "
        "cross-facet keys with a DeprecationWarning while rejecting explicit "
        "owning nulls with Pydantic ValidationError."
    ),
    "2026.6.dev23": (
        "Compute modelled LAI from daily GDD/SDD increments within fixed "
        "growth and senescence seasons (reset before accumulation on DOY 15 "
        "and DOY 196, swapped in the southern hemisphere), gating leaf-out "
        "and leaf-off onset on gdd_base/sdd_base (#2346, #2066, #2078). "
        "Legacy compatibility fields gdd_full, sdd_full, and lai_type remain "
        "accepted prior to removal but are ignored by the kernel, and the "
        "sample configuration adopts retuned daily-increment rates and "
        "thresholds (base_temperature=6.5, base_temperature_senescence=22.0, "
        "gdd_base=120.0, sdd_base=-240.0, lai_power=(-0.02, 0.04, -1.0, 0.02), "
        "initial sdd_id=0.0) while preserving per-surface lai_min/lai_max "
        "envelopes. The (2026.6.dev22 -> 2026.6.dev23) migration preserves "
        "existing user parameters unchanged and logs an advisory for sites "
        "using modelled LAI so users know to retune legacy lai_power "
        "coefficients and review initial sdd_id."
    ),
    "2026.6.dev24": (
        "Align population (popprof_24hr) and human-activity "
        "(profile_human_activity_24hr) 24-hour profiles with the kernel's "
        "raw [1.0, 2.0] night-to-day transition scale (1.0 = night, "
        "2.0 = day, values in between = transition; #2043). Omitted fields "
        "now default to uniform 1.0 (night level) instead of 1/24, values "
        "outside [1.0, 2.0] are rejected by both the Pydantic data model and "
        "the Rust bridge, and shipped configurations replace the off-scale "
        "London QF profile (legacy 661/662) with the canonical [1.0, 2.0] "
        "legacy population (801/802) and UK human-activity (55663/55664) "
        "profiles. The (2026.6.dev23 -> 2026.6.dev24) migration preserves "
        "profiles already in [1.0, 2.0], upgrades legacy uniform 1/24 "
        "defaults to uniform 1.0, replaces the known shipped off-scale "
        "661/662 profiles with 801/802 and 55663/55664 with explicit logs, "
        "and raises YamlUpgradeError for custom out-of-range profiles so "
        "users rescale them explicitly."
    ),
    "2026.6.dev25": (
        "Strict loader (#2690): SUEWSConfig reads only the current schema. "
        "Every configuration node, Reference and profile blocks included, "
        "refuses keys it does not declare, and the loader no longer renames "
        "older spellings or moves older shapes (field renames, flat STEBBS "
        "switches, model.control.forcing_file/output_file, the nested "
        "storage_heat.ohm_inc_qf of 2026.5, the SPARTACUS direct fraction). "
        "A file labelled with an older schema_version is converted in memory "
        "by the converter, with a notice; an unlabelled file is read as "
        "current; a label no release used, or a newer one, is refused. The "
        "converter gains two steps on the 2026.5 route (the 2026.5 nested "
        "storage_heat.ohm_inc_qf and the 2026.5 -> 2026.6.dev1 SPARTACUS "
        "direct fraction move, both formerly done by the loader). The "
        "(2026.6.dev24 -> 2026.6.dev25) migration applies exactly the repairs "
        "the 2026.6.dev24 loader made silently: the per-class older spellings, "
        "the flat or scalar STEBBS switches, the nested OHMIncQF, the "
        "model.control forcing_file/output_file forms and the site SPARTACUS "
        "direct fraction; a file already in dev24 spellings is unchanged. "
        "sites[*].properties.spartacus.sw_dn_direct_frac is retired: the "
        "direct fraction is written once, under model.physics. The dev24 "
        "loader overwrote the site value with the model.physics one, so the "
        "migration removes the site copy (after moving it to model.physics "
        "when model.physics had none) and runs use the same value."
    ),
    "2026.6.dev26": (
        "Remove the site property narp_trans_site (#2651). The kernel only "
        "read it in NARP longwave options 4/5 (cloud fraction from Kdown), "
        "which no net_radiation setting has ever selected, so it never "
        "affected a run; the dead kernel branch and the bridge field go with "
        "it. The (2026.6.dev25 -> 2026.6.dev26) migration drops "
        "sites[*].properties.narp_trans_site with an explicit log; model "
        "output is unchanged."
    ),
    "2026.6.dev27": (
        "Deprecate the four unread STEBBS physics switches "
        "same_albedo_wall, same_albedo_roof, same_emissivity_wall and "
        "same_emissivity_roof as optional, nullable fields (#2695). "
        "Enabling any of them emits a FutureWarning and retains the "
        "vertical-layer consistency check until removal via yaml_upgrade "
        "at the next formal release; omitted, null and disabled values "
        "do not warn. The (2026.6.dev26 -> 2026.6.dev27) migration "
        "preserves configurations unchanged."
    ),
    "2026.6.dev28": (
        "Retire model.physics.stebbs.parameters (and its public alias "
        "parameter_source) (#2694). The kernel runs YAML building parameters "
        "identically regardless of whether default or provided was selected, "
        "so STEBBS activation is now controlled solely by "
        "model.physics.stebbs.enabled; legacy table stebbsmethod codes 1 and "
        "2 both map to stebbs.enabled=true. All STEBBS validation checks now "
        "run whenever STEBBS is enabled, and finite numeric scheduled heating "
        "(>= 30 degC) and cooling (<= 15 degC) setpoint bounds warn instead "
        "of blocking. The (2026.6.dev27 -> 2026.6.dev28) migration drops "
        "parameters and parameter_source from model.physics.stebbs with an "
        "explicit log; model output is unchanged."
    ),
    "2026.6.dev29": (
        "Remove hardcoded London/site defaults from SiteProperties scalars "
        "(lat, lng, alt, timezone, surfacearea, z, z0m_in, zdm_in, "
        "pipecapacity, runofftowater) (#2856). Omitting a required site "
        "scalar (or an active scheme-gated scalar) now fails validation "
        "explicitly instead of silently substituting London placeholder "
        "values; inactive z0m_in/zdm_in/pipecapacity/runofftowater remain "
        "omissible. The (2026.6.dev28 -> 2026.6.dev29) migration preserves "
        "authored fields unchanged without fabricating site coordinates."
    ),
    "2026.6.dev30": (
        "Retire AnOHM, storage-heat method 3 (#2907). The kernel no longer "
        "has an AnOHM branch; storage_heat 3 (or its anohm / s17 tokens) "
        "stays a recognised value but is refused at validation with a "
        "message naming OHM (1), EHC (5) and DyOHM (6). The land-cover "
        "fields ch_anohm, rho_cp_anohm and k_anohm, read only by AnOHM, are "
        "removed. The (2026.6.dev29 -> 2026.6.dev30) migration drops them "
        "with an explicit log and warns when the configuration selects "
        "method 3; output for every other method is unchanged."
    ),
    "2026.6.dev31": (
        "Retire rst and t19 as names for model.physics.roughness_sublayer "
        "(#2921). The 2026.6.dev30 -> 2026.6.dev31 migration rewrites both "
        "names to HF08, preserving references and numeric method codes."
    ),
    "2026.6.dev32": (
        "Move temperature_air_annual_mean and "
        "temperature_air_month_mean_diffmax from properties.stebbs to "
        "properties, names unchanged (#2932). They describe the site's "
        "outdoor climate, which EHC and DyOHM read as well as STEBBS. The "
        "2026.6.dev31 -> 2026.6.dev32 migration moves existing values with "
        "their references and refuses a file that gives two different "
        "values for one field. temperature_air_indoor_initial stays under "
        "properties.stebbs."
    ),
    "2026.6.dev33": (
        "Physics options under model.physics are written by name only "
        "(#2913). The loader refuses a numeric option code, bare or as "
        "{value: N}, with a message that names the converter; the keys are "
        "unchanged. The 2026.6.dev32 -> 2026.6.dev33 migration writes every "
        "option in its written form (#2890), keeps its reference, and refuses "
        "the reserved codes stability 0 and 1 and roughness_length_momentum "
        "5, which have no method behind them. Emissions with detailed "
        "anthropogenic CO2 and no biogenic model (codes 4 to 6) gain a "
        "nested form."
    ),
    "2026.6.dev34": (
        "A roof or wall layer without its own state_limit or wet_threshold "
        "takes the value of land_cover.bldgs instead of a fixed default "
        "(#2933), where the layers carry the building's water: EHC storage "
        "heat with SPARTACUS radiation and snow off. No field changes. The "
        "2026.6.dev33 -> 2026.6.dev34 migration changes no value."
    ),
    "2026.6.dev35": (
        "The values that describe a land cover have no default: sfr of all "
        "seven surfaces, emis, alb of paved, bldgs, bsoil and water, and "
        "state_limit of water. Before, a file that left them out ran with "
        "1/7, 0.95, 0.1 and 10 mm. The sfr is needed in every run, the others "
        "where the run uses them; without one, validation, loading and a run "
        "stop and name it. No field changes. The 2026.6.dev34 -> 2026.6.dev35 "
        "migration changes no value and fills in none."
    ),
    "2026.6.dev36": (
        "The values that describe the vegetation have no default: alb_min, "
        "alb_max, max_conductance, lai.lai_min, lai.gdd_base and lai.sdd_base of "
        "evetr, dectr and grass, and the porosity and storage capacity limits of "
        "dectr. Before, a file that left them out ran with 0.2, 0.3, 0.5 mm s-1, "
        "0.1, 0, 0, 0.2 to 0.6 and 10 to 100 mm. They are needed where the "
        "surface has an area, the two degree-day thresholds only with modelled "
        "leaf area; without one, validation, loading and a run stop and name it. "
        "No field changes. The 2026.6.dev35 -> 2026.6.dev36 migration changes no "
        "value and fills in none."
    ),
    "2026.6.dev37": (
        "The values that describe the buildings, the heat of people and the layers "
        "of a site have no default. For STEBBS: 45 of building_archetype (geometry, "
        "materials, radiative properties, heating power and setpoints) and 25 of "
        "stebbs (ventilation, lighting, cooling, shading, efficiencies and hot "
        "water). In anthropogenic_emissions: 13 of heat (base temperatures, the "
        "coefficients of the heat methods, population densities, the share of "
        "buildings and two hourly profiles) and 4 of co2 (traffic rate, its emission "
        "factor and the profiles of traffic and human activity). For SPARTACUS: "
        "height, building_frac, building_scale, veg_frac, veg_scale and the lists of "
        "roofs and walls in vertical_layers, alb and emis of each roof and wall, and "
        "veg_contact_fraction_const and veg_fsd_const in spartacus. Before, a file "
        "that left one out ran with a fixed number, such as a building height of "
        "10 m. Each is needed where the chosen scheme uses it; without one, "
        "validation and a run stop and name it. As before, the footprint and the "
        "external wall area are also needed without STEBBS where EHC storage heat, "
        "without SPARTACUS, takes the walls and the roof from envelope. No field "
        "changes. The 2026.6.dev36 -> 2026.6.dev37 migration changes no value and "
        "fills in none."
    ),
    "2026.6.dev38": (
        "Removes 24 fields that the model does not use (#3556): the snow values "
        "of the walls in initial_states.walls (snowfrac, snowpack, icefrac, "
        "snowwater and snowdens; the roofs keep theirs), ohm_threshold_wet_dry of "
        "paved, bldgs and water, ohm_threshold_summer_winter and "
        "ohm_threshold_wet_dry of snow, snowpack_limit, irrigation_fraction and "
        "storage_drain_params.drain_eq of water, storage_drain_params.store_min of "
        "all seven surfaces, lai.lai_type of evetr, dectr and grass, and "
        "model.control.diag_qs. Fields of the same name stay on the surfaces that "
        "use them. The 2026.6.dev37 -> 2026.6.dev38 migration drops the fields and "
        "names each one; results do not change."
    ),
    "2026.6.dev39": (
        "Removes 17 more values that the model does not use: summer_dry, "
        "summer_wet and winter_dry (a1, a2 and a3 each) of snow.ohm_coef, which "
        "keeps winter_wet; storage_drain_params.drain_coef_1 and drain_coef_2 of "
        "water; and lai.gdd_full and lai.sdd_full of evetr, dectr and grass. "
        "Fields of the same name stay on the surfaces that use them. The "
        "2026.6.dev38 -> 2026.6.dev39 migration drops the fields and names each "
        "one; results do not change."
    ),
    "2026.6.dev40": (
        "Removes the five snow values of initial_states.roofs (snowfrac, snowpack, "
        "icefrac, snowwater and snowdens), which were emptied on load. The snow on "
        "buildings at the start is that of initial_states.bldgs. The "
        "2026.6.dev39 -> 2026.6.dev40 migration drops the fields and names each "
        "one; results do not change."
    ),
}


@lru_cache(maxsize=1)
def _migration_pair_registry() -> frozenset:
    """Snapshot of registered ``(from, to)`` migration edges.

    Lazy-imported to break the cycle with :mod:`.migration` (which imports
    ``CURRENT_SCHEMA_VERSION`` from this module). Cached because the
    underlying ``_HANDLERS`` table in
    :mod:`supy.util.converter.yaml_upgrade` is populated at import time
    and does not change thereafter.
    """
    from .migration import SchemaMigrator

    return frozenset(SchemaMigrator().migration_handlers.keys())


def is_schema_compatible(
    config_version: str, current_version: str = CURRENT_SCHEMA_VERSION
) -> bool:
    """Check if a configuration schema version is compatible with the current version.

    Compatibility is derived from the migration handler registry — a
    version is compatible iff it equals ``current_version`` or a
    ``(config_version, current_version)`` handler is registered. Adding
    an entry to ``_HANDLERS`` in ``yaml_upgrade.py`` is what grants
    compatibility; there is no separate table (gh#1304).

    Args:
        config_version: Schema version from the configuration.
        current_version: Current supported schema version
            (default: :data:`CURRENT_SCHEMA_VERSION`).

    Returns
    -------
        True if versions are compatible, False otherwise.
    """
    if config_version == current_version:
        return True
    return (config_version, current_version) in _migration_pair_registry()


def get_schema_compatibility_message(config_version: str | int | float | None) -> Optional[str]:  # noqa: PLR0911
    """
    Generate an appropriate message about schema compatibility.

    Args:
        config_version: Schema version from configuration (None if not specified)

    Returns
    -------
        Warning message if incompatible, None if compatible
    """
    if config_version is None:
        # No version specified - assume current and don't warn
        return None

    # YAML may parse an unquoted label as a number. Keep the raw input intact.
    config_version = str(config_version)
    if config_version == CURRENT_SCHEMA_VERSION:
        # Exact match - no message needed
        return None

    if is_schema_compatible(config_version):
        # Compatible but different version
        return f"Configuration uses schema {config_version}, current is {CURRENT_SCHEMA_VERSION} (compatible)"

    # Parse versions for comparison
    try:
        # Parse as major.minor floats for proper comparison
        # e.g., "0.9" -> 0.9, "0.1" -> 0.1, "2.0" -> 2.0
        config_parts = config_version.split(".")
        current_parts = CURRENT_SCHEMA_VERSION.split(".")

        config_value = float(config_parts[0])
        if len(config_parts) > 1:
            config_value += float(config_parts[1]) / 100  # minor as decimal

        current_value = float(current_parts[0])
        if len(current_parts) > 1:
            current_value += float(current_parts[1]) / 100  # minor as decimal

        if config_value < current_value:
            return (
                f"Configuration uses older schema {config_version}, "
                f"current is {CURRENT_SCHEMA_VERSION}. "
                f"Consider updating your configuration."
            )
        elif config_value > current_value:
            return (
                f"Configuration uses newer schema {config_version}, "
                f"this version supports {CURRENT_SCHEMA_VERSION}. "
                f"Please update SUEWS or use an older configuration."
            )
        else:
            # Versions are equal - shouldn't reach here due to earlier check
            return None
    except (ValueError, IndexError):
        # Can't parse versions - generic message
        return (
            f"Configuration schema {config_version} may not be compatible "
            f"with current schema {CURRENT_SCHEMA_VERSION}"
        )


def validate_schema_version(
    config_version: Optional[str], strict: bool = False
) -> None:
    """
    Validate schema version compatibility.

    Args:
        config_version: Schema version from configuration
        strict: If True, raise error on incompatibility; if False, warn

    Raises
    ------
        ValueError: If strict=True and versions are incompatible
    """
    message = get_schema_compatibility_message(config_version)

    if message:
        if strict and not is_schema_compatible(
            config_version or CURRENT_SCHEMA_VERSION
        ):
            raise ValueError(f"Schema version incompatible: {message}")
        else:
            warnings.warn(message, UserWarning, stacklevel=3)
