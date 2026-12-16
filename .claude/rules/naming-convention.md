---
paths:
  - src/supy/**/*.py
  - src/supy/**/*.yml
  - src/supy/**/*.yaml
  - docs/**/*
---

# SUEWS Naming Convention

Rules for naming user-facing identifiers in SUEWS -- YAML parameters, YAML
enum values, forcing column names, error-message field references, and
the Python data-model field names that mirror them.

> **Status**: Adopted. Drafted 2026-04-29 and reviewed and merged via
> the RFC pull request #1377 on 2026-05-01 (review by C. S. Grimmond);
> the merge date is recorded here retrospectively. This is the canonical
> reference for naming decisions across SUEWS user-facing identifiers
> and the Python data-model fields that mirror them. The word-ordering
> rules below are settled; their application to specific STEBBS field
> names is still being reconciled with the Reading STEBBS team
> (see the originating rename PRs).

> **Scope**: User-facing identifiers and the Python data-model fields
> that mirror them. Fortran TYPE members and Rust struct field names
> follow the same ordering rules where practical, but their migrations
> are tracked separately in gh#1324 / gh#1325 / gh#1326.

> **Relationship to other rules**: Single source of truth for SUEWS
> variable, parameter, and YAML field naming, referenced from
> `.claude/rules/00-project-essentials.md` and
> `.claude/rules/python/conventions.md`. `.claude/rules/00-project-essentials.md`
> remains the source of truth for British-English style, ASCII output,
> and build registration. Schema-version bumps that include a rename
> obey `.claude/rules/python/schema-versioning.md`. [fact: git grep -n naming-convention.md .claude/rules/00-project-essentials.md .claude/rules/python/conventions.md]

---

## Why this exists

Before this convention, SUEWS field names accreted along three different
paths:

- Legacy Fortran identifiers, fused with no separators
  (`netradiationmethod`, `soildepth`).
- Snake-cased renames where each PR picked its own word order
  (`wall_external_thickness` vs. `external_wall_thickness`).
- STEBBS additions following a building-energy idiom that differs
  from the rest of the SUEWS model.

The result: users cannot grep for "all heights" or "all temperatures"
because the relevant tokens float to arbitrary positions in the name.
Translation tables papered over each individual rename but never
established what *correct* should look like.

This rule fixes one shape. Future renames either follow it or
explicitly opt out with an issue.

---

## The three core principles

1. **snake_case with one underscore between every meaningful word.**
2. **Physical quantity first, then component/location, then sub-class.**
3. **Methods are nested families, not flat tokens with a `_method` suffix.**

Everything below is a consequence of these three.

---

## Rule 1 -- snake_case, every word separated

Every meaningful word boundary gets exactly one underscore. Domain
abbreviations (OHM, RSL, FAI, LAI, SMD, GDD, SDD) count as one
"word" for separator purposes but stay as a single token.

- `same_albedo_wall`, not `samealbedo_wall`.
- `thermal_conductivity`, not `thermalconductivity`.
- `snow_density_max`, not `snowdensmax`.
- `ohm_inc_qf`, not `ohmincqf`.

There is no `kebab-case`, `camelCase`, or `PascalCase` in user-facing
identifiers. The Python class names that hold these fields are
`PascalCase`, but their *fields* are snake_case.

### Allowed characters

`a-z`, `0-9`, `_`. Numbers may appear inside an identifier but a name
must not start with a digit. No accented characters, no Unicode
superscripts, no spaces.

---

## Rule 2 -- ordering: physical quantity -> component/location -> sub-class

When a field has a physical quantity (a thing you can measure or assign
units to), the **physical quantity comes first**, then the part of the
system it applies to, then any sub-classification.

This is the rule that lets users grep for "all temperatures" or "all
thicknesses" by prefix.

- `temperature_wall_internal` [OK] -- physical quantity (`temperature`),
  component (`wall`), sub-class (`internal`).
- `thickness_wall_outer` [OK] -- quantity, component, layer.
- `density_roof_outer` [OK].
- `lai_evergreen_tree` [OK] -- quantity (`lai`), land cover.
- `temperature_paved` [OK].

Wrong shapes (and what they should become):

- `wall_external_thickness` -> `thickness_wall_outer`
  (also `external` -> `outer`, see *Specific tokens* below).
- `internal_wall_temperature` -> `temperature_wall_internal`.
- `building_height` -> `height_building` (when not in archetype scope;
  see archetype exception below).

### Non-physical-quantity fields

Some fields have no physical quantity to lead with: metadata, profiles,
control flags, ratios, fractions, thresholds. For these, **the
category noun leads**, drawn from the small controlled list below:

- `name_*` -- for human-readable names
- `count_*` -- for integer counts
- `type_*` -- for enum-typed classifiers
- `profile_*` -- for time-series of values (24-hour, weekly, monthly)
- `control_*` -- for boolean / mode switches
- `flag_*` -- for true/false markers
- `ratio_*`, `fraction_*` -- for dimensionless ratios
- `threshold_*` -- for trigger values

Examples:

- `profile_appliance` (was `appliance_profile`).
- `profile_metabolism` (was `metabolism_profile`).
- `ratio_internal_volume` (was `internal_volume_ratio`).
- `threshold_lighting_illuminance` (was `lighting_illuminance_threshold`).
- (`control_*` has no current STEBBS instance: the one boolean switch,
  `daylight_control`, keeps the Reading idiom rather than the prefix --
  see Specific tokens.)

Adding a new category prefix requires a convention amendment. The list
above is closed; do not invent new prefixes inline.

### Exception -- namespace-bound fields keep the namespace prefix

When a field is permanently scoped to a single namespace and the
namespace name carries meaning the rest of the system needs to see, the
namespace prefix may lead even if there is a physical quantity in the
name. The current list of allowed namespace prefixes:

- `archetype_*` -- fields that describe a STEBBS building archetype as
  a whole and only have meaning inside an archetype. Examples:
  - `archetype_name`
  - `archetype_count`
  - `archetype_height`
  - `archetype_building_count`

This exception exists because `name_archetype` reads as *the name of
the namespace itself*, not *a name field within an archetype*. New
namespace prefixes require a convention amendment -- they are not
added casually.

### Exception -- established compound nouns are kept intact

A small set of identifiers are recognised compound nouns or
terms-of-art whose constituent words form a single conventional phrase.
Reordering them to put a physical quantity first would *reduce*
readability rather than improve grep-ability, so they are kept as
written and **not** reordered under Rule 2:

- `ground_depth`
- `ventilation_rate`
- `traffic_rate`
- `lighting_power_density`

The test for membership: the phrase is one a domain reader would say
aloud as a unit ("ventilation rate", "lighting power density"), and
splitting the quantity off the front would read awkwardly
(`rate_ventilation`, `power_density_lighting`). This list is closed;
adding to it requires a convention amendment. When in doubt, apply
Rule 2 (reorder) -- this exception is deliberately narrow.

`month_mean_air_temperature_diffmax` is **not** in this list: it was
reordered under Rule 2 to the canonical `temperature_air_month_mean_diffmax`
(dev12, gh#1452). The physical quantity (`temperature_air`) leads, so the
grep-ability argument applied and the compound-noun exception did not.

---

## Rule 3 -- methods are nested families, not flat tokens

Method-style fields previously followed the pattern
`<topic>method` (e.g. `netradiationmethod`, `storageheatmethod`). This
implies all methods are siblings of each other, which is not true:
methods cluster in *families* (the choice of net-radiation scheme is
independent of the choice of stability scheme).

The new shape:

- The **family name** lives at the top of its section, with no
  `_method` suffix and no fused legacy token. Use the natural
  English name: `net_radiation`, `storage_heat`, `stability`,
  `roughness_sublayer`, `frontal_area_index`, `surface_conductance`.
- The **family value** is a string-valued enum naming the scheme:
  `narp`, `spartacus`, `narp_plus_spartacus` for `net_radiation`;
  `ohm`, `anohm` for `storage_heat`; etc.
- Combination schemes use `<a>_plus_<b>` (e.g. `narp_plus_spartacus`),
  not `<a>+<b>` or `<a>and<b>`.

The mapping from legacy integer codes to the new enum strings is
maintained in `src/supy/util/converter/yaml_upgrade.py` and is part of
the schema-version bump that ships each rename.

### Numeric option codes

Numeric option codes (`1`, `2`, `3`) do not belong at the YAML surface
-- they were always a leaky abstraction over Fortran integer flags.
From the schema version that retires them (#2913), the loader rejects a
numeric code, bare or as `{value: N}`, with a message that names the
converter, and migration converts it to the option's written form;
until that version ships, numeric codes still load. The written form of
each option is the one in the option name table agreed on #2890
(https://github.com/UMEP-dev/SUEWS/issues/2890#issuecomment-7762179958);
other registered names for the same option (for example
`campbell_norman` for `CN98`) are still read, and the converter
rewrites them to the written form.
[decision: software maintainer, 2026-12-16]

---

## Rule 4 -- logical name vs YAML leaf name

The convention has two related but distinct concepts:

- **Logical name** -- the canonical, fully-qualified identifier for a
  field. Used in error messages, CLI lookups, the validator's
  reports, and developer docs. Always written as a dotted path:
  `stebbs.archetype.wall.outer.thickness`.
- **YAML leaf name** -- the short identifier that appears at the leaf
  of a nested YAML structure. Disambiguated by the parent path:

  ```yaml
  stebbs:
    archetypes:
      - wall:
          outer:
            thickness: 0.20
            density: 1800
  ```

The nested Pydantic models under `src/supy/data_model/core/` define the
hierarchy so each YAML leaf position maps unambiguously to its dotted
logical path on load and dump. [fact: git ls-files --error-unmatch 'src/supy/data_model/core/*.py']

### Why both exist

- The grep test ("look down a column and find all heights") needs the
  flat, fully-qualified logical name to exist as a single string --
  `stebbs.archetype.wall.outer.thickness` lets you grep for
  `\.thickness$` across validation reports and docs. [decision: software maintainer, 2026-11-17]
- Users writing YAML do not want to type `wall_outer_thickness` once
  per archetype-wall-outer field; nested YAML reads better.

### Practical rule for authors

- When *writing YAML*, use the nested form. Field names at the leaf
  follow Rule 2 (physical quantity first, etc.).
- When *citing a field in docs, error messages, or PR text*, use the
  logical name in dotted form.
- When *grepping*, search the leaf field name across
  `src/supy/data_model/core/` and `src/supy/util/converter/yaml_upgrade.py`,
  or search the dotted path directly across `docs/` and validation rules. [decision: software maintainer, 2026-11-17]

---

## Rule 5 -- forcing column names and programmatic accessor aliases

External forcing files keep the community-conventional short column names
(`Tair`, `RH`, `U`, `pres`, `rain`, `kdown`, `Wuh`, `lai`) so existing
meteorological datasets continue to load unchanged. [decision: software maintainer, 2026-11-17]

`FORCING_REGISTRY` (`src/supy/data_model/forcing/variables.py`) separates
external file-header names (`name` + `file_aliases`) from programmatic Python
`accessor_aliases`: [fact: git grep -n file_aliases: src/supy/data_model/forcing/registry.py && git grep -n accessor_aliases: src/supy/data_model/forcing/registry.py]

- `Tair` (`file_aliases`: `temp_c`; `accessor_aliases`: `temperature`, `air_temperature`, `temp`, `t_air`, `ta`)
- `RH` (`accessor_aliases`: `relative_humidity`, `humidity`, `rh`)
- `U` (`accessor_aliases`: `wind_speed`, `wind`, `u`)
- `pres` (`accessor_aliases`: `pressure`, `air_pressure`, `p`)
- `rain` (`accessor_aliases`: `precipitation`, `rainfall`, `precip`)
- `kdown` (`accessor_aliases`: `shortwave_down`, `solar_radiation`, `sw_down`, `k_down`)
- `Wuh` (`file_aliases`: `wu_mm`; `accessor_aliases`: `water_use`, `external_water`, `wu_mm`)
- `lai` (`accessor_aliases`: `leaf_area_index`)
- (full inventory in `FORCING_REGISTRY` in `src/supy/data_model/forcing/variables.py`) [fact: git grep -n file_aliases= src/supy/data_model/forcing/variables.py && git grep -n accessor_aliases= src/supy/data_model/forcing/variables.py]

External forcing headers match `name` and `file_aliases` case-insensitively on
read (`case_sensitive_headers=False`, stripping any leading `%` on `%iy`), while
documentation and generated contracts preserve the canonical casing defined in
`ForcingVariable.name` (`Tair`, `RH`, `U`, `Wuh`, `pres`, `kdown`). [fact: git grep -n "case_sensitive_headers: bool = False" src/supy/data_model/forcing/registry.py && git grep -n stripped_header_prefixes src/supy/data_model/forcing/registry.py] Programmatic
`accessor_aliases` are for Python accessors only and are not admitted as file
headers unless also listed in `file_aliases`. [fact: git grep -n "\"file_aliases\", self.case_sensitive_headers" src/supy/data_model/forcing/registry.py]

Per-land-cover forcing columns (introduced in gh#1372) combine the forcing stem
with the canonical surface token (`lai_evetr`, `lai_dectr`, `lai_grass`, and
`wuh_paved`..`wuh_water`, with legacy `file_aliases` `wu_mm_paved`..`wu_mm_water`
and `accessor_aliases` `leaf_area_index_evetr`..`leaf_area_index_grass`). [fact: git grep -n "\"lai_evetr\"" src/supy/data_model/forcing/variables.py && git grep -n "\"wuh_paved\"" src/supy/data_model/forcing/variables.py && git grep -n wu_mm_paved src/supy/data_model/forcing/variables.py]

---

## Rule 6 -- small items

### Enum / option values

Use snake_case for all string-valued enum values:

- `forcing_disaggregation: distribution_based` [OK]
- `forcing_disaggregation: DistributionBased` [X]
- `net_radiation: narp_plus_spartacus` [OK]
- `net_radiation: NARP+SPARTACUS` [X]

Exception: where the option name table agreed on #2890 keeps a
published upper-case citation tag as an option's written form (for
example `stability: CN98`, `surface_conductance: W16`,
`emissions: {heat: J11}`), that tag is the written form. For physics
option values the table is authoritative.
[decision: software maintainer, 2026-12-16]

### Units do not appear in field names

Units are documented in the schema metadata and the field's docstring --
not in the identifier.

- `temperature_air` [OK] (unit is `degC`, in metadata)
- `temperature_air_celsius` [X]
- `precipitation` [OK] (unit is `mm h-1`, in metadata)
- `precipitation_mm_per_hour` [X]

### Plurals and singulars

- A list/sequence field uses the **plural** name: `archetypes:`,
  `forcing_columns:`, `land_covers:`.
- The fields *inside* a list element use the **singular** form:
  `archetypes[i].name`, `archetypes[i].height`.

### Domain abbreviations

Domain abbreviations stay lowercase inside identifiers but may be
capitalised in prose:

- Identifier: `ohm_inc_qf`, `lai_max`, `rsl_level`.
- Prose: "the OHM scheme", "LAI maximum", "RSL level".

In particular, do **not** write `OHM_inc_qf` or `LAI_max` in
identifiers -- capitalisation triggers parser confusion and does not
add information.

---

## Rule 7 -- published keys never change type, unit or meaning

A published YAML key, identified by its full YAML path, never changes
its type, unit or meaning under the same name; any such change takes a
new key name plus a migration handler in
`src/supy/util/converter/yaml_upgrade.py` (with the accompanying
`CURRENT_SCHEMA_VERSION` bump under
`.claude/rules/python/schema-versioning.md`). Here "published" means
present at that full YAML path in the configuration schema of a formal
release (a release tag; issue #2733 freezes one schema per release);
development labels (`.devN`) may still change before a release freezes
them. This rule is revisited if a needed change cannot be carried by a
new key name plus a migration handler without costing users more than
reusing the name would. [decision: software maintainer, 2026-12-08]

- **Origin:**
  - **Violation:**
    `sites[].properties.building_archetype.HeatingSetpointTemperature`
    was a `working_day` profile mapping in the `2026.1.28` release
    fixture and a scalar `{value: 18.0}` in the `2026.4.3` release
    fixture, under the same name and path.
    [fact: git grep -n -A 2 -e ' HeatingSetpointTemperature:' test/fixtures/release_configs/2026.1.28.yml test/fixtures/release_configs/2026.4.3.yml]
  - **Rule followed:** the legacy soil observation `depth` in `mm`
    became the separate key `layer_depth` in `m` behind a handler in
    `src/supy/util/converter/yaml_upgrade.py`; the handler scales the
    legacy value by `0.001` and retains it only when
    `legacy_depth_is_thickness` confirms it was a thickness, otherwise
    the supplied layer depth replaces it.
    [fact: git grep -n -A 16 "_scaled_soil_value(.*0.001)" src/supy/util/converter/yaml_upgrade.py]
- **Review gate:** Step 5 of `.claude/agents/schema-migration-checker.md`
  holds the review procedure for Rule 7.
  [fact: git grep -n -A 2 "^## Step 5" .claude/agents/schema-migration-checker.md]

### Retiring numeric option codes is not a change of type

The physics option keys (`MODEL_PHYSICS_ENUM_FIELDS` and
`STEBBS_PHYSICS_ENUM_FIELDS` in
`src/supy/data_model/core/physics_families.py`) may change from numeric
codes to their written forms (Rule 3) under the same names, because each
value keeps its meaning, provided that:

- a handler in `src/supy/util/converter/yaml_upgrade.py`, under a
  `CURRENT_SCHEMA_VERSION` bump, converts each numeric code to its
  written form in the option name table agreed on #2890, and rejects
  with an explanation the placeholder codes that the table leaves
  without a name;
- a test shows that each converted value loads to the same model
  configuration as its numeric code did before the change;
- the loader rejects numeric codes, bare or as `{value: N}`, with a
  message that names the converter.

This covers only those keys and only this change; any other change of
type, unit or meaning still takes a new key name. Origin: software
maintainer decision of 2026-12-16, recorded on #2890 and in the #2325
delta table. [decision: software maintainer, 2026-12-16]

---

## Specific tokens that are now standard

A few words have multiple plausible spellings; these are the
canonical choices.

- **Layer vs. surface for walls / roofs / windows** -- these are two
  distinct physical concepts, and the convention preserves both:
  - **`outer` / `inner`** for layer-resolved *bulk* properties of the
    multilayer construction (thickness, density, conductivity,
    specific heat capacity, heat capacity fraction). Examples:
    `thickness_wall_outer`, `density_wall_outer`,
    `conductivity_roof_inner`.
  - **`external` / `internal`** for the *surface itself* -- the
    radiative or boundary-layer face of the wall, roof, or window
    (emissivity, transmissivity, absorptivity, reflectivity).
    Examples: `emissivity_wall_external`,
    `transmissivity_window_internal`.
  - The two coexist by design: a wall has both an *outer layer* (a
    slab of material with a thickness) and an *external surface* (the
    radiative face of that slab). They are different things and the
    field names must reflect that.
  - `external` also covers fields genuinely *outside the building
    footprint* (e.g. `external_ground_conductivity` for the ground
    beyond the building). The wall / roof / window context
    disambiguates.
- **Building floor at ground level** -- `ground_floor` (two words),
  not `groundfloor`. Snake_case applies. The Reading STEBBS team's
  Column D (2026-05) proposed the fused `groundfloor`; we keep the
  two-word form because "ground floor" is two words in English
  (unlike `groundwater`, genuinely one word), and re-fusing it would
  reintroduce exactly the run-together token the de-fusing effort
  (`soildepth` -> `soil_depth`, `ground_depth`) set out to remove.
- **Rated capacities and setpoints lead with the qualifier.** Rule 2
  trails a qualifier that *bounds* a varying quantity (`lai_max`,
  `snow_density_max` -- the seasonal peak of a quantity that changes
  over the run). But where the qualifier *names* the quantity itself
  -- a rated capacity ("maximum power") or a target ("setpoint
  temperature"), both fixed parameters rather than bounds on a time
  series -- the qualifier+quantity compound leads as a unit. The
  STEBBS heating/cooling fields take this shape, adopted from the
  Reading STEBBS team's Column D (D. Hertwig / S. Rognone, 2026-05):
  - Setpoint temperatures: `setpoint_temperature_heating_air`,
    `setpoint_temperature_cooling_air`,
    `setpoint_temperature_heating_water`. Profiles extend this:
    `profile_setpoint_temperature_heating_air`,
    `profile_setpoint_temperature_cooling_air`.
  - Maximum powers: `max_power_heating_system_air`,
    `max_power_cooling_system_air`,
    `max_power_heating_system_water`.
  - The `air` / `water` medium qualifier must stay explicit -- here it
    trails (`..._heating_system_air`) -- because bare
    `setpoint_temperature_heating` is ambiguous between air-system
    and DHW-system control.
- **DHW vessel convection coefficients** group under the hot-water
  tank system: `convection_coefficient_hot_water_tank_vessel_internal`
  and `..._external`, sitting alongside the tank wall's
  `convection_coefficient_hot_water_tank_wall_internal` / `..._external`
  (Reading Column D, 2026-05). The vessel is modelled as part of the
  tank system, hence the shared `hot_water_tank_` prefix.
- **`effective_` qualifier** -- drop it unless the partner parameters
  for the same component (density, specific heat capacity) also use
  it. The current STEBBS use of `effective_conductivity` next to
  plain `density` is inconsistent and resolves to plain
  `conductivity`.

---

## Migration path

This convention does not try to rename everything in one go. The
practical approach:

1. **One PR per logical group** (STEBBS archetype, OHM family,
   forcing aliases, ...). Each PR cites this convention and updates the
   `_HANDLERS` registry in
   `src/supy/util/converter/yaml_upgrade.py` for the schema bump.
2. The migration handler must record renames as
   `legacy_name -> new_name` so that an older YAML still loads.
3. **Drops** require an explicit `reason` in the handler -- Pydantic's
   default `extra="ignore"` will otherwise swallow user values
   silently.
4. The CHANGELOG and the relevant
   `.github/releases/<release>.md` release notes (rendered to
   `https://suews.io/releases/`) must list the
   user-visible renames in the release that ships them.
5. The vendored release fixtures under
   `test/fixtures/release_configs/` get the updated shape so
   round-trip tests catch regressions.

The schema-versioning rule
(`.claude/rules/python/schema-versioning.md`) governs the
`CURRENT_SCHEMA_VERSION` bump that accompanies each rename PR.

---

## Open question -- pending decisions

- **Soil moisture units** -- mass-based vs volume-based. The
  convention reserves `soil_moisture` as the canonical name; the unit
  decision affects the validator's accepted range and the
  bulk-density input requirement, not the field name itself. Pending
  decision; will be appended here once locked.

If you spot another convention question this doc does not answer,
open an issue with the `2-doc:naming` label and reference this page.

---

## Appendix -- worked example

How a STEBBS archetype block transforms under this convention.
Left = current; right = under this convention.

```yaml
# Current (mixed legacy + first-pass rename)
stebbs:
  archetypes:
    - building_name: residential_terrace
      building_count: 120
      stebbs_height: 7.5
      wall_external_thickness: 0.30
      wall_external_effective_conductivity: 0.6
      wall_external_density: 1800
      wall_external_specific_heat_capacity: 920
      wall_internal_emissivity: 0.93
      heating_setpoint_temperature: 19.0
      cooling_setpoint_temperature: 24.0
      max_heating_power: 8000.0
      max_cooling_power: 6000.0
      hot_water_heating_setpoint_temperature: 55.0
      maximum_hot_water_heating_power: 4000.0
      appliance_profile: [...]
      daylight_control: true
      internal_volume_ratio: 0.3
```

```yaml
# Under this convention
stebbs:
  archetypes:
    - archetype_name: residential_terrace
      archetype_count: 120
      archetype_height: 7.5
      thickness_wall_outer: 0.30
      conductivity_wall_outer: 0.6      # 'effective_' dropped
      density_wall_outer: 1800
      specific_heat_capacity_wall_outer: 920
      emissivity_wall_external: 0.92             # surface property
      emissivity_wall_internal: 0.93             # surface property
      setpoint_temperature_heating_air: 19.0     # qualifier-first: target temperature
      setpoint_temperature_cooling_air: 24.0
      setpoint_temperature_heating_water: 55.0
      max_power_heating_system_air: 8000.0       # qualifier-first: rated capacity
      max_power_cooling_system_air: 6000.0
      max_power_heating_system_water: 4000.0
      profile_appliance: [...]
      daylight_control: true
      ratio_internal_volume: 0.3
```

Notes on the diff:

- `building_name` / `building_count` / `stebbs_height` use the
  `archetype_*` namespace exception (Rule 2).
- `wall_external_*` (bulk-material rows) -> `*_wall_outer`
  (Rule 2 + Specific tokens -- `outer` for layer, distinct from
  `external` for surface).
- `wall_external_emissivity` -> `emissivity_wall_external` (Rule 2
  alone -- surface property keeps `external`).
- `effective_conductivity` -> `conductivity` (Specific tokens).
- `heating_setpoint_temperature` ->
  `setpoint_temperature_heating_air`. "Setpoint temperature" is a
  named target quantity, so the `setpoint` qualifier leads as a unit
  (Rated-capacities-and-setpoints rule); the `air` medium qualifier
  trails to disambiguate from DHW
  (`setpoint_temperature_heating_water`).
- `max_heating_power` -> `max_power_heating_system_air`. "Maximum
  power" is a rated capacity, so the `max` qualifier leads; the
  `air` medium trails.
- `appliance_profile` -> `profile_appliance` (Rule 2 --
  non-physical-quantity, category leads).
- `daylight_control` -- kept as the Reading idiom (the `control_`
  category prefix is not applied to this flag).
- `internal_volume_ratio` -> `ratio_internal_volume` (Rule 2 --
  non-physical-quantity, category leads).

The forcing file under this convention (using aliases per Rule 5):

```
# header (case-insensitive, canonical lowercase shown)
year doy hour minute  tair  rh  u  pres  kdown  rain  wuh  lai
2026  120  10  0      18.5  72  3.1 1013  640    0.0  0.0  3.2
```

With `tair` matching `Tair` case-insensitively, and accessor aliases such as
`air_temperature` and `relative_humidity` registered in `FORCING_REGISTRY`. [fact: git grep -n "\"air_temperature\"" src/supy/data_model/forcing/variables.py && git grep -n "\"relative_humidity\"" src/supy/data_model/forcing/variables.py]
