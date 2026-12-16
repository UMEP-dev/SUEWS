# Maintainers

This directory assigns roles to people. Other files refer to roles and link here.

## Maintainers

Sue Grimmond ([@suegrimmond](https://github.com/suegrimmond)) and Ting Sun ([@sunt05](https://github.com/sunt05)) share responsibility for SUEWS.

- **Science maintainer**: Sue Grimmond (`@suegrimmond`).
  Has the final say on model physics, parameterisations and disputed scientific questions.
- **Software maintainer**: Ting Sun (`@sunt05`).
  Decides on architecture, user-facing design, process and agent instructions. Leads day-to-day work with agent assistance, including implementation, review, documentation, examples and integration. Merges changes and updates this directory when people or schemes change.

Elsewhere, "a maintainer" means the software maintainer unless a scientific question is in doubt or disputed.

## Module contacts and scientific decisions

The software maintainer signs off by default, including for unlisted modules. The exceptions cover changes to **STEBBS physics or behaviour** and to **DyOHM physics or behaviour**. [decision: Ting Sun, 2026-12-15] Follow the [physics evidence rules](.claude/rules/physics-change-evidence.md) and [review process](dev-ref/REVIEW_PROCESS.md).

For a specific scientific question, ask the relevant contact directly with the equation or assumption, paper, code and evidence. Consultation is advisory and cannot replace required sign-off. Continue independent work while a question is open. Agree tasks separately with contributors. Taking on a task does not transfer module ownership.

Ting coordinates questions without a current specialist. As a guide, ask Sue about established formulations and Ting about developments from around 2017-2018 onwards. Apply this to the formulation within each scheme. [decision: Ting Sun, 2026-12-11]

Tables group schemes by process. Labels start with `2-module:` and paths are relative to `src/suews/src/` unless stated otherwise. Use both `ohm` and `dyohm` labels for shared flux assembly.

### Radiation

| Module / scheme | Label suffix | Implementation | Who to ask and when |
|---|---|---|---|
| BEERS | `beers` | `suews_phys_beers.f95` | Fredrik Lindberg ([@biglimp](https://github.com/biglimp)) for canyon geometry, shading assumptions, directional radiation and empirical surface temperatures. |
| NARP | `narp` | `suews_phys_narp.f95` | Longwave assumptions, albedo treatment and interpretation of legacy radiation options. Sue for established formulations, Ting for newer ones. |
| SPARTACUS | `spartacus` | `suews_phys_spartacus.f95`, `suews_type_spartacus.f95`, `src/suews/ext_lib/spartacus-surface/` | Ting leads integration and seeks radiative transfer advice as needed. Ask Yiqing Liu ([@yiqing1021](https://github.com/yiqing1021)) about facades, windows and STEBBS coupling, and Vitor Lavor ([@vitorlavor](https://github.com/vitorlavor)) about vegetation temperatures in RSL profiles. |

### Heat storage, buildings and emissions

| Module / scheme | Label suffix | Implementation | Who to ask and when |
|---|---|---|---|
| OHM | `ohm` | `suews_phys_ohm.f95` | Empirical storage-heat coefficients, their transitions and hysteresis. Sue for established formulations, Ting for newer ones. |
| DyOHM | `dyohm` | `suews_phys_dyohm.f95` (coefficients and temperature) and `suews_phys_ohm.f95` (shared flux assembly) | **Sign-off required from** Yiqing Liu ([@yiqing1021](https://github.com/yiqing1021)) before merging changes to DyOHM physics or behaviour, including dynamic coefficients, material layers, the conductive temperature profile and the building/non-building split in methods 6/7/8. |
| AnOHM | `anohm` | `suews_phys_anohm.f95` | Ting for analytical coefficients, forcing assumptions and applicability. |
| EHC | `ehc` | `suews_phys_ehc.f95` | Ting for heat-conduction boundary conditions and lumped versus facet-resolved surface coupling. |
| STEBBS | `stebbs` | `suews_phys_stebbs.f95` | **Sign-off required from** Yiqing Liu ([@yiqing1021](https://github.com/yiqing1021)) before merging changes to STEBBS physics or behaviour, including building heat balances, controls and energy exchange. Denise Hertwig ([@denisehertwig](https://github.com/denisehertwig)) can advise. |
| Anthropogenic heat and emissions | `anthro` | `suews_phys_anthro.f95` and, for method 7, `SUEWS_cal_Qs` in `suews_ctrl_driver.f95` | Sue for established SAHP, population density, heating and cooling degree days, traffic and metabolism. Ting for new schemes and the link between heat and CO2 emissions. Yiqing Liu ([@yiqing1021](https://github.com/yiqing1021)) for grid-scale heat from STEBBS energy use (`EmissionsMethod = 7`). |

### Water and snow

| Module / scheme | Label suffix | Implementation | Who to ask and when |
|---|---|---|---|
| Water distribution | `waterdist` | `suews_phys_waterdist.f95` | Drainage, redistribution, soil-water accounting and irrigation assumptions. Sue for established formulations, Ting for newer ones. |
| Evaporation | `evap` | `suews_phys_evap.f95` | Wet/dry transitions, interception evaporation and the modified Penman-Monteith formulation. Sue for established formulations, Ting for newer ones. |
| Snow | `snow` | `suews_phys_snow.f95` | Ask Leena Jarvi ([@ljarvi](https://github.com/ljarvi)) first about snow mass and energy budgets, precipitation partition, melt and liquid water transfer. Minttu Havu ([@havum](https://github.com/havum)) can also advise. |

### Vegetation and carbon

| Module / scheme | Label suffix | Implementation | Who to ask and when |
|---|---|---|---|
| LAI phenology (GDD/SDD) | `lai` | `suews_phys_lai.f95` | Flynn Ames ([@FlynnAmes](https://github.com/FlynnAmes)) for GDD/SDD accumulation and resets, growth, senescence and parameter suitability across vegetation types and climates. |
| Biogenic CO2 | `biogenco2` | `suews_phys_biogenco2.f95` | Ask Minttu Havu ([@havum](https://github.com/havum)) first, especially about conductance and photosynthesis. Leena Jarvi ([@ljarvi](https://github.com/ljarvi)) can advise on legacy formulations, soil respiration and snow effects on vegetation. |

### Turbulent exchange and profiles

| Module / scheme | Label suffix | Implementation | Who to ask and when |
|---|---|---|---|
| Atmospheric stability | `atmmoiststab` | `suews_phys_atmmoiststab.f95` | Vitor Lavor ([@vitorlavor](https://github.com/vitorlavor)) for Monin-Obukhov stability functions, low-wind limits, free convection and consistency with RSL profiles and aerodynamic resistance. |
| Resistance | `resist` | `suews_phys_resist.f95` | Vitor Lavor ([@vitorlavor](https://github.com/vitorlavor)) for aerodynamic and boundary-layer resistance and roughness. Sue for established vegetation resistance and Jarvis conductance. Ting for newer conductance schemes. |
| RSL Profiles | `rslprof` | `suews_phys_rslprof.f95` | Vitor Lavor ([@vitorlavor](https://github.com/vitorlavor)) for within-canopy wind, temperature and humidity profiles, roughness-sublayer corrections and consistency with surface fluxes. |
| LUMPS | `lumps` | `suews_phys_lumps.f95` | Available-energy partition and applicability of the empirical coefficients. Sue for established formulations, Ting for newer ones. |

### Daily state

| Module / scheme | Label suffix | Implementation | Who to ask and when |
|---|---|---|---|
| Daily state | `dailystate` | `suews_phys_dailystate.f95` | Ting for day boundaries, resets and transfers between schemes. Sue for irrigation demand and how LAI affects albedo, canopy storage and porosity. |

### Cross-module questions

The maintainers coordinate model-wide questions. For coupling, ask the contacts for the affected schemes. For example, ask Ting about direct and diffuse shortwave partitioning in the SPARTACUS wrapper and driver, Yiqing Liu about STEBBS forcing and Fredrik Lindberg about the separate BEERS calculation.

## Inactive modules

These modules are outside the build. Agree on scientific scope and support before reactivation.

| Module | Recovery notes |
|---|---|
| BLUEWS (disabled) | [BLUEWS](dev-ref/BLUEWS_REACTIVATION.md) |
| ESTM (disabled) | [ESTM](dev-ref/ESTM_REACTIVATION.md) |
| SOLWEIG (disabled) | [SOLWEIG](dev-ref/SOLWEIG_REACTIVATION.md) |
