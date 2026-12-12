# Maintainers

The one place where roles in this repository are tied to people.
Every other file names the role and points here; it does not name the person.
When someone takes over a role, this is the only file that changes.

## Maintainers

Sue Grimmond ([@suegrimmond](https://github.com/suegrimmond)) and Ting Sun ([@sunt05](https://github.com/sunt05)) retain overall responsibility for SUEWS.

- **Science maintainer**: Sue Grimmond (`@suegrimmond`).
  Final decision on scientific questions: model physics, parameterisations, and what is scientifically acceptable.
- **Software maintainer**: Ting Sun (`@sunt05`).
  Final decision on software, architecture, user-facing design, process and agent instructions, and day-to-day maintenance and merging.

Routine implementation, review, documentation, examples and integration are handled by the software maintainer, with agent assistance. Specific development tasks can be assigned to contributors without transferring responsibility for a whole module. The science maintainer has the final say when a scientific question is in doubt or disputed. "A maintainer" in any other file means the software maintainer unless the question is one of those.

## Module contacts and scientific decisions

Day-to-day sign-off falls to the software maintainer, including for modules not listed below. The STEBBS entry below specifies when the owner must sign off. The evidence and sign-off requirements in [physics-change-evidence.md](.claude/rules/physics-change-evidence.md) still apply. Consultation does not add another approval gate or replace required sign-off. Review requests are made by hand as described in [REVIEW_PROCESS.md](dev-ref/REVIEW_PROCESS.md).

Use this directory when a specific equation, physical assumption, parameterisation choice or interpretation of a paper needs discussion. Bring the question, the relevant paper and code, and the evidence already available. Routine software work does not need a separate expert for each module.

Where no current specialist is listed, Ting coordinates scientific questions. Ask Sue about long-established formulations and Ting about scientific developments from around 2017-2018 onwards. Apply this distinction to the formulation itself, including for Evaporation, LUMPS, OHM, NARP and water distribution. Ting covers AnOHM and EHC. [decision: Ting Sun, 2026-12-11]

Consultation is requested when a concrete scientific question arises; it is not a standing dependency for routine development. Continue work that does not depend on an unresolved scientific decision. A consultation contact is not a new sign-off requirement or a commitment to take on implementation work. Specific new assignments are agreed with the person concerned.

File names below are relative to `src/suews/src/` unless stated otherwise. Module labels use the `2-module:` prefix. LAI and Daily state have separate files and labels. OHM and DyOHM have separate files and scheme labels; use both labels when shared flux assembly changes. These groups follow physical processes, not execution order or priority.

### Radiation

| Module / scheme | Label suffix | Implementation | Key scientific question | Who to ask |
|-----------------|--------------|----------------|-------------------------|------------|
| BEERS | `beers` | `suews_phys_beers.f95` | Canyon geometry, shading assumptions, directional radiation and empirical surface temperatures | Fredrik Lindberg ([@biglimp](https://github.com/biglimp)) |
| NARP | `narp` | `suews_phys_narp.f95` | Longwave assumptions, albedo treatment and interpretation of legacy radiation options | Sue for established formulations, Ting for newer developments |
| SPARTACUS | `spartacus` | `suews_phys_spartacus.f95`, `suews_type_spartacus.f95`, `src/suews/ext_lib/spartacus-surface/` | Canopy radiative transfer and SUEWS coupling; facade/window properties; vegetation temperatures | Ting Sun ([@sunt05](https://github.com/sunt05)) leads SPARTACUS and seeks specialist advice on radiative transfer as needed. Consult Yiqing Liu ([@yiqing1021](https://github.com/yiqing1021)) on facades, windows and STEBBS coupling, and Vitor Lavor ([@vitorlavor](https://github.com/vitorlavor)) on how vegetation temperatures couple to RSL profiles. |

### Heat storage, buildings and emissions

| Module / scheme | Label suffix | Implementation | Key scientific question | Who to ask |
|-----------------|--------------|----------------|-------------------------|------------|
| OHM | `ohm` | `suews_phys_ohm.f95` | Empirical storage-heat coefficients, their transitions and hysteresis | Sue for established formulations, Ting for newer developments |
| DyOHM | `dyohm` | `suews_phys_dyohm.f95` (coefficients and temperature); `suews_phys_ohm.f95` (shared flux assembly) | Dynamic coefficients, material-layer assumptions and methods 6/7/8 building/non-building partition | Yiqing Liu ([@yiqing1021](https://github.com/yiqing1021)) |
| AnOHM | `anohm` | `suews_phys_anohm.f95` | Analytical coefficients, forcing assumptions and applicability | Ting Sun ([@sunt05](https://github.com/sunt05)) |
| EHC | `ehc` | `suews_phys_ehc.f95` | Heat-conduction boundary conditions and lumped versus facet-resolved surface coupling | Ting Sun ([@sunt05](https://github.com/sunt05)) |
| STEBBS | `stebbs` | `suews_phys_stebbs.f95` | Building heat balances, controls, thermal properties and energy exchange with SUEWS | **Sign-off required from** Yiqing Liu ([@yiqing1021](https://github.com/yiqing1021)) before merging any change to STEBBS physics or behaviour. Consult Denise Hertwig ([@denisehertwig](https://github.com/denisehertwig)) for additional advice as needed. |
| Anthropogenic heat and emissions | `anthro` | `suews_phys_anthro.f95` and, for method 7, `SUEWS_cal_Qs` in `suews_ctrl_driver.f95` | Empirical heat fluxes and emissions, heat and CO2 coupling, and grid-scale building heat | Ask Sue about established SAHP formulations, population density, heating and cooling degree days, traffic and metabolism. Ask Ting about new parameterisations and how anthropogenic heat and CO2 emissions are calculated together. Consult Yiqing Liu ([@yiqing1021](https://github.com/yiqing1021)) on converting STEBBS building energy use to grid-scale heat flux (`EmissionsMethod = 7`). |

### Water and snow

| Module / scheme | Label suffix | Implementation | Key scientific question | Who to ask |
|-----------------|--------------|----------------|-------------------------|------------|
| Water distribution | `waterdist` | `suews_phys_waterdist.f95` | Drainage, redistribution, soil-water accounting and irrigation assumptions | Sue for established formulations, Ting for newer developments |
| Evaporation | `evap` | `suews_phys_evap.f95` | Wet/dry transitions, interception evaporation and the modified Penman-Monteith formulation | Sue for established formulations, Ting for newer developments |
| Snow | `snow` | `suews_phys_snow.f95` | Snow mass/energy budgets, precipitation partition, melt and liquid-water transfer | Leena Jarvi ([@ljarvi](https://github.com/ljarvi)); Minttu Havu ([@havum](https://github.com/havum)) for additional advice when needed |

### Vegetation and carbon

| Module / scheme | Label suffix | Implementation | Key scientific question | Who to ask |
|-----------------|--------------|----------------|-------------------------|------------|
| LAI phenology (GDD/SDD) | `lai` | `suews_phys_lai.f95` | GDD/SDD accumulation and resets, leaf growth and senescence equations, and parameter suitability across vegetation types and climates | Flynn Ames ([@FlynnAmes](https://github.com/FlynnAmes)) |
| Biogenic CO2 | `biogenco2` | `suews_phys_biogenco2.f95` | Photosynthesis, respiration and conductance-based CO2 formulations | Ask Minttu Havu ([@havum](https://github.com/havum)) first, particularly about how surface conductance affects photosynthesis. Consult Leena Jarvi ([@ljarvi](https://github.com/ljarvi)) as needed on earlier formulations, soil respiration and the effect of snow cover on active vegetation. |

### Turbulent exchange and profiles

| Module / scheme | Label suffix | Implementation | Key scientific question | Who to ask |
|-----------------|--------------|----------------|-------------------------|------------|
| Atmospheric stability | `atmmoiststab` | `suews_phys_atmmoiststab.f95` | Monin-Obukhov stability functions, low-wind limits, free convection and consistency with RSL profiles and aerodynamic resistance | Vitor Lavor ([@vitorlavor](https://github.com/vitorlavor)) |
| Resistance | `resist` | `suews_phys_resist.f95` | Aerodynamic and boundary-layer resistance, roughness and vegetation surface conductance | Consult Vitor Lavor ([@vitorlavor](https://github.com/vitorlavor)) on aerodynamic resistance, boundary-layer resistance and roughness. Ask Sue about established vegetation resistance and Jarvis-type conductance formulations, and Ting about newer conductance schemes. |
| RSL Profiles | `rslprof` | `suews_phys_rslprof.f95` | Within-canopy wind, temperature and humidity profiles, roughness-sublayer corrections and consistency with surface fluxes | Vitor Lavor ([@vitorlavor](https://github.com/vitorlavor)) |
| LUMPS | `lumps` | `suews_phys_lumps.f95` | Available-energy partition and applicability of the empirical coefficients | Sue for established formulations, Ting for newer developments |

### Daily state

| Module / scheme | Label suffix | Implementation | Key scientific question | Who to ask |
|-----------------|--------------|----------------|-------------------------|------------|
| Daily state | `dailystate` | `suews_phys_dailystate.f95` | Daily accumulation and resets, irrigation budgets and seasonal vegetation properties | Ask Ting about day boundaries, state updates and data passed between schemes. Ask Sue about established assumptions for irrigation demand and how LAI affects albedo, canopy storage capacity and porosity. |

### Cross-module questions

The maintainers coordinate model-wide scientific questions. For a question about how two schemes interact, consult the relevant contacts for those schemes.

Direct/diffuse shortwave partitioning lives in the SPARTACUS wrapper and driver, with a separate calculation in BEERS. Consult Yiqing Liu for the STEBBS forcing interpretation, Ting Sun for the SPARTACUS integration and Fredrik Lindberg for the BEERS formulation as relevant to the question.

### Keeping the directory current

Historical authorship alone is not a reason to add a contact. Keep the directory aligned with current participation and the maintainers' routing decisions. When a specialist is no longer available, route the work to Ting, or to Sue for a legacy scientific formulation, rather than retaining an unusable contact or leaving the role empty.

## Inactive modules

ESTM, SOLWEIG and BLUEWS are outside the current active build and are not part of the active consultation directory. Any reactivation proposal must establish its scientific scope and support before assigning new work. Recovery records remain available: [ESTM](dev-ref/ESTM_REACTIVATION.md), [SOLWEIG](dev-ref/SOLWEIG_REACTIVATION.md), [BLUEWS](dev-ref/BLUEWS_REACTIVATION.md).
