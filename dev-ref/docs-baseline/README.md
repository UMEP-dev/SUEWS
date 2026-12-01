# Exercise-docs baseline (#2188)

This directory holds the baseline that the #2187 merge check reads: one JSON entry per hand-written documentation page, recording the page's state at a pinned commit so that a later pull request can tell old problems from new ones.
Entries follow the baseline schema (version 1) in `.claude/skills/exercise-docs/references/record-format.md`; a signed-off entry lives at `dev-ref/docs-baseline/<page path>.json`, where the #2187 check reads it.
A drafted entry awaiting sign-off lives at `dev-ref/docs-baseline/drafts/<page path>.json`, outside the path the check reads, so nothing unsigned is counted as coverage.
`inventory.json` lists every page labelled `:doc-source: hand-written` with its classification and baseline state; `test/docs/test_docs_baseline.py` checks the entries and the inventory against the tree.

## Status at a glance

- Inventory commit: `7ec5929c0ad5bbc34433bc3422990d586636e584` (`master` after #2482).
- Hand-written pages: 118 (`git ls-files docs/source` filtered by `read_header` from `docs/source/_ext/doc_source.py`; the two other `.rst` pages are `generated`).
- No executable reader steps: 43 pages. Each has a drafted entry from a static factual check against the code; 23 findings are drafted on 17 of them.
- Executable reader steps: 75 pages, queued below in rank order for full exercise-docs runs (two independent compiles, fresh environment). None has been exercised for this baseline, so none has an entry.
- Signed off: 0 of 118, so no file yet sits where the #2187 check reads baselines. Every drafted entry has `sign_off: null` and every drafted finding has `disposition: null`; both are the maintainer's to fill (see "What a maintainer does next").
  Running the #2187 check's baseline validation over the drafts reports exactly those two missing fields and nothing else.

## Triage

### The bulk API pass (29 Nov 2026)

- Inventory: the 118 hand-written pages at `7a13fc18b741f012737e4e7a6b19a0b129d54251` (`master`, 29 Nov 2026); the set of pages is identical at the inventory commit above.
- Model and route: `claude-opus-5-5` through the Anthropic Message Batches API, one request per page, page text only (no code access), output capped at 8192 tokens.
- Budget: hard cap USD 25.00; actual spend USD 8.45 for 118 of 118 requests, all finishing normally with no errors reported. Per-page cost was recorded (USD 0.023 to 0.209); token counts were not retained.
- Prompt, in short: classify the page, list code facts at risk of drift, list runnable commands and tutorial promises for #2188, and give a priority. The full prompt and the 118 raw responses are kept with the run records outside the repository.
- Limits: the pass did not follow the triage output schema in `record-format.md`, which already existed at its inventory commit; it gives no machine-readable yes/no for executable steps, no line-cited promises and no per-page token usage, so it is not presented here as a schema version 1 triage record and does not by itself meet the triage requirement in `modes.md`.
  It also predates the documentation revisions #2464, #2469, #2475, #2476, #2477, #2478 and #2481, which changed 56 files under `docs/source/`.
  Its output was therefore used only as leads; nothing below is copied from it without being re-checked at the inventory commit.

### Re-classification at the inventory commit (1 Dec 2026, no API spend)

1. A mechanical scan of each page for executable code blocks (`bash`, `shell`, `console`, `python` and similar), interactive prompts, install lines and `suews` CLI commands. Pages with any hit are classed executable.
2. A full read of every remaining page, and of every file it includes, for instructions to run something that the scan cannot see: inline commands, literal blocks and prose instructions to use an API. Any page where that was uncertain is classed executable; uncertainty never counts as "no".
   A prose instruction that tells the reader to act (run the model with a setting, edit a configuration, prepare or fill an input file in a stated way) counts as executable, because the skill compiles it as a reader-inferred step; a stated constraint on a value ("must equal 1", "cannot be negative") and an invitation to contact the project or contribute do not.
   Where that line falls is a judgement; it is listed as a decision for the maintainer in the pull request.
   This moved 35 pages to the executable queue, 18 of them because they include `docs/source/inputs/tables/legacy-banner.txt`, whose `suews convert -i RunControl.nml -o config.yml` instruction is an executable step on every legacy table page that includes it.
3. For each page left with no executable steps, a static check of its code facts (field and option names, defaults, units, file names, commands, cross-references) against the code at the inventory commit, recorded in the entry's `evidence` as repeatable `git grep` / `git show` commands with their result.
   Historical release notes, external links and scientific claims are listed in `untested_scope` rather than checked.
   No compiled SuPy was used, so anything needing a runtime is also in `untested_scope`.
   Each check was made by one reader and is reported, not confirmed; a maintainer or a second reader rerunning the cited commands confirms it.

## Executable pages: exercise queue

These pages need exercise-docs runs under `.claude/skills/exercise-docs/SKILL.md` before they can have entries.
Runs start once the pilots are signed off: #2164 (transition guide) and #2167 / #2483 (Getting Started, a sphinx-gallery tutorial outside this `.rst` inventory).
"Code blocks" is the mechanical count of executable code blocks, a rough step count; inline instructions add to it.

| Rank | Page | Title | Code blocks | Why this rank | Tracking |
|---:|---|---|---:|---|---|
| 1 | `inputs/transition_guide.rst` | Transitioning to YAML-based Configuration | 37 | pilot page for the skill (#2164); its pilot run and sign-off settle the baseline procedure | #2164 |
| 2 | `installation.rst` | Installation | 5 | entry point for every reader: install routes | - |
| 3 | `index.rst` | SUEWS: Surface Urban Energy and Water Balance Scheme | 1 | landing page quick start (pip install) | - |
| 4 | `workflow.rst` | Getting Started | 16 | end-to-end user workflow (prepare, validate, run, inspect) | - |
| 5 | `sub-tutorials/suews-simulation-tutorial.rst` | SUEWSSimulation Tutorial | 12 | user simulation tutorial | - |
| 6 | `inputs/yaml/index.rst` | YAML Configuration Format | 4 | main YAML configuration guide | - |
| 7 | `inputs/yaml/validation.rst` | Validation Tool Reference | 4 | validation workflow every reader runs before a simulation | - |
| 8 | `inputs/converter.rst` | SUEWS Format Converter | 6 | table-to-YAML conversion journey | - |
| 9 | `api/command-line.rst` | Command-Line Tools | 1 | CLI reference overview; CLI help restatements also go to scripts/lint/check_code_text.py | - |
| 10 | `api/python-cli-equivalents/run.rst` | Running SUEWS Simulations | 5 | Python equivalents of the CLI, run | - |
| 11 | `api/python-cli-equivalents/validation.rst` | Configuration Validation | 3 | Python equivalents of the CLI, validate | - |
| 12 | `api/python-cli-equivalents/conversion.rst` | Configuration Conversion | 3 | Python equivalents of the CLI, convert | - |
| 13 | `api/python-cli-equivalents/schema.rst` | Configuration Schema Management | 5 | Python equivalents of the CLI, schema | - |
| 14 | `api/python-cli-equivalents.rst` | Python API for CLI Users | 0 | wrapper including the four pages above; run after them | - |
| 15 | `api/simulation.rst` | `SUEWSSimulation` Class | 1 | SUEWSSimulation API page with runnable example | - |
| 16 | `troubleshooting.rst` | Troubleshooting | 6 | diagnostic commands readers run when a run fails | - |
| 17 | `inputs/forcing-data.rst` | Meteorological Forcing Data | 12 | forcing preparation with code | - |
| 18 | `outputs/index.rst` | Output Files | 1 | reading outputs | - |
| 19 | `outputs/text_format.rst` | Text Format Output | 0 | text output format; prose instructs a continuation workflow | - |
| 20 | `outputs/parquet_format.rst` | Parquet Format Output | 1 | Parquet output with code | - |
| 21 | `outputs/ehc.rst` | EHC coupling and heat diagnostics | 0 | EHC output page; prose instructs API use | - |
| 22 | `inputs/units_migration_guide.rst` | Upgrading Across the Units Change | 12 | units migration with code | - |
| 23 | `inputs/timestamp-convention.rst` | Timestamp Convention | 2 | timestamp convention with code | - |
| 24 | `inputs/surface-data-preparation.rst` | Preparing Surface Characteristics Data | 0 | surface data preparation; one CLI command | - |
| 25 | `api/io-data-structures.rst` | Key IO Data Structures | 9 | I/O data structures with doctest-style examples | - |
| 26 | `data-structures/df_state.rst` | ``df_state`` variables | 1 | df_state reference with one example block | - |
| 27 | `api/converter.rst` | Configuration Converter API | 4 | converter API examples | - |
| 28 | `api/core-functions.rst` | Procedural API migration | 2 | core functions examples | - |
| 29 | `api/knowledge-pack.rst` | Knowledge Pack | 3 | knowledge-pack CLI | - |
| 30 | `inputs/tables/met_input.rst` | Meteorological Input File | 6 | legacy meteorological input with code | - |
| 31 | `inputs/tables/SUEWS_SiteInfo/SUEWS_OHMCoefficients.rst` | SUEWS_OHMCoefficients.txt | 4 | legacy OHM table with code | - |
| 32 | `outputs/legacy_diagnostics.rst` | Legacy Diagnostics | 1 | legacy diagnostics with one shell command | - |
| 33 | `outputs/legacy_text_columns.rst` | Legacy Text Column Reference | 0 | legacy text columns; prose suggests tail/head on the warnings file | - |
| 34 | `integration/wrf-suews.rst` | WRF-SUEWS Coupling | 6 | WRF coupling build steps (external toolchain likely needed) | - |
| 35 | `contributing/contributing.rst` | Contributing Guide | 1 | contributor set-up | - |
| 36 | `contributing/json-output-integration.rst` | JSON Output Format | 5 | contributor JSON output integration | - |
| 37 | `contributing/schema/schema_cli.rst` | Schema Management CLI | 14 | contributor schema CLI | - |
| 38 | `contributing/schema/schema_versioning.rst` | YAML Configuration Schema Versioning | 5 | contributor schema versioning | - |
| 39 | `contributing/schema/schema-developer.rst` | Configuration Schema Development | 2 | contributor schema developer guide | - |
| 40 | `contributing/schema/data_interface_versioning.rst` | Data-interface versioning | 8 | contributor data-interface versioning | - |
| 41 | `benchmark/drift.rst` | Cross-version drift | 1 | benchmark drift tooling | - |
| 42 | `inputs/tables/index.rst` | Table-based Input Files (Legacy Format) | 0 | legacy table index; only executable step is the shared legacy banner's suews convert line | - |
| 43 | `inputs/tables/CBL_input/CBL_input.rst` | CBL input files | 0 | legacy table page; its only executable step is the included legacy-banner.txt instruction 'suews convert -i RunControl.nml -o config.yml', shared with the other legacy table pages | - |
| 44 | `inputs/tables/CBL_input/CBLinput.rst` | CBLinput | 0 | legacy table page; its only executable step is the included legacy-banner.txt instruction 'suews convert -i RunControl.nml -o config.yml', shared with the other legacy table pages | - |
| 45 | `inputs/tables/ESTM_input/ESTM_input.rst` | ESTM input files | 0 | prose instruction to edit configuration (lines 37-38: parameters for unused layers 'should be set to -999') | - |
| 46 | `inputs/tables/Initial_Conditions/Above_ground_state.rst` | Above ground state | 0 | prose instruction to set inputs (line 77: 'set WaterState to a large value') | - |
| 47 | `inputs/tables/Initial_Conditions/Initial_Conditions.rst` | Initial Conditions file | 0 | legacy table page; its only executable step is the included legacy-banner.txt instruction 'suews convert -i RunControl.nml -o config.yml', shared with the other legacy table pages | - |
| 48 | `inputs/tables/Initial_Conditions/Snow_related_parameters.rst` | Snow related parameters | 0 | legacy table page; its only executable step is the included legacy-banner.txt instruction 'suews convert -i RunControl.nml -o config.yml', shared with the other legacy table pages | - |
| 49 | `inputs/tables/Initial_Conditions/Vegetation_parameters.rst` | Vegetation parameters | 0 | legacy table page; its only executable step is the included legacy-banner.txt instruction 'suews convert -i RunControl.nml -o config.yml', shared with the other legacy table pages | - |
| 50 | `inputs/tables/RunControl/File_related_options.rst` | File related options | 0 | legacy table page; its only executable step is the included legacy-banner.txt instruction 'suews convert -i RunControl.nml -o config.yml', shared with the other legacy table pages | - |
| 51 | `inputs/tables/RunControl/Options_related_to_disaggregation_of_input_data.rst` | Options related to disaggregation of input data | 0 | legacy table page; its only executable step is the included legacy-banner.txt instruction 'suews convert -i RunControl.nml -o config.yml', shared with the other legacy table pages | - |
| 52 | `inputs/tables/RunControl/RunControl.rst` | RunControl.nml | 0 | legacy table page; its only executable step is the included legacy-banner.txt instruction 'suews convert -i RunControl.nml -o config.yml', shared with the other legacy table pages | - |
| 53 | `inputs/tables/RunControl/scheme_options.rst` | Scheme options | 0 | legacy table page; its only executable step is the included legacy-banner.txt instruction 'suews convert -i RunControl.nml -o config.yml', shared with the other legacy table pages | - |
| 54 | `inputs/tables/SOLWEIG_input/SOLWEIG_input.rst` | SOLWEIG input files | 0 | prose instruction to prepare inputs (lines 7-8: 'spatial data and a SOLWEIGInput.nml file need to be prepared') | - |
| 55 | `inputs/tables/SOLWEIG_input/SOLWEIGinput.rst` | SOLWEIGinput | 0 | legacy table page; its only executable step is the included legacy-banner.txt instruction 'suews convert -i RunControl.nml -o config.yml', shared with the other legacy table pages | - |
| 56 | `inputs/tables/SS_input/SS_input.rst` | SUEWS-SPARTACUS (SS) input files | 0 | legacy table page; its only executable step is the included legacy-banner.txt instruction 'suews convert -i RunControl.nml -o config.yml', shared with the other legacy table pages | - |
| 57 | `inputs/tables/SUEWS_SiteInfo/Input_Options.rst` | Input Options | 0 | legacy table page; its only executable step is the included legacy-banner.txt instruction 'suews convert -i RunControl.nml -o config.yml', shared with the other legacy table pages | - |
| 58 | `inputs/tables/SUEWS_SiteInfo/SUEWS_AnthropogenicEmission.rst` | SUEWS_AnthropogenicEmission.txt | 0 | legacy table page; its only executable step is the included legacy-banner.txt instruction 'suews convert -i RunControl.nml -o config.yml', shared with the other legacy table pages | - |
| 59 | `inputs/tables/SUEWS_SiteInfo/SUEWS_Irrigation.rst` | SUEWS_Irrigation.txt | 0 | legacy table page; its only executable step is the included legacy-banner.txt instruction 'suews convert -i RunControl.nml -o config.yml', shared with the other legacy table pages | - |
| 60 | `inputs/tables/SUEWS_SiteInfo/SUEWS_Profiles.rst` | SUEWS_Profiles.txt | 0 | legacy table page; its only executable step is the included legacy-banner.txt instruction 'suews convert -i RunControl.nml -o config.yml', shared with the other legacy table pages | - |
| 61 | `inputs/tables/SUEWS_SiteInfo/SUEWS_SiteInfo.rst` | SUEWS Site Information | 0 | legacy table page; its only executable step is the included legacy-banner.txt instruction 'suews convert -i RunControl.nml -o config.yml', shared with the other legacy table pages | - |
| 62 | `inputs/tables/SUEWS_SiteInfo/SUEWS_SiteSelect.rst` | SUEWS_SiteSelect.txt | 0 | prose instructions to prepare the table (line 26: two rows of -9 'should be placed at end of this file'; lines 31-32: 'Ensure the rows ... are arranged') | - |
| 63 | `inputs/tables/SUEWS_SiteInfo/SUEWS_Snow.rst` | SUEWS_Snow.txt | 0 | prose instructions to fill the table and set SnowUse in RunControl.nml (lines 10-13) | - |
| 64 | `inputs/tables/SUEWS_SiteInfo/SUEWS_Soil.rst` | SUEWS_Soil.txt | 0 | legacy table page; its only executable step is the included legacy-banner.txt instruction 'suews convert -i RunControl.nml -o config.yml', shared with the other legacy table pages | - |
| 65 | `inputs/yaml/layer-conventions.rst` | Vertical and Material Layer Conventions | 2 | prose instruction to prepare inputs (lines 81-83: 'Supply five entries for each property ... Use the same order') | - |
| 66 | `inputs/yaml/temporal-profiles.rst` | Temporal Profiles | 0 | prose instruction to prepare inputs (lines 203-204: 'Specify site-specific working-day, holiday, and night-time population density values explicitly') | - |
| 67 | `parameterisations-and-sub-models.rst` | Parameterisations and sub-models within SUEWS | 0 | prose instruction to act (lines 552-560: 'To run SUEWS-SS, set in the YAML configuration: ...'); compiled as reader-inferred steps | - |
| 68 | `version-history/v2026.6.5.rst` | Version 2026.6.5 (released on 5 June 2026) | 0 | release note that tells a present-day reader to run a command | - |
| 69 | `version-history/v2026.4.3.rst` | Version 2026.4.3 (released on 3 April 2026) | 0 | release note that tells a present-day reader to run a command | - |
| 70 | `version-history/v2026.1.28.rst` | Version 2026.1.28 (released on 28 January 2026) | 0 | release note that tells a present-day reader to run a command | - |
| 71 | `version-history/v2025.11.20.rst` | Version 2025.11.20 (released on 20 November 2025) | 3 | release note that tells a present-day reader to run a command | - |
| 72 | `version-history/v2025.10.15.rst` | Version 2025.10.15 (released on 15 October 2025) | 0 | release note that tells a present-day reader to run a command | - |
| 73 | `version-history/v2020a.rst` | Version 2020a (released on 14 May 2020) | 1 | release note that tells a present-day reader to run a command | - |
| 74 | `version-history/v2019a.rst` | Version 2019a (released on 15 November 2019) | 0 | prose instructions to set CBLUse (line 23) and to use SuPy with pandas/xarray (lines 27-28) | - |
| 75 | `version-history/v2012b.rst` | Version 2012b | 0 | prose instruction to edit RunControl.nml (line 22: 'Just delete lines from file') | - |

Ranks follow reader reach: pilot page, then install and the main user journey, then the CLI and Python API, then outputs and inputs reference pages with code, then contributor pages, then legacy table pages whose only step is the shared banner, then release notes newest first.

## Pages with no executable steps: drafted entries

| Page | Drafted findings |
|---|---:|
| `acknowledgement.rst` | 0 |
| `api.rst` | 1 |
| `api/utility-functions.rst` | 0 |
| `benchmark/benchmark_report.rst` | 1 |
| `community_publications.rst` | 0 |
| `contributing/schema/index.rst` | 0 |
| `inputs/index.rst` | 2 |
| `inputs/tables/ESTM_input/ESTMinput.rst` | 1 |
| `inputs/tables/Initial_Conditions/Recent_meteorology.rst` | 2 |
| `inputs/tables/Initial_Conditions/Soil_moisture_states.rst` | 0 |
| `inputs/tables/RunControl/Time_related_options.rst` | 2 |
| `inputs/tables/RunControl/netCDF_related_options.rst` | 0 |
| `inputs/tables/SS_input/SUEWS_SPARTACUS.rst` | 4 |
| `inputs/tables/SUEWS_SiteInfo/SUEWS_BiogenCO2.rst` | 1 |
| `inputs/tables/SUEWS_SiteInfo/SUEWS_Conductance.rst` | 1 |
| `inputs/tables/SUEWS_SiteInfo/SUEWS_NonVeg.rst` | 1 |
| `inputs/tables/SUEWS_SiteInfo/SUEWS_Veg.rst` | 1 |
| `inputs/tables/SUEWS_SiteInfo/SUEWS_Water.rst` | 1 |
| `inputs/tables/SUEWS_SiteInfo/SUEWS_WithinGridWaterDist.rst` | 1 |
| `inputs/tables/SUEWS_SiteInfo/Typical_Values.rst` | 0 |
| `integration/complementary-tools.rst` | 1 |
| `integration/index.rst` | 0 |
| `integration/model-coupling.rst` | 1 |
| `notation.rst` | 0 |
| `references.rst` | 0 |
| `related-softwares/lumps-fraise.rst` | 0 |
| `related-softwares/related_softwares.rst` | 1 |
| `related-softwares/umep.rst` | 0 |
| `related_publications.rst` | 1 |
| `tutorials/README.rst` | 0 |
| `version-history/v2011b.rst` | 0 |
| `version-history/v2012a.rst` | 0 |
| `version-history/v2013a.rst` | 0 |
| `version-history/v2014a.1.rst` | 0 |
| `version-history/v2014a.rst` | 0 |
| `version-history/v2014b.rst` | 0 |
| `version-history/v2016a.rst` | 0 |
| `version-history/v2017a.rst` | 0 |
| `version-history/v2017b.rst` | 0 |
| `version-history/v2018a.rst` | 0 |
| `version-history/v2018b.rst` | 0 |
| `version-history/v2018c.rst` | 0 |
| `version-history/version-history.rst` | 0 |

## Drafted findings awaiting a maintainer

Each finding below is drafted in its page's entry with its quotation and evidence. None has been filed as an issue.

- `api.rst` F01: Says Python equivalents cover all CLI operations; target page covers only validate/convert/run/schema of 11 suews subcommands
- `benchmark/benchmark_report.rst` F01: Report contents described (weighted Performance Score, green/red/gray grid, pair and diurnal plots) differ from the benchmark the repo publishes
- `inputs/index.rst` F01: Page names the YAML file config_suews.yml; no code uses that name and `suews run` with no argument looks for config.yml
- `inputs/index.rst` F02: Page says the table format will be deprecated in future versions; the CLI already marks it deprecated and warns
- `inputs/tables/ESTM_input/ESTMinput.rst` F01: Seven ESTMinput.nml keys are presented as Required model inputs, but no code reads any of them and ESTM (StorageHeatMethod 4) is rejected
- `inputs/tables/Initial_Conditions/Recent_meteorology.rst` F01: Page says an unknown Temp_C0 is set to the first-day mean temperature; the loader leaves this as a TODO with a fixed default of 10
- `inputs/tables/Initial_Conditions/Recent_meteorology.rst` F02: Namelist DaysSinceRain/Temp_C0 values are not carried into the model state: the loader sets all hdd_id entries to 0.0
- `inputs/tables/RunControl/Time_related_options.rst` F01: Page says a missing ResolutionFilesIn defaults to Tstep, but the legacy loader defaults it to 0 and uses it to build the forcing file pattern
- `inputs/tables/RunControl/Time_related_options.rst` F02: ResolutionFilesInESTM is described as a resolution SUEWS disaggregates, but no code reads it at the pinned commit (ESTM is rejected)
- `inputs/tables/SS_input/SUEWS_SPARTACUS.rst` F01: Page names the layer-count option nlayers; the legacy GridLayout namelist and df_state key is nlayer
- `inputs/tables/SS_input/SUEWS_SPARTACUS.rst` F02: nlayers maximum is pointed at the soil code in SUEWS_Soil.txt; the code caps nlayer at 15 (SPARTACUS limit), unrelated to soil
- `inputs/tables/SS_input/SUEWS_SPARTACUS.rst` F03: Options veg_fsd and veg_contact_fraction are not input keys; the namelist/data-model keys are veg_fsd_const and veg_contact_fraction_const
- `inputs/tables/SS_input/SUEWS_SPARTACUS.rst` F04: Options roof_albedo/wall_albedo/roof_emissivity/wall_emissivity are Fortran locals; the GridLayout input keys are alb_roof/alb_wall/emis_roof/emis_wall
- `inputs/tables/SUEWS_SiteInfo/SUEWS_BiogenCO2.rst` F01: Source comment says csv-table is regenerated by each build; conf.py regenerates it only on Read the Docs (READTHEDOCS=True)
- `inputs/tables/SUEWS_SiteInfo/SUEWS_Conductance.rst` F01: Source comment says the CSV is regenerated by every build; conf.py regenerates it only when READTHEDOCS=True
- `inputs/tables/SUEWS_SiteInfo/SUEWS_NonVeg.rst` F01: Maintainer comment says the CSV is regenerated by each build; conf.py regenerates it only on Read the Docs builds
- `inputs/tables/SUEWS_SiteInfo/SUEWS_Veg.rst` F01: Source comment says csv-table is regenerated by each build; conf.py regenerates it only on Read the Docs (READTHEDOCS=True)
- `inputs/tables/SUEWS_SiteInfo/SUEWS_Water.rst` F01: Source comment says csv-table is regenerated by each build; conf.py regenerates it only on Read the Docs (READTHEDOCS=True)
- `inputs/tables/SUEWS_SiteInfo/SUEWS_WithinGridWaterDist.rst` F01: Source comment says the CSV is regenerated by every build; conf.py regenerates it only when READTHEDOCS=True
- `integration/complementary-tools.rst` F01: Label complementary_tools is defined twice (this page and orphan related-softwares/related_softwares.rst), so refs to it are ambiguous
- `integration/model-coupling.rst` F01: Page names suews_cal_tstep as SuPy's direct route to the kernel; no such SuPy symbol exists (the Python driver was removed in #1209)
- `related-softwares/related_softwares.rst` F01: Label complementary_tools is defined twice (here and integration/complementary-tools.rst); duplicate definition, no :ref: referrers at the pin
- `related_publications.rst` F01: Claims reverse-chronological order, but the sort compares month as a string, so Oct-Dec entries fall below Feb-Sep entries of the same year

## Leads on queued pages

6 pages with drafted findings were statically checked before they were moved to the executable queue. Their drafted findings are not in any entry; they are leads for the page's exercise run and are listed here so they are not lost. Pages moved without findings are not listed.

- `inputs/tables/SOLWEIG_input/SOLWEIG_input.rst` (rank 54) F01: SOLWEIG switch is named SOLWEIGout; the legacy RunControl key is SOLWEIGUse
- `inputs/tables/SOLWEIG_input/SOLWEIG_input.rst` (rank 54) F02: Page says SOLWEIG runs when enabled and needs a SOLWEIG input namelist; no code calls SOLWEIG or reads that file or the switch
- `inputs/tables/SUEWS_SiteInfo/Input_Options.rst` (rank 57) F01: AnthropogenicCode coefficients are said to be used only for EmissionsMethod 1, 2; code also uses them for 3 and 4-6 (and CO2 combos 11-46)
- `inputs/tables/SUEWS_SiteInfo/Input_Options.rst` (rank 57) F02: AnOHM_Cp unit given as J m-3; code states J m-3 K-1
- `inputs/tables/SUEWS_SiteInfo/Input_Options.rst` (rank 57) F03: AnOHM_Kk unit given as W m K-1; code states W m-1 K-1
- `inputs/tables/SUEWS_SiteInfo/Input_Options.rst` (rank 57) F04: AnOHM_Ch unit given as dimensionless [-]; data model and Fortran state J m-3 K-1
- `inputs/tables/SUEWS_SiteInfo/Input_Options.rst` (rank 57) F05: gsModel.csv offers codes 3 and 4 (4 recommended); YAML data model and checker accept only 1 and 2
- `inputs/tables/SUEWS_SiteInfo/Input_Options.rst` (rank 57) F06: alpha (BiogenCO2) described as 'Not in use' but the code uses it in the rectangular-hyperbola and Bellucco photosynthesis branches
- `inputs/tables/SUEWS_SiteInfo/Input_Options.rst` (rank 57) F07: theta (BiogenCO2) described as 'Not in use' but the code uses it in the Bellucco local photosynthesis branch
- `inputs/tables/SUEWS_SiteInfo/Input_Options.rst` (rank 57) F08: fcld forcing column given in tenths; code defines it as a 0-1 fraction and range-checks 0..1
- `inputs/tables/SUEWS_SiteInfo/Input_Options.rst` (rank 57) F09: snow forcing column described as snowfall [mm]; code defines it as observed snow-cover fraction (0-1)
- `inputs/tables/SUEWS_SiteInfo/Input_Options.rst` (rank 57) F10: SoilDensity given in kg m-3; data model field soil_density (mapped straight from soildensity) is in g cm-3
- `inputs/tables/SUEWS_SiteInfo/Input_Options.rst` (rank 57) F11: RadMeltFactor unit given as mm W-1 h-1; data model states mm W-1 m2 h-1
- `inputs/tables/SUEWS_SiteInfo/Input_Options.rst` (rank 57) F12: Observed lai forcing unit given as m-2 m-2; code states m2 m-2
- `inputs/tables/SUEWS_SiteInfo/SUEWS_SiteSelect.rst` (rank 62) F01: Table row 87 names WithinGridBSoilCode, but the table loader and the sample file use WithinGridUnmanBSoilCode
- `inputs/tables/SUEWS_SiteInfo/SUEWS_SiteSelect.rst` (rank 62) F02: Source comment says the CSV is regenerated by every build; conf.py regenerates it only when READTHEDOCS=True
- `inputs/yaml/layer-conventions.rst` (rank 65) F01: Warning says validator does not enforce five-entry thermal_layers and short arrays pass; code now rejects short arrays the method reads, at load
- `parameterisations-and-sub-models.rst` (rank 67) F01: Outer-iteration stop rule given as 0.05 K unconditionally; EHC uses 0.01 K (implicit, the EHC default) and an added QH test
- `parameterisations-and-sub-models.rst` (rank 67) F02: Shortwave vegetation SSA 'default' given as 0.46; the data-model default for veg_ssa_sw is 0.5 (0.46 is the sample_config and converter-template value)
- `parameterisations-and-sub-models.rst` (rank 67) F03: Longwave vegetation SSA 'default' given as 0.06; the data-model default for veg_ssa_lw is 0.5 (0.06 is the sample_config and converter-template value)
- `version-history/v2019a.rst` (rank 74) F01: Hyperlink `canyon profile module <rsl_mod>`_ is an embedded relative URI, not a :ref: to the rsl_mod label, so it points at a non-existent page

## What a maintainer does next

1. For each drafted finding, file an issue and set `disposition` to `{"issue": "<issue URL>"}`, or decline it and set `disposition` to `{"declined": "<reason>"}`.
2. When the entry is accepted, set `sign_off` to `{"maintainer": "<GitHub login>", "evidence": "<durable approval record, for example the review or comment URL>"}`, move the file from `drafts/` to the same path directly under `dev-ref/docs-baseline/`, and change the page's `baseline_state` in `inventory.json` from `drafted-pending-sign-off` to `signed-off`.
3. As each executable page is exercised, add its entry (`status: exercised`, with its `cache_key`) and change its `baseline_state`; a page that cannot be run gets a `blocked` entry with its reason and untested scope.

## Keeping the baseline current

`test/docs/test_docs_baseline.py` recomputes each entry's `page_hash` from the committed bytes (`git show HEAD:<path>`) of the page and the files it draws text from: `include`, `literalinclude` and `:file:` options such as `csv-table`.
The #2187 checker as proposed discovers only `include` and `literalinclude` dependencies when it selects pages; it hashes whatever sources a report lists, so a report that also lists `:file:` sources reproduces these hashes.
A page with no executable steps has no compiled journey and so no directed prerequisites; prerequisite pages enter the hash only for exercised entries, through their run's source list.
A pull request that edits a page with an entry, or a file it includes, therefore has to refresh that entry; under #2187 that refresh happens with the page change's own exercise-docs report and sign-off.
A pull request that adds or removes a hand-written page has to add or remove its row in `inventory.json`.
