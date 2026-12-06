# Traps: code patterns that have misled a reading

Each entry is a pattern in the source that once led, or nearly led, to a wrong
verdict, with one place it occurs. The entries state facts about code, read at
`c5ffa8b` (or at `406a016` on the `read_when` branch where marked); they are
not verdicts about any field. Verdicts belong in the report that applies this
skill, at the revision it pins.

Origin: a code-reading adjudication of nine field families on 6 Dec 2026 (gap
ledger of gh#2665), three cold review rounds of a first draft of this skill,
and its first use, completing the declarations for graph step 2a. Verdicts the
adjudication gave at family level were later found to hide disagreements on
some paths, or to miss consumers, which is why this file keeps the patterns
and not the verdicts.

Re-check an entry at your own revision before relying on it: the code moves.
Each names a symbol or a search that finds it.

## Bridge

- **Helper names mislead.**
  `src/suews_bridge/src/yaml_config.rs::require_optional_doy_i32` returns
  `None` on omission despite its prefix; `::require_anohm_field` takes its own
  `required` flag; some parses reject an absent mapping through an explicit
  `match`. Read the missing-key branch. Search:
  `grep -n "^fn require\|^fn parse_optional" src/suews_bridge/src/yaml_config.rs`.
- **Length checks are minimums.** `::require_list_length` fails only when a
  list is shorter than required ("at least N").
- **The bridge reads legacy names.** `snowpack_limit` is read as
  `snowpacklimit` (search `snowpacklimit` in `yaml_config.rs`); renames live in
  `src/suews_bridge/src/field_renames.rs` and
  `src/supy/data_model/core/field_renames.py`.
- **A block folds into one code.** The `stebbs` block is composed into
  `stebbsmethod`; a child can be parsed and still not change the code.
- **One value feeds two.** When `initial_states.<surface>.tin` is absent, the
  initial-state parse falls back to `temperature[0]` for `tin_surf` (search
  `fallback to temperature[0]` in `yaml_config.rs`).
- **A validity gate sits before the method test.**
  `::apply_config_overrides` rejects unsupported emission codes through
  `::is_valid_emissions_method`, before any `>= 11` test.
- **A name map is not a consumer.** `same_albedo_*` and `same_emissivity_*`
  (STEBBS) appear in `src/suews_bridge/src/field_renames.rs` as flat keys, but
  two readings on 6 Dec found no consumer after the rename. Grep the flat
  spelling, and do not count a rename table as a read.
- **Thresholds keep kernel precision.** The biogenic CO2 requirement
  thresholds are `0.01_f32 as f64` and `0.005_f32 as f64` (search
  `BIO_CO2_VEG_SUM_THRESHOLD`).
- **Optional values are still copied into state.** A supplied facet
  `soilstore` parsed with `parse_optional_numeric` is copied into the hydro
  state (search `soilstore_roof.get_mut`). Whether that copy is a read depends
  on whether the kernel then computes with it; follow it.
- **Loaders differ.** `::load_run_config` (file, used by the engine CLI)
  requires `model.control.output.dir`; `::load_run_config_from_str` does not.

## Kernel

- **Guards can be commented out.** `src/suews/src/suews_ctrl_driver.f95`
  contains `! IF (SnowUse == 1) THEN`; the live gate is
  `IF (config%SnowUse == 1)` elsewhere in the driver. Search both spellings.
- **Output routines are easy to miss.** `::SUEWS_update_outputLine` pushes
  `Tsfc_surf_dyohm`, a quantity computed from thermal-layer inputs, in every
  storage-heat method; `::EHC_update_outputLine`, called whenever EHC is on,
  writes roof and wall stores (`soilstore_roof`, `state_roof`). Whether a
  value reaching them is read depends on whether it changed a computed
  quantity on the way (see the definition in `read_when.py`).
- **Zero fraction is handled in more than one way.**
  `src/suews/src/suews_phys_waterdist.f95::ReDistributeWater` moves water to
  the receiver only when the receiver's `sfr` is non-zero, and otherwise sends
  that share to the contributor's runoff; elsewhere values are weighted by
  `sfr`. Each guards only its own path.
- **Rows are overwritten before use.** In `src/suews/src/suews_phys_ohm.f95`,
  DyOHM branches assign the building rows of `OHM_coef` from computed
  coefficients; which storage-heat methods take which branch is decided by the
  flags around that block.
- **Which arm runs depends on the values.** In
  `src/suews/src/suews_phys_biogenco2.f95`, methods 31 to 36 branch on
  `all_veg_present`, which is true when every vegetation type is present or
  when the evergreen coefficients are all valid values. The first arm uses the
  evergreen (`ivConif`) enhanced pair; only the other arm uses the first
  present vegetation type (`iv_first`). The bridge requires the enhanced pair
  only on `evetr`. Trace which arm the dumped inputs reach before declaring a
  read on another surface.
- **Vendored code is a consumer.** SPARTACUS lives in
  `src/suews/ext_lib/spartacus-surface/`; follow arguments into it.

## Python

- **Python-only consumers exist.** `soil_field_capacity` is read by
  `src/supy/util/_forcing.py::convert_observed_soil_moisture`, not by the
  bridge or the kernel; `SUEWSConfig._validate_soil_observation`
  (`src/supy/data_model/core/config.py`) checks it before any run.
- **Two serialisations.** In `src/supy/_run_rust.py`, in-process runs use
  `_grid_config_jsons` (one JSON document per site, native grid IDs); file
  export uses `config_to_engine_yaml` (fills an omitted output directory).
- **The validator transforms input.** Phase B's
  `validation/pipeline/phase_b.py::adjust_model_dependent_nullification`
  (planner in `validation/pipeline/patches.py`, for example
  `_plan_disabled_stebbs_patches`) can remove or replace values before
  anything downstream reads them.

## Validator predicates

- **Walkers skip whole blocks.**
  `validation/pipeline/phase_a.py::_is_phase_a_field_inactive` marks
  `initial_states.roofs` / `walls` inactive when SPARTACUS is off, and the
  whole `model.physics.stebbs` subtree, `enabled` included, when the STEBBS
  code is 0. A leaf under a skipped block is never asked about.
- **The engine asks before it looks.** `validation/engine.py` calls
  `_is_live_model_field_inactive` before testing whether the value is `None`,
  and the predicate defaults to active: an Optional leaf under a supplied
  parent is "active, reached, omission accepted", not "no opinion".
- **A contract and its use can differ.**
  `validation/pipeline/phase_a.py::_surface_thermal_layer_contract` returns two
  flags; `_is_surface_thermal_layers_active` uses only the first.
- **Unreadable switches.** On the `read_when` branch (`406a016`),
  `ActivationGraph.is_read` returns `None` when a switch it needs is missing
  or malformed; its docstring is the source.
