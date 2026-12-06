# Worked example: nine field families at c5ffa8b

A source adjudication made on 6 Dec 2026 by code reading only: nothing was
built or run, so every verdict below is **inferred, not observed**. Model
source was read at `c5ffa8b`. The families are the 21 path patterns on which
the validator engine predicate and the Phase A pre-check disagreed, listed in
the gap ledger `test/unit/known_activation_parity_gaps.json` (added by
gh#2665, first on master at `81f6618`; it is not in the `c5ffa8b` tree).

How to use it: as calibration. Re-derive one or two families at their SHA
before a sweep and compare.

How it was later corrected: the first adjudication gave one verdict per
family. A cold review of this skill (6 Dec, round 1) showed that several of
those verdicts hide a disagreement on some paths of the family, and that some
consumers had been missed. Each family below gives the original finding, then
a **Correction** where the review found one. The corrections were checked
against the cited code at `c5ffa8b` but are inferred like the rest. The
procedure in `SKILL.md` (A and B recorded separately, directional verdicts per
path and predicate, counterexamples, all entry points) is what the corrections
apply.

Anchors are `path::symbol` where a symbol exists; line numbers hold at
`c5ffa8b` only. Eight line citations were spot-checked when this file was
written; the rest are as the adjudication reported them. Abbreviations: `sh` =
`model.physics.storage_heat` code, `SP` = SPARTACUS on (net radiation code
above 1000), `B/` = `src/suews_bridge/src/`, `F/` = `src/suews/src/`.

## Summary

- Engine agrees with source, Phase A has no gate: E1, E2.
- Phase A agrees on the switch gate but over-includes on zero-fraction
  surfaces (no `sfr` test): P5, P6.
- Phase A under-includes `stebbs.enabled`: P1.
- A consumer the first pass missed: P2 (lumped EHC diagnostics).
- Settled since: P3 emission codes 17 to 19 are rejected by the bridge.
- Phase A under-includes `k`, `rho_cp` under `sh` 0, 1, 3: P7. (The first pass
  called P7 "neither right"; in the skill's terms that is one under-inclusion
  by Phase A, with the engine silent on those Optional fields.)
- Still unsettled: whether method 8's building row of OHM coefficients is
  overwritten (P4).

## E1 `initial_states.<surface>.temperature`, `roofs|walls[i].temperature`

- Found: surface lists read iff `sh == 5` (EHC); the bridge requires all seven
  lists, each of at least `ndepth` values. When `tin` is absent,
  `temperature[0]` also supplies `tin_surf`, used only by EHC. Roof and wall
  lists are read iff EHC and SP; under lumped EHC their temperatures get the
  (C) length check only.
- Outside EHC, `temp_surf` and `tin_surf` have no consumer. The adjudication
  did not record its search; repeat it with
  `git grep -in "temp_surf\|tin_surf" c5ffa8b -- src/suews/src src/suews_bridge`
  (about 150 hits) and check that every kernel use outside type definitions
  is EHC code; bridge hits are parsing, state transfer and tests.
- Anchors: `B/yaml_config.rs` (initial-state parse, lines 4018-4032, 4898,
  5024); `F/suews_ctrl_driver.f95` (EHC call, 2907-2961; initialisation,
  315-318); `F/suews_phys_ehc.f95` 693-705.
- Verdict: engine agrees; Phase A has no gate, so it over-includes outside
  EHC. Settle: paired run at `sh = 1`.
- Lesson: step 3, a parsed value feeding two uses.

## E2 `land_cover.<surface>.waterdist` where `sfr == 0`

- Found: no A. `F/suews_phys_waterdist.f95::ReDistributeWater` moves water
  only when the receiver's fraction is non-zero and weights the contributor by
  its `sfr`; the runoff fraction is used only by water-storage calls that run
  when `sfr > 0` (`F/suews_ctrl_driver.f95` 3619, 3644). The bridge treats
  the field as optional; range, sum and key checks are (C).
- Anchors: `B/yaml_config.rs` 1644-1740; `F/suews_phys_waterdist.f95`
  962-966.
- Verdict: engine agrees. Lesson: step 5, `sfr` weighting.

## P1 `model.physics.stebbs` with STEBBS off

- Found: `parameters` is (C) only: the composed `stebbsmethod` is 0 whatever
  it holds. `capacitance` and `setpoint` are required only when STEBBS is
  active. The kernel calls STEBBS only for `stebbsmethod` 1 or 2
  (`F/suews_ctrl_driver.f95` 2769).
- Side find: `same_albedo_*` and `same_emissivity_*` have no consumer in the
  bridge or the kernel under any setting.
- Anchors: `B/field_renames.rs` 2199-2213; `B/yaml_config.rs` 3739-3758.
- First verdict: "Phase A right".
- **Correction**: `enabled` is the toggle and is always read (A: setting it
  true turns STEBBS on), but `phase_a.py::_is_phase_a_field_inactive` marks
  the whole `model.physics.stebbs` subtree, `enabled` included, inactive when
  the STEBBS code is 0. Phase A under-includes `enabled`; counterexample:
  STEBBS off, path `model.physics.stebbs.enabled`. Phase A agrees on the other
  children.
- Lesson: step 3, a fold of a block into one code; step 7, one verdict per
  path.

## P2 `initial_states.roofs|walls` as blocks

- Found: the list (at least `nlayer` entries) is required iff SP and
  `nlayer > 0`. Facet `tsfc` is required under SP and feeds the SPARTACUS
  call. Facet `temperature`, `soilstore` and `state` are required only under
  EHC and SP.
- Anchors: `B/yaml_config.rs` (facet parse, 2158, 5002-5035);
  `F/suews_ctrl_driver.f95` 2304-2308; `F/suews_phys_ehc.f95` 693.
- First verdict: "Phase A right; the engine over-includes lumped EHC".
- **Correction**: under lumped EHC (`sh == 5`, no SP, `nlayer > 0`) the bridge
  still parses a supplied facet `soilstore` and `state` with
  `parse_optional_numeric` and copies them into the hydro state, and
  `F/suews_ctrl_driver.f95::EHC_update_outputLine`, called whenever EHC is on,
  writes the roof and wall stores to the EHC output. So supplied `soilstore`
  and `state` are A without B under lumped EHC (diagnostic columns). Report
  list presence, temperature and the hydrology leaves as separate paths.
  Settle: a lumped-EHC pair with `nlayer > 0`, diffing the facet store
  columns.
- Lesson: step 5, a skipped physics call settles only its own path.

## P3 biogenic CO2 fields (eight)

- Found: `CO2_biogen` runs only when `emissions >= 11`. In the bridge
  (`B/yaml_config.rs` 1958-1976): beta is required for families 1 and 2 on a
  present surface, family 3 once any vegetation is present, and family 4;
  alpha for families 1 and 2 on a present surface and family 3 once any
  vegetation is present; theta for family 2 on a present surface and family
  3; the enhanced pair on `evetr` in family 3; `resp_a`, `resp_b`, `min_res`
  when the vegetated sum exceeds `0.01_f32` and the surface's `sfr` exceeds
  `0.005_f32` (single-precision thresholds held as `f64`).
- Anchors: `F/suews_ctrl_driver.f95` 1825; `F/suews_phys_biogenco2.f95` 139.
- Verdict: Phase A agrees at method level and over-includes per surface.
- **Correction**: emission codes 17 to 19 are not an open question: the bridge
  rejects them in `B/yaml_config.rs::apply_config_overrides` through
  `is_valid_emissions_method`, before the `>= 11` test. State the thresholds
  in single precision.
- Lesson: step 5, keep the precision the code compares in.

## P4 `ohm_coef`, `ohm_threshold_summer_winter`, `ohm_threshold_wet_dry`

- Found: OHM runs for `sh` 1, 3 (AnOHM spin-up fallback), 6, 7, 8. The
  summer-winter threshold is read on all seven surfaces; the wet-dry threshold
  on the four pervious land surfaces when `soil_store_capacity > 0`. Static
  `ohm_coef` is read for `sh` 1, 3, 8; for 6 and 7 DyOHM or zeros overwrite the
  rows before use (`F/suews_phys_ohm.f95` 246-282). Nothing is read under `sh`
  0 or 5. The bridge requires these regardless of `sfr` (B), while the kernel
  weights by `sfr`: B without A on an absent surface.
- Anchors: `B/yaml_config.rs` 1348-1397; `F/suews_phys_ohm.f95` 661.
- Verdict: Phase A agrees on `sh` (not 0 or 5) for B; over-includes A for
  `ohm_coef` under 6 and 7. Unsettled: method 8's building row.
- Lesson: step 5, an overwrite before use removes A, not B.

## P5 `land_cover.<surface>.snowpack_limit`

- Found: read iff snow is on, the surface is not water, and `sfr > 0`. Only
  consumer: `F/suews_phys_snow.f95::SnowDepletionCurve` (called at line 1111).
  The bridge reads the legacy name `snowpacklimit` (`B/yaml_config.rs` 2687).
- Trap: the snow guard at `F/suews_ctrl_driver.f95` 3580 is commented out; the
  real gate is at line 619.
- First verdict: "Phase A right".
- **Correction**: Phase A tests only the snow switch, not `sfr`; it
  over-includes on an absent surface. Counterexample: snow on,
  `grass.sfr = 0`, path `...land_cover.grass.snowpack_limit`.
- Lesson: step 3, legacy spelling; step 5, commented-out guard.

## P6 `land_cover.<surface>.soil_field_capacity`

- Found: the bridge and the kernel never read it.
  `src/supy/util/_forcing.py::convert_observed_soil_moisture` reads it from
  df_state to turn observed soil moisture into the soil deficit forcing, only
  when the soil moisture switch is 1, on non-water surfaces with `sfr > 0`
  (zero-area surfaces are skipped).
- Anchors: `src/supy/util/_forcing.py` 149, 153, 186, 202.
- First verdict: "Phase A right".
- **Correction**: Phase A tests only the soil moisture switch; it
  over-includes on an absent surface (counterexample: observed soil moisture,
  `bsoil.sfr = 0`). Also record U:
  `src/supy/data_model/core/config.py::SUEWSConfig._validate_soil_observation`
  checks this field before any run.
- Lesson: step 6, a Python consumer and a Python gate.

## P7 `land_cover.<surface>.thermal_layers`

- Found by `sh`: 5 requires all `ndepth` layers of `k`, `rho_cp`, `dz` on all
  seven surfaces; 6 reads layer 1 of each on all surfaces (`OHM_yl_cal`); 7
  the same on non-building surfaces; 8 on buildings only. Under 0, 1 and 3,
  `dz` is unread, but supplied layer-1 `k` and `rho_cp` are A without B: they
  drive the diagnostic DyOHM surface temperature that
  `SUEWS_update_outputLine` writes as `Tsfc_surf_dyohm` in every method.
- Anchors: `B/yaml_config.rs` 3934-3950; `F/suews_ctrl_driver.f95` 1418-1439,
  4855.
- Verdict: Phase A agrees for `sh` 5 to 8 and for `dz`; under-includes `k` and
  `rho_cp` under 0, 1, 3 (its own `_surface_thermal_layer_contract` returns
  `(False, True)` there, but `_is_surface_thermal_layers_active` drops the
  second flag). Settle: paired run at `sh = 1`, diff `Tsfc_surf_dyohm`.
- Lesson: step 5, output routines are consumers; A and B differ.
