# Worked example: nine field families at c5ffa8b

Source adjudication made on 6 Dec 2026 at commit `c5ffa8b` (master), by code
reading only: nothing was built or run, so every verdict below is **inferred,
not observed**. The families are the 21 path patterns on which the validator
engine predicate and the Phase A pre-check disagreed (gap ledger of gh#2665,
`test/unit/known_activation_parity_gaps.json`).

Use these as calibration: re-derive one or two at their SHA before a sweep,
and compare. Line numbers hold at `c5ffa8b` only; the symbols are the anchors.
Eight of the citations were spot-checked against `c5ffa8b` when this file was
written; the rest are as the adjudication reported them.
Abbreviations: `sh` = `model.physics.storage_heat` code, `SP` = SPARTACUS
(net radiation code above 1000), `B/` = `src/suews_bridge/src/`, `F/` =
`src/suews/src/`.

## Verdict summary

- Engine right: E1, E2.
- Phase A right: P1 to P6.
- Neither: P7.
- Unsettled: whether emission codes 17 to 19 are rejected before the bridge
  (P3); whether method 8's building row of OHM coefficients is overwritten
  (P4).

## E1 `initial_states.<surface>.temperature`, `roofs|walls[i].temperature`

- Found: surface lists read iff `sh == 5` (EHC); the bridge requires all seven
  lists, of length `ndepth`. When `tin` is absent, `temperature[0]` also
  supplies `tin_surf`, used only by EHC. Roof and wall lists read iff EHC and
  SP; under lumped EHC they get the (C) length check only.
- Outside EHC, `temp_surf` and `tin_surf` have no consumer (case-insensitive
  grep finds only the EHC call and EHC initialisation).
- Cites: `B/yaml_config.rs` 4018-4032, 4898, 5024;
  `F/suews_ctrl_driver.f95` 315-318, 2907-2961; `F/suews_phys_ehc.f95`
  693-705.
- Verdict: engine right; the pre-check has no gate. Settle: paired run at
  `sh = 1`.
- Step that decided it: 4 (one parsed value feeding two uses).

## E2 `land_cover.<surface>.waterdist` where `sfr == 0`

- Found: never read. `ReDistributeWater` weights the contributor by
  `sfr = 0`; its runoff fraction is used only by the water-storage calls,
  which run only when `sfr > 0`. Bridge treats it as optional; range, sum and
  key checks are (C).
- Cites: `B/yaml_config.rs` 1644-1740; `F/suews_phys_waterdist.f95` 962-966;
  `F/suews_ctrl_driver.f95` 3619, 3644.
- Verdict: engine right. Step: 5 (`sfr` weighting).

## P1 `model.physics.stebbs` with STEBBS off

- Found: `enabled` is the toggle, so it is read. `parameters` is (C) only:
  the composed `stebbsmethod` is 0 whatever it holds. `capacitance` and
  `setpoint` are required only when STEBBS is active. The kernel calls STEBBS
  only for `stebbsmethod` 1 or 2.
- Side find: `same_albedo_*` and `same_emissivity_*` have no consumer in the
  bridge or the kernel under any setting.
- Cites: `B/field_renames.rs` 2199-2213; `B/yaml_config.rs` 3739-3758;
  `F/suews_ctrl_driver.f95` 2769.
- Verdict: Phase A right. Step: 3 (fold of a block into one code).

## P2 `initial_states.roofs|walls` as blocks

- Found: the list (length `nlayer`) is required iff SP and `nlayer > 0`.
  Facet `tsfc` is required under SP and feeds the SPARTACUS call. Facet
  `temperature`, `soilstore` and `state` are read only under EHC and SP;
  under lumped EHC the bridge only length-checks the list, which is (C).
- Cites: `B/yaml_config.rs` 2158, 5002-5017; `F/suews_ctrl_driver.f95`
  2304-2308; `F/suews_phys_ehc.f95` 693.
- Verdict: Phase A right; the engine over-includes lumped EHC (fields are
  Optional, so the engine never requires them). Confidence medium-high for
  `tsfc` (SPARTACUS internals not traced).

## P3 biogenic CO2 fields (eight)

- Found: `CO2_biogen` runs only when `emissions >= 11`. Families 1x and 2x
  read alpha and beta on vegetated surfaces with `sfr > 0`; theta in family
  2x (`sfr > 0`) and 3x; family 3x reads alpha, beta and theta on all
  vegetated surfaces once any is present, plus the enhanced pair on `evetr`;
  family 4x reads beta. `resp_a`, `resp_b`, `min_res` are read when the
  vegetated sum exceeds 0.01 and that surface's `sfr > 0.005`.
- Cites: `B/yaml_config.rs` 1958-1976; `F/suews_ctrl_driver.f95` 1825;
  `F/suews_phys_biogenco2.f95` 139.
- Verdict: Phase A right at method level, conservative per surface. Engine has
  no opinion (Optional). Unsettled: codes 17 to 19 (bridge tests `>= 11`).

## P4 `ohm_coef`, `ohm_threshold_summer_winter`, `ohm_threshold_wet_dry`

- Found: OHM runs for `sh` 1, 3 (AnOHM spin-up fallback), 6, 7, 8. The
  summer-winter threshold is read on all seven surfaces; the wet-dry threshold
  on the four pervious land surfaces when `soil_store_capacity > 0`. Static
  `ohm_coef` is read for `sh` 1, 3, 8; for 6 and 7 DyOHM or zeros overwrite
  the rows. Nothing is read under `sh` 0 or 5. The bridge requires these
  regardless of `sfr`, but the kernel weights by `sfr`: presence only on an
  absent surface.
- Cites: `B/yaml_config.rs` 1348-1397; `F/suews_phys_ohm.f95` 246-282
  (overwrites), 661.
- Verdict: Phase A right (`sh` not 0 or 5), conservative for `ohm_coef` under
  6 and 7. Step: 5 (overwritten before use). Unsettled: method 8 building row.

## P5 `land_cover.<surface>.snowpack_limit`

- Found: read iff snow is on, the surface is not water, and `sfr > 0`. Only
  consumer: `SnowDepletionCurve`.
- Trap: the snow guard at `F/suews_ctrl_driver.f95` 3580 is commented out;
  the real gate is at line 619.
- Cites: `B/yaml_config.rs` 2687 (reads legacy `snowpacklimit`);
  `F/suews_ctrl_driver.f95` 619, 3619; `F/suews_phys_snow.f95` 1111.
- Verdict: Phase A right. Steps: 3 (legacy spelling) and 5 (commented-out
  guard).

## P6 `land_cover.<surface>.soil_field_capacity`

- Found: the bridge and the kernel never read it. Python's
  `convert_observed_soil_moisture` reads it from df_state to turn observed
  soil moisture into the soil deficit forcing, only when the soil moisture
  switch is 1, on non-water surfaces with `sfr > 0`.
- Cites: `src/supy/util/_forcing.py` 149, 153, 186, 202;
  `src/supy/data_model/core/config.py` 1363.
- Verdict: Phase A right. Step: 6 (Python consumer outside the bridge).

## P7 `land_cover.<surface>.thermal_layers`

- Found by `sh`: 5 requires all `ndepth` layers of `k`, `rho_cp`, `dz` on all
  seven surfaces; 6 reads layer 1 of each on all surfaces (`OHM_yl_cal`); 7
  the same on non-building surfaces; 8 on buildings only. Under 0, 1 and 3,
  `dz` is unread, but supplied layer-1 `k` and `rho_cp` are (A) without (B):
  they drive the diagnostic DyOHM surface temperature that
  `SUEWS_update_outputLine` writes as `Tsfc_surf_dyohm` in every method.
- Cites: `B/yaml_config.rs` 3934-3950; `F/suews_ctrl_driver.f95` 1418-1439,
  4855.
- Verdict: neither. Phase A is right for `sh` 5 to 8 and for `dz`, wrong to
  call `k` and `rho_cp` unread under 0, 1, 3: its own
  `_surface_thermal_layer_contract` returns `(False, True)` there, but
  `_is_surface_thermal_layers_active` drops the second flag. Settle: paired
  run at `sh = 1`, diff `Tsfc_surf_dyohm`.
- Step: 5 (output routines are consumers); the read and presence layers
  differ.
