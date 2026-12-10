# Reactivating the SOLWEIG module

The SOLWEIG mean-radiant-temperature module (`module_phys_solweig`) is out of
the build, not lost. It had not run inside SUEWS since 2019a: the driver
imported `SOLWEIG_cal_main` but never called it, no configuration option
selected it, and its output group was never written. gh#2638 took the file out
of the build so it stops costing compile time, lint coverage and review
attention. The source is intact in git history; this page records what was
taken out and the mechanical steps to put it back.

Localised radiation for SUEWS is computed by BEERS (`module_phys_beers`), a
one-dimensional successor of SOLWEIG. BEERS keeps its own copies of the
geometry and radiation helpers it shares with SOLWEIG, so nothing in the
remaining code depends on the removed file.

## Where the code is

- Last commit that changed the file:
  `4e129d5a97c0aaedd7a122b0e6e5351c549b65c9`
  (`src/suews/src/suews_phys_solweig.f95`, 1443 lines). The file was
  unchanged from there until its removal, so this revision restores it exactly.
- The removal change is the pull request that closes gh#2638. Its diff is the
  authoritative record of every line that was taken out.

  ```bash
  git show 4e129d5a97c0aaedd7a122b0e6e5351c549b65c9:src/suews/src/suews_phys_solweig.f95
  ```

## What was taken out

- `src/suews/src/suews_phys_solweig.f95` (the whole file). It defines
  `module_phys_solweig` with `SOLWEIG_cal_main` and its helpers
  (`cal_ratio_height2width`, `hwToSVF_ground`, `hwToSVF_roof`,
  `clearnessindex_2013b`, `sun_distance`, `cylindric_wedge`,
  `diffusefraction`, `Kside_veg_v24`, `Kvikt_veg`, `Lside_veg_v2`,
  `Lvikt_veg`, `issign`, `str`, `shadowingfunction_urban`,
  `sunonsurface_veg`). None of them had a caller outside the module.
- `src/suews/Makefile`: the `suews_phys_solweig.o` entry in the `PHYS` object
  list. `src/supy/meson.build`: the `suews_phys_solweig.f95` source entry.
  `src/suews/Makefile.deps` was regenerated.
- `src/suews/src/suews_ctrl_driver.f95`: `USE module_phys_solweig, ONLY:
  SOLWEIG_cal_main`, and `ncolumnsdataOutSOLWEIG` from the
  `module_ctrl_const_allocate` import list.
- `src/suews/src/suews_ctrl_type.f95`: `ncolumnsdataOutSOLWEIG` from the same
  import list.
- `src/suews/src/suews_ctrl_const.f95`: the `ncolumnsdataOutSOLWEIG = 31`
  parameter, used only by the module. `src/suews_bridge/build.rs` generates an
  `OUTPUT_<NAME>_COLS` constant for every `ncolumnsDataOut*` parameter, so
  `OUTPUT_SOLWEIG_COLS` is no longer generated; nothing in the bridge used it.

## What was deliberately kept

- The number of error code 40 (`SOLWEIG file problem - opening`). Its `ErrorHint`
  branch was later removed with the other uncalled codes (#2752), but the number stays
  reserved with that message in the retired-codes table in
  `suews_ctrl_error.f95`. A restored SOLWEIG may restore the branch with that
  message, taking its value format from git history.
- The `2-module:solweig` label. The SOLWEIG row in `MAINTAINERS.md` now reads
  "disabled" and points here, as the ESTM and BLUEWS rows do.
- The legacy `SOLWEIGUse` entries in converter rules and legacy namelist
  fixtures, which describe old input formats rather than this module.

## Putting it back

1. Restore the file:
   `git checkout 4e129d5a97c0aaedd7a122b0e6e5351c549b65c9 -- src/suews/src/suews_phys_solweig.f95`.
2. Restore `ncolumnsdataOutSOLWEIG` in `module_ctrl_const_allocate`, and add it
   back to the import lists in the driver and `suews_ctrl_type.f95` only where
   something reads it.
3. Add `suews_phys_solweig.o` to the `PHYS` list in `src/suews/Makefile` and
   `suews_phys_solweig.f95` to `src/supy/meson.build`, then run
   `python scripts/suews/gen_fortran_deps.py`.
4. Wire an actual call: a configuration option that selects it, the call in the
   driver, and an output group in the output contract. The module predates the
   current error-reporting and thread-safety rules
   (`.claude/rules/fortran/error-reporting.md`); check it against them before
   it runs under the Rust bridge.
5. Check the helpers against their BEERS copies; where the two have diverged,
   decide which is right before sharing one copy.
