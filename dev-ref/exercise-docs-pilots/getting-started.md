# exercise-docs pilot: Getting Started (`docs/source/workflow.rst`)

Pilot record for #2167 (parent #2161): the `exercise-docs` skill (compile-instruction version `v13.5`) run on Getting Started, with an independent water-balance check.
This file is a shareable summary only; compiled scripts and raw run records are not committed, as the skill requires.
Run date: 30 Nov 2026.

## Evidence

The raw evidence is retained by the software maintainer, outside the repository and not published, in one archive per run (`exercise-docs-out/20261130-getting-started/`):
`src/` (page snapshots, the compile rules given to compilers, the briefs), `coord/` (the coordinator's untouched brief copies), `frozen/<arm>-<model>/compiled.json` and `notes.md` (the four blind first attempts), `frozen-findings/` (comparison and diagnosis as frozen before #2179 was opened), and `remote-evidence.tgz` (the executor, build and check logs, `runs/<arm>-<model>-<journey>-<route>/evidence/machine_record.json` with per-step stdout, stderr and changed files, the attempt-0 batch, and the water-balance results `wb/<arm>/result.json`).
Record identifiers in this report use that layout: for example `cur-opus-J7-prb` S4 is step S4 of journey J7 of the cur Opus compile on the `page-revision-build` route.
SHA-256 of the frozen compiles: old Opus `41dbc45fbf05bfe040803326e2a6761b202e4f21ca2a7eec223d3edf813aadd4`, old Codex `c093f570afce0ccafc8556c4ffee2e86c4052f4a410276e8a900deef043e6cec`, cur Opus `d026ec952df661a82188451a2cd8783158f17ac84e9322a39274c207e8ccb8f9`, cur Codex `d7c8ec97400512638f20430a54920e874e9b08bd4e4f1396c76e252222cd5fa7`; of the frozen diagnosis `867633e31377a0bd49cce18fd0478f66517ec0cad7b92953decd4925e79f7134` and comparison `91172ddf38127c3d8b4a4bb3101d78b5cdbeef14c0dc81a627608c82499bd8aa`.
The water-balance computation is short enough to repeat from the description below; the script used is reproduced at the end of this report. Skill tree at the run: `cf2909ad7dbe4167da912e7c666c86d7257f68e9` (`.agents/skills/exercise-docs` on master `31edb2e4e156a9a2c8da4b53a7729262da9bf003`).

## Outcome

| #2167 acceptance item | Result |
|---|---|
| The run finds the problems in #2179 on its own, with evidence | **Not met as a set of findings.** One of the five #2179 items became a drafted finding; two were detected only as blocked prerequisites; two were not raised (see "Acceptance comparison"). Recorded as the baseline result, without a re-run (see "Maintainer decisions"). |
| No finding that a reviewer, reading the quoted source, judges false | Met at the page revisions on the `page-revision-build` route, subject to review: the two false alarms (GS-OLD-C1, GS-CUR-C1) were compile errors and were identified as such before the known answer was opened. The four reader-install-line observations (GS-CUR-2 to GS-CUR-5) are labelled as route observations, not page findings. |
| The water-balance check passes under the agreed tolerance | **Met.** The tolerance adopted on 1 Dec 2026 is the existing `1e-4` mm per step of `test/physics/test_core_physics.py`; the largest per-step residual is at most 1.4e-12 mm (R2) and 2.7e-13 mm (R1) on either arm, so both residuals pass. |

## Maintainer decisions (1 Dec 2026)

Decided by the software maintainer (Ting Sun) on 1 Dec 2026, after the run; the handoff block at the end of this report is kept as written at the run.

- This report is recorded as an honest baseline as it stands; no re-run is required. The first #2167 acceptance item is therefore recorded as not met as a set of findings.
- Raw `exercise-docs` run archives stay outside the repository; the repository keeps this structured report, the digests in "Evidence" and the reproducible water-balance script.
- Water-balance tolerance: the existing `1e-4` mm per step threshold of `test/physics/test_core_physics.py::test_water_balance_consistency` is adopted. The decision names the threshold, not the residual. Both residuals pass it on both arms by about eight orders of magnitude, so this report's result does not depend on which residual is used.
- Tightening the `exercise-docs` skill (a page-caused block as a finding, stderr warning checks, names in functions the page never calls; listed under "Acceptance comparison with #2179") is deferred to a follow-up pull request.
- The `suews convert` porosity case (GS-CUR-1) is handled separately, in #2495.

## Revisions, routes and identities

Two arms were run, because the page was corrected after #2179 was filed (#2219, #2389 and others; #2179 closed on 27 Nov 2026):

- **old** (known-answer arm): page and software at `81753c74c8a1ec6f2727b4f564ae13a37b8d9080`, the last master commit before #2179 was filed (21 Nov 2026 18:03 UTC). No `:doc-source:` labels exist at that revision, so the coordinator declared the page `hand-written` (basis: the same path is labelled `hand-written` on master).
- **cur** (no-false-finding arm): page and software at `31edb2e4e156a9a2c8da4b53a7729262da9bf003` (master at the run), classified by its own `:doc-source: hand-written` label.

| Arm | Page SHA-256 | `page_source_hash` | Wheel built from the revision |
|---|---|---|---|
| old | `ebec7bed314b9c1634f895d67d123c4c0523c2c32cc4e213632b97f6c8b31e5c` | `f4fefa33e425b7656e3b2e0e101dd712f4931876a12670cdd7ae505ff93d9ffe` | `supy 2026.11.21.dev8` (cp312, abi3, Linux x86_64) |
| cur | `338f07f104e641f6696e807747c941a8778adef925ffdedbc4e673cf5fdaf5eb` | `6ea5dbd963a512db6b4adc3ad543cc69b93d34af0a1955e713c5a82656da1900` | `supy 2026.11.30.dev11` (cp312, abi3, Linux x86_64) |

The snapshot is the page alone: pages it links with `:doc:` (the Sphinx-Gallery tutorials and others) were declared out of scope in both briefs.

Routes: every journey of all four compiles ran on `page-revision-build` (a non-editable wheel built from the arm's revision, installed into a fresh Python 3.12 virtual environment with an empty `HOME` and work directory, on a remote Linux build host).
The `reader-install-line` route (`pip install supy`, which resolved to the published `supy 2026.6.5`) ran for the cur Opus compile only; it was not run for the cur Codex compile or for the old arm (PyPI cannot deliver the old revision).

Declared input (identical in all four briefs): `I1`, a copy of `test/fixtures/legacy_format/2019a/` standing for the reader's own legacy input directory in the "Migration from Legacy SUEWS" section.
No next-period forcing file and no placeholder site or scenario YAML files were declared, and both briefs said so explicitly.

## Compiles and comparison

| Compile | Model | Cache key | Journeys | Steps | Assertions (executable / total) | Branches unrun | Wall time |
|---|---|---|---|---|---|---|---|
| old, Opus | `claude-opus-5-5` (subagent) | `[f4fefa33..., v13.5, claude-opus-5-5]` | 2 | 13 | 24 / 30 | 8 | about 6 min |
| old, Codex | `gpt-6-astra` (medium effort) | `[f4fefa33..., v13.5, gpt-6-astra]` | 10 | 28 | 41 / 156 | 14 | about 2.5 min |
| cur, Opus | `claude-opus-5-5` (subagent) | `[6ea5dbd9..., v13.5, claude-opus-5-5]` | 7 | 32 | 54 / 74 | 11 | about 6.5 min |
| cur, Codex | `gpt-6-astra` (medium effort) | `[6ea5dbd9..., v13.5, gpt-6-astra]` | 10 | 39 | 73 / 131 | 19 | about 4.5 min |

All four are blind first attempts (`attempt: 1`, `blind: true`); no corrective recompile was made.
The Opus compile was designated primary before any run.
A fresh comparator (Opus, not a compiler) found every verbatim step byte-identical to the page in both arms, and these disagreements:

- **old, migration test block (lines 632-649).** Opus compiled and ran it; Codex blocked it at compile time because line 626 writes `modern_config.yml` and line 635 reads `migrated_config.yml`. Both saw the mismatch and neither renamed a file. The skill says to block a step whose prerequisite is unsatisfied, but not whether the case where an earlier page step fails to create that prerequisite is itself a page finding; the two compiles applied the rule differently.
- **cur, line 305 ("address the report's ACTION NEEDED section").** Codex inserted a step that reads the validation report and gates the starter run on it, labelled `reader-inferred`; Opus excluded the sentence. Judged an ambiguous page sentence. No result difference (the starter report had no ACTION NEEDED section).
- Journey partitioning, `depends_on` structure and date-bound check formulation differed without affecting results.

## Findings (frozen before #2179 was opened)

Attributions are by a fresh diagnostician (Opus, not a compiler) from the run records and code at the pinned revisions.
All observations are `reported` (run by this pilot), not `confirmed`.

### Page-revision-build route

- **GS-OLD-1, page, observed (old).** Lines 76 and 187 state that the result columns have the levels `(group, variable)`; the software names them `group` and `var`. Seen by both compiles (old Opus J1 A6; old Codex J1 A5, A12). The page history shows #2219 ("Name the output column levels group and var in the docs") later fixed this; the cur page states `group` and `var` and both cur compiles pass.
- **GS-OLD-2, page, observed (old).** Line 626 converts to `modern_config.yml`; line 635 loads `migrated_config.yml`. Old Opus J2 S4 fails with `FileNotFoundError` for `migrated_config.yml`; old Codex blocked the same block for the same reason. Fixed later on the page (the cur page converts to `migrated_config.yml`).
- **GS-CUR-1, unresolved between software and page, failure observed (cur).** The configuration `suews convert` writes from `I1` is rejected on load: `porosity_min_deciduous` 0.0 is below its bound 0.1 and `porosity_max_deciduous` 1.0 above 0.9. `I1` carries `PorosityMin 0` and `PorosityMax 1` in `Input/SUEWS_Veg.txt`, values legacy SUEWS ran with, and the converter passes them through without a check or warning. Same failure in cur Opus J7 (both routes) and cur Codex J9. Decision needed at the run: must `suews convert` produce a loadable configuration (or flag such values), or must the migration section send the reader through `suews validate` first? Now handled in #2495.

### Reader-install-line route (`supy 2026.6.5` from PyPI; cur Opus only)

These describe the published release against the current master page, on one compile; they are route observations, not page findings at the revision.

- **GS-CUR-2, software (published release packaging), observed.** `pip install supy` on Linux, Python 3.12, resolved `pandas 3.1.2` with `scipy 1.14.1`; the sample run fails with `ImportError: Pandas requires version '1.16.1' or newer of 'scipy'`. The forcing loader turns the same error into a warning, and the starter-case run then fails with `No forcing data loaded`. `pyproject.toml` at `31edb2e` already pins `pandas<3` for this combination, so the gap is in the 2026.6.5 metadata.
- **GS-CUR-3 and GS-CUR-4, version skew, observed.** `suews validate` in 2026.6.5 rejects `--dry-run`, `--forcing on` and `--science-fixes apply|off` (exit 2, the option is read as a path); all pass on the page-revision build. Whether release readers are shown these options (on `/stable/`) was not checked.
- **GS-CUR-5, version skew, observed (settled after the freeze).** A check that the starter configuration sets `start_time` and `end_time` to 2012 (line 353) failed on the release. The diagnostician marked it unresolved because its copy of the evidence lacked the file; the starter file is in fact preserved in the run record (`cur-opus-J2-ril`, S3 changed files) and sets `start_time: "2011-01-01"` and `end_time: "2013-12-31"` in 2026.6.5. The same check passed on the page-revision build.

### Compile errors (false alarms) and setup issues

- **GS-OLD-C1 (compile).** Old Opus J1 A7 failed only because its check looked variables up by a level named `variable`, copied from the GS-OLD-1 text; old Codex A14-A28 passed for the same variables on the same build.
- **GS-CUR-C1 (compile).** Cur Codex J1 A4 required `sim.output is output`; the property builds a new `SUEWSOutput` on each access, and line 189 promises access, not identity. Cur Opus A5 and A12 pass. (Side note for the code-text checker: the `SUEWSSimulation.output` docstring says `sim.run()` returns "the same" object.)
- **GS-CUR-C2 (compile weakness, a vacuous pass rather than a false alarm).** Cur Opus J3 and J4 A4 ("no report files written") pass on the reader-install-line route although the command was rejected; those passes carry no evidence.
- **GS-CUR-S1 (setup: coordinator declared-input error).** The page assumes the reader's own legacy input directory, which a reader can run; `I1` has no forcing file (its tracked tree lists no `Input/*data*.txt`, while the fixture README names `Kc_2012_data_60.txt`). Masked by GS-CUR-1, so the migration run beyond loading is untested.
- **Attempt 0 (setup: executor).** The first batch of page-revision-build runs failed at install because the executor passed the wheel path relative to the run directory. The executor was fixed (path resolution only) and every page-revision-build journey rerun; the failed batch is retained with the evidence.

## Acceptance comparison with #2179

#2179 was retrieved after the findings were frozen (issue last updated 27 Nov 2026 12:35 UTC). Its five items, at the old arm's line numbers:

| #2179 item | Pilot result |
|---|---|
| Lines 291-295: `suews validate config.yml`, but nothing creates `config.yml` | Detected as a blocked prerequisite by both compiles, each quoting that `config.yml` is neither created by the page nor declared (old Opus branches unrun; old Codex J6). Not raised as a finding. Unprompted: the briefs did not mention `config.yml`. |
| Lines 333, 356-360, 423-427, 456-460: placeholder YAML files the page never provides | Detected as blocked prerequisites by both compiles. Not raised as a finding. Not fully unprompted: the briefs stated that no placeholder site or scenario YAML and no next-period forcing were declared. |
| Line 626 writes `modern_config.yml`; line 635 opens `migrated_config.yml` | **Found**: GS-OLD-2. |
| Lines 526-527: `Tau` and `TSurf` are not output names | Not exercised. The lines sit in `prepare_wrf_coupling`, which the page defines and never calls; both compiles (correctly under the rules) defined it without calling it. Old Opus left it as an untested assertion. |
| Lines 64, 72-73: `sim.results` raises a deprecation warning on every call | Present in the evidence (`DeprecationWarning: sim.results is deprecated ...` in old Opus and old Codex J1 S3/S4 stderr) but asserted by neither compile and not raised as a finding. |

Additional true finding not in #2179: GS-OLD-1 (column level names), later fixed by #2219.

This differs from the earlier pilot recorded in #2320, which reported acceptance met: on this run, at skill compile-instruction version `v13.5`, four of the five items were not produced as findings.

Procedure gaps the run exposed (proposals, not changes made here; deferred to a follow-up pull request by the maintainer decision above):

- A step blocked because an earlier page step never creates its input is recorded as unrun scope, not as a page finding; the comparator flagged this independently (old arm, migration block). A rule that a page-caused block is a page finding would have turned the first two rows into findings.
- Warnings in step stderr are retained but never examined; a deprecation or user warning emitted by verbatim page code is not turned into an observation.
- Functions the page defines but never calls are compiled as definitions only, so names inside them (here `Tau`, `TSurf`) are never checked against the software. A static check of names used in such bodies against the output registry would cover this without inventing a call.

## Water-balance check

A coordinator script, separate from every compiled journey, ran the page's own sample simulation (`SUEWSSimulation.from_sample_data().run()`) in a fresh environment on each arm's page-revision wheel and computed two residuals from the returned outputs over the whole simulated period (2012-01-01 00:05 to 2013-01-01 00:00, 105408 steps of 5 min, grid 1):

- **R2, storage closure** (the accounting of `water_balance_residual_mm` in `test/physics/test_option_sweep.py`): per step, the change in `State + sum(sfr_s * ss_s_next)` minus `Rain + Irr - Evap - RO`, with the soil store taken from the `debug` output group and the surface fractions from `sim.state_init`; the first step, which has no predecessor, is excluded.
- **R1, budget identity**: per step, `Rain + Irr - Evap - RO - TotCh`. `TotCh` is accumulated in the kernel from the change in surface and soil stores (`src/suews/src/suews_phys_waterdist.f95` lines 974-976 at `31edb2e`), not from the fluxes; the surface part is itself the area-weighted change in surface state (`surf_chang_per_tstep = DOT_PRODUCT(state_surf - state_surf_in, sfr_surf)`, `src/suews/src/suews_ctrl_driver.f95` line 3980 at `31edb2e`), so R1 is also a closure test, and unlike R2 it uses only the `SUEWS` output group.

| Arm | R2 max per step (mm) | R2 cumulative (mm) | R1 max per step (mm) | R1 cumulative (mm) | Rain / Evap / RO / storage change (mm) |
|---|---|---|---|---|---|
| old | 1.4e-12 | -3.7e-11 | 2.7e-13 | 3.7e-11 | 821.0 / 352.9 / 574.2 / -106.1 |
| cur | 1.3e-12 | -3.7e-11 | 2.7e-13 | 3.7e-11 | 821.0 / 376.6 / 567.2 / -122.8 |

Every input to both residuals was checked: the six SUEWS columns (`Rain`, `Irr`, `Evap`, `RO`, `TotCh`, `State`) and the seven `debug` soil-store columns contained no non-finite or `-999` value, the seven surface fractions were finite (0.43, 0.38, 0, 0.02, 0.03, 0, 0.14 for paved to water, summing to 1), no residual was NaN, and the index was unique, increasing and uniformly 300 s. (A first version of the script checked only the SUEWS columns; it was extended after review and rerun on both arms with identical residuals.)
Tolerance: `test/physics/test_core_physics.py::test_water_balance_consistency` asserts R2 below `1e-4` mm per step over a one-week window, and the software maintainer adopted that threshold for this check on 1 Dec 2026 (see "Maintainer decisions"). Under it both residuals pass on both arms. #2167 asks for closure from public outputs; R1 uses only the `SUEWS` group, while R2 also uses the `debug` group.

## Cost and wall time

- Compiles: Opus about 6-6.5 min and 184k-197k subagent tokens each; Codex about 2.5-4.5 min and 36k-43k tokens each.
- Comparator about 7 min (284k tokens); diagnostician about 7 min (254k tokens).
- Builds (two wheels plus a development build) about 10 min; all 29 page-revision-build journeys ran in parallel in about 5 min, and the 7 reader-install-line journeys in about 4 min; the water-balance runs took 8 s of simulation each.
- Cache reuse: none (first run at `v13.5`).

## What the procedure did not state

- The record format defines the execution mechanics (persistent interpreter, fresh shells, inventories) but no runnable journey shape; the coordinator specified one in the briefs and wrote one executor so that both compiles ran under identical mechanics.
- Whether a page-caused block (a prerequisite an earlier page step should have created) is a page finding (above).

Coordinator errors, recorded rather than hidden: the `brief_sha256` value written inside each brief was computed before substitution and does not match the brief file (the record format keeps the digest of the coordinator's untouched copy, which is the record here); the executor's relative wheel path (attempt 0); and the forcing-less declared input (GS-CUR-S1).

## Untested scope

- Own-site YAML, checkpoint continuation into a next period (including `check_continuity=False`), multi-site parallel runs and climate scenarios: blocked in both arms for want of declared inputs.
- The migration run beyond loading (GS-CUR-1, GS-CUR-S1).
- Linked tutorials and pages, and the code-text checks for CLI help and docstrings (not run in this pilot).
- The reader-install-line route for the cur Codex compile and for the old arm.

## Handoff

```yaml
# [exercise-docs] report
Pages: {hand_written: [docs/source/workflow.rst@81753c74c8a1ec6f2727b4f564ae13a37b8d9080, docs/source/workflow.rst@31edb2e4e156a9a2c8da4b53a7729262da9bf003], generated_skipped: [], blocked: []}
Journeys: {reused: [], written: [old-opus J1-J2, old-codex J1-J10, cur-opus J1-J7, cur-codex J1-J10], stale: [], unrun: [reader-install-line for old-opus, old-codex and cur-codex]}
Findings: {reported: [GS-OLD-1, GS-OLD-2, GS-CUR-1, GS-CUR-2, GS-CUR-3, GS-CUR-4, GS-CUR-5], confirmed: []}
Untested: [own-site YAML, checkpoint continuation, multi-site runs, climate scenarios, migration run beyond loading, linked pages, code-text checks]
Decisions_needed: [does a blocked prerequisite with a quoted reason count as finding a #2179 item, water-balance tolerance and residual, suews convert loadability for out-of-range legacy porosity]
Next: [software maintainer decides the three questions; draft revised #2167 and #2161 texts only after that]
```


Run with `python water_balance.py result.json` in a fresh environment with SuPy installed from the revision under test.

```python
"""Independent water-balance closure on the Getting Started sample run (coordinator check).

Runs the page's own sample simulation (SUEWSSimulation.from_sample_data().run())
in a fresh environment and computes, from the returned outputs only:

R1  budget identity per step:   Rain + Irr - Evap - RO - TotCh
R2  storage closure per step:   d(State + sum_s sfr_s * ss_s_next) - (Rain + Irr - Evap - RO)
    (accounting of test/physics/test_option_sweep.py::water_balance_residual_mm;
     the first interval, which has no predecessor, is excluded)
plus the same two residuals cumulated over the whole simulated period.
Writes JSON to argv[1]. No threshold is applied here.
"""
import json, sys, time
import numpy as np
import pandas as pd
from supy import SUEWSSimulation
import supy

t0 = time.time()
sim = SUEWSSimulation.from_sample_data()
output = sim.run()
df = output.df
res = {"supy_version": supy.__version__, "run_seconds": round(time.time() - t0, 1),
       "groups": list(df.columns.get_level_values("group").unique())}
grids = df.index.get_level_values("grid").unique().tolist()
res["grids"] = grids
g = grids[0]
s = df.loc[g, "SUEWS"]
idx = s.index
res["period"] = [str(idx[0]), str(idx[-1])]
res["n_steps"] = int(len(idx))
cols = ["Rain", "Irr", "Evap", "RO", "TotCh", "State"]
vals = s[cols].to_numpy(dtype=float)
res["nonfinite_or_missing"] = int((~np.isfinite(vals) | (vals == -999)).sum())
res["index_unique_monotonic"] = bool(idx.is_unique and idx.is_monotonic_increasing)
res["step_seconds"] = sorted({int(x) for x in np.diff(idx.asi8) // 10**9})
net = s.Rain + s.Irr - s.Evap - s.RO
r1 = net - s.TotCh
res["R1_nan_residuals"] = int(r1.isna().sum())
res["R1_budget_identity"] = {"max_abs_per_step_mm": float(r1.abs().max()), "cumulative_mm": float(r1.sum()),
                             "inputs_total_mm": {c: float(s[c].sum()) for c in ["Rain", "Irr", "Evap", "RO", "TotCh"]}}
surfs = ["Paved", "Bldgs", "EveTr", "DecTr", "Grass", "BSoil", "Water"]
dbg_cols = [f"ss_{x}_next" for x in surfs]
if "debug" in res["groups"] and all(c in df.loc[g, "debug"].columns for c in dbg_cols):
    st = sim.state_init if hasattr(sim, "state_init") else None
    fr = None
    try:
        fr = st["sfr_surf"].loc[g].to_numpy(dtype=float)
    except Exception as e:  # noqa: BLE001
        res["sfr_error"] = repr(e)
    if fr is None:
        cfg = sim.config.sites[0].properties.land_cover
        fr = np.array([float(getattr(cfg, k).sfr.value) for k in ["paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water"]])
        res["sfr_source"] = "sim.config land_cover sfr"
    else:
        res["sfr_source"] = "sim.state_init sfr_surf"
    res["sfr"] = fr.tolist()
    dbg = df.loc[g, "debug"][dbg_cols].to_numpy(dtype=float)
    res["R2_inputs_nonfinite_or_missing"] = int((~np.isfinite(dbg) | (dbg == -999)).sum()) + int((~np.isfinite(fr)).sum())
    res["R2_inputs_checked"] = dbg_cols + ["sfr (7 values)"]
    soil = dbg @ fr
    store = pd.Series(soil, index=idx) + s.State
    r2 = store.diff().iloc[1:] - net.iloc[1:]
    res["R2_nan_residuals"] = int(r2.isna().sum())
    res["R2_storage_closure"] = {"max_abs_per_step_mm": float(r2.abs().max()), "cumulative_mm": float(r2.sum()),
                                 "storage_change_mm": float(store.iloc[-1] - store.iloc[0]),
                                 "net_input_mm_excl_first": float(net.iloc[1:].sum()),
                                 "argmax": str(r2.abs().idxmax())}
else:
    res["R2_storage_closure"] = None
    res["R2_note"] = "debug group with ss_*_next not in sample-run output"
json.dump(res, open(sys.argv[1], "w"), indent=1)
print(json.dumps(res, indent=1))
```
