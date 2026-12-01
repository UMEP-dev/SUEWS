# Exercise-docs pilot: transition guide (30 Nov 2026)

Pilot of the `exercise-docs` skill (compile instruction version `v13.5`) on `docs/source/inputs/transition_guide.rst`, run on the issue's three acceptance criteria.
This file is the shareable summary.
Raw run records, compiled scripts, briefs and inputs are deliberately not committed (`.agents/skills/exercise-docs/SKILL.md`, section 2); the coordinator retains them, and every quote and outcome needed to judge the result is reproduced here.
Nothing in this file is a baseline entry under the planned `dev-ref/docs-baseline/` (that belongs to the baseline issue), and no finding below has been filed.

## Verdict

- Criterion 1 (negative control fails at the migrate promise; the next command is unrun or failing for that reason): **met in both compiles**.
- Criterion 2 (no finding on the corrected guide that a reviewer judges false): **not settled**. The final finding list holds one finding (F1), which the coordinator judges true. But the diagnostician proposed two further page findings: the coordinator withdrew one as false (W1) and one because its promise was exercised and held (W2). The coordinator chose the inputs, so it is not an independent reviewer. Whether a withdrawn proposal counts against the criterion was not decided; the report is recorded as this baseline (see "Maintainer decisions").
- Criterion 3 (each disagreement between the compiles explained as an ambiguous page or a misreading): **met**, with the classifications listed below. Two of the splits trace to the coordinator's brief rather than the page, and are recorded as such.

## Maintainer decisions (1 Dec 2026)

Decided by the software maintainer (Ting Sun) on 1 Dec 2026, after the run:

- This report is recorded as an honest baseline as it stands; no re-run is required. Criterion 2 therefore stays recorded as not settled.
- Raw `exercise-docs` run archives stay outside the repository by maintainer policy. The repository keeps this structured report, the compile hashes and identifiers in "Evidence index", and the reproduction command from a repository fixture given there.

The guide change that F1 points to is handled separately, in #2496; F1 itself has not been filed as an issue.

## What was run

| Item | Corrected guide | Negative control |
|---|---|---|
| Page revision | `31edb2e4e156a9a2c8da4b53a7729262da9bf003` (master) | `bd584e0d2c8d709a09453960a3bb85522af28da0` (head of the pull request that later added the correction, one commit before it) |
| `page_source_hash` | `80cdb972c90d34351524196dc51a7341ca0e359cabd5b4429ce7a999d61a8e0d` (page + `docs/source/installation.rst`, which the page directs to) | `2c8903a4dfc0061130fe8b34106896287590b32e08819e3fdd0c6c3b27056c60` (page only; no prerequisite link at that revision) |
| Classification | `:doc-source: hand-written` label | historical declaration: `docs/source/_ext/doc_source.py` absent at the revision (`git cat-file -e` fails); same page labelled hand-written on master |
| Installed schema | `2026.6.dev24` | `2026.6.dev12` |
| Install route | `page-revision-build`: non-editable wheel built from the revision on a remote Linux build host, Python 3.12, fresh venv, empty `HOME` and work directory per journey | same |
| Compiles | `claude-opus-5-5` and `gpt-6-astra`, blind first attempts, separate contexts | same |
| Journeys (Opus / Codex) | 72 / 804 | 76 / 92 |
| Results PASS / FAIL / BLOCKED (Opus) | 48 / 22 / 2 | 34 / 40 / 2 |
| Results PASS / FAIL / BLOCKED (Codex) | 696 / 79 / 29 | 48 / 32 / 12 |

Why the negative control is pinned there: the master parent of the correcting commit has no migrate-then-validate pair for this section. The pair, introduced with the sentence "These commands write and validate an upgraded copy beside the original.", exists only on that pull request's branch, and the next commit on the branch rewrote it into the corrected per-version text.

Declared inputs, frozen before either compile (identical manifest to both compilers of a page):

- the sample configuration shipped at each commit that set `CURRENT_SCHEMA_VERSION` to `2026.6.dev2` .. `2026.6.dev24` (only versions that existed at the page revision);
- the five vendored formal-release sample configurations under `test/fixtures/release_configs/` (2025.10.15, 2025.11.20, 2026.1.28 and 2026.4.3 carry no `schema_version` line; 2026.6.5 says `2026.5`);
- the sample forcing file, and the legacy table run directories under `test/fixtures/legacy_format/{2024a,2025a}` and `test/fixtures/legacy_tables/{2016a,2019b,2020a}`.

Each entry recorded origin, origin revision, SHA-256, target path and the quoted page sentence assuming it.

## Criterion 1: negative control

At the negative-control revision the page says (lines 256-262):

```text
These commands write and validate an upgraded copy beside the original.
That keeps relative forcing paths rooted in the same directory.

   suews schema migrate site.yml --target-version 2026.6.dev12
   suews validate -p C --dry-run site.migrated.yml --format json
```

The page says the reader's file comes from "earlier simulations" and does not fix its version, so both compilers compiled one journey per admitted declared input.
On the four release sample configurations without a `schema_version` line, both compiles observed the same thing:

- `suews schema migrate site.yml --target-version 2026.6.dev12` exited 0 and printed a table with `site.yml | Already at target version | Skipped`; no `site.migrated.yml` was created (empty file diff for the step).
- Opus: the assertion quoting "write ... an upgraded copy beside the original" failed (`migrated-written`), the compile's precompiled stop condition fired, and `suews validate ... site.migrated.yml` is recorded `unrun` for that reason.
- Codex: the assertions quoting the same sentence failed (`migrate-file`, plus the line 250-254 promise that migration removes the unused `to_soilstore` zero), and the next command ran and failed (exit 2) because `site.migrated.yml` did not exist.

The diagnostician attributed the root cause (an unsigned file is treated as already current) to the software, with the page as the competing cause. In the post-freeze comparison, the later commit on the same branch resolved it as a page defect: the guide now gives an explicit branch for "The file has no schema version", using `suews convert --from`. That history counts against dismissing the failure as an input mismatch.
On the versioned dev2 .. dev11 sample configurations the same pair passed in both compiles.

## Criterion 2: findings on the corrected guide

The diagnostician grouped every non-passing journey into signatures and proposed page, software, compile or setup causes.
The coordinator then checked each proposed finding against its quoted source.

### F1 (upheld): release-section migrate commands do not migrate the files those releases shipped

- Page, lines 1127-1128 and 1167-1173: "Upgrading from ``2026.4`` (shipped with 2026.4.3) brings the following user-visible changes: ... Run the migrator without ``--target-version`` to apply these changes ..." followed by `suews schema migrate your_config.yml`; lines 1191-1192 and 1208-1221 give the same instruction for 2026.1.28, plus `suews schema migrate your_config.yml --target-version 2026.4`; lines 1231-1232 and 1247-1252 give it for 2025.10.15 and 2025.11.20.
- Observed (both compiles, verbatim commands): on the release sample configurations of 2025.10.15, 2025.11.20, 2026.1.28 and 2026.4.3, `suews schema migrate your_config.yml` exits 0, reports the file as already at `2026.6.dev24` ("normalised", "Needs review") and writes a copy that still carries pre-2026.5 names (for example `netradiationmethod`, `soildepth`) and no `schema_version`. Opus asserted the promised renames: nine assertions per file failed. Codex left those promises untested, so its passes confirm nothing. `--target-version 2026.4` exits 1 with "No migration path available from schema 2026.6.dev24 to 2026.4" (both compiles), as do Codex's `--target-version 2026.6.devN` journeys on these four inputs for N = 8 .. 23 (64 journeys, each reporting "No migration path available") built from lines 233-236. With `--target-version 2026.6.dev24`, the installed schema, the command exits 0 as it does without a target, and each of the four journeys fails assertion `a0002` on the written copy.
- Why it is a page finding: the guide knows how unsigned files behave, but says so only in other sections. Lines 680-682 warn that for a file with no schema version "``suews schema migrate`` can exit successfully without creating a copy"; lines 687-694 give the `suews convert ... --from` route for such a file; lines 1515-1517 say "Unsigned YAML is treated as current input by the Python loader. For an older unsigned file, use ``suews convert --from <known-source-version>``". The release sections, whose readers hold exactly those files, say none of this. The comparator also records this as an internal contradiction between lines 1191/1231 and 680-682/1515-1517.
- Scope: the claim covers configurations derived from the sample configuration each release shipped (unsigned, per the vendored fixtures). At those release tags `SUEWSConfig.to_yaml` stamped `schema_version`, so files written by the software itself are not shown to be affected.
- Related: line 45 says that when `-f, --from` is omitted "the tool will auto-detect the version" (it names YAML sources). For unsigned YAML, `suews convert` instead refuses and asks for `--from` (Codex journeys on the dev5 block, line 947). The diagnostician attributed these to the compile, because the page documents `--from` for unsigned files elsewhere. The coordinator records them with F1 as part of the same inconsistent description of unsigned YAML, not as a separate finding.
- Attribution: page, observed for the command outcome, inferred for the cause. Existing issues checked for a duplicate on 1 Dec 2026: `gh issue list --repo UMEP-dev/SUEWS --state all --limit 20 --search 'schema_version unsigned OR "no schema_version" OR "treated as current" OR auto_detect_version'` returned no issue about unsigned YAML migration. The previously filed exercise findings (#2177, #2178, #2179, all closed) are about other pages. Not filed.

### W1 (withdrawn as false): "creates no copy" at the installed schema

The diagnostician proposed that the page is wrong because `suews schema migrate site.yml` on a file already at `2026.6.dev24` writes a "(normalised)" copy (integer day-of-year normalisation).
The quoted sentences are conditional on older installations: line 599, "On a dev15 installation, a file already at ``2026.6.dev15`` needs no migration (``suews schema migrate`` creates no copy)", and line 697, "On a dev12 installation ...".
Neither states the behaviour of a dev24 installation, so the assertion (Opus only) extended the promise beyond its text.
Withdrawn as a compile overreach; original evidence retained.

### W2 (withdrawn: exercised, promise held): validating an unsigned file directly

Lines 685-686 say "You can check this file directly with ``suews validate -p C --dry-run site.yml --format json``".
On the unsigned release files this validation exits 1 (continuation-state fields such as `dt_since_start` or `qn_surfs`).
The instruction covers unsigned files in general and was exercised. The page promises a check, not a pass, and the check ran and reported its errors, so the promise held and there is no finding.
What remains untested is the separate conversion example for a file "written with ``2026.6.dev11``" (lines 687-695), because no unsigned dev11-era input was declared.

### Unresolved: legacy table conversion with a missing output directory (Opus only)

Examples 1-3 and 5 (lines 61-137) use `/path/to/...` placeholders.
Opus mapped them to relative paths; Codex blocked them, because the brief declared no substitution for `/path/to`.
In Opus's runs the table route converted, then failed with `[ERROR] Conversion failed: [Errno 2] No such file or directory: 'new_config/config.yml'`, because the output directory did not exist; the YAML route of the same command creates parent directories.
The page does not say whether the directory must exist, and only one compile reached the step. Cause unresolved (software or page); the next step is to run the example with the output directory created, and without.

### Other non-passing journeys (not findings)

- Expected failure scored as a failed step: Opus `validate-direct-dev12-newer`. Line 705, "On a newer installation, validating the original directly fails with a schema-version mismatch", held: exit 1 with `SCHEMA_VERSION_MISMATCH`, and all assertions passed. The executor marks any non-zero exit as a failed step.
- Legitimate blocks: no observed-soil-moisture input, no `2026.6.dev1` YAML, no unsigned dev11-era YAML, no dev12 installation (this run builds the page revision), prose actions needing site-specific scientific values, and the `suews convert [OPTIONS]` synopsis.

## Criterion 3: disagreements between the compiles

Where both compiles ran the same command on the same input, every result agreed (68 pairs on the corrected guide; on the negative control 70 of 76, the other 6 differing only because one compile stopped earlier).
Each difference in coverage is classified below.

- `/path/to` placeholders in Examples 1-5 (both pages): ambiguous page plus a gap in the coordinator's brief. The page gives no rule for the placeholder; the brief declared only the `/tmp/suews_debug` substitution. Opus substituted and Codex blocked; neither misreads the text.
- Release-section promises (F1): Codex misread when a promise may be left untested. It marked the rename promises untested although they are mechanically checkable.
- Dev5 convert (line 947) on unsigned release files: ambiguous page. Line 45 promises auto-detection, while line 1515 requires `--from` for unsigned files. Codex ran them (4 of 4 failed and asked for `--from`); Opus excluded them, citing line 1515.
- `--target-version 2026.6.devN` journeys built from lines 233-236: ambiguous page. Supported targets are listed but no command is given. Codex compiled 323 journeys and Opus none. All 68 failures are on unsigned release inputs (F1): 64 command failures for targets `2026.6.dev8` to `2026.6.dev23` and 4 assertion failures for `2026.6.dev24`.
- Direct validation of a dev12 file (lines 697-706): the line 703 command is stated for a dev12 installation, which Codex correctly blocked. But Codex did not compile the line 705 promise for a newer installation, a misreading by omission. Opus compiled it and saw it hold.
- Prose-only convert instructions (lines 902, 1516): Codex omitted them, a misreading by omission of an instruction. The equivalent commands ran elsewhere with the same results.
- "No copy at the installed schema" (W1): misreading by Opus (see W1).
- Negative control, dev9 "modelled" precondition: misreading by Opus. Its check rejected the value `modelled`, which line 341 names as modelled, so neither dev9 command ran; Codex ran both and they passed.
- Negative control, dev5 output stamp: ambiguous page. Line 12 says the output is in the current schema, lines 493-494 say it is stamped `2026.6.dev5`, and the software writes the current schema. Codex tested both; Opus tested only line 12.
- Negative control, dev12 block on a file already at dev12: ambiguous page (line 256 does not limit the input version). Codex ran it (migration skipped, validation failed for want of the copy); Opus excluded it.

Coverage on the corrected guide: 47 code blocks, 10 of them displayed YAML that both compiles excluded with a reason. Opus ran 34 blocks and Codex 29, with 29 run by both; neither ran the `[OPTIONS]` synopsis or the observed-soil and dev1 blocks.

## What the procedure did not state

These are lessons for a later skill change, not changes made here.

1. Who writes the executor. The skill asks each compiler for "an executable script", but a common mechanical executor (fresh venv, per-step inventories, persistent Python session, assertions as separate observation processes) was needed for comparable records. The coordinator supplied one and gave both compilers the same contract.
2. Placeholder paths such as `/path/to/...` have no rule; the two compilers resolved them oppositely.
3. Choosing the reader's file when the page does not fix its version. The coordinator added a rule to both briefs: one journey per declared input the quoted sentence admits. The skill does not have this rule, and it multiplied Codex's journeys to 804.
4. Expected-failure promises. A step the page says will fail needs an `expect_failure` marker, so that a correct failure is not scored as a failed step.
5. Untested assertions need a stated reason for being untestable. Codex left 2312 of 4231 assertions untested, including mechanically checkable promises.
6. Branch budget. Section 1 of the skill requires recording a branch/run budget, but gives no guidance on sizing one for a page this large. The compile briefs here said only "compile every documented alternative you can" and to list the rest. That is a coordinator omission against section 1, and the brief does not record a numeric budget.

## Limits and disclosures

- Not run: the `reader-install-line` route (the reader's own `pip install supy`); recorded as untested.
- Blindness was instructed, not enforced. Compilers worked in neutral directories with read-only briefs and were told not to run `git` or `gh`, but nothing prevented it. Compiler output paths contained the labels `cur` and `neg`, and the input manifest noted which release files have no `schema_version` line (a provenance fact, stated identically to both compilers). Neither compiler, comparator nor diagnostician was given `references/pilot.md`, the issues or the expected failure.
- Install mechanics differed between the two pages: the negative-control runs installed dependencies from the package index with pip; the corrected-guide runs installed the same wheel's dependencies from an offline wheelhouse with `uv pip install`, downloaded once on the same day. Two corrected-guide run sets were stopped and discarded before completion for install speed; their partial records are retained.
- No step timed out (`grep` of every record), although host load was high.
- Coordinator choices: no numeric branch budget (see lesson 6); the negative-control revision, the declared inputs, the one-journey-per-admitted-input rule and the `/tmp/suews_debug` substitution.

## Evidence index

Records are identified by compile and journey (the run directory and `run_id` equal the journey ID), then step and assertion IDs.
Compiled artefacts, by SHA-256 of `compile.json`, with cache keys `(page_source_hash, v13.5, model_id)` (all `attempt: 1`, `blind: true`):

- corrected guide, Opus: `f895ff96255962130644b87fd0090818f2dbb1f9e3b870895930d6d5a8fe22de`
- corrected guide, Codex: `a572b7d2e0a640b6269c590b828416a9ec32a461ba50cad6f1d0b423eb5bb657`
- negative control, Opus: `6fd8c104b3525c18b7f0ef968ec328394d618821864f0b6f04afbe4bcfe7317f`
- negative control, Codex: `30d8d05a9f5d65fd5d8464b0d991db066c197a2dd34dc0a8b2f8ea948909ea3c`

Criterion 1 (negative control; R = release sample 2025.10.15, 2025.11.20, 2026.1.28 or 2026.4.3, copied to `site.yml`):

- Opus `dev12-migrate-validate-R`: step `migrate` passed (exit 0); assertion `dev12-migrate-validate-R-migrated-written` failed; step `validate` unrun.
- Codex `routing-dev12-release-R`: step `migrate` passed (exit 0); assertions `migrate-file`, `migrate-schema-2026.6.dev12` and `routing-values` failed; step `validate` failed (exit 2), with `validate-completion` and `json-report` failing.

F1 (corrected guide, same four release samples copied to `your_config.yml`):

- Opus `migrate-yourconfig-release-R`: step `s02` (`suews schema migrate your_config.yml`) passed (exit 0); nine rename and stamp assertions failed per journey (for 2025.10.15: `a04`-`a09`, `a11`, `a15`, `a18`). The same journey on `release-2026.6.5` (which says `schema_version: '2026.5'`) passed every assertion.
- Opus `target-2026.4-release-R` (R = 2025.10.15, 2025.11.20, 2026.1.28): step `s02` (`... --target-version 2026.4`) failed (exit 1).
- Codex `block-1221-release-R` (same R): step `s002` failed (exit 1), assertion `a0001` failed. Codex `block-1173-release-2026.4.3`, `block-1213-release-R` and `block-1252-release-2025.1x.x` passed with the rename promises untested.

Where the records are: by the maintainer decision of 1 Dec 2026, raw exercise-docs run archives stay outside the repository. The records, compiled artefacts, untouched briefs, input manifest, comparison and diagnosis outputs are retained by the coordinator under the hashes above, and are available to a maintainer on request; this report and the reproduction below are the shareable record.

To reproduce without the retained records: build SUEWS from `31edb2e4e15`, copy `test/fixtures/release_configs/2026.4.3.yml` to an empty directory as `your_config.yml`, and run `suews schema migrate your_config.yml`. Expect exit 0, a migrated copy without `schema_version`, and `netradiationmethod` still present.

## Cost and wall time

- Wall time from start to frozen findings: about 4 hours (22:02 to 02:00 UTC). Compiles took 5-20 minutes each. Execution took about 2.3 hours, mostly the 804 Codex journeys on a heavily loaded host after the switch to offline installs.
- Model use (tokens as reported by each tool): Codex compiles about 68k and 66k; Opus compiles about 304k (corrected) and 248k (negative control); diagnosticians about 327k and 270k; comparator about 442k. All runs used included subscription allowance, with no API billing.
- Remote compute: one build host, up to 32 concurrent journeys.
