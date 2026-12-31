---
name: prep-release
description: Prepare SUEWS release with pre-flight checks and tag generation.
---

# Prep Release

Guide through release process per the repo's `dev-ref/RELEASE_MANUAL.md`.

## Triggers

- "Prepare release", "prep release", "release SUEWS"
- "Is it time to release?", "should we release?"
- "Create a new version", "tag a release"

## Workflow

This workflow is **workspace-independent** - run from any worktree.

0. **Assess necessity** - Use assessment criteria, check timing and user needs
1. **Select dev tag** - Pick a CI-verified dev tag as release base
2. **Create release branch** - `git checkout -b release/YYYY.M.D origin/master`
3. **Schema version audit and `.devN` collapse** - `git log <last-release-tag>..HEAD -- src/supy/data_model/`. If any commit is a structural change (see `.claude/rules/python/schema-versioning.md` for triggers), collapse any `.devN` schema chain into the plain CalVer target label (`"YYYY.M.devN"` -> `"YYYY.M"`): update `CURRENT_SCHEMA_VERSION` and consolidate `SCHEMA_VERSIONS` in `src/supy/data_model/configuration/version.py`, collapse the dev handlers into a single `(<prev-release>, "YYYY.M")` entry and add the release-tag mapping in `src/supy/util/converter/yaml_upgrade.py` (`_HANDLERS` and `_PACKAGE_TO_SCHEMA`), update `src/supy/sample_data/sample_config.yml` and regenerate `python test/fixtures/sample_short/make_sample_short.py`, and vendor `test/fixtures/release_configs/<VERSION>.yml`. Stop and fix if any are missing -- this was the gap closed in gh#1304.
4. **Benchmark gate (PREREQUISITE)** - Build supy from the release candidate (the selected dev tag / release branch via the `build-suews` artefact or `make dev` -- NOT PyPI, which has nothing yet) and run the multi-version benchmark: require a reproducible fingerprint and **no energy-balance regression vs the previous release**. This **gates the release** -- do NOT proceed to deposit (PR merge, tag, PyPI, GitHub Release, Zenodo) on an unreviewed regression. See `## Benchmark gate`.
5. **CHANGELOG analysis** - Fold `changes/` fragments first (`python scripts/suews/fold_changelog.py`; release notes are cut from `CHANGELOG.md`, so unfolded fragments drop out), then use log-changes or manual for commits without a fragment
6. **Update docs and verify knowledge-pack freshness** - `CHANGELOG.md`, `src/supy/_model_registry/registry.yaml`, `.github/releases/YYYY.M.D.md` (which automatically feeds `https://suews.io/releases/`), and run `python scripts/lint/check_knowledge_pack_freshness.py --base <last-release-tag>` (`src/supy/meson.build` builds `manifest.json` + `chunks.jsonl.gz` into `@OUTDIR@` automatically on every wheel build; never commit `src/supy/knowledge/pack/current/`).
6a. **Docs sanity check** - Export the JSON Schema to a scratch path (`suews schema export -o "${TMPDIR:-/tmp}/suews-schema.json"`; no copy is committed), confirm it carries the released label, and scan for stray `.dev` schema labels per `.claude/rules/docs/release-docs-sanity.md` (or dispatch the `docs-reviewer` agent in release mode, which runs the same scan plus a house-style pass). The banner-free `stable` archive is built post-release by `release-docs-archive.yml` and published by `pages-deploy.yml` (step 11a).
7. **GitHub Release notes** - Create `.github/releases/YYYY.M.D.md` (Markdown)
8. **Issue tracking** - Update the release issue, create sub-issues for manual steps
9. **Submit PR** - Create PR, wait for CI, merge to master
10. **Tag release** - Tag the merge commit on master
11. **Verify** - Monitor Actions, PyPI, GitHub Release, Zenodo
11a. **Publish stable docs** - Because `build-publish_to_pypi.yml` creates the GitHub Release using `${{ github.token }}` (which does not trigger `release: published` workflows), explicitly dispatch `gh workflow run release-docs-archive.yml --ref master -f release_tag=YYYY.M.D`, wait for `suews-docs-YYYY.M.D.tar.gz` to upload to the release, and then dispatch `gh workflow run pages-deploy.yml --ref master` so `https://docs.suews.io/stable/` and `https://suews.io/releases/` reflect the new release. See `.claude/rules/docs/release-docs-sanity.md`.
12. **Record benchmark result** - After publication, append the released version to the benchmark page + `benchmark/results/index.json` and version the Zenodo reproducibility stack (the gate already ran the numbers; this publishes them under the final version). See `## Benchmark gate`.
13. **Update umep-reqs** - PR to update supy version in UMEP-dev/umep-reqs

Details: `references/release-steps.md`

## Issue Tracking and Sub-Issues

The release issue (labelled `2-meta:release`) tracks the overall release. Steps 0-3 and 5-7 are automated by the prep-release workflow and the PR; the **benchmark gate (step 4) is a hard prerequisite that must pass before depositing**. Steps 8-13 are **manual** and must not be closed by the PR merge.

When preparing a release:

1. **Update the release issue** with current version, progress checklist, and governance review results
2. **Create sub-issues** for each manual post-merge step:
   - Submit PR and merge to master (closed by the PR itself)
   - Tag merge commit on master (manual)
   - Verify PyPI, GitHub Release, Zenodo, `release-docs-archive.yml`, and `pages-deploy.yml`
   - Record benchmark result in `benchmark/results/index.json` and `site/benchmark/` (manual)
   - Update `umep-reqs` with `supy[era5]==YYYY.M.D` (manual, separate repo; no `rc1` tag)
3. **Link sub-issues** to the parent release issue using GitHub sub-issues

The parent release issue stays open until all sub-issues are closed. The PR should only close the "Submit PR" sub-issue, not the parent.

## Status Tags and Release Notes

CHANGELOG entries use status tags (`[experimental]`, `[stable]`, `[internal]`) on `[feature]` and `[change]` items. These tags control what appears in public-facing release documentation:

- **`[stable]`** and **untagged** entries -> included in public release notes (`.github/releases/YYYY.M.D.md`, rendered to GitHub Releases and `https://suews.io/releases/`)
- **`[experimental]`** entries -> excluded from release notes; remain only in the CHANGELOG
- **`[internal]`** entries -> excluded from release notes
- **`[bugfix]`**, **`[maintenance]`**, **`[doc]`** entries -> always included (no status tag needed)

When writing GitHub Release notes (`.github/releases/YYYY.M.D.md`), filter the CHANGELOG to include only stable/untagged features and changes alongside all bugfixes, maintenance, and documentation entries. Do not expose experimental features in public release documentation.

## Release Decision

Release when ready. Scoring is guidance only.

**RELEASE NOW** (any one):
- Critical bugfix / security patch
- External deadline

**RECOMMENDED** (score >=5):
- Features (+3), Bugfixes (+2), User-facing change (+2), User/collaborator request (+2), >30 days (+2), >60 days (+3)

**WAIT** (any one):
- <7 days since last, only maintenance, failing tests

## Dev Tag Selection

Dev tags (`YYYY.M.D.dev`) are CI-verified commits. Release from a known-good dev tag to skip redundant local testing.

```bash
# List recent dev tags with CI status (run from any worktree)
git fetch --tags origin
git tag -l "*.dev" --sort=-v:refname | head -5
gh run list --branch master --limit 10
```

Selection criteria:
- CI passed (all workflows green)
- On master lineage
- Recent enough (includes desired changes)
- No critical issues reported since

## Release Checklist

```
[PASS/FAIL] No incomplete prior releases (all merged release PRs have tags)
[PASS/FAIL] Dev tag selected: YYYY.M.D.dev
[PASS/FAIL] CI status: All workflows passed
[PASS/FAIL] On master lineage
[PASS/FAIL] Release branch created
[PASS/FAIL] Schema version sync (sample_config.yml matches CURRENT_SCHEMA_VERSION; run /verify-build)
[PASS/FAIL] Schema version bump covers every structural data_model change since last tag (see .claude/rules/python/schema-versioning.md)
[PASS/FAIL] BENCHMARK GATE (prerequisite, before depositing): candidate build reproducible (byte-identical fingerprint) + per-release schema-valid config + maintainer review of the change vs previous release recorded, informed by `benchmark/check_regression.py --candidate <version>` (exit 1 = stop; exit 3 = within proposed tolerances, review still required; exit 0 only under an approved policy)
[PASS/FAIL] Knowledge pack freshness verified (`python scripts/lint/check_knowledge_pack_freshness.py --base <last-release-tag>`; Meson builds the pack into the wheel automatically -- see gh#1406)
[PASS/FAIL] Docs updated (CHANGELOG, registry.yaml, .github/releases/)
[PASS/FAIL] Docs sanity check (.claude/rules/docs/release-docs-sanity.md): exported JSON Schema carries the released label; no stray .dev schema labels in user-facing docs (scan excludes legitimate dev-cycle narration)
[PASS/FAIL] GitHub Release notes created (.github/releases/)
[PASS/FAIL] Release issue updated, sub-issues created for manual steps
[PASS/FAIL] PR submitted and CI passed
[PASS/FAIL] PR merged to master
[PASS/FAIL] Git tag created on merge commit
[PASS/FAIL] GitHub Release published (triggers Zenodo DOI; then dispatch release-docs-archive.yml explicitly)
[PASS/FAIL] Stable docs published: release-docs-archive.yml uploaded suews-docs-YYYY.M.D.tar.gz and pages-deploy.yml updated https://docs.suews.io/stable/ (no Development Version banner) and https://suews.io/releases/
[PASS/FAIL] Benchmark result recorded: released version added to page + benchmark/results/index.json; Zenodo reproducibility stack versioned
[PASS/FAIL] umep-reqs PR created (UMEP-dev/umep-reqs)
Ready: YES/NO
```

## Common Mistakes

### Incomplete release: PR merged but no tag created

The most common release failure is merging the release PR (step 9) and then forgetting steps 10-11a (tag, verify, and publish stable docs). Without the tag:
- No wheels are built or published to PyPI
- No GitHub Release or Zenodo DOI is created
- The CHANGELOG references a version that does not exist on PyPI

**Recovery:** Complete the release by tagging the merge commit on master:

```bash
git fetch origin master
MERGE_SHA=$(gh pr list --state merged --search "Release YYYY.M.D" \
  --json mergeCommit --jq '.[0].mergeCommit.oid')
git tag -a "YYYY.M.D" "$MERGE_SHA" -m "Release YYYY.M.D"
git push origin "YYYY.M.D"
```

### Starting a new release when a previous one is incomplete

Before starting a new release, check for incomplete releases:

```bash
# Compare merged release PRs to existing tags
gh pr list --state merged --search "Release" --limit 5 --json title,mergeCommit
git tag -l "[0-9]*.[0-9]*.[0-9]*" --sort=-v:refname | head -5
```

If a previous release PR was merged but never tagged, complete that release first. Starting a new release on top of an incomplete one creates confusion in the CHANGELOG and version history.

## Key Commands

```bash
# === Run from any worktree ===

# 1. Select dev tag
git fetch --tags origin
DEV_TAG="2026.1.25.dev"
gh run list --commit $(git rev-parse $DEV_TAG) --json conclusion,name

# 2. Create release branch
VERSION="$(date +%Y.%-m.%-d)"
git fetch origin master
git checkout -b release/$VERSION origin/master

# 3. Update release metadata and notes
# - CHANGELOG.md
# - src/supy/_model_registry/registry.yaml
# - .github/releases/$VERSION.md (GitHub Release notes + https://suews.io/releases/)
git add CHANGELOG.md changes/ src/supy/_model_registry/registry.yaml .github/releases/
git commit -m "docs: update changelog and release notes for $VERSION"

# 4. Submit PR
git push -u origin release/$VERSION
gh pr create --title "Release $VERSION" --body "Release documentation for $VERSION"

# 5. After PR merges, tag the merge commit
git fetch origin master
gh pr list --state merged --search "Release $VERSION" --json mergeCommit --jq '.[0].mergeCommit.oid'
# Use the merge commit SHA to tag
git tag -a "$VERSION" <merge-commit-sha> -m "Release title"
git push origin "$VERSION"

# Abort (if needed)
git tag -d "$VERSION" && git push origin ":refs/tags/$VERSION"
```

## Single Wheel per Platform

Each tag triggers one PyPI upload per platform via GitHub Actions:
- `YYYY.M.D` - cp312-abi3 wheel (installs on cp312..cp3xx)

The runtime pin is `numpy>=1.26`, so the same wheel works in QGIS 3 LTR
(NumPy 1.26.4), QGIS 4 (NumPy 2.x), and any modern Python environment.
The UMEP (`rc1`) variant was retired in 2026-04 once the Rust bridge
removed all NumPy C-ABI dependencies.

## Benchmark gate

The release is benchmarked against the multi-version regression suite (KCL/London, Ward 2016) **as a prerequisite, before any depositing** (PR merge, tag, PyPI, GitHub Release, Zenodo). A regression must be caught and reviewed *before* shipping, not recorded afterwards. The harness lives in `benchmark/`; full method in `benchmark/REPRODUCE.md`.

The gate runs against the **release candidate**, NOT PyPI (the version is not published yet):

1. **Build the candidate** - obtain supy for the selected dev tag / release branch from the `build-suews` CI artefact (preferred -- it is the same wheel that ships) or `make dev` in a clean venv. Do NOT `pip install "supy==<version>"` -- that version does not exist on PyPI until step 11. For older releases, pin a compatible `pandas` (pre-2026 releases need `pandas<3`); keep `numpy` at the wheel's ABI. Save `freeze.txt`.
2. **Per-release config** - generate a config valid in the candidate's OWN schema by a load->dump round-trip in that build (`SUEWSSimulation(canonical).config.model_dump()` to `inputs/config_<version>.yml`); record `config_schema_on_load` + `config_hash`. `suews-convert` is NOT a YAML schema migrator. Never reuse a foreign-schema config silently.
3. **Run + reproducibility** - fetch obs + forcing from the restricted Zenodo record (token via the `ZENODO_TOKEN` secret/env; never print or commit it), then `run_benchmark.py` over the fixed period **twice**; require a byte-identical fingerprint. Log a build/run failure with the exact error rather than inventing a number.
4. **Regression decision (the gate)** - the scientific decision is a **maintainer review** of the candidate's change versus the previous release: compare the candidate's full-period MAE/|MBE| per flux and RSL air-temperature MAE per height, and stop and review before depositing on any material increase. Inform that review with `python benchmark/check_regression.py --candidate <version>` after `assemble_index.py` has added the candidate to `results/index.json`: exit 1 (regression beyond the proposed tolerances, or lost metric coverage) is a hard stop; exit 3 means the candidate is within the proposed tolerances but `benchmark/regression_thresholds.json` records no approved policy, so the review decision still has to be made and recorded (release issue). Only when that file carries an approved policy (`approved: true` with who/when/reference) does exit 0 constitute the decision. A reviewed, accepted shift is recorded as a narrow `exceptions` entry (one pair, axis, quantity, metric, `max_delta`, basis, evidence, reason) so the CI historical sweep stays consistent; do not describe an entry as reviewed unless the review is on record.

After the release is published (step 11), **record** the result (step 12): run `assemble_index.py` -> `benchmark/results/index.json`, update `site/benchmark/` (suite row + per-site detail) so the final version appears, and add it as a new version in the restricted Zenodo reproducibility stack (and the data record if obs/forcing changed). Commit derived stats + the per-release config only; **never** commit obs/forcing (gitignored).

Governance gate: the fully-automated CI version needs the real observations on a **restricted production Zenodo record** plus a `ZENODO_TOKEN` GitHub secret and data-owner (Grimmond-group) sign-off. Until that lands, run the gate manually against the restricted sandbox record; only derived statistics are ever published.

## References

- `benchmark/REPRODUCE.md` - Benchmark method + exact commands
- `references/release-steps.md` - Full step-by-step guide
- `references/assessment-criteria.md` - Decision scoring
- Repo: `dev-ref/RELEASE_MANUAL.md` - Complete manual (in repository root)
