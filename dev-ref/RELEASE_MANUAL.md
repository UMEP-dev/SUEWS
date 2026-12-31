# SUEWS Release Manual

> **Canonical Rules Notice**
>
> Active release rules, sanity checks, and operational skills supersede this manual whenever prose drifts. Always read and execute via:
> - Rules: [`.claude/rules/docs/release-docs-sanity.md`](../.claude/rules/docs/release-docs-sanity.md), [`.claude/rules/python/schema-versioning.md`](../.claude/rules/python/schema-versioning.md), [`.claude/rules/changelog/format.md`](../.claude/rules/changelog/format.md), [`.claude/rules/physics-change-evidence.md`](../.claude/rules/physics-change-evidence.md), and [`.claude/rules/autonomous-workflow.md`](../.claude/rules/autonomous-workflow.md)
> - Skills: `/prep-release` ([`.agents/skills/prep-release/SKILL.md`](../.agents/skills/prep-release/SKILL.md)), `/republish-docs` ([`.agents/skills/republish-docs/SKILL.md`](../.agents/skills/republish-docs/SKILL.md)), `/log-changes` ([`.agents/skills/log-changes/SKILL.md`](../.agents/skills/log-changes/SKILL.md)), and `/queue-pr` ([`.agents/skills/queue-pr/SKILL.md`](../.agents/skills/queue-pr/SKILL.md))

## Executive Summary

SUEWS uses a **CalVer rolling release model** (`YYYY.M.D`) that supports continuous research-software development while providing reproducible, citable releases:
- **Release when ready**, not on a fixed calendar.
- **Nightly and `.dev` builds (`YYYY.M.D.dev`)** publish pre-release wheels to **TestPyPI** (`deploy_testpypi`).
- **Formal tagged releases (`YYYY.M.D`)** publish production `cp312-abi3` wheels to **PyPI** (`deploy_pypi`), create a GitHub Release, and mint a **Zenodo DOI**.
- **Single wheel per platform**: One `cp312-abi3` wheel per `(OS, arch)` installs on CPython 3.12+ and NumPy 1.26+ (covering QGIS 3 LTR, QGIS 4, and standalone Python; the pre-2026-04 `rc1` NumPy-1.x dual-tag variant is retired).
- **Clean release documentation**: `.github/workflows/release-docs-archive.yml` builds a banner-free HTML archive (`suews-docs-YYYY.M.D.tar.gz`) and PDF manual (`suews-docs-YYYY.M.D.pdf`) for a tagged release, and `.github/workflows/pages-deploy.yml` publishes `/docs/stable/`, `/docs/YYYY.M.D/`, `/docs/latest/` (HTML and PDF), and `/releases/` to GitHub Pages (`https://suews.io/docs/`, with `https://docs.suews.io` redirecting via Cloudflare 301).

---

## TL;DR: End-to-End Release Sequence (`/prep-release`)

Never push commits directly to `master`. Prepare every release on a `release/YYYY.M.D` branch, merge via a PR through the GitHub merge queue, and then tag the merge commit:

1. **Select verified `.dev` base & open branch**: Pick a green `YYYY.M.D.dev` commit on `origin/master` and create `release/YYYY.M.D`.
2. **Schema & knowledge-pack audit**: Verify any structural `src/supy/data_model/` changes bumped `CURRENT_SCHEMA_VERSION`, collapsed `.devN` to the plain `YYYY.M` release schema label where applicable (`.claude/rules/python/schema-versioning.md`), synced `sample_config.yml`, and passed `python scripts/lint/check_knowledge_pack_freshness.py --base <last-release-tag>` (Meson builds the knowledge pack into `@OUTDIR@` automatically on every wheel build; never commit `src/supy/knowledge/pack/current/`).
3. **Benchmark gate (hard prerequisite before depositing)**: Build the candidate wheel (`build-suews` CI artefact or `make dev`) and run `benchmark/check_regression.py` over the KCL/London multi-version benchmark (`benchmark/REPRODUCE.md`). Confirm byte-identical reproducibility and maintainer sign-off on any metric shift before merging or tagging.
4. **Update CHANGELOG, release notes & docs sanity**:
   - Fold the per-PR fragments first: `python scripts/suews/fold_changelog.py` (see `changes/README.md`). The GitHub Release notes are cut from `CHANGELOG.md`, so an unfolded fragment is missing from them.
   - Update `CHANGELOG.md` (`### DD Mon YYYY` + `- [category][status] ...`), `src/supy/_model_registry/registry.yaml`, and `.github/releases/YYYY.M.D.md` (filtering out `[experimental]` and `[internal]` items; feeds both GitHub Releases and `https://suews.io/releases/`).
   - Freeze the forcing and output data contracts: for each contract whose current version is a development version (`MAJOR.MINOR.PATCH-dev.N`), replace it with its plain target by the contributor steps in `dev-ref/schema/data_interface_versioning.rst` ("Contributor workflow"), so the release ships exactly one version of each contract. In the release's new `registry.yaml` entry, set `forcing_contract_version` and `output_contract_version` to the versions it ships (the last frozen version for a contract that did not change in the cycle), and confirm `python -m pytest test/unit/test_contract_release_map.py` passes ("Release map" in the same page).
   - Export the JSON Schema to a scratch path (no copy of this on-demand export is committed) and run the stray-`.dev` schema checks in `.claude/rules/docs/release-docs-sanity.md`.
   - Mark the release's configuration schema as pending freeze: add `YYYY.M.D` to `CURRENT_SCHEMA_VERSIONS` in `scripts/data_model/freeze_configuration_schema.py` (the freezer reads the release's lineage label from its `schema_version` in `registry.yaml`), then run `python scripts/data_model/freeze_configuration_schema.py --mark-pending YYYY.M.D`, which adds the tag to `pending` in `src/supy/data_model/configuration/artefacts/index.json` in the canonical form the check requires and then runs `--check`. The schema cannot be frozen yet, because freezing installs the published wheel; `--check` passes with the newest release pending and fails if any formal release has neither an artefact nor a pending entry. Before publication, the same PR also updates the package-to-schema map: `_PACKAGE_TO_SCHEMA` in `src/supy/util/converter/yaml_upgrade.py` is derived from `registry.yaml`, so it gains the tag with the registry entry, and its literal fallback `_PACKAGE_TO_SCHEMA_FALLBACK` and the expected map `RETROSPECTIVE` in `test/unit/test_package_to_schema_derived.py` must both gain `"YYYY.M.D": "<label>"` to stay equal to it. Vendor the release's sample by copying the release branch's schema-collapsed `src/supy/sample_data/sample_config.yml` to `test/fixtures/release_configs/YYYY.M.D.yml` (`cp`, no edits; the tag does not exist until step 6, so `git show YYYY.M.D:...` cannot be used here). The freezer's tests require that fixture for every formal release in `registry.yaml`, and step 6 checks it against the tag (`dev-ref/schema/schema-developer.rst` has the same steps).
5. **Merge Release PR via Merge Queue**: Open `Release YYYY.M.D` PR, wait for `pr-gate`, and enqueue via `/queue-pr` / `gh pr merge --auto`.
6. **Tag the Merge Commit on `master`**:
   ```bash
   git fetch origin master
   MERGE_SHA=$(gh pr list --state merged --search "Release YYYY.M.D" --json mergeCommit --jq '.[0].mergeCommit.oid')
   git tag -a "YYYY.M.D" "$MERGE_SHA" -m "Release YYYY.M.D: <Brief Title>"
   git push origin "YYYY.M.D"
   # The fixture vendored in step 4 must equal the tagged sample byte for byte:
   cmp <(git show "YYYY.M.D":src/supy/sample_data/sample_config.yml) \
       <(git show "YYYY.M.D":test/fixtures/release_configs/YYYY.M.D.yml)
   ```
   `cmp` prints nothing and exits 0 when the two are identical. If it reports a difference, the sample changed after the fixture was copied: re-vendor the fixture from the tag (`git show "YYYY.M.D":src/supy/sample_data/sample_config.yml > test/fixtures/release_configs/YYYY.M.D.yml`) in the step 8 follow-up PR.
7. **Verify PyPI, GitHub Release & Zenodo**: `build-publish_to_pypi.yml` builds all platform wheels (`FULL_PLATFORMS`), runs the `all` test tier across `cp312..cp315`, uploads to PyPI, creates the GitHub Release, and triggers Zenodo DOI minting.
8. **Freeze the Release's Configuration Schema (follow-up PR)**: Once the wheel is on PyPI, open a follow-up PR from `origin/master` that runs, on Linux:
   ```bash
   python scripts/data_model/freeze_configuration_schema.py --release YYYY.M.D
   # Measure and index the supplement and save fixture before --check (see below).
   python scripts/data_model/freeze_configuration_schema.py --check
   python scripts/data_model/freeze_configuration_schema.py --reexport YYYY.M.D
   python scripts/data_model/freeze_configuration_schema.py --append-only origin/master
   ```
   After `--release`, follow the two-environment measurement procedure in `dev-ref/schema/schema-developer.rst`. Run `freeze_configuration_inputs.py --audit-singletons` with the manifest-pinned wheel, compare both results byte for byte, add the supplement and digest to `artefacts/input_forms/` and vendor `saved/YYYY.M.D.yml` under the release fixtures. The loader and migration tools use this evidence to identify the source release. Then run the three verification commands above.

   `--release` installs the published wheel (verified against PyPI's sha256), exports the schema twice and writes `src/supy/data_model/configuration/artefacts/<lineage>/YYYY.M.D/` (`schema.json`, `manifest.json`), and drops the tag from `pending` in `artefacts/index.json`. The manifest's `source` records the commit the schema is exported from and the evidence for it: `--release` reads the build commit from the wheel's `supy/_version_scm.py` (`__commit_hash__`, evidence `wheel-commit-hash`) and resolves it to a full SHA in the local clone, so fetch `origin/master` first; nothing is fetched by SHA. For a wheel that records no commit hash, the freezer infers a build commit (evidence `wheel-build-time`) from the release's manylinux x86_64 wheel on PyPI (the cp312 wheel, or the abi3 one), downloaded and checked against PyPI's sha256 whatever platform the freezer runs on: the files of a manylinux wheel carry one zip timestamp, the build time on the runner's UTC clock, while macOS and Windows wheels carry several. The inferred commit is the newest first-parent commit of `origin/master` (`--base-ref` to change it) committed at or before that time, found by walking first-parent history from the tip rather than by sorting on date. The rule is inferred, not proven: it was checked against the two releases with a direct record of their build commit, 2026.4.3 and 2026.6.5, on their manylinux wheels, and it rests on two premises: that the release was built from the first-parent tip of `origin/master`, and that committer dates order commits as they landed (merge-queue commits are dated when queued). It names the wrong commit if either fails, for example when a commit that leaves the packaged sources unchanged is dated at or before the build time but landed after the checkout, or when the release was built from a commit behind the tip; `origin/master` must also be fetched first (the freezer warns when the inferred commit is the tip of the base ref). A workflow run record or a commit hash in the wheel would settle it. The commit is also accepted only when every source file in the manylinux wheel equals that commit's, apart from the files generated at build time, but that check only guards against a commit with different sources, since several consecutive commits match each wheel. A manylinux wheel whose files carry more than one timestamp is refused. `--source-commit <full sha>` overrides the inference under the same source check against the same wheel; a commit other than the build-time one is recorded as `sources-match-wheel`, which is not necessarily the build commit, since several commits can match (the schema export is the same from any of them). The comparison runs from the wheel to the commit only, because a commit holds package files the wheel does not ship (build helpers, and in some releases modules left out of the install list). `release-build-run`, a build commit identified from the release workflow's run on the tag, is recorded by hand. `--reexport` (network and `uv` needed) fails closed: the recorded commit must already be in the clone and an ancestor of `origin/master` (`--base-ref` to change it; a shallow clone cannot show that), or the release is reported without importing any of its code; it then rebuilds the release's dependency environment from the manifest, exports the schema from `git archive` of that commit, and fails unless the export, and the committed `schema.json`, match the manifest's digest. With no release named it re-exports every frozen release. `--append-only origin/master` fails if any file of a release frozen at the tip of `origin/master` changed in any byte or vanished, or if `index.json` lost a leaf or dropped a pending release without adding its leaf; a branch behind `origin/master` after another release was frozen there must be rebased first. Run before the wheel is on PyPI, `--release` stops with one `FAIL` line naming PyPI's answer (`HTTP 404`) and writes nothing; a `uv` failure is reported the same way. Run on a release that is already frozen, `--release` keeps the committed `source` (no `--source-commit` is needed, and one naming another commit is refused without `--force`) and writes nothing when the export gives the same `schema.json` and the same manifest apart from the record of the freezing environment (interpreter and pydantic versions, wheel and its sha256, dependency cut-off; it says so when only that record differs, and keeps the committed one), and refuses when anything else differs (`--force` replaces the leaf, and is meant only for fixing the generator). In the same PR, add the release to `CURRENT_SCHEMA_VERSIONS`, `RELEASED_DIGESTS` (the new manifest digest from `index.json`) and `SAMPLE_BARE_SCHEMA_ERRORS` in `test/unit/test_frozen_configuration_schema.py`; that test reads its list of frozen releases from `registry.yaml` and the index's `pending` list. For `SAMPLE_BARE_SCHEMA_ERRORS`, run `python -m pytest test/unit/test_frozen_configuration_schema.py -k bare_schema_errors`: for a frozen release with no entry the test fails and prints the entry, the errors `jsonschema` reports when the release's vendored sample is checked against its frozen schema; read it, then add it as printed. `--check` fails while an older release is still pending, so freeze each release before the next one is tagged. A hotfix that keeps its release's schema label shares that lineage: `frozen_schema.schema(<label>)` still answers when the two `schema.json` files are identical, and refuses, naming both releases, when they differ, so callers then name the release.
9. **Publish Banner-Free `stable` Docs (`release-docs-archive.yml` + `pages-deploy.yml`)**: Because `build-publish_to_pypi.yml` creates the GitHub Release with `${{ github.token }}` (whose `release: published` event does not trigger other workflows), dispatch `release-docs-archive.yml` explicitly, wait for `suews-docs-YYYY.M.D.tar.gz` to upload, then dispatch `pages-deploy.yml`:
   ```bash
   gh workflow run release-docs-archive.yml --ref master -f release_tag=YYYY.M.D --repo UMEP-dev/SUEWS
   # Once suews-docs-YYYY.M.D.tar.gz is attached to the GitHub Release:
   gh workflow run pages-deploy.yml --ref master --repo UMEP-dev/SUEWS
   ```
   Verify `https://docs.suews.io/stable/inputs/forcing-data.html` contains zero occurrences of `built from a development version`, and confirm the new entry appears on `https://suews.io/releases/`.
10. **Post-Release Follow-Through**: Record the released version in `benchmark/results/index.json` + `site/benchmark/`, open a PR to `UMEP-dev/umep-reqs` bumping `supy` to `supy[era5]==YYYY.M.D` (standard version, no `rc1`; the extra `era5` is needed by the Copernicus tool of UMEP), and optionally announce on the [SUEWS Community Forum (Discourse)](https://community.suews.io).

---

## 1. Single Wheel Architecture (PyPI vs TestPyPI)

### One `cp312-abi3` Wheel per `(OS, arch)`
Each build produces **one `cp312-abi3` wheel per platform** (`manylinux` `x86_64`, `macosx` `arm64`, `win` `AMD64`):
- `src/suews_bridge/` uses PyO3 `abi3-py312` with **zero NumPy C-ABI coupling**, so one wheel installs across CPython 3.12 through 3.15 and works with `numpy>=1.26` (both NumPy 1.26.4 in QGIS 3 LTR and NumPy 2.x in QGIS 4).
- The pre-2026-04 `rc1` dual-tag UMEP wheel workflow (`BUILD_UMEP_VARIANT` / `retag_umep_wheel.py`) is **retired**. Never push `rc1` tags for UMEP or `umep-reqs`; `UMEP-dev/umep-reqs` must pin the plain `YYYY.M.D` release on PyPI, with the extra `era5`.

### Where Builds Publish (`build-publish_to_pypi.yml`)

| Trigger | Version Example | Test Matrix | Destination |
|---------|-----------------|-------------|-------------|
| **Nightly schedule** (`2 AM UTC`) | `2026.5.10.dev` (auto-tagged) | `FULL_PLATFORMS`, `all` tier; `abi3_smoke` on `cp313..cp315` | **TestPyPI** (`deploy_testpypi`) |
| **Manual `.dev` tag push** | `2026.5.10.dev` | `FULL_PLATFORMS`, `all` tier; `abi3_smoke` on `cp313..cp315` | **TestPyPI** (`deploy_testpypi`) |
| **Formal release tag push** (no `.dev`) | `2026.5.10` or `2026.5.10.1` | `FULL_PLATFORMS`, `all` tier; `abi3_smoke` on `cp313..cp315` | **PyPI** (`deploy_pypi`) + GitHub Release + Zenodo DOI |

**All-Platform Gate**: Both `deploy_pypi` and `deploy_testpypi` require the `tooling` and `unit` lanes, `build_mcp`, and **every** platform's wheel build with the `native`, `os_compat` and `abi3_smoke` lanes chained to it (`needs.build_wheels.result == 'success'`) to succeed. Partial platform uploads do not occur. (`suews-mcp` wheels are excluded from PyPI/TestPyPI upload because the MCP server ships via the git agent plugin.)

Installing a `.dev` build from TestPyPI for pre-release testing:
```bash
pip install --index-url https://test.pypi.org/simple/ \
  --extra-index-url https://pypi.org/simple/ \
  "supy==2026.5.10.dev0"
```

---

## 2. Release Workflow Diagram

```mermaid
flowchart TD
    Start(["Start: /prep-release"]) --> DevTag["1. Pick green YYYY.M.D.dev commit & branch release/YYYY.M.D"]
    DevTag --> Audit["2. Audit schema version, collapse .devN schema if applicable, verify knowledge-pack freshness"]
    Audit --> Bench["3. Run pre-release Benchmark Gate (check_regression.py)"]
    Bench --> BenchOK{"Benchmark & maintainer review OK?"}
    BenchOK -->|No| StopBench(["Stop: investigate regression before depositing"])
    BenchOK -->|Yes| PrepDocs["4. Update CHANGELOG, registry.yaml, .github/releases/ & docs sanity scan"]
    PrepDocs --> OpenPR["5. Open Release PR & merge via GitHub Merge Queue"]
    OpenPR --> TagMaster["6. Tag merge commit YYYY.M.D on origin/master & push tag"]
    TagMaster --> Actions["7. CI builds FULL_PLATFORMS wheels -> PyPI + GitHub Release + Zenodo DOI"]
    Actions --> Freeze["8. Follow-up PR: freeze_configuration_schema.py --release YYYY.M.D (writes the leaf, drops the tag from pending)"]
    Freeze --> Archive["9. Dispatch release-docs-archive.yml (tarball), then dispatch pages-deploy.yml"]
    Archive --> PostSteps["10. Verify Pages stable banner-free & /releases/, record benchmark index, PR to umep-reqs, announce on Discourse"]
```

---

## 3. Documentation on GitHub Pages (`release-docs-archive.yml` + `pages-deploy.yml`)

Documentation is hosted on GitHub Pages at `https://suews.io/docs/` (with `https://docs.suews.io` redirecting via Cloudflare 301), and the editorial release timeline is served at `https://suews.io/releases/`. See [`.claude/rules/docs/release-docs-sanity.md`](../.claude/rules/docs/release-docs-sanity.md) and `/republish-docs` for full details.

### How `latest`, `stable`, and Numbered Versions Work
- **`latest`**: `.github/workflows/pages-deploy.yml` builds Sphinx HTML and PDF (`suews-docs-latest.pdf`) from `master` with `SUEWS_DOCS_VERSION_MATCH=latest`. Because `master` resolves to a `.dev` version, `docs/source/conf.py` intentionally emits the `"Development Version"` announcement banner on `latest`.
- **`stable` and numbered `/YYYY.M.D/` versions**: Must **not** show the `"Development Version"` banner or stray `.dev` schema versions. Each published release is archived as `suews-docs-YYYY.M.D.tar.gz` and `suews-docs-YYYY.M.D.pdf` on its GitHub Release by `release-docs-archive.yml`, and `pages-deploy.yml` unpacks all release archives and PDFs into `/docs/<tag>/`, aliases the newest CalVer release to `/docs/stable/`, refreshes `/docs/switcher.json`, and regenerates `/releases/`.

### Release Docs Archive (`release-docs-archive.yml`)
Because `build-publish_to_pypi.yml` creates the formal `YYYY.M.D` GitHub Release using `${{ github.token }}`, GitHub Actions recursion protection prevents that event from triggering `release-docs-archive.yml` automatically (`release: published` fires only for releases published manually or with a separate token). Dispatch the workflow explicitly once the GitHub Release exists:

```bash
gh workflow run release-docs-archive.yml --ref master -f release_tag=YYYY.M.D --repo UMEP-dev/SUEWS
```

What `release-docs-archive.yml` does:
1. Checks out `refs/tags/YYYY.M.D` and verifies `get_version_from_git("YYYY.M.D")` has no `.dev` suffix.
2. Runs a clean Sphinx build with `SUEWS_DOCS_BASE_URL=https://suews.io/docs` and `SUEWS_DOCS_VERSION_MATCH=YYYY.M.D`.
3. Asserts that the development banner does **not** appear in the rendered HTML.
4. Uploads `suews-docs-YYYY.M.D.tar.gz` and `suews-docs-YYYY.M.D.pdf` to the GitHub Release (`--clobber`) without touching git tags (pass `-f pdf_only=true` when backfilling a PDF manual onto an already-archived release without regenerating its HTML tarball).

Once the archive is attached, dispatch `pages-deploy.yml` so `/docs/stable/`, `/docs/YYYY.M.D/`, `/docs/switcher.json`, and `/releases/` publish the new release:

```bash
gh workflow run pages-deploy.yml --ref master --repo UMEP-dev/SUEWS
```

### Rebuilding vs Revising Docs for an Already-Released Version (`/republish-docs`)
- **Rebuilding an unchanged release archive**: if the archive for an existing tag `YYYY.M.D` is missing or needs a fresh build of the tagged sources, dispatch `release-docs-archive.yml --ref master -f release_tag=YYYY.M.D`, wait for the tarball upload, dispatch `pages-deploy.yml --ref master`, and verify zero matches for `built from a development version`:
  ```bash
  gh workflow run release-docs-archive.yml --ref master -f release_tag=YYYY.M.D --repo UMEP-dev/SUEWS
  # Wait for suews-docs-YYYY.M.D.tar.gz to upload, then:
  gh workflow run pages-deploy.yml --ref master --repo UMEP-dev/SUEWS
  curl -fsSL https://docs.suews.io/stable/inputs/forcing-data.html \
    | grep -c "built from a development version"   # must print 0
  curl -fsSL https://docs.suews.io/YYYY.M.D/inputs/forcing-data.html \
    | grep -c "built from a development version"   # must print 0
  ```
- **Revising content after a tag is cut**: `release-docs-archive.yml` defaults to `refs/tags/<release_tag>`, so merging a doc fix onto `master` does not silently alter existing releases. To publish revised documentation for a frozen software release `YYYY.M.D` without cutting a new code release or touching PyPI/Zenodo, branch from the release tag (`git checkout -b docs/YYYY.M.D YYYY.M.D`), commit or cherry-pick the doc changes so generated API/parameter docs still match the released code, push the branch, and dispatch `release-docs-archive.yml` with `docs_ref` and an optional `docs_revision` label (for example `doc1`):
  ```bash
  gh workflow run release-docs-archive.yml --ref master \
    -f release_tag=YYYY.M.D \
    -f docs_ref=docs/YYYY.M.D \
    -f docs_revision=doc1 \
    --repo UMEP-dev/SUEWS
  # Once uploaded, republish GitHub Pages:
  gh workflow run pages-deploy.yml --ref master --repo UMEP-dev/SUEWS
  ```
  This keeps the software version clean (`YYYY.M.D`, banner-free), stamps `YYYY.M.D (docs doc1)` on the PDF cover (and in the HTML footer + revision commit link on releases whose `conf.py` supports `SUEWS_DOCS_REVISION` and `SUEWS_DOCS_COMMIT_REF`), refreshes `suews-docs-YYYY.M.D.tar.gz` and `suews-docs-YYYY.M.D.pdf` in place on the existing GitHub Release, and archives `suews-docs-YYYY.M.D-doc1.pdf` without overwriting any previously published revision snapshot. Historical note: for `2026.6.5` (which supports `SUEWS_DOCS_VERSION_REF` but predates `SUEWS_DOCS_REVISION` / `SUEWS_DOCS_COMMIT_REF`), cherry-pick the `conf.py` revision-env hunk onto `docs/2026.6.5` if you also want the HTML footer to link the revision commit; for older tags (`<= 2026.4.3`, which predate `SUEWS_DOCS_VERSION_REF` and ref-aware `get_ver_git.py`), cherry-picking both `get_ver_git.py` and the `docs/source/conf.py` revision-env hunk onto `docs/<tag>` is required before running `docs_ref` (the workflow fails fast if either is absent).

---

## 4. Pre-Release Gates in Detail

### 4.1 Schema Version & Docs Sanity Audit
1. Inspect `git log <last-release-tag>..origin/master -- src/supy/data_model/`.
2. Confirm structural schema changes follow [`.claude/rules/python/schema-versioning.md`](../.claude/rules/python/schema-versioning.md):
   - Any `.devN` schema cycle (`2026.5.dev1..devK`) is collapsed to the released `CURRENT_SCHEMA_VERSION` (`2026.5`) in the release PR, with `SCHEMA_VERSIONS`, `sample_config.yml`, and `yaml_upgrade.py::_HANDLERS` aligned.
3. Export the JSON Schema to a scratch path (no copy of this on-demand export is committed) and check it and `docs/source/` for stray `.dev` user-facing schema strings:
   ```bash
   suews schema export -o "${TMPDIR:-/tmp}/suews-schema.json"
   grep -nE '"(version|schema_version|title)": "[^"]*\.dev' "${TMPDIR:-/tmp}/suews-schema.json"   # want no output
   grep -rn "schema 2026\.[0-9]*\.dev\|v2026\.[0-9]*\.dev[0-9]\|\"version\": \"2026\.[0-9]*\.dev" \
     docs/source/ | grep -vi "collapsing\|development cycle\|dev1\.\.\|dev1.*dev14"
   ```
4. Verify the bundled knowledge pack builds cleanly against the release base (`src/supy/meson.build` generates `manifest.json` and `chunks.jsonl.gz` into `@OUTDIR@` on every wheel build, so `src/supy/knowledge/pack/current/` remains untracked in git):
   ```bash
   python scripts/lint/check_knowledge_pack_freshness.py --base <last-release-tag>
   ```

### 4.2 Benchmark Gate (`benchmark/`)
Before merging the release PR or pushing the release tag, evaluate the candidate build (from the `build-suews` CI wheel artefact or `make dev` -- **not** PyPI, where the new version does not yet exist) against the multi-version benchmark (`benchmark/REPRODUCE.md`):
1. Dump a candidate-schema-valid config via `SUEWSSimulation(canonical).config.model_dump()`.
2. Fetch the restricted Zenodo observation/forcing record with `benchmark/data_supply.py` (`ZENODO_TOKEN` in env, never printed or committed), then run `benchmark/run_benchmark.py` once: it runs the simulation twice and asserts a byte-identical stats fingerprint.
3. Run `python benchmark/check_regression.py --candidate <version>` and record the maintainer's review of full-period flux MAE/`|MBE|` and RSL air-temperature MAE vs the previous release on the `2-meta:release` tracking issue. Do **not** deposit a release with an unreviewed regression.

### 4.3 `CHANGELOG.md` and Public Release Notes Filtering
Follow [`.claude/rules/changelog/format.md`](../.claude/rules/changelog/format.md):
```markdown
### 15 Aug 2026

- [feature][stable] Added new snow density parameterisation (#1234)
- [feature][experimental] Added prototype roof moisture coupling (#1240)
- [bugfix] Fixed snow melt energy balance closure (#1245)
- [maintenance] Updated CI matrix floor check (#1250)
- [doc] Expanded forcing-data tutorial (#1252)
```
When writing `.github/releases/YYYY.M.D.md` (which feeds both GitHub Releases and `https://suews.io/releases/`):
- **Include**: `[feature][stable]` (and untagged legacy features), `[change][stable]`, and all `[bugfix]`, `[maintenance]`, and `[doc]` entries.
- **Exclude**: `[experimental]` and `[internal]` entries (they stay in `CHANGELOG.md` only until promoted to `[stable]`).

---

## 5. Versioning, Patch Hotfixes, and Pre-Release Testing

### Version Format
- **Formal release**: `YYYY.M.D` (no leading zeros on month or day, for example `2026.6.5`).
- **Patch / hotfix release**: `YYYY.M.D.PATCH` (for example `2026.6.5.1`) for urgent post-release security, crash, installation, or calculation fixes.
- **Development / TestPyPI build**: `YYYY.M.D.dev` (published to TestPyPI, never PyPI).

### Hotfix Procedure (`YYYY.M.D.PATCH`)
Even for urgent hotfixes, **do not push directly to `master`**:
1. Branch from `origin/master` (`git checkout -b fix/hotfix-YYYY.M.D.1 origin/master`).
2. Implement the minimal fix + regression test, add a `changes/` fragment and commit it with the fix, then fold it (`python scripts/suews/fold_changelog.py`, which dates fragments by their commit; or pass `--date YYYY-MM-DD`) and commit the folded `CHANGELOG.md`, update `.github/releases/YYYY.M.D.1.md`, and run `make test-smoke && make test`.
3. Open a PR, pass `pr-gate`, and merge via the merge queue.
4. Tag `YYYY.M.D.1` on the merge commit on `origin/master` and push the tag; once PyPI and the GitHub Release complete, dispatch `release-docs-archive.yml --ref master -f release_tag=YYYY.M.D.1` if you want an archive attached to the GitHub Release. **Current Pages limitation**: `scripts/suews/assemble_docs_site.py` and `scripts/suews/build_releases_page.py` recognise only three-component `YYYY.M.D` CalVer tags (four-component patch tags sort below `YYYY.M.D` and are excluded from `/releases/`), so promoting a patch tag to `/docs/stable/` or `/releases/` requires extending those publishers in a separate change first.

Registry, `pending` and freezing for a hotfix, as the code stands: the freezer accepts four-part tags and orders `YYYY.M.D.1` after `YYYY.M.D`. If a hotfix tag is added to `registry.yaml` with a `schema_version`, it becomes a formal release for `freeze_configuration_schema.py --check`, which then requires a frozen leaf or a `pending` entry for it (and a `CURRENT_SCHEMA_VERSIONS` entry), and the freezer's tests require `test/fixtures/release_configs/YYYY.M.D.1.yml`; it is marked and frozen with `--mark-pending` and `--release` like any release, under its base release's lineage directory when the schema label is the same. `pending` may hold only the newest formal release, so a hotfix tagged before its base release's freeze PR has merged is refused until that PR merges. A tag older than the newest formal release, such as a backport hotfix of an earlier release cut after a newer release, can be neither pending nor frozen under the current rule: `--check` requires a leaf or a `pending` entry for every formal release in `registry.yaml`, `pending` may hold only the newest, and `--release` refuses to start while `--check` fails. How such a tag is handled has not been decided. Whether hotfix releases are added to `registry.yaml` at all has not been decided; no hotfix tag is in it today.

### Pre-Release Testing via TestPyPI
To validate platform wheels with external collaborators before cutting a formal PyPI release, push a `.dev` tag (`YYYY.M.D.dev`) on a green `origin/master` commit (or trigger `build-publish_to_pypi.yml` via `workflow_dispatch` with `deploy_target=testpypi`). Collaborators install from TestPyPI without polluting production PyPI history or minting a Zenodo DOI.

---

## 6. Zenodo Integration & Academic Citation

Zenodo-GitHub archiving is **active** on `UMEP-dev/SUEWS` (configured via `.zenodo.json` in the repository root and the GitHub-Zenodo webhook):
- Every formal GitHub Release created from a `YYYY.M.D` tag automatically deposits a versioned archive on Zenodo and mints a version-specific DOI within ~5-10 minutes.
- `.dev` TestPyPI builds do **not** create GitHub Releases and do **not** mint Zenodo DOIs.

Citation format:
```text
SUEWS dev team (2026). SUEWS vYYYY.M.D: <Release Title>.
Zenodo. https://doi.org/10.5281/zenodo.XXXXXXX
```

---

## 7. Release Checklist Summary

- [ ] No prior merged `Release YYYY.M.D` PR left untagged (`gh pr list --state merged --search "Release"`)
- [ ] Green `YYYY.M.D.dev` base commit selected on `origin/master`; `release/YYYY.M.D` branch created
- [ ] Structural `data_model` audit complete; `.devN` schema collapsed if applicable; `sample_config.yml` synced; no stray `.dev` labels in `docs/source/`
- [ ] Knowledge pack freshness verified via `python scripts/lint/check_knowledge_pack_freshness.py --base <last-release-tag>` (built into wheel by Meson; untracked in git)
- [ ] Pre-release **Benchmark gate** passed and recorded on the `2-meta:release` issue
- [ ] `changes/` fragments folded into `CHANGELOG.md`; `CHANGELOG.md`, `src/supy/_model_registry/registry.yaml`, and `.github/releases/YYYY.M.D.md` prepared (`[experimental]`/`[internal]` filtered out of public notes)
- [ ] Data contracts frozen: no `-dev.N` contract version left; the release's `registry.yaml` entry names its `forcing_contract_version` and `output_contract_version`; `test/unit/test_contract_release_map.py` passes
- [ ] Release tag added to `CURRENT_SCHEMA_VERSIONS` in `scripts/data_model/freeze_configuration_schema.py` and marked pending with `freeze_configuration_schema.py --mark-pending YYYY.M.D`; `_PACKAGE_TO_SCHEMA_FALLBACK` and the expected map in `test/unit/test_package_to_schema_derived.py` extended; release sample copied from the release branch to `test/fixtures/release_configs/YYYY.M.D.yml`; `freeze_configuration_schema.py --check` passes
- [ ] Release PR merged to `master` through the GitHub merge queue
- [ ] Annotated tag `YYYY.M.D` created on the merge commit and pushed to `origin`; the vendored release sample is byte-identical to the tagged `sample_config.yml` (`cmp`, step 6)
- [ ] PyPI (`https://pypi.org/project/supy/`), GitHub Release, and Zenodo DOI verified
- [ ] Follow-up PR merged: `freeze_configuration_schema.py --release YYYY.M.D` wrote the leaf (with its `source` commit) and dropped the tag from `pending`. Two wheel measurements agree on the indexed input forms and saved fixture. `--check`, `--reexport YYYY.M.D` and `--append-only origin/master` pass; the unit test's `CURRENT_SCHEMA_VERSIONS`, `RELEASED_DIGESTS` and `SAMPLE_BARE_SCHEMA_ERRORS` moved with it
- [ ] `release-docs-archive.yml --ref master -f release_tag=YYYY.M.D` dispatched and `suews-docs-YYYY.M.D.tar.gz` uploaded; `pages-deploy.yml --ref master` dispatched and `https://docs.suews.io/stable/` verified free of `built from a development version` and `https://suews.io/releases/` updated
- [ ] Benchmark result recorded in `benchmark/results/index.json` + `site/benchmark/`; `UMEP-dev/umep-reqs` PR opened with `supy[era5]==YYYY.M.D`; optional announcement posted on [https://community.suews.io](https://community.suews.io)
