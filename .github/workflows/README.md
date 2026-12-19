# GitHub Actions Workflows for SUEWS

This directory contains GitHub Actions workflows for the SUEWS project.

## Available Workflows

### 1. Format Master (`format-master.yml`)
Post-merge formatting workflow that:
- Runs when Python/Fortran code is pushed to master
- Formats Python code using ruff v0.8.6
- Formats Fortran code using fprettify v0.3.7
- Commits formatting changes directly to master
- Simpler than PR-based formatting (no double-build overhead)

### 2. Build and Publish (`build-publish_to_pypi.yml`)
Automated build and publish workflow that:
- Builds wheels for multiple platforms (Linux, macOS, Windows)
- Supports Python 3.12-3.15
- Runs tests on each platform
- Publishes to TestPyPI on nightly/dev tag builds
- Publishes to PyPI on tagged releases
- Skips builds for auto-format commits (via `[skip ci]`)

**Manual Dispatch Options:**

When triggering via Actions tab → "Run workflow", you can configure:
- **matrix_config**: Choose build matrix
  - `full` - All platforms, all Python versions (default)
  - `pr` - Reduced: Linux + macOS ARM + Windows, Python 3.12 + 3.15
  - `minimal` - Linux only, Python 3.12 + 3.15
  - `custom` - Use individual platform/Python toggles
- **deploy_target**: `none` (validation) or `testpypi` (PyPI restricted to tags)
- **test_tier**: `smoke`, `core`, `cfg`, `standard`, or `all`

Every cp312-abi3 wheel also covers the current Windows QGIS 3 LTR and QGIS 4
Python line. Both use Python 3.12 on Windows; the runtime pin is
`numpy>=1.22` and the Rust bridge has no NumPy C-ABI dependency.

**Test tier routing (Schema 2, `GATE_AXIS_SCHEMA=2`):**
- **Source-checkout lanes (`tooling`, `unit`)** start at `t=0` via
  `test-source-lane-reusable.yml` on Linux with `SUEWS_SOURCE_LANE_ONLY=1`
  without waiting for a wheel or MCP build (`unit` runs in 4 shards on every
  event except the smoke, core and cfg tiers). Each source-lane job runs its selection in two passes:
  everything but `serial` modules on four xdist workers, then the `serial`
  modules without workers. Each pass writes its metrics under `$RUNNER_TEMP`;
  the merge (`scripts/suews/pytest_ci_metrics_merge.py`, given both raw pass
  statuses) stages the lane's document and its summary table there, and only
  when it exits 0 does the step move the document to its `ci-metrics/` path
  (`mv -T`, never into a directory there) and append the table to the step
  summary; otherwise the step appends one refusal line (also printed on stderr
  if the step summary cannot be written) and the lane publishes no document.
  Any file already at that path is removed before the passes run, and the
  upload step uploads only that path (`scripts/suews/README.md`, "Merging a
  second, serial pass").
- **Wheel-build jobs** run `physics` tests once per selected
  platform/architecture (`build-wheels-reusable.yml`). On Python/util/CI/test
  PRs outside the four full-physics triggers, `physics-core` runs inside the
  wheel job (smoke plus `test_sample_run_reproduces_reference_exactly`). On
  Fortran/Rust/build PRs, PRs labelled `0-physics:change` or
  `0-numerics:change`, and the merge queue, `physics-full` runs every physics
  test including `slow`.
- **Wheel-backed lanes (`native`, `os_compat`, `abi3_smoke`)** are chained
  behind each platform's own wheel build inside `build-wheels-reusable.yml` via
  `test-wheel-lane-reusable.yml`, so each platform starts as soon as its own
  wheel exists. `native` runs on the build Python (`cp312`) per built OS and
  `os_compat` per built Windows and macOS platform (on Linux every `os_compat`
  test is already selected in its primary lane, so a default Linux-only pull
  request has no `os_compat` job); `abi3_smoke` installs the `cp312-abi3` wheel onto non-floor CPython
  versions (`cp315` on PRs; `cp313`..`cp315` nightly and on tag releases;
  skipped in the merge queue).
- **Three layers.** Pull requests build and test on Linux only (add
  `0-ci:full-matrix` to opt into Linux, macOS arm64, and Windows). The merge
  queue runs Linux at `physics-full` with sharded `unit` and `native`, and in
  parallel builds the Windows wheel with `smoke` physics while keeping
  ready-tier `native` and `os_compat`; macOS is not in the queue (a tests-only
  queue group stays Linux only). The nightly keeps the full matrix on master
  (dropping `macos-15-intel` from `abi3_smoke` due to runner scarcity); its
  tracking workflow (`scheduled-run-tracker.yml`) names the PRs merged since
  the last green night (#2241). Tag releases build and test the full matrix,
  and every publish job requires `tooling`, `unit`, `build_wheels`, and
  `build_mcp` to succeed.
- **Linux full-physics tests run in parallel on PRs and in the merge queue.**
  When `test_tier` is `standard` or `physics-full`, the Linux wheel uploads
  untested (`CIBW_TEST_SKIP`), then its physics tests fan out at once:
  - `physics | cp312 | manylinux x86_64 shard K-of-2` (`K-of-4` for
    `physics-full`) runs the physics tier in the same manylinux2014 image the
    wheel is built in, with `SUEWS_REFERENCE_LANE=1`; `fortran probes | cp312 |
    manylinux x86_64` builds the Fortran probe libraries once in parallel with
    the wheel;
  - `native | cp312 | manylinux x86_64 shard K-of-2` runs Linux native tests in
    two shards.

  `test layout` (`scripts/suews/ci_test_layout.py --schema 2`) turns the call's
  inputs into those jobs; small tiers (`smoke`, `core`, `cfg`) and
  `physics-core` stay inside the wheel job and are never sharded. The source,
  wheel-backed, and physics shard lanes install with uv and a cache. The
  lowest-direct dependency smoke tests run inside the Linux call as soon as its
  wheel exists.
- **Core tests always pass on Linux before a merge.** The `Core-test guard
  (Linux)` job (`scripts/suews/check_core_guard.py --schema 2`) runs on every
  ready-tier run (`physics-core`, `standard`, or `physics-full`) and `PR build
  validation` requires it. It reads the Linux lanes' per-test metrics and the
  suite inventory recorded by the Linux `cp312` `native` cell with no `-m`
  (`scripts/suews/pytest_inventory.py`), and fails unless:
  - each Linux lane ran exactly what its tier selects, with every shard
    present, disjoint and in its own hash bucket;
  - every `core` test of the lane's axis has the outcome `passed`; a skip is
    accepted only by exact node id with a reason in
    `scripts/suews/core_guard_allowlist.json`, and an entry that no longer
    applies fails;
  - `test_sample_run_reproduces_reference_exactly` passed in the physics lane.

  Two kinds of test cannot run in a Linux lane, and each needs its own
  allowlist entry: a core test marked `qgis` (no tier before merge runs
  `qgis`), by node id with the outcome `not run`, and a test module that skips
  while it is collected (`pytest.importorskip`), which contributes no node ids
  at all, by module path. **The single exemption** is a run whose paths need no
  build (`needs-build` false and no physics or numerics label), in practice a
  documentation-only change: it builds no wheel and runs no tests, so neither
  the lanes nor the guard run.
- The `0-ci:full-matrix` label opts a pull request into every PR platform
  (Linux, macOS arm64, Windows); use it for build-system, Fortran I/O and
  path-handling changes. It is read live when the run starts, so add it and
  then re-run the workflow (or push). The `pr_api_lane` dispatch input
  (backward-compatible input key) enables the Schema 2 pull-request sharding
  layout (Linux `native` 2-way sharded, split Linux
  full-physics shards) and `Core-test guard (Linux)` on a manual dispatch so
  the PR layout can be measured on a branch.
- The nightly `Tolerance spread` group (`tolerance-spread-reusable.yml`, also on
  dispatch with the `tolerance_spread` input) installs the built wheel on the
  two CPython bookends per platform and records the zero-tolerance spread of
  the sample comparison; it records and never gates.
- The nightly Python coverage jobs (`Python coverage (Linux cp312 shard K-of-4)`
  and `Python coverage combine (Linux cp312)`, also on dispatch with the
  `python_coverage` input), chained inside the Linux `build-wheels-reusable.yml`
  call behind that wheel only, install the Linux cp312 wheel on four parallel
  runners, run the whole suite except `qgis` and the exhaustive validator
  mutation sweep (which the nightly unit lane runs) across four SHA-256 node-id
  shards (`scripts.suews.pytest_shard`) with four workers each under coverage,
  certify each shard session via `scripts.suews.pytest_ci_metrics` and
  `scripts.suews.pytest_coverage_guard` and stage its combined `.coverage`
  database under a non-dot filename beside a completion marker
  (`scripts/suews/coverage_shards.py stage`), and then validate and combine all
  four shard databases in `python_coverage_combine` (`scripts/suews/coverage_shards.py combine`, failing
  closed if any shard is missing, incomplete, or corrupt) before uploading
  `coverage.json` and `coverage.xml` as the `python-coverage` artefact with a
  per-package summary; the coverage settings live in `pyproject.toml`, and
  `scripts/suews/README.md` documents the equivalent local selection and
  filtered reporting commands. Both jobs carry `continue-on-error: true` and
  record without gating.
- `smoke` excludes both `medium` and `slow`; `core` and `cfg` exclude `slow`.
  `standard` includes non-slow tests plus essential `core` regressions even
  when they are slow. All normal tiers exclude `qgis`; `all` is reserved for
  scheduled builds, tagged releases, and explicit manual validation.
- On `physics-core`, `standard`, and `physics-full` pull requests, the
  blocking (Gate G6, wired into `pr-gate`) `Test duration guard (Linux cp312)` job
  (`scripts/lint/check_test_duration.py`) compares the Linux `tooling`, `unit`,
  `native`, and `physics` metrics against the schema 3 baseline in
  `scripts/lint/test_duration_baseline.json`, passing the PR's tier as
  `--tier "$TEST_TIER"`. A lane whose artefacts all ran on one CPU model that
  the baseline holds with at least five source runs is compared with baseline
  runs on that hardware kind; every other lane uses the two-band runner
  estimator, and the job summary names the comparison each lane used (#2675).
  The job also downloads the lane metrics of the successful `merge_group` run
  of the commit the PR is merged onto (the first parent of the PR merge
  commit; for a lane that run skipped, the nearest earlier first-parent
  merge-queue run that recorded it: the base commit and up to seven before it) and, once
  the base branch's script accepts `--base-run`, judges each
  lane by its scaled total against that run's, so tests merged since the last
  baseline refresh no longer count against the PR. The walk back stops at a
  commit with no successful merge-queue run or with one older than 13 days
  (artefacts expire after 14 and then drop out of the listing that tells a
  skipped lane from a recorded one), and a lane a run recorded but
  that fails to download is not taken from an older run; such a lane, or one
  the base run cannot judge, falls back to the committed baseline (#2828). The baseline is stratified: top-level `lanes` hold the
  PR/merge-queue cohort used for `physics-core`, `standard`, and
  `physics-full`, while `tiers["all"]` holds the scheduled-nightly cohort
  selected only by `--tier all` (no CI job runs that yet; use it offline on
  nightly artefacts). Under `physics-core` the physics lane runs only its smoke
  witness, so it is checked for completeness and reported as `skipped`
  (`tier_subset`) rather than compared; the CI summary comment names it as not
  compared. Collaborators with label permissions may apply
  `0-ci:duration-guard-ok` to skip the duration-guard check for deliberate
  suite growth or baseline skew while keeping `cost_markers_pr` blocking; like
  `0-ci:full-matrix`, the label is read live when the job starts and label
  events do not trigger this workflow, so after adding it re-run failed jobs
  (or push), and after removing it from a skipped green run disarm auto-merge
  if armed and explicitly re-run `Test duration guard (Linux cp312)` or all
  jobs before merge.
  Regenerate the baseline after deliberate suite growth or hotspot speed-ups
  from recent green `merge_group` runs and scheduled nightlies with
  `python scripts/lint/check_test_duration.py --write-baseline --baseline-schema 3 <merge_group_run_dirs...> --all-tier-runs <nightly_run_dirs...>`
  (the download loop is in the script's module docstring).
- UMEP/QGIS tests are `qgis`-marked integration tests: they run only when `all`
  reaches the Windows + Python 3.12 compatibility cell or when selected
  explicitly.

### 3. GitHub Pages Deploy (`pages-deploy.yml`) and Release Docs Archive (`release-docs-archive.yml`)
Deploys the static site, multi-version Sphinx documentation, release history, and data contracts to GitHub Pages at `suews.io`:
- `pages-deploy.yml` builds `latest` Sphinx docs on push to `master` (or after `release-docs-archive.yml` completes), downloads frozen `suews-docs-<tag>.tar.gz` assets from GitHub Releases, assembles `/docs/` (`stable/`, `latest/`, versioned tags, `switcher.json`, and retired-URL redirects), generates `/releases/`, and publishes `/contracts/`
- `release-docs-archive.yml` builds a clean, banner-free `suews-docs-<tag>.tar.gz` archive on published GitHub Releases (or manual `workflow_dispatch`) and attaches it to the release
- Manual dispatch on `pages-deploy.yml` supports force redeploys

**Content served:**
- Landing page (`site/index.html`) and brand assets (`site/brand/`)
- Multi-version documentation (`/docs/`, reached from `docs.suews.io` via Cloudflare `301`)
- Plain-language release history (`/releases/`)
- Versioned forcing and output data contracts (`/contracts/`)
- CNAME configuration for `suews.io`

### 4. Debug cibuildwheel (`cibuildwheel-debug.yml`)
Interactive debugging environment for cibuildwheel build issues with SSH access, Claude Code CLI integration, and comprehensive error capture.

**Key Features:**
- Manual triggering with validated platform/architecture combinations
- SSH sessions at multiple stages (before-build, after-failure, always)
- AI-assisted debugging with Claude Code CLI
- Detailed logging and artifact collection

**Quick Start:**
Actions tab → "Debug cibuildwheel with SSH" → Run workflow → Select platform-arch combination

> 📋 **Full documentation and usage examples** are available in the workflow file comments at the top of `cibuildwheel-debug.yml`

## Disabled Workflows

The following workflows have been disabled to prevent conflicts:
- `auto-format.yml.disabled` - Previously formatted master branch and created PRs
- `fprettify.yml.disabled` - Previously ran on all branches except master
- `ruff-format.yml.disabled` - Previously ran on PRs and non-master branches
- `check-master-files.yml.disabled` - Legacy workflow

These have been replaced by the unified `auto-format.yml` workflow that runs only on master.

## Configuration

### Required Secrets
- `SUEWS_AGENT_PUSH_TOKEN`: fine-grained PAT used only by
  `sync-agent-plugin.yml` to publish the generated `UMEP-dev/suews-agent`
  repository. Scope it to `UMEP-dev/suews-agent` with Contents read/write.


## Best Practices

1. **Security:**
   - Keep API keys secure in GitHub Secrets
   - Pin every external GitHub Action to a full commit SHA, never a tag or branch
   - Set `persist-credentials: false` on `actions/checkout` unless the job must push
   - Prefer Trusted Publishers (OIDC) over static registry tokens for package publishing

## Troubleshooting

- For build failures, check the tmate debugging session (15 min timeout)
- For auto-formatting issues, check the format-master workflow logs
