# SUEWS Scripts

This directory contains utility scripts for development and maintenance.

## Pytest CI metrics

**Plugin**: `pytest_ci_metrics.py`

The API and physics test workflows load this standalone pytest plugin to
publish a compact machine-readable artefact and append the same run's headline
measurements to the GitHub Actions step summary. The plugin observes pytest
hooks only: it does not perform a second collection or test pass.

Set `SUEWS_CI_METRICS` to the JSON output path and load the plugin explicitly:

```bash
SUEWS_CI_METRICS=ci-metrics.json \
  python -m pytest -p scripts.suews.pytest_ci_metrics test
```

When `GITHUB_STEP_SUMMARY` is set, the plugin also appends a Markdown summary.

### Certification

Each document the plugin writes says whether it is complete. The plugin
records, additively to schema version 2, the collectors that failed
(`result.collection_errors`, node id and a short reason, with or without
xdist workers), the xdist workers that went down with an error
(`result.workers_lost`, worker id and the error xdist reported, for example a
crashed worker process), the node ids collected more than once or reported
more than once for one phase (`result.repeated_nodes`, node id and what
repeated; a subtest's report, `pytest.SubtestReport`, is not counted there,
but a failed subtest records its test as failed even when the test's own call
passed, as a unittest `subTest` leaves it), whether
the session was interrupted
(`result.interrupted`), and per test whether pytest logged its teardown
report (`tests[].teardown_finished`): a test counts as finished only then,
since a session interrupted in a teardown has already logged that test's
outcome. `certification` holds `complete` and the `reasons` it is not, from
`validate_lane_document`, the one statement of what a complete lane document
carries. A complete document comes from a session with no collection errors,
no lost workers and no repeated nodes, not interrupted, that exited 0 (with
no failed tests) or 1 (with a failed test or a collection error recorded) or 5
(having collected nothing); every inventory node has a record with a terminal outcome
and a logged teardown; the records' outcomes add up to `result.outcomes`;
`phases` holds exactly `collection`, `session` and `tests`; there is no
top-level `kind` (the lint readers skip a document whose top-level `kind` is
one of the sidecar values they recognise; the validator refuses any `kind`);
and every field that `check_core_guard.py`, `check_cost_markers.py`,
`check_test_duration.py` and the step summary read is present with the type
they expect, counts being non-negative integers (never `true` or `1.0`) and
durations finite numbers. Each check in `validate_lane_document` names the
consumer function that reads its field.

Certification and the merge below guard against accidental incompleteness of
the two pytest passes the source-lane step runs in a fresh runner: a pass that
fails, crashes, loses an xdist worker, repeats a test, or is interrupted, or a
test it collected that did not finish. The merged inventory comes only from
the two observed passes, so a test that neither pass's selection collected is
not detected; that the two marker expressions are complements is the
workflow's job, checked by the step tests that come with the workflow change.
They do not defend against documents made or edited by hand, hostile
documents, or another process changing the staging files while the merge
runs.

The plugin writes its document through a temporary file created exclusively
beside it and then renamed into place; the file is created with mode 0o666
less the process umask, and its mode is never changed afterwards.

### Merging a second, serial pass

**Script**: `pytest_ci_metrics_merge.py`

A lane may run part of its selection in a second pytest invocation without
xdist workers (for example `-m "(<lane expression>) and serial" -n 0` after
`-m "(<lane expression>) and not serial"`, with the same shard option), so
that a module whose fixtures are heavy does not share the runner's CPUs with
other workers (gh#2705). The consumers of a lane's metrics expect one
document per lane and shard, so both passes write their documents outside
`ci-metrics/` and the merge combines them. It is a pure file-to-file step:

```bash
python scripts/suews/pytest_ci_metrics_merge.py merge \
  --output STAGED_DOCUMENT --summary-output STAGED_SUMMARY \
  --parallel-status N --serial-status M \
  PARALLEL_DOCUMENT SERIAL_DOCUMENT
```

`N` and `M` are pytest's raw exit statuses for the two passes, as the caller
observed them, 5 (nothing selected) included. On success it writes two new
files, the merged document at `STAGED_DOCUMENT` and its step-summary table at
`STAGED_SUMMARY`. Publishing them is the caller's job: for the source lane it
is done by the follow-up workflow change, which moves the document into
`ci-metrics/` and appends the table to `GITHUB_STEP_SUMMARY`; this command
alone publishes nothing.
The merged document keeps only the keys a lane document owns at the top
level, in each section, and in each per-test, per-worker, warning and
resource-measurement record. Values nested deeper are copied as they are, not
projected: `environment.hardware`, a worker's `peak_rss_bytes`, a test's
`cpu_seconds`, `wall_seconds` and `marker_reasons`, and the entries of
`result.collection_errors`, `result.workers_lost` and `result.repeated_nodes`.
The validator revalidates the fields of them that consumers read, but an extra
key inside one of them passes through.

- `tests`, `result.outcomes` and `inventory` cover both passes;
  `result.exit_code` is the larger status of the passes that selected tests,
  or 5 when neither did.
- `phases` (exactly `collection`, `session` and `tests`, the rule the
  validator applies), process-tree CPU seconds and `resources.sample_count`
  add, since the passes run one after the other; each peak RSS field takes
  the larger of the two passes' values; warnings with the same category and
  normalised message add their counts.
- `execution` keeps describing the first (xdist) pass and gains
  `execution.serial_pass`: its exit status, node count, session and test
  durations, worker count and xdist flag.
- A second pass that selected nothing (exit status 5) adds no tests or
  outcomes and leaves the exit status to the first, but its collection time
  and resource use still count.

At merge time each input is revalidated for structure and consistency: its
`certification.complete` must be true and it must still pass
`validate_lane_document`, imported from `pytest_ci_metrics.py` so that the
plugin and the merge share one validator. The merge also refuses a document
whose recorded `result.exit_code` differs from the status observed for its
pass, a serial-pass document whose session ran xdist workers (the serial pass
runs with `-n 0`, so such a document means the inputs were swapped), a node id
that ran in both passes, and a merged document that fails the same validator.

It refuses to start when either output path exists already (a dangling
symlink included) or when any two of the four paths name one file, by
resolved path or, for files that exist, by `os.path.samefile`. It never
writes `GITHUB_STEP_SUMMARY`. Both staged files are created exclusively with
mode 0o666 less the process umask.

It exits 0 once both files are written and its success line is printed on
stdout. The success line is part of success: if it cannot be written (a write
or flush error, or no stdout at all), the run counts as failed. On any failure
after the arguments parse (an input missing, unreadable, not JSON, not
certified complete or failing revalidation, a status mismatch, swapped inputs,
a refused merge, a failed write, the success line, or any other `Exception`)
it removes the paths it created in this run, and only those, prints one plain
line on stderr naming the reason (and any path it could not remove, which is
left in place) and exits 1. Cleanup cannot tell whether another process
replaced a file it created, and it does not cover an interruption such as
`KeyboardInterrupt` or `SystemExit` raised from outside. Because the caller
publishes only after exit status 0, a leftover staging file is never
published. A usage error (a missing or malformed argument) exits 2 with one
line from argparse on stderr, before anything is read or written.

### Pytest schema version 2

Schema version 2 retains the version 1 top-level fields and adds execution,
resource and warning details. It intentionally changes warning fingerprints
to hash normalised rather than raw text, so consumers must check
`schema_version` before interpreting fingerprints. The deterministic consumer
fixture is `test/fixtures/ci_metrics/schema-v2-xdist.json`.
Since the api-workers lane, every worker record carries `peak_rss_bytes` (the
worker process's own peak RSS on Linux, macOS and Windows) and `resources`
carries `controller_peak_rss_bytes`; both are additive to schema v2.

| Field | Meaning |
|---|---|
| `schema_version` | Integer contract version, currently `2` |
| `generated_at` | UTC timestamp at artefact creation |
| `environment` | Python and GitHub runner/job identity when available |
| `result` | Pytest exit code and stable passed/failed/skipped/xfailed/xpassed counts |
| `phases` | Collection, test-loop and whole-session wall durations in seconds |
| `inventory` | Collected node count and SHA-256 of sorted node IDs |
| `execution` | Effective worker count, xdist flag and worker timeline |
| `resources` | Process-tree CPU seconds and peak resident bytes (Linux), plus the controller's own peak RSS, each with availability metadata |
| `warnings` | Counts grouped by normalised warning fingerprint, retaining one raw sample message |
| `tests` | One record per collected test: node id, marker names and their `reason=` keywords, outcome, and wall and CPU seconds for the setup, call and teardown phases (plus their total) |

Per-test CPU is the `os.times()` delta (process plus reaped children) taken
around each phase in the executing process; under xdist the worker carries it
to the controller as `TestReport` attributes. `cpu_seconds` and `wall_seconds`
are keyed by phase. The `medium` and `slow` cost markers are checked against
these records by `scripts/lint/check_cost_markers.py`.

On `physics-core`, `standard` and `physics-full` pull requests,
`scripts/lint/check_test_duration.py` (wired in `build-publish_to_pypi.yml` as
the `test_duration_guard` job, which blocks the merge through `pr-gate` under
Gate G6) reads the Linux cp312 `tooling`, `unit`, `native` and `physics`
metrics artefacts (unsharded or N-sharded),
scales each artefact independently relative to unchanged reference tests in
`scripts/lint/test_duration_baseline.json` (light and heavy tests each by the
median per-test ratio of their own band of reference tests, cancelling
bimodal hosted-runner speed differences, including heavy tests slowing down
more than light ones on a slower runner, while measuring cost relative to that
reference cohort; a slowdown shared by a band's reference tests is absorbed
into that band's factor), and fails when:

- any new or changed test's cohort-normalised `call`-phase CPU seconds exceed
  the `medium` (10 CPU-s) or `slow` (30 CPU-s) threshold beyond the hysteresis
  band (2x, reused from `check_cost_markers.py`) without the matching marker; or
- a lane's cohort-normalised `call`-phase CPU total exceeds the committed
  baseline by more than 10%.

The baseline is schema 3, which also stores, per lane and per hardware kind
(the `environment.hardware.cpu_model` each metrics artefact records), the
reference costs and lane total measured on that kind (#2675). A lane whose
artefacts all report one kind that the baseline holds with at least five source
runs is compared with its own kind instead: each artefact is scaled by one
median ratio of its unchanged reference tests to the kind's reference costs,
and the total is judged against the kind's lane total, which is taken over the
suite as it stood in the kind's newest source run. Every other lane (no
hardware recorded, shards on different kinds, a kind the baseline lacks or
holds with fewer runs) keeps the two-band estimator above. The 10% threshold
is the same either way, the cost-marker check always uses the two-band
scaling, and the job summary names the comparison each lane used.

Regenerate `scripts/lint/test_duration_baseline.json` after deliberate suite
growth (such as a new test module) or after test-hotspot speed-ups land on
`master`, following "Regenerating the baseline" in the module docstring of
`scripts/lint/check_test_duration.py` (schema 3: the `tooling`, `unit`,
`native` and `physics` lane artefacts of the 30 to 40 most recent green
`merge_group` runs, plus scheduled nightly runs for the `all` tier).

For xdist, each `execution.workers` record contains the assigned node IDs,
their count/hash, `busy_duration_seconds`, `finished_at_seconds` and
`peak_rss_bytes`, the worker process's own peak resident size reported through
xdist's worker output when the worker finishes.
Assignment means a node ID observed in that worker's pytest reports. Busy time
is the sum of setup, call and teardown report durations. Finish time is the
arrival of the worker's last test report, relative to the controller's
test-loop start; it is not worker shutdown time. The execution object reports
latest-minus-earliest finish skew and latest-minus-median tail. A serial run
deliberately has `workers: []`, `xdist: false` and effective worker count 1.

Linux resource measurement samples the controller process and its descendants
through procfs every 0.25 seconds by default. CPU values retain the last
observed cumulative total for an exited child. Peak RSS is the largest sampled
sum of resident bytes across the live tree. `sample_count`, interval, status,
method and reason are always explicit. Short-lived processes between samples
can be missed, and procfs access/exit races are ignored safely. macOS and
Windows process-tree records are explicitly unavailable rather than reported as
zero. The per-process peaks (`controller_peak_rss_bytes` and each worker's
`peak_rss_bytes`) are available on all three platforms: `getrusage(RUSAGE_SELF)`
on Linux and macOS, `GetProcessMemoryInfo` on Windows. They cover one process
each and exclude its children.

Warning grouping replaces workspace/temp roots, memory addresses and UUIDs in
the fingerprint input. The first unmodified message remains in `message` for
diagnosis, and the grouped representation is in `normalised_message`. Other
numbers and paths are preserved so scientifically different warnings do not
collapse together.

The total across `warnings[].count` is a tracked number. On 9 September 2026 it
fell from 9261 to 690 in the cp312 API lane, of which the `DeprecationWarning`
share fell from 8754 to 684, when the `from_df_state` reconstructors stopped
passing deprecated field names to their own constructors and the test fixtures
moved to current names; a supy `DeprecationWarning` is now an error under
`filterwarnings` in `pyproject.toml`. The deprecation share is now about 684 on the
cp312 API lane, almost all of it from the tests that opt out because their
subject is the deprecated surface itself; expect it stable at that baseline. When the
total rises above it, read the new fingerprints rather than the total: a fixture or an
internal caller has regressed to a deprecated spelling (fix the caller, do not
add a filter), or a dependency has started warning (pin or adapt). Widening the
`filterwarnings` opt-out list is the last resort, and only for a test whose
subject is the deprecated surface itself.

### Wheel-job phase evidence

Physics wheel jobs publish three files under one
`ci-metrics-physics-<python>-<platform>-<arch>` artefact:

- the schema version 2 pytest JSON;
- raw cross-process phase boundaries;
- a `wheel-job-ci-metrics` JSON combining checkout, toolchain setup, build,
  repair, install, collection, tests and session durations.

Checkout is timed around `actions/checkout`. The other build phases use
cibuildwheel's before-all, before-build, repair and before-test/test-command
boundaries. Linux writes through an explicit host-mounted metrics directory;
macOS and Windows write to the host directory directly. Missing boundaries
remain `unavailable` with a reason and can never look like measured zeroes.

### Workflow critical-path view

`analyse_ci_run.py` consumes the GitHub Actions run and Jobs REST payloads plus
`.github/ci-metrics-needs.json`. It resolves the explicit `PR build validation`
target, expands declared matrix dependencies and follows the latest-finishing
predecessor through each fan-in. The output separates:

- orchestration hand-off: dependency barrier to job creation;
- runner queue: Jobs REST `created_at` to `started_at`;
- execution: `started_at` to `completed_at`;
- dependency fan-in spread: earliest to latest predecessor completion.

The later `CI observability summary` job is excluded from the gate path. Step
durations remain available in the workflow JSON, but they do not substitute
for the explicit wheel-job phase artefact.

Checkout, setup and install times vary with GitHub cache/network/service load
and are execution-phase load, not proof of a pytest scheduling improvement.
Compare scheduler candidates in the same job with the same wheel, inventory,
worker cap and alternating order.

### Controlled overhead evidence

The manual `CI metrics overhead check` workflow runs only from the default
branch. It verifies and installs one Linux wheel once, records the source SHA
and wheel SHA-256, and runs the standard physics selection in
the fixed order metrics-off/on/on/off. Every run uses four workers,
`--maxprocesses=4`, work stealing, a unique base temporary directory and no
pytest cache. It uploads four raw JSON files, captured logs and a comparison
manifest. The median measured test-phase overhead must be no more than 2%.

This manual same-job result is the acceptance evidence. Ordinary PR runs and
unrelated historical runs cannot establish the overhead bound because GitHub
host load is uncontrolled.

## Api-lane shards

**Plugin**: `pytest_shard.py`

On pull requests the Windows cp312 api cell runs as two jobs. Each loads this
plugin and keeps only the tests whose node id hashes (SHA-256) to its shard;
the shards are disjoint and together cover every selected test, on every
platform and xdist worker. Without `--suews-shard` the plugin does nothing.

```bash
python -m pytest -p scripts.suews.pytest_shard --suews-shard 1/2 test -m "api and (core or not slow) and not qgis"
```

The split is by node id rather than by file because `test/native/test_stream_chunk.py`
alone was 37% of the Windows api lane's test wall time (run 44997671456); a
file-level split left one shard at 1.35 times an even half, the node-id split
at 1.02 to 1.03 across three pull-request runs.

## Tolerance spread of the sample comparison

**Script**: `tolerance_spread.py`

`test/physics/test_sample_output.py` accepts each output variable of the
full-year sample run within a tolerance, and every tolerance there is a bare
number: nothing records the cross-platform and cross-CPython spread the numbers
are meant to absorb. This script records that spread so the tolerances can be
derived from it.

```bash
# Run the full-year sample comparison with every tolerance set to zero
python scripts/suews/tolerance_spread.py measure \
  --output tolerance-spread/tolerance-spread-manylinux-x86_64-cp312.json

# Print the spread across a set of artefacts beside the current tolerance
python scripts/suews/tolerance_spread.py summarise artefacts/ [--markdown]
```

`measure` reuses the test module's loader, variable list, run helpers and
deviation arithmetic (`deviation_arrays`), so the numbers are exactly what the
comparator sees. Per variable it records the maximum absolute and maximum
relative deviation, the timestamp and grid where each occurs, the actual and
expected values there, the count of exactly equal points, and the tolerance the
test currently resolves on that platform and CPython. The header carries the
platform key, CPython version, supy version, git SHA (`--git-sha`, else
`GITHUB_SHA`, else `git rev-parse HEAD`) and Fortran build profile
(`--build-profile`, else `SUEWS_BUILD_PROFILE`, else `unknown`; the wheel does
not expose it). The exit code is 0 however large the spread is. When
`GITHUB_STEP_SUMMARY` is set, the same table is appended as Markdown.

The `tolerance_spread` job in `build-publish_to_pypi.yml` calls
`tolerance-spread-reusable.yml`, which runs `measure` on every scheduled run,
on each built platform for the two CPython bookends, and uploads one artefact
per cell named `tolerance-spread-<platform>-<arch>-<cpXY>` (retained 30
days). The matrix lives in the reusable workflow so the checks list shows one
`Tolerance spread` group with a `cpXYZ-<platform> <arch>` child per cell. The
same job runs on `workflow_dispatch` when the `tolerance_spread` input is set.
It never fails the nightly: it feeds neither `report_scheduled_run` nor the PR
gate.

`summarise` accepts artefact files or directories (the layout `gh run download
<id> --pattern 'tolerance-spread-*'` produces), lists the artefacts with their
SHA, supy version and build profile, warns when they span more than one SHA,
and prints per variable the largest absolute and relative deviation across all
of them, which artefact and timestamp produced each, and the range of current
tolerances. Deriving a tolerance from the spread is deliberately left to the
reader of that table.

## Python coverage sharding and summary

**Scripts**: `coverage_shards.py`, `pytest_coverage_guard.py`, `coverage_summary.py`

The nightly `python_coverage` job in `build-wheels-reusable.yml` runs the
whole suite except `qgis` and the exhaustive validator mutation sweep
(`test_exhaustive_all_leaf_mutation_matrix`, which the nightly unit lane runs)
across six parallel Linux cp312 shards (`scripts.suews.pytest_shard`) with
session certification via `scripts.suews.pytest_ci_metrics` and fixture-error
and worker-acknowledgement checks via `scripts.suews.pytest_coverage_guard`.
Each shard calls `coverage_shards.py stage` to verify `validate_lane_document()`
and shard membership (rejecting xdist worker crashes, which include tests
stopped by the default `thread` timeout method, collection errors, missing
`pytest-cov` worker acknowledgements, and fixture setup/teardown errors even
when pytest exits `1`; a test that times out under the `signal` method counts
as an ordinary failure), fold in any coverage data file written after
pytest-cov's combine (the multiprocessing resource tracker writes an empty one
when it exits after its worker), validate its combined `.coverage` SQLite
database, copy it under a non-dot filename
(`coverage-shard-K.db`) so `actions/upload-artifact` includes it, and write a
completion marker JSON (`shard-K-marker.json`). The downstream
`python_coverage_combine` job calls `coverage_shards.py combine`, which fails
closed unless all six shards are present, certified with distinct inventories,
and readable by `coverage.py`, restores `.coverage.1`..`.coverage.6` in an
isolated temporary directory, runs `coverage combine`, and writes `coverage.json`
and `coverage.xml` scoped to `src/supy/*` and `mcp/src/suews_mcp/*` (after
rejecting any unmapped wheel sources under `site-packages`) with rollback if
replacing the second file fails. Then `coverage_summary.py` turns
`coverage.json` into the job summary: total line and branch percentages, then
one row per package (each top-level `supy` subpackage, the modules directly
under `supy`, and `suews_mcp`).

To reuse the same `pyproject.toml` configuration, test selection, and filtered
report generation locally:

```bash
python -m pytest test -m "not qgis" \
  --deselect test/unit/test_adversarial_mutations.py::test_exhaustive_all_leaf_mutation_matrix \
  -n 4 --cov --cov-report=
python -m coverage json --include="src/supy/*,mcp/src/suews_mcp/*" -o coverage/coverage.json
python scripts/suews/coverage_summary.py coverage/coverage.json [--markdown SUMMARY]
```

The coverage configuration (`[tool.coverage.run]`, `[tool.coverage.paths]`,
`[tool.coverage.report]`) is in `pyproject.toml`. `paths` maps an installed
wheel back to `src/supy/` and `mcp/src/suews_mcp/`, so the report names
repository paths; on unfiltered local reports, any file the mapping missed is
listed under "other" with a note rather than dropped, whereas the nightly
combine step fails closed on unmapped wheel paths before applying `--include`.

## Hosted pytest scheduler comparison

**Workflow**: `Hosted pytest scheduler ABBA`

The manual workflow compares `loadscope` and `worksteal` without changing the
fixed GitHub-hosted worker budget. It downloads one successful
`cp312-manylinux-x86_64` wheel, checks out the exact SHA that produced it, and
runs the same `physics and (core or not slow)` nodes four times in A/B/B/A order:

1. `loadscope`
2. `worksteal`
3. `worksteal`
4. `loadscope`

Every trial uses `-n auto --maxprocesses=4`, a fresh `--basetemp`, and a
disabled pytest cache provider. The workflow is `workflow_dispatch` only so
ordinary pull requests never pay for four full physics runs. Dispatch requires
the ID of a successful Build and Publish workflow run and its exact source SHA.

`compare_scheduler_runs.py` consumes the four schema-v2 metrics artefacts. It
fails closed when node inventories, outcomes or effective worker counts differ;
when any worker assignment or timing fingerprint is inconsistent; or when the
hosted run does not resolve exactly four workers. `worksteal` is accepted only
when both its median finish spread and its median tail over the worker median
are strictly lower than `loadscope`, and its median session duration is no more
than 5% above `loadscope`. The median-session limit is configurable through the
comparison CLI, while the hosted workflow fixes it at 5% so dispatches cannot
silently weaken the decision rule.

Policy v2 uses the maximum process-tree RSS observed in either replicate, not
only the median. The hard memory gate requires at least 20% headroom against
the runner's measured `/proc/meminfo` capacity. The challenger's maximum
peak-RSS regression is still calculated and reported against a 10% advisory;
exceeding that advisory produces a prominent summary warning but does not fail
an otherwise safe comparison. The CLI and workflow name this setting
`peak-rss-regression-advisory-fraction` so it cannot be mistaken for a hard
relative gate. The uploaded schema-v2 decision manifest records the policy
version, both memory signals, session and test-phase medians, worker-tail
deltas, source SHA, and the SHA-256 of the exact downloaded wheel.

The formal run `29462683875` and its uploaded schema-v1 manifest remain an
immutable failure under policy v1's 10% hard relative-RSS gate. Policy v2 is a
prospective correction: the raw trials may be re-evaluated under its
hosted-runner headroom criterion, but the v1 manifest must not be rewritten or
described as having passed.

### The `api-workers` lane

The same workflow has a second lane, selected with the `lane` dispatch input
(`physics-scheduler` is the default and runs the comparison above). `api-workers`
measures whether the api lane can leave one process: on Linux, Windows and macOS
it installs the exact `cp312-<platform>-<arch>` wheel and `suews-mcp-dist` from
the source run and runs the standard api selection
(`api and (core or not slow) and not qgis`) four times in S/P/P/S order:
serial, `-n N --dist worksteal`, `-n N --dist worksteal`, serial, with N = 4 on
Linux and Windows and 2 on macOS (7 GB runners). Every trial writes a schema-v2
metrics artefact under `api-abba/`.

`summarise_abba_trials.py` tabulates those artefacts (`--trial LABEL=PATH` in run
order) into the step summary and `api-abba/summary.json`: session and test-phase
wall time, exit code and outcome counts, the Linux process-tree peak RSS, the
largest single-process peak (a worker's, or the serial controller's), the sum of
worker peaks, and the worker finish skew and tail over the median. It reports
and does not gate; a trial that never wrote its artefact appears as `missing`,
which is what a runner-killed worker lane looks like. Per-process peaks come
from the plugin's `peak_rss_bytes` worker field and `controller_peak_rss_bytes`
resource (`getrusage` on POSIX, `GetProcessMemoryInfo` on Windows); they cover
one process each, so only the Linux process-tree sample bounds the whole tree.

## Naming Convention Checker

**Script**: `check_naming_conventions.py`

Validates Fortran source files against the naming conventions defined in `dev-ref/FORTRAN_NAMING_CONVENTIONS.md`.

### Usage

```bash
# Check all Fortran files in src/suews/src/
python3 scripts/suews/check_naming_conventions.py

# Check specific files
python3 scripts/suews/check_naming_conventions.py src/suews/src/suews_phys_snow.f95

# Check multiple files
python3 scripts/suews/check_naming_conventions.py src/suews/src/suews_ctrl_*.f95

# Show informational messages (including passing checks)
python3 scripts/suews/check_naming_conventions.py --show-info

# Strict mode (treat warnings as errors)
python3 scripts/suews/check_naming_conventions.py --strict

# Generate report file
python3 scripts/suews/check_naming_conventions.py --report naming_report.txt
```

### What It Checks

- ✅ **File naming**: `suews_<category>_<name>.f95` pattern
- ✅ **Module naming**: Modules should match file names
- ✅ **Multiple modules**: Checks for appropriate suffixes (`_const`, `_types`, `_ops`, etc.)
- ⚠️ **Subroutine naming**: Public routines should use PascalCase (warning only)
- ⚠️ **Function naming**: Public functions should use PascalCase (warning only)

### Exit Codes

- `0`: All checks passed (or only warnings without `--strict`)
- `1`: Errors found (or warnings with `--strict`)

### Integration with Pre-commit

To add this checker to your pre-commit hooks, add to `.pre-commit-config.yaml`:

```yaml
repos:
  # ... other repos ...

  - repo: local
    hooks:
      - id: fortran-naming-check
        name: Fortran Naming Convention Check
        entry: python3 scripts/suews/check_naming_conventions.py
        language: python
        files: \\.f95$
        pass_filenames: true
        # Note: Only checks new/modified files
```

Then install the hook:
```bash
pip install pre-commit
pre-commit install
```

### Integration with CI/CD

Example GitHub Actions workflow (`.github/workflows/naming-check.yml`):

```yaml
name: Naming Convention Check

on:
  pull_request:
    paths:
      - 'src/suews/src/*.f95'
      - 'src/suews/src/*.f90'

jobs:
  check-naming:
    runs-on: ubuntu-latest
    steps:
      - uses: actions/checkout@v4

      - name: Set up Python
        uses: actions/setup-python@v5
        with:
          python-version: '3.11'

      - name: Check Fortran naming conventions
        run: |
          python3 scripts/suews/check_naming_conventions.py
```

### Current Status

As of October 2025, the codebase has:
- ✅ **File naming**: 100% compliant (all 33 files follow pattern)
- ❌ **Module naming**: ~10-20% compliant (most modules use legacy patterns)
- ⚠️ **Subroutine/function naming**: Variable compliance

See `dev-ref/FORTRAN_NAMING_CONVENTIONS.md` for the migration strategy to gradually bring legacy code into compliance.

### Development

The checker is designed to be:
- **Non-blocking** for legacy code (warnings, not errors for subroutine naming)
- **Strict** for new code (errors for module naming mismatches)
- **Helpful** (provides suggestions for fixes)
- **Informative** (shows what's correct with `--show-info`)

To modify checking behaviour, edit `scripts/suews/check_naming_conventions.py`.

## Nightly streak

**Script**: `nightly_streak.py`

Lists the last N scheduled runs of `build-publish_to_pypi.yml` with their
conclusion and the display names of any failing job, and counts the leading
green streak:

```bash
python scripts/suews/nightly_streak.py            # last 30, text
python scripts/suews/nightly_streak.py --json     # machine-readable
```

A run counts as green when it concluded `success` and no gating job failed --
the condition under which the alert raised by `scheduled-run-tracker.yml`
stays silent. The
recording jobs (`tolerance_spread`, `cost_markers`, `python_coverage` and
`python_coverage_combine`) are
`continue-on-error` and are listed separately, so their failures do not break
the streak. Runs and jobs
come from `gh api`; `--runs-json` and `--jobs-json` read saved payloads instead.
The verification criterion for the nightly-as-scientific-tier arrangement is
thirty consecutive green runs; see `.claude/rules/ci/conventions.md` ("The
Nightly as the Scientific Tier").

## CHANGELOG fragments

**Script**: `fold_changelog.py`

Pull requests add their CHANGELOG entry as a fragment `changes/<number>.<category>.md`
instead of editing `CHANGELOG.md` (format: `changes/README.md` and
`.claude/rules/changelog/format.md`). This script validates the fragments
(`--check`) and, before a release, folds them into `CHANGELOG.md` under the
date each fragment was committed, then deletes them (`--dry-run` shows the
diff; `--date YYYY-MM-DD` overrides the git date; `--keep` leaves the files).
It only inserts lines. Tests: `test/tooling/test_fold_changelog.py`.
