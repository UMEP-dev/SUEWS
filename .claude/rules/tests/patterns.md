---
paths:
  - test/**/*.py
  - benchmark/tests/**/*.py
  - .claude/scripts/test_*.py
---

# Test Patterns

Design tests that are Fast, Independent, Repeatable, Self-validating, and Timely (FIRST).

---

## AAA Pattern

```python
def test_example():
    """Clear description of what is being tested."""
    # ARRANGE: Set up test data
    input_data = prepare_inputs()

    # ACT: Execute the functionality
    result = function_under_test(input_data)

    # ASSERT: Verify the results
    assert result == expected
```

---

## Tolerance Guidelines (Scientific Basis)

| Variable | Relative | Absolute | Justification |
|----------|----------|----------|---------------|
| Energy fluxes (QN, QH, QE, QS) | 0.8% | 1 W/m^2 | Eddy covariance uncertainty 5-10% |
| Temperature | 0.2% | 0.01 C | Sensor accuracy +/-0.1 C |
| Humidity | 1% | 0.5% | Sensor accuracy +/-2-3% |
| Wind speed | 0.5% | 0.01 m/s | Anemometer +/-0.1 m/s |

**Why 0.8% tolerance?** Conservative, well within measurement uncertainty. Eddy covariance has 5-10% uncertainty; energy balance closure rarely better than 70-90%.

**Where the measured spread lives.** The table above is the measurement-uncertainty
floor. The actual cross-platform and cross-CPython spread of the full-year sample
comparison is recorded, not assumed: the nightly `tolerance_spread` job in
`build-publish_to_pypi.yml` (one call of `tolerance-spread-reusable.yml`, shown
as the `Tolerance spread` group in the checks list) runs
`scripts/suews/tolerance_spread.py measure` with
every tolerance set to zero on each built platform for the two CPython bookends and
uploads one `tolerance-spread-<platform>-<arch>-<cpXY>` artefact per cell (also on
`workflow_dispatch` with the `tolerance_spread` input). `tolerance_spread.py
summarise` prints the spread across a set of those artefacts beside the current
tolerance. Tolerances in `test/physics/test_sample_output.py` are to be derived from
that spread (a documented multiple of it, floored by the table above) and must cite
the artefacts they came from; a tolerance loosened without a spread artefact behind
it is a bare number and should be flagged in review.

**Tolerances absorb platforms; the exact gate catches drift.** Do not tighten
the sample-output tolerances to catch small physics changes: macOS arm64 and
Linux x86_64 builds of one commit already differ in the last stored digit of
about half the values. Small changes are caught instead by
`test/physics/test_sample_output_exact.py`, which compares the full-year run with
the shards byte for byte on the build that generated them (see "Exact reference
gate" in `.claude/rules/physics-change-evidence.md`).

---

## Assertions

**Scalars:**
```python
assert result == pytest.approx(expected, rel=0.01)  # 1% tolerance
```

**Arrays:**
```python
np.testing.assert_allclose(actual, expected, rtol=0.008, atol=1.0)
```

**Exceptions:**
```python
with pytest.raises(ValueError, match="must be positive"):
    function(-1)
```

---

## Pytest Markers

Markers sit on orthogonal axes (gh#1300, gh#2349). Every pytest-discoverable
file under `test/` (except `test/native/umep/`, which receives its markers
automatically) **must** declare one primary dependency axis at module level;
orthogonal cross-axis slices (`os_compat`, `e2e`) and importance/cost markers
compose on top. The standalone exceptions outside `test/` (see "Test File
Locations") are exempt: `benchmark/tests/` and the stdlib-only
`.claude/scripts/test_*.py` carry no dependency-axis marker. [fact: git grep -n 'test_root = repo_root / "test"' scripts/lint/check_test_markers.py && git grep -n "python -m unittest discover -s .claude/scripts" .github/workflows/validate-claude-md.yml]

### Dependency axes (4+1) -- REQUIRED on every file under `test/`

Pick **exactly one** primary dependency axis -- named for the cheapest thing
the test needs in order to run -- and declare it at module level via
`pytestmark`: [decision: software maintainer, 2026-11-26]

```python
import pytest

pytestmark = pytest.mark.unit  # pure Python in supy/suews_mcp (runs from source)
# or:
pytestmark = pytest.mark.tooling  # repo scripts, lints, CI helpers, docs checks
# or:
pytestmark = pytest.mark.native  # compiled extension or suews-engine contract/guard
# or:
pytestmark = pytest.mark.physics  # model output values from a compiled run
# with orthogonal slice(s) when needed:
pytestmark = [pytest.mark.native, pytest.mark.e2e]
```

Primary dependency axes (`AXIS_MARKERS` in `scripts/lint/check_test_markers.py`,
registered in `pyproject.toml`): [fact: git grep -n 'AXIS_MARKERS.*frozenset({"tooling", "unit", "native", "physics"})' scripts/lint/check_test_markers.py && git grep -n '"tooling:' pyproject.toml]

- `tooling` -- repository scripts, lints, CI helpers and documentation checks;
  needs neither the compiled extension nor a model run. Runs from source.
- `unit` -- pure Python in `supy` / `suews_mcp` (data model, validator rules
  through `SUEWSConfig.from_dict()`, converters, helpers); imports no compiled
  code. Runs from source.
- `native` -- needs compiled native code (the Python extension or the
  standalone `suews-engine` binary) but asserts a contract rather than an
  output value: bridge loading, guard and error witnesses, I/O wiring. An
  engine contract witness is `native` plus `e2e`. Guard witnesses follow the
  layering in `rust/bridge-contract.md` (BR-02).
- `physics` -- asserts model output values from a compiled run (balances,
  oracles, reference outputs).

Two orthogonal markers compose with any primary axis: [decision: software maintainer, 2026-11-26]

- `os_compat` -- marks the slice whose behaviour depends on the operating
  system (paths, encodings, symlinks/junctions, POSIX permissions, process
  spawning), run in a dedicated `os_compat` cell on Windows and macOS. Linux
  has no such cell; there these tests run wherever another lane's marker
  selection picks them (`.claude/rules/ci/conventions.md`, "Multi-Axis CI
  Topology").
- `e2e` -- marks a test that starts a subprocess (the CLI entry points or the
  `suews-engine` binary). No check looks for a test that starts one without the
  marker, or limits the number of such tests. #2349 asked for the limit, #2450
  added both checks, and #3051 removed them: no CI job selects by the marker,
  neither check failed a run between 1 and 21 December 2026, and the nightly
  report shows the time that tests take. [decision: software maintainer, 2026-12-22] [fact: ! git grep -nE "(^|[^/[:alnum:]_])e2e([^[:alnum:]_]|$)" -- scripts/suews/ci_tiers.py .github]
  What would bring a check back: for the marker, a CI job that starts to select
  by it; for the limit, the condition set for the nightly report
  (`.claude/rules/ci/conventions.md`, "Test Tier Definitions"). [procedure: Principle 2]

When two primary axes fit a file, pick the more expensive one (`native` over
`unit`, `physics` over `native`); do not declare two primary axes on one file. [decision: software maintainer, 2026-11-26]

UMEP tests (`test/native/umep/*.py`) pick up `native`, `os_compat`, and `qgis`
automatically via `test/native/umep/conftest.py`; no file-level `pytestmark`
declaration is needed there (`AUTO_APPLIED_DIRS`). [fact: git grep -n 'AUTO_APPLIED_DIRS' scripts/lint/check_test_markers.py && git grep -n 'item.add_marker(pytest.mark.native)' test/native/umep/conftest.py]
These remain needed with the Rust backend because they guard the UMEP/QGIS
plugin-facing API contracts rather than model physics.

**Enforcement:**

- **Static AST lint (`scripts/lint/check_test_markers.py`):** checks every
  pytest-discoverable file under `test/` (outside `AUTO_APPLIED_DIRS`) to
  enforce exactly one primary axis from
  `AXIS_MARKERS = frozenset({"tooling", "unit", "native", "physics"})` at
  module level, reject conflicting nested axis decorators, and reject any
  re-introduced marker in `RETIRED_AXIS_MARKERS` (`api`). It also rejects a
  parametrised test that starts a simulation itself, unless
  `scripts/lint/parametrised_simulation_baseline.json` lists it. [fact: git grep -n 'BASELINE = "scripts/lint/parametrised_simulation_baseline.json"' scripts/lint/check_test_markers.py && git grep -n "starts a simulation itself, so every case may run one" scripts/lint/check_test_markers.py] [fact: git grep -n 'AXIS_MARKERS.*frozenset({"tooling", "unit", "native", "physics"})' scripts/lint/check_test_markers.py && git grep -n 'RETIRED_AXIS_MARKERS.*frozenset({"api"})' scripts/lint/check_test_markers.py]
- **Runtime collection hook (`test/conftest.py::pytest_collection_finish`):**
  on full-tree pytest runs, enforces primary-axis cardinality per collected
  item (every collected test carries exactly one marker in `AXIS_MARKERS` and
  none in `RETIRED_AXIS_MARKERS`). [fact: git grep -n "def pytest_collection_finish" test/conftest.py && git grep -n "if len(axes) == 1:" test/conftest.py && git grep -n "RETIRED_AXIS_MARKERS" test/conftest.py]

If the lint fires on a new or edited test file, add
`pytestmark = pytest.mark.<axis>` using one of the four primary axes -- do not
write `pytest.mark.api` in source files or bypass the lint. [decision: software maintainer, 2026-11-26]

Where each axis runs in CI is stated once, in `.claude/rules/ci/conventions.md`
("Multi-Axis CI Topology"). [decision: software maintainer, 2026-11-26]

### Importance and cost -- independent per-test decorators

```python
@pytest.mark.smoke         # Critical, fast checks (~60s total)
@pytest.mark.smoke_bridge  # Minimal bridge-loading subset for abi3_smoke across CPythons
@pytest.mark.core          # Essential physics/logic contract
@pytest.mark.medium        # Test body 10-30 CPU-s on the Linux reference runner
@pytest.mark.slow          # 30 CPU-s or more, or slow(reason="...") for a non-CPU cause
@pytest.mark.util          # Utility function tests (non-critical)
@pytest.mark.cfg           # Config/schema validation tests
```

Importance and cost compose independently with the dependency axis. Absence of
a cost marker means fast. CI lane expressions are defined in
`scripts/suews/ci_tiers.py`, such as
`-m "unit and (core or not slow) and not qgis"`,
`-m "native and (core or not slow) and not qgis"`,
`-m "physics and smoke and not (medium or slow)"`, and
`-m "smoke_bridge and not (medium or slow) and not qgis"` (`abi3_smoke`). [fact: git grep -n '^AXES = ("tooling", "unit", "native", "physics")' scripts/suews/ci_tiers.py && git grep -n 'ABI3_SMOKE_EXPRESSION' scripts/suews/ci_tiers.py]

### PR/CR placement

Importance, cost, and platform-target definitions (see
`.claude/rules/ci/conventions.md`, "Multi-Axis CI Topology", for which lanes
and tiers run on each CI event): [decision: software maintainer, 2026-11-26]

- `smoke`: minimal fail-fast checks only. Keep this tier small enough for quick
  wheel validation; smoke selection excludes both `medium` and `slow`.
- `smoke_bridge`: minimal installed-wheel bridge-loading subset run across
  non-floor CPython versions (`abi3_smoke`).
- `core`: essential guardrails, independently of cost. Under ready tiers
  (`(core or not slow)` on non-physics axes, and `standard` when dispatched),
  an essential expensive regression is honestly marked `core` + `slow`.
- `medium`: a test body of 10 to 30 CPU seconds on the Linux reference runner
  (see "Cost thresholds" below). Included by ready non-physics lanes and full
  primary-axis tiers, and excluded from `smoke`, the fixed `abi3_smoke`
  expression, and `physics-core` (except the explicitly included
  exact-reference witness; see `.claude/rules/ci/conventions.md`, "Test Tier
  Definitions").
- `slow`: a test body of 30 CPU seconds or more on that runner, or otherwise
  unsuitable for routine fast runs for a reason other than CPU, which the
  marker states: `pytest.mark.slow(reason="...")`. On non-physics axes, a
  `slow` test runs in ready tiers only when it also carries `core`; on the
  `physics` axis, full `-m physics` (including `slow`) runs on the four
  automatic full-physics triggers in `.claude/rules/ci/conventions.md`. Other
  `slow` tests belong in `make test-all`, scheduled/release builds, or explicit
  manual validation.
- `qgis`: UMEP/QGIS tests only. These target Windows + Python 3.12, which
  matches the current Windows runtime line for both QGIS 3 LTR and QGIS 4.
  They stay out of local `make test` and normal PR/merge-queue tiers unless
  selected explicitly (`all` includes them).

### Cost thresholds

The cost markers are defined by **process CPU seconds of the test body (the
`call` phase) on the Linux reference runner** (`ubuntu-latest`, cp312), not by
wall time and not by the slowest platform. Wall time on a hosted runner sits on
a 2x noise floor (the same 166-test physics tier took 169 s and 343 s on the
same runner class on the same day), so a marker assigned by wall-clock feel
drifts with the runner; CPU seconds of one test on one platform are what the
test itself costs. Windows wall time runs at several times the Linux CPU
figure (the STEBBS full-year comparison: 21 to 34 CPU-s on Linux across seven
dispatches, 148 s of wall on Windows), so the old wording "30-60 s on the
slowest platform" maps onto the same tests.

| Marker | Test body CPU seconds (Linux cp312) |
|---|---|
| none (fast) | under 10 |
| `medium` | 10 to 30 |
| `slow` | 30 or more, or `slow(reason="...")` for a non-CPU cause |

Where the numbers come from. The metrics plugin
(`scripts/suews/pytest_ci_metrics.py`) records wall and CPU seconds per test
and phase in the four Linux `cp312` lane artefacts of every nightly run
(`ci-metrics-tooling-cp312-manylinux-x86_64*`,
`ci-metrics-unit-cp312-manylinux-x86_64*`,
`ci-metrics-native-cp312-manylinux-x86_64*`, and
`ci-metrics-physics-cp312-manylinux-x86_64*`). [fact: git grep -n "ci-metrics-\*-cp312-manylinux-x86_64" .github/workflows/build-publish_to_pypi.yml && git grep -n 'LANES = ("tooling", "unit", "native", "physics")' .github/scripts/nightly_test_time.py]
The historical reference measurement used to calibrate these thresholds is
dispatch run 34434996759 on PR #1779 (10 September 2026, release wheel, the
branch merged with master up to #1782, under the former `physics` and `api`
lanes; 183 physics and 2129 api tests ran their body, and the 37 skipped or
xfailed nodes carry no measurement):

| Test body CPU-s | physics tests | api tests |
|---|---:|---:|
| 0 - 0.1 | 84 | 1707 |
| 0.1 - 0.3 | 4 | 67 |
| 0.3 - 1 | 19 | 113 |
| 1 - 3 | 15 | 145 |
| 3 - 10 | 37 | 97 |
| 10 - 30 | 24 | 0 |
| 30 - 60 | 0 | 0 |
| 60 or more | 0 | 0 |

The markers were set from this run and from nothing else. `medium` is kept on
the 22 tests that read 10.1 to 19.8 CPU-s there (fourteen EHC regressions,
five AnOHM restart, chunking and engagement checks, the two DailyState
senescence tests, laimethod seasonal integration) and dropped from the three
that read under 10: `test_dailystate_lai_responds_to_phenology` (0.0, its
full-year run moved into a session fixture by #1782), `test_benchmark_config`
(1.4, after #1781) and `test_ehc_state_dependent_ra_heat_guard_includes_zero_kdown`
(6.8). No unmarked test reads 10 or more: the heaviest are the OHM blending and
DailyState southern-hemisphere tests at 7.8 and, on the api lane, a run
provenance test at 7.7. The thresholds themselves were first read from run
34415925967 (9 September, before #1776 and #1780 to #1782 landed), where the
physics 10-30 band held 25 tests at 11.6 to 27.9 CPU-s and two tests exceeded
30 (33.5 and 35.2); those PRs moved the sample-output and reference-loading
cost out of the test bodies, and the same tests now read about 0.7 to 0.85x
of that on the reference run.

Ten seconds sits at the top of the short sample runs (a few model days: the
OHM blending, irrigation, LAI-method and dyohm tests, 5 to 8 CPU-s on the
reference run) and at the bottom of the long ones (ten or more model days or
repeated runs: the EHC regressions, the AnOHM restart and chunking checks, the
DailyState senescence tests, 10.1 CPU-s and up). That gap, 7.8 to 10.1, is
narrow, and the band below is what keeps tests on either side of it from
flapping. Thirty seconds separates nothing cleanly on the merged tree: the
suite maximum was 26.2 CPU-s on the reference run and 30.1 on the dispatch
after it (the two full-year sample-output comparisons read 24.8 and 26.2, then
24.7 and 30.1; 17 to 36 and 21 to 34 across the seven dispatches of PR #1779),
so on that tree the CPU limb of `slow` distinguished at most one test from
`medium`, and that one only on some readings. The threshold stays as the class
boundary, at 3x the medium threshold, for a test that grows past it.

Why the `call` phase. Under xdist the physics lane runs four workers and each
worker instantiates a session fixture once, so `setup` charges a shared fixture
to whichever test reaches it first on each worker; that cost belongs to the
fixture, not the test, and would make the flagged set differ between two runs
of the same tree. Setup and teardown are recorded beside `call` in the artefact
for anyone who needs them.

How it is checked. `.github/scripts/nightly_test_time.py` reads those artefacts
and names every test whose marker clearly disagrees with its measurement.
"Clearly" is a hysteresis band of 2: per-test CPU seconds vary by up to about
2x between dispatches, so the band is the observed spread, not a margin on it.
Hosted runners are not one hardware generation (the serial api lane of PR
#1779 totalled 742, 776, 913, 675, 586, 830 and 813 CPU-s over seven
dispatches of the same tests, and individual tests moved by up to 1.97x
between two consecutive dispatches), and on the four-worker physics lane a
change elsewhere in the tree moves what the workers contend for and with it
every test's CPU time (the same
lane totalled 955 and 981 CPU-s before #1776 halved the sample-output
reference, then 626, 542, 540, 644 and 647 after it; one EHC regression read
14.6, 14.6, 9.3, 7.7, 7.6, 6.8 and 6.8 CPU-s). So a marker is questioned only
when the reading is on the wrong side of a threshold by more than the band:
unmarked from 20 CPU-s (`medium`) or 60 (`slow`), `medium` under 5 or from 60,
bare `slow` under 15. Inside a band either marking is accepted, so a test near a
threshold does not flap between two nights' readings, and the check is for
tests that are clearly in the wrong class: a heavy test added without a
marker, a `medium` that has grown into `slow`, a bare `slow` on a cheap test.
A `slow` mark under 30 CPU-s must carry its reason
(`pytest.mark.slow(reason="...")`: network or credentials, a run-count policy
such as the non-anchor legacy-table versions, a spawned server with wall-clock
assertions, a full-year run that is 148 s of wall on Windows); the plugin
records the reason and the check accepts it. Skipped, xfailed and failed nodes
are excluded by outcome and not judged. A lane without complete records of all its
shards is left out, and each table says so, so missing records cannot read as no
growth or no drift. [fact: git grep -n "def test_a_lane_without_all_its_records_is_named_and_not_compared" test/tooling/test_nightly_test_time.py]

The nightly `cost_markers` job runs the script and publishes the result
together with the growth of the suite; no pull request waits for it
(`.claude/rules/ci/conventions.md`, "Test Tier Definitions"). To compare two
other nights, run it on their records, which are kept for 14 days. [fact: git grep -n "retention-days: 14" .github/workflows/test-source-lane-reusable.yml && git grep -n "retention-days: 14" .github/workflows/test-wheel-lane-reusable.yml && git grep -A 8 "name: Upload wheel CI metrics" .github/actions/build-suews/action.yml | grep "retention-days: 14"]
Take nightly runs only: a pull request leaves out most `slow` tests, so its lanes
would read as shrunk or grown. [procedure: Principle 1]

```bash
gh run list --workflow build-publish_to_pypi.yml --event schedule --status success
gh run download <run-id> -p 'ci-metrics-*-cp312-manylinux-x86_64*' -D tonight
gh run download <earlier-run-id> -p 'ci-metrics-*-cp312-manylinux-x86_64*' -D earlier
python .github/scripts/nightly_test_time.py tonight --earlier earlier
```

Fix the marker, not the threshold. A threshold moves only with a new
distribution table in this section and a matching change to the constants at the
top of the script. Make the table from the records of one nightly run and name
that run: count the tests of each lane that ran their body by the `call` value of
`cpu_seconds`, in the bands above. [procedure: Principle 1]

---

## Simulation Cost and Shared Reference Runs

Keep test execution fast by sharing repeated reference runs and bounding
simulation windows to what the assertion actually requires:

1. **Share repeated reference runs per session.** A reference simulation that
   several tests or modules compare against must be computed once per session
   through a shared session-scoped fixture in `test/conftest.py`, not
   recomputed per test or per module. [decision: software maintainer, 2026-11-22]
   - Reuse existing session fixtures before adding a new one:
     `sample_run_cached`, `sample_config_run_cached`,
     `sample_dailystate_full_year`, `completed_sample_sim`,
     `stream_chunk_reference_dir`, and `stream_chunk_reference_output`
     (`test/conftest.py`). [fact: git grep -n "def sample_config_run_cached\|def stream_chunk_reference_dir\|def stream_chunk_reference_output\|def sample_run_cached" test/conftest.py]
   - Every shared reference fixture must return immutable data, a documented
     read-only artefact, or defensive copies (deep-copied DataFrames, configs,
     and attributes; or an explicit copy option) so a mutating test cannot
     poison later tests. [decision: software maintainer, 2026-11-22]
   - Under `pytest-xdist`, session scope is per worker; set
     `SUEWS_LOG_REFERENCE_RUNS=1` (or a `.jsonl` path) to log each cached
     reference-run construction and confirm duplicate-build counts across
     `-p no:xdist` and `-n` runs. [fact: git grep -n "SUEWS_LOG_REFERENCE_RUNS" test/conftest.py]

2. **Use the shortest forcing that exercises the behaviour under test.**
   Prefer hours or days (`SHORT_RUN_STEPS`, `TIMESTEPS_PER_DAY`, or a few days)
   rather than a full year. When testing a calendar-year boundary or a chunk
   boundary, use a short forcing slice that crosses that boundary (days to a
   few weeks), not a full calendar year. [decision: software maintainer, 2026-11-22]

3. **No full-year simulation in a unit test.** A full-year simulation belongs
   only where the assertion genuinely requires a full year (reference
   reproduction, annual balance, full-year phenology/GDD-SDD progression, or
   full-year solver convergence), and must carry the cost marker that its
   measured call-phase CPU seconds require (see "Cost thresholds" above).
   [decision: software maintainer, 2026-11-22]

4. **Mark cost honestly by the existing policy.** Assign `medium` and `slow`
   only by measured call-phase CPU seconds or a documented non-CPU cause (see
   "PR/CR placement" and "Cost thresholds" above). Never mark a test `slow`
   merely to hide it from PR runs; on non-physics ready lanes (`tooling`,
   `unit`, `native`, `os_compat`), essential `core` tests remain in the PR tier
   via `(core or not slow)`, while on the `physics` axis full `-m physics`
   (including `core` and `slow`) runs on the four automatic full-physics
   coverage triggers in `.claude/rules/ci/conventions.md` ("Multi-Axis CI
   Topology") rather than on Python-only `physics-core` PRs. [decision: software maintainer, 2026-11-22; aligned with the four axes, 2026-11-26]

**How to recognise violations.**
- *From a diff (reviewers)*: a new `SUEWSSimulation.from_sample_data().run(...)`
  or module-scoped reference run whose settings match an existing fixture; a
  parametrised test running an identical reference simulation inside its body
  on every case; a unit test running a full-year forcing window without a
  full-year assertion; or a `@pytest.mark.slow` decorator added without a
  measured CPU reading or concrete non-CPU `reason=`.
- *While working (agents)*: before writing a new `sim.run(...)` call in a test,
  check `test/conftest.py` for an existing shared fixture, choose the shortest
  window that triggers the code path, and keep mutating tests on private copies.

**Origin.** Derived from the 22 Nov 2026 API-lane profile, in which
`test/native/test_stream_chunk.py` accounted for 37-38% of API-lane runtime and
repeated Python setup and reference-run overhead dominated.
#2349 Wave 0A (`W0A-3`) shortens that file to minimal windows plus pairwise
checks, so read the figure as the dated baseline that redesign is measured
against, not as a current reading. [procedure: Principle 1]

---

## Test File Locations

**All tests for shipped `src/supy/**`, `mcp/**`, and documentation contracts
live under `test/`.** Do not place `test_*.py` beside the source they exercise
or in ad-hoc subdirectories. Under the Wave 3 axis-bijection layout (`#2368`),
a test file's top-level directory matches its module-level primary dependency
axis (or `test/e2e/` when the module declares `pytest.mark.e2e`, and
`test/native/umep/` for QGIS/UMEP integration tests; enforced by
`scripts/lint/check_test_markers.py`): [decision: software maintainer, 2026-12-04]

```
test/
|-- tooling/        # Repo scripts, lints, CI helpers, docs checks (source lane)
|-- unit/           # Pure-Python supy / suews_mcp tests (source lane)
|-- native/         # Compiled extension or suews-engine contracts, guards, I/O
|   `-- umep/       # UMEP/QGIS plugin-facing API contracts (auto-marked)
|-- physics/        # Numerical / physical output assertions from compiled runs
|-- e2e/            # Module-level CLI / suews-engine subprocess tests
`-- fixtures/       # Test data and non-test manual checklists
```

This axis-bijection tree replaces the legacy functional subdirectories
(`test/{core,data_model,io_tests,cmd,docs,knowledge,mcp,umep}/` and root
`test/test_api_surface.py`) settled on 2026-11-17. [decision: software maintainer, 2026-12-04]

**Narrow standalone exceptions outside `test/`:**

- `benchmark/tests/test_*.py` -- self-tests for the standalone `benchmark/`
  evaluation harness only (never tests for shipped `src/supy/**` code). [decision: software maintainer, 2026-11-17]
- `.claude/scripts/test_validate_agents_md.py` -- stdlib `unittest` checks for
  the repository governance validator `.claude/scripts/validate-claude-md.py`. [decision: software maintainer, 2026-11-17]

### Why this is a hard rule, not a preference

Only `test/` is wired into the package's source- and wheel-test machinery: [fact: git grep -n "pytest_ci_metrics test" .github/workflows/test-source-lane-reusable.yml .github/workflows/test-wheel-lane-reusable.yml]

- **CI test lanes run `pytest test`** (the source lanes in
  `test-source-lane-reusable.yml`, the wheel-backed lanes in
  `test-wheel-lane-reusable.yml`, and the physics wheel tests). A `test_*.py`
  for `src/supy/**` placed outside `test/` runs in **no package CI lane** -- it
  silently provides zero package coverage, however green it looks locally. [fact: git grep -n "pytest_ci_metrics test" .github/workflows/test-source-lane-reusable.yml .github/workflows/test-wheel-lane-reusable.yml]
- **The dependency-axis marker gate** (`scripts/lint/check_test_markers.py` +
  `test/conftest.py`) only walks `test/`. Tests placed elsewhere escape the
  `tooling` / `unit` / `native` / `physics` marker discipline entirely.
- Shared fixtures, conftest helpers, and tier markers (`smoke` / `slow` / ...)
  are all rooted at `test/`.

So a test's *location* determines whether it is actually run and disciplined.
A test for shipped `src/supy/**` code that lives under `benchmark/` is the
canonical mistake: it tests core code but is invisible to package CI. [fact: git grep -n "pytest benchmark/tests" .github/workflows/benchmark-regression.yml] Move it to
the matching `test/` subdirectory and give it a dependency-axis marker.

If a fixture lives in a git tag or external source, **vendor a minimal,
self-contained copy under `test/fixtures/`** rather than fetching at test time
-- the standard CI checkout is shallow and tag-less, so a tag-fetching test
skips (no coverage). See `test/fixtures/legacy_tables/` for the pattern.

---

## Coverage Targets

- **Overall**: 80%
- **Critical paths**: 95-100%
- **Core functions**: 85-90%
- **Utilities**: 70-80%

---

## Test Placement: the Level Taxonomy

Before writing a test, decide what its FAILURE would mean. If it can fail
while user-visible behaviour is unchanged (a private method renamed, a
registry dict reorganised, an internal call signature changed, an error
message reworded), it is pinned to the implementation, not to a contract --
do not write it. "Add a function, add a test" is not the rule; "add a
contract, add a test at the lowest level that can express it" is.

Levels, and what each one owns:

- **Config/validator contracts** -> test through `supy.validate_config`,
  `SUEWSConfig.from_yaml` / `from_dict` or the CLI. A validation rule's
  contract is "this YAML is rejected with a message the user can act on" -- not
  the return value of a private `_validate_*` method on a stub. Calling one
  internal rule at a time is acceptable only in addition to at least one
  surface-level witness for the same rule; its row in the rule table is such a
  witness when it runs `supy.validate_config`. "One rule, one row" below says where
  a rule, an entry point and a spelling are tested. [procedure: Principle 1]
- **What a validation run reports and writes** -> real user-shaped YAML through
  `suews validate` or `supy.validate_config`, asserting the report and the
  files it leaves. [procedure: Principle 1]
- **Model physics** -> a model run with tolerance-based assertions
  (`test/physics/`, `test_sample_output.py`).
- **Adaptor layers** (CLI wrapping supy; MCP wrapping the CLI) -> assert
  DELEGATION: argument construction, envelope pass-through, error mapping.
  Do not re-test the wrapped layer's outcomes; those belong to that layer's
  own tests. (MCP delegation tests under `test/unit/test_tool_*.py` are the reference implementation of this style.)
- **Pure helpers** (public, no I/O) -> plain unit tests are correct.

### One rule, one row

The validator is made of rules, of functions that read a field in any of its spellings,
and of entry points that run the rules. Each of the three is tested on its own, and no
test multiplies one by another. [decision: software maintainer, 2026-12-22] One
exception is the rule table, where a case can hold each site a second time with its
numbers as text.
[fact: git grep -n "with its numbers as text" test/unit/test_validator_rule_catalogue.py]

- **A rule** has one row in the rule table
  (`test/unit/test_validator_rule_catalogue.py`: `RULE_CASES`, or `DIAGNOSTIC_CASES`
  for a rule of kind `diagnostic`). [decision: software maintainer, 2026-12-22]
  [fact: git grep -n "^RULE_CASES: dict\|^DIAGNOSTIC_CASES: dict" test/unit/test_validator_rule_catalogue.py]
  Two more tables hold the numeric limits that rules set (`LIMITS`) and values that no
  chosen scheme reads (`UNREAD`).
  [fact: git grep -n "^LIMITS: dict\|^UNREAD = {" test/unit/test_validator_rule_limits.py test/unit/test_unread_values.py]
- **A spelling** (an old name, a value under `value:`, a number as text, an option's old
  number) is tested on the function that resolves or refuses it, and not again for each
  rule that reads the field. [decision: software maintainer, 2026-12-22] A reviewer
  checks that a rule reads its fields through such a function. [procedure: Principle 1]
- **An entry point** that runs the whole catalogue, such as `suews validate`, has one test
  that shows that it does, and a rule is not tested again at each entry point.
  [decision: software maintainer, 2026-12-22]
- **The examples** that the issue and the review of a rule give
  (`.claude/rules/python/validation-rules.md`) go into one table for all rules,
  `EXAMPLES` in `test/unit/test_validator_rule_examples.py`.
  [decision: software maintainer, 2026-12-26]
  [fact: git grep -n "^EXAMPLES: dict" test/unit/test_validator_rule_examples.py]
- **A new test file** that runs the validator says why a row of these tables is not
  enough. [decision: software maintainer, 2026-12-22; amended 2026-12-26]

Loading a configuration (`SUEWSConfig`) and handing it to the engine
(`validate_for_engine`) do not run the whole catalogue, but checks of their own and some
of its rules [fact: git grep -n "judge_model(self" src/supy/data_model/core/config.py].
What they refuse is tested there, also when a rule of the catalogue refuses the same.
[procedure: Principle 1]

To find a test that is missing, or one that only repeats others, break the lines in
question on purpose, one at a time, and see which tests fail. A pull request that
removes a test says what still protects the behaviour; whether it may change code as
well is in `.claude/rules/autonomous-workflow.md`, "Gates". [procedure: Principle 1, 3]

The price: a fault that shows only in one combination, although every part passes its own
test, goes unnoticed. When one is found, its correction brings one test that fails without
it, beside the tests of the part that was wrong; if it reached a user, the maintainer looks
at the decision again. [procedure: Principle 1, 2]

### Constructions to avoid

Banned test constructions (each has produced real dead weight here):

- `SimpleNamespace` / hand-rolled stubs passed to private methods of the
  system under test -- the stub drifts from the real object shape and the
  test keeps passing while production breaks (`RefValue` vs raw float).
- `model_construct()` + `object.__setattr__` to defeat validation so a
  fake config can be injected -- the test then asserts against an object
  the public API would refuse to build.
- Monkeypatching the system under test (patching `SUEWSConfig.__init__`,
  neutering a rules registry) -- the test exercises the mock.
- Restating a source literal (registry dict contents, enum values, hand
  copied column lists) -- a change-detector that fails on legitimate change
  and never on real breakage. Derived invariants (disjointness, parity
  across artefacts) are fine.
- Asserting through private attributes (`sim._df_state_init`) when a
  public property (`sim.state_init`) exposes the same thing.

Migration is on-touch, not big-bang: when you edit a file that violates
this taxonomy, move the touched tests to the right level in the same PR.

## Anti-Patterns to Avoid

- Exact floating-point equality (`==`)
- Magic number tolerances without justification
- Testing implementation details rather than behaviour
- Relative paths from repository root
- `Path(supy.__file__).parent` to reach packaged data (see "Locating packaged data" below)
- Tests depending on execution order
- Duplicating setup logic across multiple test files (use conftest.py)
- Warning suppression in setUp methods (use autouse fixtures)
- Relative imports for shared test utilities from subdirectories
- Magic numbers without named constants (e.g., `288` for timesteps/day)
- Skipping without a documented reason (see "Skipping Tests" below)
- `try/except Exception: pytest.skip(...)` to hide real failures
- `try/except ImportError: pytest.skip(...)` -- use `pytest.importorskip` instead

---

## Locating packaged data

Never reach for packaged data through the module's file location:

```python
# WRONG - assumes the package is an unpacked directory on disk
sample_dir = Path(supy.__file__).parent / "sample_data"
sample_dir = Path(sp.__file__).parent / "sample_data"
```

Use `importlib.resources` instead. In SUEWS tests, prefer the package's existing
resource handle:

```python
# RIGHT - what supy itself uses, in src/supy/_env.py
from supy._env import trv_supy_module

sample_dir = trv_supy_module / "sample_data"
```

`trv_supy_module` is the project's shared `importlib.resources.files("supy")`
handle. Calling `files("supy")` directly is equally resource-safe and is not
forbidden; reusing the existing handle is simply the in-tree convention. Both
forms return an object satisfying `Traversable`. It is **not guaranteed** to be
a `Path`: a filesystem-backed loader may well hand you a real `pathlib.Path`,
which is why `Path`-only calls appear to work locally, but nothing promises
that. Write against the protocol rather than against what your install happens
to return.

The protocol guarantees exactly: `joinpath` (and so `/`), `name`, `is_dir`,
`is_file`, `iterdir`, `open`, `read_bytes`, `read_text`. Use those:

```python
sample_config = trv_supy_module / "sample_data" / "sample_config.yml"

assert sample_config.is_file()  # NOT .exists(), not in the protocol
with sample_config.open(encoding="utf-8") as f:  # NOT builtin open(...)
    cfg = yaml.safe_load(f)
text = sample_config.read_text(encoding="utf-8")
```

Anything that requires `os.PathLike` needs a real filesystem path, which means
`importlib.resources.as_file()`. That covers more than it first appears:
builtin `open()`, `shutil.copy()`, subprocess arguments, `str(...)` used as a
path, and **any library function that opens the file itself** -- including
`SUEWSConfig.from_yaml()`, `init_config_from_yaml()`, `sp.init_supy()` and
`SUEWSSimulation(...)`.

```python
from importlib.resources import as_file

with as_file(sample_config) as path_config:
    shutil.copy(path_config, destination)
    config = SUEWSConfig.from_yaml(str(path_config))
```

`as_file()` also accepts a **directory** (Python 3.12+, and the project floor
is 3.12). Reach for that when a test needs both a config and the directory
holding it: one context gives you both, and it avoids `.parent`, which is the
obvious reach and is *not* in the protocol.

**Materialise the directory whenever the resource has siblings it depends on.**
`as_file()` on a single file extracts *only that file* under a non-filesystem
loader. `sample_config.yml` names its forcing file as a bare sibling
(`Kc_2012_data_60.txt`), so anything that loads forcing --
`load_forcing_grid` or `SUEWSSimulation` -- needs the directory, not the file.
`init_supy` only parses the config into initial state, so file materialisation
is sufficient there:

```python
with as_file(trv_supy_module / "sample_data") as path_sample_dir:
    yield path_sample_dir / "sample_config.yml"
```

This is the one mistake that survives the `__file__` sweep: it is still a
layout assumption, just a subtler one, and like the rest of them it passes
locally.

```python
with as_file(trv_supy_module / "sample_data") as path_sample_dir:
    env = assess_readiness(
        str(path_sample_dir / "sample_config.yml"),
        project_root=str(path_sample_dir),
    )
```

### Binding the real path for a test's lifetime

`as_file()` is a context manager, but it does not force you to restructure a
test around a `with` block.

In a `unittest.TestCase`, `self.enterContext()` (3.11+) binds it for the
lifetime of the test and unwinds it on cleanup. A parse-only class can
materialise just the file:

```python
def setUp(self):
    self.sample_config = self.enterContext(
        as_file(trv_supy_module / "sample_data" / "sample_config.yml")
    )
```

In pytest, use a yield fixture. If any fixture consumer loads forcing,
materialise the directory so the sibling file remains available:

```python
@pytest.fixture(scope="session")
def sample_yaml_path() -> Iterator[Path]:
    with as_file(trv_supy_module / "sample_data") as path_sample_dir:
        yield path_sample_dir / "sample_config.yml"
```

### Worked examples already in the tree

Use these rather than reinventing them: [procedure: Principle 1]

- `sample_yaml_path` (`test/conftest.py`) -- the yield fixture above, for handing a
  real path to code that only reads it. A command that writes beside its input gets
  a copy from `write_case`.
  [fact: git grep -n "^def sample_yaml_path" test/conftest.py]
- `write_case("sample", folder)` (`test/validator_parity_corpus.py`) -- writes the
  sample, without its comments, to `sample.yml` in that folder and copies the files
  beside it using `iterdir()` / `is_file()` / `read_bytes()`, all
  protocol methods, so it needs no `as_file()` at all. Note it guards with
  `.is_file()`, not `.exists()`.
  [fact: git grep -n "^def write_case" test/validator_parity_corpus.py]

### Why

- `__file__` assumes the package is an unpacked directory on disk. The import
  system does not guarantee that; zip imports and some packaging layouts break it.
  `importlib.resources` exists precisely to abstract over this.
- It couples the test to supy's internal directory layout, so a package
  reorganisation breaks tests that are not testing packaging.
- It reimplements, less safely, something the package already does. `_env.py` has
  resolved its own data with `files("supy")` since May 2024.

### Why this keeps happening

There is no public accessor for the sample-data path. `dir(supy)` exposes nothing
for it and `trv_supy_module` is private, so a test author who needs the directory
has no supported route and reaches for the obvious one. In August 2026 there were
23 occurrences across eleven test modules, each invented independently. All 23
have since been converted, and `scripts/lint/check_packaged_data_paths.py` fails
CI on a reintroduction.

The second half of the trap is mechanical, and worth stating precisely rather
than as "the Traversable happens to wrap a real path". Under the editable
(meson-python) install the two levels differ:

```python
trv_supy_module / "sample_data"  # MesonpyTraversable -- no .parent
trv_supy_module / "sample_data" / "sample_config.yml"  # plain pathlib.PosixPath
```

The loader returns a real `Path` one level down. So `.exists()`, builtin
`open()`, `shutil.copy()` and `str()`-as-a-path all succeed on the *file*, and a
full green test run says nothing about whether the code is correct. Under a
wheel, `files("supy")` returns a real `Path` throughout, so that mode passes
too. Both of supy's real install modes hide the error.

This means the non-filesystem branch cannot be exercised for supy at all --
compiled extensions cannot zip-import. Verify a conversion by reading the
protocol, not by running the suite. Green tests are necessary, never sufficient.

Until a public accessor exists, importing `trv_supy_module` from `supy._env` is
the project convention: a test importing a private helper is normal, and
matching the package's own convention stops the two drifting apart. Direct
`files("supy")` use remains valid and the lint does not forbid it. If you are
adding a new test that needs packaged data, use one of these resource forms
rather than inventing a `__file__` reach.

### What is and is not mechanically enforced

`scripts/lint/check_packaged_data_paths.py` fails CI on any imported-module
`<module>.__file__` access under `test/`. This is deliberately a syntax-wide
test policy: the lint does not try to infer whether a particular reach is for
packaged data or module provenance. Bare `__file__` stays legal, so
fixture-relative `Path(__file__).parent` is unaffected. The lint runs as a step
of the `check_test_markers` job -- static AST, no build required.

It does **not** catch Traversable misuse: calling `.exists()`, passing the
handle to builtin `open()`, or handing `str(...)` to something that opens the
file. That class is not statically catchable at reasonable cost, and every
instance of it passes locally. This section is what owns it. Do not read a
green lint as "the problem is now mechanically prevented" -- only the first half
of it is.

## Skipping Tests

Every `pytest.skip`, `@pytest.mark.skip`, `@pytest.mark.skipif`, and `pytest.importorskip` **must** carry a concrete `reason=` string that tells a future reader *why* the skip exists and *under what condition* it fires. Skips without rationale become permanent dead code (#912).

### Required rationale

- **Conditional skip** (`skipif`) -- name the missing dependency, credential, platform, or fixture:
  ```python
  @pytest.mark.skipif(
      not has_cds_credentials(),
      reason="Requires CDS API credentials (~/.cdsapirc)",
  )
  ```
- **In-body skip** (`pytest.skip(...)`) -- name the missing resource:
  ```python
  if not fixture_path.exists():
      pytest.skip(f"Fixture data not available at {fixture_path}")
  ```
- **Unconditional skip** (`@pytest.mark.skip`) -- only acceptable with a tracking issue reference and a real failure-mode description. "Pre-existing issue" is not a reason.
  ```python
  @pytest.mark.skip(
      reason="from_state(parquet) round-trip drops metadata; see #NNNN",
  )
  ```

### Choose the right primitive

- **Optional import** -> `pytest.importorskip("pvlib")` at module scope (or per-test). Never `try/except ImportError: pytest.skip(...)`.
- **Required-but-optional resource** (data file, binary, credentials) -> a fixture in `conftest.py` that probes the resource once and calls `pytest.skip` with a concrete reason. See `cru_data_available` in `test/conftest.py`.
- **Never** wrap the test body in `try/except Exception: pytest.skip(...)`. This swallows real regressions silently. Let failures surface; use a targeted `skipif` guard if the test genuinely cannot run in some environments.

### When to delete rather than skip

- If a test has been permanently skipped for more than one release cycle with no tracking issue, delete it. Zombie tests are worse than missing tests -- they imply coverage that doesn't exist.
- If a test's only job is to `print(...)` and `assert True`, it is documentation, not a test. Delete it; put the concern in lint config or a dedicated check.

## Flaky Tests

A test that passes and fails on the same commit in the same job and environment is a defect, in the test or in the code.
A test that fails on one platform or Python version and passes on another is not flaky; it is an ordinary failure on that platform.

- **Never** rerun until green (locally or with `gh run rerun`), add `sleep` or polling waits, add a retry loop or a rerun plugin, loosen a tolerance without a spread artefact (see "Tolerance Guidelines (Scientific Basis)"), or add skip/xfail to get a green run.
- **Do** reproduce it on the same commit (fixed seed, test order, `-x`, repeated runs) and find the cause: shared state, test order, timestamps, platform floating point, network or file-system races.
- If the cause is not found, propose deleting the test in its own pull request, with the failure mode, the reproduction attempts and a tracking issue; a maintainer approves it.
- Record the cause or the deletion reason where the next reader will look: the fix commit message or the test's docstring.

## Differential and Property Tests

Use these where the expected value cannot be written down by hand, or where hand-picked example cases would leave out inputs the code must handle.

- **Differential**: when one implementation replaces another (Fortran to Rust, a rewritten converter, an optimised path), run both on the same inputs and compare variable by variable.
  Any difference beyond the comparison's stated tolerance is a defect or an approved change; approved differences are listed in the test with a reason and an issue reference.
  Normalise only what does not matter (column order, whitespace), and say so in the test.
- **Property**: state what must hold for every input and let a generator (Hypothesis) produce the inputs.
  Candidates: YAML to config object to YAML round-trip; converter idempotency (upgrading an already-current file changes nothing); state save and restore equal to an uninterrupted run; energy and water balance closure within the stated tolerance.
  Make the generator deterministic in CI with a registered settings profile (`derandomize=True`, as in `test/physics/test_numerics_properties.py`), keep each property test under the tier's time budget, and record a failing example as an ordinary regression test.
- A property or differential test that fails is handled like any other failure: fix the code or escalate.
  Never narrow the generator to exclude a failing case; a generator may exclude only inputs outside the code's stated contract, and the test says which.

---

## Validation Edge Cases

When a change tightens an input contract, add explicit regressions for all relevant invalid forms, not just the obvious one:

- Negative values
- Canonical sentinel values (for example `-999`)
- `NaN` / missing values

If the feature is available through more than one public API, include at least one regression per API path. Covering only the modern interface is not enough if deprecated or legacy entry points still exist.
For the configuration validator, "One rule, one row" above says where a rule, a spelling and an entry point are tested; invalid values such as those listed here are tests beside the row. [procedure: Principle 1]

---

## Centralisation Patterns

### Shared Utilities in conftest.py

Place shared decorators, fixtures, and utilities in `test/conftest.py`:

```python
# test/conftest.py

# Centralised imports with fallbacks
try:
    from debug_utils import debug_on_ci, capture_test_artifacts
except ImportError:

    def debug_on_ci(func):
        return func

    def capture_test_artifacts(name):
        return lambda func: func


# Global warning suppression (replaces setUp boilerplate)
@pytest.fixture(autouse=True)
def suppress_import_warnings():
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", category=ImportWarning)
        yield


# Named constants
TIMESTEPS_PER_DAY = 288  # 24*60/5 = 288 five-minute intervals
```

### Importing in Test Files

```python
# Good: Import from conftest
from conftest import debug_on_ci, capture_test_artifacts, TIMESTEPS_PER_DAY

# Bad: Relative imports with fallback logic in each file
try:
    from .debug_utils import debug_on_ci  # Don't do this
except ImportError:

    def debug_on_ci(func):
        return func  # Duplicated everywhere
```

---

## Physics Test Example

```python
@pytest.mark.core
def test_energy_balance_closure():
    """Verify energy balance: Rn = QH + QE + QS + QF."""
    # ARRANGE
    df_output = run_simulation(config)

    # ACT
    residual = df_output["QN"] - (
        df_output["QH"] + df_output["QE"] + df_output["QS"] + df_output["QF"]
    )

    # ASSERT - tolerance based on measurement uncertainty
    np.testing.assert_allclose(
        residual,
        0,
        atol=5.0,  # W/m^2 - within measurement uncertainty
        err_msg="Energy balance not closed",
    )
```
