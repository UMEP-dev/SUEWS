# SUEWS Test Suite

This directory contains the test suite for SUEWS/SuPy, organised by functionality to improve maintainability and clarity.

## Test Organisation

### Core Tests (`core/`)
API, CLI, and utility tests plus the numerical guardrails:
- **test_sample_output.py** - Tolerance-based reference-output validation
- **test_fortran_state_persistence.py** - Exercises native-state isolation across an in-process order matrix
- **test_suews_simulation.py** - High-level `SUEWSSimulation` API interface tests
- **test_supy.py** - Comprehensive test suite (runs during wheel building)
- **test_load.py / test_post.py** - Forcing loading and post-processing
- **test_util_*.py** - Utility modules (atmospheric, OHM, ERA5, surface conductance)
- **test_cli_*.py** - CLI entry-point behaviour (run, validation, conversion)
- CI/tooling self-tests (**test_pytest_ci_metrics.py**, **test_ci_run_metrics.py**, **test_ci_phase_metrics.py**, **test_scheduler_benchmark.py**, **test_check_schema_version_bump.py**, **test_audit_python_startup.py**) - guard the repo's instrumentation and lint gates rather than the model

### Data Model Tests (`data_model/`)
Configuration and data model validation tests:
- **test_validation.py** - Validator behaviour: physics-option dependencies, phase-B science checks, forcing validation, DLS/irrigation rules
- **test_yaml_processing.py** - Three-phase YAML processor pipeline (Phase A uptodate, Phase B science check, Phase C Pydantic validation) plus precheck helpers
- **test_data_model.py** - Data model structure and conversion tests
- **test_physics_options.py** - Physics-option input forms: flat codes, nested family tags, orthogonal form, readable names
- **test_renames.py** - Rename registries: Pydantic field renames and DataFrame column renames, dual-read helpers, Rust bridge alignment
- **test_yaml_roundtrip.py** - `SUEWSConfig` YAML I/O: from_yaml error handling and drift hints, to_yaml round-trips, serialisation warnings
- **test_output_config.py** - Output configuration options (Pydantic surface)
- **test_yaml_upgrade.py** - Schema migration handlers (includes `TestNoSilentFieldDrops`)
- **test_schema_versioning.py** - Schema version constant, lineage, and sample-config sync
- **test_release_compat.py** - Vendored release fixtures round-trip through the current validator

### Physics Tests (`physics/`)
Scientific and physics validation tests:
- **test_core_physics.py** - Physical consistency checks (runs during wheel building)
- Scheme-specific guardrails: anthropogenic heat, attribution, DyOHM building, irrigation wiring, Macdonald roughness, OHM coefficient blending, RSL profiles, SPARTACUS

### I/O Tests (`io_tests/`)
Input/output and data handling tests:
- **test_save_supy.py** - Shared output-saving backend
- **test_resample_output.py** - Output resampling capabilities
- **test_dailystate_output.py** - Daily state output handling
- **test_forcing_interpolation.py / test_named_column_forcing.py** - Forcing handling
- **test_output_layout_parity.py** - Output layout parity across backends
- **test_yaml_annotation.py** - YAML annotation features

### CLI Command Tests (`cmd/`)
Entry points under `suews` (init-case, validate-config, inspect-config, diagnose-run, compare-runs, summarise-output, metrics, JSON envelope contract, knowledge CLI).

### MCP Server Tests (`mcp/`)
One file per MCP tool/resource plus protocol handshake, packaging manifests, and CLI smoke tests. The one-file-per-tool layout is deliberate.

### Documentation Tests (`docs/`)
Docs-drift guards (site and docs sources), bibliography audit, and the data-model RST generator.

### Knowledge Pack Tests (`knowledge/`)
Knowledge pack integrity (`test_pack.py`).

### UMEP/QGIS Tests (`umep/`)
UMEP plugin compatibility tests (Windows + Python 3.12 target, GH-901):
- **test_preprocessor.py** - Database Manager, Database Prepare, ERA5 Download APIs
- **test_processor.py** - SUEWS model runs (init, run, save)
- **test_postprocessor.py** - Output path handling
- **test_environment.py** - QGIS-specific environment (None stdout/stderr)
- **test_imports.py** - Import path verification

These tests are still needed with the Rust backend. They do not duplicate the
physics guardrails; they protect the UMEP/QGIS integration surface: import
paths, YAML-backed runtime construction, output path handling, simulation
calling patterns, and QGIS stdout/stderr behaviour. Current Windows QGIS 3 LTR
and QGIS 4 runtimes both use Python 3.12, so a single Windows + Python 3.12
lane is enough for this repository's plugin-facing compatibility checks.

### Test Fixtures (`fixtures/`)
Test data and resources:
- **benchmark1/** - Benchmark test configuration and data
- **data_test/** - Sample data for various tests
- **release_configs/** - Vendored per-release YAML shapes for migration regression
- **legacy_tables/** - Vendored legacy table-based inputs

## Running Tests

```bash
# Everyday development default: core, data_model, physics, io_tests
# (excludes slow tests and the peripheral surfaces cmd/mcp/docs/knowledge/umep);
# runs on up to 4 xdist workers, raise the cap on a machine with memory to spare
make test
make test TEST_JOBS=8

# Re-run only what failed last time
pytest --lf test/core test/data_model test/physics test/io_tests

# Everything, including slow tests and peripheral surfaces
make test-all

# Run tests by category
pytest test/core/ -v              # Core functionality
pytest test/data_model/ -v        # Data model tests
pytest test/physics/ -v           # Physics validation
pytest test/io_tests/ -v          # I/O tests
pytest test/cmd/ -v               # CLI entry points (run when touched)
pytest test/mcp/ -v               # MCP server (run when touched)
pytest test/umep/ -v -m qgis      # UMEP/QGIS tests (Windows + Python 3.12 target)
make test-qgis                    # Same QGIS/UMEP lane via Makefile

# Run specific key tests
pytest test/core/test_sample_output.py -v    # Fast validation
pytest test/physics/test_core_physics.py -v  # Physics checks
```

## Markers

Markers follow the `4+1` dependency-axis contract (gh#1300, gh#2349). Every
pytest-discoverable file under `test/` (except `test/umep/`, which receives its
markers automatically via `test/umep/conftest.py`) must declare **exactly one**
primary dependency axis at module level via `pytestmark`; orthogonal cross-axis
slices (`os_compat`, `e2e`) and importance/cost markers compose on top. Full
policy and CI lane topology live in `.claude/rules/tests/patterns.md` and
`.claude/rules/ci/conventions.md`.

### Dependency axes (4+1)

- `tooling` -- repository scripts, lints, CI helpers, and documentation checks;
  runs from source without compiled code.
- `unit` -- pure-Python `supy` / `suews_mcp` tests (data model, validation,
  converters, helpers); runs from source without compiled code.
- `native` -- compiled extension or standalone `suews-engine` binary contract,
  bridge, I/O, or guard checks (not physics output oracles).
- `physics` -- model output values from a compiled run (balances, oracles,
  reference outputs).

Orthogonal cross-axis slices compose with any primary axis:

- `os_compat` -- OS-sensitive behaviour (paths, encodings, symlinks/junctions,
  POSIX permissions, process spawning), run on Windows and macOS as well as Linux.
- `e2e` -- tests that spawn subprocesses for CLI entry points or the standalone
  `suews-engine` binary.

UMEP tests (`test/umep/*.py`) pick up `native`, `os_compat`, and `qgis`
automatically via `test/umep/conftest.py` and do not declare a module-level
axis marker.

### Importance and cost -- independent properties

- `smoke` -- minimal wheel validation (~6 tests, ~60s).
- `smoke_bridge` -- minimal installed-wheel bridge-loading subset run across
  non-floor CPython versions (`abi3_smoke`).
- `core` -- essential physics and logic contracts (Fortran, driver), independent
  of cost.
- `rust` -- Rust bridge backend tests (requires `suews_bridge` with the
  `physics` feature).
- `util` -- utility function tests (non-critical).
- `cfg` -- config / schema validation tests.
- `medium` -- test body of 10 to 30 CPU seconds on the Linux reference runner
  (cp312), as recorded per test in the nightly `ci-metrics-*` artefacts.
- `slow` -- test body of 30 CPU seconds or more on that runner, or unsuitable for
  routine PR runs for a reason other than CPU, stated as
  `pytest.mark.slow(reason="...")`. `core` + `slow` means expensive but
  essential before merge. `scripts/lint/check_cost_markers.py` checks every
  marker against the measurement each night; thresholds and reasoning are in
  `.claude/rules/tests/patterns.md`.
- `qgis` -- UMEP plugin tests in `test/umep/` (Windows + Python 3.12 target).

### Selecting a subset

```bash
pytest -m tooling                                       # repo scripts, lints, docs checks
pytest -m unit                                          # pure-Python supy/suews_mcp tests
pytest -m native                                        # compiled bridge/contract/I/O tests
pytest -m physics                                       # numerical / model output checks
pytest -m "physics and smoke and not (medium or slow)"  # smoke physics
pytest -m "unit and (core or not slow) and not qgis"    # ready unit selection
pytest -m "qgis and native"                             # UMEP/QGIS compatibility slice
```

### Adding a new test file

Pick the cheapest primary dependency axis the file needs (when two fit, pick
the more expensive one: `native` over `unit`, `physics` over `native`) and
declare it at module level:

```python
import pytest

pytestmark = pytest.mark.unit  # or tooling, native, physics
# with orthogonal slice(s) when needed:
pytestmark = [pytest.mark.native, pytest.mark.e2e]
```

Both the static lint (`scripts/lint/check_test_markers.py`) and the full-tree
collection hook (`test/conftest.py::pytest_collection_finish`) enforce that
every test carries exactly one primary axis in `{tooling, unit, native, physics}`
and reject the retired `api` marker. Subset runs (`pytest test/core/test_x.py`)
do not trigger the full-tree hook.

## Test Order

The test suite only prioritises `test_api_surface.py` so broken imports fail fast.
All other tests retain their declared collection order.
Fresh native simulation calls own fresh state; continuation is explicit through the state returned by the previous call.
The removed workaround had protected every `test_sample_output.py` item plus `TestPublicAPIEquivalence` and `test_functional_matches_oop`; `test_api_surface.py` now checks the real bounded node set retains requested order.
`test_fortran_state_persistence.py` gives A and B independently clean process references, then exercises A->B, B->A, A->A and B->B as separate test items with both calls in each transition sharing one process.

## Adding New Tests

When adding new tests:
1. Place them in the appropriate category directory
2. Follow the existing naming convention: `test_<functionality>.py`
3. Use descriptive test names that explain what is being tested
4. Prefer `pytest.mark.parametrize` over copy-pasting a test body with
   different inputs — symmetric cases (e.g. wall/roof, albedo/emissivity)
   belong in one parametrised test
5. Add docstrings to explain complex test logic
6. Update this README if adding a new test category

For detailed testing approach, see docstrings in test files or `dev-ref/testing/TESTING_GUIDELINES.md`.
