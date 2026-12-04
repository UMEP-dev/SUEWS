# SUEWS Test Suite

This directory contains the test suite for SUEWS/SuPy, organised by dependency axis so each file's directory matches its `pytestmark` declaration (`gh#2349`, `gh#2368`).

## Test Organisation

### Tooling Tests (`tooling/`)
Repository scripts, lints, CI workflow contracts, and documentation checks (runs from source with `SUEWS_SOURCE_LANE_ONLY=1` without a compiled extension):
- `check_test_markers.py`, `check_test_contracts.py`, `check_test_debt.py`, and CI metric/workflow guards (`test_check_*.py`, `test_ci_*.py`, `test_pr_gate.py`, `test_core_guard.py`)
- Build, packaging, and doc-drift checks (`test_fortran_deps.py`, `test_meson_build_deps.py`, `test_packaging_manifests.py`, `test_audit_bibliography.py`, `test_pack.py`)

### Unit Tests (`unit/`)
Pure-Python `supy` and `suews_mcp` tests (runs from source with `SUEWS_SOURCE_LANE_ONLY=1`):
- Pydantic configuration, validation, rename registries, schema versioning, and YAML migration (`test_validation.py`, `test_yaml_processing.py`, `test_yaml_upgrade.py`, `test_schema_versioning.py`, `test_release_compat.py`)
- Pure-Python utilities, CLI delegation, and MCP unit contracts (`test_util_*.py`, `test_suews_cli.py`, `test_validate_config.py`, `test_tool_*.py`)

### Native Contract Tests (`native/`)
Tests that require the compiled extension or standalone `suews-engine` binary to assert contracts, guards, I/O wiring, and plugin surfaces rather than physics oracle values:
- API surface, native state persistence, C-API/engine guards, I/O saving and resampling parity (`test_api_surface.py`, `test_fortran_state_persistence.py`, `test_stream_chunk.py`, `test_output_layout_parity.py`, `test_save_beers.py`, `test_schema_contracts.py`)
- **`native/umep/`** -- UMEP/QGIS compatibility tests (Windows + Python 3.12 target, GH-901): `test_preprocessor.py`, `test_processor.py`, `test_postprocessor.py`, `test_environment.py`, `test_imports.py`. These automatically receive `native`, `os_compat`, and `qgis` markers via `test/native/umep/conftest.py`.

### Physics Tests (`physics/`)
Numerical and scientific output assertions from compiled runs (`test_core_physics.py`, `test_sample_output.py`, `test_sample_output_exact.py`, `test_continuation_matrix.py`, `test_ehc_*.py`, `test_spartacus_*.py`, `test_stebbs_*.py`, `test_option_sweep.py`).

### Subprocess E2E Tests (`e2e/`)
Modules whose module-level `pytestmark` includes `e2e` and invoke CLI entry points or standalone native binaries as subprocesses (`test_canonical_questions_cli.py`, `test_real_cli_smoke.py`, `test_protocol_handshake.py`, `test_native_spartacus_ehc_guards.py`, etc.).

### Test Fixtures (`fixtures/`)
Test data and non-test checklists (`benchmark1/`, `data_test/`, `release_configs/`, `legacy_tables/`, `issue_1097/`, `mcp/`).

## Running Tests

```bash
# Everyday development default: tooling, unit, native (except native/umep), physics, e2e
# (excludes slow tests and native/umep); runs on up to 4 xdist workers by default
make test
make test TEST_JOBS=8

# Re-run only what failed last time
pytest --lf test/tooling test/unit test/native test/physics test/e2e

# Everything, including slow tests and UMEP/QGIS tests
make test-all

# Run tests by directory / axis
pytest test/tooling/ -v           # Tooling and lint contracts
pytest test/unit/ -v              # Pure-Python unit tests
pytest test/native/ -v            # Native extension and I/O contract tests
pytest test/physics/ -v           # Physics validation
pytest test/e2e/ -v               # Subprocess CLI/engine tests
pytest test/native/umep/ -v -m qgis  # UMEP/QGIS tests (Windows + Python 3.12 target)
make test-qgis                    # Same QGIS/UMEP lane via Makefile

# Run specific key tests
pytest test/physics/test_sample_output.py -v  # Fast physics reference check
pytest test/physics/test_core_physics.py -v   # Physics checks
```

## Markers

Markers follow the `4+1` dependency-axis contract (`gh#1300`, `gh#2349`, `gh#2368`). Every
pytest-discoverable file under `test/` (except `test/native/umep/`, which receives its
markers automatically via `test/native/umep/conftest.py`) must declare **exactly one**
primary dependency axis at module level via `pytestmark` matching its top-level
directory (`test/<axis>/`, or `test/e2e/` when `pytest.mark.e2e` is in module-level
`pytestmark`). Orthogonal cross-axis slices (`os_compat`, `e2e`) and importance/cost
markers compose on top. Full policy and CI lane topology live in
`.claude/rules/tests/patterns.md` and `.claude/rules/ci/conventions.md`.

The static lint (`scripts/lint/check_test_markers.py`) enforces the single-axis
contract, directory bijection, and rejection of the retired `api` marker. The
full-tree collection hook (`test/conftest.py::pytest_collection_finish`) enforces
the single-axis contract and rejection of `api` when collecting all of `test/`;
subset runs (`pytest test/unit/test_x.py`) do not trigger the full-tree hook.

## Test Order

The test suite only prioritises `test/native/test_api_surface.py` so broken imports fail fast.
All other tests retain their declared collection order.
Fresh native simulation calls own fresh state; continuation is explicit through the state returned by the previous call.
`test/native/test_api_surface.py` checks that the bounded historic sample-output node set retains its requested order.
`test/native/test_fortran_state_persistence.py` gives A and B independently clean process references, then exercises A->B, B->A, A->A and B->B as separate test items with both calls in each transition sharing one process.
