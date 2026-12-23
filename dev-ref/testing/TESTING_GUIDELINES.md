# SUEWS Testing Guidelines Reference

> **Canonical Rules Notice**
>
> Active, path-scoped testing rules in `.claude/` and CI lints supersede this overview whenever an example drifts. Always read the governing rule files first:
> - [`.claude/rules/tests/patterns.md`](../../.claude/rules/tests/patterns.md) -- test placement taxonomy, nature/cost markers, tolerances, `importlib.resources` packaged-data access, and banned test constructions
> - [`.claude/rules/tests/verification-methodology.md`](../../.claude/rules/tests/verification-methodology.md) -- reading existing loaders (`sample_output_io.load_sample_output`), covering all public API paths (without repeating the tests of a validator rule or spelling for each), and diagnostic discipline
> - [`.claude/rules/physics-change-evidence.md`](../../.claude/rules/physics-change-evidence.md) -- required evidence, fixtures, and `0-physics:change` / `0-numerics:change` CI gates when model outputs move
>
> Note: Companion files [`FORTRAN_TEST_PATTERNS.md`](FORTRAN_TEST_PATTERNS.md) and [`ERROR_HANDLING_PATTERNS.md`](ERROR_HANDLING_PATTERNS.md) contain historical design explorations -- check their top banners before copying snippets.

## 1. Test Design Philosophy

### Level Taxonomy (Test Contracts, Not Implementation Details)
Before writing a test, ask whether it could fail while user-visible or physically meaningful behaviour is unchanged. Place each test at the level that owns the contract (see `.claude/rules/tests/patterns.md` "Test Placement: the Level Taxonomy"):
- **Config / validator contracts**: Test via `supy.validate_config`, `SUEWSConfig.from_yaml` / `from_dict` or CLI entry points, not private `_validate_*` helpers on `SimpleNamespace` stubs. A rule has one row in the rule table (`patterns.md`, "One rule, one row").
- **Model physics & native guards**: Test physical output values and balances via `SUEWSSimulation` runs in `test/physics/` (`pytest.mark.physics`) with physically justified tolerances, and compiled-extension / bridge guards in `test/native/` (`pytest.mark.native`), plus Rust bridge codec/CLI checks in `src/suews_bridge/`.
- **Adaptor layers** (CLI wrapping `supy`, MCP wrapping CLI): Assert delegation, argument wiring, and error mapping rather than re-testing core physics.
- **Public pure helpers**: Unit-test directly.

### FIRST Principles and AAA Pattern
- **FIRST**: **F**ast, **I**ndependent, **R**epeatable, **S**elf-validating, **T**imely.
- **AAA**: **A**rrange (set up inputs/fixtures), **A**ct (run the public entry point), **A**ssert (verify physical or API contracts).

## 2. Running Tests Locally (`Makefile` Targets)

Use the repository `Makefile` targets (requires an activated virtual environment built with `make dev`):

```bash
# Fast fail-fast smoke suite (~30-60 s) -- run before every commit
make test-smoke

# Everyday development suite (~2 min across up to TEST_JOBS=4 xdist workers)
# Covers test/{tooling,unit,native,physics,e2e} excluding slow and qgis markers
make test

# Full test suite including slow regressions and test/native/umep
make test-all

# UMEP/QGIS compatibility suite in test/native/umep (targets Windows + Python 3.12; skips elsewhere)
make test-qgis
```

When working on a single dependency axis or subprocess E2E slice, run that directory explicitly (for example `pytest test/unit -v`, `pytest test/tooling -v`, or `pytest test/e2e -v`) or run `make test-all`.

## 3. Test File Organisation

**SuPy runtime and physics tests MUST live under `test/`.** Standard `make test*` targets and `scripts/lint/check_test_markers.py` collect from `test/`; placing a SuPy test alongside `src/` leaves it uncollected. Under the Wave 3 axis-bijection layout (`#2368`), each test module's top-level directory matches its module-level primary dependency axis (or `test/e2e/` when declaring `pytest.mark.e2e`, and `test/native/umep/` for UMEP/QGIS tests). Two dedicated standalone suites live outside `test/` and run in their own workflows: `benchmark/tests/test_*.py` (regression-harness unit tests) and `.claude/scripts/test_validate_agents_md.py` (`unittest` suite for shared agent-governance rules).

```text
test/
|-- tooling/        # Repo scripts, lints, CI helpers, docs checks (source lane)
|-- unit/           # Pure-Python supy / suews_mcp tests (source lane)
|-- native/         # Compiled extension or suews-engine contracts, guards, I/O wiring
|   `-- umep/       # UMEP/QGIS plugin-facing API contracts (auto-marked native + os_compat + qgis)
|-- physics/        # Numerical / physical output assertions from compiled runs
|-- e2e/            # Module-level CLI / suews-engine subprocess tests
`-- fixtures/       # Vendored self-contained test fixtures, reference shards, and MCP eval fixtures
```

## 4. Composed Pytest Markers and CI Tiers

Markers compose across the 4+1 dependency-axis topology (gh#1300, gh#2349), orthogonal slices, and importance/cost axes declared in `pyproject.toml`:

- **Primary dependency axis (REQUIRED at module level in every `test/**/*.py` file outside auto-marked `test/native/umep/`)**:
  ```python
  import pytest

  pytestmark = pytest.mark.unit     # Pure Python in supy / suews_mcp (runs from source)
  # or:
  pytestmark = pytest.mark.tooling  # Repo scripts, lints, CI helpers, docs checks
  # or:
  pytestmark = pytest.mark.native   # Compiled extension or suews-engine contracts/guards
  # or:
  pytestmark = pytest.mark.physics  # Numerical / physical output from compiled runs
  # or with orthogonal slice(s):
  pytestmark = [pytest.mark.native, pytest.mark.e2e]
  ```
  `scripts/lint/check_test_markers.py` and `test/conftest.py::pytest_collection_finish` enforce that every pytest-discoverable file carries exactly one primary axis from `{tooling, unit, native, physics}` matching its Wave 3 directory and reject the retired `api` axis marker.
- **Orthogonal slice, importance, and cost decorators** (applied at module level or per test as needed):
  - `os_compat`: OS-sensitive behaviour (paths, encodings, symlinks, permissions, process spawning) exercised on Windows and macOS as well as Linux.
  - `e2e`: Subprocess execution (CLI entry points or `suews-engine` binary); module-level `e2e` files live in `test/e2e/`.
  - `smoke`: Minimal wheel validation (~60 s).
  - `smoke_bridge`: Minimal bridge-loading subset across `cp312..cp3xx` after one `abi3` build (`abi3_smoke`).
  - `core`: Essential physics/logic guardrails (included in `(core or not slow)` lanes even when `slow`).
  - `cfg`: Configuration and schema validation tests.
  - `util`: Non-critical utility tests.
  - `medium`: Test body takes 10 to 30 CPU seconds on the Linux `cp312` reference runner.
  - `slow`: Test body takes 30+ CPU seconds on the reference runner, or carries `slow(reason="...")` for a non-CPU reason; the nightly `cost_markers` job lists the markers that are clearly wrong or missing.
  - `qgis`: UMEP/QGIS plugin tests in `test/native/umep/` (Windows + Python 3.12 target).

### Tier -> CI Mapping

Lane marker expressions live in `scripts/suews/ci_tiers.py` (see `.claude/rules/ci/conventions.md`, "Multi-Axis CI Topology" and "Test Tier Definitions"):

| Tier | Physics selection | Other primary axes & `os_compat` | Runs on |
|------|-------------------|----------------------------------|---------|
| `smoke` | `physics and smoke and not (medium or slow)` | `<axis> and smoke and not (medium or slow) and not qgis` | Manual dispatch; Windows wheel physics in merge queue |
| `core` | `physics and (smoke or core) and not slow` | `<axis> and (smoke or core) and not slow and not qgis` | Manual dispatch (`core`) |
| `cfg` | `physics and (smoke or cfg) and not slow` | `<axis> and (smoke or cfg) and not slow and not qgis` | Manual dispatch (`cfg`) |
| `physics-core` | `smoke` physics + `test/physics/test_sample_output_exact.py` (~50 s) | `<axis> and (core or not slow) and not qgis` | Default ready/draft wheel PRs outside the 4 full-physics triggers |
| `standard` | `physics and (core or not slow)` | `<axis> and (core or not slow) and not qgis` | Manual dispatch (`standard`) |
| `physics-full` | Full `-m physics` (including `slow`, 4 Linux shards) | `<axis> and (core or not slow) and not qgis` | PRs touching `fortran`/`rust`/`build`, PRs with `0-physics:change`/`0-numerics:change`, and merge queue |
| `all` | Full `-m physics` (no cost filter) | `<axis>` (no cost or `qgis` filter; `abi3_smoke` unchanged) | Nightly schedule, tag releases, default manual dispatch |

## 5. Session-Scoped Sample Fixtures

Tests that only **read** a completed sample simulation's config, forcing, state, or output should reuse the session-scoped fixtures in `test/conftest.py` instead of running a fresh simulation per test:
- `sample_data_loaded`: Bundled `(df_state_init, df_forcing)` loaded once per session (read-only; `.copy()` before mutating).
- `completed_sample_sim`: Short `SUEWSSimulation` from sample YAML with `.run()` already executed (read-only; do not mutate, `.reset()`, or re-run).
- `sample_run_cached`: Session-scoped factory memoising OOP sample runs by forcing window.
- `sample_reference`: Loads the 12 monthly sample-output reference shards via `sample_output_io.load_sample_output`.

## 6. Locating Packaged Data (`importlib.resources` Required)

**NEVER use `Path(sp.__file__).parent` or any imported `<module>.__file__` in `test/`** to reach packaged `sample_data` or schema files. `scripts/lint/check_packaged_data_paths.py` **fails CI** on any `<module>.__file__` access under `test/`.

### Canonical Pattern: `importlib.resources.files("supy")` or `trv_supy_module`

Prefer the package's own `SUEWSSimulation.from_sample_data()` factory when you just need a configured simulation:
```python
import supy as sp

sim = sp.SUEWSSimulation.from_sample_data()
df_state_init = sim.state_init
df_forcing = sim.forcing.df
```

When a test genuinely needs packaged files from `supy/sample_data`, use `importlib.resources.files("supy") / "sample_data"` (or the shared handle `trv_supy_module` from `supy._env`) and honour the `Traversable` protocol:

```python
from importlib.resources import as_file, files
import yaml
import supy as sp
from supy._env import trv_supy_module

# Method 1: Read directly via Traversable protocol methods (.is_file(), .open(), .read_text())
sample_config = trv_supy_module / "sample_data" / "sample_config.yml"
# Equivalent: sample_config = files("supy") / "sample_data" / "sample_config.yml"
assert sample_config.is_file()  # Use .is_file(), NOT .exists()
with sample_config.open(encoding="utf-8") as f:
    config_data = yaml.safe_load(f)

# Method 2: Materialise the directory with as_file() when sibling files (forcing) are needed
with as_file(trv_supy_module / "sample_data") as path_sample_dir:
    sim = sp.SUEWSSimulation(path_sample_dir / "sample_config.yml")
```

**Key rules for `Traversable` handles** (see `.claude/rules/tests/patterns.md` "Locating packaged data"):
- Never call `.parent` or `.exists()` on a `Traversable`, and never pass a `Traversable` directly to `open()` or `str()` as a filesystem path; wrap with `as_file(...)` whenever a real `os.PathLike` is needed.
- Materialise the `sample_data` **directory** (not `sample_config.yml` alone) when calling `SUEWSSimulation(...)` or forcing loaders so sibling forcing files (`Kc_2012_data_60.txt`) exist alongside the YAML.

## 7. Coverage, Skipping, and Documentation Standards

- **Coverage targets**: >= 80% overall and on new code; 95-100% on critical validation/kernel paths.
- **Skipping tests**: Every `pytest.skip`, `@pytest.mark.skip`, `@pytest.mark.skipif`, and `pytest.importorskip` MUST provide a concrete `reason="..."` explaining what resource/platform is missing or linking a tracking issue (`#NNNN`). Never wrap test bodies in `try ... except Exception: pytest.skip(...)`.
- **Scientific docstrings**: Cite literature equations and state physical tolerance justifications in plain ASCII (for example `+/- 5.0 W m-2`):
  ```python
  def test_urban_canyon_radiation():
      """Validate canyon net radiation against Grimmond & Oke (1999) Eq. 3.2 (+/- 5.0 W m-2)."""
  ```
