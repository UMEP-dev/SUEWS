# SUEWS PR Review Checklist

Detailed checklist for comprehensive PR review.

---

## Code Style Checklist

### Fortran (Critical)

- [ ] File naming: `suews_<category>_<name>.f95`
  - Categories: `ctrl`, `phys`, `type`, `util`
- [ ] Module naming: `module_<category>_<name>`
- [ ] `IMPLICIT NONE` present in all modules
- [ ] Type naming: `TYPE :: dts_<name>`
- [ ] Subroutine/function naming: `snake_case`
- [ ] Constants: `REAL(KIND(1D0)), PARAMETER :: UPPERCASE`
- [ ] Variables: `lowercase_with_underscores`
- [ ] Unit annotations: `! [K]`, `! [W m-2]`, `! [-]`
- [ ] Precision: `KIND(1D0)` or `REAL64`, never bare `REAL`
- [ ] No exact floating-point equality comparisons

### Python (Critical)

- [ ] Config separation: No config objects in low-level functions
- [ ] Deep copy: `copy.deepcopy()` for mutable state
- [ ] Variable prefixes:
  - `df_` for DataFrames
  - `dict_` for dictionaries
  - `list_` for lists
  - `ser_` for Series
  - `path_` for Paths
- [ ] Logging: `logger_supy` not `print()`
- [ ] Path handling: `pathlib.Path` not `os.path`
- [ ] Type hints: Complete for public functions
- [ ] Docstrings: NumPy style (not Google)
- [ ] British English spelling

### Exceptions

- CLI files (`cmd/`) may use `print()`
- Test files have relaxed requirements
- Version/SCM helper files excluded (`_version.py`, `_version_scm.py`)

### Specialist Review Agents

- [ ] `fortran-error-state-reviewer` dispatched (read-only) when `src/suews/**/*.f9*`
      or `src/suews_bridge/c_api/**/*.f9*` changed (no `STOP` / `WRITE(*,...)`,
      `set_supy_error` + `INTENT(OUT)` sentinels + `RETURN`, registered codes)
- [ ] `schema-migration-checker` dispatched (read-only) when `src/supy/data_model/`
      or `src/supy/sample_data/sample_config.yml` changed
- [ ] `docs-reviewer` dispatched (findings-only drift mode) when user-facing
      surfaces changed (`src/supy/data_model/`, physics options, output/forcing
      registries, `src/supy/util/converter/`, public API/CLI)

### Design and Placement (not just correctness)

- [ ] A new guard/special-case/optimisation lives in the function that owns the
      operation, not bolted onto one call site
- [ ] Grep the callers: if the diff patches one of several call sites, flag the
      unpatched ones (including the recommended OOP path)
- [ ] New code does not re-derive a value already carried by data/config/state
      (e.g. native freq via `.diff().median()` instead of `index.freq` / `tstep` /
      `pd.infer_freq`)
- [ ] "Output is identical" is not used to conclude "design is fine"
- [ ] Ref: `.claude/rules/code-design.md` -> "Fix Placement and Encapsulation"

### Rust bridge boundaries

- [ ] Apply `.claude/rules/rust/bridge-contract.md` to affected Python, Rust and
      Fortran boundary paths; record applicable BR IDs and revision-specific
      evidence using its audit format
- [ ] Distinguish current behaviour, required contract and unresolved follow-ups;
      a schema/length check or round trip does not establish kernel-field wiring

---

## Scientific Review Checklist

### Physics Validation

- [ ] Equations match literature/documentation
- [ ] Units are dimensionally consistent
- [ ] Boundary conditions handled correctly
- [ ] Conservation principles verified:
  - Energy: `Rn = QH + QE + QS + QF`
  - Water balance maintained
- [ ] Numerical stability considered
- [ ] Edge cases handled

### AI-Assisted Changes

- [ ] Physical reasoning verified (not just code correctness)
- [ ] Equations checked for subtle errors
- [ ] Consistency with SUEWS physics confirmed
- [ ] Human scientific review completed

---

## Testing Checklist

### Coverage Requirements

- [ ] New code: >=80% coverage
- [ ] Critical paths: 95-100% coverage
- [ ] Physics changes: Validation tests present

### Test Quality

- [ ] FIRST principles followed:
  - **F**ast - runs quickly
  - **I**ndependent - no test dependencies
  - **R**epeatable - deterministic results
  - **S**elf-validating - clear pass/fail
  - **T**imely - written with code
- [ ] AAA pattern used (Arrange-Act-Assert)
- [ ] Descriptive test names
- [ ] Validator tests: none multiplies rules, spellings and entry points by one
      another, a mistake made on purpose in the changed lines makes a test fail, and
      a new validator test file says why a row is not enough ("One rule, one row",
      `.claude/rules/tests/patterns.md`)
- [ ] Physics references documented in docstrings

### Scientific Testing

- [ ] Energy balance verification
- [ ] Water conservation checks
- [ ] Tolerance-based assertions (`np.allclose()`)
- [ ] Benchmark comparisons where applicable

---

## Documentation Checklist

### CHANGELOG

- [ ] Fragment `changes/<number>.<category>.md` present (PRs do not edit `CHANGELOG.md`; see `changes/README.md`) and `python scripts/suews/fold_changelog.py --check` passes
- [ ] Correct category used:
  - `[feature]` - New functionality
  - `[bugfix]` - Bug fixes (link issue)
  - `[change]` - User-facing changes
  - `[maintenance]` - Internal/dev tooling
  - `[doc]` - Documentation only
- [ ] Concise description of change
- [ ] Issue/PR linked where applicable

### PR Description (`.claude/rules/pr-description.md`)

- [ ] Leads with `## Why` (human problem and motivation, not patch mechanics)
- [ ] `## What changed` summarises design and user-facing/breaking/experimental impact plus `Out of scope / known limits`
- [ ] `## How to review` gives reading order, skip/skim guidance, and any open decision needed
- [ ] `## Verification` gives PR-specific checks (commit SHA, reported vs confirmed, no copy-pasted batch boilerplate)
- [ ] Conditional sections present when triggered (`## Scientific evidence` with commit provenance/figure hygiene, `## Numerical change`, `## Bridge contract`, `## Schema migration`, `## Stack`)
- [ ] Public-safe text (no internal tracker IDs, local paths, or private host names)

### User Documentation

- [ ] Updated if user-facing changes
- [ ] RST/Markdown syntax correct
- [ ] Cross-references working
- [ ] Images in correct location

### Schema version bump (trigger-specific)

If the PR changes `src/supy/data_model/configuration/version.py` so that
`CURRENT_SCHEMA_VERSION` takes a new value (or if `schema-migration-checker`
reports a bump is required), check each item below in addition to the general
"User Documentation" bullets above:

- [ ] `dev-ref/schema/schema_versioning.rst` -- version
      history list and any illustrative schema tags updated to match
      `SCHEMA_VERSIONS`
- [ ] `docs/source/inputs/transition_guide.rst` -- new entry under "YAML
      schema migrations" describing what users see change and the
      `suews convert` / `suews schema migrate` command to run
- [ ] `.github/releases/<release>.md` (ONLY when the bump rides a
      formal release PR, never on `.devN` bumps) -- migration chain noted in
      "Breaking Changes" (feeds GitHub Releases and `https://suews.io/releases/`)
- [ ] Handler added in `src/supy/util/converter/yaml_upgrade.py::_HANDLERS`
      from the previous schema to the new one (every dropped field carries a
      human-readable `reason`)
- [ ] `src/supy/sample_data/sample_config.yml` `schema_version` updated AND
      `test/fixtures/sample_short/sample_config_short.yml` regenerated via
      `python test/fixtures/sample_short/make_sample_short.py` (parity enforced
      whenever `sample_config.yml` changes)
- [ ] Release tag mapped in `_PACKAGE_TO_SCHEMA` (ONLY on a formal release tag,
      never `.devN` bumps)
- [ ] Vendored fixture present under `test/fixtures/release_configs/<tag>.yml`
      (ONLY for formal release tags, never `.devN` bumps)

This list mirrors `.claude/rules/python/schema-versioning.md` step 6
and is enforced by `.github/workflows/schema-version-audit.yml`. Flag
any schema bump PR that is silent on the docs -- the CI gate will
block it anyway, and surfacing it in review saves a round trip.

---

## Build Checklist

### Source Files

- [ ] New Fortran files added to `src/supy/meson.build` (`src_f95_all`) and
      `src/suews/Makefile`, with `src/suews/Makefile.deps` regenerated via
      `python scripts/suews/gen_fortran_deps.py` (also required after any new
      Fortran `USE` dependency)
- [ ] New Python/data files added to `src/supy/meson.build` (`py.install_sources`)
      and appropriate `__init__.py`

### CI Status

- [ ] All CI checks passing
- [ ] No regression in test coverage
- [ ] Documentation builds successfully

### CI gate remedies (when any check is not green)

- [ ] Required contexts queried from the branch ruleset, not assumed
- [ ] Each red check diagnosed from its job log, not from its name alone
- [ ] Each red check classified: author-fixable / maintainer-gated /
      re-trigger mechanics / infrastructure
- [ ] Each red check carries a concrete remedy in the draft, and a severity
      (red required or convention-blocking -> `[blocking]`)
- [ ] Any bypass label proposed (not applied), with the reason why the gate's
      rule exempts the diff
- [ ] For `knowledge-pack-audit`, the re-trigger advice is "push a commit or
      close/reopen", never `gh run rerun`
- [ ] No bypass proposed for a `0-physics:change` / `0-numerics:change` gate, and `0-numerics:change` not used for formulation or above-threshold changes
- [ ] Ref: `ci-gates.md`

---

## Refactoring Review

When a PR is a refactoring (no intended behavioural change), apply these additional checks:

### Behavioural Preservation

- [ ] Test suite has no new failures against the pre-refactoring baseline, and
      the pull request accounts for every test that is gone
      (`.claude/rules/autonomous-workflow.md`, "Gates", says when a test may go
      together with code)
- [ ] No change in public API signatures (function names, parameters, return types)
- [ ] No change in output values for identical inputs (compare numerical results)
- [ ] No new dependencies introduced
- [ ] No change in error handling behaviour (same exceptions for same invalid inputs)

### Structural Assessment

- [ ] File renames tracked correctly (git detects as rename, not delete+create)
- [ ] Import paths updated consistently across codebase
- [ ] If files renamed: `meson.build` updated, documentation cross-references updated
- [ ] No dead code left behind (unused imports, unreachable branches)

### Red Flags

Flag for closer review if ANY of:
- Tests removed without the pull request saying what still protects the
  behaviour, or validator tests added that repeat a case another test already has
- Numerical output differs even slightly (may indicate unintended logic change)
- New `# TODO` or `# FIXME` comments introduced
- Functions moved between modules (may break external imports)

---

## Merge Criteria

PR can be merged when ALL of:

- [ ] CI tests pass
- [ ] Code review approved
- [ ] Scientific review approved (if physics changes)
- [ ] Documentation updated
- [ ] CHANGELOG fragment present in `changes/`
- [ ] No blocking issues

---

## Module Reviewer Mapping

Use `MAINTAINERS.md` as the operational source for suggested
scientific reviewers in the audit summary. Use `dev-ref/REVIEW_PROCESS.md` for
manual code-governance maintainer suggestions.
