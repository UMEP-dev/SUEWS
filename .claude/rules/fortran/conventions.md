---
paths:
  - src/suews/**/*.f9*
  - src/suews/**/*.F90
  - src/suews_bridge/c_api/**/*.f9*
---

# Fortran Conventions

Conventions for SUEWS Fortran source files and C-API facades. [decision: software maintainer, 2026-11-17]

---

## Naming Patterns

| Element | Pattern | Example |
|---------|---------|---------|
| File | `suews_<category>_<name>.f95` | `suews_phys_snow.f95` |
| Module | `module_<category>_<name>` | `module_phys_snow` |
| Type | `dts_<name>` | `dts_snow_state` |
| Subroutine/Function | snake_case | `calculate_snow_density` |
| Constant | UPPERCASE | `VON_KARMAN` |
| Variable | lowercase_underscores | `air_temperature` |

**Categories**: `ctrl`, `phys`, `type`, `util` [fact: git ls-files --error-unmatch 'src/suews/src/suews_type_*.f95']

---

## Critical Rules

1. **File naming**: `suews_<category>_<name>.f95`
2. **Module naming**: `module_<category>_<name>`
3. **IMPLICIT NONE**: Required in all modules
4. **Precision**: Always use `KIND(1D0)` or `REAL64`, never bare `REAL`

---

## Style Guidelines

- **Type naming**: `TYPE :: dts_<name>` (dts = derived type)
- **Constants**: `REAL(KIND(1D0)), PARAMETER :: UPPERCASE`
- **Variables**: `lowercase_with_underscores`
- **Unit documentation**: `! [K]`, `! [W m-2]`, `! [-]`

---

## Code Size (heuristics, not gates)

- **One module per file.** The `suews_<category>_<name>.f95` naming implies a
  single primary module per file; do not accumulate unrelated modules in one file.
- **Keep procedures focused.** Aim to keep a new subroutine/function to a single
  calculation, roughly a few hundred lines at most; extract helpers rather than
  growing one procedure. The legacy giants (e.g. the driver output packing) are
  migration debt, not a template.
- **Prefer derived types over long argument lists.** Bundle related state into a
  `dts_*` type (or `suews_type_*.f95` state/parameter type) and pass that,
  instead of adding more positional arguments; flag procedures with very many
  arguments for a derived-type refactor. [decision: software maintainer, 2026-11-17]
- A change that only stays small by editing an oversized procedure is a signal to
  split off a preparatory refactor first (see `.claude/rules/work-sizing.md`).

---

## Examples

```fortran
! BAD
MODULE Snow_Module           ! -> module_phys_snow
TYPE :: snowstate            ! -> dts_snow_state
SUBROUTINE CalculateSnow     ! -> calculate_snow
REAL :: temperature          ! -> REAL(KIND(1D0)) :: temperature  ! [K]

! GOOD
MODULE module_phys_snow
   IMPLICIT NONE

   TYPE :: dts_snow_state
      REAL(KIND(1D0)) :: temperature  ! [K]
      REAL(KIND(1D0)) :: density      ! [kg m-3]
   END TYPE

CONTAINS

   SUBROUTINE calculate_snow_density(state)
      TYPE(dts_snow_state), INTENT(INOUT) :: state
      ! Implementation
   END SUBROUTINE

END MODULE
```

---

## Debugging: Buffer Overrun, Output Packing, and Build Flags

When investigating "stack smashing detected", ABI mismatches, or bounds errors: [decision: software maintainer, 2026-11-17]

1. **Audit output packing and `ncolumnsDataOut*` widths**
   - `src/suews/src/suews_ctrl_type.f95::output_line` bundles all output group arrays sized by `ncolumnsDataOut*` in `src/suews/src/suews_ctrl_const.f95`, and `src/suews/src/suews_ctrl_driver.f95::validate_outputline_layout` checks every group's runtime size against those constants before stepping (raising fatal code `104` on mismatch). [fact: git grep -n "TYPE, PUBLIC :: output_line" src/suews/src/suews_ctrl_type.f95 && git grep -n "SUBROUTINE validate_outputline_layout" src/suews/src/suews_ctrl_driver.f95 && git grep -n "CALL validate_outputline_layout" src/suews/src/suews_ctrl_driver.f95]
   - Main SUEWS output packing in `src/suews/src/suews_ctrl_driver.f95::SUEWS_update_outputLine` packs sequentially via `push_scalar` / `push_vec` and verifies the final offset in `check_packed_size` / `raise_pack_overflow` (raising fatal code `104` if packed count disagrees with `ncolumnsDataOutSUEWS - 5`). [fact: git grep -n "SUBROUTINE check_packed_size" src/suews/src/suews_ctrl_driver.f95 && git grep -n "SUBROUTINE raise_pack_overflow" src/suews/src/suews_ctrl_driver.f95 && git grep -n "set_supy_error(104" src/suews/src/suews_ctrl_driver.f95]
   - Other group packers such as `src/suews/src/suews_ctrl_driver.f95::EHC_update_outputLine` and `src/suews/src/suews_phys_stebbs.f95::stebbsonlinecouple` must match their `ncolumnsDataOut*` constants in `src/suews/src/suews_ctrl_const.f95` and `OUTPUT_REGISTRY` (`test/native/test_output_layout_parity.py`, `test/unit/test_output_contract.py`, `test/tooling/test_output_contract_artefacts.py`). [fact: git ls-files --error-unmatch test/native/test_output_layout_parity.py test/unit/test_output_contract.py test/tooling/test_output_contract_artefacts.py]

2. **`git log` shows triggers, not root causes**
   - A pre-existing bug can be exposed by an unrelated change (e.g. stack layout shift from resizing an adjacent array).
   - Do not assume the regression is solely in the most recent commit; check code that predates the regression window.

3. **GCC version matters**
   - CI builds use GCC 14 (manylinux2014 image)
   - Users may have GCC 15 (Arch, Fedora 42) which has stricter stack protector defaults
   - A "works in CI but crashes locally" report often means a latent overrun that GCC 15 catches

4. **Compiler flags and `SUEWS_BUILD_PROFILE` (`FCFLAGS` is NOT forwarded through `make dev`)**
   - Kernel flags live in `src/suews/Makefile.gfortran` (invoked via `src/supy/run_make.py`) and C-API facade flags live in `src/suews_bridge/build.rs`, both controlled by `SUEWS_BUILD_PROFILE=release|checked`. [fact: git grep -n SUEWS_BUILD_PROFILE src/supy/run_make.py src/suews_bridge/build.rs]
   - Default `release` compiles the kernel with `-O3 -g -finit-real=zero` and C-API facades with `-O2 -finit-real=zero -finit-integer=0 -finit-logical=false` (preventing crashes from uninitialised derived-type descriptors under gfortran 14+). [fact: git grep -n "OPTFLAGS = -O3" src/suews/Makefile.gfortran && git grep -n "DEBUGFLAGS = -g -finit-real=zero" src/suews/Makefile.gfortran && git grep -n finit-logical=false src/suews_bridge/build.rs]
   - To enable `-O0 -fcheck=all` bounds/pointer/array-temp checks locally, run `SUEWS_BUILD_PROFILE=checked make dev` (or `make -C src/suews DEBUG=1` for the standalone kernel). [fact: git grep -n "DEBUG ?=" src/suews/Makefile && git grep -n "OPTFLAGS = -O0" src/suews/Makefile.gfortran]
   - Under `checked` the C-API facades keep `-O2` and add `-fcheck=all`; only the kernel drops to `-O0`. [fact: git grep -n '"-O2",' src/suews_bridge/build.rs && git grep -n 'gfortran_cmd.arg("-fcheck=all")' src/suews_bridge/build.rs]

---

## No Implicitly Saved Locals

The Rust bridge runs one grid per worker thread through the same compiled
procedures, so any static local is shared between grids.

- **Never initialise a local in its declaration** (`LOGICAL :: flag = .FALSE.`).
  The initialiser implies `SAVE`: the value persists between calls and every
  thread shares one copy. `-frecursive` does not change this.
- Constant -> `PARAMETER`. Per-call value -> declare bare, assign at the top of
  the executable part. Value that must persist -> model state (`SUEWS_STATE`).
- Before making a value `PARAMETER`, check the callee does not assign to the
  dummy it is passed to (dummies without `INTENT` can be written; a write to a
  `PARAMETER` actual is a bus error).
- `scripts/lint/check_saved_fortran_locals.py` enforces this in CI (gh#1741).

---

## No New Physical-Constant Literals

Physical constants and unit conversions belong in named `PARAMETER`s in
`suews_ctrl_const.f95`, not in literals. `scripts/lint/check_fortran_literals.py`
counts the literal kinds the kernel still writes inline (`273.15`/`273.16`,
Stefan-Boltzmann, pi, degree-radian factors and `pi/180`, 3600, 86400 and
`24*3600`, 1440, reference pressure, the `cp` and `Lv` values) per file, and CI
fails when any count differs from `scripts/lint/fortran_literals_baseline.json`.
`suews_ctrl_const.f95` is not counted: its literals are the definitions.

- **Count went up**: use the named constant (`C2K` for `273.15`); if none
  exists, add one at the literal's current value and precision.
- **Count went down**: lower the baseline in the same diff with
  `python scripts/lint/check_fortran_literals.py --write-baseline`.
- **Replacing a literal with a name** must keep its value and precision, so the output does not move: a bare `273.15` is a default-real literal, whereas `C2K` in `suews_ctrl_const.f95` is declared in double precision (`273.15D0`), so replacing a bare default-real literal with `C2K` changes precision [fact: git grep -n "C2K = " src/suews/src/suews_ctrl_const.f95].
  Changing a constant's value or precision goes in its own PR classified under `.claude/rules/physics-change-evidence.md` (`0-numerics:change` when only constant precision/representation changes within the numerical threshold, or `0-physics:change` otherwise). [decision: software maintainer, 2026-11-18]
- `--report` also lists the factor-1000, 0.001 and 1E6 literals, which are not
  gated because most of them are not unit conversions.

---

## Numerical Guarding

- Comparisons like `< 0.0D0` do not catch `NaN`.
- When validating floating-point inputs that must be finite or non-missing, check `IEEE_IS_NAN(...)` explicitly (import from intrinsic `ieee_arithmetic` as needed).
- Add the `NaN` branch to the same fatal-error path as the ordinary invalid values unless the algorithm has a clearly documented recovery path.

### Cancel a division that is multiplied back

Do not divide by `X` when `X` can be 0 and is also a factor of the numerator or of a later product.
Cancel `X` on paper and code the cancelled form. [decision: software maintainer, 2026-12-25; overturned if a cancelled form turns out less accurate than the division it replaces]
Otherwise the code divides by 0 where the physics does not: a run gave `NaN` (gh#240), stopped (gh#3257, cause in gh#3290), or finished with a wrong value and no message (gh#3291, gh#3292). [fact: for n in 240 3257 3290 3291 3292; do gh api repos/UMEP-dev/SUEWS/issues/$n --jq .body; done]
This applies to new and changed code; existing divisions that do no harm can stay until the calculation itself is changed. [decision: software maintainer, 2026-12-25]

- **Look past the single statement.** `X` may enter the numerator several lines earlier, or the quotient may be stored first (`sdp = S1/G_sm + S2`, later `G_sm*(smd - sdp)`). [procedure: Principle 1]
- **Keep a `MIN`, `MAX` or clip that stands between the two steps.** Moving `X` inside a `MIN` or `MAX` needs `X >= 0`. [procedure: Principle 1]
- **A paper may print the division.** Cite its equation in a comment and state the cancelled form there. [procedure: Principle 1]
- **A guard does not replace the cancellation.** `IF (X > 0) ... ELSE 0` is wrong wherever the cancelled form is not 0 at `X = 0` (gh#3292, where the choice of repair is a scientific question). [procedure: Principle 1]
- **A quotient that is itself needed stays**, for example an output per unit building area. Where the area is 0, assign a stated value. [procedure: Principle 1]
- **Where 0 is not a valid value**, raise a fatal error (`.claude/rules/fortran/error-reporting.md`) and do not invent a result. [procedure: Principle 1]
- **Where 0 is valid and the denominator does not cancel**, return the physical limit if it is finite, use a stated floor or cap if it is not (calm air, a heat flux of 0), and leave an absent surface out of a sum. A weight of 0 does not remove a `NaN`, because `0*NaN` is `NaN`. [procedure: Principle 1]
- **Test with the variable at 0**, whether it was cancelled or not; where 0 is not valid, test that the error is raised. [procedure: Principle 1]
- **Output can move.** Classify the change by `.claude/rules/physics-change-evidence.md`. [procedure: Principle 2]

---

## Legacy Patterns (Track for Migration)

When reviewing existing code, note these patterns for future migration:

- `*_Module` suffixes, CamelCase modules
- Multiple sub-modules per physics scheme
- Bare `REAL` without precision specification

Document in issue tracker when encountered.
