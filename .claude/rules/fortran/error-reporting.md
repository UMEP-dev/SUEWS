---
paths:
  - src/suews/**/*.f9*
  - src/suews/**/*.F90
  - src/suews_bridge/c_api/**/*.f9*
---

# Error Reporting in SUEWS Fortran

Rules for raising fatal errors and warnings from Fortran code inside SUEWS.

---

## Never use `WRITE(*,...)` + `STOP` to report errors

SUEWS runs embedded inside Python via SuPy and the Rust bridge. A plain `STOP`
terminates the entire host process, preventing SuPy from catching the failure
and presenting a clean exception. Likewise, `WRITE(*, ...)` to stdout bypasses
SuPy's logger -- users see garbled output on some platforms, and parallel runs
interleave messages illegibly. [fact: git ls-files --error-unmatch src/suews_bridge/c_api/driver.f95 src/supy/_run_rust.py]

`src/suews/src/suews_ctrl_error.f95::module_ctrl_error_state` was introduced in
GH#1035 precisely to avoid this. [fact: git grep -n "^MODULE module_ctrl_error_state" src/suews/src/suews_ctrl_error.f95] Its header states:

> Allows Python to detect Fortran errors without STOP terminating the
> process.

---

## Use `set_supy_error` for fatal validation errors

The canonical pattern when Fortran detects invalid input that must halt
the run:

```fortran
MODULE module_phys_foo
   USE module_ctrl_error_state, ONLY: set_supy_error

   IMPLICIT NONE

CONTAINS

   SUBROUTINE compute_bar(input, output)
      REAL(KIND(1D0)), INTENT(IN) :: input
      REAL(KIND(1D0)), INTENT(OUT) :: output

      ! Validate inputs at the top of the subroutine.
      IF (input <= 0.0D0) THEN
         CALL set_supy_error( &
            <code>, &
            'compute_bar: input must be positive')
         output = -999.0D0      ! safe default to avoid undefined OUT
         RETURN                 ! let the caller and driver surface the error
      END IF

      ! ... main body ...
   END SUBROUTINE

END MODULE
```

Key points:

- **`USE module_ctrl_error_state, ONLY: set_supy_error`** at the module
  header, not inside the subroutine.
- **Message prefix with the subroutine name** (`'compute_bar: ...'`) so
  the user can locate the offender from the Python traceback.
- **Assign `-999.0D0` (or a type-appropriate sentinel) to `INTENT(OUT)`
  arguments** before `RETURN` -- an unassigned intent-out is undefined
  behaviour under some compilers.
- **`RETURN`** -- do not continue. The driver checks `supy_error_flag()`
  between grids/timesteps and surfaces the error to Rust/Python. [fact: git grep -n "supy_error_flag()" src/suews/src/suews_ctrl_driver.f95]
- **Guard later work with `IF (supy_error_flag()) RETURN`** (a function call
  since GH#1736, not a variable). The fatal store is thread-local
  (`src/suews/src/suews_ctrl_error_tls.c`): each grid run on a Rayon worker sees
  only its own error, so never cache the flag in module-level or implicitly
  `SAVE`d variables. [fact: git ls-files --error-unmatch src/suews/src/suews_ctrl_error_tls.c]
- **Never** call `STOP`, `ERROR STOP`, `CALL abort`, or `WRITE(*,...)`.

Working examples:
- `src/suews/src/suews_phys_stebbs.f95::calculate_x1` (STEBBS thermal-parameter guard, code `102`) [fact: git grep -n "set_supy_error(102" src/suews/src/suews_phys_stebbs.f95]
- `src/suews/src/suews_phys_rslprof.f95::interp_z` (`interp_z` NaN/bounds guards, code `103`) [fact: git grep -n "set_supy_error(103" src/suews/src/suews_phys_rslprof.f95]
- `src/suews/src/suews_phys_lai.f95::update_gddlai` (observed-LAI guard, code `105`, GH#1296) [fact: git grep -n "subroutine update_gddlai" src/suews/src/suews_phys_lai.f95 && git grep -n "105, &" src/suews/src/suews_phys_lai.f95]

---

## Use `ErrorHint` for numbered messages with continuation semantics

When the error message already exists in the numbered registry (1-99) or
when the condition is non-fatal and the run should continue, use
`ErrorHint`:

```fortran
CALL ErrorHint(15, 'In compute_bar, input at lower bound', value, value2, notUsedI, modState)
```

- `modState` is OPTIONAL -- pass it where available (it enables the
  thread-safe per-grid warning channel introduced in GH#1042).
- Codes 1-99 map to hard-coded text in `src/suews/src/suews_ctrl_error.f95::ErrorHint`. [fact: git grep -n -i "SUBROUTINE ErrorHint" src/suews/src/suews_ctrl_error.f95]
  Add a new code only with an accompanying change in that file, and give it the
  next number after the highest code that is live or retired (see "Retire
  unused `ErrorHint` codes" below), never a lower unused number such as 5, 12
  or 16 [fact: git grep -n -E "errh == (5|12|16)\)" src/suews/src/suews_ctrl_error.f95 (no match)]. If no number below 100 is left, report a warning through
  `modState%errorstate%report` and a fatal error through a registered `100+`
  code instead. [decision: software maintainer, 2026-12-09]
- For non-fatal warnings without a numbered code, report through the
  per-grid state so the message survives the timestep and reaches the user
  (GH#1737):

  ```fortran
  CALL modState%errorstate%report( &
     message='compute_bar: input at lower bound, clamped', &
     location='compute_bar', is_fatal=.FALSE.)
  ```

  If the routine does not receive `modState`, add
  `TYPE(SUEWS_STATE), INTENT(INOUT), OPTIONAL :: modState` (or an OPTIONAL
  `TYPE(error_state)` argument for leaf helpers) and pass it from the caller,
  guarding the call with `IF (PRESENT(modState))`. The driver stamps each
  entry with the current timestep, and SuPy surfaces the log as
  `SUEWSSimulation.kernel_warnings`. Do not add a module-level warning
  buffer: it is shared between parallel grid workers.

---

## Retire unused `ErrorHint` codes

[decision: software maintainer, 2026-12-09] [procedure: Principle 1]
Recognised from the diff when a change removes the last uncommented `CALL ErrorHint(<code>, ...)` for a code, or removes a branch of `ErrorHint` (origin: #2640, which left codes 34 and 40 without callers; #2752, which found most of the 74 codes uncalled; BLUEWS removal, `dev-ref/BLUEWS_REACTIVATION.md`, which left codes 22-25).

- A code in 1-99 that no uncommented `CALL ErrorHint` in `src/suews` or `src/suews_bridge` passes is retired, in the change that removes its last call: its branch in `ErrorHint` is removed, and its number, message and severity (warning or fatal) are added to the retired-codes comment table inside `ErrorHint`. The full branch, including which values it printed, stays in git history.
- A retired number is never given a different message, so a code quoted in an old log or forum post keeps a single meaning. Restoring the module that raised it may restore the code with its recorded message and severity; its row then leaves the table.
- A change that retires a code states in its PR how the caller scan was run (every numeric first argument of an uncommented `CALL ErrorHint`, matched case-insensitively and anywhere on a line, with continued lines joined and comment lines dropped) and that no call passes the code as a variable.
- A branch whose code still has an uncommented call is never removed: the call would then get the fatal `'unknown problem'` text.
- Callers outside this repository (for example a WRF coupling, which builds with `wrf` defined) are not scanned. One that passes a retired code gets the `'unknown problem'` text, which is fatal even where the code used to be a warning [fact: git grep -n "text1 = 'unknown problem'" src/suews/src/suews_ctrl_error.f95 && git grep -n "flag_continue_on_error = .FALSE." src/suews/src/suews_ctrl_error.f95], so a retiring PR lists this under its known limits.
- Fatal codes `100+` (`set_supy_error`) are not covered here; their registry is the header described in "Register new error codes".

---

## Register new error codes

`src/suews/src/suews_ctrl_error.f95` (`Error Codes (GH#1035):` header comment
block) is the single authoritative registry for fatal codes `100+` (do not duplicate the code table
elsewhere). [fact: git grep -n "Error Codes (GH#1035):" src/suews/src/suews_ctrl_error.f95] When
introducing a new fatal error site:

1. Read the `Error Codes (GH#1035):` header in `src/suews/src/suews_ctrl_error.f95`
   and pick the next unallocated integer after the highest registered code. [decision: software maintainer, 2026-11-17]
2. Add a one-line entry to that header block describing the subsystem and scope. [decision: software maintainer, 2026-11-17]
3. Reference the GitHub issue number so the history stays traceable. [decision: software maintainer, 2026-11-17]

---

## Why this matters

- `STOP` inside an embedded Fortran call kills Python -- users see
  `Abort trap: 6` or similar, with no stack, no test report, and no way
  to continue batch runs.
- `WRITE(*,...)` is not captured by pytest under some configurations,
  and is interleaved unpredictably in parallel runs.
- Fatal errors and per-grid warnings cross the C-ABI boundary
  (`src/suews/src/suews_ctrl_error_tls.c` and `src/suews_bridge/c_api/driver.f95`)
  into the Rust PyO3 bridge (`src/suews_bridge/src/sim.rs`), where a fatal error
  becomes `BridgeError::SimulationError` (`src/suews_bridge/src/error.rs`) and
  then a clean Python `RuntimeError` (`src/suews_bridge/src/lib.rs`), and
  warnings become `kernel_warnings` entries in SuPy. [fact: git ls-files --error-unmatch src/suews/src/suews_ctrl_error_tls.c src/suews_bridge/c_api/driver.f95 && git grep -n "subroutine pack_kernel_warnings" src/suews_bridge/c_api/driver.f95 && git grep -n "SimulationError {" src/suews_bridge/src/error.rs src/suews_bridge/src/sim.rs && git grep -n "PyRuntimeError::new_err(err.to_string())" src/suews_bridge/src/lib.rs && git grep -n kernel_warnings src/supy/_run_rust.py]

When in doubt: **validate at the top, set the error state, assign safe
defaults, and `RETURN`.** The driver handles the rest.
