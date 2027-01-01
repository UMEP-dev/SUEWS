# SUEWS Fortran unit tests

Direct tests of SUEWS Fortran procedures, run without Python, the Rust bridge or a model configuration (gh#505).
They complement the pytest suite, which reaches the kernel only through a full simulation.

## Running

```bash
make test-fortran                  # from the repository root
make -C src/suews test-fortran     # same, from the kernel Makefile
make -C src/suews/test/unit run    # same, from this directory
make -C src/suews/test/unit clean  # remove build/fortran-unit-tests (also: make -C src/suews clean-test-fortran)
```

Only `gfortran` (7 or later, for `-finit-derived`) and `gcc` are needed; `make dev` is not required, and this target does not touch anything `make dev` builds.
Other compilers can be named with `FC=... CC=...` on the command line, provided they accept the flags below.
The compilers and flags in use are recorded in `build/fortran-unit-tests/config.stamp`; when they change, the next run rebuilds everything instead of reusing objects built with the old settings.

The run prints one `SUMMARY` line per suite and a final total, and exits non-zero when any assertion fails, any test program crashes or reports no `SUMMARY`, or the harness self-test does not fail in the expected way.

## How the build works

`Makefile` recompiles the kernel subset the tests use (constants, the state types, `module_ctrl_type`, the error modules, `module_util_meteo`, and the stability, LUMPS, DyOHM, OHM, RSL profile and STEBBS modules) into `build/fortran-unit-tests/` at the repository root, with its own module directory.
That directory is deliberately outside `src/suews/`: the library's `make -C src/suews clean` deletes every `*.o` and `*.mod` under `src/suews/`, and `make dev` clears the same objects when its build configuration changes, so test artefacts kept there could vanish mid-build.
`make dev` writes only `build/cpXY/`, and nothing is linked from `src/suews/src/*.o`, `mod/` or `lib/`, so neither build can change the other.
The top-level `make clean` removes the whole `build/` directory, harness included.
The kernel subset is listed in dependency order in `KERNEL_SRC`; a test that needs another module adds it there, after the modules it `USE`s.

Kernel and tests are compiled with the runtime checks and poisoning that make initialisation faults visible:

- `-O0 -g -fbacktrace -fcheck=all`: bounds, pointer, array-temporary and recursion checks with a backtrace.
- `-finit-real=snan -finit-integer=-999999`: uninitialised `REAL` and `INTEGER` variables start as signalling NaN and `-999999`.
- `-finit-derived`: the same poison reaches derived-type components that have no default initialiser.
  Without it, a state type whose `= 0.0D0` was removed would usually still read zero and the initialisation tests would pass vacuously; `test_state_init` checks a canary type first to prove the poison is active.

Test sources add `-Wall -Wextra`; the kernel subset keeps the warning set of the shipped build so existing kernel warnings do not bury the test output.
No floating-point traps are enabled, matching every shipped profile: NaN propagates and the assertions catch it.

## Suites

- `test_state_init.f95`: default initialisation of `HEAT_STATE`, `HYDRO_STATE`, `OHM_STATE`, `STEBBS_STATE` and `anthroEmis_STATE` under the poison flags, each field against its declared default (zero, or the `-999` missing-value sentinel where declared), plus repeated `ALLOCATE`/`DEALLOCATE` cycles (shapes, release, idempotent deallocation).
  Components without a default initialiser are reported as `[INFO] known gap` lines, not asserted.
- `test_atmmoiststab.f95`: `cal_AtmMoist` against its definitions and physical ranges (including saturation, sub-zero and low-pressure inputs), the stability functions at neutral, the unsupported-method error (code 107), and `cal_Stab` on the neutral (`H = 0` and `|H|` below `eps_fp`), unstable, stable, clipped and near-zero-wind branches, checked against Monin-Obukhov identities, plus the non-finite-input error (code 110).
- `test_lumps.f95`: `LUMPS_cal_QHQE` energy closure `QH + QE = Q* + QF - QS - Qm` across vegetation states and signs of `Q*`, the beta offset at zero available energy, vegetation bounds and monotonicity, absent vegetated surfaces (#2363), the snow path, and the later-iteration branch.
- `test_ohm.f95`: `OHM_QS_cal` and the `OHM_dqndt_cal` filter (cold start, an equilibrium preserved from the cold start, exponential convergence from a displaced state past the cold start at the 0.5 h timescale, ramp slope recovered at 60 s, 300 s and 3600 s timesteps).
- `test_dyohm.f95`: the timestep warning of `cal_tsfc_dyohm` (#2815): it fires exactly when some node of the explicit update gives its own previous temperature a negative weight, with node 2 bounded through the flux boundary, on the driver's grid (sample building: silent at 3499 s, warns at 3501 s) and on grids where node 3 or the last interior node binds; below the limit a perturbation never grows, far above it one grows, and the warning never changes the returned profile.
- `test_rslprof.f95`: the limits of `is_T2_implausible` (#3164): on the cold side a margin and the heat drawn by cold ground, which counts less in stronger wind, more room with a clear sky and dry air, never more than 20 degC, and 20 degC where the incoming longwave radiation is unknown; on the warm side 20 degC in any weather.
- `test_stebbs.f95`: `solve_outdoor_air` (#3230): the outdoor air temperatures it returns satisfy the storage, sensible heat and resistance equations at once, follow the previous `QH` alone without buildings, stay at the forcing temperature without resistance, and let `QH` settle at a feedback of 7 where a lagged air temperature diverges.
- `test_selftest_failures.f95`: asserts three false things on purpose (a false condition, a NaN compared with a huge tolerance, a NaN checked for finiteness).
  The runner requires it to exit non-zero with exactly three failures, so a framework change that lets a false or NaN assertion pass fails the run.

Expected values come from definitions and identities (ideal-gas density, `zL = zzd/L`, `u* T* = -H/(rho cp)`, energy closure, a filter's response to a ramp) or physical ranges, not from numbers copied out of a model run, so a passing test says the routine satisfies the property, not merely that its output has not moved.

## Adding a test

1. Create `test_<topic>.f95` here containing one `PROGRAM test_<topic>` that `USE`s `module_test_framework` and the kernel modules it needs.
2. Call `start_suite('<topic>')`, then `start_case('<what this case checks>')` before each group of assertions, and `finish_suite()` last; `finish_suite` sets the exit status.
3. Add `test_<topic>` to `TESTS` in `Makefile`, and any extra kernel module to `KERNEL_SRC`.
4. Run `make test-fortran`, then break the property under test once (edit the expected value or the kernel line) and confirm the run fails.

Assertions (`module_test_framework`):

- `check_true(cond, label)`, `check_false(cond, label)`
- `check_close(actual, expected, tol, label)`: absolute tolerance
- `check_close_rel(actual, expected, rtol, label)`: relative tolerance
- `check_finite(x, label)` for a scalar, 1-D or 2-D array; `check_nan(x, label)`
- `check_equal_int(actual, expected, label)`
- `check_all_equal(array, value, label)`: exact, for declared defaults
- `info(message)`: an observation that is printed but not counted

Every floating-point comparison is NaN-safe (`.NOT. (ABS(a - b) <= tol)`), so a NaN never passes.

Notes for writing tests:

- Declare a state object as a local of a test procedure when the poison must reach it (the initialisation tests); declare large fixtures such as `SUEWS_STATE` and `SUEWS_SITE` at program level and set every component the routine reads.
- Pass variables, not literals, to kernel procedures: some legacy routines assign to their dummy arguments, which faults when the actual argument is a constant.
- Call `reset_supy_error()` before a case that checks the fatal-error store, and again after a case that sets it.
- Fortran names are case-insensitive: a local `n_layer` shadows a host `N_LAYER`.

## Scope and conventions

These programs are test-only and never enter the SUEWS library, the Python extension or the Rust bridge.
The kernel's rule against `STOP` and writes to standard output (`.claude/rules/fortran/error-reporting.md`) exists because those kill or garble an embedding host; a standalone test program has no host and must report to stdout and set its exit status, so `finish_suite` is the one place that uses `ERROR STOP`.
For the same reason the framework keeps its pass and fail counters as module variables.

## Why a pure-Fortran harness rather than pFUnit

The issue suggested pFUnit.
pFUnit is the more capable framework (fixtures, parameterised tests, MPI support, JUnit XML output), but it is built with CMake, generates test drivers through a Python preprocessor (`.pf` files), and must be installed or vendored per compiler, so every developer and every CI image would need one more toolchain beside the Makefile, Meson and Cargo builds SUEWS already has.
The tests here need none of that: about two hundred lines of standard Fortran 2008 and a Makefile, which build anywhere `gfortran` does.
Migrating later stays cheap because the suites are plain procedures calling `check_*`; the choice is open for review.
