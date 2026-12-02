! Harness self-test: every assertion below is false on purpose.
!
! `make test-fortran` requires this program to exit non-zero and to report
! exactly SELFTEST_FAILURES (see Makefile) failures. If a change to the
! framework lets a false assertion or a NaN comparison pass, this count drops
! and the run fails.
PROGRAM test_selftest_failures
   USE, INTRINSIC :: ieee_arithmetic, ONLY: ieee_value, ieee_quiet_nan
   USE module_test_framework, ONLY: start_suite, start_case, finish_suite, &
                                    check_true, check_close, check_finite
   IMPLICIT NONE
   REAL(KIND(1D0)) :: nan_value

   nan_value = ieee_value(1.0D0, ieee_quiet_nan)

   CALL start_suite('selftest_failures')
   CALL start_case('deliberate failures')
   CALL check_true(.FALSE., 'a false condition must fail')
   CALL check_close(nan_value, 1.0D0, 1.0D300, 'a NaN must fail even with a huge tolerance')
   CALL check_finite(nan_value, 'a NaN is not finite')
   CALL finish_suite()
END PROGRAM test_selftest_failures
