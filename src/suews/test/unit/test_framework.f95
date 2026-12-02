! Minimal, dependency-free assertion harness for SUEWS Fortran unit tests.
!
! Each test executable is one PROGRAM that calls `start_suite`, any number of
! `check_*` assertions, and finally `finish_suite`. `finish_suite` prints a
! one-line summary and terminates with a non-zero exit status when any
! assertion failed or when no assertion ran at all, so `make test-fortran`
! can detect both a failing test and a test that silently checked nothing.
!
! Every floating-point comparison is NaN-safe: it is written as
! `.NOT. (ABS(a - b) <= tol)`, so a NaN on either side counts as a failure
! instead of slipping through an `ABS(a - b) > tol` test.
!
! This module is test-only. It is never linked into the SUEWS library, the
! Python extension or the Rust bridge, so the kernel's ban on STOP and on
! writing to standard output (.claude/rules/fortran/error-reporting.md) does
! not apply here: a standalone test program must report to stdout and must
! set its exit status.
MODULE module_test_framework
   USE, INTRINSIC :: iso_fortran_env, ONLY: OUTPUT_UNIT
   USE, INTRINSIC :: ieee_arithmetic, ONLY: ieee_is_finite, ieee_is_nan
   IMPLICIT NONE
   PRIVATE

   PUBLIC :: start_suite, finish_suite, start_case, info
   PUBLIC :: check_true, check_false, check_close, check_close_rel
   PUBLIC :: check_finite, check_nan, check_equal_int, check_all_equal

   INTERFACE check_finite
      MODULE PROCEDURE check_finite_scalar, check_finite_1d, check_finite_2d
   END INTERFACE check_finite

   INTERFACE check_all_equal
      MODULE PROCEDURE check_all_equal_1d, check_all_equal_2d
   END INTERFACE check_all_equal

   CHARACTER(LEN=64) :: suite_name = ''
   CHARACTER(LEN=96) :: case_name = ''
   INTEGER :: n_pass = 0
   INTEGER :: n_fail = 0

CONTAINS

   SUBROUTINE start_suite(name)
      CHARACTER(LEN=*), INTENT(IN) :: name
      suite_name = name
      case_name = ''
      n_pass = 0
      n_fail = 0
      WRITE (OUTPUT_UNIT, '(A)') '=== suite: '//TRIM(suite_name)
   END SUBROUTINE start_suite

   SUBROUTINE start_case(name)
      CHARACTER(LEN=*), INTENT(IN) :: name
      case_name = name
      WRITE (OUTPUT_UNIT, '(A)') '--- case: '//TRIM(case_name)
   END SUBROUTINE start_case

   SUBROUTINE info(message)
      ! Observation that is printed but not counted as an assertion.
      CHARACTER(LEN=*), INTENT(IN) :: message
      WRITE (OUTPUT_UNIT, '(A)') '    [INFO] '//TRIM(message)
   END SUBROUTINE info

   SUBROUTINE record(ok, label, detail)
      LOGICAL, INTENT(IN) :: ok
      CHARACTER(LEN=*), INTENT(IN) :: label
      CHARACTER(LEN=*), INTENT(IN) :: detail
      IF (ok) THEN
         n_pass = n_pass + 1
      ELSE
         n_fail = n_fail + 1
         WRITE (OUTPUT_UNIT, '(A)') '    [X] '//TRIM(case_name)//': '//TRIM(label)
         IF (LEN_TRIM(detail) > 0) WRITE (OUTPUT_UNIT, '(A)') '        '//TRIM(detail)
      END IF
   END SUBROUTINE record

   SUBROUTINE check_true(cond, label)
      LOGICAL, INTENT(IN) :: cond
      CHARACTER(LEN=*), INTENT(IN) :: label
      CALL record(cond, label, 'expected .TRUE.')
   END SUBROUTINE check_true

   SUBROUTINE check_false(cond, label)
      LOGICAL, INTENT(IN) :: cond
      CHARACTER(LEN=*), INTENT(IN) :: label
      CALL record(.NOT. cond, label, 'expected .FALSE.')
   END SUBROUTINE check_false

   SUBROUTINE check_close(actual, expected, tol, label)
      ! |actual - expected| <= tol (absolute tolerance); NaN fails.
      REAL(KIND(1D0)), INTENT(IN) :: actual, expected, tol
      CHARACTER(LEN=*), INTENT(IN) :: label
      CHARACTER(LEN=160) :: detail
      LOGICAL :: ok
      ok = ABS(actual - expected) <= tol
      detail = ''
      IF (.NOT. ok) WRITE (detail, '(A,ES23.15,A,ES23.15,A,ES10.3)') &
         'actual=', actual, ' expected=', expected, ' tol=', tol
      CALL record(ok, label, detail)
   END SUBROUTINE check_close

   SUBROUTINE check_close_rel(actual, expected, rtol, label)
      ! |actual - expected| <= rtol*|expected| (relative tolerance); NaN fails.
      REAL(KIND(1D0)), INTENT(IN) :: actual, expected, rtol
      CHARACTER(LEN=*), INTENT(IN) :: label
      CHARACTER(LEN=160) :: detail
      LOGICAL :: ok
      ok = ABS(actual - expected) <= rtol*ABS(expected)
      detail = ''
      IF (.NOT. ok) WRITE (detail, '(A,ES23.15,A,ES23.15,A,ES10.3)') &
         'actual=', actual, ' expected=', expected, ' rtol=', rtol
      CALL record(ok, label, detail)
   END SUBROUTINE check_close_rel

   SUBROUTINE check_finite_scalar(x, label)
      REAL(KIND(1D0)), INTENT(IN) :: x
      CHARACTER(LEN=*), INTENT(IN) :: label
      CHARACTER(LEN=80) :: detail
      detail = ''
      IF (.NOT. ieee_is_finite(x)) WRITE (detail, '(A,ES23.15)') 'value=', x
      CALL record(ieee_is_finite(x), label, detail)
   END SUBROUTINE check_finite_scalar

   SUBROUTINE check_finite_1d(x, label)
      REAL(KIND(1D0)), DIMENSION(:), INTENT(IN) :: x
      CHARACTER(LEN=*), INTENT(IN) :: label
      CHARACTER(LEN=80) :: detail
      INTEGER :: n_bad
      n_bad = COUNT(.NOT. ieee_is_finite(x))
      detail = ''
      IF (n_bad > 0) WRITE (detail, '(I0,A,I0,A)') n_bad, ' of ', SIZE(x), ' elements non-finite'
      CALL record(n_bad == 0, label, detail)
   END SUBROUTINE check_finite_1d

   SUBROUTINE check_finite_2d(x, label)
      REAL(KIND(1D0)), DIMENSION(:, :), INTENT(IN) :: x
      CHARACTER(LEN=*), INTENT(IN) :: label
      CALL check_finite_1d(RESHAPE(x, [SIZE(x)]), label)
   END SUBROUTINE check_finite_2d

   SUBROUTINE check_nan(x, label)
      REAL(KIND(1D0)), INTENT(IN) :: x
      CHARACTER(LEN=*), INTENT(IN) :: label
      CALL record(ieee_is_nan(x), label, 'expected NaN')
   END SUBROUTINE check_nan

   SUBROUTINE check_equal_int(actual, expected, label)
      INTEGER, INTENT(IN) :: actual, expected
      CHARACTER(LEN=*), INTENT(IN) :: label
      CHARACTER(LEN=80) :: detail
      detail = ''
      IF (actual /= expected) WRITE (detail, '(A,I0,A,I0)') 'actual=', actual, ' expected=', expected
      CALL record(actual == expected, label, detail)
   END SUBROUTINE check_equal_int

   SUBROUTINE check_all_equal_1d(x, expected, label)
      ! Every element equals `expected` exactly (default initialisers are
      ! exact literals, so exact comparison is intended); NaN fails.
      REAL(KIND(1D0)), DIMENSION(:), INTENT(IN) :: x
      REAL(KIND(1D0)), INTENT(IN) :: expected
      CHARACTER(LEN=*), INTENT(IN) :: label
      CHARACTER(LEN=80) :: detail
      INTEGER :: n_bad
      ! Written as a zero-tolerance difference rather than ==, which
      ! -Wcompare-reals flags; NaN still fails.
      n_bad = COUNT(.NOT. (ABS(x - expected) <= 0.0D0))
      detail = ''
      IF (n_bad > 0) WRITE (detail, '(I0,A,I0,A,ES12.4)') n_bad, ' of ', SIZE(x), &
         ' elements differ from ', expected
      CALL record(n_bad == 0, label, detail)
   END SUBROUTINE check_all_equal_1d

   SUBROUTINE check_all_equal_2d(x, expected, label)
      REAL(KIND(1D0)), DIMENSION(:, :), INTENT(IN) :: x
      REAL(KIND(1D0)), INTENT(IN) :: expected
      CHARACTER(LEN=*), INTENT(IN) :: label
      CALL check_all_equal_1d(RESHAPE(x, [SIZE(x)]), expected, label)
   END SUBROUTINE check_all_equal_2d

   SUBROUTINE finish_suite()
      ! The single place a test program sets its exit status.
      WRITE (OUTPUT_UNIT, '(A,A,A,I0,A,I0)') 'SUMMARY suite=', TRIM(suite_name), &
         ' passed=', n_pass, ' failed=', n_fail
      IF (n_pass + n_fail == 0) THEN
         WRITE (OUTPUT_UNIT, '(A)') '[X] '//TRIM(suite_name)//': no assertions ran'
         ERROR STOP 2
      END IF
      IF (n_fail > 0) ERROR STOP 1
   END SUBROUTINE finish_suite

END MODULE module_test_framework
