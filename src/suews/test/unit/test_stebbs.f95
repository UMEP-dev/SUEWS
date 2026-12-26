! Outdoor air temperature solved together with the STEBBS storage heat flux (gh#3230).
!
! solve_outdoor_air returns the air temperatures at building height and half
! building height. The cases below put them back into the three equations they
! must satisfy, and follow the timestep-to-timestep recursion of a building in
! air that exchanges little heat, where a lagged air temperature diverges.
PROGRAM test_stebbs
   USE module_phys_stebbs_func, ONLY: solve_outdoor_air
   USE module_test_framework
   IMPLICIT NONE

   REAL(KIND(1D0)), PARAMETER :: TREF = 288.15D0 ! [K]

   CALL start_suite('stebbs')
   CALL test_satisfies_the_energy_balance()
   CALL test_no_feedback_without_buildings()
   CALL test_no_departure_without_resistance()
   CALL test_settles_where_the_lagged_form_diverges()
   CALL finish_suite()

CONTAINS

   SUBROUTINE test_satisfies_the_energy_balance()
      REAL(KIND(1D0)), PARAMETER :: R_BH = 0.05D0, R_HBH = 0.08D0, QH_PREV = 120.0D0, QS_PREV = 30.0D0
      REAL(KIND(1D0)), PARAMETER :: FRAC = 0.8D0, K_BH = 9.0D0, K_HBH = 25.0D0, QS_REF = -65.0D0
      REAL(KIND(1D0)) :: t_bh, t_hbh, qs, qh
      CALL start_case('the air temperatures, QS and QH satisfy the three equations at once')
      CALL solve_outdoor_air(TREF, R_BH, R_HBH, QH_PREV, QS_PREV, FRAC, K_BH, K_HBH, QS_REF, t_bh, t_hbh)
      qs = QS_REF + K_BH*(t_bh - TREF) + K_HBH*(t_hbh - TREF)
      qh = QH_PREV - FRAC*(qs - QS_PREV)
      CALL check_close(t_bh, TREF + R_BH*qh, 1.0D-10, 'building height')
      CALL check_close(t_hbh, TREF + R_HBH*qh, 1.0D-10, 'half building height')
      CALL check_true(t_hbh > t_bh .AND. t_bh > TREF, 'air is warmer where the resistance is larger')
   END SUBROUTINE test_satisfies_the_energy_balance

   SUBROUTINE test_no_feedback_without_buildings()
      REAL(KIND(1D0)) :: t_bh, t_hbh
      CALL start_case('without buildings the air follows the previous QH alone')
      CALL solve_outdoor_air(TREF, 0.05D0, 0.08D0, 120.0D0, 30.0D0, 0.0D0, 9.0D0, 25.0D0, -65.0D0, t_bh, t_hbh)
      CALL check_close(t_bh, TREF + 6.0D0, 1.0D-10, 'building height')
      CALL check_close(t_hbh, TREF + 9.6D0, 1.0D-10, 'half building height')
   END SUBROUTINE test_no_feedback_without_buildings

   SUBROUTINE test_no_departure_without_resistance()
      REAL(KIND(1D0)) :: t_bh, t_hbh
      CALL start_case('without resistance the air stays at forcing temperature')
      CALL solve_outdoor_air(TREF, 0.0D0, 0.0D0, 120.0D0, 30.0D0, 0.8D0, 9.0D0, 25.0D0, -65.0D0, t_bh, t_hbh)
      CALL check_close(t_bh, TREF, 1.0D-10, 'building height')
      CALL check_close(t_hbh, TREF, 1.0D-10, 'half building height')
   END SUBROUTINE test_no_departure_without_resistance

   SUBROUTINE test_settles_where_the_lagged_form_diverges()
      ! Steady available energy and a gain of 0.9*40*0.2 = 7.2, as on a dense
      ! site in near calm: a lagged air temperature multiplies any departure by
      ! -7.2 each timestep.
      REAL(KIND(1D0)), PARAMETER :: FRAC = 0.9D0, K = 40.0D0, R = 0.2D0, AVAILABLE = 100.0D0, QS_REF = 20.0D0
      REAL(KIND(1D0)) :: qh, qs, qh_lag, qh_balance, t_bh, t_hbh
      INTEGER :: i
      CALL start_case('QH settles at a gain of 7, where a lagged air temperature diverges')
      qh_balance = (AVAILABLE - FRAC*QS_REF)/(1.0D0 + FRAC*K*R)
      qh = qh_balance + 1.0D0
      qs = (AVAILABLE - qh)/FRAC
      qh_lag = qh
      DO i = 1, 10
         CALL solve_outdoor_air(TREF, R, R, qh, qs, FRAC, 0.0D0, K, QS_REF, t_bh, t_hbh)
         qs = QS_REF + K*(t_hbh - TREF)
         qh = AVAILABLE - FRAC*qs
         qh_lag = AVAILABLE - FRAC*(QS_REF + K*R*qh_lag)
      END DO
      CALL check_close(qh, qh_balance, 1.0D-8, 'solved together: at the balance')
      CALL check_true(ABS(qh_lag - qh_balance) > 1.0D6, 'lagged: far from the balance')
   END SUBROUTINE test_settles_where_the_lagged_form_diverges

END PROGRAM test_stebbs
