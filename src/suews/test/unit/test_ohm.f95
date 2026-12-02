! OHM helper tests (gh#505): the storage-heat equation and the Q* filter.
!
! OHM_QS_cal is Eq 4 of Grimmond et al. (1991), QS = a1 Q* + a2 dQ*/dt + a3.
! OHM_dqndt_cal low-pass filters Q* (0.5 h) and its tendency (1.0 h); the
! tests check the properties any such filter must have (cold start, steady
! state, a ramp's slope recovered at any timestep) rather than numbers copied
! from a model run.
PROGRAM test_ohm
   USE module_phys_ohm, ONLY: OHM_QS_cal, OHM_dqndt_cal
   USE module_test_framework
   IMPLICIT NONE

   CALL start_suite('ohm')
   CALL test_qs_linear_combination()
   CALL test_dqndt_cold_start()
   CALL test_dqndt_steady_state()
   CALL test_dqndt_ramp_slope()
   CALL finish_suite()

CONTAINS

   SUBROUTINE test_qs_linear_combination()
      REAL(KIND(1D0)) :: qs
      CALL start_case('OHM_QS_cal is a1*Q* + a2*dQ*/dt + a3')
      CALL OHM_QS_cal(400.0D0, 50.0D0, 0.3D0, 0.25D0, -30.0D0, qs)
      CALL check_close(qs, 0.3D0*400.0D0 + 0.25D0*50.0D0 - 30.0D0, 1.0D-12, 'daytime example')
      CALL OHM_QS_cal(0.0D0, 0.0D0, 0.7D0, 0.4D0, -25.0D0, qs)
      CALL check_close(qs, -25.0D0, 1.0D-12, 'zero forcing returns a3')
      CALL OHM_QS_cal(-80.0D0, -20.0D0, 0.0D0, 0.0D0, 0.0D0, qs)
      CALL check_close(qs, 0.0D0, 1.0D-12, 'zero coefficients return zero')
   END SUBROUTINE test_qs_linear_combination

   SUBROUTINE test_dqndt_cold_start()
      REAL(KIND(1D0)) :: qn_av, dqndt
      CALL start_case('OHM_dqndt_cal cold start')
      ! The previous-state arguments are garbage on the first step and must be ignored.
      CALL OHM_dqndt_cal(300, 300, 1.0D6, 250.0D0, -1.0D6, qn_av, dqndt)
      CALL check_close(qn_av, 250.0D0, 1.0D-12, 'filtered Q* starts at the current Q*')
      CALL check_close(dqndt, 0.0D0, 1.0D-12, 'tendency starts at zero')
   END SUBROUTINE test_dqndt_cold_start

   SUBROUTINE test_dqndt_steady_state()
      REAL(KIND(1D0)) :: qn_av, dqndt, qn_av_next, dqndt_next
      INTEGER :: i_step
      INTEGER, PARAMETER :: DT = 300 ! [s]
      CALL start_case('OHM_dqndt_cal constant Q* converges to Q* with zero tendency')
      qn_av = 0.0D0
      dqndt = 0.0D0
      DO i_step = 1, 24*12
         CALL OHM_dqndt_cal(DT, i_step*DT, qn_av, 300.0D0, dqndt, qn_av_next, dqndt_next)
         qn_av = qn_av_next
         dqndt = dqndt_next
      END DO
      CALL check_close(qn_av, 300.0D0, 1.0D-9, 'filtered Q* equals constant input')
      CALL check_close(dqndt, 0.0D0, 1.0D-9, 'tendency vanishes')
   END SUBROUTINE test_dqndt_steady_state

   SUBROUTINE test_dqndt_ramp_slope()
      ! Q* rising linearly at RATE [W m-2 h-1]: after the filter spin-up the
      ! tendency must recover RATE, independently of the model timestep.
      REAL(KIND(1D0)), PARAMETER :: RATE = 60.0D0 ! [W m-2 h-1]
      INTEGER, DIMENSION(3), PARAMETER :: DTS = [60, 300, 3600] ! [s]
      REAL(KIND(1D0)) :: qn_av, dqndt, qn_av_next, dqndt_next, qn, t_hr
      INTEGER :: i_dt, i_step, n_step
      CHARACTER(LEN=64) :: label
      CALL start_case('OHM_dqndt_cal recovers a linear ramp slope at any timestep')
      DO i_dt = 1, SIZE(DTS)
         n_step = 24*3600/DTS(i_dt)
         qn_av = 0.0D0
         dqndt = 0.0D0
         DO i_step = 1, n_step
            t_hr = REAL(i_step*DTS(i_dt), KIND(1D0))/3600.0D0
            qn = RATE*t_hr
            CALL OHM_dqndt_cal(DTS(i_dt), i_step*DTS(i_dt), qn_av, qn, dqndt, qn_av_next, dqndt_next)
            qn_av = qn_av_next
            dqndt = dqndt_next
         END DO
         WRITE (label, '(A,I0,A)') 'tendency equals ramp rate (dt=', DTS(i_dt), ' s)'
         CALL check_close_rel(dqndt, RATE, 1.0D-6, label)
         WRITE (label, '(A,I0,A)') 'filtered Q* lags input (dt=', DTS(i_dt), ' s)'
         CALL check_true(qn_av < qn .AND. qn_av > qn - RATE, label)
      END DO
   END SUBROUTINE test_dqndt_ramp_slope

END PROGRAM test_ohm
