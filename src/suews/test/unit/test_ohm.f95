! OHM helper tests (gh#505): the storage-heat equation and the Q* filter.
!
! OHM_QS_cal is Eq 4 of Grimmond et al. (1991), QS = a1 Q* + a2 dQ*/dt + a3.
! OHM_dqndt_cal low-pass filters Q* (0.5 h) and its tendency (1.0 h); the
! tests check the properties any such filter must have (cold start, an
! equilibrium preserved, exponential convergence to a constant input, a ramp's
! slope recovered at any timestep) rather than numbers copied from a model run.
PROGRAM test_ohm
   USE module_phys_ohm, ONLY: OHM_QS_cal, OHM_dqndt_cal
   USE module_test_framework
   IMPLICIT NONE

   CALL start_suite('ohm')
   CALL test_qs_linear_combination()
   CALL test_dqndt_cold_start()
   CALL test_dqndt_equilibrium_preserved()
   CALL test_dqndt_exponential_convergence()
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

   SUBROUTINE test_dqndt_equilibrium_preserved()
      ! Starting from the cold-start step (dt_since_start == dt), the filter is
      ! initialised at the input, so a constant Q* must stay exactly there.
      ! This does not exercise convergence: see the next case for that.
      REAL(KIND(1D0)) :: qn_av, dqndt, qn_av_next, dqndt_next
      INTEGER :: i_step
      INTEGER, PARAMETER :: DT = 300 ! [s]
      CALL start_case('OHM_dqndt_cal preserves the equilibrium a cold start sets for constant Q*')
      qn_av = 0.0D0
      dqndt = 0.0D0
      DO i_step = 1, 24*12
         CALL OHM_dqndt_cal(DT, i_step*DT, qn_av, 300.0D0, dqndt, qn_av_next, dqndt_next)
         qn_av = qn_av_next
         dqndt = dqndt_next
      END DO
      CALL check_close(qn_av, 300.0D0, 1.0D-9, 'filtered Q* equals constant input')
      CALL check_close(dqndt, 0.0D0, 1.0D-9, 'tendency vanishes')
   END SUBROUTINE test_dqndt_equilibrium_preserved

   SUBROUTINE test_dqndt_exponential_convergence()
      ! Beyond the cold start (dt_since_start > dt) and past the spin-up clamp
      ! of the 0.5 h timescale, the filtered Q* is displaced from a constant
      ! input. Its displacement must decay as exp(-t/TAU1): by EXP(-DT/TAU1)
      ! every step and to 1/e after TAU1, and the tendency must first follow
      ! the sign of the displacement, then vanish.
      REAL(KIND(1D0)), PARAMETER :: QN = 300.0D0 ! constant forcing [W m-2]
      REAL(KIND(1D0)), PARAMETER :: QN_AV_START = 0.0D0 ! displaced start [W m-2]
      REAL(KIND(1D0)), PARAMETER :: TAU1 = 1800.0D0 ! stage-1 timescale, 0.5 h [s]
      INTEGER, PARAMETER :: DT = 300 ! [s]
      INTEGER, PARAMETER :: T_START = 24*12*DT ! one day into the run [s]
      INTEGER, PARAMETER :: N_STEP = 2*24*12 ! two days of steps
      INTEGER, PARAMETER :: N_TAU1 = 6 ! steps in TAU1 (6*DT = TAU1)
      REAL(KIND(1D0)) :: qn_av, dqndt, qn_av_next, dqndt_next, ratio, max_ratio_err
      REAL(KIND(1D0)) :: dqndt_first
      INTEGER :: i_step
      CALL start_case('OHM_dqndt_cal converges exponentially from a displaced state')
      qn_av = QN_AV_START
      dqndt = 0.0D0
      dqndt_first = 0.0D0
      max_ratio_err = 0.0D0
      DO i_step = 1, N_STEP
         CALL OHM_dqndt_cal(DT, T_START + i_step*DT, qn_av, QN, dqndt, qn_av_next, dqndt_next)
         ! Measure the ratio over 4*TAU1, while the displacement (>= 300 e^-4,
         ! about 5.5 W m-2) keeps its round-off error far below the tolerance.
         IF (i_step <= 4*N_TAU1) THEN
            ratio = (qn_av_next - QN)/(qn_av - QN)
            max_ratio_err = MAX(max_ratio_err, ABS(ratio - EXP(-REAL(DT, KIND(1D0))/TAU1)))
         END IF
         IF (i_step == 1) dqndt_first = dqndt_next
         IF (i_step == N_TAU1) THEN
            CALL check_close_rel(qn_av_next - QN, (QN_AV_START - QN)*EXP(-1.0D0), 1.0D-12, &
                                 'displacement falls to 1/e after TAU1')
         END IF
         qn_av = qn_av_next
         dqndt = dqndt_next
      END DO
      CALL check_close(max_ratio_err, 0.0D0, 1.0D-12, 'displacement shrinks by exp(-dt/TAU1) each step')
      CALL check_true(dqndt_first > 0.0D0, 'tendency first follows the sign of QN - qn_av')
      CALL check_close(qn_av, QN, 1.0D-9, 'filtered Q* converges to the constant input')
      CALL check_close(dqndt, 0.0D0, 1.0D-9, 'tendency vanishes after convergence')
   END SUBROUTINE test_dqndt_exponential_convergence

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
