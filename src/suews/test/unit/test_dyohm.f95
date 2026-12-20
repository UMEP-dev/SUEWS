! DyOHM conductive-profile tests (gh#2815): the timestep warning of
! cal_tsfc_dyohm.
!
! cal_tsfc_dyohm advances an explicit finite-difference profile. Node 1 is not
! integrated: it is set from node 2 and the prescribed flux at the end of
! every step, so in the update of node 2 the upper gradient is that flux.
! The warning must fire exactly when some node gives its own previous
! temperature a negative weight: 2*alpha*dt > dz_tot*dz_down at node 2 and
! 2*alpha*dt > dz_up*dz_down at deeper interior nodes. The cases check that
! threshold on the driver's grid and on grids where a deeper node binds, that
! below it a perturbation cannot grow, that far above it one does, and that the
! warning never changes the returned profile.
PROGRAM test_dyohm
   USE module_ctrl_type, ONLY: error_state
   USE module_phys_dyohm, ONLY: cal_tsfc_dyohm
   USE module_test_framework
   IMPLICIT NONE

   INTEGER, PARAMETER :: NZ = 5
   ! Node depths used by suews_update_tsurf_dyohm [m]
   REAL(KIND(1D0)), PARAMETER :: Z_DRIVER(NZ) = (/0.0D0, 0.03D0, 0.1D0, 1.5D0, 3.0D0/)
   ! Sample building layer: k = 1.2 W m-1 K-1, rho_cp = 1.2e6 J m-3 K-1,
   ! so alpha = 1e-6 m2 s-1 and node 2 limits dt to 0.1*0.07/(2*alpha) = 3500 s
   REAL(KIND(1D0)), PARAMETER :: K_BLDG = 1.2D0
   REAL(KIND(1D0)), PARAMETER :: C_BLDG = 1.2D6

   CALL start_suite('dyohm')
   CALL test_sample_building_threshold()
   CALL test_tightest_interior_node_binds()
   CALL test_no_growth_below_threshold()
   CALL test_growth_far_above_threshold()
   CALL test_warning_leaves_profile_unchanged()
   CALL finish_suite()

CONTAINS

   INTEGER FUNCTION n_warnings(z, k, c, dt)
      ! Number of reports one call makes into a fresh log
      REAL(KIND(1D0)), INTENT(IN) :: z(NZ), k, c
      INTEGER, INTENT(IN) :: dt
      TYPE(error_state) :: log
      REAL(KIND(1D0)) :: temp_in(NZ), temp_out(NZ), qs, t_bottom
      temp_in = 10.0D0
      qs = 0.0D0
      t_bottom = 10.0D0
      temp_out = cal_tsfc_dyohm(temp_in, qs, k, c, z, NZ, t_bottom, dt, log)
      n_warnings = log%n_total
   END FUNCTION n_warnings

   SUBROUTINE test_sample_building_threshold()
      REAL(KIND(1D0)) :: z(NZ), k, c
      CALL start_case('sample building: no warning up to 3499 s, warning at 3501 s')
      z = Z_DRIVER
      k = K_BLDG
      c = C_BLDG
      CALL check_equal_int(n_warnings(z, k, c, 300), 0, '300 s')
      CALL check_equal_int(n_warnings(z, k, c, 600), 0, '600 s')
      ! 1050 s is the limit if node 1 were integrated; 1200 s lies above it
      CALL check_equal_int(n_warnings(z, k, c, 1200), 0, '1200 s')
      CALL check_equal_int(n_warnings(z, k, c, 1800), 0, '1800 s')
      CALL check_equal_int(n_warnings(z, k, c, 3499), 0, '3499 s')
      CALL check_equal_int(n_warnings(z, k, c, 3501), 1, '3501 s')
   END SUBROUTINE test_sample_building_threshold

   SUBROUTINE test_tightest_interior_node_binds()
      ! Node 3 has the smallest spacing product here: 0.1*0.05 = 0.005 m2,
      ! against 0.6*0.1 at node 2 and 0.05*2.35 at node 4, so with
      ! alpha = 1e-6 m2 s-1 the limit is 2500 s
      REAL(KIND(1D0)) :: z(NZ), k, c
      CALL start_case('the tightest interior node sets the limit')
      z = (/0.0D0, 0.5D0, 0.6D0, 0.65D0, 3.0D0/)
      k = K_BLDG
      c = C_BLDG
      CALL check_equal_int(n_warnings(z, k, c, 2499), 0, '2499 s, node 3 binds')
      CALL check_equal_int(n_warnings(z, k, c, 2501), 1, '2501 s, node 3 binds')
      ! The last interior node binds here: 0.05*0.05 = 0.0025 m2 at node 4,
      ! against 0.6*0.1 at node 2 and 0.1*0.05 at node 3, so the limit is 1250 s
      z = (/0.0D0, 0.5D0, 0.6D0, 0.65D0, 0.7D0/)
      CALL check_equal_int(n_warnings(z, k, c, 1249), 0, '1249 s, node nz-1 binds')
      CALL check_equal_int(n_warnings(z, k, c, 1251), 1, '1251 s, node nz-1 binds')
   END SUBROUTINE test_tightest_interior_node_binds

   SUBROUTINE march(dt, n_step, max_dev, n_warn)
      ! March an alternating perturbation about a zero equilibrium (zero flux,
      ! zero deep temperature) and record max |T| over the integrated nodes
      INTEGER, INTENT(IN) :: dt, n_step
      REAL(KIND(1D0)), INTENT(OUT) :: max_dev(0:n_step)
      INTEGER, INTENT(OUT) :: n_warn
      TYPE(error_state) :: log
      REAL(KIND(1D0)) :: temp(NZ), z(NZ), k, c, qs, t_bottom
      INTEGER :: i_step
      z = Z_DRIVER
      k = K_BLDG
      c = C_BLDG
      qs = 0.0D0
      t_bottom = 0.0D0
      ! Node 1 consistent with zero flux, as after any completed step
      temp = (/1.0D0, 1.0D0, -1.0D0, 1.0D0, 0.0D0/)
      max_dev(0) = MAXVAL(ABS(temp(2:NZ - 1)))
      DO i_step = 1, n_step
         temp = cal_tsfc_dyohm(temp, qs, k, c, z, NZ, t_bottom, dt, log)
         max_dev(i_step) = MAXVAL(ABS(temp(2:NZ - 1)))
      END DO
      n_warn = log%n_total
   END SUBROUTINE march

   SUBROUTINE test_no_growth_below_threshold()
      INTEGER, PARAMETER :: N_STEP = 50
      REAL(KIND(1D0)) :: max_dev(0:N_STEP)
      INTEGER :: n_warn
      CALL start_case('just below the limit a perturbation never grows')
      CALL march(3499, N_STEP, max_dev, n_warn)
      CALL check_equal_int(n_warn, 0, 'no warning at 3499 s')
      CALL check_finite(max_dev, 'deviations finite')
      CALL check_true(ALL(max_dev(1:N_STEP) <= max_dev(0:N_STEP - 1) + 1.0D-12), &
                      'max |T| non-increasing every step')
      CALL check_true(max_dev(N_STEP) < max_dev(0), 'perturbation decays')
   END SUBROUTINE test_no_growth_below_threshold

   SUBROUTINE test_growth_far_above_threshold()
      ! At 10000 s the explicit update is unstable for the sample building
      ! (its spectral radius exceeds one above about 6550 s)
      INTEGER, PARAMETER :: N_STEP = 10
      REAL(KIND(1D0)) :: max_dev(0:N_STEP)
      INTEGER :: n_warn
      CALL start_case('far above the limit a perturbation grows and every step warns')
      CALL march(10000, N_STEP, max_dev, n_warn)
      CALL check_equal_int(n_warn, N_STEP, 'one warning per step')
      CALL check_true(max_dev(N_STEP) > 100.0D0*max_dev(0), 'perturbation grows by more than 100x')
   END SUBROUTINE test_growth_far_above_threshold

   SUBROUTINE test_warning_leaves_profile_unchanged()
      TYPE(error_state) :: log
      REAL(KIND(1D0)) :: temp_in(NZ), with_log(NZ), without_log(NZ), z(NZ), k, c, qs, t_bottom
      INTEGER :: dt
      CALL start_case('the warning does not change the returned profile')
      z = Z_DRIVER
      k = K_BLDG
      c = C_BLDG
      qs = 85.0D0
      t_bottom = 12.0D0
      temp_in = (/21.0D0, 19.0D0, 17.5D0, 14.0D0, 12.0D0/)
      dt = 3501
      with_log = cal_tsfc_dyohm(temp_in, qs, k, c, z, NZ, t_bottom, dt, log)
      without_log = cal_tsfc_dyohm(temp_in, qs, k, c, z, NZ, t_bottom, dt)
      CALL check_equal_int(log%n_total, 1, 'warning raised')
      ! ABS(...) <= 0 rather than ==, as in check_all_equal_1d, to keep -Wcompare-reals quiet
      CALL check_true(ALL(ABS(with_log - without_log) <= 0.0D0), 'profile identical with and without a log')
   END SUBROUTINE test_warning_leaves_profile_unchanged

END PROGRAM test_dyohm
