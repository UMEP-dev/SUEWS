! LUMPS turbulent-flux tests (gh#505).
!
! LUMPS_cal_QHQE partitions the available energy A = Q* + QF - QS - Qm into
! QH and QE (Grimmond and Oke 2002, Eqs 3-4). The beta offset enters QH with
! a minus sign and QE with a plus sign, so QH + QE = A exactly for any
! vegetation state: with Qm = 0 and QF = 0 this is the closure
! Q* = QH + QE + QS. Zero available energy therefore gives QH = -beta and
! QE = +beta, not zero.
!
! LUMPS only computes on the first outer iteration (flagState%i_iter == 1);
! later iterations copy the SUEWS QH into QH_init. Each case sets i_iter
! explicitly so no assertion can pass on the copy branch by accident.
PROGRAM test_lumps
   USE module_ctrl_type, ONLY: SUEWS_CLOCK, SUEWS_CONFIG, SUEWS_FORCING, SUEWS_SITE, SUEWS_STATE
   USE module_phys_lumps, ONLY: LUMPS_cal_QHQE
   USE module_phys_atmmoiststab, ONLY: cal_AtmMoist
   USE module_ctrl_error_state, ONLY: reset_supy_error, supy_error_flag
   USE module_test_framework
   IMPLICIT NONE

   ! Fixtures are program-level (static) because SUEWS_STATE and SUEWS_SITE
   ! are large; every component LUMPS reads is set in `setup`.
   TYPE(SUEWS_CLOCK) :: clock
   TYPE(SUEWS_CONFIG) :: config
   TYPE(SUEWS_FORCING) :: forcing
   TYPE(SUEWS_SITE) :: site
   TYPE(SUEWS_STATE) :: state

   REAL(KIND(1D0)), PARAMETER :: LAI_MAX = 5.0D0 ! [m2 m-2]

   CALL start_suite('lumps')
   CALL reset_supy_error()
   CALL test_energy_closure()
   CALL test_zero_available_energy()
   CALL test_vegetation_bounds()
   CALL test_qe_increases_with_vegetation()
   CALL test_missing_vegetation_surfaces()
   CALL test_snow_melt_term()
   CALL test_later_iteration_copies_suews_qh()
   CALL check_false(supy_error_flag(), 'no fatal error raised by any LUMPS case')
   CALL finish_suite()

CONTAINS

   SUBROUTINE setup(veg_fraction, temp_c, qn, qf, qs)
      ! Urban site with vegetation fraction `veg_fraction` split evenly over
      ! the three vegetated surfaces, each at its maximum LAI, so the LUMPS
      ! phenology ratio is one and TempVeg equals `veg_fraction`.
      REAL(KIND(1D0)), INTENT(IN) :: veg_fraction, temp_c, qn, qf, qs
      REAL(KIND(1D0)) :: lv, lvs, es, ea, vpd_hpa, vpd_pa, dq, dens_dry, avcp, air_dens
      REAL(KIND(1D0)) :: f_veg, f_rest

      config%SnowUse = 0

      clock%tstep_real = 300.0D0
      clock%nsh_real = 12.0D0

      forcing%temp_c = temp_c
      forcing%pres = 1013.25D0
      forcing%rain = 0.0D0
      forcing%RH = 60.0D0

      site%lumps%veg_type = 0
      site%lumps%drain_rate = 0.25D0
      site%lumps%rain_max_res = 10.0D0
      site%lumps%rain_cover = 1.0D0
      f_veg = veg_fraction/3.0D0
      f_rest = (1.0D0 - veg_fraction)/4.0D0
      ! paved, bldgs, evetr, dectr, grass, bsoil, water
      site%sfr_surf = [f_rest, f_rest, f_veg, f_veg, f_veg, f_rest, f_rest]
      site%VegFraction = veg_fraction
      site%lc_evetr%lai%lai_max = LAI_MAX
      site%lc_dectr%lai%lai_max = LAI_MAX
      site%lc_grass%lai%lai_max = LAI_MAX

      state%flagState%i_iter = 1
      state%phenState%lai_id = LAI_MAX
      state%snowState%qm = 0.0D0
      state%heatState%qn = qn
      state%heatState%qf = qf
      state%heatState%qs = qs
      state%heatState%qh = 0.0D0

      CALL cal_AtmMoist(temp_c, forcing%pres, forcing%RH, 100.0D0, lv, lvs, es, ea, vpd_hpa, vpd_pa, &
                        dq, dens_dry, avcp, air_dens)
      state%atmState%av_cp = avcp
      state%atmState%lv_J_kg = lv
   END SUBROUTINE setup

   REAL(KIND(1D0)) FUNCTION available_energy()
      available_energy = state%heatState%qn + state%heatState%qf - state%heatState%qs - state%snowState%qm
   END FUNCTION available_energy

   SUBROUTINE test_energy_closure()
      REAL(KIND(1D0)), DIMENSION(4), PARAMETER :: VEG = [0.0D0, 0.3D0, 0.6D0, 0.95D0] ! [-]
      REAL(KIND(1D0)), DIMENSION(3), PARAMETER :: QN = [450.0D0, 120.0D0, -60.0D0] ! [W m-2]
      INTEGER :: i_veg, i_qn
      CHARACTER(LEN=80) :: label
      CALL start_case('QH + QE = Q* + QF - QS - Qm for every vegetation state')
      DO i_veg = 1, SIZE(VEG)
         DO i_qn = 1, SIZE(QN)
            CALL setup(VEG(i_veg), 20.0D0, QN(i_qn), 25.0D0, 0.3D0*QN(i_qn))
            CALL LUMPS_cal_QHQE(clock, config, forcing, site, state)
            WRITE (label, '(A,F4.2,A,F7.1)') 'closure, veg=', VEG(i_veg), ' Q*=', QN(i_qn)
            CALL check_close(state%heatState%QH_LUMPS + state%heatState%QE_LUMPS, available_energy(), &
                             1.0D-9, label)
            WRITE (label, '(A,F4.2,A,F7.1)') 'QH_init = QH_LUMPS, veg=', VEG(i_veg), ' Q*=', QN(i_qn)
            CALL check_close(state%heatState%qh_init, state%heatState%QH_LUMPS, 0.0D0, label)
         END DO
      END DO
      ! Q* = QH + QE + QS when QF = Qm = 0.
      CALL setup(0.4D0, 20.0D0, 400.0D0, 0.0D0, 120.0D0)
      CALL LUMPS_cal_QHQE(clock, config, forcing, site, state)
      CALL check_close(state%heatState%QH_LUMPS + state%heatState%QE_LUMPS + state%heatState%qs, &
                       400.0D0, 1.0D-9, 'Q* = QH + QE + QS with QF = Qm = 0')
   END SUBROUTINE test_energy_closure

   SUBROUTINE test_zero_available_energy()
      CALL start_case('zero available energy leaves only the beta offset')
      CALL setup(0.3D0, 20.0D0, 100.0D0, 0.0D0, 100.0D0)
      CALL LUMPS_cal_QHQE(clock, config, forcing, site, state)
      CALL check_close(state%heatState%QH_LUMPS + state%heatState%QE_LUMPS, 0.0D0, 1.0D-9, 'QH + QE = 0')
      CALL check_close(state%heatState%QE_LUMPS, 3.0D0, 1.0D-9, 'QE = +beta (3 W m-2 below 0.9 veg)')
      CALL check_close(state%heatState%QH_LUMPS, -3.0D0, 1.0D-9, 'QH = -beta')
   END SUBROUTINE test_zero_available_energy

   SUBROUTINE test_vegetation_bounds()
      CALL start_case('vegetation fraction bounds')
      CALL setup(0.0D0, 20.0D0, 400.0D0, 20.0D0, 100.0D0)
      CALL LUMPS_cal_QHQE(clock, config, forcing, site, state)
      CALL check_close(state%phenState%temp_veg, 0.0D0, 0.0D0, 'no vegetation: TempVeg = 0')
      CALL check_true(state%heatState%QH_LUMPS > state%heatState%QE_LUMPS, 'no vegetation: QH > QE')
      CALL setup(1.0D0, 20.0D0, 400.0D0, 20.0D0, 100.0D0)
      CALL LUMPS_cal_QHQE(clock, config, forcing, site, state)
      CALL check_close(state%phenState%temp_veg, 1.0D0, 1.0D-12, 'full vegetation: TempVeg = 1')
      ! alpha = 1 and beta = 20 at full cover, so QH = psyc_s/(1+psyc_s)*A - 20.
      CALL check_true(state%heatState%QE_LUMPS > state%heatState%QH_LUMPS, 'full vegetation: QE > QH')
      CALL check_close(state%heatState%QH_LUMPS + state%heatState%QE_LUMPS, available_energy(), &
                       1.0D-9, 'full vegetation: closure')
      CALL check_true(state%atmState%psyc_hPa > 0.0D0 .AND. state%atmState%s_hPa > 0.0D0, &
                      'psychrometric constant and es slope positive')
   END SUBROUTINE test_vegetation_bounds

   SUBROUTINE test_qe_increases_with_vegetation()
      REAL(KIND(1D0)), DIMENSION(5), PARAMETER :: VEG = [0.0D0, 0.25D0, 0.5D0, 0.85D0, 1.0D0] ! [-]
      REAL(KIND(1D0)) :: qe_prev
      INTEGER :: i
      LOGICAL :: increasing
      CALL start_case('QE rises and QH falls as vegetation increases (A > 0)')
      increasing = .TRUE.
      qe_prev = -HUGE(1.0D0)
      DO i = 1, SIZE(VEG)
         CALL setup(VEG(i), 20.0D0, 400.0D0, 20.0D0, 100.0D0)
         CALL LUMPS_cal_QHQE(clock, config, forcing, site, state)
         IF (.NOT. (state%heatState%QE_LUMPS > qe_prev)) increasing = .FALSE.
         qe_prev = state%heatState%QE_LUMPS
      END DO
      CALL check_true(increasing, 'QE strictly increasing in vegetation fraction')
   END SUBROUTINE test_qe_increases_with_vegetation

   SUBROUTINE test_missing_vegetation_surfaces()
      ! Only grass present; the absent tree surfaces carry the -999 missing
      ! value for LAImax, which must not enter the phenology (#2363).
      CALL start_case('absent vegetated surfaces do not contaminate phenology')
      CALL setup(0.3D0, 20.0D0, 400.0D0, 20.0D0, 100.0D0)
      site%sfr_surf = [0.3D0, 0.3D0, 0.0D0, 0.0D0, 0.3D0, 0.05D0, 0.05D0]
      site%lc_evetr%lai%lai_max = -999.0D0
      site%lc_dectr%lai%lai_max = -999.0D0
      CALL LUMPS_cal_QHQE(clock, config, forcing, site, state)
      CALL check_finite([state%heatState%QH_LUMPS, state%heatState%QE_LUMPS], 'fluxes finite')
      CALL check_close(state%phenState%temp_veg, 0.3D0, 1.0D-12, 'TempVeg from grass alone')
      CALL check_close(state%heatState%QH_LUMPS + state%heatState%QE_LUMPS, available_energy(), &
                       1.0D-9, 'closure')
   END SUBROUTINE test_missing_vegetation_surfaces

   SUBROUTINE test_snow_melt_term()
      CALL start_case('snow path below 0 degC keeps closure with Qm')
      CALL setup(0.3D0, -5.0D0, 150.0D0, 30.0D0, 20.0D0)
      config%SnowUse = 1
      state%snowState%qm = 15.0D0
      CALL LUMPS_cal_QHQE(clock, config, forcing, site, state)
      CALL check_finite([state%heatState%QH_LUMPS, state%heatState%QE_LUMPS, state%atmState%s_ice_hpa], &
                        'fluxes and ice slope finite')
      CALL check_true(state%atmState%s_ice_hpa > 0.0D0, 'ice slope positive')
      CALL check_close(state%heatState%QH_LUMPS + state%heatState%QE_LUMPS, available_energy(), &
                       1.0D-9, 'QH + QE = Q* + QF - QS - Qm')
   END SUBROUTINE test_snow_melt_term

   SUBROUTINE test_later_iteration_copies_suews_qh()
      REAL(KIND(1D0)) :: qh_lumps_before
      CALL start_case('i_iter > 1 copies the SUEWS QH into QH_init')
      CALL setup(0.3D0, 20.0D0, 400.0D0, 20.0D0, 100.0D0)
      CALL LUMPS_cal_QHQE(clock, config, forcing, site, state)
      qh_lumps_before = state%heatState%QH_LUMPS
      state%flagState%i_iter = 2
      state%heatState%qh = 123.0D0
      state%heatState%qn = 999.0D0
      CALL LUMPS_cal_QHQE(clock, config, forcing, site, state)
      CALL check_close(state%heatState%qh_init, 123.0D0, 0.0D0, 'QH_init = SUEWS QH')
      CALL check_close(state%heatState%QH_LUMPS, qh_lumps_before, 0.0D0, 'QH_LUMPS not recomputed')
   END SUBROUTINE test_later_iteration_copies_suews_qh

END PROGRAM test_lumps
