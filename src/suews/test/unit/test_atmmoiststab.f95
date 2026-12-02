! Atmospheric moisture and stability tests (gh#505).
!
! cal_AtmMoist is checked against physical bounds and its own definitions
! (vapour pressure from RH, deficit as es - ea, ideal-gas air density).
! cal_Stab is checked on each stability branch against Monin-Obukhov
! similarity: the returned (z-d)/L must equal zzd/L, u* T* must equal the
! kinematic heat flux with the opposite sign, and the solved (z-d)/L must
! satisfy L = -u*^3 T / (k g H). The zero-heat-flux branch is the epsilon
! comparison introduced by #506.
PROGRAM test_atmmoiststab
   USE module_phys_atmmoiststab, ONLY: cal_AtmMoist, cal_Stab, &
                                       stab_psi_mom, stab_psi_heat, stab_phi_mom, stab_phi_heat
   USE module_ctrl_error_state, ONLY: reset_supy_error, supy_error_flag, get_supy_error
   USE module_ctrl_const_physconst, ONLY: C2K
   USE, INTRINSIC :: ieee_arithmetic, ONLY: ieee_value, ieee_quiet_nan
   USE module_test_framework
   IMPLICIT NONE

   REAL(KIND(1D0)), PARAMETER :: VON_KARMAN = 0.4D0 ! as in module_phys_atmmoiststab [-]
   REAL(KIND(1D0)), PARAMETER :: GRAV = 9.80665D0 ! as in module_phys_atmmoiststab [m s-2]
   REAL(KIND(1D0)), PARAMETER :: R_DRY = 8.31451D0/0.028965D0 ! dry-air gas constant [J kg-1 K-1]
   INTEGER, DIMENSION(4), PARAMETER :: METHODS = [2, 3, 4, 5] ! W16, K75, B71, J12

   ! Site used by the stability cases
   REAL(KIND(1D0)), PARAMETER :: ZZD = 40.0D0 ! z - d [m]
   REAL(KIND(1D0)), PARAMETER :: Z0M = 1.0D0 ! [m]
   REAL(KIND(1D0)), PARAMETER :: ZDM = 10.0D0 ! [m]
   REAL(KIND(1D0)), PARAMETER :: TEMP_C = 15.0D0 ! [degC]
   REAL(KIND(1D0)), PARAMETER :: AV_DENS = 1.2D0 ! [kg m-3]
   REAL(KIND(1D0)), PARAMETER :: AV_CP = 1005.0D0 ! [J kg-1 K-1]

   CALL start_suite('atmmoiststab')
   CALL test_atmmoist_reference_state()
   CALL test_atmmoist_saturation_and_cold()
   CALL test_atmmoist_es_monotonic()
   CALL test_stability_functions_neutral()
   CALL test_stability_function_invalid_method()
   CALL test_stab_zero_heat_flux()
   CALL test_stab_branches()
   CALL test_stab_clip()
   CALL test_stab_monotonic_in_heat_flux()
   CALL test_stab_near_zero_wind()
   CALL test_stab_non_finite_input()
   CALL finish_suite()

CONTAINS

   SUBROUTINE run_atmmoist(temp, press, rh, lv, lvs, es, ea, vpd_hpa, vpd_pa, dq, dens_dry, avcp, air_dens)
      REAL(KIND(1D0)), INTENT(IN) :: temp, press, rh
      REAL(KIND(1D0)), INTENT(OUT) :: lv, lvs, es, ea, vpd_hpa, vpd_pa, dq, dens_dry, avcp, air_dens
      REAL(KIND(1D0)) :: temp_in, press_in, rh_in, dectime_in
      ! Pass writable copies, as the driver does: below 0 degC cal_AtmMoist
      ! calls Lat_vapSublim, which assigns to its pressure, vapour-pressure
      ! and cp dummies, so a literal actual argument ends up in read-only
      ! memory and the call segfaults.
      temp_in = temp
      press_in = press
      rh_in = rh
      dectime_in = 100.0D0
      CALL cal_AtmMoist(temp_in, press_in, rh_in, dectime_in, lv, lvs, es, ea, vpd_hpa, vpd_pa, dq, &
                        dens_dry, avcp, air_dens)
   END SUBROUTINE run_atmmoist

   SUBROUTINE test_atmmoist_reference_state()
      REAL(KIND(1D0)) :: lv, lvs, es, ea, vpd_hpa, vpd_pa, dq, dens_dry, avcp, air_dens
      CALL start_case('cal_AtmMoist at 20 degC, 1013.25 hPa, 50 % RH')
      CALL reset_supy_error()
      CALL run_atmmoist(20.0D0, 1013.25D0, 50.0D0, lv, lvs, es, ea, vpd_hpa, vpd_pa, dq, dens_dry, avcp, air_dens)
      CALL check_close(es, 23.4D0, 0.3D0, 'saturation vapour pressure near 23.4 hPa')
      CALL check_close_rel(ea, 0.5D0*es, 1.0D-12, 'ea = RH*es')
      CALL check_close_rel(vpd_hpa, es - ea, 1.0D-12, 'VPD = es - ea')
      CALL check_close_rel(vpd_pa, 100.0D0*vpd_hpa, 1.0D-12, 'VPD [Pa] = 100*VPD [hPa]')
      CALL check_true(dq > 0.0D0, 'specific humidity deficit positive below saturation')
      ! 1e-6, not round-off: the kernel builds its gas constant from
      ! default-real literals (8.31451/0.028965), about 1e-7 from R_DRY.
      CALL check_close_rel(air_dens, 1013.25D2/(R_DRY*(20.0D0 + C2K)), 1.0D-6, 'ideal-gas air density')
      CALL check_close(air_dens, 1.204D0, 0.01D0, 'air density near 1.204 kg m-3')
      CALL check_true(dens_dry < air_dens, 'dry-air partial density below total')
      CALL check_close(avcp, 1010.0D0, 20.0D0, 'specific heat near 1010 J kg-1 K-1')
      CALL check_close(lv, 2.45D6, 0.02D6, 'latent heat of vaporisation near 2.45e6 J kg-1')
      CALL check_close(lvs, 2834000.0D0, 0.0D0, 'sublimation heat constant above 0 degC')
      CALL check_false(supy_error_flag(), 'no fatal error raised')
   END SUBROUTINE test_atmmoist_reference_state

   SUBROUTINE test_atmmoist_saturation_and_cold()
      REAL(KIND(1D0)) :: lv, lvs, es, ea, vpd_hpa, vpd_pa, dq, dens_dry, avcp, air_dens
      CALL start_case('cal_AtmMoist edge states')
      CALL run_atmmoist(10.0D0, 1000.0D0, 100.0D0, lv, lvs, es, ea, vpd_hpa, vpd_pa, dq, dens_dry, avcp, air_dens)
      CALL check_close(vpd_hpa, 0.0D0, 1.0D-10, 'saturated air has zero VPD')
      CALL check_close(dq, 0.0D0, 1.0D-10, 'saturated air has zero humidity deficit')
      CALL run_atmmoist(-10.0D0, 1000.0D0, 80.0D0, lv, lvs, es, ea, vpd_hpa, vpd_pa, dq, dens_dry, avcp, air_dens)
      CALL check_finite([lv, lvs, es, ea, vpd_hpa, vpd_pa, dq, dens_dry, avcp, air_dens], 'finite below 0 degC')
      CALL check_true(lvs > lv, 'sublimation heat exceeds vaporisation heat below 0 degC')
      CALL check_true(es > 0.0D0 .AND. es < 6.11D0, 'es below the triple-point value')
      ! Below 900 hPa ErrorHint(46) warns but the run continues.
      CALL reset_supy_error()
      CALL run_atmmoist(15.0D0, 850.0D0, 50.0D0, lv, lvs, es, ea, vpd_hpa, vpd_pa, dq, dens_dry, avcp, air_dens)
      CALL check_finite([lv, lvs, es, ea, vpd_hpa, vpd_pa, dq, dens_dry, avcp, air_dens], 'finite at 850 hPa')
      CALL check_false(supy_error_flag(), 'low pressure is a warning, not fatal')
      CALL reset_supy_error()
   END SUBROUTINE test_atmmoist_saturation_and_cold

   SUBROUTINE test_atmmoist_es_monotonic()
      REAL(KIND(1D0)) :: lv, lvs, es, ea, vpd_hpa, vpd_pa, dq, dens_dry, avcp, air_dens, es_prev
      INTEGER :: i_temp
      LOGICAL :: increasing
      CALL start_case('cal_AtmMoist saturation vapour pressure rises with temperature')
      increasing = .TRUE.
      es_prev = -1.0D0
      DO i_temp = -30, 40, 5
         CALL run_atmmoist(REAL(i_temp, KIND(1D0)), 1000.0D0, 50.0D0, lv, lvs, es, ea, vpd_hpa, vpd_pa, &
                           dq, dens_dry, avcp, air_dens)
         IF (.NOT. (es > es_prev)) increasing = .FALSE.
         es_prev = es
      END DO
      CALL check_true(increasing, 'es strictly increasing from -30 to 40 degC')
   END SUBROUTINE test_atmmoist_es_monotonic

   SUBROUTINE test_stability_functions_neutral()
      INTEGER :: i
      CHARACTER(LEN=64) :: label
      CALL start_case('stability functions at neutral (z-d)/L = 0')
      CALL reset_supy_error()
      DO i = 1, SIZE(METHODS)
         WRITE (label, '(A,I0)') 'psi_mom(0) = 0, method ', METHODS(i)
         CALL check_close(stab_psi_mom(METHODS(i), 0.0D0), 0.0D0, 1.0D-12, label)
         WRITE (label, '(A,I0)') 'psi_heat(0) = 0, method ', METHODS(i)
         CALL check_close(stab_psi_heat(METHODS(i), 0.0D0), 0.0D0, 1.0D-12, label)
      END DO
      ! W16 has no phi form (GH#1784), so phi is checked for the others only.
      DO i = 2, SIZE(METHODS)
         WRITE (label, '(A,I0)') 'phi_mom(0) = 1, method ', METHODS(i)
         CALL check_close(stab_phi_mom(METHODS(i), 0.0D0), 1.0D0, 1.0D-12, label)
         WRITE (label, '(A,I0)') 'phi_heat(0) = 1, method ', METHODS(i)
         CALL check_close(stab_phi_heat(METHODS(i), 0.0D0), 1.0D0, 1.0D-12, label)
      END DO
      CALL check_false(supy_error_flag(), 'supported methods raise no error')
   END SUBROUTINE test_stability_functions_neutral

   SUBROUTINE test_stability_function_invalid_method()
      INTEGER :: code
      CHARACTER(LEN=512) :: message
      REAL(KIND(1D0)) :: psim
      CALL start_case('unsupported stability method raises error 107')
      CALL reset_supy_error()
      psim = stab_psi_mom(1, -0.5D0)
      CALL check_close(psim, 0.0D0, 0.0D0, 'neutral value returned')
      CALL check_true(supy_error_flag(), 'fatal error flag set')
      CALL get_supy_error(code, message)
      CALL check_equal_int(code, 107, 'error code 107')
      CALL reset_supy_error()
   END SUBROUTINE test_stability_function_invalid_method

   SUBROUTINE run_stab(method, wind, qh, l_mod, tstar, ustar, zl)
      INTEGER, INTENT(IN) :: method
      REAL(KIND(1D0)), INTENT(IN) :: wind, qh
      REAL(KIND(1D0)), INTENT(OUT) :: l_mod, tstar, ustar, zl
      CALL cal_Stab(method, ZZD, Z0M, ZDM, wind, TEMP_C, qh, AV_DENS, AV_CP, l_mod, tstar, ustar, zl)
   END SUBROUTINE run_stab

   SUBROUTINE test_stab_zero_heat_flux()
      REAL(KIND(1D0)) :: l_mod, tstar, ustar, zl
      INTEGER :: i
      CHARACTER(LEN=64) :: label
      CALL start_case('cal_Stab with H = 0 (and |H| below eps_fp) is neutral')
      CALL reset_supy_error()
      DO i = 1, SIZE(METHODS)
         CALL run_stab(METHODS(i), 3.0D0, 0.0D0, l_mod, tstar, ustar, zl)
         WRITE (label, '(A,I0)') 'zL = 0, method ', METHODS(i)
         CALL check_close(zl, 0.0D0, 0.0D0, label)
         WRITE (label, '(A,I0)') 'T* = 0, method ', METHODS(i)
         CALL check_close(tstar, 0.0D0, 0.0D0, label)
         WRITE (label, '(A,I0)') 'u* = k U / ln(zzd/z0m), method ', METHODS(i)
         ! 1e-7, not round-off: the module's k is the default-real literal 0.4.
         CALL check_close_rel(ustar, VON_KARMAN*3.0D0/LOG(ZZD/Z0M), 1.0D-7, label)
         WRITE (label, '(A,I0)') 'L finite and large, method ', METHODS(i)
         CALL check_true(ABS(l_mod) > 1.0D6 .AND. ABS(l_mod) < HUGE(1.0D0), label)
      END DO
      ! A heat flux far below eps_fp takes the same neutral branch.
      CALL run_stab(3, 3.0D0, 1.0D-20, l_mod, tstar, ustar, zl)
      CALL check_close(zl, 0.0D0, 0.0D0, 'tiny |H| treated as neutral')
      CALL check_false(supy_error_flag(), 'no fatal error raised')
   END SUBROUTINE test_stab_zero_heat_flux

   SUBROUTINE check_mo_consistency(method, wind, qh, label_prefix)
      ! Monin-Obukhov identities that hold whenever (z-d)/L is not clipped.
      INTEGER, INTENT(IN) :: method
      REAL(KIND(1D0)), INTENT(IN) :: wind, qh
      CHARACTER(LEN=*), INTENT(IN) :: label_prefix
      REAL(KIND(1D0)) :: l_mod, tstar, ustar, zl, h_kin, zl_mo
      REAL(KIND(1D0)) :: ustar_neutral
      CALL run_stab(method, wind, qh, l_mod, tstar, ustar, zl)
      h_kin = qh/(AV_DENS*AV_CP)
      ustar_neutral = VON_KARMAN*wind/LOG(ZZD/Z0M)
      CALL check_finite([l_mod, tstar, ustar, zl], label_prefix//' outputs finite')
      CALL check_true(zl >= -2.0D0 .AND. zl <= 0.5D0, label_prefix//' zL within the solver clip')
      CALL check_close_rel(zl*l_mod, ZZD, 1.0D-10, label_prefix//' zL = zzd/L')
      CALL check_close_rel(tstar*ustar, -h_kin, 1.0D-10, label_prefix//' u* T* = -H/(rho cp)')
      zl_mo = ZZD*(-VON_KARMAN*GRAV*h_kin)/(ustar**3*(TEMP_C + C2K))
      CALL check_close_rel(zl, zl_mo, 1.0D-6, label_prefix//' zL = -zzd k g H / (u*^3 T)')
      IF (qh > 0.0D0) THEN
         CALL check_true(zl < 0.0D0 .AND. l_mod < 0.0D0 .AND. tstar < 0.0D0, label_prefix//' unstable signs')
         CALL check_true(ustar > ustar_neutral, label_prefix//' u* above neutral')
      ELSE
         CALL check_true(zl > 0.0D0 .AND. l_mod > 0.0D0 .AND. tstar > 0.0D0, label_prefix//' stable signs')
         CALL check_true(ustar < ustar_neutral, label_prefix//' u* below neutral')
      END IF
   END SUBROUTINE check_mo_consistency

   SUBROUTINE test_stab_branches()
      INTEGER :: i
      CHARACTER(LEN=32) :: prefix
      CALL start_case('cal_Stab unstable and stable branches obey Monin-Obukhov similarity')
      CALL reset_supy_error()
      DO i = 1, SIZE(METHODS)
         WRITE (prefix, '(A,I0,A)') 'method ', METHODS(i), ' H=+150:'
         CALL check_mo_consistency(METHODS(i), 4.0D0, 150.0D0, TRIM(prefix))
         ! Weakly stable: strong stable fluxes reach the zL = 0.5 clip, where
         ! the similarity identities no longer hold by design.
         WRITE (prefix, '(A,I0,A)') 'method ', METHODS(i), ' H=-5:'
         CALL check_mo_consistency(METHODS(i), 4.0D0, -5.0D0, TRIM(prefix))
      END DO
      CALL check_false(supy_error_flag(), 'no fatal error raised')
   END SUBROUTINE test_stab_branches

   SUBROUTINE test_stab_clip()
      REAL(KIND(1D0)) :: l_mod, tstar, ustar, zl
      INTEGER :: i
      CHARACTER(LEN=64) :: label
      CALL start_case('cal_Stab clips (z-d)/L to [-2, 0.5]')
      DO i = 1, SIZE(METHODS)
         CALL run_stab(METHODS(i), 1.0D0, -100.0D0, l_mod, tstar, ustar, zl)
         WRITE (label, '(A,I0)') 'very stable flux clipped at 0.5, method ', METHODS(i)
         CALL check_close(zl, 0.5D0, 0.0D0, label)
         WRITE (label, '(A,I0)') 'clipped L = zzd/0.5, method ', METHODS(i)
         CALL check_close_rel(l_mod, ZZD/0.5D0, 1.0D-12, label)
      END DO
   END SUBROUTINE test_stab_clip

   SUBROUTINE test_stab_monotonic_in_heat_flux()
      REAL(KIND(1D0)), DIMENSION(7), PARAMETER :: QH_SWEEP = [-40.0D0, -20.0D0, -5.0D0, 0.0D0, &
                                                             5.0D0, 50.0D0, 200.0D0] ! [W m-2]
      REAL(KIND(1D0)) :: l_mod, tstar, ustar, zl, zl_prev, zl_first
      INTEGER :: i, i_method
      LOGICAL :: decreasing
      CHARACTER(LEN=64) :: label
      ! Non-increasing rather than strict: the stable end of the sweep can sit
      ! on the zL = 0.5 clip, where neighbouring fluxes give equal values.
      CALL start_case('cal_Stab (z-d)/L does not increase as the heat flux increases')
      DO i_method = 1, SIZE(METHODS)
         decreasing = .TRUE.
         zl_prev = HUGE(1.0D0)
         DO i = 1, SIZE(QH_SWEEP)
            CALL run_stab(METHODS(i_method), 3.0D0, QH_SWEEP(i), l_mod, tstar, ustar, zl)
            IF (i == 1) zl_first = zl
            IF (.NOT. (zl <= zl_prev)) decreasing = .FALSE.
            zl_prev = zl
         END DO
         WRITE (label, '(A,I0)') 'zL non-increasing in H, method ', METHODS(i_method)
         CALL check_true(decreasing, label)
         WRITE (label, '(A,I0)') 'zL spans stable to unstable, method ', METHODS(i_method)
         CALL check_true(zl < 0.0D0 .AND. zl_first > 0.0D0, label)
      END DO
   END SUBROUTINE test_stab_monotonic_in_heat_flux

   SUBROUTINE test_stab_near_zero_wind()
      REAL(KIND(1D0)) :: l_mod, tstar, ustar, zl
      INTEGER :: i
      CHARACTER(LEN=64) :: label
      CALL start_case('cal_Stab with near-zero wind stays finite and clipped')
      CALL reset_supy_error()
      DO i = 1, SIZE(METHODS)
         CALL run_stab(METHODS(i), 1.0D-3, 100.0D0, l_mod, tstar, ustar, zl)
         WRITE (label, '(A,I0)') 'unstable outputs finite, method ', METHODS(i)
         CALL check_finite([l_mod, tstar, ustar, zl], label)
         WRITE (label, '(A,I0)') 'unstable zL within clip, method ', METHODS(i)
         CALL check_true(zl >= -2.0D0 .AND. zl < 0.0D0 .AND. ustar > 0.0D0, label)
         CALL run_stab(METHODS(i), 1.0D-3, -30.0D0, l_mod, tstar, ustar, zl)
         WRITE (label, '(A,I0)') 'stable outputs finite, method ', METHODS(i)
         CALL check_finite([l_mod, tstar, ustar, zl], label)
         WRITE (label, '(A,I0)') 'stable zL within clip, method ', METHODS(i)
         CALL check_true(zl > 0.0D0 .AND. zl <= 0.5D0 .AND. ustar > 0.0D0, label)
      END DO
      CALL check_false(supy_error_flag(), 'no fatal error raised')
   END SUBROUTINE test_stab_near_zero_wind

   SUBROUTINE test_stab_non_finite_input()
      REAL(KIND(1D0)) :: l_mod, tstar, ustar, zl, nan_value
      INTEGER :: code
      CHARACTER(LEN=512) :: message
      CALL start_case('cal_Stab rejects a non-finite heat flux with error 110')
      nan_value = ieee_value(1.0D0, ieee_quiet_nan)
      CALL reset_supy_error()
      CALL run_stab(3, 3.0D0, nan_value, l_mod, tstar, ustar, zl)
      CALL check_true(supy_error_flag(), 'fatal error flag set')
      CALL get_supy_error(code, message)
      CALL check_equal_int(code, 110, 'error code 110')
      CALL check_close(zl, -999.0D0, 0.0D0, 'zL sentinel')
      CALL check_close(l_mod, -999.0D0, 0.0D0, 'L sentinel')
      CALL check_close(ustar, -999.0D0, 0.0D0, 'u* sentinel')
      CALL check_close(tstar, -999.0D0, 0.0D0, 'T* sentinel')
      CALL reset_supy_error()
      CALL check_false(supy_error_flag(), 'reset clears the flag')
   END SUBROUTINE test_stab_non_finite_input

END PROGRAM test_atmmoiststab
