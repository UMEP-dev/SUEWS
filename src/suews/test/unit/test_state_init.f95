! State-type initialisation and allocation tests (gh#505, follow-up to #506).
!
! The test build poisons every variable and derived-type component that lacks
! a default initialiser (-finit-real=snan -finit-integer=-999999
! -finit-derived). Each state object below is a local of a procedure, so it is
! created afresh with that poison applied; a component whose default
! initialiser is removed or mistyped then reads back as sNaN or -999999 and
! the matching assertion fails. A canary case first confirms the poison is
! active, so the default-value assertions cannot pass vacuously.
!
! Allocatable components are only checked for allocation status and shape:
! ALLOCATE does not initialise their contents.
PROGRAM test_state_init
   USE, INTRINSIC :: ieee_arithmetic, ONLY: ieee_is_nan
   USE module_ctrl_const_allocate, ONLY: nsurf
   USE module_ctrl_type, ONLY: HEAT_STATE, HYDRO_STATE, OHM_STATE, STEBBS_STATE, anthroEmis_STATE
   USE module_test_framework
   IMPLICIT NONE

   INTEGER, PARAMETER :: N_LAYER = 3 ! [-]
   INTEGER, PARAMETER :: N_DEPTH = 5 ! [-]

   CALL start_suite('state_init')
   CALL test_poison_canary()
   CALL test_heat_state_defaults()
   CALL test_heat_state_allocation()
   CALL test_hydro_state_defaults()
   CALL test_hydro_state_allocation()
   CALL test_ohm_state_defaults()
   CALL test_stebbs_state_defaults()
   CALL test_stebbs_state_allocation()
   CALL test_anthroemis_state_defaults()
   CALL finish_suite()

CONTAINS

   SUBROUTINE test_poison_canary()
      ! A local derived type with no default initialisers must come up
      ! poisoned; otherwise the default-value tests below prove nothing.
      TYPE :: dts_canary
         REAL(KIND(1D0)) :: x
         INTEGER :: n
      END TYPE dts_canary
      TYPE(dts_canary) :: canary
      CALL start_case('poison canary (test build flags are active)')
      CALL check_nan(canary%x, 'uninitialised REAL component is sNaN')
      CALL check_equal_int(canary%n, -999999, 'uninitialised INTEGER component is -999999')
   END SUBROUTINE test_poison_canary

   SUBROUTINE test_heat_state_defaults()
      TYPE(HEAT_STATE) :: s
      CALL start_case('HEAT_STATE default initialisation')
      CALL check_all_equal(s%qs_surf, 0.0D0, 'qs_surf')
      CALL check_all_equal(s%QN_surf, 0.0D0, 'QN_surf')
      CALL check_all_equal(s%qe0_surf, 0.0D0, 'qe0_surf')
      CALL check_all_equal(s%qe_surf, 0.0D0, 'qe_surf')
      CALL check_all_equal(s%qh_surf, 0.0D0, 'qh_surf')
      CALL check_all_equal(s%qh_resist_surf, 0.0D0, 'qh_resist_surf')
      CALL check_all_equal(s%tsurf_ind, 0.0D0, 'tsurf_ind')
      CALL check_all_equal([s%QH_LUMPS, s%QE_LUMPS, s%k_clear, s%k_up, s%l_down, s%l_up, &
                            s%qe, s%qf, s%QF_SAHP, s%qh, s%qh_residual, s%qh_resist, &
                            s%qn, s%qn_snowfree, s%qs, s%TSfc_C, s%tsurf, s%QH_Init], &
                           0.0D0, 'scalar fluxes and temperatures')
      CALL check_true(s%iter_safe, 'iter_safe')
      CALL check_false(ALLOCATED(s%temp_roof), 'temp_roof not allocated before ALLOCATE')
      CALL check_false(ALLOCATED(s%tsfc_surf), 'tsfc_surf not allocated before ALLOCATE')
      CALL check_false(ALLOCATED(s%qh_resist_wall), 'qh_resist_wall not allocated before ALLOCATE')
      ! Observed gap, not asserted: these components carry no default
      ! initialiser in src/suews/src/suews_type_heat.f95.
      IF (ANY(ieee_is_nan(s%roof_in_sw_spc)) .OR. ANY(ieee_is_nan(s%roof_in_lw_spc)) .OR. &
          ANY(ieee_is_nan(s%wall_in_sw_spc)) .OR. ANY(ieee_is_nan(s%wall_in_lw_spc))) &
         CALL info('known gap: HEAT_STATE%{roof,wall}_in_{sw,lw}_spc have no default initialiser')
   END SUBROUTINE test_heat_state_defaults

   SUBROUTINE test_heat_state_allocation()
      TYPE(HEAT_STATE) :: s
      INTEGER :: i_cycle, num_layer ! not n_layer: Fortran names are case-insensitive, so it would shadow N_LAYER
      CALL start_case('HEAT_STATE ALLOCATE/DEALLOCATE cycles')
      DO i_cycle = 1, 3
         num_layer = N_LAYER + i_cycle - 1
         ! ALLOCATE deallocates first, so a second call must not fail.
         CALL s%ALLOCATE(nsurf, num_layer, N_DEPTH)
         CALL s%ALLOCATE(nsurf, num_layer, N_DEPTH)
         CALL check_true(ALL(SHAPE(s%temp_roof) == [num_layer, N_DEPTH]), 'temp_roof shape')
         CALL check_true(ALL(SHAPE(s%temp_wall) == [num_layer, N_DEPTH]), 'temp_wall shape')
         CALL check_true(ALL(SHAPE(s%temp_surf) == [nsurf, N_DEPTH]), 'temp_surf shape')
         CALL check_true(ALL(SHAPE(s%temp_surf_dyohm) == [nsurf, N_DEPTH]), 'temp_surf_dyohm shape')
         CALL check_equal_int(SIZE(s%tsfc_roof), num_layer, 'tsfc_roof size')
         CALL check_equal_int(SIZE(s%tsfc_wall), num_layer, 'tsfc_wall size')
         CALL check_equal_int(SIZE(s%tsfc_surf), nsurf, 'tsfc_surf size')
         CALL check_equal_int(SIZE(s%tsfc_surf_dyohm), nsurf, 'tsfc_surf_dyohm size')
         CALL check_equal_int(SIZE(s%tsfc_surf_stepstart), nsurf, 'tsfc_surf_stepstart size')
         CALL check_equal_int(SIZE(s%QS_roof), num_layer, 'QS_roof size')
         CALL check_equal_int(SIZE(s%qh_resist_wall), num_layer, 'qh_resist_wall size')
         CALL s%DEALLOCATE()
         CALL check_false(ALLOCATED(s%temp_roof) .OR. ALLOCATED(s%temp_wall) .OR. &
                          ALLOCATED(s%temp_surf) .OR. ALLOCATED(s%temp_surf_dyohm) .OR. &
                          ALLOCATED(s%tsfc_roof) .OR. ALLOCATED(s%tsfc_wall) .OR. &
                          ALLOCATED(s%tsfc_surf) .OR. ALLOCATED(s%tsfc_surf_dyohm) .OR. &
                          ALLOCATED(s%tsfc_roof_stepstart) .OR. ALLOCATED(s%tsfc_wall_stepstart) .OR. &
                          ALLOCATED(s%tsfc_surf_stepstart) .OR. &
                          ALLOCATED(s%QS_roof) .OR. ALLOCATED(s%QN_roof) .OR. ALLOCATED(s%qe_roof) .OR. &
                          ALLOCATED(s%qh_roof) .OR. ALLOCATED(s%qh_resist_roof) .OR. &
                          ALLOCATED(s%QS_wall) .OR. ALLOCATED(s%QN_wall) .OR. ALLOCATED(s%qe_wall) .OR. &
                          ALLOCATED(s%qh_wall) .OR. ALLOCATED(s%qh_resist_wall), &
                          'every allocatable released by DEALLOCATE')
         ! Default-initialised components are untouched by the cycle.
         CALL check_all_equal(s%qh_surf, 0.0D0, 'qh_surf unchanged by allocation cycle')
      END DO
      ! DEALLOCATE on an already deallocated object is a no-op.
      CALL s%DEALLOCATE()
      CALL check_false(ALLOCATED(s%temp_roof), 'second DEALLOCATE is a no-op')
   END SUBROUTINE test_heat_state_allocation

   SUBROUTINE test_hydro_state_defaults()
      TYPE(HYDRO_STATE) :: s
      CALL start_case('HYDRO_STATE default initialisation')
      CALL check_all_equal(s%soil_store_surf, 0.0D0, 'soil_store_surf')
      CALL check_all_equal(s%state_surf, 0.0D0, 'state_surf')
      CALL check_all_equal(s%wu_day_total, 0.0D0, 'wu_day_total')
      CALL check_all_equal(s%wu_day_auto, 0.0D0, 'wu_day_auto')
      CALL check_all_equal(s%wu_day_manual, 0.0D0, 'wu_day_manual')
      CALL check_all_equal(s%ev0_surf, 0.0D0, 'ev0_surf')
      CALL check_all_equal(s%ev_surf, 0.0D0, 'ev_surf')
      CALL check_all_equal(s%wu_surf, 0.0D0, 'wu_surf')
      CALL check_all_equal(s%runoff_soil, 0.0D0, 'runoff_soil')
      CALL check_all_equal(s%smd_surf, 0.0D0, 'smd_surf')
      CALL check_all_equal(s%drain_surf, 0.0D0, 'drain_surf')
      CALL check_all_equal(s%add_water, 0.0D0, 'add_water')
      CALL check_all_equal(s%frac_water2runoff, 0.0D0, 'frac_water2runoff')
      CALL check_all_equal([s%drain_per_tstep, s%ev_per_tstep, s%wu_ext, s%wu_int, &
                            s%runoff_ag_veg, s%runoff_ag_impervious, s%runoff_per_tstep, &
                            s%runoff_pipes, s%runoff_soil_per_tstep, s%runoff_waterbody, &
                            s%smd, s%soil_state, s%state_per_tstep, s%surf_chang_per_tstep, &
                            s%tot_chang_per_tstep, s%runoff_per_interval, s%nw_state_per_tstep, &
                            s%additional_water, s%add_impervious, s%add_pipes, s%add_veg, &
                            s%add_water_body], 0.0D0, 'scalar water-balance terms')
      CALL check_false(s%iter_safe, 'iter_safe')
      CALL check_false(ALLOCATED(s%soil_store_roof), 'soil_store_roof not allocated before ALLOCATE')
      IF (ieee_is_nan(s%soil_moist_cap) .OR. ieee_is_nan(s%vsmd)) &
         CALL info('known gap: HYDRO_STATE%soil_moist_cap and %vsmd have no default initialiser')
   END SUBROUTINE test_hydro_state_defaults

   SUBROUTINE test_hydro_state_allocation()
      TYPE(HYDRO_STATE) :: s
      INTEGER :: i_cycle
      CALL start_case('HYDRO_STATE ALLOCATE/DEALLOCATE cycles')
      DO i_cycle = 1, 3
         CALL s%ALLOCATE(N_LAYER + i_cycle)
         CALL s%ALLOCATE(N_LAYER + i_cycle)
         CALL check_equal_int(SIZE(s%soil_store_roof), N_LAYER + i_cycle, 'soil_store_roof size')
         CALL check_equal_int(SIZE(s%state_roof), N_LAYER + i_cycle, 'state_roof size')
         CALL check_equal_int(SIZE(s%soil_store_wall), N_LAYER + i_cycle, 'soil_store_wall size')
         CALL check_equal_int(SIZE(s%state_wall), N_LAYER + i_cycle, 'state_wall size')
         CALL check_equal_int(SIZE(s%ev_roof), N_LAYER + i_cycle, 'ev_roof size')
         CALL check_equal_int(SIZE(s%ev_wall), N_LAYER + i_cycle, 'ev_wall size')
         CALL s%DEALLOCATE()
         CALL check_false(ALLOCATED(s%soil_store_roof) .OR. ALLOCATED(s%state_roof) .OR. &
                          ALLOCATED(s%soil_store_wall) .OR. ALLOCATED(s%state_wall) .OR. &
                          ALLOCATED(s%ev_roof) .OR. ALLOCATED(s%ev_wall), &
                          'every allocatable released by DEALLOCATE')
      END DO
   END SUBROUTINE test_hydro_state_allocation

   SUBROUTINE test_ohm_state_defaults()
      TYPE(OHM_STATE) :: s
      CALL start_case('OHM_STATE default initialisation')
      CALL check_all_equal([s%qn_av, s%dqndt, s%qn_s_av, s%dqnsdt, s%a1, s%a2, s%a3, &
                            s%t2_prev, s%t_hbh_prev, s%ws_rav, &
                            s%a1_bldg, s%a2_bldg, s%a3_bldg, s%a1_paved, s%a2_paved, s%a3_paved, &
                            s%a1_evetr, s%a2_evetr, s%a3_evetr, s%a1_dectr, s%a2_dectr, s%a3_dectr, &
                            s%a1_grass, s%a2_grass, s%a3_grass, s%a1_bsoil, s%a2_bsoil, s%a3_bsoil, &
                            s%a1_water, s%a2_water, s%a3_water], 0.0D0, 'scalar OHM terms are zero')
      CALL check_all_equal(s%qn_surfs, 0.0D0, 'qn_surfs')
      CALL check_all_equal(s%dqndt_surf, 0.0D0, 'dqndt_surf')
      CALL check_all_equal(s%qn_rav, 0.0D0, 'qn_rav')
      ! AnOHM buffers start at the -999 missing-value sentinel, not zero.
      CALL check_equal_int(s%anohm_working_day, -999, 'anohm_working_day')
      CALL check_equal_int(s%anohm_working_count, 0, 'anohm_working_count')
      CALL check_equal_int(s%anohm_coeff_day, -999, 'anohm_coeff_day')
      CALL check_equal_int(s%anohm_coeff_count, 0, 'anohm_coeff_count')
      CALL check_false(s%anohm_coeff_ready, 'anohm_coeff_ready')
      ! DyOHM start-up flags: a fresh state has neither a midnight sample nor
      ! dynamic coefficients (gh#2810).
      CALL check_false(s%t2_prev_ready, 't2_prev_ready')
      CALL check_false(s%dyn_coef_ready, 'dyn_coef_ready')
      CALL check_all_equal(s%anohm_working_tHr, -999.0D0, 'anohm_working_tHr')
      CALL check_all_equal(s%anohm_working_sd, -999.0D0, 'anohm_working_sd')
      CALL check_all_equal(s%anohm_working_ta, -999.0D0, 'anohm_working_ta')
      CALL check_all_equal(s%anohm_working_rh, -999.0D0, 'anohm_working_rh')
      CALL check_all_equal(s%anohm_working_pres, -999.0D0, 'anohm_working_pres')
      CALL check_all_equal(s%anohm_working_ws, -999.0D0, 'anohm_working_ws')
      CALL check_all_equal(s%anohm_working_ah, -999.0D0, 'anohm_working_ah')
      CALL check_all_equal(s%anohm_coeff_tHr, -999.0D0, 'anohm_coeff_tHr')
      CALL check_all_equal(s%anohm_coeff_sd, -999.0D0, 'anohm_coeff_sd')
      CALL check_all_equal(s%anohm_coeff_ta, -999.0D0, 'anohm_coeff_ta')
      CALL check_all_equal(s%anohm_coeff_rh, -999.0D0, 'anohm_coeff_rh')
      CALL check_all_equal(s%anohm_coeff_pres, -999.0D0, 'anohm_coeff_pres')
      CALL check_all_equal(s%anohm_coeff_ws, -999.0D0, 'anohm_coeff_ws')
      CALL check_all_equal(s%anohm_coeff_ah, -999.0D0, 'anohm_coeff_ah')
      CALL check_all_equal(s%anohm_a1_surf, -999.0D0, 'anohm_a1_surf')
      CALL check_all_equal(s%anohm_a2_surf, -999.0D0, 'anohm_a2_surf')
      CALL check_all_equal(s%anohm_a3_surf, -999.0D0, 'anohm_a3_surf')
      CALL check_false(s%iter_safe, 'iter_safe')
   END SUBROUTINE test_ohm_state_defaults

   SUBROUTINE test_stebbs_state_defaults()
      TYPE(STEBBS_STATE) :: s
      CALL start_case('STEBBS_STATE default initialisation')
      CALL check_all_equal([s%kdown_2d, s%kup_2d, s%k_west, s%k_south, s%k_north, s%k_east, &
                            s%ldown_2d, s%lup_2d, s%l_west, s%l_south, s%l_north, s%l_east, &
                            s%deep_soil_temperature, s%MonthMeanAirTemperature_diffmax, &
                            s%outdoor_air_start_temperature, s%indoor_air_start_temperature, &
                            s%indoor_mass_start_temperature, s%wall_indoor_surface_temperature, &
                            s%wall_outdoor_surface_temperature, s%roof_indoor_surface_temperature, &
                            s%roof_outdoor_surface_temperature, s%window_indoor_surface_temperature, &
                            s%window_outdoor_surface_temperature, &
                            s%ground_floor_indoor_surface_temperature, &
                            s%ground_floor_outdoor_surface_temperature, s%water_tank_temperature_state, &
                            s%internal_wall_water_tank_temperature, &
                            s%external_wall_water_tank_temperature, s%mains_water_temperature, &
                            s%domestic_hot_water_temperature_in_use_in_building, &
                            s%internal_wall_dhw_vessel_temperature, &
                            s%external_wall_dhw_vessel_temperature, s%QS_stebbs], &
                           0.0D0, 'scalar radiation and temperature state')
      CALL check_all_equal(s%z_array, -999.0D0, 'z_array')
      CALL check_all_equal(s%dataout_line_u_rsl, -999.0D0, 'dataout_line_u_rsl')
      CALL check_all_equal(s%dataout_line_t_rsl, -999.0D0, 'dataout_line_t_rsl')
      CALL check_all_equal(s%dataout_line_q_rsl, -999.0D0, 'dataout_line_q_rsl')
      CALL check_false(s%iter_safe, 'iter_safe')
      CALL check_false(ALLOCATED(s%buildings), 'buildings not allocated before ALLOCATE')
   END SUBROUTINE test_stebbs_state_defaults

   SUBROUTINE test_stebbs_state_allocation()
      TYPE(STEBBS_STATE) :: s
      INTEGER :: i_bldg, i_cycle
      CALL start_case('STEBBS_STATE ALLOCATE/DEALLOCATE cycles')
      DO i_cycle = 1, 3
         CALL s%ALLOCATE(i_cycle + 1, N_LAYER)
         CALL check_equal_int(SIZE(s%buildings), i_cycle + 1, 'buildings size')
         DO i_bldg = 1, SIZE(s%buildings)
            ! allocSTEBBS_bldgState initialises these with source=0.0D0.
            CALL check_equal_int(SIZE(s%buildings(i_bldg)%Textroof_C), N_LAYER, 'Textroof_C size')
            CALL check_all_equal(s%buildings(i_bldg)%Textroof_C, 0.0D0, 'Textroof_C zero-filled')
            CALL check_all_equal(s%buildings(i_bldg)%Textwall_C, 0.0D0, 'Textwall_C zero-filled')
         END DO
         CALL s%DEALLOCATE()
         CALL check_false(ALLOCATED(s%buildings), 'buildings released by DEALLOCATE')
      END DO
      ! Zero building types leave the array unallocated.
      CALL s%ALLOCATE(0, N_LAYER)
      CALL check_false(ALLOCATED(s%buildings), 'ntypes=0 allocates nothing')
   END SUBROUTINE test_stebbs_state_allocation

   SUBROUTINE test_anthroemis_state_defaults()
      TYPE(anthroEmis_STATE) :: s
      CALL start_case('anthroEmis_STATE default initialisation')
      CALL check_all_equal(s%HDD_id, 0.0D0, 'HDD_id')
      CALL check_all_equal([s%Fc, s%Fc_anthro, s%Fc_biogen, s%Fc_build, s%Fc_metab, &
                            s%Fc_photo, s%Fc_point, s%Fc_respi, s%Fc_traff], 0.0D0, 'CO2 flux terms')
      CALL check_false(s%iter_safe, 'iter_safe')
   END SUBROUTINE test_anthroemis_state_defaults

END PROGRAM test_state_init
