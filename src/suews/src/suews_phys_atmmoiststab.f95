! Main module following naming standard: matches filename
MODULE module_phys_atmmoiststab
   USE module_ctrl_const_mathconst, ONLY: pi
   USE module_ctrl_type, ONLY: atm_state, SUEWS_FORCING, SUEWS_CLOCK, SUEWS_STATE
   USE module_ctrl_const_physconst, ONLY: eps_fp, C2K, sec_per_day
   USE module_ctrl_error, ONLY: ErrorHint
   USE module_ctrl_error_state, ONLY: set_supy_error
   USE, INTRINSIC :: ieee_arithmetic, ONLY: ieee_is_finite, ieee_value, ieee_quiet_nan
   ! scheme codes, under the citation names used in the SELECT CASE blocks below
   USE module_ctrl_const_options, ONLY: &
      W16 => STABILITY_HOEGSTROM, & ! momentum: Ward et al (2016) based on {unstable: Dyer (1974) modified Hogstrom (1988); and stable: Van Ulden & Holtslag (1985)}; heat: see psi_heat_W16
      K75 => STABILITY_CAMPBELL_NORMAN, & ! Kondo (1975) adopted by Campbell & Norman eqn 7.26 p 97
      B71 => STABILITY_BUSINGER_HOEGSTROM, & ! Businger et al (1971) modifed  Hogstrom (1988)
      J12 => STABILITY_CHENG_BRUTSAERT ! Cheng and Brutsaert (2005)
   IMPLICIT NONE
   PRIVATE :: invalid_stability_zl, blend_psi_G00, blend_phi_G00, psi_mom_P70
   REAL(KIND(1D0)), PARAMETER :: neut_limit = 1.E-4 !Limit for neutral stability
   ! convective constants of Grachev et al. (2000), sect. 3.2 (p 504)
   REAL(KIND(1D0)), PARAMETER, PRIVATE :: AM_G00 = 10 ! momentum
   REAL(KIND(1D0)), PARAMETER, PRIVATE :: AH_G00 = 34 ! heat
   REAL(KIND(1D0)), PARAMETER :: k = 0.4 !Von Karman's contant
   REAL(KIND(1D0)), PARAMETER :: grav = 9.80665 !g - gravity - physics today august 1987
   ! Under-relaxation of (z-d)/L and w_f between outer surface-temperature passes
   REAL(KIND(1D0)), PARAMETER :: PASS_RELAX = 0.3D0 ! factor at the start of a timestep [-]
   REAL(KIND(1D0)), PARAMETER :: PASS_RELAX_SHRINK = 0.7D0 ! applied each time the change turns round [-]

   REAL(KIND(1D0)), PARAMETER :: ZL_WRONG_SIDE = 0.01D0 ! change in (z-d)/L that counts when its sign flips [-]

   ! Damping of one quantity within a timestep; the caller owns it and starts every
   ! timestep from the defaults
   TYPE :: dts_pass_damping
      REAL(KIND(1D0)) :: factor = PASS_RELAX ! part of the change that is taken [-]
      REAL(KIND(1D0)) :: change = 0.0D0 ! new minus previous value in the last pass
   END TYPE dts_pass_damping
   TYPE :: dts_stability_damping
      TYPE(dts_pass_damping) :: zl ! (z-d)/L [-]
      TYPE(dts_pass_damping) :: w_f ! free-convection velocity [m s-1]
   END TYPE dts_stability_damping

   ! (z-d)/L solve in cal_Stab (#1962)
   REAL(KIND(1D0)), PARAMETER :: ZL_STABLE_MAX = 0.5D0 ! stable clip [-]
   REAL(KIND(1D0)), PARAMETER :: ZL_UNSTABLE_MIN = -2.0D0 ! unstable clip [-]
   REAL(KIND(1D0)), PARAMETER :: ZL_SCAN_MIN = 1.0D-9 ! smallest |(z-d)/L| scanned [-]
   INTEGER, PARAMETER :: N_ZL_SCAN = 60 ! geometric scan points up to the clip
   REAL(KIND(1D0)), PARAMETER :: ZL_SOLVE_TOL = 1.0D-12 ! residual and bracket tolerance [-]
   INTEGER, PARAMETER :: MAX_ZL_SOLVE = 200 ! false-position iterations
   REAL(KIND(1D0)), PARAMETER :: ZL_NEUTRAL = 1.0D-12 ! |(z-d)/L| treated as neutral [-]

CONTAINS
   PURE SUBROUTINE relax_pass(value_prev, value_new, damping, value_relaxed)
      ! Under-relaxed (z-d)/L or w_f for the next outer surface-temperature pass.
      ! Fed straight back, the flux -> (z-d)/L -> RA -> QE -> residual QH map can
      ! two-cycle near QH = 0 (one pass unstable, the next on the stable clip),
      ! most often on near-neutral nights. Moving only part of the way towards
      ! the new solve damps that cycle; a fixed point of the plain map is still
      ! a fixed point here.
      ! Near the stable fold the solve itself jumps (from a small (z-d)/L to the
      ! clip as the downward flux grows), and there may be no consistent value
      ! to converge to: a fixed factor then keeps stepping across the jump. The
      ! factor therefore shrinks each time the new value lies on the other side of
      ! the previous one than it did a pass before, so the iterate settles at the
      ! jump. While it keeps moving one way the factor stays as it is: a small
      ! factor would make the step small enough to pass the convergence test far
      ! from the solution, even with (z-d)/L of the wrong sign for the heat flux.
      REAL(KIND(1D0)), INTENT(IN) :: value_prev ! value used in the previous pass
      REAL(KIND(1D0)), INTENT(IN) :: value_new ! value from this pass's heat flux
      TYPE(dts_pass_damping), INTENT(INOUT) :: damping ! of this quantity in this timestep
      REAL(KIND(1D0)), INTENT(OUT) :: value_relaxed
      REAL(KIND(1D0)) :: change

      change = value_new - value_prev
      IF (change*damping%change < 0.0D0) damping%factor = damping%factor*PASS_RELAX_SHRINK
      damping%change = change
      value_relaxed = value_prev + damping%factor*change
   END SUBROUTINE relax_pass

   PURE FUNCTION wrong_side_of_neutral(zl, damping) RESULT(is_wrong)
      ! Whether the heat flux of the last pass asks for a (z-d)/L of the other sign
      ! than the relaxed one, by more than an iterate that closes in on neutral does.
      REAL(KIND(1D0)), INTENT(IN) :: zl ! relaxed (z-d)/L after this pass [-]
      TYPE(dts_pass_damping), INTENT(IN) :: damping ! of (z-d)/L after this pass
      LOGICAL :: is_wrong
      REAL(KIND(1D0)) :: zl_solved

      zl_solved = zl + (1.0D0 - damping%factor)*damping%change
      is_wrong = zl*zl_solved < 0.0D0 .AND. ABS(damping%change) > ZL_WRONG_SIDE
   END FUNCTION wrong_side_of_neutral

   PURE FUNCTION free_convection_velocity(qh_kin, Temp_C, zzd) RESULT(w_f)
      ! Free-convection velocity scale w_f = (g/T H zzd)**(1/3) [m s-1].
      ! It stands for the convective eddies that keep exchanging heat when the
      ! mean wind is light; zero when the kinematic heat flux is not upward.
      REAL(KIND(1D0)), INTENT(IN) :: qh_kin ! kinematic sensible heat flux QH/(rho cp) [K m s-1]
      REAL(KIND(1D0)), INTENT(IN) :: Temp_C ! air temperature [degC]
      REAL(KIND(1D0)), INTENT(IN) :: zzd ! height above the displacement height [m]
      REAL(KIND(1D0)) :: w_f

      w_f = (MAX(0.0D0, grav/(Temp_C + C2K)*qh_kin*zzd))**(1.0D0/3.0D0)
   END FUNCTION free_convection_velocity

   PURE SUBROUTINE relax_free_convection(w_f_prev, w_f_new, i_pass, apply_relaxation, damping, w_f)
      ! w_f for this outer pass. w_f responds to the pass heat flux as QH**(1/3),
      ! whose slope is unbounded as QH -> 0+, so fed straight back it can
      ! two-cycle across QH = 0 on weak-flux steps. It is therefore under-relaxed
      ! like (z-d)/L, with a factor of its own; the first pass of a timestep and an
      ! unrelaxed call take the new value as it is.
      REAL(KIND(1D0)), INTENT(IN) :: w_f_prev ! w_f accepted on the previous pass [m s-1]
      REAL(KIND(1D0)), INTENT(IN) :: w_f_new ! w_f from this pass's heat flux [m s-1]
      INTEGER, INTENT(IN) :: i_pass ! outer pass number within the timestep [-]
      LOGICAL, INTENT(IN) :: apply_relaxation ! .FALSE. for the undamped post-loop call
      TYPE(dts_pass_damping), INTENT(INOUT) :: damping ! of w_f in this timestep
      REAL(KIND(1D0)), INTENT(OUT) :: w_f

      IF (apply_relaxation .AND. i_pass > 1) THEN
         CALL relax_pass(w_f_prev, w_f_new, damping, w_f)
      ELSE
         w_f = w_f_new
      END IF
   END SUBROUTINE relax_free_convection


   SUBROUTINE SUEWS_update_atmState(clock, forcing, modState)
      TYPE(SUEWS_CLOCK), INTENT(IN) :: clock
      TYPE(SUEWS_FORCING), INTENT(IN) :: forcing
      TYPE(SUEWS_STATE), INTENT(INOUT) :: modState
      ! TYPE(atm_state), INTENT(inout) :: atmState
      ASSOCIATE (atmState => modState%atmState)

         ASSOCIATE ( &
            Temp_C => forcing%Temp_C, &
            pres => forcing%pres, &
            RH => forcing%RH, &
            dectime => clock%dectime, &
            dt_since_start => clock%timer%dt_since_start, &
            tstep => clock%timer%tstep, &
            Tair_av => atmState%Tair_av, &
            lv_J_kg => atmState%lv_J_kg, &
            lvS_J_kg => atmState%lv_s_j_kg, &
            es_hPa => atmState%es_hPa, &
            Ea_hPa => atmState%Ea_hPa, &
            VPd_hpa => atmState%VPd_hpa, &
            VPD_Pa => atmState%VPD_Pa, &
            dq => atmState%dq, &
            dens_dry => atmState%dens_dry, &
            avcp => atmState%av_cp, &
            avdens => atmState%av_density &
            )
            CALL cal_AtmMoist( &
               Temp_C, pres, RH, dectime, &
               lv_J_kg, lvS_J_kg, &
               es_hPa, Ea_hPa, VPd_hpa, VPD_Pa, dq, dens_dry, avcp, avdens)
            Tair_av = update_tair_av(Tair_av, dt_since_start, tstep, temp_c)

         END ASSOCIATE
      END ASSOCIATE

   END SUBROUTINE SUEWS_update_atmState

   FUNCTION update_tair_av(tair_av_prev, dt_since_start, tstep, temp_c) RESULT(tair_av_next)
      ! calculate mean air temperature of past 24 hours
      ! TS, 17 Sep 2019
      IMPLICIT NONE
      REAL(KIND(1D0)), INTENT(in) :: tair_av_prev
      REAL(KIND(1D0)), INTENT(in) :: temp_c
      INTEGER, INTENT(in) :: dt_since_start
      INTEGER, INTENT(in) :: tstep

      REAL(KIND(1D0)) :: tair_av_next

      REAL(KIND(1D0)) :: len_cal_s ! length of average period in seconds
      REAL(KIND(1D0)) :: temp_k ! temp in K

      ! determine the average period
      IF (dt_since_start > sec_per_day) THEN
         ! if simulation has been running over one day
         len_cal_s = sec_per_day
      ELSE
         ! if simulation has been running less than one day
         len_cal_s = dt_since_start + tstep
      END IF
      temp_k = temp_c + C2K
      tair_av_next = tair_av_prev*(len_cal_s - tstep*1.)/len_cal_s + temp_k*tstep/len_cal_s

   END FUNCTION update_tair_av

   !.c!! For Lumps Version 2 - no stability calculations
   ! Latent heat of sublimation when air temperature below zero added. LJ Nov 2012
   ! explict interface added to all subroutines, TS 08 Aug 2017
   SUBROUTINE cal_AtmMoist( &
      Temp_C, Press_hPa, avRh, dectime, & ! input:
      lv_J_kg, lvS_J_kg, & ! output:
      es_hPa, Ea_hPa, VPd_hpa, VPD_Pa, dq, dens_dry, avcp, air_dens, &
      modState) ! optional: for thread-safe error logging
      USE module_ctrl_const_physconst, ONLY: C2K
      USE module_util_meteo, ONLY: &
         sat_vap_press_x, spec_heat_beer, &
         lat_vap, lat_vapSublim, spec_hum_def

      IMPLICIT NONE
      REAL(KIND(1D0)) :: vap_dens

      REAL(KIND(1D0)), INTENT(in) :: &
         Temp_C, &
         Press_hPa, &
         avRh, dectime
      REAL(KIND(1D0)), INTENT(out) :: &
         lv_J_kg, & !Latent heat of vaporization in [J kg-1]
         lvS_J_kg, & !Latent heat of sublimation in J/kg
         es_hPa, & !Saturation vapour pressure over water in hPa
         Ea_hPa, & !Vapour pressure of water in hPa
         VPd_hpa, & !vapour pressure deficit in hPa
         VPD_Pa, & !vapour pressure deficit in Pa
         dq, & !Specific humidity deficit in g/kg
         dens_dry, & !Vap density or absolute humidity [kg m-3]
         avcp, & !specific heat capacity in J kg-1 K-1
         air_dens !Air density in kg/m3
      TYPE(SUEWS_STATE), INTENT(INOUT), OPTIONAL :: modState

      REAL(KIND(1D0)), PARAMETER :: &
         !  comp          = 0.9995, &
         !  epsil         = 0.62197,&           !ratio molecular weight of water vapor/dry air (kg/mol/kg/mol)
         !  epsil_gkg     = 621.97, &           !ratio molecular weight of water vapor/dry air in g/kg
         !  dry_gas       = 8.31451,&           !Dry gas constant (J/k/mol)
         !  gas_ct_wat    = 461.05,&            !Gas constant for water (J/kg/K)
         !  molar         = 0.028965,&          !Dry air molar fraction in kg/mol
         !  molar_wat_vap = 0.0180153,&         !Molar fraction of water vapor in kg/mol
         gas_ct_dry = 8.31451/0.028965, & !j/kg/k=dry_gas/molar
         gas_ct_wv = 8.31451/0.0180153 !j/kg/k=dry_gas/molar_wat_vap
      !  waterDens     = 999.8395            !Density of water in 0 cel deg
      INTEGER, PARAMETER :: from = 1

      !Saturation vapour pressure over water in hPa
      es_hPa = sat_vap_press_x(Temp_C, Press_hPa, from, dectime) ! dectime is more or less unnecessary here

      !Vapour pressure of water in hPa
      Ea_hPa = avRh/100*es_hPa

      ! if(debug.and.dectime>55.13.and.dectime<55.2)write(35,*)'%',Temp_C

      VPd_hpa = es_hPa - ea_hpa !vapour pressure deficit in hPa
      VPD_Pa = (es_hPa*100) - (Ea_hPa*100) !vapour pressure deficit in Pa

      dq = spec_hum_def(vpd_hPa, Press_hPa) !Specific humidity deficit in g/kg

      !Vap density or absolute humidity         (kg/m3)
      vap_dens = (Ea_hPa*100/((Temp_C + C2K)*gas_ct_wv))

      !density Dry Air Beer(1990)        kg/m3
      dens_dry = ((Press_hPa - Ea_hPa)*100)/(gas_ct_dry*(C2K + Temp_C))

      !Air density in kg/m3
      air_dens = (Press_hPa*100)/(gas_ct_dry*(Temp_C + C2K))

      !Calculate specific heat capacity in J kg-1 K-1
      avcp = spec_heat_beer(Temp_C, avRh, vap_dens, dens_dry)

      !Latent heat of vaporization in [J kg-1]
      lv_J_kg = lat_vap(Temp_C, Ea_hPa, Press_hPa, avcp, dectime)

      !Latent heat of sublimation in J/kg
      IF (Temp_C < 0.000) THEN
         lvS_J_kg = lat_vapSublim(Temp_C, Ea_hPa, Press_hPa, avcp)
      ELSE
         lvS_J_kg = 2834000
      END IF
      !if(debug)write(*,*)lv_J_kg,Temp_C,'lv2'
      IF (press_hPa < 900) THEN
         CALL ErrorHint(46, 'Function LUMPS_cal_AtmMoist', press_hPa, -55.55D0, -55, modState)
      END IF
      RETURN
   END SUBROUTINE cal_AtmMoist

   !.c!! For Lumps Version 2 - no stability calculations
   !==========================================================
   !     Last change:
   !     TS   08 Aug 2017: added explicit interface
   !     TS   13 Jun 2017: corrections to the integral of stability functions
   !     MH   12 Apr 2017: Stable limit to exit do-loop
   !     LJ   25 Nov 2014: Limits for L
   !     LJ   19 Feb 2010
   !     SG   27 Mar 2000    4:44 pm
   !     ust - friction velocity
   !     L - monin obukhov stability length
   !       Van Ulden & Holtslag (1985) JCAM: 24: 1196-1207

   SUBROUTINE cal_Stab( &
      StabilityMethod, & ! input
      zzd, & !Active measurement height (meas. height-displac. height)
      z0m, & !Aerodynamic roughness length
      zdm, & !Displacement height
      avU1, & !Average wind speed
      Temp_C, & !Air temperature
      QH_init, & !sensible heat flux [W m-2]
      avdens, & ! air density
      avcp, & ! heat capacity of air
      L_MOD, & !Obukhov length! output:
      TStar, & !T*
      UStar, & !Friction velocity
      zL, & !Stability scale
      modState) ! optional: for thread-safe error logging
      USE module_ctrl_const_physconst, ONLY: C2K
      USE module_ctrl_error_state, ONLY: supy_error_flag
      IMPLICIT NONE
      INTEGER, INTENT(in) :: StabilityMethod

      REAL(KIND(1D0)), INTENT(in) :: zzd !Active measurement height (meas. height-displac. height)
      REAL(KIND(1D0)), INTENT(in) :: z0m !Aerodynamic roughness length
      REAL(KIND(1D0)), INTENT(in) :: zdm !Displacement height
      REAL(KIND(1D0)), INTENT(in) :: avU1 !Average wind speed
      REAL(KIND(1D0)), INTENT(in) :: Temp_C !Air temperature
      REAL(KIND(1D0)), INTENT(in) :: QH_init !sensible heat flux [W m-2]
      REAL(KIND(1D0)), INTENT(in) :: avdens ! air density [kg m-3]
      REAL(KIND(1D0)), INTENT(in) :: avcp ! volumetric heat capacity [J m-3 K-1]

      REAL(KIND(1D0)), INTENT(out) :: L_MOD !Obukhov length
      REAL(KIND(1D0)), INTENT(out) :: TStar !T*
      REAL(KIND(1D0)), INTENT(out) :: UStar !Friction velocity
      REAL(KIND(1D0)), INTENT(out) :: zL ! Stability scale
      TYPE(SUEWS_STATE), INTENT(INOUT), OPTIONAL :: modState
      ! REAL(KIND(1d0)),INTENT(out)::psim   !Stability function of momentum

      REAL(KIND(1D0)) :: G_T_K, &
                         KUZ, &
                         H_init, &
                         h
      INTEGER, PARAMETER :: notUsedI = -55

      LOGICAL, PARAMETER :: debug = .FALSE.

      ! A non-finite input would make every residual NaN; the bracket would then
      ! never close and the solve would return a clip, hiding the fault.
      IF (.NOT. (ieee_is_finite(QH_init) .AND. ieee_is_finite(avU1) .AND. ieee_is_finite(Temp_C) &
                 .AND. ieee_is_finite(zzd) .AND. ieee_is_finite(z0m))) THEN
         CALL set_supy_error(110, &
                             'cal_Stab: non-finite sensible heat flux, wind speed, air temperature, '// &
                             'height or roughness length passed to the (z-d)/L solve')
         L_MOD = -999.0D0
         TStar = -999.0D0
         UStar = -999.0D0
         zL = -999.0D0
         RETURN
      END IF

      !Kinematic sensible heat flux [K m s-1] used to calculate friction velocity
      H_init = QH_init/(avdens*avcp)

      IF (debug) WRITE (*, *) StabilityMethod, z0m, avU1, H_init, UStar, L_MOD
      G_T_K = (Grav/(Temp_C + C2K))*k !gravity constant/(Temperature*Von Karman Constant)
      KUZ = k*AvU1 !Von Karman constant*mean wind speed
      IF (zzd < 0) THEN
         CALL ErrorHint(32, &
                        'Windspeed Ht too low relative to zdm [Stability calc]- values [z-zdm, zdm]', &
                        Zzd, zdm, notUsedI, modState)
         IF (supy_error_flag()) RETURN
      END IF

      IF (LOG(zzd/z0m) < 0.001000) THEN
         ! PRINT*, 1/(z0m-z0m)
         CALL ErrorHint(17, 'In stability subroutine, (z-zd) < z0.', zzd, z0m, notUsedI, modState)
         IF (supy_error_flag()) RETURN
      END IF

      H = H_init
      IF (ABS(H) <= eps_fp) THEN
         zL = 0.0D0
         H = 0.0D0
      ELSE IF (H < 0.0D0) THEN
         zL = solve_zl_branch(1.0D0, ZL_STABLE_MAX)
      ELSE
         zL = -solve_zl_branch(-1.0D0, -ZL_UNSTABLE_MIN)
      END IF
      CALL stability_scales(StabilityMethod, zzd, z0m, avU1, H, zL, L_MOD, UStar, TStar)

   CONTAINS

      FUNCTION zl_residual(sgn, mag) RESULT(g)
         ! g = |(z-d)/L implied by u*(zL)| - |zL| at zL = sgn*mag  [-]
         ! A root of g is a (z-d)/L consistent with H; g > 0 means the
         ! implied stability is larger than the trial value.
         REAL(KIND(1D0)), INTENT(IN) :: sgn, mag
         REAL(KIND(1D0)) :: g
         REAL(KIND(1D0)) :: z, us, pm, pm0

         z = sgn*mag
         pm = stab_psi_mom(StabilityMethod, z)
         pm0 = stab_psi_mom(StabilityMethod, z*z0m/zzd)
         us = MAX(1.0D-12, KUZ/(LOG(Zzd/z0m) - pm + pm0))
         ! implied (z-d)/L = zzd*G_T_K*TStar/u*^2 with TStar = -H/u*
         g = sgn*(-zzd*G_T_K*H/us**3) - mag
      END FUNCTION zl_residual

      FUNCTION solve_zl_branch(sgn, mag_max) RESULT(mag)
         ! Magnitude of (z-d)/L on one stability branch, in (0, mag_max].
         ! Takes the root nearest neutral (the branch continuous with
         ! neutral); if the residual stays positive up to the clip, there is
         ! no consistent value inside the clip and the clip is returned.
         ! Replaces a fixed-point loop that stopped on a small step, which
         ! near the stable fold stopped short of its solution (#1962).
         REAL(KIND(1D0)), INTENT(IN) :: sgn, mag_max
         REAL(KIND(1D0)) :: mag
         REAL(KIND(1D0)) :: a, b, ga, gb, c, gc
         REAL(KIND(1D0)) :: x(0:N_ZL_SCAN), g(0:N_ZL_SCAN)
         INTEGER :: j, side

         ! Retain samples so a positive sampled minimum can reveal two roots
         ! hidden in one cell. Only such minima need the more expensive search.
         x(0) = 0.0D0
         g(0) = zl_residual(sgn, x(0))
         DO j = 1, N_ZL_SCAN
            x(j) = ZL_SCAN_MIN*(mag_max/ZL_SCAN_MIN)**(REAL(j - 1, KIND(1D0))/(N_ZL_SCAN - 1))
            IF (j == N_ZL_SCAN) x(j) = mag_max
            g(j) = zl_residual(sgn, x(j))
            a = x(j - 1)
            ga = g(j - 1)
            b = x(j)
            gb = g(j)
            IF (gb <= 0.0D0) EXIT
            IF (j >= 2) THEN
               IF ((g(j - 1) < g(j - 2) .AND. g(j - 1) <= g(j)) .OR. &
                   (j == N_ZL_SCAN .AND. g(j) < g(j - 1))) THEN
                  CALL minimum_zl_residual(sgn, x(j - 2), x(j), b, gb)
                  a = x(j - 2)
                  ga = g(j - 2)
                  IF (gb <= 0.0D0) EXIT
               END IF
            END IF
         END DO
         IF (gb > 0.0D0) THEN
            mag = mag_max ! no root inside the clip
            RETURN
         END IF

         ! Illinois false position on [a, b], ga > 0 >= gb
         side = 0
         mag = b
         DO j = 1, MAX_ZL_SOLVE
            c = (a*gb - b*ga)/(gb - ga)
            gc = zl_residual(sgn, c)
            mag = c
            IF (ABS(gc) <= ZL_SOLVE_TOL .OR. b - a <= ZL_SOLVE_TOL) EXIT
            IF (gc > 0.0D0) THEN
               a = c
               ga = gc
               IF (side == 1) gb = 0.5D0*gb
               side = 1
            ELSE
               b = c
               gb = gc
               IF (side == -1) ga = 0.5D0*ga
               side = -1
            END IF
         END DO
      END FUNCTION solve_zl_branch

      SUBROUTINE minimum_zl_residual(sgn, left, right, xmin, gmin)
         ! Golden-section minimisation on the two cells around a sampled turn.
         REAL(KIND(1D0)), INTENT(IN) :: sgn, left, right
         REAL(KIND(1D0)), INTENT(OUT) :: xmin, gmin
         REAL(KIND(1D0)), PARAMETER :: GOLDEN = 0.6180339887498948482D0
         REAL(KIND(1D0)) :: lo, hi, c, d, gc, gd
         INTEGER :: j

         lo = left
         hi = right
         c = hi - GOLDEN*(hi - lo)
         d = lo + GOLDEN*(hi - lo)
         gc = zl_residual(sgn, c)
         gd = zl_residual(sgn, d)
         DO j = 1, MAX_ZL_SOLVE
            IF (hi - lo <= ZL_SOLVE_TOL) EXIT
            IF (gc < gd) THEN
               hi = d
               d = c
               gd = gc
               c = hi - GOLDEN*(hi - lo)
               gc = zl_residual(sgn, c)
            ELSE
               lo = c
               c = d
               gc = gd
               d = lo + GOLDEN*(hi - lo)
               gd = zl_residual(sgn, d)
            END IF
         END DO
         xmin = c
         gmin = gc
         IF (gd < gc) THEN
            xmin = d
            gmin = gd
         END IF
      END SUBROUTINE minimum_zl_residual

   END SUBROUTINE cal_Stab

   SUBROUTINE stability_scales(method, zzd, z0m, wind, heat_flux, zl, length, ustar, tstar)
      ! Derive all dependent scales from the accepted (possibly relaxed) zL.
      INTEGER, INTENT(IN) :: method
      REAL(KIND(1D0)), INTENT(IN) :: zzd, z0m, wind, heat_flux, zl
      REAL(KIND(1D0)), INTENT(OUT) :: length, ustar, tstar
      REAL(KIND(1D0)) :: pm, pm0

      IF (ABS(zl) <= ZL_NEUTRAL) THEN
         ! Neutral: a long but ordinary length (|z/L| = ZL_NEUTRAL), so z/L is
         ! effectively zero downstream, and heights or lengths multiplied by
         ! it stay finite. HUGE would overflow there.
         length = zzd/SIGN(ZL_NEUTRAL, zl)
      ELSE
         length = zzd/zl
      END IF
      pm = stab_psi_mom(method, zl)
      pm0 = stab_psi_mom(method, zl*z0m/zzd)
      ustar = MAX(1.0D-12, k*wind/(LOG(zzd/z0m) - pm + pm0))
      tstar = -heat_flux/ustar
   END SUBROUTINE stability_scales

   !==================================================================
   ! TS 20210208: restructure stability corrections funtions;
   !  - the previous implementations are kept down below for cross-validation

   ! integral form for momentum
   FUNCTION stab_psi_mom(StabilityMethod, ZL) RESULT(psim)
      IMPLICIT NONE

      REAL(KIND(1D0)) :: zl, psim
      INTEGER :: StabilityMethod
      CHARACTER(LEN=160) :: message

      SELECT CASE (StabilityMethod)
      CASE (W16)
         psim = psi_mom_W16(ZL)

      CASE (J12)
         psim = psi_mom_J12(ZL)

      CASE (K75)
         psim = psi_mom_K75(ZL)

      CASE (B71)
         psim = psi_mom_B71(ZL)

      CASE DEFAULT
         WRITE (message, '(A,I0,A)') 'stab_psi_mom: stability=', StabilityMethod, &
            ' is reserved or unsupported; use 3 (recommended), 2 or 4.'
         CALL set_supy_error(107, TRIM(message))
         ! Neutral value keeps callers finite until the driver reports the error.
         psim = 0.0D0
         RETURN
      END SELECT

   END FUNCTION

   ! integral form for heat
   FUNCTION stab_psi_heat(StabilityMethod, ZL) RESULT(psih)
      IMPLICIT NONE

      REAL(KIND(1D0)) :: zl, psih
      INTEGER :: StabilityMethod
      CHARACTER(LEN=160) :: message

      SELECT CASE (StabilityMethod)
      CASE (W16)
         psih = psi_heat_W16(ZL)

      CASE (J12)
         psih = psi_heat_J12(ZL)

      CASE (K75)
         psih = psi_heat_K75(ZL)

      CASE (B71)
         psih = psi_heat_B71(ZL)

      CASE DEFAULT
         WRITE (message, '(A,I0,A)') 'stab_psi_heat: stability=', StabilityMethod, &
            ' is reserved or unsupported; use 3 (recommended), 2 or 4.'
         CALL set_supy_error(107, TRIM(message))
         ! Neutral value keeps callers finite until the driver reports the error.
         psih = 0.0D0
         RETURN
      END SELECT

   END FUNCTION

   ! correction function for momentum
   FUNCTION stab_phi_mom(StabilityMethod, ZL) RESULT(phim)
      IMPLICIT NONE

      REAL(KIND(1D0)) :: zl, phim
      INTEGER :: StabilityMethod
      CHARACTER(LEN=160) :: message

      SELECT CASE (StabilityMethod)
      CASE (W16)
         ! W16 only has psi forms; its RSL phi formulation needs review (GH#1784).
         CALL set_supy_error(108, &
            'stab_phi_mom: stability=2 (W16) has no phi implementation for RSL; ' // &
            'use stability=3 or 4, or roughness_sublayer=0 (MOST).')
         phim = 1.0D0
         RETURN

      CASE (J12)
         phim = phi_mom_J12(zl)

      CASE (K75)
         phim = phi_mom_K75(zl)

      CASE (B71)
         phim = phi_mom_B71(zl)

      CASE DEFAULT
         WRITE (message, '(A,I0,A)') 'stab_phi_mom: stability=', StabilityMethod, &
            ' is reserved or unsupported; use 3 (recommended) or 4.'
         CALL set_supy_error(107, TRIM(message))
         ! Neutral value keeps callers finite until the driver reports the error.
         phim = 1.0D0
         RETURN
      END SELECT

   END FUNCTION

   ! correction function for heat
   FUNCTION stab_phi_heat(StabilityMethod, ZL) RESULT(phih)
      IMPLICIT NONE

      REAL(KIND(1D0)) :: zl, phih
      INTEGER :: StabilityMethod
      CHARACTER(LEN=160) :: message

      SELECT CASE (StabilityMethod)
      CASE (W16)
         ! W16 only has psi forms; its RSL phi formulation needs review (GH#1784).
         CALL set_supy_error(108, &
            'stab_phi_heat: stability=2 (W16) has no phi implementation for RSL; ' // &
            'use stability=3 or 4, or roughness_sublayer=0 (MOST).')
         phih = 1.0D0
         RETURN

      CASE (J12)
         phih = phi_heat_J12(zl)

      CASE (K75)
         phih = phi_heat_K75(zl)

      CASE (B71)
         phih = phi_heat_B71(zl)

      CASE DEFAULT
         WRITE (message, '(A,I0,A)') 'stab_phi_heat: stability=', StabilityMethod, &
            ' is reserved or unsupported; use 3 (recommended) or 4.'
         CALL set_supy_error(107, TRIM(message))
         ! Neutral value keeps callers finite until the driver reports the error.
         phih = 1.0D0
         RETURN
      END SELECT

   END FUNCTION

   FUNCTION invalid_stability_zl(proc_name, reason) RESULT(res)
      ! Record fatal error 112 and return quiet NaN so neither uninitialised
      ! locals nor plausible finite fallbacks leak downstream (GH#2171).
      CHARACTER(LEN=*), INTENT(IN) :: proc_name
      CHARACTER(LEN=*), INTENT(IN) :: reason
      REAL(KIND(1D0)) :: res

      CALL set_supy_error(112, TRIM(proc_name)//': '//TRIM(reason))
      res = ieee_value(0.0D0, ieee_quiet_nan)
   END FUNCTION invalid_stability_zl

   ! ------------------------------------
   ! Jimenez et al. (2012) forms for WRF
   ! https://doi.org/10.1175/mwr-d-11-00056.1
   FUNCTION psi_mom_J12(ZL) RESULT(psim)
      ! Jimenez et al. (2012), eqn 17 and 18
      REAL(KIND(1D0)), PARAMETER :: a = 6.1
      REAL(KIND(1D0)), PARAMETER :: b = 2.5
      REAL(KIND(1D0)) :: zl, psim

      IF (.NOT. ieee_is_finite(zL)) THEN
         psim = invalid_stability_zl('psi_mom_J12', 'non-finite z/L')
      ELSEIF (ABS(zL) <= neut_limit) THEN
         psim = 0
      ELSEIF (zL < -neut_limit) THEN
         ! Jimenez et al. (2012), eqn 17
         psim = psi_mom_G00(zL)
      ELSEIF (zL > neut_limit) THEN
         ! Jimenez et al. (2012), eqn 18:
         ! Cheng and Brutsaert (2005)
         psim = psi_mom_CB05(zL)
      ELSE
         psim = invalid_stability_zl('psi_mom_J12', 'non-finite z/L')
      END IF

   END FUNCTION

   FUNCTION phi_mom_J12(ZL) RESULT(phim)
      ! not directly provided by J12
      ! equations below are derived from related original formulations
      REAL(KIND(1D0)) :: zl, phim

      IF (.NOT. ieee_is_finite(zL)) THEN
         phim = invalid_stability_zl('phi_mom_J12', 'non-finite z/L')
      ELSEIF (ABS(zL) <= neut_limit) THEN
         phim = 1
      ELSEIF (zL < -neut_limit) THEN
         ! derivative of eqn 17 in Jimenez et al. (2012)
         phim = phi_mom_G00(zL)
      ELSEIF (zL > neut_limit) THEN
         ! derivative of eqn 18 in Jimenez et al. (2012)
         phim = phi_mom_CB05(zL)
      ELSE
         phim = invalid_stability_zl('phi_mom_J12', 'non-finite z/L')
      END IF

   END FUNCTION

   FUNCTION psi_heat_J12(ZL) RESULT(psih)
      ! Jimenez et al. (2012), eqn 17 and 19
      REAL(KIND(1D0)) :: zl, psih

      IF (.NOT. ieee_is_finite(zL)) THEN
         psih = invalid_stability_zl('psi_heat_J12', 'non-finite z/L')
      ELSEIF (ABS(zL) <= neut_limit) THEN
         psih = 0
      ELSEIF (zL < -neut_limit) THEN
         ! Jimenez et al. (2012), eqn 17
         psih = psi_heat_G00(ZL)
      ELSEIF (zL > neut_limit) THEN
         ! Jimenez et al. (2012), eqn 19:
         ! Cheng and Brutsaert (2005)
         psih = psi_heat_CB05(ZL)
      ELSE
         psih = invalid_stability_zl('psi_heat_J12', 'non-finite z/L')
      END IF

   END FUNCTION

   FUNCTION phi_heat_J12(ZL) RESULT(phih)
      REAL(KIND(1D0)) :: zl, phih

      IF (.NOT. ieee_is_finite(zL)) THEN
         phih = invalid_stability_zl('phi_heat_J12', 'non-finite z/L')
      ELSEIF (ABS(zL) <= neut_limit) THEN
         phih = 1
      ELSEIF (zL < -neut_limit) THEN
         phih = phi_heat_G00(ZL)
      ELSEIF (zL > neut_limit) THEN
         phih = phi_heat_CB05(ZL)
      ELSE
         phih = invalid_stability_zl('phi_heat_J12', 'non-finite z/L')
      END IF

   END FUNCTION
   ! ------------------------------------

   ! ------------------------------------
   ! Grachev et al. (2000) forms
   ! https://doi.org/10.1023/a:1002452529672
   ! !ONLY DEFINED FOR UNSTABLE CONDITIONS!
   ! used in J12 under unstable conditions
   !
   ! psi blends a near-neutral (Kansas) part and a convective part (eqn 18), and phi
   ! follows from that psi by definition (eqn 15), so the two always agree.
   ! The convective constants were found by matching a Kansas part with a coefficient of 16
   ! (sect. 3.2), so that part is Paulson (1970), as in Jimenez et al. (2012), and not B71.
   ! For heat it is the unstable branch of K75.
   FUNCTION psi_mom_G00(ZL) RESULT(psim)
      ! Grachev et al. (2000), eqn 18
      REAL(KIND(1D0)) :: zl, psim

      IF (.NOT. ieee_is_finite(zL)) THEN
         psim = invalid_stability_zl('psi_mom_G00', 'non-finite z/L')
      ELSEIF (ABS(zL) <= neut_limit) THEN
         psim = 0
      ELSEIF (zL < -neut_limit) THEN
         psim = blend_psi_G00(zL, psi_mom_P70(zL), AM_G00)
      ELSE
         psim = invalid_stability_zl('psi_mom_G00', 'stable z/L > neut_limit outside unstable/neutral G00 domain')
      END IF

   END FUNCTION

   FUNCTION psi_heat_G00(ZL) RESULT(psih)
      ! Grachev et al. (2000), eqn 18
      REAL(KIND(1D0)) :: zl, psih

      IF (.NOT. ieee_is_finite(zL)) THEN
         psih = invalid_stability_zl('psi_heat_G00', 'non-finite z/L')
      ELSEIF (ABS(zL) <= neut_limit) THEN
         psih = 0
      ELSEIF (zL < -neut_limit) THEN
         psih = blend_psi_G00(zL, psi_heat_K75(zL), AH_G00)
      ELSE
         psih = invalid_stability_zl('psi_heat_G00', 'stable z/L > neut_limit outside unstable/neutral G00 domain')
      END IF

   END FUNCTION

   FUNCTION phi_mom_G00(ZL) RESULT(phim)
      ! Grachev et al. (2000), eqn 15 applied to eqn 18
      REAL(KIND(1D0)) :: zl, phim

      IF (.NOT. ieee_is_finite(zL)) THEN
         phim = invalid_stability_zl('phi_mom_G00', 'non-finite z/L')
      ELSEIF (ABS(zL) <= neut_limit) THEN
         phim = 1
      ELSEIF (zL < -neut_limit) THEN
         phim = blend_phi_G00(zL, psi_mom_P70(zL), phi_mom_K75(zL), AM_G00)
      ELSE
         phim = invalid_stability_zl('phi_mom_G00', 'stable z/L > neut_limit outside unstable/neutral G00 domain')
      END IF

   END FUNCTION

   FUNCTION phi_heat_G00(ZL) RESULT(phih)
      ! Grachev et al. (2000), eqn 15 applied to eqn 18
      REAL(KIND(1D0)) :: zl, phih

      IF (.NOT. ieee_is_finite(zL)) THEN
         phih = invalid_stability_zl('phi_heat_G00', 'non-finite z/L')
      ELSEIF (ABS(zL) <= neut_limit) THEN
         phih = 1
      ELSEIF (zL < -neut_limit) THEN
         phih = blend_phi_G00(zL, psi_heat_K75(zL), phi_heat_K75(zL), AH_G00)
      ELSE
         phih = invalid_stability_zl('phi_heat_G00', 'stable z/L > neut_limit outside unstable/neutral G00 domain')
      END IF

   END FUNCTION

   FUNCTION blend_psi_G00(ZL, psi_k, ax) RESULT(psi)
      ! Grachev et al. (2000), eqn 18: weights of 1 (Kansas part) and zL**2 (convective part)
      REAL(KIND(1D0)), INTENT(IN) :: zl
      REAL(KIND(1D0)), INTENT(IN) :: psi_k ! Kansas part
      REAL(KIND(1D0)), INTENT(IN) :: ax ! convective constant
      REAL(KIND(1D0)) :: psi

      psi = (psi_k + zL**2*psi_conv(zL, ax))/(1 + zL**2)

   END FUNCTION

   FUNCTION blend_phi_G00(ZL, psi_k, phi_k, ax) RESULT(phi)
      ! phi = 1 - zL*d(psi)/d(zL) (Grachev et al. 2000, eqn 15) of the psi in blend_psi_G00.
      ! The second term comes from the weights changing with zL.
      REAL(KIND(1D0)), INTENT(IN) :: zl
      REAL(KIND(1D0)), INTENT(IN) :: psi_k, phi_k ! Kansas part
      REAL(KIND(1D0)), INTENT(IN) :: ax ! convective constant
      REAL(KIND(1D0)) :: phi

      phi = (phi_k + zL**2*phi_conv(zL, ax))/(1 + zL**2) &
            - 2*zL**2*(psi_conv(zL, ax) - psi_k)/(1 + zL**2)**2

   END FUNCTION

   FUNCTION psi_conv(ZL, ax) RESULT(psiC)
      ! Grachev et al. (2000), eqn 12: integral form of phi_conv, 0 at zL = 0.
      ! Two misprints to keep out of here: eqn 12 has a second LN in place of ATAN (compare
      ! eqn 8 and the constant in eqn 13), and Jimenez et al. (2012, p 903) print the terms
      ! as "y**2 + y + 1/3" and "2*y + 1/SQRT(3)", which gives 1.005 at zL = 0.
      REAL(KIND(1D0)), INTENT(IN) :: zl, ax
      REAL(KIND(1D0)) :: psiC, y
      REAL(KIND(1D0)), PARAMETER :: SQRT3 = SQRT(3D0)

      y = (1 - ax*zL)**(1/3D0)
      psiC = 1.5D0*LOG((y**2 + y + 1)/3) - SQRT3*ATAN((2*y + 1)/SQRT3) + pi/SQRT3

   END FUNCTION

   FUNCTION phi_conv(ZL, ax) RESULT(phiC)
      ! Grachev et al. (2000), eqn 11
      REAL(KIND(1D0)), INTENT(IN) :: zl, ax
      REAL(KIND(1D0)) :: phiC

      phiC = (1 - ax*zL)**(-1/3D0)

   END FUNCTION

   FUNCTION psi_mom_P70(ZL) RESULT(psim)
      ! Paulson (1970): integral form of the unstable phi_mom_K75, (1 - 16*zL)**(-1/4).
      ! psi_mom_K75 is an approximation of it (0.6*psi_heat_K75).
      ! Taken from Jimenez et al. (2012), eqn 13.
      REAL(KIND(1D0)), INTENT(IN) :: zl
      REAL(KIND(1D0)) :: psim, x

      x = (1 - 16*zL)**0.25D0
      psim = 2*LOG((1 + x)/2) + LOG((1 + x**2)/2) - 2*ATAN(x) + pi/2

   END FUNCTION

   ! ------------------------------------

   ! ------------------------------------
   ! Cheng and Brutsaert (2005) forms
   ! https://doi.org/10.1007/s10546-004-1425-4
   ! !ONLY DEFINED FOR STABLE CONDITIONS!
   FUNCTION psi_CB05(ZL, k1, k2) RESULT(psi)
      ! Cheng and Brutsaert (2005), eqn 21/23
      REAL(KIND(1D0)) :: zl, psi, k1, k2
      psi = -k1*LOG(zl + (1 + zl**k2)**(1/k2))
   END FUNCTION

   FUNCTION psi_mom_CB05(ZL) RESULT(psim)
      ! Cheng and Brutsaert (2005), eqn 21
      REAL(KIND(1D0)), PARAMETER :: a = 6.1
      REAL(KIND(1D0)), PARAMETER :: b = 2.5
      REAL(KIND(1D0)) :: zl, psim

      IF (.NOT. ieee_is_finite(zL)) THEN
         psim = invalid_stability_zl('psi_mom_CB05', 'non-finite z/L')
      ELSEIF (ABS(zL) <= neut_limit) THEN
         psim = 0
      ELSEIF (zL > neut_limit) THEN
         psim = psi_CB05(ZL, a, b)
      ELSE
         psim = invalid_stability_zl('psi_mom_CB05', 'unstable z/L < -neut_limit outside stable/neutral CB05 domain')
      END IF

   END FUNCTION

   FUNCTION psi_heat_CB05(ZL) RESULT(psih)
      ! Cheng and Brutsaert (2005), eqn 23
      REAL(KIND(1D0)), PARAMETER :: c = 5.3
      REAL(KIND(1D0)), PARAMETER :: d = 1.1
      REAL(KIND(1D0)) :: zl, psih

      IF (.NOT. ieee_is_finite(zL)) THEN
         psih = invalid_stability_zl('psi_heat_CB05', 'non-finite z/L')
      ELSEIF (ABS(zL) <= neut_limit) THEN
         psih = 0
      ELSEIF (zL > neut_limit) THEN
         psih = psi_CB05(ZL, c, d)
      ELSE
         psih = invalid_stability_zl('psi_heat_CB05', 'unstable z/L < -neut_limit outside stable/neutral CB05 domain')
      END IF

   END FUNCTION

   FUNCTION phi_CB05(ZL, k1, k2) RESULT(phi)
      ! Cheng and Brutsaert (2005), eqn 22/24
      REAL(KIND(1D0)) :: zl, phi, k1, k2, zlk2
      zlk2 = zl**k2
      phi = 1 + k1*( &
            (zl + zlk2*(1 + zlk2)**((1 - k2)/k2)) &
            /(zl + (1 + zlk2)**(1/k2)) &
            )
   END FUNCTION

   FUNCTION phi_mom_CB05(ZL) RESULT(phim)
      ! Cheng and Brutsaert (2005), eqn 22
      REAL(KIND(1D0)), PARAMETER :: a = 6.1
      REAL(KIND(1D0)), PARAMETER :: b = 2.5
      REAL(KIND(1D0)) :: zl, phim

      IF (.NOT. ieee_is_finite(zL)) THEN
         phim = invalid_stability_zl('phi_mom_CB05', 'non-finite z/L')
      ELSEIF (ABS(zL) <= neut_limit) THEN
         phim = 1
      ELSEIF (zL > neut_limit) THEN
         phim = phi_CB05(ZL, a, b)
      ELSE
         phim = invalid_stability_zl('phi_mom_CB05', 'unstable z/L < -neut_limit outside stable/neutral CB05 domain')
      END IF

   END FUNCTION

   FUNCTION phi_heat_CB05(ZL) RESULT(phih)
      ! Cheng and Brutsaert (2005), eqn 24
      REAL(KIND(1D0)), PARAMETER :: c = 5.3
      REAL(KIND(1D0)), PARAMETER :: d = 1.1
      REAL(KIND(1D0)) :: zl, phih, zld

      IF (.NOT. ieee_is_finite(zL)) THEN
         phih = invalid_stability_zl('phi_heat_CB05', 'non-finite z/L')
      ELSEIF (ABS(zL) <= neut_limit) THEN
         phih = 1
      ELSEIF (zL > neut_limit) THEN
         zld = zl**d
         phih = phi_CB05(ZL, c, d)
      ELSE
         phih = invalid_stability_zl('phi_heat_CB05', 'unstable z/L < -neut_limit outside stable/neutral CB05 domain')
      END IF

   END FUNCTION
   ! ------------------------------------

   ! ------------------------------------
   ! Kondo (1975) forms
   ! https://doi.org/10.1007/bf00232256
   FUNCTION phi_mom_K75(ZL) RESULT(phim)
      ! Kondo (1975) adopted by Campbell & Norman eqn 7.22 and 7.23 p 97
      REAL(KIND(1D0)) :: zl, phim

      IF (.NOT. ieee_is_finite(zL)) THEN
         phim = invalid_stability_zl('phi_mom_K75', 'non-finite z/L')
      ELSEIF (ABS(zL) <= neut_limit) THEN
         phim = 1
      ELSEIF (zL < -neut_limit) THEN
         phim = 1/(1 - 16*zl)**.25
      ELSEIF (zL > neut_limit) THEN
         phim = 1 + 6*zl/(1 + zL)
      ELSE
         phim = invalid_stability_zl('phi_mom_K75', 'non-finite z/L')
      END IF

   END FUNCTION

   FUNCTION phi_heat_K75(ZL) RESULT(phih)
      ! Kondo (1975) adopted by Campbell & Norman eqn 7.22 and 7.23 p 97
      REAL(KIND(1D0)) :: zl, phih

      IF (.NOT. ieee_is_finite(zL)) THEN
         phih = invalid_stability_zl('phi_heat_K75', 'non-finite z/L')
      ELSEIF (ABS(zL) <= neut_limit) THEN
         phih = 1
      ELSEIF (zL < -neut_limit) THEN
         phih = phi_mom_K75(zl)**2
      ELSEIF (zL > neut_limit) THEN
         phih = phi_mom_K75(ZL)
      ELSE
         phih = invalid_stability_zl('phi_heat_K75', 'non-finite z/L')
      END IF

   END FUNCTION

   FUNCTION psi_mom_K75(ZL) RESULT(psim)
      ! Kondo (1975) adopted by Campbell & Norman eqn 7.26 and 7.27 p 97
      REAL(KIND(1D0)) :: zl, psim

      IF (.NOT. ieee_is_finite(zL)) THEN
         psim = invalid_stability_zl('psi_mom_K75', 'non-finite z/L')
      ELSEIF (ABS(zL) <= neut_limit) THEN
         psim = 0
      ELSEIF (zL < -neut_limit) THEN
         psim = 0.6*psi_heat_K75(ZL)
      ELSEIF (zL > neut_limit) THEN
         psim = psi_heat_K75(ZL)
      ELSE
         psim = invalid_stability_zl('psi_mom_K75', 'non-finite z/L')
      END IF

   END FUNCTION

   FUNCTION psi_heat_K75(ZL) RESULT(psih)
      ! Kondo (1975) adopted by Campbell & Norman eqn 7.26 and 7.27 p 97
      REAL(KIND(1D0)) :: zl, psih

      IF (.NOT. ieee_is_finite(zL)) THEN
         psih = invalid_stability_zl('psi_heat_K75', 'non-finite z/L')
      ELSEIF (ABS(zL) <= neut_limit) THEN
         psih = 0
      ELSEIF (zL < -neut_limit) THEN
         psih = (2)*LOG((1 + (1 - 16*zl)**0.5)/2)
      ELSEIF (zL > neut_limit) THEN
         psih = (-6)*LOG(1 + zl)
      ELSE
         psih = invalid_stability_zl('psi_heat_K75', 'non-finite z/L')
      END IF

   END FUNCTION
   ! ------------------------------------

   ! ------------------------------------
   ! Businger et al. (1971) modified by Hogstrom (1988)
   ! DOI: https://doi.org/10.1007/bf00119875
   !
   ! Heat uses the forms with a neutral value of 1 (Hogstrom 1988, p 77), not those of
   ! Table VII with 0.95: a neutral value other than 1 also multiplies LOG(z/z0) in the
   ! heat profile (Businger et al. 1971, eqn 30), and the callers do not do that (GH#3353).
   FUNCTION phi_mom_B71(ZL) RESULT(phim)
      ! Businger et al. (1971)
      ! modified by Hogstrom (1988): see Table VI
      REAL(KIND(1D0)) :: zl, phim

      IF (.NOT. ieee_is_finite(zL)) THEN
         phim = invalid_stability_zl('phi_mom_B71', 'non-finite z/L')
      ELSEIF (ABS(zL) <= neut_limit) THEN
         phim = 1
      ELSEIF (zL < -neut_limit) THEN
         phim = (1.-19.3*zl)**(-0.25)
      ELSEIF (zL > neut_limit) THEN
         phim = 1 + 6*zl
      ELSE
         phim = invalid_stability_zl('phi_mom_B71', 'non-finite z/L')
      END IF

   END FUNCTION

   FUNCTION phi_heat_B71(ZL) RESULT(phih)
      ! Businger et al. (1971)
      ! modified by Hogstrom (1988): see p 77
      REAL(KIND(1D0)) :: zl, phih

      IF (.NOT. ieee_is_finite(zL)) THEN
         phih = invalid_stability_zl('phi_heat_B71', 'non-finite z/L')
      ELSEIF (ABS(zL) <= neut_limit) THEN
         phih = 1
      ELSEIF (zL < -neut_limit) THEN
         phih = (1.-12.*zl)**(-0.5)
      ELSEIF (zL > neut_limit) THEN
         phih = 1 + 7.8*zl
      ELSE
         phih = invalid_stability_zl('phi_heat_B71', 'non-finite z/L')
      END IF

   END FUNCTION

   FUNCTION psi_mom_B71(ZL) RESULT(psim)
      ! integral form of phi_mom_B71
      REAL(KIND(1D0)) :: zl, psim, x, x2

      IF (.NOT. ieee_is_finite(zL)) THEN
         psim = invalid_stability_zl('psi_mom_B71', 'non-finite z/L')
      ELSEIF (ABS(zL) <= neut_limit) THEN
         psim = 0
      ELSEIF (zL < -neut_limit) THEN
         x = (1 - 19.3*zl)**(0.25)
         X2 = LOG((1 + (X**2.))/2.)
         psim = (2.*LOG((1 + X)/2.)) + X2 - (2.*ATAN(X)) + pi/2.0D0

      ELSEIF (zL > neut_limit) THEN
         psim = (-6)*zl
      ELSE
         psim = invalid_stability_zl('psi_mom_B71', 'non-finite z/L')
      END IF

   END FUNCTION

   FUNCTION psi_heat_B71(ZL) RESULT(psih)
      ! integral form of phi_heat_B71
      REAL(KIND(1D0)) :: zl, psih, x

      IF (.NOT. ieee_is_finite(zL)) THEN
         psih = invalid_stability_zl('psi_heat_B71', 'non-finite z/L')
      ELSEIF (ABS(zL) <= neut_limit) THEN
         psih = 0
      ELSEIF (zL < -neut_limit) THEN
         x = (1.-12.*zl)**(0.5)
         psih = 2*LOG((1 + x)/2)
      ELSEIF (zL > neut_limit) THEN
         IF (zl < 1) THEN
            psih = (-7.8)*zl
         ELSE
            psih = (-7.8)*(1 + LOG(zl))
         END IF
      ELSE
         psih = invalid_stability_zl('psi_heat_B71', 'non-finite z/L')
      END IF

   END FUNCTION

   ! ------------------------------------
   ! Based on stab_fn_mom for StabilityMethod == 2 use W16 case (Ward et al. 2016, Urban Climate)
   FUNCTION psi_mom_W16(ZL) RESULT(psym)
      !     PSYM - stability FUNCTION for momentum
      !Modified by LJ Mar 2010
      !Input: Stability (z-d)/L
      ! Note: Unstable part corresponds to Dyer (1974) mod. Hogstrom (1988)
      ! Note: Stable part corresponds to Van Ulden & Holtslag (1985) p 1206 in original code

      ! use mod_k ! Original dependency - removed as not needed in isolated function

      IMPLICIT NONE

      ! REAL (KIND(1d0)), PARAMETER :: neut_limit = 1.E-4 ! Limit for neutral stability (Assumed from context)
      REAL(KIND(1D0)) :: psym, zl, x, x2

      !PRINT*,StabilityMethod,zl,"stab_fn_mom:" ! Original print statement commented out
      IF (.NOT. ieee_is_finite(zL)) THEN
         psym = invalid_stability_zl('psi_mom_W16', 'non-finite z/L')
      ELSEIF (ABS(zL) <= neut_limit) THEN
         psym = 0
      ELSEIF (zL < -neut_limit) THEN !Unstable
         !Dyer (1974)(1-16z/L)**.25' k=0.41  mod. Hogstrom (1988)v15.2
         X = (1.-(15.2*zl))**0.25
         X2 = LOG((1 + (X**2.))/2.)
         PSYM = (2.*LOG((1 + X)/2.)) + X2 - (2.*ATAN(X)) + pi/2.0D0

      ELSEIF (zL > neut_limit) THEN !Stable
         !Van Ulden & Holtslag (1985) p 1206
         PSYM = (-17.*(1.-EXP(-0.29*zl)))

      ELSE
         psym = invalid_stability_zl('psi_mom_W16', 'non-finite z/L')
      END IF
      RETURN
   END FUNCTION psi_mom_W16

   !_______________________________________________________________
   !
   FUNCTION psi_heat_W16(ZL) RESULT(psyh)
      ! Based on stab_fn_heat for StabilityMethod == 2
      ! PSYH - stability function for heat
      !Input: Stability (z-d)/L
      ! Note: Unstable part corresponds to Dyer (1974), phi = (1 - 16 z/L)**(-1/2)
      ! Note: Stable part corresponds to Dyer (1974) mod. Hogstrom (1988) (implicit else case)
      ! The neutral value is 1 and not the 0.95 of Hogstrom (1988), Table VII, because 0.95 would
      ! also multiply LOG(z/z0) in the heat profile, and the callers do not do that (GH#3353).
      ! With a neutral value of 1, his rescaling gives back the coefficient of 16. It would also
      ! give a stable slope of 5; the 4.5 is kept, as he keeps the slope of B71 on p 77.

      ! use mod_k ! Original dependency - removed as not needed in isolated function
      IMPLICIT NONE

      ! REAL (KIND(1d0)), PARAMETER :: neut_limit = 1.E-4 ! Limit for neutral stability (Assumed from context)
      REAL(KIND(1D0)) :: zl, psyh, x

      IF (.NOT. ieee_is_finite(zL)) THEN
         psyh = invalid_stability_zl('psi_heat_W16', 'non-finite z/L')
      ELSEIF (ABS(zL) <= neut_limit) THEN !Neutral
         psyh = 0
      ELSEIF (zL < -neut_limit) THEN ! Unstable
         x = (1.-16.*zl)**0.5
         PSYH = 2*LOG((1 + x)/2)
      ELSE IF (zL > neut_limit) THEN !Stable
         ! Dyer (1974)  PSYH=(-5)*ZL        modifed  Hogstrom (1988) (implicit else case)
         PSYH = (-4.5)*Zl
      ELSE
         psyh = invalid_stability_zl('psi_heat_W16', 'non-finite z/L')
      END IF

      RETURN
   END FUNCTION psi_heat_W16
END MODULE module_phys_atmmoiststab
