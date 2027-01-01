! DyOHM coefficient and surface-temperature calculations.
! Scheme dispatch and common OHM flux assembly remain with their callers.
MODULE module_phys_dyohm
   USE module_ctrl_const_options, ONLY: SHM_OHM, SHM_DYOHM_BUILDING, SHM_STEBBS
   USE module_ctrl_const_allocate, ONLY: BldgSurf, nsurf
   USE module_ctrl_type, ONLY: error_state
   USE module_ctrl_error_state, ONLY: set_supy_error
   IMPLICIT NONE
   PRIVATE
   PUBLIC :: OHM_yl_cal, calculate_a1, calculate_a2, calculate_a3
   PUBLIC :: suews_update_tsurf_dyohm, cal_tsfc_dyohm

CONTAINS

   SUBROUTINE OHM_yl_cal(dt_since_start, &
                         ws, t_now, t_prev, qstar, & ! Input
                         d, C, k, lambda_c, &
                         a1, a2, a3 & ! Output
                         )
      ! Liu (2025) parameterisation of objective hysteresis model coefficients to improve building storage heat flux accuracy

      IMPLICIT NONE
      ! Input parameters
      INTEGER, INTENT(in) :: dt_since_start ! Time since simulation starts [s]

      ! Building material properties
      REAL(KIND(1D0)) :: d ! Thickness [m]
      REAL(KIND(1D0)) :: C ! Volumetric heat capacity (specific heat * density) [J K-1 m-3]
      REAL(KIND(1D0)) :: k ! Thermal conductivity [W m-1 K-1]
      REAL(KIND(1D0)) :: lambda_c ! Building surface to plan area ratio [-]

      ! Meteorology
      REAL(KIND(1D0)) :: ws ! Wind speed [ms-1]
      ! Air temperature at half building height for buildings and at 2 m for
      ! the other surfaces (gh#2847).
      REAL(KIND(1D0)) :: t_now ! Current midnight air temperature [degC]
      REAL(KIND(1D0)) :: t_prev ! Previous midnight air temperature [degC]
      REAL(KIND(1D0)) :: dtair ! Mid-night (00:00) air temperature difference compared to the previous day (degC)
      REAL(KIND(1D0)) :: qstar ! Daily mean net all-wave radiation (normalized by building footprint area) [W m-2]

      ! Local variables for file I/O
      INTEGER :: iunit, ios
      CHARACTER(LEN=100) :: filename

      ! Output parameters
      REAL(KIND(1D0)) :: a1, a2, a3 ! OHM coefficients

      ! Local variables for reading CSV file
      INTEGER :: iunit_csv, ios_csv
      CHARACTER(LEN=100) :: csv_filename
      CHARACTER(LEN=100) :: csv_date
      CHARACTER(LEN=256) :: csv_line
      REAL(KIND(1D0)) :: csv_WS, csv_QStar, csv_dTair
      REAL(KIND(1D0)) :: csv_a1_cal, csv_a2_cal, csv_a3_cal
      INTEGER :: csv_tstep
      CHARACTER(LEN=256) :: iomsg
      INTEGER :: row_num
      INTEGER :: csv_year, csv_month, csv_day
      INTEGER :: pos1, pos2, pos3, pos4, pos5, pos6

      ! Ensure wind speed is positive
      IF (ws <= 0) THEN
         ws = 0.1
      END IF

      dtair = t_now - t_prev

      CALL calculate_a1(d, C, k, lambda_c, ws, qstar, a1)
      CALL calculate_a2(d, C, k, ws, qstar, lambda_c, a2)
      CALL calculate_a3(qstar, dtair, a1, lambda_c, a3)

      !! Create a filename for the coefficients file
      !filename = 'OHM_coefficients.csv'
      !
      ! Open the file for appending
      !OPEN (NEWUNIT=iunit, FILE=filename, STATUS='OLD', ACTION='WRITE', POSITION='APPEND', IOSTAT=ios)
      !IF (ios /= 0) THEN
      !   ! If the file does not exist, create it and write the header
      !   OPEN (NEWUNIT=iunit, FILE=filename, STATUS='NEW', ACTION='WRITE', IOSTAT=ios)
      !   IF (ios /= 0) THEN
      !      PRINT *, 'Error opening file: ', filename
      !      STOP
      !   END IF
      !   WRITE (iunit, '(A)') 'ts,ws,dtair,qstar,a1,a2,a3,d,C,k'
      !END IF
      !
      !! Write the coefficients to the file
      !WRITE (iunit, '(I10, ",", F20.10, ",", F20.10, ",", F20.10, ",", F20.10, ",", F20.10, ",", F20.10, ",", F20.10, ",", F20.10, ",", F20.10)') dt_since_start, ws, dtair, qstar, a1, a2, a3, d, C, k
      !
      !! Close the file
      !CLOSE (iunit)

   END SUBROUTINE OHM_yl_cal

   SUBROUTINE calculate_a1(d, C, k, lambda_c, WS, QStar, a1)
      IMPLICIT NONE
      ! Input parameters
      REAL(KIND(1D0)), INTENT(in) :: d ! Thickness [m]
      REAL(KIND(1D0)), INTENT(in) :: C ! Volumetric heat capacity (specific heat * density) [J K-1 m-3]
      REAL(KIND(1D0)), INTENT(in) :: k ! Thermal conductivity [W m-1 K-1]
      REAL(KIND(1D0)), INTENT(in) :: lambda_c ! Building surface to plan area ratio [-]
      REAL(KIND(1D0)), INTENT(in) :: WS ! Wind speed [ms-1]
      REAL(KIND(1D0)), INTENT(in) :: QStar ! Daily mean net all-wave radiation (normalized by building footprint area) [W m-2]

      ! Output parameter
      REAL(KIND(1D0)), INTENT(out) :: a1 ! OHM coefficient a1

      ! Local variables
      REAL(KIND(1D0)) :: TA ! Thermal admittance
      REAL(KIND(1D0)) :: S_a1
      REAL(KIND(1D0)) :: omega_a1
      REAL(KIND(1D0)) :: theta_a1
      REAL(KIND(1D0)) :: y0_a1

      ! Validate inputs
      IF (d <= 0 .OR. C <= 0 .OR. k <= 0 .OR. lambda_c <= 0) THEN
#ifdef wrf
         PRINT *, "Thickness (d), heat capacity (C), conductivity (k), and lambda_c must be positive."
#endif
         CALL set_supy_error(101, 'OHM calculate_a1: d, C, k, lambda_c must be positive')
         a1 = -999.0D0
         RETURN
      END IF
      IF (WS < 0) THEN
#ifdef wrf
         PRINT *, "Wind speed (WS) cannot be negative."
#endif
         CALL set_supy_error(101, 'OHM calculate_a1: Wind speed cannot be negative')
         a1 = -999.0D0
         RETURN
      END IF

      ! Compute thermal admittance
      TA = SQRT(C*k)

      ! Compute required coefficients
      S_a1 = 0.296*LOG(TA) - 0.00027*(QStar/lambda_c)*LOG(TA) - 0.1185*WS - 1.194
      omega_a1 = -14.8*LOG(SQRT(k)/C) + 2.25*WS*LOG(SQRT(k)/C) + 29.69*WS - 190.01
      theta_a1 = 0.0000161*C - 4.481E-06*C*WS - 3.32*k - 0.1056*(QStar/lambda_c) + 10.673
      y0_a1 = 0.01

      ! Compute final a1 value
      a1 = S_a1 + (y0_a1 - S_a1)*EXP(-theta_a1*d)*COS(omega_a1*d)

   END SUBROUTINE calculate_a1

   SUBROUTINE calculate_a2(d, C, k, WS, QStar, lambda_c, a2)
      IMPLICIT NONE
      ! Input parameters
      REAL(KIND(1D0)), INTENT(in) :: d ! Thickness [m]
      REAL(KIND(1D0)), INTENT(in) :: C ! Volumetric heat capacity (specific heat * density) [J K-1 m-3]
      REAL(KIND(1D0)), INTENT(in) :: k ! Thermal conductivity [W m-1 K-1]
      REAL(KIND(1D0)), INTENT(in) :: WS ! Wind speed [ms-1]
      REAL(KIND(1D0)), INTENT(in) :: QStar ! Daily mean net all-wave radiation (normalized by building footprint area) [W m-2]
      REAL(KIND(1D0)), INTENT(in) :: lambda_c ! Building surface to plan area ratio [-]

      ! Output parameter
      REAL(KIND(1D0)), INTENT(out) :: a2 ! OHM coefficient a2

      ! Local variables
      REAL(KIND(1D0)) :: TA ! Thermal admittance
      REAL(KIND(1D0)) :: TD ! Thermal diffusivity
      REAL(KIND(1D0)) :: S_a2
      REAL(KIND(1D0)) :: omega_a2
      REAL(KIND(1D0)) :: theta_a2
      REAL(KIND(1D0)) :: y0_a2
      REAL(KIND(1D0)) :: n
      CHARACTER(LEN=256) :: err_msg

      ! Validate inputs
      IF (d <= 0 .OR. C <= 0 .OR. k <= 0 .OR. lambda_c <= 0) THEN
         WRITE (err_msg, '(A,1X,ES12.4,1X,A,1X,ES12.4,1X,A,1X,ES12.4,1X,A,1X,ES12.4)') &
            'OHM calculate_a2 invalid inputs: d=', d, 'C=', C, 'k=', k, 'lambda_c=', lambda_c
#ifdef wrf
         PRINT *, "Thickness (d), heat capacity (C), conductivity (k), and lambda_c must be positive."
#endif
         CALL set_supy_error(101, TRIM(err_msg))
         a2 = -999.0D0
         RETURN
      END IF
      IF (WS <= 0) THEN
#ifdef wrf
         PRINT *, "Wind speed (WS) must be positive."
#endif
         CALL set_supy_error(101, 'OHM calculate_a2: Wind speed must be positive')
         a2 = -999.0D0
         RETURN
      END IF

      ! Compute thermal admittance and diffusivity
      TA = SQRT(C*k)
      TD = k/C

      ! Compute required coefficients
      S_a2 = -7.81E-05*TA + 0.00348*(QStar/lambda_c) + 0.013*WS + 0.123
      omega_a2 = -9.44*LOG(TD) + 1.68*WS - 126
      theta_a2 = 1.05E-05*C - 6.67*k - 0.1203*(QStar/lambda_c) - 3.48*WS + 28
      y0_a2 = 1.29E-07*C + 0.0603*k - 0.000796*(QStar/lambda_c) - 0.146*WS + 0.091
      n = 3.33E+04*TD + 507.28*QStar*TD/lambda_c - 1.54E+04*(TD/WS) + 0.0161

      ! Compute final a2 value
      a2 = S_a2 + ((y0_a2 - S_a2) + n*((theta_a2**2 + omega_a2**2)/omega_a2)*SIN(omega_a2*d))*EXP(-theta_a2*d)

   END SUBROUTINE calculate_a2

   SUBROUTINE calculate_a3(QStar, dTair, a1, lambda_c, a3)
      IMPLICIT NONE
      ! Input parameters
      REAL(KIND(1D0)), INTENT(in) :: QStar ! Daily mean net all-wave radiation normalized by building footprint area (W m-2)
      REAL(KIND(1D0)), INTENT(in) :: dTair ! Mid-night (00:00) air temperature difference compared to the previous day (degC): half building height for buildings, 2 m otherwise
      REAL(KIND(1D0)), INTENT(in) :: a1 ! Coefficient a1 derived from building material and meteorological condition
      REAL(KIND(1D0)), INTENT(in) :: lambda_c ! Building surface to plan area ratio (dimensionless)

      ! Output parameter
      REAL(KIND(1D0)), INTENT(out) :: a3 ! OHM coefficient a3

      ! Eq. 16 of Liu et al. (2026, doi:10.1029/2026MS005834),
      ! a3 = a1*QStar*(-1 + 5.2*lambda_c*dTair/QStar), with QStar multiplied out:
      ! SPARTACUS gives a building tile of zero area QStar = 0 (gh#3257).
      ! Note: the factor 5.2 is based on the default for a one-building, five-surface model.
      a3 = a1*(5.2*lambda_c*dTair - QStar)

   END SUBROUTINE calculate_a3

   SUBROUTINE suews_update_tsurf_dyohm( &
      clock, config, forcing, siteInfo, & ! input
      modState) ! input/output:

      USE module_ctrl_type, ONLY: SUEWS_CONFIG, SUEWS_FORCING, SUEWS_CLOCK, SUEWS_SITE, LC_PAVED_PRM, LC_BLDG_PRM, &
                               LC_EVETR_PRM, LC_DECTR_PRM, LC_GRASS_PRM, &
                               LC_BSOIL_PRM, LC_WATER_PRM, HEAT_STATE, flag_STATE, &
                               SUEWS_STATE
      TYPE(SUEWS_CONFIG), INTENT(IN) :: config
      TYPE(SUEWS_CLOCK), INTENT(IN) :: clock
      TYPE(SUEWS_FORCING), INTENT(IN) :: forcing
      TYPE(SUEWS_SITE), INTENT(IN) :: siteInfo

      TYPE(SUEWS_STATE), INTENT(inout) :: modState

      INTEGER :: i_surf, i_layer, nz
      REAL(KIND(1D0)) :: dif_tsfc_iter, ratio_iter
      REAL(KIND(1D0)), DIMENSION(5) :: z
      REAL(KIND(1D0)), ALLOCATABLE :: prev_profile(:), next_profile(:)
      ASSOCIATE ( &
         timestep => clock%timer%tstep, &
         flagState => modState%flagState, &
         heatState => modState%heatState, &
         atmState => modState%atmState, &
         stebbsState => modState%stebbsState, &
         ehcPrm => siteInfo%ehc &
         )

         ASSOCIATE ( &
            flag_converge => flagState%flag_converge, &
            diagnose => config%diagnose, &
            StorageHeatMethod => config%StorageHeatMethod, &
            nlayer => siteInfo%nlayer, &
            temp_surf_in => heatState%temp_surf_dyohm, &
            temp_surf_dyohm => heatState%temp_surf_dyohm, &
            temp_c => forcing%temp_c, &
            QS_surf => heatState%qs_surf, &
            k_surf => ehcPrm%k_surf, &
            cp_surf => ehcPrm%cp_surf, &
            T_bottom => stebbsState%deep_soil_temperature &
            )

            !============= calculate surface temperature based on QS ===============
            ! Ordinary OHM does not use conductive diagnostic temperatures.
            ! Preserve its inactive profiles for restart; output packing marks
            ! the seven diagnostic outputs missing without changing state.
            IF (StorageHeatMethod == SHM_OHM) RETURN

            ! Method 8 (dyohm_building) does not calculate DyOHM conductive
            ! surface temperatures. Method 7 leaves the building temperature
            ! to STEBBS and updates only its non-building DyOHM surfaces.
            ! Method 6 updates every surface. Other methods retain the
            ! pre-existing diagnostic update.
            IF (StorageHeatMethod == SHM_DYOHM_BUILDING) RETURN

            nz = 5
            z = (/ 0.0D0, 0.03D0, 0.1D0, 1.5D0, 3.0D0 /)
            ! Loop over surfaces
            DO i_surf = 1, nsurf
               IF (StorageHeatMethod == SHM_STEBBS .AND. i_surf == BldgSurf) CYCLE
               ALLOCATE(prev_profile(nz), next_profile(nz))
               prev_profile = heatState%temp_surf_dyohm(i_surf, :)

               next_profile = cal_tsfc_dyohm( &
                  Temp_in = prev_profile, &
                  Qs      = QS_surf(i_surf), &
                  K       = k_surf(i_surf, 1), &
                  C       = cp_surf(i_surf, 1), &
                  z       = z, nz = nz, &
                  T_bottom = T_bottom, dt = timestep, &
                  errorState = modState%errorState )

               heatState%temp_surf_dyohm(i_surf, :) = next_profile
               !save the surface temperature
               heatState%tsfc_surf_dyohm(i_surf) = next_profile(1)
               DEALLOCATE(prev_profile, next_profile)
            END DO
         END ASSOCIATE
      END ASSOCIATE

   END SUBROUTINE suews_update_tsurf_dyohm

FUNCTION cal_tsfc_dyohm(Temp_in, Qs, K, C, z, nz, T_bottom, dt, errorState) RESULT(Temp_out)
    !--------------------------------------------------------------------
    ! Updates the soil temperature profile for one timestep using an
    ! explicit finite-difference scheme under prescribed surface heat flux
    ! and fixed deep-soil temperature.
    !
    ! Inputs:
    !   Temp_in(nz) - soil temperature profile from previous timestep [degC]
    !   Qs          - storage heat flux/conductive heat flux at top [W m-2], positive downward
    !   K           - thermal conductivity [W m-1 K-1]
    !   C           - volumetric heat capacity [J m-3 K-1]
    !   z(nz)       - depth coordinates [m], start=0, increasing downward
    !   nz          - number of depth nodes [-]
    !   T_bottom    - fixed temperature of deep ground [degC]
    !   dt          - timestep [s]
    !   errorState  - optional per-grid warning log (INOUT); receives the
    !                 stability warning below
    !
    ! Result:
    !   Temp_out(nz) - soil temperature profile for next timestep [degC]
    !
    ! Notes:
    !   Thermal diffusivity alpha = K/C [m2 s-1]
    !   Stability criterion: no node gives its own previous temperature a
    !   negative weight in the explicit update. Node i (3 <= i <= nz-1)
    !   gives T_i the weight 1 - 2*alpha*dt/(dz_up*dz_down). Node 2 is
    !   adjacent to the flux node: node 1 is not integrated but set at the
    !   end of every step to T_2 + Qs*dz_surface/K, so from the second step
    !   on the upper gradient in the update of node 2 is the previous
    !   step's prescribed flux and T_2 has the weight
    !   1 - 2*alpha*dt/(dz_tot*dz_down). The warning is raised when any
    !   weight is negative. With no negative weight the update cannot
    !   amplify a perturbation; the criterion is sufficient, not necessary.
    !--------------------------------------------------------------------
    IMPLICIT NONE
    INTEGER, INTENT(IN) :: nz, dt
    REAL(KIND(1D0)), INTENT(IN) :: Temp_in(nz)
    REAL(KIND(1D0)), INTENT(IN) :: K, C, z(nz), Qs, T_bottom
    TYPE(error_state), INTENT(INOUT), OPTIONAL :: errorState ! per-grid warning log (GH#1737)
    REAL(KIND(1D0)) :: Temp_out(nz)
    REAL(KIND(1D0)) :: alpha, dz_up, dz_down, dz_tot, dz_surface, d2Tdz2
    REAL(KIND(1D0)) :: dz2_min ! smallest spacing product over interior nodes [m2]
    INTEGER :: i

    !----------------------------------------------------------
    ! Compute thermal diffusivity [m2 s-1]
    !----------------------------------------------------------
    alpha = K / C

    !----------------------------------------------------------
    ! Stability check
    !----------------------------------------------------------
    IF (nz >= 3) THEN
       ! Node 2: the flux boundary replaces its upper neighbour (see Notes)
       dz2_min = (z(3) - z(1)) * (z(3) - z(2))
       DO i = 3, nz - 1
          dz2_min = MIN(dz2_min, (z(i) - z(i-1)) * (z(i+1) - z(i)))
       END DO
       IF (2.0D0 * alpha * dt > dz2_min) THEN
          IF (PRESENT(errorState)) CALL errorState%report( &
             message='time step may be too large for stability', &
             location='cal_tsfc_dyohm', is_fatal=.FALSE.)
       END IF
    END IF

    ! Initialize output
    Temp_out = Temp_in

    !----------------------------------------------------------
    ! Interior nodes
    !----------------------------------------------------------
    DO i = 2, nz - 1
        dz_up   = z(i)   - z(i - 1)
        dz_down = z(i+1) - z(i)
        dz_tot  = z(i+1) - z(i-1)

        d2Tdz2 = (2.0D0 / dz_tot) * ((Temp_in(i+1) - Temp_in(i)) / dz_down - &
                                     (Temp_in(i) - Temp_in(i-1)) / dz_up)

        Temp_out(i) = Temp_in(i) + alpha * dt * d2Tdz2
    END DO

    !----------------------------------------------------------
    ! Top boundary: prescribed flux (positive downward)
    !----------------------------------------------------------
    dz_surface = z(2) - z(1)
    Temp_out(1) = Temp_out(2) + (Qs * dz_surface / K)

    !----------------------------------------------------------
    ! Bottom boundary: fixed deep-soil temperature
    !----------------------------------------------------------
    Temp_out(nz) = T_bottom

END FUNCTION cal_tsfc_dyohm

END MODULE module_phys_dyohm
