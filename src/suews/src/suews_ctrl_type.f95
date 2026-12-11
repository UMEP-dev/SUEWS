MODULE module_ctrl_type
   USE module_ctrl_const_options, ONLY: &
      SHM_EHC
   USE module_ctrl_const_allocate, ONLY: &
      nsurf, nvegsurf, nspec, &
      PavSurf, BldgSurf, ConifSurf, DecidSurf, GrassSurf, BSoilSurf, WaterSurf, &
      ivConif, ivDecid, ivGrass, &
      ncolumnsDataOutSUEWS, ncolumnsDataOutSnow, &
      ncolumnsDataOutESTM, ncolumnsDataOutDailyState, &
      ncolumnsDataOutRSL, ncolumnsDataOutBEERS, &
      ncolumnsDataOutDebug, ncolumnsDataOutSPARTACUS, ncolumnsDataOutEHC, &
      ncolumnsDataOutSTEBBS, ncolumnsDataOutNHood

   use module_type_stebbs, only: &
      STEBBS_BLDG, STEBBS_STATE, NHOOD_STATE, &
      BUILDING_ARCHETYPE_PRM, STEBBS_PRM

   use module_type_soil, only: SOIL_PRM

   use module_type_landcover, only: &
      LC_PAVED_PRM, LC_BLDG_PRM, LC_DECTR_PRM, LC_EVETR_PRM, &
      LC_GRASS_PRM, LC_BSOIL_PRM, LC_WATER_PRM

   use module_type_surface, only: &
      LUMPS_PRM, OHM_COEF_LC, OHM_PRM, OHM_STATE, &
      CONDUCTANCE_PRM, ROUGHNESS_STATE

   use module_type_vegetation, only: &
      bioCO2_PRM, LAI_PRM, PHENOLOGY_STATE

   use module_type_anthro, only: &
      anthroHEAT_PRM, anthroEMIS_PRM, anthroEmis_STATE

   use module_type_waterdist, only: &
      SURF_STORE_PRM, WATER_DIST_PRM, IRRIG_daywater, IRRIGATION_PRM

   use module_type_snow, only: &
      SNOW_PRM, SNOW_STATE

   use module_type_spartacus, only: &
      SPARTACUS_PRM, SPARTACUS_LAYER_PRM

   use module_type_ehc, only: &
      EHC_PRM

   use module_type_heat, only: &
      HEAT_STATE

   use module_type_hydro, only: &
      HYDRO_STATE

   use module_type_atmosphere, only: &
      solar_State, atm_state

   IMPLICIT NONE
   ! in the following, the type definitions starting with `SUEWS_` are used in the main program

   ! ********** SUEWS_parameters schema (basic) **********
   TYPE, PUBLIC :: SUEWS_CONFIG
      INTEGER :: RSLMethod = 0 ! Defines how near surface diagnostics are calculated
      INTEGER :: EmissionsMethod = 0 ! method to calculate anthropogenic heat [-]
      INTEGER :: RoughLenHeatMethod = 0 ! method to calculate heat roughness length [-]
      INTEGER :: RoughLenMomMethod = 0 ! Determines how aerodynamic roughness length (z0m) and zero displacement height (zdm) are calculated [-]
      INTEGER :: FAIMethod = 0 !Determines how FAI is calculated [-]
      INTEGER :: SMDMethod = 0 ! Determines method for calculating soil moisture deficit [-]
      INTEGER :: WaterUseMethod = 0 ! Defines how external water use is calculated[-]
      INTEGER :: NetRadiationMethod = 0 ! method for calculation of radiation fluxes [-]
      INTEGER :: KdownSplitMethod = 3 ! method to partition Kdown into direct and diffuse components [-]
      INTEGER :: StabilityMethod = 0 ! method to calculate atmospheric stability [-]
      INTEGER :: StorageHeatMethod = 0 ! !Determines method for calculating storage heat flux ΔQS [-]
      INTEGER :: Diagnose = 0 ! flag for printing diagnostic info during runtime [N/A]C
      INTEGER :: SnowUse = 0 !
      LOGICAL :: use_sw_direct_albedo = .FALSE. !boolean, Specify ground and roof albedos separately for direct solar radiation [-]
      INTEGER :: ohmIncQF = 0 ! Determines whether the storage heat flux calculation uses Q* or ( Q* +QF) [-]
      INTEGER :: DiagQS = 0 ! flag for printing diagnostic info for QS module during runtime [N/A] ! not used and will be removed
      INTEGER :: EvapMethod = 0 ! Evaporation calculated according to Rutter (1) or Shuttleworth (2) [-]
      INTEGER :: LAImethod = 0 ! boolean to determine if calculate LAI [-]
      INTEGER :: RSLLevel = 0 ! method to choose local climate variables [-] 0: not use; 1: use local climate variables
      INTEGER :: stebbsmethod = 0 ! method to calculate building energy [-]
      INTEGER :: rcmethod = 0 ! method to split building envelope heat capacity in STEBBS [-]
      INTEGER :: setpointmethod = 0 ! method to determine heating/cooling setpoints in STEBBS [-]
      LOGICAL :: flag_test = .FALSE. ! FOR DEBUGGING ONLY: boolean to test specific functions [-]
      INTEGER :: ForcingTimestampReference = 0 ! forcing timestamp reference: 0=local standard time, 1=UTC [-]
      INTEGER :: EHCSurfaceCoupling = 1 ! EHC surface coupling: 0=explicit, 1=implicit (default) [-]
      INTEGER :: control_ehc_stability = 0 ! late implicit iteration: 0=off, 1=relax QH, 2=secant QH [-]
      LOGICAL :: control_ehc_initial_profile = .TRUE. ! fresh implicit envelope only [-]
      REAL(KIND(1D0)) :: resistance_ehc_indoor_roof = 0.10D0 ! ISO 6946 upward [m2 K W-1]
      REAL(KIND(1D0)) :: resistance_ehc_indoor_wall = 0.13D0 ! ISO 6946 horizontal [m2 K W-1]
   END TYPE SUEWS_CONFIG

   TYPE, PUBLIC :: SUEWS_SITE
      REAL(KIND(1D0)) :: lat = 0.0D0 !latitude [deg]
      REAL(KIND(1D0)) :: lon = 0.0D0 !longitude [deg]
      REAL(KIND(1D0)) :: alt = 0.0D0 ! solar altitude [deg]
      INTEGER :: gridiv = 1 ! grid id [-]
      REAL(KIND(1D0)) :: timezone = 0.0D0 ! time zone, for site relative to UTC (east is positive) [h]
      REAL(KIND(1D0)) :: surfacearea = 0.0D0 ! area of the grid [m2]
      REAL(KIND(1D0)) :: z = 0.0D0 ! measurement height [m]
      REAL(KIND(1D0)) :: z0m_in = 0.0D0 ! roughness length for momentum [m]
      REAL(KIND(1D0)) :: zdm_in = 0.0D0 ! zero-plane displacement [m]
      REAL(KIND(1D0)) :: pipecapacity = 0.0D0 ! capacity of pipes to transfer water [mm]
      REAL(KIND(1D0)) :: runofftowater = 0.0D0 ! fraction of above-ground runoff flowing to water surface during flooding [-]
      REAL(KIND(1D0)) :: CO2PointSource = 0.0D0 ! whole-grid CO2 point-source emission [kg C day-1]
      REAL(KIND(1D0)) :: flow_change = 0.0D0 ! Difference in input and output flows for water surface
      REAL(KIND(1D0)) :: n_buildings = 0.0D0 ! n_buildings
      REAL(KIND(1D0)) :: h_std = 0.0D0 ! zStd_RSL
      REAL(KIND(1D0)) :: lambda_c = 0.0D0 ! Building surface to plan area ratio [-]

      ! surface cover fractions related
      REAL(KIND(1D0)), DIMENSION(NSURF) :: sfr_surf = 0.0D0 !surface cover fraction[-]
      REAL(KIND(1D0)) :: VegFraction = 0.0D0 ! fraction of vegetation [-]
      REAL(KIND(1D0)) :: ImpervFraction = 0.0D0 !fractioin of impervious surface [-]
      REAL(KIND(1D0)) :: PervFraction = 0.0D0 !fraction of pervious surfaces [-]
      REAL(KIND(1D0)) :: NonWaterFraction = 0.0D0 !fraction of non-water [-]
      REAL(KIND(1D0)), DIMENSION(:), ALLOCATABLE :: sfr_roof !fraction of roof facets [-]
      REAL(KIND(1D0)), DIMENSION(:), ALLOCATABLE :: sfr_wall !fraction of wall facets [-]

      INTEGER :: nlayer ! number of vertical layers in urban canyon [-]
      TYPE(SPARTACUS_PRM) :: spartacus
      TYPE(LUMPS_PRM) :: lumps
      TYPE(EHC_PRM) :: ehc
      TYPE(SPARTACUS_LAYER_PRM) :: spartacus_layer
      TYPE(SURF_STORE_PRM) :: surf_store
      TYPE(IRRIGATION_PRM) :: irrigation
      TYPE(anthroEMIS_PRM) :: anthroemis
      ! type(anthroHEAT_PRM) :: anthroheat
      TYPE(SNOW_PRM) :: snow
      TYPE(CONDUCTANCE_PRM) :: conductance
      TYPE(LC_PAVED_PRM) :: lc_paved
      TYPE(LC_BLDG_PRM) :: lc_bldg
      TYPE(LC_DECTR_PRM) :: lc_dectr
      TYPE(LC_EVETR_PRM) :: lc_evetr
      TYPE(LC_GRASS_PRM) :: lc_grass
      TYPE(LC_BSOIL_PRM) :: lc_bsoil
      TYPE(LC_WATER_PRM) :: lc_water

      TYPE(BUILDING_ARCHETYPE_PRM) :: building_archtype
      TYPE(STEBBS_PRM) :: stebbs

   CONTAINS
      PROCEDURE :: ALLOCATE => allocate_site_prm_c
      PROCEDURE :: DEALLOCATE => deallocate_site_prm_c
      PROCEDURE :: cal_surf => SUEWS_cal_surf

   END TYPE SUEWS_SITE

   ! ********** SUEWS_stateVars schema **********
   TYPE, PUBLIC :: flag_STATE
      LOGICAL :: flag_converge = .FALSE. ! flag for convergence of surface temperature
      INTEGER :: i_iter = 0 ! number of iterations for convergence
      INTEGER :: stebbs_bldg_init = 0 ! stebbs flag for building initialization
      LOGICAL :: snow_warning_shown = .FALSE. ! track if snow warning shown (per grid cell)

      ! flag for iteration safety - YES - as we this should be updated every iteration
      LOGICAL :: iter_safe = .TRUE.

      ! flags that turn on/off various radiation schemes in SUEWS, all defaulting to false
      ! (i.e., schemes are tunred off by default)
      ! exception is currently beers_requested, which will eventually require a seperate config option
      LOGICAL :: beers_requested = .TRUE.
      LOGICAL :: use_ehc = .FALSE.
      LOGICAL :: use_stebbs = .FALSE.
      LOGICAL :: use_narp_all = .FALSE.
      LOGICAL :: use_narp_ldown = .FALSE.
      LOGICAL :: use_spartacus = .FALSE.
      LOGICAL :: use_beers = .FALSE.
      LOGICAL :: use_observed_Qstar = .FALSE.
      LOGICAL :: use_observed_ldown = .FALSE.

      ! Integer flag for explicit choice of STEBBS wall/roof irradiance, for now a function of 
      ! radiation scheme choice, later a user option. Default to zero for now.
      INTEGER :: stebbs_irradiance_source = 0

   END TYPE flag_STATE

   ! Error state for thread-safe error handling (replaces module-level SAVE variables)
   ! Each grid cell gets its own error state, enabling WRF coupling and parallel execution
   TYPE, PUBLIC :: error_state
      LOGICAL :: flag = .FALSE.           ! Error flag: .TRUE. if error occurred (legacy)
      INTEGER :: code = 0                  ! Error code (legacy)
      CHARACTER(LEN=512) :: message = ''   ! Error message describing the problem (legacy)
      LOGICAL :: has_fatal = .FALSE.       ! Any fatal error occurred?
      TYPE(error_entry), ALLOCATABLE :: log(:)  ! Error/warning log
      INTEGER :: count = 0                 ! Number of entries stored in log
      INTEGER :: n_total = 0               ! Number of reports received, including those dropped by the log cap
      INTEGER :: n_stamped = 0             ! Number of log entries already stamped with a timer (GH#1737)
   CONTAINS
      PROCEDURE :: set => set_error_state
      PROCEDURE :: reset => reset_error_state
      PROCEDURE :: clear_fatal => clear_fatal_error_state
      PROCEDURE :: has_error => has_error_state
      PROCEDURE :: report => report_error_impl
      PROCEDURE :: stamp_pending => stamp_pending_error_entries
      PROCEDURE :: clear_log => clear_error_log
   END TYPE error_state

   TYPE, PUBLIC :: SUEWS_STATE
      TYPE(error_state) :: errorState
      TYPE(flag_STATE) :: flagState
      TYPE(anthroEmis_STATE) :: anthroemisState
      TYPE(OHM_STATE) :: ohmState
      TYPE(solar_State) :: solarState
      TYPE(atm_state) :: atmState
      TYPE(PHENOLOGY_STATE) :: phenState
      TYPE(SNOW_STATE) :: snowState
      TYPE(HYDRO_STATE) :: hydroState
      TYPE(HEAT_STATE) :: heatState
      TYPE(ROUGHNESS_STATE) :: roughnessState
      TYPE(STEBBS_STATE) :: stebbsState
      TYPE(NHOOD_STATE) :: nhoodState

   CONTAINS
      PROCEDURE :: ALLOCATE => allocSUEWSState_c
      PROCEDURE :: DEALLOCATE => deallocSUEWSState_c
      PROCEDURE :: reset_atm_state => reset_atm_state
      PROCEDURE :: check_and_reset_states => check_and_reset_unsafe_states
   END TYPE SUEWS_STATE

   ! ********** SUEWS_forcing schema **********
   TYPE, PUBLIC :: SUEWS_FORCING
      REAL(KIND(1D0)) :: kdown = 0.0D0 !
      REAL(KIND(1D0)) :: kdiff = -999.0D0 ! diffuse horizontal irradiance [W m-2]
      REAL(KIND(1D0)) :: kdir = -999.0D0 ! direct normal irradiance [W m-2]
      REAL(KIND(1D0)) :: l_down = 0.0D0 !
      REAL(KIND(1D0)) :: RH = 0.0D0 !
      REAL(KIND(1D0)) :: pres = 0.0D0 !
      REAL(KIND(1D0)) :: Tair_av_5d = 0.0D0 ! 5-day moving average of air temperature [degC]
      REAL(KIND(1D0)) :: U = 0.0D0 !
      REAL(KIND(1D0)) :: rain = 0.0D0 !
      REAL(KIND(1D0)) :: Wu_mm_paved = 0.0D0 !  external water use amount in mm for each timestep
      REAL(KIND(1D0)) :: Wu_mm_bldgs = 0.0D0 !  external water use amount in mm for each timestep
      REAL(KIND(1D0)) :: Wu_mm_evetr = 0.0D0 !  external water use amount in mm for each timestep
      REAL(KIND(1D0)) :: Wu_mm_dectr = 0.0D0 !  external water use amount in mm for each timestep
      REAL(KIND(1D0)) :: Wu_mm_grass = 0.0D0 !  external water use amount in mm for each timestep
      REAL(KIND(1D0)) :: Wu_mm_bsoil = 0.0D0 !  external water use amount in mm for each timestep
      REAL(KIND(1D0)) :: Wu_mm_water = 0.0D0 !  external water use amount in mm for each timestep
      REAL(KIND(1D0)) :: f_cloud = 0.0D0 !
      REAL(KIND(1D0)) :: LAI_dectr = 0.0D0 !
      REAL(KIND(1D0)) :: LAI_evetr = 0.0D0 !
      REAL(KIND(1D0)) :: LAI_grass = 0.0D0 !
      REAL(KIND(1D0)) :: snow_fraction = 0.0D0 !
      REAL(KIND(1D0)) :: xsmd = 0.0D0 !
      REAL(KIND(1D0)) :: qf_obs = 0.0D0 !
      REAL(KIND(1D0)) :: qn1_obs = 0.0D0 !
      REAL(KIND(1D0)) :: qs_obs = 0.0D0 !
      REAL(KIND(1D0)) :: temp_c = 0.0D0 !
      REAL(KIND(1D0)), DIMENSION(:), ALLOCATABLE :: Ts5mindata_ir !surface temperature input data[degC] used in ESTM --> may be deprecated in the future once EHC is more mature
   END TYPE SUEWS_FORCING

   TYPE, PUBLIC :: SUEWS_TIMER
      ! Caller-supplied temporal input for one timestep (gh#2333).
      ! The caller (driver loop, Rust bridge, WRF coupling) owns these values;
      ! the kernel never writes them. Everything derived from them lives in
      ! SUEWS_CLOCK. tstep_prev is retained for WRF-SUEWS coupling with
      ! adaptive timesteps (it equals tstep in standalone runs).
      INTEGER :: id = 0 ! day of year [-]
      INTEGER :: imin = 0 ! minute of hour [-]
      INTEGER :: isec = 0 ! second of minute [-]
      INTEGER :: it = 0 ! hour of day [-]
      INTEGER :: iy = 0 ! year [-]
      INTEGER :: tstep = 0 ! current timestep [s]
      INTEGER :: tstep_prev = 0 ! previous timestep [s]
      INTEGER :: dt_since_start = 0 ! elapsed time at the end of this timestep [s]
   END TYPE SUEWS_TIMER

   TYPE, PUBLIC :: SUEWS_CLOCK
      ! Per-step view of time used by the physics (gh#2333).
      ! Produced afresh every timestep by SUEWS_cal_clock (timer IN, clock OUT)
      ! and passed INTENT(IN) to the physics. Every other component is a pure
      ! function of the caller's timer and the site, so a clock carries no
      ! memory between timesteps and never crosses the C ABI or a checkpoint.

      TYPE(SUEWS_TIMER) :: timer ! the caller-supplied inputs, copied unchanged

      ! values derived from tstep
      INTEGER :: nsh = 0 ! number of timesteps per hour [-]
      REAL(KIND(1D0)) :: nsh_real = 0.0D0 ! nsh in type real [-]
      REAL(KIND(1D0)) :: tstep_real = 0.0D0 ! tstep in type real [s]
      REAL(KIND(1D0)) :: dectime = 0.0D0 ! decimal time [-]

      INTEGER, DIMENSION(3) :: dayofWeek_id = 0 ! 1 - day of week; 2 - month; 3 - season

      INTEGER :: DLS = 0 ! daylight saving time offset [h]

      ! Day-boundary predicates on the main (forcing) clock.
      ! DailyState uses the right-closed day (D 00:00, D+1 00:00] defined by
      ! date(t - 1 s) (gh#2382), counting the first step of a run as a new day.
      ! DyOHM preserves calendar-day midnight updates (gh#2333) and skips the
      ! first step of a run.
      LOGICAL :: first_step_of_run = .FALSE. ! dt_since_start == tstep
      LOGICAL :: first_step_of_day = .FALSE. ! right-closed day opened on this step
      LOGICAL :: last_step_of_day = .FALSE. ! right-closed day closes on this step
      LOGICAL :: prev_step_closed_day = .FALSE. ! previous step closed its right-closed day under tstep_prev
      LOGICAL :: first_step_of_calendar_day = .FALSE. ! calendar day changed since (t - tstep)

      ! Calendar identity and elapsed duration of the right-closed accumulated
      ! day date(time_now - 1 s) (gh#2382). At closing midnight D+1 00:00:00
      ! these belong to day D rather than D+1.
      INTEGER :: id_day = 0 ! day of year of accumulated day [-]
      INTEGER, DIMENSION(3) :: dayofWeek_day = 0 ! 1 - day of week; 2 - month; 3 - season of accumulated day
      INTEGER :: elapsed_sec_of_day = 0 ! seconds elapsed in accumulated day up to time_now [s]

      ! Fixed-offset local-standard-time fields for solar and profile consumers.
      INTEGER :: iy_st = 0
      INTEGER :: id_st = 0
      INTEGER :: it_st = 0
      INTEGER :: imin_st = 0
      REAL(KIND(1D0)) :: dectime_st = 0.0D0
      INTEGER, DIMENSION(3) :: dayofWeek_id_st = 0
      REAL(KIND(1D0)) :: tz_solar = 0.0D0

      ! Right-closed local-standard delivery day (D 00:00, D+1 00:00] for
      ! modelled irrigation budgeting and weekday-profile selection (gh#2381).
      INTEGER :: deliv_year_st = 0
      INTEGER :: deliv_month_st = 0
      INTEGER :: deliv_day_st = 0
      INTEGER :: deliv_doy_st = 0
      INTEGER :: deliv_dow_st = 0
      LOGICAL :: first_step_of_deliv_day_st = .FALSE.
   END TYPE SUEWS_CLOCK

   ! Single error/warning log entry
   TYPE, PUBLIC :: error_entry
      TYPE(SUEWS_TIMER) :: timer           ! When it happened
      CHARACTER(LEN=256) :: message = ''   ! What went wrong (includes values)
      CHARACTER(LEN=64) :: location = ''   ! Where (subroutine name)
      LOGICAL :: is_fatal = .FALSE.        ! Stop execution?
   END TYPE error_entry

   TYPE, PUBLIC :: output_line
      REAL(KIND(1D0)), DIMENSION(5) :: datetimeLine = -999 !date & time
      REAL(KIND(1D0)), DIMENSION(ncolumnsDataOutSUEWS) :: dataOutLineSUEWS = -999
      REAL(KIND(1D0)), DIMENSION(ncolumnsDataOutSnow) :: dataOutLineSnow = -999
      REAL(KIND(1D0)), DIMENSION(ncolumnsDataOutESTM) :: dataOutLineESTM = -999
      REAL(KIND(1D0)), DIMENSION(ncolumnsDataOutEHC) :: dataOutLineEHC = -999
      REAL(KIND(1D0)), DIMENSION(ncolumnsDataOutRSL) :: dataoutLineRSL = -999
      REAL(KIND(1D0)), DIMENSION(ncolumnsDataOutBEERS) :: dataOutLineBEERS = -999
      REAL(KIND(1D0)), DIMENSION(ncolumnsDataOutDebug) :: dataOutLineDebug = -999
      REAL(KIND(1D0)), DIMENSION(ncolumnsDataOutSPARTACUS) :: dataOutLineSPARTACUS = -999
      REAL(KIND(1D0)), DIMENSION(ncolumnsDataOutDailyState) :: dataOutLineDailyState = -999
      REAL(KIND(1D0)), DIMENSION(ncolumnsDataOutSTEBBS) :: dataOutLineSTEBBS = -999
      REAL(KIND(1D0)), DIMENSION(ncolumnsDataOutNHood) :: dataOutLineNHood = -999

   CONTAINS
      ! Procedures
      PROCEDURE :: init => output_line_init
   END TYPE output_line

   TYPE, PUBLIC :: SUEWS_DEBUG
      ! This type stores the model states for debugging purposes.
      ! The states are captured at the completion of each physical module.
      ! Naming convention: state_XX_YYY
      ! XX: sequence number in the main SUEWS calculation
      ! YYY: name of the physical module
      TYPE(SUEWS_STATE) :: state_01_dailystate
      TYPE(SUEWS_STATE) :: state_02_soilmoist
      TYPE(SUEWS_STATE) :: state_03_wateruse
      TYPE(SUEWS_STATE) :: state_04_anthroemis
      TYPE(SUEWS_STATE) :: state_05_qn
      TYPE(SUEWS_STATE) :: state_06_qs
      TYPE(SUEWS_STATE) :: state_07_qhqe_lumps
      TYPE(SUEWS_STATE) :: state_08_water
      TYPE(SUEWS_STATE) :: state_09_resist
      TYPE(SUEWS_STATE) :: state_10_qe
      TYPE(SUEWS_STATE) :: state_11_qh
      TYPE(SUEWS_STATE) :: state_12_tsurf
      TYPE(SUEWS_STATE) :: state_13_rsl
      TYPE(SUEWS_STATE) :: state_14_biogenco2
      TYPE(SUEWS_STATE) :: state_15_beers
      ! TYPE(SUEWS_STATE) :: state_snow ! unavailable - to be added #234
   CONTAINS
      PROCEDURE :: init => init_suews_debug
   END TYPE SUEWS_DEBUG

CONTAINS

   !===========================================================================
   ! Error state methods
   !===========================================================================

   SUBROUTINE set_error_state(self, code, message)
      !> Set error state with code and message
      CLASS(error_state), INTENT(INOUT) :: self
      INTEGER, INTENT(IN) :: code
      CHARACTER(LEN=*), INTENT(IN) :: message
      INTEGER :: msg_len

      self%flag = .TRUE.
      self%code = code
      msg_len = MIN(LEN_TRIM(message), 512)
      self%message = message(1:msg_len)
   END SUBROUTINE set_error_state

   SUBROUTINE reset_error_state(self)
      !> Reset error state to default (no error)
      CLASS(error_state), INTENT(INOUT) :: self

      self%flag = .FALSE.
      self%code = 0
      self%message = ''
      self%has_fatal = .FALSE.
      self%count = 0
      self%n_total = 0
      self%n_stamped = 0
   END SUBROUTINE reset_error_state

   SUBROUTINE clear_fatal_error_state(self)
      !> Clear the fatal-error fields only, leaving the warning log intact.
      !> Used by the per-timestep sync so warnings persist for the whole run (GH#1737).
      CLASS(error_state), INTENT(INOUT) :: self

      self%flag = .FALSE.
      self%code = 0
      self%message = ''
   END SUBROUTINE clear_fatal_error_state

   FUNCTION has_error_state(self) RESULT(has_err)
      !> Check if error state indicates an error
      CLASS(error_state), INTENT(IN) :: self
      LOGICAL :: has_err

      has_err = self%flag
   END FUNCTION has_error_state

   SUBROUTINE report_error_impl(self, message, location, is_fatal, timer)
      !> Report an error/warning to the error log.
      !> Non-fatal warnings are capped at MAX_WARNING_LOG entries to prevent
      !> unbounded memory growth in long simulations.  Fatal entries are
      !> always stored regardless of the cap.
      CLASS(error_state), INTENT(INOUT) :: self
      CHARACTER(LEN=*), INTENT(IN) :: message
      CHARACTER(LEN=*), INTENT(IN) :: location
      LOGICAL, INTENT(IN), OPTIONAL :: is_fatal
      TYPE(SUEWS_TIMER), INTENT(IN), OPTIONAL :: timer

      INTEGER, PARAMETER :: MAX_WARNING_LOG = 512
      TYPE(error_entry), ALLOCATABLE :: temp(:)
      TYPE(SUEWS_TIMER) :: timer_use
      INTEGER :: new_size
      LOGICAL :: fatal

      fatal = .FALSE.
      IF (PRESENT(is_fatal)) fatal = is_fatal

      IF (fatal) THEN
         self%has_fatal = .TRUE.
         self%flag = .TRUE.
         self%message = message
      END IF

      ! Every report is counted, so a capped log cannot under-report (GH#1737)
      self%n_total = self%n_total + 1

      ! Cap non-fatal entries to avoid unbounded allocation in year-long runs
      IF (.NOT. fatal .AND. self%count >= MAX_WARNING_LOG) RETURN

      ! Use provided timer or default to zeros
      IF (PRESENT(timer)) THEN
         timer_use = timer
      ELSE
         timer_use%iy = 0
         timer_use%id = 0
         timer_use%it = 0
         timer_use%imin = 0
      END IF

      ! Grow array if needed
      IF (.NOT. ALLOCATED(self%log)) THEN
         ALLOCATE (self%log(16))
      ELSE IF (self%count >= SIZE(self%log)) THEN
         new_size = SIZE(self%log)*2
         ALLOCATE (temp(new_size))
         temp(1:self%count) = self%log(1:self%count)
         CALL MOVE_ALLOC(temp, self%log)
      END IF

      ! Append entry
      self%count = self%count + 1
      self%log(self%count)%timer = timer_use
      self%log(self%count)%message = message
      self%log(self%count)%location = location
      self%log(self%count)%is_fatal = fatal
   END SUBROUTINE report_error_impl

   SUBROUTINE stamp_pending_error_entries(self, timer)
      !> Stamp every entry logged since the previous call with the current timer.
      !> Call sites inside physics routines rarely hold the timer, so the driver
      !> stamps once per timestep instead (GH#1737).
      CLASS(error_state), INTENT(INOUT) :: self
      TYPE(SUEWS_TIMER), INTENT(IN) :: timer
      INTEGER :: i

      DO i = self%n_stamped + 1, self%count
         self%log(i)%timer = timer
      END DO
      self%n_stamped = self%count
   END SUBROUTINE stamp_pending_error_entries

   SUBROUTINE clear_error_log(self)
      !> Clear the error log and reset all error state
      CLASS(error_state), INTENT(INOUT) :: self

      IF (ALLOCATED(self%log)) DEALLOCATE (self%log)
      self%count = 0
      self%n_total = 0
      self%n_stamped = 0
      self%has_fatal = .FALSE.
      self%flag = .FALSE.
      self%code = 0
      self%message = ''
   END SUBROUTINE clear_error_log

   !===========================================================================

   SUBROUTINE init_suews_debug(self, nlayer, ndepth)
      CLASS(SUEWS_DEBUG), INTENT(inout) :: self
      INTEGER, INTENT(in) :: nlayer, ndepth

      ! Initialise the SUEWS_DEBUG type
      CALL self%state_01_dailystate%ALLOCATE(nlayer, ndepth)
      CALL self%state_02_soilmoist%ALLOCATE(nlayer, ndepth)
      CALL self%state_03_wateruse%ALLOCATE(nlayer, ndepth)
      CALL self%state_04_anthroemis%ALLOCATE(nlayer, ndepth)
      CALL self%state_05_qn%ALLOCATE(nlayer, ndepth)
      CALL self%state_06_qs%ALLOCATE(nlayer, ndepth)
      CALL self%state_09_resist%ALLOCATE(nlayer, ndepth)
      CALL self%state_10_qe%ALLOCATE(nlayer, ndepth)
      CALL self%state_11_qh%ALLOCATE(nlayer, ndepth)
      CALL self%state_12_tsurf%ALLOCATE(nlayer, ndepth)
      CALL self%state_13_rsl%ALLOCATE(nlayer, ndepth)
      CALL self%state_14_biogenco2%ALLOCATE(nlayer, ndepth)
      CALL self%state_15_beers%ALLOCATE(nlayer, ndepth)
      ! CALL self%state_snow%init() ! unavailable - to be added #234
   END SUBROUTINE init_suews_debug

   SUBROUTINE output_line_init(self)
      CLASS(output_line), INTENT(inout) :: self

      ! Set default values
      self%datetimeLine = -999.0
      self%dataOutLineSUEWS = -999.0
      self%dataOutLineSnow = -999.0
      self%dataOutLineESTM = -999.0
      self%dataOutLineEHC = -999.0
      self%dataOutLineRSL = -999.0
      self%dataOutLineBEERS = -999.0
      self%dataOutLineDebug = -999.0
      self%dataOutLineSPARTACUS = -999.0
      self%dataOutLineDailyState = -999.0
      self%dataOutLineSTEBBS = -999.0
      self%dataOutLineNHood = -999.0
   END SUBROUTINE output_line_init

   SUBROUTINE allocSUEWSState_c(self, nlayer, ndepth)
      IMPLICIT NONE
      CLASS(SUEWS_STATE), INTENT(inout) :: self
      INTEGER, INTENT(in) :: nlayer
      INTEGER, INTENT(in) :: ndepth

      CALL self%DEALLOCATE()
      CALL self%hydroState%ALLOCATE(nlayer)
      CALL self%heatState%ALLOCATE(nsurf, nlayer, ndepth)

   END SUBROUTINE allocSUEWSState_c

   SUBROUTINE deallocSUEWSState_c(self)
      IMPLICIT NONE
      CLASS(SUEWS_STATE), INTENT(inout) :: self

      CALL self%hydroState%DEALLOCATE()
      CALL self%heatState%DEALLOCATE()
      CALL self%stebbsState%DEALLOCATE()

   END SUBROUTINE deallocSUEWSState_c

   SUBROUTINE reset_atm_state(self)
      ! Reset atmospheric state variables to prevent state pollution
      ! between different simulation runs in the same Python process
      IMPLICIT NONE
      CLASS(SUEWS_STATE), INTENT(inout) :: self

      ! Reset the critical atmospheric state variables that cause QE/QH discrepancies
      self%atmState%RA_h = 0.0D0
      self%atmState%RS = 0.0D0
      self%atmState%u_star = 0.0D0
      self%atmState%t_star = 0.0D0
      self%atmState%RB = 0.0D0
      self%atmState%L_mod = 0.0D0
      self%atmState%z_l = 0.0D0
      self%atmState%rss_surf = 0.0D0

   END SUBROUTINE reset_atm_state





   SUBROUTINE allocate_site_prm_c(self, nlayer)
      CLASS(SUEWS_SITE), INTENT(inout) :: self
      INTEGER, INTENT(in) :: nlayer
      CALL self%DEALLOCATE()
      ALLOCATE (self%sfr_roof(nlayer))
      ALLOCATE (self%sfr_wall(nlayer))

   END SUBROUTINE allocate_site_prm_c

   SUBROUTINE deallocate_site_prm_c(self)
      IMPLICIT NONE

      CLASS(SUEWS_SITE), INTENT(inout) :: self

      IF (ALLOCATED(self%sfr_roof)) DEALLOCATE (self%sfr_roof)
      IF (ALLOCATED(self%sfr_wall)) DEALLOCATE (self%sfr_wall)

   END SUBROUTINE deallocate_site_prm_c



   SUBROUTINE SUEWS_cal_surf( &
      self, & !inout
      config & !input
      ) ! output
      IMPLICIT NONE

      CLASS(SUEWS_SITE), INTENT(INOUT) :: self
      TYPE(SUEWS_CONFIG), INTENT(IN) :: config

      ! REAL(KIND(1D0)), DIMENSION(nlayer) :: sfr_roof ! individual building fraction at each layer
      REAL(KIND(1D0)), DIMENSION(:), ALLOCATABLE :: dz_ind ! individual net building height at each layer
      ! REAL(KIND(1D0)), DIMENSION(nlayer) :: sfr_wall ! individual net building height at each layer
      REAL(KIND(1D0)), DIMENSION(:), ALLOCATABLE :: perimeter_ind ! individual building perimeter at each layer
      ASSOCIATE ( &
         StorageHeatMethod => config%StorageHeatMethod, &
         NetRadiationMethod => config%NetRadiationMethod, &
         nlayer => self%nlayer, &
         ! sfr_surf => siteInfo%sfr_surf, &
         pavedPrm => self%lc_paved, &
         bldgPrm => self%lc_bldg, &
         evetrPrm => self%lc_evetr, &
         dectrPrm => self%lc_dectr, &
         grassPrm => self%lc_grass, &
         bsoilPrm => self%lc_bsoil, &
         waterPrm => self%lc_water, &
         VegFraction => self%VegFraction, &
         ImpervFraction => self%ImpervFraction, &
         PervFraction => self%PervFraction, &
         NonWaterFraction => self%NonWaterFraction, &
         sfr_roof => self%sfr_roof, &
         sfr_wall => self%sfr_wall, &
         sfr_surf => self%sfr_surf, &
         ! spartacusPrm => siteInfo%spartacus, &
         height => self%spartacus%height, &
         ! spartacusLayerPrm => siteInfo%spartacusLayerPrm, &
         building_frac => self%spartacus_layer%building_frac, &
         building_scale => self%spartacus_layer%building_scale &
         &)
         ! StorageHeatMethod = config%StorageHeatMethod
         ! NetRadiationMethod = config%NetRadiationMethod
         ! ALLOCATE (sfr_roof(nlayer))
         ! ALLOCATE (sfr_wall(nlayer))
         ALLOCATE (dz_ind(nlayer))
         ALLOCATE (perimeter_ind(nlayer))

         sfr_surf = [pavedPrm%sfr, bldgPrm%sfr, evetrPrm%sfr, dectrPrm%sfr, grassPrm%sfr, bsoilPrm%sfr, waterPrm%sfr]

         ! building_frac = spartacusLayerPrm%building_frac
         ! building_scale = spartacusLayerPrm%building_scale
         ! height = spartacusPrm%height

         VegFraction = sfr_surf(ConifSurf) + sfr_surf(DecidSurf) + sfr_surf(GrassSurf)
         ImpervFraction = sfr_surf(PavSurf) + sfr_surf(BldgSurf)
         PervFraction = 1 - ImpervFraction
         NonWaterFraction = 1 - sfr_surf(WaterSurf)

         IF (StorageHeatMethod == SHM_EHC .OR. NetRadiationMethod > 1000) THEN
            ! get individual building fractions of each layer
            ! NB.: sum(sfr_roof) = building_frac(1)
            sfr_roof = 0.
            IF (nlayer > 1) sfr_roof(1:nlayer - 1) = building_frac(1:nlayer - 1) - building_frac(2:nlayer)
            sfr_roof(nlayer) = building_frac(nlayer)

            ! get individual net building height of each layer
            dz_ind = 0.
            dz_ind(1:nlayer) = height(2:nlayer + 1) - height(1:nlayer)

            ! get individual building perimeter of each layer
            ! this is from eq. 8 in SS documentation:
            ! https://github.com/ecmwf/spartacus-surface/blob/master/doc/spartacus_surface_documentation.pdf
            perimeter_ind = 0.
            perimeter_ind(1:nlayer) = 4.*building_frac(1:nlayer)/building_scale(1:nlayer)

            ! sfr_wall stands for individual wall area
            ! get individual wall area at each layer
            sfr_wall = 0.
            ! this is from eq. 1 in SS documentation:
            ! https://github.com/ecmwf/spartacus-surface/blob/master/doc/spartacus_surface_documentation.pdf
            sfr_wall(1:nlayer) = perimeter_ind(1:nlayer)*dz_ind(1:nlayer)
         END IF

      END ASSOCIATE

   END SUBROUTINE SUEWS_cal_surf

   SUBROUTINE check_and_reset_unsafe_states(self, ref_state)
      CLASS(SUEWS_STATE), INTENT(inout) :: self
      TYPE(SUEWS_STATE), INTENT(in) :: ref_state

      ! Direct checks for each component
      IF (.NOT. self%flagState%iter_safe) THEN
         self%flagState = ref_state%flagState
      END IF

      IF (.NOT. self%anthroemisState%iter_safe) THEN
         self%anthroemisState = ref_state%anthroemisState
      END IF

      IF (.NOT. self%ohmState%iter_safe) THEN
         self%ohmState = ref_state%ohmState
      END IF

      IF (.NOT. self%solarState%iter_safe) THEN
         self%solarState = ref_state%solarState
      END IF

      IF (.NOT. self%atmState%iter_safe) THEN
         self%atmState = ref_state%atmState
      END IF

      IF (.NOT. self%phenState%iter_safe) THEN
         self%phenState = ref_state%phenState
      END IF

      IF (.NOT. self%snowState%iter_safe) THEN
         self%snowState = ref_state%snowState
      END IF

      IF (.NOT. self%hydroState%iter_safe) THEN
         self%hydroState = ref_state%hydroState
      END IF

      IF (.NOT. self%heatState%iter_safe) THEN
         self%heatState = ref_state%heatState
      END IF

      IF (.NOT. self%roughnessState%iter_safe) THEN
         self%roughnessState = ref_state%roughnessState
      END IF

      IF (.NOT. self%stebbsState%iter_safe) THEN
         self%stebbsState = ref_state%stebbsState
         ! Keep stebbs_bldg_init synchronised with stebbsState%buildings(:) across
         ! inner-iteration rollbacks so a Pass-1 initialisation cannot leave
         ! stebbs_bldg_init = 1 while buildings(:) is rolled back (flagState%iter_safe is .TRUE.).
         self%flagState%stebbs_bldg_init = ref_state%flagState%stebbs_bldg_init
      END IF

      IF (.NOT. self%nhoodState%iter_safe) THEN
         self%nhoodState = ref_state%nhoodState
      END IF
   END SUBROUTINE check_and_reset_unsafe_states

END MODULE module_ctrl_type
