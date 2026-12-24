MODULE module_ctrl_const_mathconst

   IMPLICIT NONE

   REAL(KIND(1D0)), PARAMETER :: pi = 3.141592653589793D0 ! circle circumference / diameter
   REAL(KIND(1D0)), PARAMETER :: DEG2RAD = pi/180.0D0 ! [rad degree-1]
   REAL(KIND(1D0)), PARAMETER :: RAD2DEG = 180.0D0/pi ! [degree rad-1]

END MODULE module_ctrl_const_mathconst

!----------------------------------------------------------------------------------
MODULE module_ctrl_const_physconst

   IMPLICIT NONE

   REAL(KIND(1D0)), PARAMETER :: sec_per_hour = 3600.0D0, sec_per_day = 86400.0D0, min_per_day = 1440.0D0 ! SI time conversions
   REAL(KIND(1D0)), PARAMETER :: arcsec_per_deg = 3600.0D0 ! arcseconds per degree
   REAL(KIND(1D0)), PARAMETER :: C2K = 273.15D0 ! SI Celsius-to-Kelvin offset [K]
   REAL(KIND(1D0)), PARAMETER :: SBConst = 5.670374419D-8 ! CODATA Stefan-Boltzmann constant [W m-2 K-4]
   REAL(KIND(1D0)), PARAMETER :: JtoumolPAR = 4.6D0 ! Convert PAR from W m-2 to umol m-2 s-1
   REAL(KIND(1D0)), PARAMETER :: KdntoPAR = 0.46D0 ! Conversion from Kdn to PAR, originally from Tsubo and Walker (2005), used in Bellucco et al. (2017)
   REAL(KIND(1D0)), PARAMETER :: lv_bolton = 2501000.0D0 ! Bolton (1980) Lv intercept [J kg-1]; empirical intercept, distinct from the wet-bulb formula
   REAL(KIND(1D0)), PARAMETER :: lv_wetbulb = 2500.25D0 ! Wet-bulb Lv intercept [kJ kg-1]; differs from lv_bolton after unit conversion
   REAL(KIND(1D0)), PARAMETER :: cp_air = 1005.0D0 ! specific heat capacity of dry air [J kg-1 K-1]; dry-air intercept in the meteorological formula
   REAL(KIND(1D0)), PARAMETER :: RHO_CP_WATER = 4.188D6 ! volumetric heat capacity of liquid water [J m-3 K-1] (CLM5.0 Technical Note, Table 2.7)
   REAL(KIND(1D0)), PARAMETER :: HPA_TO_PA = 100.0D0 ! SI hecto prefix: Pa per hPa
   REAL(KIND(1D0)), PARAMETER :: p_ref_pa_d0 = 101325.0D0 ! Standard atmosphere [Pa], SI defining value
   REAL(KIND(1D0)), PARAMETER :: eps_fp = 1.0D-12 !Epsilon for floating-point near-zero comparisons

END MODULE module_ctrl_const_physconst

!----------------------------------------------------------------------------------
MODULE module_ctrl_const_calendar

   IMPLICIT NONE

   ! Number of days in a week and 1-based weekday indices matching Day_Of_Week
   ! (suews_util_time.f95) and legacy SUEWS_Irrigation DayWat(1:7) ordering.
   INTEGER, PARAMETER :: NDAYS_WEEK = 7
   INTEGER, PARAMETER :: DOW_SUNDAY = 1
   INTEGER, PARAMETER :: DOW_MONDAY = 2
   INTEGER, PARAMETER :: DOW_TUESDAY = 3
   INTEGER, PARAMETER :: DOW_WEDNESDAY = 4
   INTEGER, PARAMETER :: DOW_THURSDAY = 5
   INTEGER, PARAMETER :: DOW_FRIDAY = 6
   INTEGER, PARAMETER :: DOW_SATURDAY = 7

   ! Day-type indices for two-day-type diurnal profiles (working day / weekend).
   INTEGER, PARAMETER :: DAYTYPE_WEEKDAY = 1
   INTEGER, PARAMETER :: DAYTYPE_WEEKEND = 2

END MODULE module_ctrl_const_calendar

!==================================================================================================
MODULE module_ctrl_const_allocate

   USE module_ctrl_const_mathconst, ONLY: DEG2RAD, RAD2DEG

   IMPLICIT NONE

   ! ---- Surface types ---------------------------------------------------------------------------
   INTEGER, PARAMETER :: nsurf = 7 !Total number of surfaces
   INTEGER, PARAMETER :: NVegSurf = 3 !Number of surfaces that are vegetated
   INTEGER, PARAMETER :: ndepth = 5 !Number of depth levels for facets

   ! SPARTACUS related
   INTEGER, PARAMETER :: nspec = 1 !Number of spectral bands
   INTEGER, PARAMETER :: nsw = 1 !Number of shortwave bands
   INTEGER, PARAMETER :: nlw = 1 !Number of longwave bands
   INTEGER, PARAMETER :: ncol = 1 !Number of tiles used: SUEWS does not have multiple tiles so ncol=1

   INTEGER, PARAMETER :: PavSurf = 1, & !When all surfaces considered together (1-7)
                         BldgSurf = 2, &
                         ConifSurf = 3, &
                         DecidSurf = 4, &
                         GrassSurf = 5, & !New surface classes: Grass = 5th/7 surfaces
                         BSoilSurf = 6, & !New surface classes: Bare soil = 6th/7 surfaces
                         WaterSurf = 7, &
                         ExcessSurf = 8, & !Runoff or subsurface soil in WGWaterDist
                         ivConif = 1, & !When only vegetated surfaces considered (1-3)
                         ivDecid = 2, &
                         ivGrass = 3

   ! STEBBS Related
   INTEGER, PARAMETER :: nbtypes = 1 ! Number of building archetypes. TODO: Make dynamic

   ! ---- Set number of columns in output files ---------------------------------------------------
   INTEGER, PARAMETER :: ncolumnsDataOutSUEWS = 88 + 7 + 7 + 7 + 7, & !Main output file (_5.txt): base + Ts_surf + Ts_surf_dyohm + qn_surf + qs_surf
                         ncolumnsDataOutSnow = 103, &
                         ncolumnsDataOutBEERS = 34, &
                         ncolumnsdataOutBL = 22, &
                         ncolumnsDataOutESTM = 5 + 27, &
                         ncolumnsDataOutEHC = 5 + 7*2 + 15*(1 + 4 + 2)*2 + 7, &
                         ncolumnsDataOutDailyState = 52, &
                         ncolumnsDataOutRSL = 30*4 + 5 + 13 + 2, &
                         ncolumnsDataOutDebug = 1 + 5 + 103 + 14 + 5 + 4 + 3 + 1, &
                         ncolumnsDataOutSPARTACUS = 5 + 8 + 8*15 + 3 + 6*15 + 2*15 + 4 + 1 + 2*15 + 2 + 8*15, &
                         ncolumnsDataOutSTEBBS = 5 + 82, &
                         ncolumnsDataOutNHood = 5 + 1

   ! ---- Define arrays at daily timestep ---------------------------------------------------------
   INTEGER, PARAMETER :: ndays = 366 !Max no. days in a year used to specify size of daily arrays

END MODULE module_ctrl_const_allocate

!==================================================================================================
MODULE module_ctrl_const_datain

   IMPLICIT NONE

   INTEGER :: SuppressWarnings = 1 ! Set to 1 to suppress warning output

END MODULE module_ctrl_const_datain

!==================================================================================================
MODULE module_ctrl_const_default

   IMPLICIT NONE

   REAL(KIND(1D0)) :: notUsed = -55.55
   INTEGER :: notUsedI = -55

END MODULE module_ctrl_const_default

!===================================================================================
MODULE module_ctrl_const_gas

   IMPLICIT NONE

   REAL(KIND(1D0)) :: comp = 0.9995
   REAL(KIND(1D0)) :: epsil = 0.62197 !ratio molecular weight of water vapour/dry air (kg/mol/kg/mol)
   REAL(KIND(1D0)) :: epsil_gkg = 621.97 !ratio molecular weight of water vapour/dry air in g/kg
   REAL(KIND(1D0)) :: dry_gas = 8.31451 !Dry gas constant (J/k/mol)
   REAL(KIND(1D0)) :: gas_ct_wat = 461.05 !Gas constant for water (J/kg/K)
   REAL(KIND(1D0)) :: molar = 0.028965 !Dry air molar fraction in kg/mol
   REAL(KIND(1D0)) :: molar_wat_vap = 0.0180153 !Molar fraction of water vapour in kg/mol
   REAL(KIND(1D0)) :: gas_ct_dry = 8.31451/0.028965 !j/kg/k=dry_gas/molar
   REAL(KIND(1D0)) :: gas_ct_wv = 8.31451/0.0180153 !j/kg/kdry_gas/molar_wat_vap

END MODULE module_ctrl_const_gas

!----------------------------------------------------------------------------------

! Integer option codes shared with the Python schema and Rust bridge.
MODULE module_ctrl_const_options
   IMPLICIT NONE
   PRIVATE

   ! NetRadiationMethod. Named as in the data model: no suffix is NARP, _SURFACE
   ! and _ZENITH are its variants, LDOWN_SS_* is SPARTACUS.
   INTEGER, PARAMETER, PUBLIC :: NETRAD_OBSERVED = 0
   INTEGER, PARAMETER, PUBLIC :: NETRAD_LDOWN_OBSERVED = 1
   INTEGER, PARAMETER, PUBLIC :: NETRAD_LDOWN_CLOUD = 2
   INTEGER, PARAMETER, PUBLIC :: NETRAD_LDOWN_AIR = 3
   INTEGER, PARAMETER, PUBLIC :: NETRAD_LDOWN_SURFACE = 11
   INTEGER, PARAMETER, PUBLIC :: NETRAD_LDOWN_CLOUD_SURFACE = 12
   INTEGER, PARAMETER, PUBLIC :: NETRAD_LDOWN_AIR_SURFACE = 13
   INTEGER, PARAMETER, PUBLIC :: NETRAD_LDOWN_ZENITH = 100
   INTEGER, PARAMETER, PUBLIC :: NETRAD_LDOWN_CLOUD_ZENITH = 200
   INTEGER, PARAMETER, PUBLIC :: NETRAD_LDOWN_AIR_ZENITH = 300
   INTEGER, PARAMETER, PUBLIC :: NETRAD_LDOWN_SS_OBSERVED = 1001
   INTEGER, PARAMETER, PUBLIC :: NETRAD_LDOWN_SS_CLOUD = 1002
   INTEGER, PARAMETER, PUBLIC :: NETRAD_LDOWN_SS_AIR = 1003

   INTEGER, PARAMETER, PUBLIC :: SHM_OBSERVED = 0
   INTEGER, PARAMETER, PUBLIC :: SHM_OHM = 1
   INTEGER, PARAMETER, PUBLIC :: SHM_ANOHM = 3 ! retired (GH#2907): code kept so callers that bypass the data model are refused
   INTEGER, PARAMETER, PUBLIC :: SHM_ESTM = 4
   INTEGER, PARAMETER, PUBLIC :: SHM_EHC = 5
   INTEGER, PARAMETER, PUBLIC :: SHM_DYOHM = 6
   INTEGER, PARAMETER, PUBLIC :: SHM_STEBBS = 7
   INTEGER, PARAMETER, PUBLIC :: SHM_DYOHM_BUILDING = 8

   INTEGER, PARAMETER, PUBLIC :: OHM_QF_EXCLUDE = 0
   INTEGER, PARAMETER, PUBLIC :: OHM_QF_INCLUDE = 1

   INTEGER, PARAMETER, PUBLIC :: DIAG_OFF = 0
   INTEGER, PARAMETER, PUBLIC :: DIAG_ON = 1

   INTEGER, PARAMETER, PUBLIC :: STEBBS_NONE = 0
   INTEGER, PARAMETER, PUBLIC :: STEBBS_DEFAULT = 1
   INTEGER, PARAMETER, PUBLIC :: STEBBS_PROVIDED = 2

   INTEGER, PARAMETER, PUBLIC :: RC_DEFAULT = 0
   INTEGER, PARAMETER, PUBLIC :: RC_PROVIDED = 1
   INTEGER, PARAMETER, PUBLIC :: RC_PARAMETERISE = 2

   INTEGER, PARAMETER, PUBLIC :: SETPOINT_CONSTANT = 0
   INTEGER, PARAMETER, PUBLIC :: SETPOINT_DEPENDENT = 1
   INTEGER, PARAMETER, PUBLIC :: SETPOINT_SCHEDULED = 2

   INTEGER, PARAMETER, PUBLIC :: SNOW_DISABLED = 0
   INTEGER, PARAMETER, PUBLIC :: SNOW_ENABLED = 1

   ! SMDMethod: the kernel models the soil moisture deficit for SMD_MODELLED
   ! and reads it from forcing for any code above it.
   INTEGER, PARAMETER, PUBLIC :: SMD_MODELLED = 0
   INTEGER, PARAMETER, PUBLIC :: SMD_OBSERVED = 1

   INTEGER, PARAMETER, PUBLIC :: WATER_USE_MODELLED = 0
   INTEGER, PARAMETER, PUBLIC :: WATER_USE_OBSERVED = 1

   INTEGER, PARAMETER, PUBLIC :: EVAP_RUTTER = 1
   INTEGER, PARAMETER, PUBLIC :: EVAP_SHUTTLEWORTH = 2

   INTEGER, PARAMETER, PUBLIC :: LAI_OBSERVED = 0
   INTEGER, PARAMETER, PUBLIC :: LAI_MODELLED = 1

   INTEGER, PARAMETER, PUBLIC :: EHC_COUPLING_EXPLICIT = 0
   INTEGER, PARAMETER, PUBLIC :: EHC_COUPLING_IMPLICIT = 1

   INTEGER, PARAMETER, PUBLIC :: EHC_STABILITY_OFF = 0
   INTEGER, PARAMETER, PUBLIC :: EHC_STABILITY_RELAX = 1
   INTEGER, PARAMETER, PUBLIC :: EHC_STABILITY_SECANT = 2

   ! RoughLenMomMethod. The data model also lists 5 (ALTERNATIVE), a reserved
   ! code that validation rejects; the kernel has no scheme for it.
   INTEGER, PARAMETER, PUBLIC :: Z0M_FIXED = 1
   INTEGER, PARAMETER, PUBLIC :: Z0M_VARIABLE = 2
   INTEGER, PARAMETER, PUBLIC :: Z0M_MACDONALD = 3
   INTEGER, PARAMETER, PUBLIC :: Z0M_LAMBDAP_DEPENDENT = 4

   INTEGER, PARAMETER, PUBLIC :: Z0H_BRUTSAERT = 1
   INTEGER, PARAMETER, PUBLIC :: Z0H_KAWAI = 2
   INTEGER, PARAMETER, PUBLIC :: Z0H_VOOGT_GRIMMOND = 3
   INTEGER, PARAMETER, PUBLIC :: Z0H_KANDA = 4
   INTEGER, PARAMETER, PUBLIC :: Z0H_ADAPTIVE = 5

   ! StabilityMethod. The data model reserves 0 and 1 (rejected at
   ! validation) and does not list 5, which only the kernel names.
   INTEGER, PARAMETER, PUBLIC :: STABILITY_HOEGSTROM = 2
   INTEGER, PARAMETER, PUBLIC :: STABILITY_CAMPBELL_NORMAN = 3
   INTEGER, PARAMETER, PUBLIC :: STABILITY_BUSINGER_HOEGSTROM = 4
   INTEGER, PARAMETER, PUBLIC :: STABILITY_CHENG_BRUTSAERT = 5

   INTEGER, PARAMETER, PUBLIC :: RSL_METHOD_MOST = 0
   INTEGER, PARAMETER, PUBLIC :: RSL_METHOD_HF08 = 1
   INTEGER, PARAMETER, PUBLIC :: RSL_METHOD_VARIABLE = 2

   INTEGER, PARAMETER, PUBLIC :: RSL_LEVEL_NONE = 0
   INTEGER, PARAMETER, PUBLIC :: RSL_LEVEL_BASIC = 1
   INTEGER, PARAMETER, PUBLIC :: RSL_LEVEL_DETAILED = 2

   INTEGER, PARAMETER, PUBLIC :: FAI_OBSERVED = 0
   INTEGER, PARAMETER, PUBLIC :: FAI_MODELLED = 1

   ! EmissionsMethod. Two codes stand alone; every other valid code is packed
   ! as EMISSIONS_PACK_BASE * biogenic + heat, where the units digit (heat,
   ! QF_HEAT_*) picks the anthropogenic heat basis and whether anthropogenic
   ! CO2 is detailed (4 to 6) or QF-linked (1 to 3), and the tens digit
   ! (biogenic, BIOCO2_*) picks the biogenic CO2 scheme. Read packed codes
   ! through the functions below, never by digit arithmetic at the call site.
   INTEGER, PARAMETER, PUBLIC :: EMISSIONS_OBSERVED = 0
   INTEGER, PARAMETER, PUBLIC :: EMISSIONS_STEBBS = 7
   INTEGER, PARAMETER, PUBLIC :: EMISSIONS_PACK_BASE = 10

   INTEGER, PARAMETER, PUBLIC :: QF_HEAT_L11 = 1
   INTEGER, PARAMETER, PUBLIC :: QF_HEAT_J11 = 2
   INTEGER, PARAMETER, PUBLIC :: QF_HEAT_L11_UPDATED = 3
   INTEGER, PARAMETER, PUBLIC :: QF_HEAT_L11_DETAILED = 4
   INTEGER, PARAMETER, PUBLIC :: QF_HEAT_J11_DETAILED = 5
   INTEGER, PARAMETER, PUBLIC :: QF_HEAT_L11_UPDATED_DETAILED = 6

   INTEGER, PARAMETER, PUBLIC :: BIOCO2_NONE = 0
   INTEGER, PARAMETER, PUBLIC :: BIOCO2_RECTANGULAR = 1
   INTEGER, PARAMETER, PUBLIC :: BIOCO2_BELLUCCO_LOCAL = 2
   INTEGER, PARAMETER, PUBLIC :: BIOCO2_BELLUCCO_GENERAL = 3
   INTEGER, PARAMETER, PUBLIC :: BIOCO2_CONDUCTANCE = 4

   ! Returned by emissions_qf_basis when the units digit names no heat basis.
   INTEGER, PARAMETER :: NO_QF_BASIS = -1

   PUBLIC :: emissions_heat, emissions_is_packed, emissions_qf_basis, &
             emissions_qf_detailed, emissions_has_co2, emissions_uses_bioco2

CONTAINS

   ! Units digit of an EmissionsMethod code (heat basis and CO2 detail).
   PURE ELEMENTAL INTEGER FUNCTION emissions_heat(code)
      INTEGER, INTENT(IN) :: code
      emissions_heat = MOD(code, EMISSIONS_PACK_BASE)
   END FUNCTION emissions_heat

   ! True for the thirty modelled codes 1 to 6, 11 to 16, ..., 41 to 46.
   PURE ELEMENTAL LOGICAL FUNCTION emissions_is_packed(code)
      INTEGER, INTENT(IN) :: code
      INTEGER :: biogenic ! biogenic CO2 digit of the code [-]
      biogenic = code/EMISSIONS_PACK_BASE
      emissions_is_packed = emissions_heat(code)>=QF_HEAT_L11 &
                            .AND. emissions_heat(code)<=QF_HEAT_L11_UPDATED_DETAILED &
                            .AND. biogenic>=BIOCO2_NONE .AND. biogenic<=BIOCO2_CONDUCTANCE
   END FUNCTION emissions_is_packed

   ! Heat basis named by the units digit, as QF_HEAT_L11, QF_HEAT_J11 or
   ! QF_HEAT_L11_UPDATED (the detailed digits share their basis), or
   ! NO_QF_BASIS when the digit is outside 1 to 6.
   PURE ELEMENTAL INTEGER FUNCTION emissions_qf_basis(code)
      INTEGER, INTENT(IN) :: code
      IF (emissions_heat(code)>=QF_HEAT_L11 &
          .AND. emissions_heat(code)<=QF_HEAT_L11_UPDATED_DETAILED) THEN
         emissions_qf_basis = MOD(emissions_heat(code) - QF_HEAT_L11, QF_HEAT_L11_UPDATED) + QF_HEAT_L11
      ELSE
         emissions_qf_basis = NO_QF_BASIS
      END IF
   END FUNCTION emissions_qf_basis

   ! True when the units digit asks for detailed anthropogenic CO2 (4 to 6).
   PURE ELEMENTAL LOGICAL FUNCTION emissions_qf_detailed(code)
      INTEGER, INTENT(IN) :: code
      emissions_qf_detailed = emissions_heat(code)>=QF_HEAT_L11_DETAILED &
                              .AND. emissions_heat(code)<=QF_HEAT_L11_UPDATED_DETAILED
   END FUNCTION emissions_qf_detailed

   ! True for every code above the plain QF range, i.e. 11 and over.
   PURE ELEMENTAL LOGICAL FUNCTION emissions_has_co2(code)
      INTEGER, INTENT(IN) :: code
      emissions_has_co2 = code>EMISSIONS_PACK_BASE
   END FUNCTION emissions_has_co2

   ! True when a packed code selects the biogenic CO2 scheme `scheme`.
   PURE ELEMENTAL LOGICAL FUNCTION emissions_uses_bioco2(code, scheme)
      INTEGER, INTENT(IN) :: code
      INTEGER, INTENT(IN) :: scheme
      emissions_uses_bioco2 = emissions_is_packed(code) .AND. code/EMISSIONS_PACK_BASE==scheme
   END FUNCTION emissions_uses_bioco2

END MODULE module_ctrl_const_options
