! Limits of the T2 plausibility check (gh#3164).
!
! is_T2_implausible compares the departure of T2 from the forcing air
! temperature with what the wind, longwave radiation and humidity of the
! timestep can explain. The cases below place T2 just inside and just outside
! a limit that follows from the energy balance written out here.
PROGRAM test_rslprof
   USE module_ctrl_const_physconst, ONLY: C2K, SBConst
   USE module_phys_rslprof, ONLY: is_T2_implausible
   USE module_test_framework
   USE, INTRINSIC :: ieee_arithmetic, ONLY: ieee_value, ieee_quiet_nan
   IMPLICIT NONE

   ! Air of 1.2 kg m-3 and 1005 J kg-1 K-1 at 15 degC, 1013 hPa
   REAL(KIND(1D0)), PARAMETER :: TAIR = 15.0D0, DENS = 1.2D0, CP = 1005.0D0
   REAL(KIND(1D0)), PARAMETER :: SLOPE = 1.1D0, PSYC = 0.66D0 ! [hPa K-1]
   REAL(KIND(1D0)), PARAMETER :: L_BLACK = SBConst*(TAIR + C2K)**4 ! overcast: sky as warm as the air
   REAL(KIND(1D0)), PARAMETER :: DEFICIT = 80.0D0 ! longwave below that of the air [W m-2]
   REAL(KIND(1D0)), PARAMETER :: VPD = 5.0D0 ! [hPa]
   REAL(KIND(1D0)), PARAMETER :: STEP = 0.01D0 ! distance from the limit [degC]

   CALL start_suite('rslprof')
   CALL test_overcast_and_humid()
   CALL test_sky_and_dry_air_set_the_cold_limit()
   CALL test_warm_limit_is_the_same_in_any_weather()
   CALL test_never_below_minus_twenty_degrees()
   CALL test_unknown_sky_leaves_the_fixed_limit()
   CALL finish_suite()

CONTAINS

   LOGICAL FUNCTION flagged(departure, wind, ldown, vpd)
      REAL(KIND(1D0)), INTENT(IN) :: departure, wind, ldown, vpd
      flagged = is_T2_implausible(TAIR + departure, TAIR, wind, ldown, vpd, SLOPE, PSYC, DENS, CP)
   END FUNCTION flagged

   SUBROUTINE check_limit(limit, wind, ldown, vpd, label)
      ! `limit` is signed: positive above the forcing, negative below it
      REAL(KIND(1D0)), INTENT(IN) :: limit, wind, ldown, vpd
      CHARACTER(LEN=*), INTENT(IN) :: label
      CALL check_false(flagged(limit - SIGN(STEP, limit), wind, ldown, vpd), label//': inside')
      CALL check_true(flagged(limit + SIGN(STEP, limit), wind, ldown, vpd), label//': outside')
   END SUBROUTINE check_limit

   REAL(KIND(1D0)) FUNCTION base(wind)
      ! Limit in overcast, humid air: the margin and the uptake by cold ground [degC]
      REAL(KIND(1D0)), INTENT(IN) :: wind
      base = 4.0D0 + 100.0D0/heat_loss(wind)
   END FUNCTION base

   REAL(KIND(1D0)) FUNCTION heat_loss(wind)
      ! Heat carried away per degree [W m-2 K-1], turbulence plus longwave
      REAL(KIND(1D0)), INTENT(IN) :: wind
      heat_loss = DENS*CP*0.005D0*wind + 4.0D0*SBConst*(TAIR + C2K)**3
   END FUNCTION heat_loss

   SUBROUTINE test_overcast_and_humid()
      CALL start_case('overcast and humid: the margin and the uptake by cold ground, less in stronger wind')
      CALL check_limit(-base(3.0D0), 3.0D0, L_BLACK, 0.0D0, 'cold, 3 m s-1')
      CALL check_limit(-base(10.0D0), 10.0D0, L_BLACK, 0.0D0, 'cold, 10 m s-1')
      CALL start_case('wind below 2 m s-1 counts as 2 m s-1')
      CALL check_limit(-base(2.0D0), 0.1D0, L_BLACK, 0.0D0, 'cold, calm')
      CALL start_case('a sky warmer than the air does not tighten the cold limit')
      CALL check_limit(-base(3.0D0), 3.0D0, L_BLACK + 50.0D0, 0.0D0, 'cold, warm sky')
   END SUBROUTINE test_overcast_and_humid

   SUBROUTINE test_sky_and_dry_air_set_the_cold_limit()
      CALL start_case('a clear sky adds the fall its longwave loss can sustain')
      CALL check_limit(-base(3.0D0) - DEFICIT/heat_loss(3.0D0), 3.0D0, L_BLACK - DEFICIT, 0.0D0, 'cold, clear')
      CALL start_case('dry air adds the wet-bulb depression')
      CALL check_limit(-base(3.0D0) - VPD/(SLOPE + PSYC), 3.0D0, L_BLACK, VPD, 'cold, dry')
   END SUBROUTINE test_sky_and_dry_air_set_the_cold_limit

   SUBROUTINE test_warm_limit_is_the_same_in_any_weather()
      CALL start_case('20 degC above the forcing, whatever the weather')
      CALL check_limit(20.0D0, 0.1D0, L_BLACK, 0.0D0, 'warm, calm')
      CALL check_limit(20.0D0, 10.0D0, L_BLACK, 0.0D0, 'warm, windy')
      CALL check_limit(20.0D0, 3.0D0, L_BLACK - DEFICIT, VPD, 'warm, clear and dry')
   END SUBROUTINE test_warm_limit_is_the_same_in_any_weather

   SUBROUTINE test_never_below_minus_twenty_degrees()
      CALL start_case('no weather explains more than 20 degC')
      CALL check_limit(-20.0D0, 0.1D0, L_BLACK, 60.0D0, 'cold')
   END SUBROUTINE test_never_below_minus_twenty_degrees

   SUBROUTINE test_unknown_sky_leaves_the_fixed_limit()
      ! With observed net radiation the driver sets the longwave flux to -999.
      ! Read as a flux, that would bring the limit below 20 degC in strong wind.
      REAL(KIND(1D0)), PARAMETER :: MISSING = -999.0D0, U_STRONG = 18.0D0
      REAL(KIND(1D0)) :: unknown
      unknown = ieee_value(unknown, ieee_quiet_nan)
      CALL start_case('incoming longwave unknown: 20 degC on either side')
      CALL check_limit(-20.0D0, U_STRONG, MISSING, 0.0D0, 'cold, sky missing')
      CALL check_limit(20.0D0, U_STRONG, MISSING, 0.0D0, 'warm, sky missing')
      CALL check_limit(-20.0D0, U_STRONG, unknown, 0.0D0, 'cold, sky NaN')
   END SUBROUTINE test_unknown_sky_leaves_the_fixed_limit

END PROGRAM test_rslprof
