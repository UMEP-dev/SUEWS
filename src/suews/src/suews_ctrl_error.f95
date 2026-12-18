!==================================================================================================
! Error state module for Python/SuPy interface
! This module has NO dependencies and is at the base of the module hierarchy
! Allows Python to detect Fortran errors without STOP terminating the process
!
! Error Codes (GH#1035):
!   Standard ErrorHint codes (1-99): See ErrorHint subroutine below
!   100: NARP - NetRadiationMethod value not usable
!   101: OHM  - Invalid input parameters (d, C, k, lambda_c, WS must be positive)
!   102: STEBBS - Invalid thermal parameters (d, cp, rho must be positive; x1 in [0,1])
!   103: RSL - Interpolation bounds error in interp_z
!   104: Build/ABI mismatch - output array size disagreement across compilation units
!   105: DailyState - laimethod=0 requires non-missing lai >= 0 at every timestep (GH#1296)
!   106: Storage heat - StorageHeatMethod value with no scheme behind it, e.g. the disabled ESTM (GH#1802)
!   107: Stability - Reserved or unsupported psi/phi method (GH#1783)
!   108: Stability - W16 phi functions are not implemented for RSL (GH#1784)
!   109: SPARTACUS - Invalid effective direct ground or roof albedo (GH#1857)
!   110: Stability - Non-finite input to the (z-d)/L solve in cal_Stab (GH#1962)
!   111: SPARTACUS - Fatal solver/configuration error
!   112: Stability - Non-finite or out-of-domain z/L in stability correction functions (GH#2171)
!   113: Roughness - RoughLenMomMethod value with no scheme behind it, e.g. 5 / ALTERNATIVE (GH#2105)
!   114: RSL - Non-finite stability or canopy length-scale input in RSL_cal_prms (GH#2171)
!   115: C-API bridge - buffer length mismatch across FFI boundary (GH#2085, GH#2131)
!   116: EHC - Invalid implicit coupling arrays, thermal layers, coefficients, indoor resistance or stability control (GH#2108)
!   117: DailyState - Non-finite or singular calculated LAI in update_gddlai (GH#2066, PR#2346)
!   118: DailyState - Unsupported intra-day or midnight-skipping timestep change (tstep /= tstep_prev) in SUEWS_cal_DailyState (GH#2382, PR#2388)
!   119: RSL - Invalid or non-finite forcing height relative to effective RSL canopy or displacement height in RSLProfile (GH#1883, PR#2415)
!   120: STEBBS QF - Invalid EmissionsMethod 7 coupling configuration or non-finite/negative STEBBS QEC in SUEWS_cal_Qs (GH#2373)
!   121: Water balance - Building facet aggregates partially supplied to cal_water_storage_surf (GH#2196, PR#2517)
!   122: SUEWS_cal_Qn/NARP - NetRadiationMethod does not specify an option for ldown (GH#2945, PR#2946)
!   123: SUEWS_cal_Qn - NetRadiationMethod does not specify a means to obtain kup and lup (GH#2953, PR#2954)
!
! Thread Safety:
!   Fatal errors live in thread-local storage provided by suews_ctrl_error_tls.c
!   (C11 _Thread_local, GH#1736). Every OS thread, and therefore every grid run
!   that the Rust bridge schedules on a Rayon worker, owns a private copy, so a
!   fatal error in one grid can neither leak into nor be reset by another grid.
!   Non-fatal warnings are routed through modState%errorstate (per-grid state).
!   The per-grid warning log persists for the run and is surfaced to SuPy (GH#1737).
!==================================================================================================
MODULE module_ctrl_error_state
   USE, INTRINSIC :: ISO_C_BINDING, ONLY: c_int, c_char
   IMPLICIT NONE
   PRIVATE
   PUBLIC :: reset_supy_error, set_supy_error
   PUBLIC :: supy_error_flag, get_supy_error
   PUBLIC :: SUPY_ERROR_MESSAGE_LEN

   ! Maximum stored length of a fatal error message; mirrors the C shim.
   INTEGER, PARAMETER :: SUPY_ERROR_MESSAGE_LEN = 512

   ! Thread-local fatal error store implemented in suews_ctrl_error_tls.c.
   ! Fortran code never reads the storage directly: it goes through the
   ! wrappers below so that the thread-local semantics cannot be bypassed.
   INTERFACE
      SUBROUTINE suews_tls_error_reset() BIND(C, name='suews_tls_error_reset')
      END SUBROUTINE suews_tls_error_reset

      SUBROUTINE suews_tls_error_set(code, message, msg_len) BIND(C, name='suews_tls_error_set')
         IMPORT :: c_int, c_char
         INTEGER(c_int), VALUE, INTENT(IN) :: code
         CHARACTER(KIND=c_char), DIMENSION(*), INTENT(IN) :: message
         INTEGER(c_int), VALUE, INTENT(IN) :: msg_len
      END SUBROUTINE suews_tls_error_set

      FUNCTION suews_tls_error_flag() BIND(C, name='suews_tls_error_flag') RESULT(flag)
         IMPORT :: c_int
         INTEGER(c_int) :: flag
      END FUNCTION suews_tls_error_flag

      FUNCTION suews_tls_error_code() BIND(C, name='suews_tls_error_code') RESULT(code)
         IMPORT :: c_int
         INTEGER(c_int) :: code
      END FUNCTION suews_tls_error_code

      SUBROUTINE suews_tls_error_message(buffer, buf_len) BIND(C, name='suews_tls_error_message')
         IMPORT :: c_int, c_char
         CHARACTER(KIND=c_char), DIMENSION(*), INTENT(OUT) :: buffer
         INTEGER(c_int), VALUE, INTENT(IN) :: buf_len
      END SUBROUTINE suews_tls_error_message
   END INTERFACE

CONTAINS

   SUBROUTINE reset_supy_error()
      CALL suews_tls_error_reset()
   END SUBROUTINE reset_supy_error

   SUBROUTINE set_supy_error(code, message)
      INTEGER, INTENT(IN) :: code
      CHARACTER(LEN=*), INTENT(IN) :: message
      INTEGER :: msg_len

      msg_len = MIN(LEN_TRIM(message), SUPY_ERROR_MESSAGE_LEN)
      CALL suews_tls_error_set(INT(code, c_int), message, INT(msg_len, c_int))
   END SUBROUTINE set_supy_error

   !> .TRUE. when a fatal error has been recorded on the calling thread.
   !> Replaces the former module variable of the same name; callers use
   !> IF (supy_error_flag()) RETURN.
   LOGICAL FUNCTION supy_error_flag()
      supy_error_flag = suews_tls_error_flag() /= 0_c_int
   END FUNCTION supy_error_flag

   !> Read back the calling thread's fatal error code and message.
   SUBROUTINE get_supy_error(code, message)
      INTEGER, INTENT(OUT) :: code
      CHARACTER(LEN=*), INTENT(OUT) :: message
      CHARACTER(KIND=c_char), DIMENSION(SUPY_ERROR_MESSAGE_LEN) :: buffer
      INTEGER :: i, ncopy

      code = INT(suews_tls_error_code())
      CALL suews_tls_error_message(buffer, INT(SUPY_ERROR_MESSAGE_LEN, c_int))
      message = ''
      ncopy = MIN(LEN(message), SUPY_ERROR_MESSAGE_LEN)
      DO i = 1, ncopy
         message(i:i) = buffer(i)
      END DO
   END SUBROUTINE get_supy_error

END MODULE module_ctrl_error_state

!==================================================================================================
! Module wrapper for ErrorHint to expose explicit interface with OPTIONAL parameter
MODULE module_ctrl_error
   IMPLICIT NONE
CONTAINS

SUBROUTINE ErrorHint(errh, ProblemFile, VALUE, value2, valueI, modState)
   !errh        -- Create a numbered code for the situation so get a unique message to help solve the problem
   !ProblemFile -- Filename where the problem occurs/error message
   !value       -- Error value (real number with correct type)
   !value2      -- Second error value (real number with correct type)
   !valueI      -- Error value (integer)
   !modState    -- Optional SUEWS_STATE for thread-safe warning logging
   ! Last modified -----------------------------------------------------
   ! TS  03 Apr 2026: Remove module-level warning fallback for thread safety
   ! TS  17 Jan 2026: Add optional modState for state-based warning logging
   ! TS  17 Dec 2025: Remove legacy problems.txt/warnings.txt output (Python handles logging)
   ! MH  12 Apr 2017: Error code for stability added
   ! HCW 17 Feb 2017: Write (serious) errors to problems.txt; write warnings to warnings.txt (program continues)
   ! HCW 13 Dec 2016: Tidied up and improved error hints
   ! HCW 25 May 2016: Added warning/error labels to distinguish serious errors (that stop program)
   ! LJ  02 Oct 2014: addition of comments
   ! sg  29 Jul 2014: close (500)
   ! LJ  08 Feb 2013
   !--------------------------------------------------------------------
   !
   ! Thread Safety:
   !   Warnings are logged to modState%errorstate when provided (thread-safe).
   !   If modState is absent, warnings are silently dropped (no module-level state).
   !   Fatal errors use the thread-local store through set_supy_error.

   USE module_ctrl_const_datain, ONLY: SuppressWarnings
   USE module_ctrl_error_state, ONLY: set_supy_error
   USE module_ctrl_type, ONLY: SUEWS_STATE

   IMPLICIT NONE

   REAL(KIND(1D0)) :: VALUE, value2

   CHARACTER(len=*) :: ProblemFile ! Name of the problem file
   CHARACTER(len=150) :: text1 ! Initialization of text
   TYPE(SUEWS_STATE), INTENT(INOUT), OPTIONAL :: modState
   ! CHARACTER(len=20)::filename                  !file name for writting out error info
   INTEGER :: errh, ValueI, ValueI2, ValueI3 ! v7,v8 initialised as false, HCW 28/10/2014
#ifdef wrf
   CHARACTER(len=1024) :: message ! Used to pass through function wrf_debug() by Zhenkun Li, 10/08/2018
#endif
   ! Assigned below rather than initialised here: an initialiser implies SAVE,
   ! making the buffer shared by every grid thread (GH#1741)
   CHARACTER(len=1024) :: Errmessage
   CHARACTER(len=1024) :: StopMessage ! used to pass error message to stop statement; useful to supy_driver, TS 19 Feb 2019

   ! TS 16 Jul 2018:
   ! these LOGICAL values should NOT be initialised as  is implied
   ! which will cause cross-assignment in parallel mode and thus subsequent unintentional STOP
   LOGICAL :: v1, v2, v3, v4, v5, v6, v7, v8, v9
   LOGICAL :: flag_continue_on_error

   text1 = 'unknown problem' ! Initialization of text
   Errmessage = ''
   ! WhichFile = 0 ! Initialization of file code

   ! Initialise returnTrue as false (HCW 29/10/2014)
   ! - need to do this in Fortran as values assigned in declarations are not applied
   ! on subsequent calling of the subroutine
   flag_continue_on_error = .FALSE.
   ! Initialise v1-v8 as false
   v1 = .FALSE.
   v2 = .FALSE.
   v3 = .FALSE.
   v4 = .FALSE.
   v5 = .FALSE.
   v6 = .FALSE.
   v7 = .FALSE.
   v8 = .FALSE.
   v9 = .FALSE.

   !CALL gen_ProblemsText(ProblemFile)   !Call the subroutine that opens the problem.txt file !Moved below, HCW 17 Feb 2017

   !The list of knows possible problems of the code:
   !  text1 is the error message written to the ProblemFile.
   !  v1 -v7 are different possibilities for what numbers will be written out
   !  flag_continue_on_error is true if the model run can continue. (Comment modified by HCW 17/10/2014)
   !
   ! Retired codes (GH#2752): no uncommented call passes these numbers any
   ! more, so their branches were removed; the full branches, including which
   ! values each printed, are in git history before that change. A retired
   ! number keeps the meaning listed here and is never given a different
   ! message (.claude/rules/fortran/error-reporting.md, "Retire unused
   ! ErrorHint codes"). 5, 12 and 16 have no recorded meaning and are not to be
   ! used either; the next new code is 78. A call that still passes a retired
   ! code gets the 'unknown problem' text and is fatal.
   ! W = warning (the run continued), F = fatal.
   !
   !  1 F Check value in SUEWS_SiteSelect.txt.
   !  2 F Cannot perform disaggregation.
   !  3 F Met forcing file should contain only 1 year of data.
   !  4 W Rainfall in original met forcing file exceeds intensity threshold.
   !  6 W Value obtained exceeds permitted range, setting to +/-9999 in output
   !      file.
   !  8 F Check values in SUEWS_WithinGridWaterDist.txt.
   !  9 F Check ToRunoff and ToSoilStore values in
   !      SUEWS_WithinGridWaterDist.txt.
   ! 10 F Check values in SUEWS_SiteSelect.txt.
   ! 11 F File not found.
   ! 13 F Check met forcing file.
   ! 18 F Check soil depth relative to soil moisture and capacity.
   ! 20 F skip lines, ios_out.
   ! 22 W QH_observed, QE_observed, QH_choice:
   ! 23 F CBL-sonde -need to increase size of izm:zmax,izm
   ! 24 F CBL file problem - opening
   ! 25 F CBL file problem -- reading sonde data, line:
   ! 26 F Check that FileCode, FileInputPath and FileOutputPath are specified
   !      correctly in RunControl.nml.
   ! 27 F Problems with Met data -forcing data: variable value, dectime
   ! 30 F Processing in subroutine indicated has a problem, time, variables
   ! 31 W Processing in subroutine indicated has a problem, time, variables
   ! 33 F Number of snow layers too large.
   ! 34 W Air temperature > 55 C -- will keep running
   ! 35 F Problems with Met data -forcing data: doy, dectime
   ! 36 F Problem found in InitialConditions file!
   ! 37 W Check inputs in InitialConditions file!
   ! 38 W H=(qn*0.2)/(avdens*avcp)
   ! 39 F Different value of TSTEP needed (300 s recommended). Resolution of
   !      forcing data must match TSTEP set in RunControl.
   ! 40 F SOLWEIG file problem - opening
   ! 41 F addwaterbody= Error1-- but watersurf=  Error 2
   ! 43 W Switching Years - will keep running
   ! 44 W Initial File Name - will keep going
   ! 47 F File missing
   ! 48 F Something wrong in the rows of the file
   ! 49 F Problems in saving to InitialConditionsYYYY.nml
   ! 50 F Wrong number of lines read: nsurf, [-1 EOF; -2 EOR]
   ! 51 F Problems in opening the file
   ! 52 F Problems opening the output file.
   ! 53 W AH_min=0.and.Ah_slope=0.and.T_Critic=0, AnthropHeatMethod=
   ! 54 W QF_A=0.and.QF_B=0.and.QF_C=0, AnthropHeatMethod=
   ! 55 W InputmetFormat=
   ! 56 F Check input files against manual (N.B. Case sensitive).
   ! 57 F not found. Check input files.
   ! 58 F File header not specified in model code.
   ! 59 F not found. Check SUEWS_SiteSelect.txt.
   ! 60 F non-unique code.
   ! 63 F Problem with calculation.
   ! 64 F SUEWS cannot currently handle this many grids.
   ! 66 F Different number of lines in ESTM forcing and Met forcing files.
   ! 67 W ESTMClass1 automatically set to 100%.
   ! 68 W Initial Bowen ratio automatically set to 1.
   ! 70 F Specify profile values between 1 (night) and 2 (day).
   ! 72 F RunControl.nml: ResolutionFilesOut must be an integer multiple of
   !      TSTEP
   ! 74 F Iteration loop stopped for too unstable conditions.
   ! 76 F erroneous T2 by RSL!
   ! 77 F CFL failure in ESTM_ext! dz/k should be < 0.1; current value dz/k for
   !      facet i of surf j in group k is

   IF (errh == 7) THEN
      text1 = 'RA value obtained exceeds permitted range.'
      v1 = .TRUE.
      flag_continue_on_error = .TRUE.
   ELSEIF (errh == 14) THEN
      text1 = 'Inappropriate value calculated.'
      v1 = .TRUE.
   ELSEIF (errh == 15) THEN
      text1 = 'Check H_Bldgs, H_EveTr and H_DecTr in SUEWS_SiteSelect.txt'
      v2 = .TRUE.
      flag_continue_on_error = .TRUE.
   ELSEIF (errh == 17) THEN
      text1 = 'Problem with (z-zd) and/or z0.'
      v2 = .TRUE.
   ELSEIF (errh == 19) THEN
      text1 = 'Caution - check range.'
      v4 = .TRUE.
      flag_continue_on_error = .TRUE.
   ELSEIF (errh == 21) THEN
      text1 = 'Bad input for OHM storage heat flux calculation. Check qn, qn_Sn, qf for issues.'
      v1 = .TRUE.
   ELSEIF (errh == 28) THEN
      text1 = 'Processing in subroutine indicated has a problem, variables'
      flag_continue_on_error = .TRUE.
      v3 = .TRUE. ! 1 integer
   ELSEIF (errh == 29) THEN
      text1 = 'Processing in subroutine indicated has a problem, time, variables'
      flag_continue_on_error = .TRUE.
      v7 = .TRUE. ! 1 real, 2 integers
   ELSEIF (errh == 32) THEN
      text1 = 'Model applicable to local scale, z<z0d'
      v2 = .TRUE. ! 2 real
   ELSEIF (errh == 42) THEN
      text1 = 'abs(rho_d)<0.001000.OR.abs(rho_v)<0.001000.OR.abs(rho_d+rho_v)<0.001000) rho_v,rho_d, T'
      flag_continue_on_error = .TRUE.
      v4 = .TRUE. !2 real, temperature as an integer
   ELSEIF (errh == 45) THEN
      text1 = 'Pressure < 900 hPa, Loop Number'
      flag_continue_on_error = .TRUE.
      v5 = .TRUE.
   ELSEIF (errh == 46) THEN
      text1 = 'Pressure < 900 hPa'
      flag_continue_on_error = .TRUE.
      v1 = .TRUE.
   ELSEIF (errh == 61) THEN
      text1 = 'Check coefficients and drainage equation specified in input files.'
      v4 = .TRUE.
      flag_continue_on_error = .TRUE.
   ELSEIF (errh == 62) THEN
      text1 = 'Problem with soil moisture calculation.'
      v5 = .TRUE.
   ELSEIF (errh == 65) THEN
      text1 = 'Negative gs calculated! Check suitability of parameters in SUEWS_Conductance.txt.'
      flag_continue_on_error = .TRUE.
      v7 = .TRUE.
   ELSEIF (errh == 69) THEN
      text1 = 'Setting QF_traff to zero. Check input data.'
      flag_continue_on_error = .TRUE.
      v2 = .TRUE.
   ELSEIF (errh == 71) THEN
      text1 = 'Check input file SUEWS_Conductance.txt.'
      v3 = .TRUE.
   ELSEIF (errh == 73) THEN
      text1 = 'Iteration loop stopped for too stable conditions.'
      ! returnTrue=.TRUE.
      v2 = .TRUE.
   ELSEIF (errh == 75) THEN
      text1 = 'Invalid value for !'
      ! returnTrue=.TRUE.
      v2 = .TRUE.
   END IF

   ! PRINT*, 'returnTrue',returnTrue

   !---------------------------------------------------------------------
   !This part of the code determines how the error/warning message is written out
   IF (v1) THEN ! 1 real
      WRITE (Errmessage, '(a,f9.4)') ' Value: ', VALUE
   ELSEIF (v2) THEN ! 2 real
      WRITE (Errmessage, '(a,2f9.4)') ' Values: ', VALUE, value2
   ELSEIF (v3) THEN ! 1 integer
      WRITE (Errmessage, '(a,i10)') ' Value: ', valueI
   ELSEIF (v4) THEN ! 2 real, 1 integer
      WRITE (Errmessage, '(a,2f12.4,i10)') ' Values: ', VALUE, value2, valueI
   ELSEIF (v5) THEN ! 1 real 1 integer
      WRITE (Errmessage, '(a,f9.4,i10)') ' Values: ', VALUE, valueI
   ELSEIF (v6) THEN ! 2 integer
      valueI2 = INT(VALUE)
      WRITE (Errmessage, '(a,2i10)') ' Values: ', valueI, valueI2
   ELSEIF (v7) THEN ! 1 real, 2 integer
      valueI2 = INT(value2)
      WRITE (Errmessage, '(a,f9.4,2i10)') ' Values: ', VALUE, valueI2, valueI
   ELSEIF (v8) THEN
      ! no error values
   END IF

   ! Diagnostics are written to stdout/stderr (legacy problems.txt/warnings.txt removed).
   IF (flag_continue_on_error) THEN
      IF (SuppressWarnings == 0) THEN
#ifdef wrf
         WRITE (message, *) 'Warning: ', TRIM(ProblemFile)
         CALL wrf_debug(100, message)
         WRITE (message, *) TRIM(text1)
         CALL wrf_debug(100, message)
         CALL wrf_debug(100, Errmessage)
#else
         ! SuPy: use state-based logging when available (thread-safe)
         ! If modState is absent (e.g. dead code paths), warning is silently dropped.
         IF (PRESENT(modState)) THEN
            CALL modState%errorstate%report( &
               message=TRIM(text1)//': '//TRIM(ProblemFile), &
               location='ErrorHint', &
               is_fatal=.FALSE.)
         END IF
#endif
      END IF

   ELSE

#ifdef wrf
      WRITE (message, *) 'Problem: ', TRIM(ProblemFile)
      CALL wrf_debug(100, message)
      WRITE (message, *) 'ERROR! Program stopped: ', TRIM(text1)
      CALL wrf_debug(100, message)
      CALL wrf_debug(100, Errmessage)
      WRITE (message, '(i3)') errh
      CALL wrf_debug(100, message)
      WRITE (message, *) 'ERROR! SUEWS run stopped.'
      CALL wrf_debug(100, message)
      WRITE (message, *) 'fatal error in SUEWS:', TRIM(text1)
      CALL wrf_error_fatal(message)
#else
      ! SuPy: no stdout writes - Python handles error reporting
      CALL set_supy_error(errh, TRIM(text1)//': '//TRIM(ProblemFile))
      RETURN
#endif
   END IF

END SUBROUTINE ErrorHint

END MODULE module_ctrl_error

!=============================================================
