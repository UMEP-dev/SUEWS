! -----------------------------------------------------------------------------
! SUEWS Rust bridge C API facade for SUEWS_FORCING.
! -----------------------------------------------------------------------------
MODULE module_c_api_forcing
   USE, INTRINSIC :: iso_c_binding, ONLY: c_int, c_double
   USE module_c_api_common, ONLY: &
      SUEWS_CAPI_OK, SUEWS_CAPI_BAD_BUFFER, SUEWS_CAPI_BAD_STATE

   IMPLICIT NONE

   PRIVATE

   PUBLIC :: SUEWS_CAPI_OK
   PUBLIC :: SUEWS_CAPI_BAD_BUFFER
   PUBLIC :: SUEWS_CAPI_BAD_STATE

   INTEGER(c_int), PARAMETER, PUBLIC :: SUEWS_CAPI_FORCING_BASE_LEN = 28_c_int
   INTEGER(c_int), PARAMETER, PUBLIC :: SUEWS_CAPI_FORCING_SCHEMA_VERSION = 2_c_int

   ! Scalar members mirror FIELD_DESCRIPTORS in src/forcing.rs, in the same
   ! order: that order is the flat layout both sides pack and unpack.
   TYPE :: suews_forcing_shadow
      REAL(c_double) :: qn1_obs = 0.0_c_double
      REAL(c_double) :: qh = 0.0_c_double
      REAL(c_double) :: qe = 0.0_c_double
      REAL(c_double) :: qs_obs = 0.0_c_double
      REAL(c_double) :: qf_obs = 0.0_c_double
      REAL(c_double) :: u = 0.0_c_double
      REAL(c_double) :: rh = 0.0_c_double
      REAL(c_double) :: temp_c = 0.0_c_double
      REAL(c_double) :: pres = 0.0_c_double
      REAL(c_double) :: rain = 0.0_c_double
      REAL(c_double) :: kdown = 0.0_c_double
      REAL(c_double) :: snowfrac = 0.0_c_double
      REAL(c_double) :: ldown = 0.0_c_double
      REAL(c_double) :: fcld = 0.0_c_double
      REAL(c_double) :: wu_mm = 0.0_c_double
      REAL(c_double) :: xsmd = 0.0_c_double
      REAL(c_double) :: lai_evetr = 0.0_c_double
      REAL(c_double) :: lai_dectr = 0.0_c_double
      REAL(c_double) :: lai_grass = 0.0_c_double
      REAL(c_double) :: wu_mm_paved = 0.0_c_double
      REAL(c_double) :: wu_mm_bldgs = 0.0_c_double
      REAL(c_double) :: wu_mm_evetr = 0.0_c_double
      REAL(c_double) :: wu_mm_dectr = 0.0_c_double
      REAL(c_double) :: wu_mm_grass = 0.0_c_double
      REAL(c_double) :: wu_mm_bsoil = 0.0_c_double
      REAL(c_double) :: wu_mm_water = 0.0_c_double
      REAL(c_double) :: kdiff = 0.0_c_double
      REAL(c_double) :: kdir = 0.0_c_double
      REAL(c_double), DIMENSION(:), ALLOCATABLE :: ts5mindata_ir
   END TYPE suews_forcing_shadow

   PUBLIC :: suews_forcing_len
   PUBLIC :: suews_forcing_schema_version

CONTAINS

   SUBROUTINE suews_forcing_len(n_flat, ts5mindata_ir_len, err) BIND(C, name='suews_forcing_len')
      IMPLICIT NONE

      INTEGER(c_int), INTENT(out) :: n_flat
      INTEGER(c_int), INTENT(out) :: ts5mindata_ir_len
      INTEGER(c_int), INTENT(out) :: err

      TYPE(suews_forcing_shadow) :: state

      CALL suews_forcing_layout(state, n_flat, ts5mindata_ir_len, err)

   END SUBROUTINE suews_forcing_len


   SUBROUTINE suews_forcing_schema_version(schema_version, err) BIND(C, name='suews_forcing_schema_version')
      IMPLICIT NONE

      INTEGER(c_int), INTENT(out) :: schema_version
      INTEGER(c_int), INTENT(out) :: err

      schema_version = SUEWS_CAPI_FORCING_SCHEMA_VERSION
      err = SUEWS_CAPI_OK

   END SUBROUTINE suews_forcing_schema_version


   SUBROUTINE suews_forcing_layout(state, n_flat, ts5mindata_ir_len, err)
      IMPLICIT NONE

      TYPE(suews_forcing_shadow), INTENT(in) :: state
      INTEGER(c_int), INTENT(out) :: n_flat
      INTEGER(c_int), INTENT(out) :: ts5mindata_ir_len
      INTEGER(c_int), INTENT(out) :: err

      ts5mindata_ir_len = 0_c_int
      IF (ALLOCATED(state%ts5mindata_ir)) THEN
         ts5mindata_ir_len = INT(SIZE(state%ts5mindata_ir), c_int)
      END IF

      n_flat = SUEWS_CAPI_FORCING_BASE_LEN + ts5mindata_ir_len
      err = SUEWS_CAPI_OK

   END SUBROUTINE suews_forcing_layout


END MODULE module_c_api_forcing

MODULE c_api_forcing_module
   USE module_c_api_forcing
END MODULE c_api_forcing_module
