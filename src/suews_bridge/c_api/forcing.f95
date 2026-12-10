! -----------------------------------------------------------------------------
! SUEWS Rust bridge C API facade for SUEWS_FORCING.
! -----------------------------------------------------------------------------
MODULE module_c_api_forcing
   USE, INTRINSIC :: iso_c_binding, ONLY: c_int
   USE module_c_api_common, ONLY: &
      SUEWS_CAPI_OK, SUEWS_CAPI_BAD_BUFFER, SUEWS_CAPI_BAD_STATE

   IMPLICIT NONE

   PRIVATE

   PUBLIC :: SUEWS_CAPI_OK
   PUBLIC :: SUEWS_CAPI_BAD_BUFFER
   PUBLIC :: SUEWS_CAPI_BAD_STATE

   ! Number of scalar forcing fields; it must equal the length of
   ! FIELD_DESCRIPTORS in src/forcing.rs, which the Rust schema check compares.
   INTEGER(c_int), PARAMETER, PUBLIC :: SUEWS_CAPI_FORCING_BASE_LEN = 28_c_int
   INTEGER(c_int), PARAMETER, PUBLIC :: SUEWS_CAPI_FORCING_SCHEMA_VERSION = 2_c_int

   PUBLIC :: suews_forcing_len
   PUBLIC :: suews_forcing_schema_version

CONTAINS

   SUBROUTINE suews_forcing_len(n_flat, ts5mindata_ir_len, err) BIND(C, name='suews_forcing_len')
      IMPLICIT NONE

      INTEGER(c_int), INTENT(out) :: n_flat
      INTEGER(c_int), INTENT(out) :: ts5mindata_ir_len
      INTEGER(c_int), INTENT(out) :: err

      ! The base layout holds no 5-minute radiation series, so its length
      ! is reported as zero.
      ts5mindata_ir_len = 0_c_int
      n_flat = SUEWS_CAPI_FORCING_BASE_LEN
      err = SUEWS_CAPI_OK

   END SUBROUTINE suews_forcing_len


   SUBROUTINE suews_forcing_schema_version(schema_version, err) BIND(C, name='suews_forcing_schema_version')
      IMPLICIT NONE

      INTEGER(c_int), INTENT(out) :: schema_version
      INTEGER(c_int), INTENT(out) :: err

      schema_version = SUEWS_CAPI_FORCING_SCHEMA_VERSION
      err = SUEWS_CAPI_OK

   END SUBROUTINE suews_forcing_schema_version

END MODULE module_c_api_forcing

MODULE c_api_forcing_module
   USE module_c_api_forcing
END MODULE c_api_forcing_module
