! -----------------------------------------------------------------------------
! SUEWS Rust bridge C API facade for `OHM_STATE`.
!
! Flattens and restores `OHM_STATE` so Rust and Python can carry it in
! checkpoints and payloads. No physics lives here: OHM itself is computed in
! `module_phys_ohm`.
! -----------------------------------------------------------------------------
module module_c_api_ohm
use, intrinsic :: iso_c_binding, only: c_int, c_double, c_char
use module_c_api_common, only: &
   SUEWS_CAPI_OK, SUEWS_CAPI_BAD_BUFFER, SUEWS_CAPI_BAD_STATE, &
   copy_to_c_buffer, suews_capi_error_text
use module_ctrl_const_allocate, only: nsurf
use module_type_surface, only: OHM_STATE, ANOHM_MAX_SAMPLES

implicit none

private

public :: SUEWS_CAPI_OK
public :: SUEWS_CAPI_BAD_BUFFER
public :: SUEWS_CAPI_BAD_STATE

integer(c_int), parameter, public :: SUEWS_CAPI_NSURF = nsurf
! Flat layout length for OHM_STATE bridge payload:
! 2 (qn_av,dqndt)
! + 7 (qn_surfs)
! + 7 (dqndt_surf)
! + 2 (qn_s_av,dqnsdt)
! + 3 (a1,a2,a3)
! + 2 (t2_prev,ws_rav)
! + 7 (qn_rav)
! + 7 (dyn_a1, surface order: paved,bldg,evetr,dectr,grass,bsoil,water)
! + 7 (dyn_a2, same order)
! + 7 (dyn_a3, same order)
! + 1 (iter_safe as 0/1)
! + 2 (AnOHM working day/count)
! + 7*48 (AnOHM working forcing arrays)
! + 3 (AnOHM coefficient day/count/ready)
! + 7*48 (AnOHM coefficient forcing arrays)
! + 3*7 (AnOHM surface coefficients)
integer(c_int), parameter :: SUEWS_CAPI_OHM_STATE_BASE_LEN = 52_c_int
integer(c_int), parameter, public :: SUEWS_CAPI_OHM_STATE_LEN = &
   SUEWS_CAPI_OHM_STATE_BASE_LEN + 5_c_int + &
   14_c_int * int(ANOHM_MAX_SAMPLES, c_int) + 3_c_int * int(nsurf, c_int)
integer(c_int), parameter, public :: SUEWS_CAPI_OHM_STATE_SCHEMA_VERSION = 3_c_int

public :: suews_ohm_state_len
public :: suews_ohm_state_schema_version
public :: suews_ohm_state_default
public :: suews_ohm_error_message
public :: ohm_state_pack
public :: ohm_state_unpack

contains

subroutine suews_ohm_state_len(n_flat, nsurf_out, err) bind(C, name='suews_ohm_state_len')
   implicit none

   integer(c_int), intent(out) :: n_flat
   integer(c_int), intent(out) :: nsurf_out
   integer(c_int), intent(out) :: err

   n_flat = SUEWS_CAPI_OHM_STATE_LEN
   nsurf_out = SUEWS_CAPI_NSURF
   err = SUEWS_CAPI_OK

end subroutine suews_ohm_state_len

subroutine suews_ohm_state_schema_version(schema_version, err) bind(C, name='suews_ohm_state_schema_version')
   implicit none

   integer(c_int), intent(out) :: schema_version
   integer(c_int), intent(out) :: err

   schema_version = SUEWS_CAPI_OHM_STATE_SCHEMA_VERSION
   err = SUEWS_CAPI_OK

end subroutine suews_ohm_state_schema_version

subroutine suews_ohm_state_default(flat, n_flat, err) bind(C, name='suews_ohm_state_default')
   implicit none

   real(c_double), intent(out) :: flat(*)
   integer(c_int), value, intent(in) :: n_flat
   integer(c_int), intent(out) :: err

   type(OHM_STATE) :: state

   call ohm_state_pack(state, flat, n_flat, err)

end subroutine suews_ohm_state_default

subroutine ohm_state_pack(state, flat, n_flat, err)
   implicit none

   type(OHM_STATE), intent(in) :: state
   real(c_double), intent(out) :: flat(*)
   integer(c_int), intent(in) :: n_flat
   integer(c_int), intent(out) :: err

   integer :: idx
   integer :: i
   integer(c_int) :: n_flat_use

   n_flat_use = n_flat
   if (n_flat_use<SUEWS_CAPI_OHM_STATE_LEN) then
      err = SUEWS_CAPI_BAD_BUFFER
      return
   end if

   idx = 1
   flat(idx) = state%qn_av; idx = idx + 1
   flat(idx) = state%dqndt; idx = idx + 1

   do i = 1, nsurf
      flat(idx) = state%qn_surfs(i); idx = idx + 1
   end do
   do i = 1, nsurf
      flat(idx) = state%dqndt_surf(i); idx = idx + 1
   end do

   flat(idx) = state%qn_s_av; idx = idx + 1
   flat(idx) = state%dqnsdt; idx = idx + 1
   flat(idx) = state%a1; idx = idx + 1
   flat(idx) = state%a2; idx = idx + 1
   flat(idx) = state%a3; idx = idx + 1
   flat(idx) = state%t2_prev; idx = idx + 1
   flat(idx) = state%ws_rav; idx = idx + 1

   do i = 1, nsurf
      flat(idx) = state%qn_rav(i); idx = idx + 1
   end do

   flat(idx) = state%a1_paved; idx = idx + 1
   flat(idx) = state%a1_bldg; idx = idx + 1
   flat(idx) = state%a1_evetr; idx = idx + 1
   flat(idx) = state%a1_dectr; idx = idx + 1
   flat(idx) = state%a1_grass; idx = idx + 1
   flat(idx) = state%a1_bsoil; idx = idx + 1
   flat(idx) = state%a1_water; idx = idx + 1

   flat(idx) = state%a2_paved; idx = idx + 1
   flat(idx) = state%a2_bldg; idx = idx + 1
   flat(idx) = state%a2_evetr; idx = idx + 1
   flat(idx) = state%a2_dectr; idx = idx + 1
   flat(idx) = state%a2_grass; idx = idx + 1
   flat(idx) = state%a2_bsoil; idx = idx + 1
   flat(idx) = state%a2_water; idx = idx + 1

   flat(idx) = state%a3_paved; idx = idx + 1
   flat(idx) = state%a3_bldg; idx = idx + 1
   flat(idx) = state%a3_evetr; idx = idx + 1
   flat(idx) = state%a3_dectr; idx = idx + 1
   flat(idx) = state%a3_grass; idx = idx + 1
   flat(idx) = state%a3_bsoil; idx = idx + 1
   flat(idx) = state%a3_water; idx = idx + 1

   flat(idx) = merge(1.0_c_double, 0.0_c_double, state%iter_safe); idx = idx + 1

   flat(idx) = real(state%anohm_working_day, c_double); idx = idx + 1
   flat(idx) = real(state%anohm_working_count, c_double); idx = idx + 1
   do i = 1, ANOHM_MAX_SAMPLES
      flat(idx) = state%anohm_working_tHr(i); idx = idx + 1
   end do
   do i = 1, ANOHM_MAX_SAMPLES
      flat(idx) = state%anohm_working_sd(i); idx = idx + 1
   end do
   do i = 1, ANOHM_MAX_SAMPLES
      flat(idx) = state%anohm_working_ta(i); idx = idx + 1
   end do
   do i = 1, ANOHM_MAX_SAMPLES
      flat(idx) = state%anohm_working_rh(i); idx = idx + 1
   end do
   do i = 1, ANOHM_MAX_SAMPLES
      flat(idx) = state%anohm_working_pres(i); idx = idx + 1
   end do
   do i = 1, ANOHM_MAX_SAMPLES
      flat(idx) = state%anohm_working_ws(i); idx = idx + 1
   end do
   do i = 1, ANOHM_MAX_SAMPLES
      flat(idx) = state%anohm_working_ah(i); idx = idx + 1
   end do

   flat(idx) = real(state%anohm_coeff_day, c_double); idx = idx + 1
   flat(idx) = real(state%anohm_coeff_count, c_double); idx = idx + 1
   flat(idx) = merge(1.0_c_double, 0.0_c_double, state%anohm_coeff_ready); idx = idx + 1
   do i = 1, ANOHM_MAX_SAMPLES
      flat(idx) = state%anohm_coeff_tHr(i); idx = idx + 1
   end do
   do i = 1, ANOHM_MAX_SAMPLES
      flat(idx) = state%anohm_coeff_sd(i); idx = idx + 1
   end do
   do i = 1, ANOHM_MAX_SAMPLES
      flat(idx) = state%anohm_coeff_ta(i); idx = idx + 1
   end do
   do i = 1, ANOHM_MAX_SAMPLES
      flat(idx) = state%anohm_coeff_rh(i); idx = idx + 1
   end do
   do i = 1, ANOHM_MAX_SAMPLES
      flat(idx) = state%anohm_coeff_pres(i); idx = idx + 1
   end do
   do i = 1, ANOHM_MAX_SAMPLES
      flat(idx) = state%anohm_coeff_ws(i); idx = idx + 1
   end do
   do i = 1, ANOHM_MAX_SAMPLES
      flat(idx) = state%anohm_coeff_ah(i); idx = idx + 1
   end do
   do i = 1, nsurf
      flat(idx) = state%anohm_a1_surf(i); idx = idx + 1
   end do
   do i = 1, nsurf
      flat(idx) = state%anohm_a2_surf(i); idx = idx + 1
   end do
   do i = 1, nsurf
      flat(idx) = state%anohm_a3_surf(i); idx = idx + 1
   end do

   err = SUEWS_CAPI_OK

end subroutine ohm_state_pack

subroutine ohm_state_unpack(flat, n_flat, state, err)
   implicit none

   real(c_double), intent(in) :: flat(*)
   integer(c_int), intent(in) :: n_flat
   type(OHM_STATE), intent(out) :: state
   integer(c_int), intent(out) :: err

   integer :: idx
   integer :: i
   integer(c_int) :: n_flat_use

   n_flat_use = n_flat
   if (n_flat_use<SUEWS_CAPI_OHM_STATE_LEN) then
      err = SUEWS_CAPI_BAD_BUFFER
      return
   end if

   idx = 1
   state%qn_av = flat(idx); idx = idx + 1
   state%dqndt = flat(idx); idx = idx + 1

   do i = 1, nsurf
      state%qn_surfs(i) = flat(idx); idx = idx + 1
   end do
   do i = 1, nsurf
      state%dqndt_surf(i) = flat(idx); idx = idx + 1
   end do

   state%qn_s_av = flat(idx); idx = idx + 1
   state%dqnsdt = flat(idx); idx = idx + 1
   state%a1 = flat(idx); idx = idx + 1
   state%a2 = flat(idx); idx = idx + 1
   state%a3 = flat(idx); idx = idx + 1
   state%t2_prev = flat(idx); idx = idx + 1
   state%ws_rav = flat(idx); idx = idx + 1

   do i = 1, nsurf
      state%qn_rav(i) = flat(idx); idx = idx + 1
   end do

   state%a1_paved = flat(idx); idx = idx + 1
   state%a1_bldg = flat(idx); idx = idx + 1
   state%a1_evetr = flat(idx); idx = idx + 1
   state%a1_dectr = flat(idx); idx = idx + 1
   state%a1_grass = flat(idx); idx = idx + 1
   state%a1_bsoil = flat(idx); idx = idx + 1
   state%a1_water = flat(idx); idx = idx + 1

   state%a2_paved = flat(idx); idx = idx + 1
   state%a2_bldg = flat(idx); idx = idx + 1
   state%a2_evetr = flat(idx); idx = idx + 1
   state%a2_dectr = flat(idx); idx = idx + 1
   state%a2_grass = flat(idx); idx = idx + 1
   state%a2_bsoil = flat(idx); idx = idx + 1
   state%a2_water = flat(idx); idx = idx + 1

   state%a3_paved = flat(idx); idx = idx + 1
   state%a3_bldg = flat(idx); idx = idx + 1
   state%a3_evetr = flat(idx); idx = idx + 1
   state%a3_dectr = flat(idx); idx = idx + 1
   state%a3_grass = flat(idx); idx = idx + 1
   state%a3_bsoil = flat(idx); idx = idx + 1
   state%a3_water = flat(idx); idx = idx + 1

   state%iter_safe = flat(idx)>=0.5_c_double; idx = idx + 1

   state%anohm_working_day = int(nint(flat(idx))); idx = idx + 1
   state%anohm_working_count = int(nint(flat(idx))); idx = idx + 1
   do i = 1, ANOHM_MAX_SAMPLES
      state%anohm_working_tHr(i) = flat(idx); idx = idx + 1
   end do
   do i = 1, ANOHM_MAX_SAMPLES
      state%anohm_working_sd(i) = flat(idx); idx = idx + 1
   end do
   do i = 1, ANOHM_MAX_SAMPLES
      state%anohm_working_ta(i) = flat(idx); idx = idx + 1
   end do
   do i = 1, ANOHM_MAX_SAMPLES
      state%anohm_working_rh(i) = flat(idx); idx = idx + 1
   end do
   do i = 1, ANOHM_MAX_SAMPLES
      state%anohm_working_pres(i) = flat(idx); idx = idx + 1
   end do
   do i = 1, ANOHM_MAX_SAMPLES
      state%anohm_working_ws(i) = flat(idx); idx = idx + 1
   end do
   do i = 1, ANOHM_MAX_SAMPLES
      state%anohm_working_ah(i) = flat(idx); idx = idx + 1
   end do

   state%anohm_coeff_day = int(nint(flat(idx))); idx = idx + 1
   state%anohm_coeff_count = int(nint(flat(idx))); idx = idx + 1
   state%anohm_coeff_ready = flat(idx)>=0.5_c_double; idx = idx + 1
   do i = 1, ANOHM_MAX_SAMPLES
      state%anohm_coeff_tHr(i) = flat(idx); idx = idx + 1
   end do
   do i = 1, ANOHM_MAX_SAMPLES
      state%anohm_coeff_sd(i) = flat(idx); idx = idx + 1
   end do
   do i = 1, ANOHM_MAX_SAMPLES
      state%anohm_coeff_ta(i) = flat(idx); idx = idx + 1
   end do
   do i = 1, ANOHM_MAX_SAMPLES
      state%anohm_coeff_rh(i) = flat(idx); idx = idx + 1
   end do
   do i = 1, ANOHM_MAX_SAMPLES
      state%anohm_coeff_pres(i) = flat(idx); idx = idx + 1
   end do
   do i = 1, ANOHM_MAX_SAMPLES
      state%anohm_coeff_ws(i) = flat(idx); idx = idx + 1
   end do
   do i = 1, ANOHM_MAX_SAMPLES
      state%anohm_coeff_ah(i) = flat(idx); idx = idx + 1
   end do
   do i = 1, nsurf
      state%anohm_a1_surf(i) = flat(idx); idx = idx + 1
   end do
   do i = 1, nsurf
      state%anohm_a2_surf(i) = flat(idx); idx = idx + 1
   end do
   do i = 1, nsurf
      state%anohm_a3_surf(i) = flat(idx); idx = idx + 1
   end do

   err = SUEWS_CAPI_OK

end subroutine ohm_state_unpack

subroutine suews_ohm_error_message(code, buffer, buffer_len) bind(C, name='suews_ohm_error_message')
   implicit none

   integer(c_int), value, intent(in) :: code
   character(c_char), intent(out) :: buffer(*)
   integer(c_int), value, intent(in) :: buffer_len

   character(LEN=128) :: msg

   call suews_capi_error_text(code, msg)

   call copy_to_c_buffer(msg, buffer, buffer_len)

end subroutine suews_ohm_error_message

end module module_c_api_ohm

! Backward compatibility alias (deprecated - will be removed in future version)
module c_api_ohm_module
use module_c_api_ohm
end module c_api_ohm_module
