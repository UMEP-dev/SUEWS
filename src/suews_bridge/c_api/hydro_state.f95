! -----------------------------------------------------------------------------
! SUEWS Rust bridge C API facade for HYDRO_STATE.
! -----------------------------------------------------------------------------
module module_c_api_hydro_state
use, intrinsic :: iso_c_binding, only: c_int, c_int64_t, c_double, c_char
use module_c_api_common, only: &
   SUEWS_CAPI_OK, SUEWS_CAPI_BAD_BUFFER, SUEWS_CAPI_BAD_STATE, &
   copy_to_c_buffer, suews_capi_error_text
use module_ctrl_const_allocate, only: nsurf
use module_type_hydro, only: HYDRO_STATE

implicit none

private

public :: SUEWS_CAPI_OK
public :: SUEWS_CAPI_BAD_BUFFER
public :: SUEWS_CAPI_BAD_STATE

integer(c_int), parameter, public :: SUEWS_CAPI_HYDRO_STATE_BASE_LEN = 13_c_int * int(nsurf, c_int) + 25_c_int
! Schema 2 (gh#243): the nine-slot wuday_id is replaced by the per-surface
! wu_day_total, wu_day_auto and wu_day_manual arrays (nsurf each).
integer(c_int), parameter, public :: SUEWS_CAPI_HYDRO_STATE_SCHEMA_VERSION = 2_c_int

type :: hydro_state_shadow
   real(c_double), dimension(nsurf) :: soil_store_surf = 0.0_c_double
   real(c_double), dimension(nsurf) :: state_surf = 0.0_c_double
   real(c_double), dimension(nsurf) :: wu_day_total = 0.0_c_double
   real(c_double), dimension(nsurf) :: wu_day_auto = 0.0_c_double
   real(c_double), dimension(nsurf) :: wu_day_manual = 0.0_c_double

   real(c_double), dimension(:), allocatable :: soil_store_roof
   real(c_double), dimension(:), allocatable :: state_roof
   real(c_double), dimension(:), allocatable :: soil_store_wall
   real(c_double), dimension(:), allocatable :: state_wall
   real(c_double), dimension(:), allocatable :: ev_roof
   real(c_double), dimension(:), allocatable :: ev_wall

   real(c_double), dimension(nsurf) :: ev0_surf = 0.0_c_double
   real(c_double), dimension(nsurf) :: ev_surf = 0.0_c_double
   real(c_double), dimension(nsurf) :: wu_surf = 0.0_c_double
   real(c_double), dimension(nsurf) :: runoff_soil = 0.0_c_double
   real(c_double), dimension(nsurf) :: smd_surf = 0.0_c_double
   real(c_double), dimension(nsurf) :: drain_surf = 0.0_c_double

   real(c_double) :: drain_per_tstep = 0.0_c_double
   real(c_double) :: ev_per_tstep = 0.0_c_double
   real(c_double) :: wu_ext = 0.0_c_double
   real(c_double) :: wu_int = 0.0_c_double

   real(c_double) :: runoff_agveg = 0.0_c_double
   real(c_double) :: runoff_agimpervious = 0.0_c_double
   real(c_double) :: runoff_per_tstep = 0.0_c_double
   real(c_double) :: runoff_pipes = 0.0_c_double
   real(c_double) :: runoff_soil_per_tstep = 0.0_c_double
   real(c_double) :: runoff_waterbody = 0.0_c_double
   real(c_double) :: smd = 0.0_c_double
   real(c_double) :: soil_state = 0.0_c_double
   real(c_double) :: state_per_tstep = 0.0_c_double
   real(c_double) :: surf_chang_per_tstep = 0.0_c_double
   real(c_double) :: tot_chang_per_tstep = 0.0_c_double
   real(c_double) :: runoff_per_interval = 0.0_c_double
   real(c_double) :: nw_state_per_tstep = 0.0_c_double

   real(c_double) :: soil_moist_cap = 0.0_c_double
   real(c_double) :: vsmd = 0.0_c_double

   real(c_double) :: additional_water = 0.0_c_double
   real(c_double) :: add_impervious = 0.0_c_double
   real(c_double) :: add_pipes = 0.0_c_double
   real(c_double) :: add_veg = 0.0_c_double
   real(c_double) :: add_waterbody = 0.0_c_double
   real(c_double), dimension(nsurf) :: add_water = 0.0_c_double
   real(c_double), dimension(nsurf) :: frac_water2runoff = 0.0_c_double

   logical :: iter_safe = .false.
end type hydro_state_shadow

public :: suews_hydro_state_len
public :: suews_hydro_state_schema_version
public :: suews_hydro_state_default
public :: suews_hydro_state_error_message
public :: hydro_state_expected_len
public :: hydro_state_unpack

contains

subroutine suews_hydro_state_len( &
   n_flat, &
   soilstore_roof_len, state_roof_len, soilstore_wall_len, state_wall_len, ev_roof_len, ev_wall_len, &
   err) bind(C, name='suews_hydro_state_len')
   implicit none

   integer(c_int), intent(out) :: n_flat
   integer(c_int), intent(out) :: soilstore_roof_len
   integer(c_int), intent(out) :: state_roof_len
   integer(c_int), intent(out) :: soilstore_wall_len
   integer(c_int), intent(out) :: state_wall_len
   integer(c_int), intent(out) :: ev_roof_len
   integer(c_int), intent(out) :: ev_wall_len
   integer(c_int), intent(out) :: err

   type(hydro_state_shadow) :: state

   call hydro_state_layout( &
      state, n_flat, &
      soilstore_roof_len, state_roof_len, soilstore_wall_len, state_wall_len, ev_roof_len, ev_wall_len, &
      err)

end subroutine suews_hydro_state_len

subroutine suews_hydro_state_schema_version(schema_version, err) bind(C, name='suews_hydro_state_schema_version')
   implicit none

   integer(c_int), intent(out) :: schema_version
   integer(c_int), intent(out) :: err

   schema_version = SUEWS_CAPI_HYDRO_STATE_SCHEMA_VERSION
   err = SUEWS_CAPI_OK

end subroutine suews_hydro_state_schema_version

subroutine suews_hydro_state_default( &
   flat, n_flat, &
   soilstore_roof_len, state_roof_len, soilstore_wall_len, state_wall_len, ev_roof_len, ev_wall_len, &
   err) bind(C, name='suews_hydro_state_default')
   implicit none

   real(c_double), intent(out) :: flat(*)
   integer(c_int), value, intent(in) :: n_flat
   integer(c_int), intent(out) :: soilstore_roof_len
   integer(c_int), intent(out) :: state_roof_len
   integer(c_int), intent(out) :: soilstore_wall_len
   integer(c_int), intent(out) :: state_wall_len
   integer(c_int), intent(out) :: ev_roof_len
   integer(c_int), intent(out) :: ev_wall_len
   integer(c_int), intent(out) :: err

   type(hydro_state_shadow) :: state

   call hydro_state_pack( &
      state, flat, n_flat, &
      soilstore_roof_len, state_roof_len, soilstore_wall_len, state_wall_len, ev_roof_len, ev_wall_len, &
      err)

end subroutine suews_hydro_state_default

subroutine hydro_state_layout( &
   state, n_flat, &
   soilstore_roof_len, state_roof_len, soilstore_wall_len, state_wall_len, ev_roof_len, ev_wall_len, &
   err)
   implicit none

   type(hydro_state_shadow), intent(in) :: state
   integer(c_int), intent(out) :: n_flat
   integer(c_int), intent(out) :: soilstore_roof_len
   integer(c_int), intent(out) :: state_roof_len
   integer(c_int), intent(out) :: soilstore_wall_len
   integer(c_int), intent(out) :: state_wall_len
   integer(c_int), intent(out) :: ev_roof_len
   integer(c_int), intent(out) :: ev_wall_len
   integer(c_int), intent(out) :: err

   soilstore_roof_len = 0_c_int
   state_roof_len = 0_c_int
   soilstore_wall_len = 0_c_int
   state_wall_len = 0_c_int
   ev_roof_len = 0_c_int
   ev_wall_len = 0_c_int

   if (allocated(state%soil_store_roof)) soilstore_roof_len = int(size(state%soil_store_roof), c_int)
   if (allocated(state%state_roof)) state_roof_len = int(size(state%state_roof), c_int)
   if (allocated(state%soil_store_wall)) soilstore_wall_len = int(size(state%soil_store_wall), c_int)
   if (allocated(state%state_wall)) state_wall_len = int(size(state%state_wall), c_int)
   if (allocated(state%ev_roof)) ev_roof_len = int(size(state%ev_roof), c_int)
   if (allocated(state%ev_wall)) ev_wall_len = int(size(state%ev_wall), c_int)

   n_flat = SUEWS_CAPI_HYDRO_STATE_BASE_LEN + &
            soilstore_roof_len + state_roof_len + soilstore_wall_len + state_wall_len + ev_roof_len + ev_wall_len
   err = SUEWS_CAPI_OK

end subroutine hydro_state_layout

subroutine hydro_state_pack( &
   state, flat, n_flat, &
   soilstore_roof_len, state_roof_len, soilstore_wall_len, state_wall_len, ev_roof_len, ev_wall_len, &
   err)
   implicit none

   type(hydro_state_shadow), intent(in) :: state
   real(c_double), intent(out) :: flat(*)
   integer(c_int), intent(in) :: n_flat
   integer(c_int), intent(out) :: soilstore_roof_len
   integer(c_int), intent(out) :: state_roof_len
   integer(c_int), intent(out) :: soilstore_wall_len
   integer(c_int), intent(out) :: state_wall_len
   integer(c_int), intent(out) :: ev_roof_len
   integer(c_int), intent(out) :: ev_wall_len
   integer(c_int), intent(out) :: err

   integer(c_int) :: n_expected
   integer :: idx
   integer :: i

   call hydro_state_layout( &
      state, n_expected, &
      soilstore_roof_len, state_roof_len, soilstore_wall_len, state_wall_len, ev_roof_len, ev_wall_len, &
      err)
   if (err/=SUEWS_CAPI_OK) then
      return
   end if

   if (n_flat<n_expected) then
      err = SUEWS_CAPI_BAD_BUFFER
      return
   end if

   idx = 1

   do i = 1, nsurf
      flat(idx) = state%soil_store_surf(i)
      idx = idx + 1
   end do

   do i = 1, nsurf
      flat(idx) = state%state_surf(i)
      idx = idx + 1
   end do

   do i = 1, nsurf
      flat(idx) = state%wu_day_total(i)
      idx = idx + 1
   end do

   do i = 1, nsurf
      flat(idx) = state%wu_day_auto(i)
      idx = idx + 1
   end do

   do i = 1, nsurf
      flat(idx) = state%wu_day_manual(i)
      idx = idx + 1
   end do

   if (soilstore_roof_len>0_c_int) then
      do i = 1, int(soilstore_roof_len)
         flat(idx) = state%soil_store_roof(i)
         idx = idx + 1
      end do
   end if

   if (state_roof_len>0_c_int) then
      do i = 1, int(state_roof_len)
         flat(idx) = state%state_roof(i)
         idx = idx + 1
      end do
   end if

   if (soilstore_wall_len>0_c_int) then
      do i = 1, int(soilstore_wall_len)
         flat(idx) = state%soil_store_wall(i)
         idx = idx + 1
      end do
   end if

   if (state_wall_len>0_c_int) then
      do i = 1, int(state_wall_len)
         flat(idx) = state%state_wall(i)
         idx = idx + 1
      end do
   end if

   if (ev_roof_len>0_c_int) then
      do i = 1, int(ev_roof_len)
         flat(idx) = state%ev_roof(i)
         idx = idx + 1
      end do
   end if

   if (ev_wall_len>0_c_int) then
      do i = 1, int(ev_wall_len)
         flat(idx) = state%ev_wall(i)
         idx = idx + 1
      end do
   end if

   do i = 1, nsurf
      flat(idx) = state%ev0_surf(i)
      idx = idx + 1
   end do

   do i = 1, nsurf
      flat(idx) = state%ev_surf(i)
      idx = idx + 1
   end do

   do i = 1, nsurf
      flat(idx) = state%wu_surf(i)
      idx = idx + 1
   end do

   do i = 1, nsurf
      flat(idx) = state%runoff_soil(i)
      idx = idx + 1
   end do

   do i = 1, nsurf
      flat(idx) = state%smd_surf(i)
      idx = idx + 1
   end do

   do i = 1, nsurf
      flat(idx) = state%drain_surf(i)
      idx = idx + 1
   end do

   flat(idx) = state%drain_per_tstep; idx = idx + 1
   flat(idx) = state%ev_per_tstep; idx = idx + 1
   flat(idx) = state%wu_ext; idx = idx + 1
   flat(idx) = state%wu_int; idx = idx + 1

   flat(idx) = state%runoff_agveg; idx = idx + 1
   flat(idx) = state%runoff_agimpervious; idx = idx + 1
   flat(idx) = state%runoff_per_tstep; idx = idx + 1
   flat(idx) = state%runoff_pipes; idx = idx + 1
   flat(idx) = state%runoff_soil_per_tstep; idx = idx + 1
   flat(idx) = state%runoff_waterbody; idx = idx + 1
   flat(idx) = state%smd; idx = idx + 1
   flat(idx) = state%soil_state; idx = idx + 1
   flat(idx) = state%state_per_tstep; idx = idx + 1
   flat(idx) = state%surf_chang_per_tstep; idx = idx + 1
   flat(idx) = state%tot_chang_per_tstep; idx = idx + 1
   flat(idx) = state%runoff_per_interval; idx = idx + 1
   flat(idx) = state%nw_state_per_tstep; idx = idx + 1

   flat(idx) = state%soil_moist_cap; idx = idx + 1
   flat(idx) = state%vsmd; idx = idx + 1

   flat(idx) = state%additional_water; idx = idx + 1
   flat(idx) = state%add_impervious; idx = idx + 1
   flat(idx) = state%add_pipes; idx = idx + 1
   flat(idx) = state%add_veg; idx = idx + 1
   flat(idx) = state%add_waterbody; idx = idx + 1

   do i = 1, nsurf
      flat(idx) = state%add_water(i)
      idx = idx + 1
   end do

   do i = 1, nsurf
      flat(idx) = state%frac_water2runoff(i)
      idx = idx + 1
   end do

   flat(idx) = merge(1.0_c_double, 0.0_c_double, state%iter_safe)

   err = SUEWS_CAPI_OK

end subroutine hydro_state_pack

subroutine ensure_vec_alloc(field, n, err)
   implicit none

   real(c_double), dimension(:), allocatable, intent(inout) :: field
   integer(c_int), intent(in) :: n
   integer(c_int), intent(inout) :: err

   if (err/=SUEWS_CAPI_OK) return

   if (n<=0_c_int) then
      if (allocated(field)) deallocate (field)
      return
   end if

   if (allocated(field)) then
      if (int(size(field), c_int)/=n) then
         deallocate (field)
         allocate (field(int(n)))
      end if
   else
      allocate (field(int(n)))
   end if

end subroutine ensure_vec_alloc

subroutine hydro_state_expected_len(nlayer, expected_len, ok)
   implicit none

   integer(c_int), intent(in) :: nlayer
   integer(c_int), intent(out) :: expected_len
   logical, intent(out) :: ok

   integer(c_int64_t), parameter :: MAX_C_INT = int(huge(0_c_int), c_int64_t)
   integer(c_int64_t) :: n_64

   expected_len = 0_c_int
   ok = .false.
   if (nlayer<0_c_int) return

   n_64 = int(SUEWS_CAPI_HYDRO_STATE_BASE_LEN, c_int64_t) + 6_c_int64_t * int(nlayer, c_int64_t)
   if (n_64>MAX_C_INT) return

   expected_len = int(n_64, c_int)
   ok = .true.

end subroutine hydro_state_expected_len

subroutine hydro_state_unpack(flat, n_flat, nlayer, state, err)
   implicit none

   real(c_double), intent(in) :: flat(*)
   integer(c_int), intent(in) :: n_flat
   integer(c_int), intent(in) :: nlayer
   type(HYDRO_STATE), intent(inout) :: state
   integer(c_int), intent(out) :: err

   integer(c_int) :: n_expected
   logical :: len_ok
   integer(c_int) :: idx
   integer(c_int) :: i

   call hydro_state_expected_len(nlayer, n_expected, len_ok)
   if (.not. len_ok .or. n_flat/=n_expected) then
      err = SUEWS_CAPI_BAD_BUFFER
      return
   end if

   err = SUEWS_CAPI_OK
   call ensure_vec_alloc(state%soil_store_roof, nlayer, err)
   call ensure_vec_alloc(state%state_roof, nlayer, err)
   call ensure_vec_alloc(state%soil_store_wall, nlayer, err)
   call ensure_vec_alloc(state%state_wall, nlayer, err)
   call ensure_vec_alloc(state%ev_roof, nlayer, err)
   call ensure_vec_alloc(state%ev_wall, nlayer, err)
   if (err/=SUEWS_CAPI_OK) return

   idx = 1_c_int

   do i = 1_c_int, int(nsurf, c_int)
      state%soil_store_surf(i) = flat(idx)
      idx = idx + 1_c_int
   end do

   do i = 1_c_int, int(nsurf, c_int)
      state%state_surf(i) = flat(idx)
      idx = idx + 1_c_int
   end do

   do i = 1_c_int, int(nsurf, c_int)
      state%wu_day_total(i) = flat(idx)
      idx = idx + 1_c_int
   end do

   do i = 1_c_int, int(nsurf, c_int)
      state%wu_day_auto(i) = flat(idx)
      idx = idx + 1_c_int
   end do

   do i = 1_c_int, int(nsurf, c_int)
      state%wu_day_manual(i) = flat(idx)
      idx = idx + 1_c_int
   end do

   do i = 1_c_int, nlayer
      state%soil_store_roof(i) = flat(idx)
      idx = idx + 1_c_int
   end do

   do i = 1_c_int, nlayer
      state%state_roof(i) = flat(idx)
      idx = idx + 1_c_int
   end do

   do i = 1_c_int, nlayer
      state%soil_store_wall(i) = flat(idx)
      idx = idx + 1_c_int
   end do

   do i = 1_c_int, nlayer
      state%state_wall(i) = flat(idx)
      idx = idx + 1_c_int
   end do

   do i = 1_c_int, nlayer
      state%ev_roof(i) = flat(idx)
      idx = idx + 1_c_int
   end do

   do i = 1_c_int, nlayer
      state%ev_wall(i) = flat(idx)
      idx = idx + 1_c_int
   end do

   do i = 1_c_int, int(nsurf, c_int)
      state%ev0_surf(i) = flat(idx)
      idx = idx + 1_c_int
   end do
   do i = 1_c_int, int(nsurf, c_int)
      state%ev_surf(i) = flat(idx)
      idx = idx + 1_c_int
   end do
   do i = 1_c_int, int(nsurf, c_int)
      state%wu_surf(i) = flat(idx)
      idx = idx + 1_c_int
   end do
   do i = 1_c_int, int(nsurf, c_int)
      state%runoff_soil(i) = flat(idx)
      idx = idx + 1_c_int
   end do
   do i = 1_c_int, int(nsurf, c_int)
      state%smd_surf(i) = flat(idx)
      idx = idx + 1_c_int
   end do
   do i = 1_c_int, int(nsurf, c_int)
      state%drain_surf(i) = flat(idx)
      idx = idx + 1_c_int
   end do

   state%drain_per_tstep = flat(idx); idx = idx + 1_c_int
   state%ev_per_tstep = flat(idx); idx = idx + 1_c_int
   state%wu_ext = flat(idx); idx = idx + 1_c_int
   state%wu_int = flat(idx); idx = idx + 1_c_int

   state%runoff_ag_veg = flat(idx); idx = idx + 1_c_int
   state%runoff_ag_impervious = flat(idx); idx = idx + 1_c_int
   state%runoff_per_tstep = flat(idx); idx = idx + 1_c_int
   state%runoff_pipes = flat(idx); idx = idx + 1_c_int
   state%runoff_soil_per_tstep = flat(idx); idx = idx + 1_c_int
   state%runoff_waterbody = flat(idx); idx = idx + 1_c_int
   state%smd = flat(idx); idx = idx + 1_c_int
   state%soil_state = flat(idx); idx = idx + 1_c_int
   state%state_per_tstep = flat(idx); idx = idx + 1_c_int
   state%surf_chang_per_tstep = flat(idx); idx = idx + 1_c_int
   state%tot_chang_per_tstep = flat(idx); idx = idx + 1_c_int
   state%runoff_per_interval = flat(idx); idx = idx + 1_c_int
   state%nw_state_per_tstep = flat(idx); idx = idx + 1_c_int

   state%soil_moist_cap = flat(idx); idx = idx + 1_c_int
   state%vsmd = flat(idx); idx = idx + 1_c_int

   state%additional_water = flat(idx); idx = idx + 1_c_int
   state%add_impervious = flat(idx); idx = idx + 1_c_int
   state%add_pipes = flat(idx); idx = idx + 1_c_int
   state%add_veg = flat(idx); idx = idx + 1_c_int
   state%add_water_body = flat(idx); idx = idx + 1_c_int

   do i = 1_c_int, int(nsurf, c_int)
      state%add_water(i) = flat(idx)
      idx = idx + 1_c_int
   end do

   do i = 1_c_int, int(nsurf, c_int)
      state%frac_water2runoff(i) = flat(idx)
      idx = idx + 1_c_int
   end do

   state%iter_safe = flat(idx)>=0.5_c_double
   err = SUEWS_CAPI_OK

end subroutine hydro_state_unpack

subroutine suews_hydro_state_error_message(code, buffer, buffer_len) bind(C, name='suews_hydro_state_error_message')
   implicit none

   integer(c_int), value, intent(in) :: code
   character(c_char), intent(out) :: buffer(*)
   integer(c_int), value, intent(in) :: buffer_len

   character(LEN=128) :: msg

   call suews_capi_error_text(code, msg)
   call copy_to_c_buffer(msg, buffer, buffer_len)

end subroutine suews_hydro_state_error_message

end module module_c_api_hydro_state

module c_api_hydro_state_module
use module_c_api_hydro_state
end module c_api_hydro_state_module
