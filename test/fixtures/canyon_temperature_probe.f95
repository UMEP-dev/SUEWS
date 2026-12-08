! Test probe for module_phys_canyon_temperature (test/physics/test_canyon_temperature.py).
!
! Reads one request per line from standard input and writes one result line:
!    evaluate H W_over_H QH T_anchor U_anchor rho_cp z_target
!       -> status T_target B dT
!    profile H fraction_building fai_building n QH rho_cp z_target
!       followed by n heights, n wind speeds and n temperatures
!       -> status T_target B dT
!    aspect fraction_building fai_building
!       -> W_over_H
PROGRAM canyon_temperature_probe
   USE module_phys_canyon_temperature, ONLY: canyon_temperature_evaluate, &
                                             canyon_temperature_from_profile, canyon_aspect_ratio
   IMPLICIT NONE

   CHARACTER(LEN=16) :: mode
   REAL(KIND(1D0)) :: height, aspect, qh, temperature, wind, rho_cp, z_target
   REAL(KIND(1D0)) :: fraction, fai
   REAL(KIND(1D0)) :: temperature_target, buoyancy, delta_temperature
   REAL(KIND(1D0)), ALLOCATABLE :: z(:), u(:), t(:)
   INTEGER :: status, n, ios

   DO
      READ (*, *, IOSTAT=ios) mode
      IF (ios /= 0) EXIT
      SELECT CASE (TRIM(mode))
      CASE ('evaluate')
         READ (*, *) height, aspect, qh, temperature, wind, rho_cp, z_target
         CALL canyon_temperature_evaluate(height, aspect, qh, temperature, wind, rho_cp, z_target, &
                                          temperature_target, status, buoyancy, delta_temperature)
         WRITE (*, '(I0, 3(1X, ES25.17))') status, temperature_target, buoyancy, delta_temperature
      CASE ('profile')
         READ (*, *) height, fraction, fai, n, qh, rho_cp, z_target
         ALLOCATE (z(n), u(n), t(n))
         READ (*, *) z
         READ (*, *) u
         READ (*, *) t
         CALL canyon_temperature_from_profile(height, fraction, fai, z, u, t, qh, rho_cp, z_target, &
                                              temperature_target, status, buoyancy, delta_temperature)
         WRITE (*, '(I0, 3(1X, ES25.17))') status, temperature_target, buoyancy, delta_temperature
         DEALLOCATE (z, u, t)
      CASE ('aspect')
         READ (*, *) fraction, fai
         WRITE (*, '(ES25.17)') canyon_aspect_ratio(fraction, fai)
      CASE DEFAULT
         WRITE (*, '(A)') 'unknown request '//TRIM(mode)
         STOP 2
      END SELECT
   END DO
END PROGRAM canyon_temperature_probe
