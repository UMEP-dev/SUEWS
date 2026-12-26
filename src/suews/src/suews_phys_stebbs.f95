MODULE module_phys_stebbs_precision

   USE ISO_FORTRAN_ENV, ONLY: REAL64

   IMPLICIT NONE

   INTEGER, PARAMETER :: rprc = REAL64

END MODULE

MODULE module_phys_stebbs_core
   USE module_ctrl_const_physconst, ONLY: sigma => SBConst
   USE module_phys_stebbs_precision

END MODULE module_phys_stebbs_core
MODULE module_phys_stebbs_func
   USE module_phys_stebbs_precision
   USE module_ctrl_error_state, ONLY: set_supy_error
   IMPLICIT NONE
CONTAINS
   !-------------------------------------------------------------------
   ! Function: waterUseEnergyLossToDrains
   ! Parameters:
   !   rho - density of water [kg m-3]
   !   Cp - specific heat capacity [J kg-1 K-1]
   !   vFR - volume Flow Rate [m3 s-1]
   !   Tout - temperature of water in vessel lost to drains [K]
   !   Tmains - Water mains (cold) temperature [K]
   ! Returns:
   !   q_wt - rate of heat lost to drains [W]
   !-------------------------------------------------------------------
   FUNCTION waterUseEnergyLossToDrains(rho, Cp, vFRo, Tout, Tmains) RESULT(q_wt)
      USE module_phys_stebbs_precision
      IMPLICIT NONE
      REAL(KIND(1D0)), INTENT(in) :: rho, Cp, vFRo, Tout, Tmains
      REAL(KIND(1D0)) :: q_wt
      q_wt = rho*Cp*(Tout - Tmains)*vFRo
   END FUNCTION
   !-------------------------------------------------------------------
   ! Function: indoorConvectionHeatTransfer
   ! Description: Indoor Convection on wall surfaces: convective heat transfer between air node and wall node(s)
   ! Parameters:
   !   h - convection coefficient applied for all internal objects [W m-2 K-1]
   !   A - the total internal surface area of internal objects [m2]
   !   Twi - wall surface temperature for surface [K]
   !   Ti - indoor air temperature [K]
   ! Returns:
   !   ind_cht - [W]
   !-------------------------------------------------------------------
   FUNCTION indoorConvectionHeatTransfer(h, A, Twi, Ti) RESULT(ind_cht)
      USE module_phys_stebbs_precision
      IMPLICIT NONE
      REAL(KIND(1D0)), INTENT(in) :: h, A, Twi, Ti
      REAL(KIND(1D0)) :: ind_cht
      ind_cht = h*A*(Ti - Twi)
   END FUNCTION indoorConvectionHeatTransfer
   !-------------------------------------------------------------------
   ! Function: internalConvectionHeatTransfer
   ! Description: Indoor Convection on wall surfaces: convective heat transfer between air node and wall node(s)
   ! Parameters:
   !   h - convection coefficient applied for all internal objects [W m-2 K-1]
   !   A - the total internal surface area of internal objects [m2]
   !   Tio - surface temperature of internal objects [K]
   !   Ti - indoor air temperature [K]
   ! Returns:
   !   int_cht - heat transfer to internal objects [W]
   !-------------------------------------------------------------------
   FUNCTION internalConvectionHeatTransfer(h, A, Tio, Ti) RESULT(int_cht)
      USE module_phys_stebbs_precision
      IMPLICIT NONE
      REAL(KIND(1D0)), INTENT(in) :: h, A, Tio, Ti
      REAL(KIND(1D0)) :: int_cht
      int_cht = h*A*(Ti - Tio)
   END FUNCTION internalConvectionHeatTransfer
   !-------------------------------------------------------------------
   ! Function: indoorRadiativeHeatTransfer (NOT IMPLEMENTED)
   ! Description: Indoor radiative exchange between wall surfaces and mass internal object
   ! Parameters:
   ! Returns:
   !   q -
   !-------------------------------------------------------------------
   FUNCTION indoorRadiativeHeatTransfer() RESULT(q)
      USE module_phys_stebbs_precision
      IMPLICIT NONE
      REAL(KIND(1D0)) :: q
      q = 0.0
      RETURN
   END FUNCTION indoorRadiativeHeatTransfer
   !-------------------------------------------------------------------
   ! Function: outdoorConvectionHeatTransfer
   ! Description: Outdoor Convection on surfaces. Convective heat transfer between outside wall surface and ambient air node
   ! Parameters:
   !   h - convection coefficient for  outside wall surface type (i.e. solid wall, window) [W m-2 K-1]
   !   A - total surface area of  outside wall surface type [m2]
   !   Two - wall surface temperature for surface [K]
   !   Ta - ambient air temperature (should be determined outside this model) [K]
   ! Returns:
   !   out_cht - [W]
   !-------------------------------------------------------------------
   FUNCTION outdoorConvectionHeatTransfer(h, A, Two, Ta) RESULT(out_cht)
      USE module_phys_stebbs_precision
      IMPLICIT NONE
      REAL(KIND(1D0)), INTENT(in) :: h, A, Two, Ta
      REAL(KIND(1D0)) :: out_cht
      out_cht = h*A*(Two - Ta)
      RETURN
   END FUNCTION outdoorConvectionHeatTransfer
   !-------------------------------------------------------------------
   ! Function: outdoorRadiativeHeatTransfer
   ! Description: Outdoor Convection on surfaces. Convective heat transfer between outside wall surface and ambient air node
   ! Parameters:
   !   f - View factor for wall [-]
   !   A - building wall surface area for wall component [m2]
   !   emis - emissivity of surface [-]
   !   Two - outdoor surface temperatures for wall component [K]
   !   Ts - list of surface temperatures for surface [K]
   ! Returns:
   !   out_cht - [W]
   !-------------------------------------------------------------------
   FUNCTION outdoorRadiativeHeatTransfer(f, A, emis, Two, Ts) RESULT(q)
      USE module_phys_stebbs_precision
      USE module_phys_stebbs_core, ONLY: sigma
      IMPLICIT NONE
      REAL(KIND(1D0)), INTENT(in) :: f, A, emis, Two, Ts
      REAL(KIND(1D0)) :: q
      q = A*f*sigma*emis*(Two**4.0 - Ts**4.0)
      RETURN
   END FUNCTION outdoorRadiativeHeatTransfer
   !-------------------------------------------------------------------
   ! Function: lwoutdoorRadiativeHeatTransfer
   ! Description: Longwave radiative heat transfer between outside surface and ambient air
   ! Parameters:
   !   A - Area of surface [m2]
   !   emis - Emisivity of surface [-]
   !   Two - External temperature of surface [K]
   !   lw - Incoming longwave radiation onto surface [W m-2]
   ! Returns:
   !   q - Longwave radiative heat transfer [W]
   !-------------------------------------------------------------------
   FUNCTION lwoutdoorRadiativeHeatTransfer(A, emis, Two, lw) RESULT(q)
      USE module_phys_stebbs_precision
      USE module_phys_stebbs_core, ONLY: sigma
      IMPLICIT NONE
      REAL(KIND(1D0)), INTENT(in) :: A, emis, Two, lw
      REAL(KIND(1D0)) :: q
      q = A*sigma*emis*(Two**4.0) - emis*lw*a ! Revised based on Yiqing's discovery
      RETURN
   END FUNCTION lwoutdoorRadiativeHeatTransfer
   !-------------------------------------------------------------------
   ! Function: windowInsolation
   ! Description: Window Solar Insolation. This should be added as heat gain to internal single mass object
   ! Parameters:
   !   Irr - Irradiance incident on vertical window/wall [W m-2]
   !   Tr - Effective Transmissivity [-]
   !   A - Area of surface [m2]
   ! Returns:
   !   wi_in - Window Insolation [W]
   !-------------------------------------------------------------------
   FUNCTION windowInsolation(Irr, Tr, A) RESULT(wi_in)
      USE module_phys_stebbs_precision
      IMPLICIT NONE
      REAL(KIND(1D0)), INTENT(in) :: Irr, Tr, A
      REAL(KIND(1D0)) :: wi_in
      wi_in = Irr*Tr*A
      RETURN
   END FUNCTION windowInsolation
   !-------------------------------------------------------------------
   ! Function: wallInsolation
   ! Description: Solar Insolation on surface. This should be added as heat gain to external surface of wall
   ! Parameters:
   !   Irr - Irradiance incident horiozntal roof or vertical wall [W m-2]
   !   Ab - Effective Absorptance of surface [-]
   !   A - Area of surface [m2]
   ! Returns:
   !   wa_in - [W]
   !-------------------------------------------------------------------
   FUNCTION wallInsolation(Irr, Ab, A) RESULT(wa_in)
      USE module_phys_stebbs_precision
      IMPLICIT NONE
      REAL(KIND(1D0)), INTENT(in) :: Irr, Ab, A
      REAL(KIND(1D0)) :: wa_in
      wa_in = Irr*Ab*A
      RETURN
   END FUNCTION wallInsolation
   !-------------------------------------------------------------------
   ! Function: wallConduction
   ! Description: Wall Component Conduction (can be floor/roof/wall/window)
   ! Parameters:
   !   k_eff - conductivity for lumped wall [W m-1 K-1]
   !   A - total surface area of wall [m2]
   !   Twi - indoor wall surface temperature [K]
   !   Two - outdoor wall surface temperature [K]
   !   L - wall thickness [m]
   ! Returns:
   !   wa_co - [W]
   !-------------------------------------------------------------------
   FUNCTION wallConduction(k_eff, A, Twi, Two, L) RESULT(wa_co)
      USE module_phys_stebbs_precision
      IMPLICIT NONE
      REAL(KIND(1D0)), INTENT(in) :: k_eff, Twi, Two, A, L
      REAL(KIND(1D0)) :: wa_co
      wa_co = k_eff*A*((Twi - Two)/L)
   END FUNCTION wallConduction
   !-------------------------------------------------------------------
   ! Function: windowConduction
   ! Description: Window Component Conduction (same as wall)
   ! Parameters:
   !   k_eff - thermal conductivity for window surface type [W m-1 K-1]
   !   A - total surface area of window type [m2]
   !   Twi - indoor window surface temperature for window type [K]
   !   Two - outdoor window surface temperature for window type [K]
   !   L - window unit thickness [m]
   ! Returns:
   !   wi_co - [W]
   !-------------------------------------------------------------------
   FUNCTION windowConduction(k_eff, A, Twi, Two, L) RESULT(wi_co)
      USE module_phys_stebbs_precision
      IMPLICIT NONE
      REAL(KIND(1D0)), INTENT(in) :: k_eff, Twi, Two, A, L
      REAL(KIND(1D0)) :: wi_co
      wi_co = k_eff*A*((Twi - Two)/L)
   END FUNCTION windowConduction
   !-------------------------------------------------------------------
   ! Function: heating
   ! Description: Heating injected to building
   ! Parameters:
   !   Ts - set point temperature for heating load [K]
   !   Ti - indoor air node temperature [K]
   !   P - maximum power rating of the total heating system [W]
   ! Returns:
   !   q_heating - [W]
   !-------------------------------------------------------------------
   FUNCTION heating(Ts, Ti, P) RESULT(q_heating)
      USE module_phys_stebbs_precision
      IMPLICIT NONE
      REAL(KIND(1D0)), INTENT(in) :: Ts, Ti, P
      REAL(KIND(1D0)) :: q_heating
      q_heating = 0.0
      IF (Ti < Ts) THEN
         q_heating = (P - (P/EXP(Ts - Ti)))
      END IF
   END FUNCTION heating
   !-------------------------------------------------------------------
   ! Function: ventilationHeatTransfer
   ! Description: Building Ventilation rate heat transfer (i.e. not recirculated air)
   ! Parameters:
   !   rho - air density [kg m-3]
   !   Cp - specific heat capacity of air at constant pressure [J kg-1 K-1]
   !   V - volumetric flow rate [m3 s-1]
   !   To - outdoor temperature [K]
   !   Ti - indoor temperature [K]
   ! Returns:
   !   q_in - the heat flux resulting in the building [W]
   !-------------------------------------------------------------------
   FUNCTION ventilationHeatTransfer(rho, Cp, V, To, Ti) RESULT(q_in)
      USE module_phys_stebbs_precision
      IMPLICIT NONE
      REAL(KIND(1D0)), INTENT(in) :: rho, Cp, V, To, Ti
      REAL(KIND(1D0)) :: q_in
      q_in = rho*Cp*V*(To - Ti)
   END FUNCTION ventilationHeatTransfer
   !-------------------------------------------------------------------
   ! Function: additionalSystemHeatingEnergy
   ! Description: Calculates the additional heat from the heating system due to system efficiency
   ! Parameters:
   !   q_heating - heating applied to building [W]
   !   epsilon - rated efficiency of the total heating system [-]
   ! Returns:
   !   qH_additional - additional heating energy [W]
   !-------------------------------------------------------------------
   FUNCTION additionalSystemHeatingEnergy(q_heating, epsilon) RESULT(qH_additional)
      USE module_phys_stebbs_precision
      IMPLICIT NONE
      REAL(KIND(1D0)), INTENT(in) :: q_heating, epsilon
      REAL(KIND(1D0)) :: qH_additional
      qH_additional = 0.0
      qH_additional = (q_heating/epsilon) - q_heating
   END FUNCTION additionalSystemHeatingEnergy
   !-------------------------------------------------------------------
   ! Function: cooling
   ! Description: Cooling of building (heat ejected)
   ! Parameters:
   !   Ts - set point temperature for cooling load [K]
   !   Ti -indoor air node temperature [K]
   !   P - maximum power rating of the total heating system [W]
   ! Returns:
   !   q_cooling - [W]
   !-------------------------------------------------------------------
   FUNCTION cooling(Ts, Ti, P) RESULT(q_cooling)
      USE module_phys_stebbs_precision
      IMPLICIT NONE
      REAL(KIND(1D0)), INTENT(in) :: Ts, Ti, P
      REAL(KIND(1D0)) :: q_cooling
      q_cooling = 0.0
      IF (Ti > Ts) THEN
         q_cooling = P - (P/EXP(Ti - Ts))
      END IF
   END FUNCTION cooling
   !-------------------------------------------------------------------
   ! Function: additionalSystemCoolingEnergy
   ! Description:  Calculates the additional heat from the cooling system due to system COP
   ! Parameters:
   !   q_cooling - cooling applied to building [W]
   !   COP - rated efficiency of the total heating system [-]
   ! Returns:
   !   qC_additional - additional cooling energy [W]
   !-------------------------------------------------------------------
   FUNCTION additionalSystemCoolingEnergy(q_cooling, COP) RESULT(qC_additional)
      USE module_phys_stebbs_precision
      IMPLICIT NONE
      REAL(KIND(1D0)), INTENT(in) :: q_cooling, COP
      REAL(KIND(1D0)) :: qC_additional
      qC_additional = q_cooling/COP
   END FUNCTION additionalSystemCoolingEnergy
   !-------------------------------------------------------------------
   ! Function: internalOccupancyGains
   ! Description: Calculates the internal gains from building occupants
   ! Parameters:
   !   Occupants - number of occupants in building [-]
   !   metRate - the metabolic rate of building occupants [W]
   !   LST - latent sensible ratio (LH/SH) [-]
   ! Returns:
   !   qSL - latent heat and sensible heat from all occupants [W]
   !-------------------------------------------------------------------
   FUNCTION internalOccupancyGains(metRate, LSR) RESULT(qSL)
      !2026.02.05 The metabolism profile is used, which already accounts for number of occupants
      USE module_phys_stebbs_precision
      IMPLICIT NONE
      REAL(KIND(1D0)), INTENT(in) :: metRate, LSR
      REAL(KIND(1D0)) :: qSen, qLat
      REAL(KIND(1D0)), DIMENSION(2) :: qSL
      qSL(1) = (metRate)/(1.0 + LSR)
      qSL(2) = (metRate)*LSR/(1.0 + LSR)
   END FUNCTION internalOccupancyGains
   !-------------------------------------------------------------------
   ! Function: ext_conv_coeff
   ! Description: Calculates the external convection coefficient using Eq. 11 Cole & Sturrock (1977)
   ! Parameters:
   !   wind_speed - Wind speed [m s-1]
   !   dT - Temperature difference [K]
   ! Returns:
   !   hc - External convection coefficient [W m-2 K-1]
   !-------------------------------------------------------------------
   FUNCTION ext_conv_coeff(wind_speed, dT) RESULT(hc)

      USE module_phys_stebbs_precision
      IMPLICIT NONE
      REAL(KIND(1D0)), INTENT(in) :: wind_speed, dT
      REAL(KIND(1D0)) :: hn, a, b, Rf, hcglass, hc
      hn = 1.31*(ABS(dT)**(1.0/3.0))
      a = 3.26
      b = 0.89
      Rf = 1.67 ! # Rough brick used from E+ Engineering Reference guide, Walton 1981
      hcglass = ((hn**2) + ((a*(wind_speed**b))**2))**(0.5)
      hc = hn + Rf*(hcglass - hn)
   END FUNCTION ext_conv_coeff

   FUNCTION int_conv_coeff(dT, surf_type) RESULT(h)
      !TARP Algorithm, derived from Walton (1983)
      !surf-type == 1: vertical surface, wall or windows
      !surf_type == 2: horizontal surface, roof, downward (internal side)
      !surf_type == 3: horizontal surface, floor, upward
      !dT = surface temperature  -  air temperature
      USE module_phys_stebbs_precision
      IMPLICIT NONE
      integer, INTENT(in) :: surf_type
      REAL(KIND(1D0)), INTENT(in) :: dT
      REAL(KIND(1D0)) :: h
      IF (surf_type == 1) THEN
         h = 1.31*(ABS(dT)**(1.0/3.0))
      ELSE IF ((surf_type == 2 .and. dT >= 0) .or. (surf_type == 3 .and. dT <= 0)) THEN
         h = (9.482 * ABS(dT)**(1.0/3.0)) / 7.238
      ELSE
         h = (1.810 * ABS(dT)**(1.0/3.0)) / 1.382
      END IF 
   END FUNCTION int_conv_coeff   

  !-------------------------------------------------------------------
   ! Function: mainsWaterTemperature
   ! Description: Calculate daily water mains temperature based on the
   !              EnergyPlus correlation in SI units
   ! Parameters:
   !   dayOfYear   - day of year [-]
   !   To_annual_C - annual mean outdoor air temperature [degC]
   !   dTo_month_C - largest difference in monthly mean outdoor air
   !                 temperature [degC]
   ! Returns:
   !   Tmains      - water mains temperature [K]
   !-------------------------------------------------------------------
   FUNCTION cal_mainsWaterTemperature(dayOfYear, To_annual_C, dTo_month_C) RESULT(Tmains)
      USE module_phys_stebbs_precision
      USE module_ctrl_const_physconst, ONLY: C2K
      USE module_ctrl_const_mathconst, ONLY: DEG2RAD
      IMPLICIT NONE
      INTEGER, INTENT(IN) :: dayOfYear
      REAL(KIND(1D0)), INTENT(in) :: To_annual_C
      REAL(KIND(1D0)), INTENT(in) :: dTo_month_C
      REAL(KIND(1D0)) :: Tmains

      REAL(KIND(1D0)) :: ratio
      REAL(KIND(1D0)) :: lag
      REAL(KIND(1D0)) :: angle_deg
      REAL(KIND(1D0)) :: angle_rad
      REAL(KIND(1D0)) :: Tmains_C

      ! EnergyPlus empirical coefficients in SI units
      ratio = 0.28 + 0.018*To_annual_C
      lag   = 47.0 - 1.8*To_annual_C

      ! Convert angle from degrees to radians for SIN
      angle_deg = 0.986*(dayOfYear - 15.0 - lag) - 90.0
      angle_rad = angle_deg*DEG2RAD

      ! Water mains temperature in degC
      Tmains_C = (To_annual_C + 3.33) + ratio*(dTo_month_C/2.0)*SIN(angle_rad)

      ! Convert water mains temperature from degC to K
      Tmains = Tmains_C + C2K

   END FUNCTION cal_mainsWaterTemperature

   FUNCTION calculate_x1(d, cp, rho, d_ext, cp_ext, rho_ext, k_ext) RESULT(x1)
      IMPLICIT NONE
      ! Input parameters
      REAL(KIND(1D0)), INTENT(in) :: d ! Thickness [m]
      REAL(KIND(1D0)), INTENT(in) :: cp ! specific heat [J K-1 kg-3]
      REAL(KIND(1D0)), INTENT(in) :: rho ! density [kg m-3]
      REAL(KIND(1D0)), INTENT(in) :: d_ext ! Thickness of external layer[m]
      REAL(KIND(1D0)), INTENT(in) :: cp_ext ! specific heat of external layer[J K-1 kg-3]
      REAL(KIND(1D0)), INTENT(in) :: rho_ext ! density of external layer[kg m-3]
      REAL(KIND(1D0)), INTENT(in) :: k_ext ! Thermal conductivity of external layer[W m-1 K-1]

      ! Output (the function result)
      REAL(KIND(1D0)) :: x1

      ! Local variables
      REAL(KIND(1D0)) :: TD_ext ! Thermal diffusivity of external layer
      REAL(KIND(1D0)) :: S_x1
      REAL(KIND(1D0)) :: omega_x1
      REAL(KIND(1D0)) :: theta_x1
      REAL(KIND(1D0)) :: d1 ! effective thickness for external heat capacity

      ! Validate inputs
      IF (d <= 0 .OR. cp <= 0 .OR. rho <= 0) THEN
#ifdef wrf
         PRINT *, "Thickness (d), specific heat (cp), and density (rho) must be positive."
#endif
         CALL set_supy_error(102, 'STEBBS calculate_x1: d, cp, rho must be positive')
         x1 = -999.0D0
         RETURN
      END IF

      ! Compute thermal diffusivity
      TD_ext = k_ext/(rho_ext*cp_ext)

      ! Compute required coefficients, similar to new OHM a1 parameterisation.
      S_x1 = 100*SQRT(TD_ext)
      omega_x1 = -8.8*LOG(TD_ext) - 106.0
      theta_x1 = -2.3*LOG(TD_ext) - 24.4
      d1 = S_x1*(1 - EXP(-theta_x1*d_ext)*COS(omega_x1*d_ext))
      ! compute the final x1
      x1 = (d1*cp_ext*rho_ext)/(d*cp*rho)

      ! limit the output x1 between 0 and 1
      IF (x1 <= 0 .OR. x1 >= 1) THEN
#ifdef wrf
         PRINT *, "OuterCapFrac should be between 0 and 1."
#endif
         CALL set_supy_error(102, 'STEBBS calculate_x1: OuterCapFrac should be between 0 and 1')
         x1 = -999.0D0
         RETURN
      END IF
   END FUNCTION calculate_x1

   FUNCTION indoor_airdensity(Ta_outdoor, Ta_indoor, P_hpa, RH_outdoor) RESULT(air_dens)
      !assume indoor and outdoor vapour pressure are identical
      USE module_phys_stebbs_precision
      USE module_ctrl_const_physconst, ONLY: C2K
      IMPLICIT NONE
      REAL(KIND(1D0)), INTENT(in) :: Ta_outdoor, Ta_indoor, P_hpa, RH_outdoor
      REAL(KIND(1D0)), PARAMETER :: Rd = 287.058   ! gas constant for dry air
      REAL(KIND(1D0)), PARAMETER :: Rv = 461.495   ! water vapour
      REAL(KIND(1D0)) :: es, e, Pd
      REAL(KIND(1D0)) :: air_dens !indoor air densiy
      !Saturation vapour pressure over water in Pa
      es = 610.94 * exp( (17.625*Ta_outdoor) / (Ta_outdoor + 243.04) )
      !Vapour pressure of water in Pa
      e = RH_outdoor/100*es
      !Partial pressure of dry air
      Pd = P_hpa * 100 - e
      !Air density in kg/m3
      air_dens = Pd /  (Rd * (Ta_indoor + C2K)) + e / (Rv * (Ta_indoor + C2K))
   END FUNCTION indoor_airdensity

   !-------------------------------------------------------------------
   ! Subroutine: solve_outdoor_air
   ! Description: outdoor air temperature at two heights, solved together with
   ! the storage heat flux it drives (gh#3230).
   !
   ! The air next to the building is warmer than the air at forcing height by
   ! R*QH, and QH falls when the building stores more heat:
   !   T(z) = Tair_ref + R(z)*QH
   !   QH   = QH_prev - frac_bldg*(QS - QS_prev)
   !   QS   = QS_ref + K_bh*(T(bh) - Tair_ref) + K_hbh*(T(hbh) - Tair_ref)
   ! Net radiation, anthropogenic heat, latent heat and the storage of all other
   ! surfaces are held at their values of the previous timestep.
   ! These are linear in QH, so they are solved directly. Taking T(z) from the
   ! QH of the previous timestep instead overshoots once
   ! frac_bldg*(K_bh*R_bh + K_hbh*R_hbh) approaches 1 (dense buildings in light
   ! wind), and QS and QH then swing with growing size.
   !-------------------------------------------------------------------
   PURE SUBROUTINE solve_outdoor_air( &
      Tair_ref, R_bh, R_hbh, QH_prev, QS_prev, frac_bldg, K_bh, K_hbh, QS_ref, & ! input
      Tair_bh, Tair_hbh) ! output
      IMPLICIT NONE
      REAL(KIND(1D0)), INTENT(IN) :: Tair_ref ! air temperature at forcing height [K]
      REAL(KIND(1D0)), INTENT(IN) :: R_bh, R_hbh ! heat resistance from forcing height to full and half building height [K m2 W-1]
      REAL(KIND(1D0)), INTENT(IN) :: QH_prev ! grid sensible heat flux of the previous timestep [W m-2]
      REAL(KIND(1D0)), INTENT(IN) :: QS_prev ! building storage heat flux of the previous timestep, per footprint area [W m-2]
      REAL(KIND(1D0)), INTENT(IN) :: frac_bldg ! plan area fraction of buildings [-]
      REAL(KIND(1D0)), INTENT(IN) :: K_bh, K_hbh ! heat taken up from the air at each height, per footprint area [W m-2 K-1]
      REAL(KIND(1D0)), INTENT(IN) :: QS_ref ! building storage heat flux with the air at Tair_ref, per footprint area [W m-2]
      REAL(KIND(1D0)), INTENT(OUT) :: Tair_bh, Tair_hbh ! air temperature at full and half building height [K]
      REAL(KIND(1D0)) :: QH ! grid sensible heat flux consistent with the building storage [W m-2]

      QH = (QH_prev + frac_bldg*(QS_prev - QS_ref)) &
           /(1.0D0 + frac_bldg*(K_bh*R_bh + K_hbh*R_hbh))
      Tair_bh = Tair_ref + R_bh*QH
      Tair_hbh = Tair_ref + R_hbh*QH
   END SUBROUTINE solve_outdoor_air

   Function find_layer(h, layer_h, nlayer) RESULT(i_layer)
      IMPLICIT NONE
   !calculate the location (vertical layer)of wall and roof in spartacus
      REAL(KIND(1D0)), INTENT(in) :: h !wall or roof height
      REAL(KIND(1D0)), INTENT(in) :: layer_h(:) !spartacus height, it start from 0, has dimensional of nlayer+1
      integer, INTENT(in) :: nlayer !number of vertical layers in spartacus
      ! Output
      INTEGER :: i_layer

      ! Local variable
      INTEGER :: i
      ! Default to the top layer when height exceeds the SPARTACUS domain.
      ! This avoids index 0 access when buildings are taller than the highest
      ! layer interface.
      i_layer = nlayer
      DO i = 1, nlayer
         IF (h <= layer_h(i+1)) THEN
            i_layer = i
            RETURN
         END IF
      END DO
   END FUNCTION find_layer

END MODULE module_phys_stebbs_func
MODULE module_phys_stebbs_couple
   USE module_phys_stebbs_precision
   IMPLICIT NONE
   ! Per-timestep SUEWS -> STEBBS coupling inputs. Held by the caller
   ! (stebbsonlinecouple) and passed down by argument: a module-level
   ! instance would be shared by every grid thread (gh#1801).
   TYPE :: suewsprop
      INTEGER :: ntstep, timestep
      !CHARACTER(len=256), ALLOCATABLE, DIMENSION(:) :: datetime, hourmin
      CHARACTER(len=256) :: datetime
      CHARACTER(len=256) :: hourmin
      ! REAL(KIND(1D0)), ALLOCATABLE, DIMENSION(:) :: Tair, Tsurf, Kwall, Kroof, ws, Lroof, Lwall
      REAL(KIND(1D0)) :: Tair
      REAL(KIND(1D0)) :: Tsurf
      REAL(KIND(1D0)) :: Tground_deep
      REAL(KIND(1D0)) :: Kwall
      REAL(KIND(1D0)) :: Kroof
      REAL(KIND(1D0)) :: ws
      REAL(KIND(1D0)) :: Lroof
      REAL(KIND(1D0)) :: Lwall
      INTEGER :: ntskip
      !CHARACTER(len=256), ALLOCATABLE, DIMENSION(:) :: datetime_exch, hourmin_exch
      CHARACTER(len=256) :: datetime_exch
      CHARACTER(len=256) :: hourmin_exch
      ! REAL(KIND(1D0)), ALLOCATABLE, DIMENSION(:) :: Tair_exch, Tsurf_exch, Kwall_exch, Kroof_exch, ws_exch, Lroof_exch, Lwall_exch
      REAL(KIND(1D0)) :: Tair_exch
      REAL(KIND(1D0)) :: Tair_exch_bh
      REAL(KIND(1D0)) :: Tair_exch_hbh
      REAL(KIND(1D0)) :: Tsurf_exch
      REAL(KIND(1D0)) :: Kwall_exch
      REAL(KIND(1D0)) :: Kroof_exch
      REAL(KIND(1D0)) :: ws_exch
      REAL(KIND(1D0)) :: ws_exch_bh
      REAL(KIND(1D0)) :: ws_exch_hbh
      REAL(KIND(1D0)) :: Lroof_exch
      REAL(KIND(1D0)) :: Lwall_exch
      REAL(KIND(1D0)) :: pres_exch, RH_exch, cp_air_exch, density_air_exch
   END TYPE

   ! What the building model needs to solve the outdoor air temperature together
   ! with its own storage heat flux (see solve_outdoor_air).
   TYPE :: outdoor_air_coupling
      LOGICAL :: is_coupled = .FALSE. ! .FALSE.: the air temperatures are prescribed for the whole timestep
      REAL(KIND(1D0)) :: Tair_ref = 0.0D0 ! air temperature at forcing height [K]
      REAL(KIND(1D0)) :: R_bh = 0.0D0 ! heat resistance from forcing height to building height [K m2 W-1]
      REAL(KIND(1D0)) :: R_hbh = 0.0D0 ! heat resistance from forcing height to half building height [K m2 W-1]
      REAL(KIND(1D0)) :: QH_prev = 0.0D0 ! grid sensible heat flux of the previous timestep [W m-2]
      REAL(KIND(1D0)) :: QS_prev = 0.0D0 ! building storage heat flux of the previous timestep, per footprint area [W m-2]
      REAL(KIND(1D0)) :: frac_bldg = 0.0D0 ! plan area fraction of buildings [-]
      REAL(KIND(1D0)) :: Tair_bh_mean = 0.0D0 ! output: mean air temperature at building height over the timestep [K]
      REAL(KIND(1D0)) :: Tair_hbh_mean = 0.0D0 ! output: mean air temperature at half building height over the timestep [K]
   END TYPE outdoor_air_coupling
END MODULE module_phys_stebbs_couple
MODULE module_phys_stebbs
   USE module_ctrl_const_options, ONLY: &
      SETPOINT_CONSTANT, SETPOINT_DEPENDENT, SETPOINT_SCHEDULED, &
      SHM_STEBBS, STEBBS_DEFAULT, STEBBS_PROVIDED
   USE module_ctrl_const_allocate, ONLY: BldgSurf
   USE module_ctrl_error_state, ONLY: supy_error_flag

   USE module_phys_stebbs_precision, ONLY: rprc
   ! use modulestebbs, ONLY: blds, cases, resolution

CONTAINS

   SUBROUTINE stebbsonlinecouple( &
      clock, config, forcing, siteInfo, &
      modState, & ! Input/Output
      datetimeLine, nlayer, qh_stepstart, &
      dataOutLineSTEBBS) ! Output
      USE module_phys_stebbs_func, ONLY: find_layer, cal_mainsWaterTemperature
      USE module_phys_stebbs_couple, ONLY: suewsprop, outdoor_air_coupling
      USE module_phys_stebbs_precision, ONLY: rprc ! Defines rprc as REAL64
      USE module_ctrl_const_allocate, ONLY: ncolumnsDataOutSTEBBS
      USE module_phys_rslprof, ONLY: interp_z
      USE module_ctrl_type, ONLY: SUEWS_CONFIG, SUEWS_CLOCK, SUEWS_FORCING, LC_PAVED_PRM, LC_BLDG_PRM, &
                               LC_EVETR_PRM, LC_DECTR_PRM, LC_GRASS_PRM, &
                               LC_BSOIL_PRM, LC_WATER_PRM, &
                               SUEWS_SITE, atm_state, ROUGHNESS_STATE, &
                               HEAT_STATE, SUEWS_STATE, STEBBS_STATE, BUILDING_ARCHETYPE_PRM, STEBBS_PRM, &
                               STEBBS_BLDG
      USE module_util_time, ONLY: cal_weekday_index
      USE module_ctrl_const_physconst, ONLY: C2K
      IMPLICIT NONE
      TYPE(SUEWS_CONFIG), INTENT(IN) :: config
      TYPE(SUEWS_CLOCK), INTENT(IN) :: clock
      TYPE(SUEWS_FORCING), INTENT(IN) :: forcing
      TYPE(SUEWS_SITE), INTENT(IN) :: siteInfo
      TYPE(SUEWS_STATE), INTENT(INOUT) :: modState
      INTEGER :: i_layer, nlayer
      REAL(KIND(1D0)), INTENT(OUT), DIMENSION(ncolumnsDataOutSTEBBS - 5) :: dataOutLineSTEBBS
      REAL(KIND(1D0)), DIMENSION(5), INTENT(in) :: datetimeLine
      REAL(KIND(1D0)), DIMENSION(4) :: wallStatesK, wallStatesL
      REAL(KIND(1D0)), INTENT(IN) :: qh_stepstart ! sensible heat flux at the start of the timestep, before any iteration [W m-2]
      TYPE(suewsprop) :: sout ! this grid's coupling inputs for suewsstebbscouple
      TYPE(outdoor_air_coupling) :: air ! coupling between outdoor air temperature and building storage heat flux
      REAL(KIND(1D0)) :: Tair_ref_prev ! air temperature at forcing height of the previous timestep [degC]
      INTEGER :: resolution ! STEBBS substep duration [s]
      ! Output variables
      REAL(KIND(1D0)) :: ws
      REAL(KIND(1D0)) :: ws_bh
      REAL(KIND(1D0)) :: ws_hbh
      REAL(KIND(1D0)) :: Tair_sout
      REAL(KIND(1D0)) :: Tair_bh
      REAL(KIND(1D0)) :: Tair_hbh
      REAL(KIND(1D0)) :: Tsurf_sout
      REAL(KIND(1D0)) :: Tground_deep_sout
      REAL(KIND(1D0)) :: MonthMeanAirTemperature_diffmax_sout
      REAL(KIND(1D0)) :: Kroof_sout
      REAL(KIND(1D0)) :: Lroof_sout
      REAL(KIND(1D0)) :: Kwall_sout
      REAL(KIND(1D0)) :: Lwall_sout
      REAL(KIND(1D0)) :: Tair_ind
      REAL(KIND(1D0)) :: Tindoormass
      REAL(KIND(1D0)) :: Tintwall
      REAL(KIND(1D0)) :: Tintroof
      REAL(KIND(1D0)) :: Textwall
      REAL(KIND(1D0)) :: Textroof
      !REAL(KIND(1D0)), DIMENSION(nlayer) :: Textwall_C ! Wall external surface temperature from STEBBS[K]
      !REAL(KIND(1D0)), DIMENSION(nlayer) :: Textroof_C ! Roof external surface temperature from STEBBS[K]
      REAL(KIND(1D0)) :: Tintwindow
      REAL(KIND(1D0)) :: Textwindow
      REAL(KIND(1D0)) :: Tintgroundfloor
      REAL(KIND(1D0)) :: Textgroundfloor
      REAL(KIND(1D0)) :: QHload_heating_tstepFA
      REAL(KIND(1D0)) :: QHload_cooling_tstepFA
      REAL(KIND(1D0)) :: Qsw_transmitted_window_tstepFA
      REAL(KIND(1D0)) :: Qsw_absorbed_window_tstepFA
      REAL(KIND(1D0)) :: Qsw_absorbed_wall_tstepFA
      REAL(KIND(1D0)) :: Qsw_absorbed_roof_tstepFA
      REAL(KIND(1D0)) :: QHconv_indair_to_indoormass_tstepFA
      REAL(KIND(1D0)) :: Qlw_net_intwall_to_allotherindoorsurfaces_tstepFA
      REAL(KIND(1D0)) :: Qlw_net_introof_to_allotherindoorsurfaces_tstepFA
      REAL(KIND(1D0)) :: Qlw_net_intwindow_to_allotherindoorsurfaces_tstepFA
      REAL(KIND(1D0)) :: Qlw_net_intgroundfloor_to_allotherindoorsurfaces_tstepFA
      REAL(KIND(1D0)) :: Qlw_net_exttankwall_to_indoormass_tstepFA
      REAL(KIND(1D0)) :: Qlw_net_extvesselwall_to_indoormass_tstepFA
      REAL(KIND(1D0)) :: QH_appliance_tstepFA
      REAL(KIND(1D0)) :: QH_lighting_tstepFA
      REAL(KIND(1D0)) :: QH_ventilation_tstepFA
      REAL(KIND(1D0)) :: QHconv_indair_to_intwall_tstepFA
      REAL(KIND(1D0)) :: QHconv_indair_to_introof_tstepFA
      REAL(KIND(1D0)) :: QHconv_indair_to_intwindow_tstepFA
      REAL(KIND(1D0)) :: QHconv_indair_to_intgroundfloor_tstepFA
      REAL(KIND(1D0)) :: QHconv_exttankwall_to_indair_tstepFA
      REAL(KIND(1D0)) :: QHconv_water_to_inttankwall_tstepFA
      REAL(KIND(1D0)) :: QHconv_water_to_intvesselwall_tstepFA
      REAL(KIND(1D0)) :: QHconv_extvesselwall_to_indair_tstepFA
      REAL(KIND(1D0)) :: QHwaste_heating_tstepFA
      REAL(KIND(1D0)) :: QHcond_wall_tstepFA
      REAL(KIND(1D0)) :: QHcond_roof_tstepFA
      REAL(KIND(1D0)) :: QHcond_window_tstepFA
      REAL(KIND(1D0)) :: QHcond_groundfloor_tstepFA
      REAL(KIND(1D0)) :: QHcond_ground_tstepFA
      REAL(KIND(1D0)) :: QHcond_tankwall_tstepFA
      REAL(KIND(1D0)) :: QHcond_vesselwall_tstepFA
      REAL(KIND(1D0)) :: Qlw_net_wall_tstepFA
      REAL(KIND(1D0)) :: Qlw_net_roof_tstepFA
      REAL(KIND(1D0)) :: Qlw_net_window_tstepFA
      REAL(KIND(1D0)) :: QHconv_extwall_to_outair_tstepFA
      REAL(KIND(1D0)) :: QHconv_extroof_to_outair_tstepFA
      REAL(KIND(1D0)) :: QHconv_extwindow_to_outair_tstepFA
      REAL(KIND(1D0)) :: QHwaste_cooling_tstepFA
      REAL(KIND(1D0)) :: QHwaste_dhw_tstepFA
      REAL(KIND(1D0)) :: QHload_dhw_tstepFA
      REAL(KIND(1D0)) :: Qloss_drain_tstepFA
      REAL(KIND(1D0)) :: Twater_tank
      REAL(KIND(1D0)) :: Tintwall_tank
      REAL(KIND(1D0)) :: Textwall_tank
      REAL(KIND(1D0)) :: Twater_vessel
      REAL(KIND(1D0)) :: Tintwall_vessel
      REAL(KIND(1D0)) :: Textwall_vessel
      REAL(KIND(1D0)) :: Vwater_vessel
      REAL(KIND(1D0)) :: Awater_vessel
      REAL(KIND(1D0)) :: Vwall_vessel
      REAL(KIND(1D0)) :: QH_metabolism_tstepFA
      REAL(KIND(1D0)) :: QE_metabolism_tstepFA
      REAL(KIND(1D0)) :: QS_wall_tstepFA
      REAL(KIND(1D0)) :: QS_roof_tstepFA
      REAL(KIND(1D0)) :: QS_air_tstepFA
      REAL(KIND(1D0)) :: QS_window_tstepFA  
      REAL(KIND(1D0)) :: QS_groundfloor_tstepFA
      REAL(KIND(1D0)) :: QS_indoormass_tstepFA         
      REAL(KIND(1D0)) :: Vwall_tank
      REAL(KIND(1D0)) :: Vwater_tank
      REAL(KIND(1D0)) :: n_layer_wall ! layers from spartacus to extract short and longwave radiation
      REAL(KIND(1D0)) :: n_layer_roof  ! layers from spartacus to extract short and longwave radiation    
      REAL(KIND(1D0)) :: QN_bldg_tstepFA
      REAL(KIND(1D0)) :: QEC_bldg_tstepFA
      REAL(KIND(1D0)) :: QS_total_tstepFA
      REAL(KIND(1D0)) :: QH_bldg_tstepFA
      REAL(KIND(1D0)) :: QBAE_bldg_tstepFA
      REAL(KIND(1D0)) :: QWaste_bldg_tstepFA
      REAL(KIND(1D0)) :: QS_bldg_tstepFA
      REAL(KIND(1D0)) :: QS_dhw_tstepFA
      REAL(KIND(1D0)) :: QS_ground_tstepFA
      REAL(KIND(1D0)) :: QEC_heating_tstepFA
      REAL(KIND(1D0)) :: QEC_cooling_tstepFA
      REAL(KIND(1D0)) :: QEC_dhw_tstepFA
      REAL(KIND(1D0)), PARAMETER :: Unused_heating_setpoint_C = -100
      REAL(KIND(1D0)), PARAMETER :: Unused_cooling_setpoint_C = 100
      REAL(KIND(1D0)) :: T_watermains_K
      REAL(KIND(1D0)), PARAMETER :: FloorHeightDefault = 2.7D0 ! [m]
      REAL(KIND(1D0)), PARAMETER :: GlobalLuminousEfficacy = 110.0D0 ! [lm W-1]
      REAL(KIND(1D0)), PARAMETER :: DefaultDaylightFactor = 0.02D0 ! [-]
      REAL(KIND(1D0)) :: lighting_floor_area
      REAL(KIND(1D0)) :: lighting_power_capacity
      REAL(KIND(1D0)) :: outdoor_illuminance
      REAL(KIND(1D0)) :: indoor_illuminance
      LOGICAL :: building_is_active
      INTEGER :: n_floors
      INTEGER :: iu !type of day: weekday/weekend
      INTEGER :: idx !index of profiles for 10 mins interval

      ! Guard against direct calls when STEBBS is disabled (#2363): return
      ! missing-sentinel output without allocating buildings or reading
      ! inactive STEBBS / building_archtype parameters.
      IF (config%stebbsmethod /= STEBBS_DEFAULT .AND. config%stebbsmethod /= STEBBS_PROVIDED) THEN
         dataOutLineSTEBBS = -999.0D0
         RETURN
      END IF

      ASSOCIATE ( &
         timestep => clock%timer%tstep, &
         dt_start => clock%timer%dt_since_start, &
         it => clock%it_st, &!local-standard hour for profiles
         id => clock%id_st, & !local-standard day of year
         imin => clock%imin_st, & !local-standard minute for profiles
         dayofWeek_id => clock%dayofWeek_id_st, & !local-standard weekday/month/season
         flagstate => modState%flagstate, &
         heatState => modState%heatState, &
         atmState => modState%atmState, &
         roughnessState => modState%roughnessState, &
         stebbsState => modState%stebbsState, &
         building_archtype => siteInfo%building_archtype, &
         stebbsPrm => siteInfo%stebbs, &
         spartacus_Prm => siteInfo%spartacus, &
         height_forcing => siteInfo%z &
         )

         IF (.NOT. ALLOCATED(stebbsState%buildings)) THEN
            CALL stebbsState%ALLOCATE(1, nlayer)
         ELSE IF (SIZE(stebbsState%buildings) < 1) THEN
            CALL stebbsState%ALLOCATE(1, nlayer)
         END IF

         ASSOCIATE ( &
            stebbs_bldg_init => flagstate%stebbs_bldg_init, &
            buildings => stebbsState%buildings, &
            dt_start => clock%timer%dt_since_start, &
            !ws => atmState%U10_ms, &
            !Tair_sout => atmState%t2_C, &
            !Tsurf_sout => heatState%Tsurf, &
            zarray => stebbsState%z_array, &
            dataoutLineURSL => stebbsState%dataout_line_u_rsl, &
            dataoutLineTRSL => stebbsState%dataout_line_t_rsl, &
            dataoutLineqRSL => stebbsState%dataout_line_q_rsl, &
            Kroof_sout => stebbsState%kdown_2d, &
            Lroof_sout => stebbsState%ldown_2d, &
            ! Create an array of the wall states
            Knorth => stebbsState%k_north, &
            Ksouth => stebbsState%k_south, &
            Keast => stebbsState%k_east, &
            Kwest => stebbsState%k_west, &
            Lnorth => stebbsState%l_north, &
            Lsouth => stebbsState%l_south, &
            Least => stebbsState%l_east, &
            Lwest => stebbsState%l_west, &
            Tground_deep_sout => stebbsState%deep_soil_temperature, &
            MonthMeanAirTemperature_diffmax_sout => stebbsState%MonthMeanAirTemperature_diffmax, &
            pres => forcing%pres, &
            RH => forcing%RH, &
            cp_air => atmState%av_cp, &
            density_air => atmState%av_density, &
            ss_height => spartacus_Prm%height, &
            z0m => roughnessState%z0m, &
            zdm => roughnessState%zdm &
            )

            IF (dt_start <= timestep) THEN
               ! correct wind speed using log law; assuming neutral condition (without stability correction)
               ws = forcing%U * (LOG((10 + z0m) / z0m) / LOG((height_forcing + z0m) / z0m)) !10m 
               Tair_sout = stebbsState%outdoor_air_start_temperature ! unit degree
               Tsurf_sout = stebbsState%outdoor_air_start_temperature ! unit degree
            ELSE
               ws = atmState%U10_ms
               Tair_sout = atmState%t2_C
               Tsurf_sout = heatState%Tsurf
            END IF


            sout%ntstep = 1
            resolution = 1
            ! Only initialise building archetype state when stebbs_bldg_init == 0.
            ! Inner-iteration rollbacks reset stebbs_bldg_init alongside stebbsState,
            ! so step-1 retries still re-initialise while resumed checkpoints with
            ! stebbs_bldg_init == 1 never clobber evolved building temperatures.
            IF (stebbs_bldg_init == 0) THEN
               CALL gen_building(stebbsState, stebbsPrm, building_archtype, config, buildings(1), nlayer, modState%errorState)
               IF (supy_error_flag()) THEN
                  dataOutLineSTEBBS = -999.0D0
                  RETURN
               END IF
               stebbs_bldg_init = 1
            END IF

            ! only for the BEERS scheme, Todo: remove other schemes, <1000 need to be just BEERS code. 
            IF (config%NetRadiationMethod < 1000) THEN
               wallStatesK(1) = Knorth
               wallStatesK(2) = Ksouth
               wallStatesK(3) = Keast
               wallStatesK(4) = Kwest
               ! Calculate the mean of the wall states
               Kwall_sout = SUM(wallStatesK)/SIZE(wallStatesK)

               ! Calculate the mean of the wall states
               wallStatesL(1) = Lnorth
               wallStatesL(2) = Lsouth
               wallStatesL(3) = Least
               wallStatesL(4) = Lwest
               Lwall_sout = SUM(wallStatesL)/SIZE(wallStatesL)
            ELSE
               ! If the NetRadiationMethod is 1000 or greater, use the values from SPARTACUS
               ! Here testing with layer 1 for walls and layer 2 for roofs (dimension up to 15)

               ! select the spartacus layers for wall and roof by height
               n_layer_wall = find_layer((buildings(1)%height_building)/2, ss_height, nlayer)
               n_layer_roof = find_layer(buildings(1)%height_building, ss_height, nlayer)
               Kwall_sout = heatState%wall_in_sw_spc(n_layer_wall)
               Lwall_sout = heatState%wall_in_lw_spc(n_layer_wall)
               Kroof_sout = heatState%roof_in_sw_spc(n_layer_roof)
               Lroof_sout = heatState%roof_in_lw_spc(n_layer_roof)
            END IF
            
            sout%Tair = Tair_sout
            sout%Tsurf = Tsurf_sout
            sout%Kroof = Kroof_sout
            sout%Kwall = Kwall_sout
            sout%Lwall = Lwall_sout
            sout%Lroof = Lroof_sout
            sout%timestep = timestep
            sout%Tair_exch = Tair_sout
            sout%Tsurf_exch = Tsurf_sout
            sout%ws = ws
            sout%ws_exch = ws
            sout%Tground_deep = Tground_deep_sout
            sout%RH_exch = RH
            sout%cp_air_exch = cp_air
            sout%density_air_exch = density_air
            sout%pres_exch = pres            
            IF (dt_start <= timestep) THEN !initialisation before getting RSL output
               ws_bh = forcing%U * (LOG((buildings(1)%height_building + z0m) / z0m) / LOG((height_forcing + z0m) / z0m)) !archetype height
               ws_hbh = forcing%U * (LOG((buildings(1)%height_building/2 + z0m) / z0m) / LOG((height_forcing + z0m) / z0m)) !half archetype height
               Tair_bh = stebbsState%outdoor_air_start_temperature ! unit degree
               Tair_hbh = stebbsState%outdoor_air_start_temperature ! unit degree
            ELSE
               ! air temperature and wind speed at building/half building height from RSL
               ws_bh = interp_z(buildings(1)%height_building, zarray, dataoutLineURSL, modState%errorState)
               IF (supy_error_flag()) THEN
                  dataOutLineSTEBBS = -999.0D0
                  RETURN
               END IF
               ws_hbh = interp_z((buildings(1)%height_building)/2, zarray, dataoutLineURSL, modState%errorState)
               IF (supy_error_flag()) THEN
                  dataOutLineSTEBBS = -999.0D0
                  RETURN
               END IF
               Tair_bh = interp_z(buildings(1)%height_building, zarray, dataoutLineTRSL, modState%errorState)
               IF (supy_error_flag()) THEN
                  dataOutLineSTEBBS = -999.0D0
                  RETURN
               END IF
               Tair_hbh = interp_z((buildings(1)%height_building)/2, zarray, dataoutLineTRSL, modState%errorState)
               IF (supy_error_flag()) THEN
                  dataOutLineSTEBBS = -999.0D0
                  RETURN
               END IF

               ! The profile belongs to the previous timestep. Where the STEBBS storage
               ! heat flux enters QH, keep only its heat resistance and let the building
               ! model solve the air temperature with this timestep's flux (gh#3230).
               ! The top level of the profile is the forcing height, so it holds the
               ! forcing air temperature of the previous timestep.
               IF (config%StorageHeatMethod == SHM_STEBBS .AND. ABS(qh_stepstart) > 1.0D-9) THEN
                  Tair_ref_prev = dataoutLineTRSL(SIZE(dataoutLineTRSL))
                  air%is_coupled = .TRUE.
                  air%Tair_ref = forcing%Temp_C + C2K
                  air%R_bh = MAX(0.0D0, (Tair_bh - Tair_ref_prev)/qh_stepstart)
                  air%R_hbh = MAX(0.0D0, (Tair_hbh - Tair_ref_prev)/qh_stepstart)
                  air%QH_prev = qh_stepstart
                  air%QS_prev = stebbsState%QS_stebbs
                  air%frac_bldg = siteInfo%sfr_surf(BldgSurf)
                  ! first estimate, used for the convection coefficients
                  Tair_bh = forcing%Temp_C + air%R_bh*qh_stepstart
                  Tair_hbh = forcing%Temp_C + air%R_hbh*qh_stepstart
               END IF
            END IF
            sout%Tair_exch_bh = Tair_bh
            sout%Tair_exch_hbh = Tair_hbh
            sout%ws_exch_bh = ws_bh
            sout%ws_exch_hbh = ws_hbh

              
            iu = cal_weekday_index(DayofWeek_id(1)) !GH#1559: centralised
            idx = MIN(143, MAX(0, it*6 + imin/10)) ! 0-based 10-minute slot across the full day
            buildings(1)%metabolic_rate = building_archtype%metabolism_profile(idx, iu)
            buildings(1)%appliance_power_rating = building_archtype%appliance_profile(idx, iu)
            buildings(1)%frac_hotwater = stebbsPrm%hot_water_flow_profile(idx, iu)

            ! determine the occupancy status, active and inactive (sleep, not control heating, cooling, lighting)
            building_is_active = buildings(1)%metabolic_rate >= buildings(1)%metabolism_threshold * buildings(1)%occupants_state
            SELECT CASE (config%setpointmethod)
            CASE (SETPOINT_CONSTANT) !constant setpoint
               buildings(1)%ts(1) = building_archtype%heating_setpoint_temperature + C2K
               buildings(1)%ts(2) = building_archtype%cooling_setpoint_temperature + C2K
            CASE (SETPOINT_DEPENDENT) !setpoints dependent on occupant activity
               IF (building_is_active) THEN
                  buildings(1)%ts(1) = building_archtype%heating_setpoint_temperature + C2K
                  buildings(1)%ts(2) = building_archtype%cooling_setpoint_temperature + C2K
               ELSE
                  buildings(1)%ts(1) = Unused_heating_setpoint_C + C2K
                  buildings(1)%ts(2) = Unused_cooling_setpoint_C + C2K
               END IF
            CASE (SETPOINT_SCHEDULED) !scheduled setpoints
               buildings(1)%ts(1) = building_archtype%heating_setpoint_temperature_profile(idx, iu) + C2K
               buildings(1)%ts(2) = building_archtype%cooling_setpoint_temperature_profile(idx, iu) + C2K
            CASE DEFAULT
               buildings(1)%ts(1) = building_archtype%heating_setpoint_temperature + C2K
               buildings(1)%ts(2) = building_archtype%cooling_setpoint_temperature + C2K
            END SELECT
            !calculate water mains temperature 
            T_watermains_K = cal_mainsWaterTemperature(id, Tground_deep_sout, MonthMeanAirTemperature_diffmax_sout)
            !constrain the temperature between 4 and 20
            T_watermains_K = min(max(4.0 + C2K, T_watermains_K), 20.0 + C2K)
            buildings(1)%Tincomingwater_tank = T_watermains_K
            
            ! Estimate storey count from archetype height using the nearest integer.
            n_floors = MAX(1, NINT(buildings(1)%height_building/FloorHeightDefault))
            lighting_floor_area = n_floors * buildings(1)%a_footprint
            lighting_power_capacity = building_archtype%lighting_power_density * lighting_floor_area
            buildings(1)%lighting_power_rating = 0.0D0
	            IF (building_is_active) THEN
	               buildings(1)%lighting_power_rating = lighting_power_capacity
	               IF (stebbsPrm%daylight_control == 1) THEN
	                  ! Apply a simple daylight-factor approximation using roof-level
	                  ! horizontal irradiance as the outdoor illuminance proxy.
	                  outdoor_illuminance = GlobalLuminousEfficacy * MAX(Kroof_sout, 0.0D0)
	                  indoor_illuminance = outdoor_illuminance * DefaultDaylightFactor

                  IF (indoor_illuminance >= stebbsPrm%lighting_illuminance_threshold) THEN
                     buildings(1)%lighting_power_rating = 0.0D0
                  END IF
               END IF
            END IF

            CALL suewsstebbscouple( &
               buildings(1), sout, air, resolution, datetimeLine, &
               Tair_ind, Tindoormass, Tintwall, Tintroof, Textwall, Textroof, &
               Tintwindow, Textwindow, Tintgroundfloor, Textgroundfloor,&
               Qsw_transmitted_window_tstepFA, Qsw_absorbed_window_tstepFA, Qsw_absorbed_wall_tstepFA, &
               Qsw_absorbed_roof_tstepFA, Qlw_net_wall_tstepFA, Qlw_net_roof_tstepFA, Qlw_net_window_tstepFA, &
               Qlw_net_exttankwall_to_indoormass_tstepFA, Qlw_net_extvesselwall_to_indoormass_tstepFA, &
               QHconv_extwall_to_outair_tstepFA, QHconv_extroof_to_outair_tstepFA, QHconv_extwindow_to_outair_tstepFA, &
               QHconv_indair_to_intwall_tstepFA, QHconv_indair_to_introof_tstepFA, QHconv_indair_to_intwindow_tstepFA, &
               QHconv_indair_to_intgroundfloor_tstepFA, QHconv_indair_to_indoormass_tstepFA, &
               QHconv_exttankwall_to_indair_tstepFA, QHconv_water_to_inttankwall_tstepFA, &
               QHconv_water_to_intvesselwall_tstepFA, QHconv_extvesselwall_to_indair_tstepFA, &
               QHcond_wall_tstepFA, QHcond_roof_tstepFA, QHcond_window_tstepFA, QHcond_groundfloor_tstepFA, &
               QHcond_ground_tstepFA, QHcond_tankwall_tstepFA, QHcond_vesselwall_tstepFA, &
               QH_appliance_tstepFA, QH_lighting_tstepFA, QH_metabolism_tstepFA, QHwaste_heating_tstepFA, &
               QHwaste_dhw_tstepFA, QH_ventilation_tstepFA, QHload_heating_tstepFA, QHload_cooling_tstepFA, &
               QHload_dhw_tstepFA, QHwaste_cooling_tstepFA, Qloss_drain_tstepFA, QS_wall_tstepFA, QS_roof_tstepFA, &
               QS_groundfloor_tstepFA, QS_window_tstepFA, QS_indoormass_tstepFA, QS_air_tstepFA, &
               QN_bldg_tstepFA, QEC_bldg_tstepFA, QS_total_tstepFA, QH_bldg_tstepFA, QBAE_bldg_tstepFA, &
               QWaste_bldg_tstepFA, QS_bldg_tstepFA, QS_dhw_tstepFA, QS_ground_tstepFA, &
               QEC_heating_tstepFA, QEC_cooling_tstepFA, QEC_dhw_tstepFA, &
               TWater_tank, TWater_vessel, Vwater_vessel, Vwater_tank &
               )
            ! END DO

            DO i_layer = 1, nlayer
               buildings(1)%textwall_c(i_layer) = Textwall - C2K
               buildings(1)%textroof_c(i_layer) = Textroof - C2K               
            END DO

            stebbsState%QS_stebbs = QS_bldg_tstepFA 
            IF (air%is_coupled) THEN ! report the air temperatures that the building model used
               Tair_bh = air%Tair_bh_mean - C2K
               Tair_hbh = air%Tair_hbh_mean - C2K
            END IF
            dataOutLineSTEBBS = [ &
                                ! Forcing
                                ws, ws_bh, ws_hbh, Tair_sout, Tair_bh, Tair_hbh, T_watermains_K - C2K, &
                                Kroof_sout, Lroof_sout, Kwall_sout, Lwall_sout, &
                                ! energy balance heat flux 
                                QN_bldg_tstepFA, QEC_bldg_tstepFA, QS_total_tstepFA, QH_bldg_tstepFA, QBAE_bldg_tstepFA, QWaste_bldg_tstepFA, &
                                ! components of QEC and dQS
                                QS_bldg_tstepFA, QS_dhw_tstepFA, QS_ground_tstepFA, &
                                QEC_heating_tstepFA, QEC_cooling_tstepFA, QEC_dhw_tstepFA, &
                                ! Temperatures
                                Tair_ind, Tindoormass, Tintwall, Tintroof, Textwall, Textroof,  &
                                Tintwindow, Textwindow, Tintgroundfloor, Textgroundfloor, &
                                ! Detailed heat flux
                                Qsw_transmitted_window_tstepFA, Qsw_absorbed_window_tstepFA, Qsw_absorbed_wall_tstepFA, &
                                Qsw_absorbed_roof_tstepFA, Qlw_net_wall_tstepFA, Qlw_net_roof_tstepFA, Qlw_net_window_tstepFA, &
                                Qlw_net_exttankwall_to_indoormass_tstepFA, Qlw_net_extvesselwall_to_indoormass_tstepFA, &
                                QHconv_extwall_to_outair_tstepFA, QHconv_extroof_to_outair_tstepFA, QHconv_extwindow_to_outair_tstepFA, &
                                QHconv_indair_to_intwall_tstepFA, QHconv_indair_to_introof_tstepFA, QHconv_indair_to_intwindow_tstepFA, &
                                QHconv_indair_to_intgroundfloor_tstepFA, QHconv_indair_to_indoormass_tstepFA, &
                                QHconv_exttankwall_to_indair_tstepFA, QHconv_water_to_inttankwall_tstepFA, &
                                QHconv_water_to_intvesselwall_tstepFA, QHconv_extvesselwall_to_indair_tstepFA, &
                                QHcond_wall_tstepFA, QHcond_roof_tstepFA, QHcond_window_tstepFA, QHcond_groundfloor_tstepFA, &
                                QHcond_ground_tstepFA, QHcond_tankwall_tstepFA, QHcond_vesselwall_tstepFA, &
                                QH_appliance_tstepFA, QH_lighting_tstepFA, QH_metabolism_tstepFA, QHwaste_heating_tstepFA, &
                                QHwaste_dhw_tstepFA, QH_ventilation_tstepFA, QHload_heating_tstepFA, QHload_cooling_tstepFA, &
                                QHload_dhw_tstepFA, QHwaste_cooling_tstepFA, Qloss_drain_tstepFA, QS_wall_tstepFA, QS_roof_tstepFA, &
                                QS_groundfloor_tstepFA, QS_window_tstepFA, QS_indoormass_tstepFA, QS_air_tstepFA, &
                                TWater_tank, TWater_vessel, Vwater_tank, Vwater_vessel &
                                ]
            RETURN
         END ASSOCIATE
      END ASSOCIATE

   END SUBROUTINE stebbsonlinecouple
END MODULE module_phys_stebbs

SUBROUTINE suewsstebbscouple(self, sout, air, resolution, datetimeLine, &
                            Tair_ind, Tindoormass, Tintwall, Tintroof, Textwall, Textroof, &
                            Tintwindow, Textwindow, Tintgroundfloor, Textgroundfloor, &
                            Qsw_transmitted_window_tstepFA, Qsw_absorbed_window_tstepFA, Qsw_absorbed_wall_tstepFA, &
                            Qsw_absorbed_roof_tstepFA, Qlw_net_wall_tstepFA, Qlw_net_roof_tstepFA, Qlw_net_window_tstepFA, &
                            Qlw_net_exttankwall_to_indoormass_tstepFA, Qlw_net_extvesselwall_to_indoormass_tstepFA, &
                            QHconv_extwall_to_outair_tstepFA, QHconv_extroof_to_outair_tstepFA, QHconv_extwindow_to_outair_tstepFA, &
                            QHconv_indair_to_intwall_tstepFA, QHconv_indair_to_introof_tstepFA, QHconv_indair_to_intwindow_tstepFA, &
                            QHconv_indair_to_intgroundfloor_tstepFA, QHconv_indair_to_indoormass_tstepFA, &
                            QHconv_exttankwall_to_indair_tstepFA, QHconv_water_to_inttankwall_tstepFA, &
                            QHconv_water_to_intvesselwall_tstepFA, QHconv_extvesselwall_to_indair_tstepFA, &
                            QHcond_wall_tstepFA, QHcond_roof_tstepFA, QHcond_window_tstepFA, QHcond_groundfloor_tstepFA, &
                            QHcond_ground_tstepFA, QHcond_tankwall_tstepFA, QHcond_vesselwall_tstepFA, &
                            QH_appliance_tstepFA, QH_lighting_tstepFA, QH_metabolism_tstepFA, QHwaste_heating_tstepFA, &
                            QHwaste_dhw_tstepFA, QH_ventilation_tstepFA, QHload_heating_tstepFA, QHload_cooling_tstepFA, &
                            QHload_dhw_tstepFA, QHwaste_cooling_tstepFA, Qloss_drain_tstepFA, QS_wall_tstepFA, QS_roof_tstepFA, &
                            QS_groundfloor_tstepFA, QS_window_tstepFA, QS_indoormass_tstepFA, QS_air_tstepFA, &
                            QN_bldg_tstepFA, QEC_bldg_tstepFA, QS_total_tstepFA, QH_bldg_tstepFA, QBAE_bldg_tstepFA, &
                            QWaste_bldg_tstepFA, QS_bldg_tstepFA, QS_dhw_tstepFA, QS_ground_tstepFA, &
                            QEC_heating_tstepFA, QEC_cooling_tstepFA, QEC_dhw_tstepFA, &
                            TWater_tank, TWater_vessel, Vwater_vessel, Vwater_tank &
                             ) ! Output

   USE module_phys_stebbs_precision
   USE module_phys_stebbs_func, ONLY: ext_conv_coeff, int_conv_coeff, indoor_airdensity
   USE module_phys_stebbs_couple, ONLY: suewsprop, outdoor_air_coupling
   USE module_ctrl_type, ONLY: SUEWS_STATE, STEBBS_BLDG
   USE module_ctrl_const_physconst, ONLY: C2K
   IMPLICIT NONE
   TYPE(SUEWS_STATE) :: modState
   TYPE(STEBBS_BLDG) :: self
   TYPE(suewsprop), INTENT(IN) :: sout ! coupling inputs from SUEWS for this grid
   TYPE(outdoor_air_coupling), INTENT(INOUT) :: air ! outdoor air temperature solved with the building storage
   INTEGER, INTENT(IN) :: resolution ! STEBBS substep duration [s]
   INTEGER :: tstep, i
   ! Outdoor forcing for this timestep, unpacked from sout (K, m s-1, kg m-3, J kg-1 K-1, W m-2)
   REAL(KIND(1D0)) :: Tair_out, Tair_out_bh, Tair_out_hbh, ws_out_bh, ws_out_hbh, Tsurf, Tground_deep, &
                      density_air_out, cp_air_out, &
                      Qsw_dn_extroof, Qsw_dn_extwall, &
                      Qlw_dn_extwall, Qlw_dn_extroof
   ! INTEGER, INTENT(in) :: flginit
   ! Internal variables
   REAL(KIND(1D0)) :: Area, qinternal, qe_cool, qe_heat, q_waste, q_ventilation

   ! Output variables with INTENT(OUT)
   !Temperature
   REAL(KIND(1D0)), INTENT(OUT) :: Tair_ind
   REAL(KIND(1D0)), INTENT(OUT) :: Tindoormass
   REAL(KIND(1D0)), INTENT(OUT) :: Tintwall
   REAL(KIND(1D0)), INTENT(OUT) :: Tintroof
   REAL(KIND(1D0)), INTENT(OUT) :: Textwall
   REAL(KIND(1D0)), INTENT(OUT) :: Textroof
   REAL(KIND(1D0)), INTENT(OUT) :: Tintwindow
   REAL(KIND(1D0)), INTENT(OUT) :: Textwindow
   REAL(KIND(1D0)), INTENT(OUT) :: Tintgroundfloor
   REAL(KIND(1D0)), INTENT(OUT) :: Textgroundfloor
   !heat flux
   REAL(KIND(1D0)), INTENT(OUT) :: Qsw_transmitted_window_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: Qsw_absorbed_window_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: Qsw_absorbed_wall_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: Qsw_absorbed_roof_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: Qlw_net_wall_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: Qlw_net_roof_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: Qlw_net_window_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: Qlw_net_exttankwall_to_indoormass_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: Qlw_net_extvesselwall_to_indoormass_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: QHconv_extwall_to_outair_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: QHconv_extroof_to_outair_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: QHconv_extwindow_to_outair_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: QHconv_indair_to_intwall_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: QHconv_indair_to_introof_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: QHconv_indair_to_intwindow_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: QHconv_indair_to_intgroundfloor_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: QHconv_indair_to_indoormass_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: QHconv_exttankwall_to_indair_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: QHconv_water_to_inttankwall_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: QHconv_water_to_intvesselwall_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: QHconv_extvesselwall_to_indair_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: QHcond_wall_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: QHcond_roof_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: QHcond_window_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: QHcond_groundfloor_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: QHcond_ground_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: QHcond_tankwall_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: QHcond_vesselwall_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: QH_appliance_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: QH_lighting_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: QH_metabolism_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: QHwaste_heating_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: QHwaste_dhw_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: QH_ventilation_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: QHload_heating_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: QHload_cooling_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: QHload_dhw_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: QHwaste_cooling_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: Qloss_drain_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: QS_wall_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: QS_roof_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: QS_groundfloor_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: QS_window_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: QS_indoormass_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: QS_air_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: QN_bldg_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: QEC_bldg_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: QS_total_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: QH_bldg_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: QBAE_bldg_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: QWaste_bldg_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: QS_bldg_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: QS_dhw_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: QS_ground_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: QEC_heating_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: QEC_cooling_tstepFA
   REAL(KIND(1D0)), INTENT(OUT) :: QEC_dhw_tstepFA

   REAL(KIND(1D0)), INTENT(OUT) :: Twater_tank
   REAL(KIND(1D0)), INTENT(OUT) :: Twater_vessel
   REAL(KIND(1D0)), INTENT(OUT) :: Vwater_vessel
   REAL(KIND(1D0)), INTENT(OUT) :: Vwater_tank

   ! Other declarations
   CHARACTER(len=256) :: CASE
   CHARACTER(len=256), DIMENSION(4) :: fout
   REAL(KIND(1D0)), DIMENSION(5), INTENT(in) :: datetimeLine
   CHARACTER(len=256) :: debug_array_dir

   
   ! CASE = self%case_id
   Area = self%a_footprint
   DO tstep = 1, sout%ntstep, 1
      Tair_out = sout%Tair + C2K
      Tair_out_bh = sout%Tair_exch_bh + C2K
      Tair_out_hbh = sout%Tair_exch_hbh + C2K
      Tground_deep = C2K + sout%Tground_deep
      Tsurf = sout%Tsurf + C2K
      ws_out_bh = sout%ws_exch_bh
      ws_out_hbh = sout%ws_exch_hbh
      density_air_out = sout%density_air_exch
      cp_air_out = sout%cp_air_exch
      Qsw_dn_extroof = sout%Kroof
      Qsw_dn_extwall = sout%Kwall
      Qlw_dn_extwall = sout%Lwall
      Qlw_dn_extroof = sout%Lroof
      debug_array_dir = './debug_array.csv'
      !use updated temperature to calculate new coefficients
      self%h_o(1) = ext_conv_coeff(ws_out_hbh, self%t_ext_wall - Tair_out_hbh) !wall
      self%h_o(2) = ext_conv_coeff(ws_out_bh, self%t_ext_roof - Tair_out_bh) !roof
      self%h_o(3) = ext_conv_coeff(ws_out_hbh, self%t_ext_window - Tair_out_hbh) !window
      
      self%h_i(1) = int_conv_coeff(dT = (self%t_int_wall - self%Tair_ind), surf_type = 1) !wall
      self%h_i(2) = int_conv_coeff(dT = (self%t_int_roof - self%Tair_ind), surf_type = 2) !roof
      self%h_i(3) = int_conv_coeff(dT = (self%t_int_window - self%Tair_ind), surf_type = 1) !windows
      self%h_i(4) = int_conv_coeff(dT = (self%t_int_ground_floor - self%Tair_ind), surf_type = 3) !floor
      self%h_i(5) = int_conv_coeff(dT = (self%t_indoor_mass - self%Tair_ind), surf_type = 1) !nternal mass,assume vertical
      !calculate indoor air density
      self%density_air_ind = indoor_airdensity(sout%Tair_exch_hbh, self%Tair_ind - C2K, sout%pres_exch, sout%RH_exch) 
      !Assume indoor/outdoor specific heat capacity are identical  
      self%cp_air_ind = cp_air_out
      CALL timeStepCalculation(self, air, Tair_out, Tair_out_bh, Tair_out_hbh, Tground_deep, Tsurf, &
                               density_air_out, cp_air_out, &
                               Qsw_dn_extroof, Qsw_dn_extwall, &
                               Qlw_dn_extwall, Qlw_dn_extroof, sout%timestep, &
                               resolution, &
                               datetimeLine &
                              !  flginit &
                               )

      Tair_ind = self%Tair_ind
      Tindoormass = self%t_indoor_mass
      Tintwall = self%t_int_wall
      Tintroof = self%t_int_roof
      Textwall = self%t_ext_wall
      Textroof = self%t_ext_roof
      Tintwindow = self%t_int_window
      Textwindow = self%t_ext_window
      Tintgroundfloor = self%t_int_ground_floor
      Textgroundfloor = self%t_ext_ground_floor

      Qsw_transmitted_window_tstepFA                  = self%energy_exchanges(1)
      Qsw_absorbed_window_tstepFA                     = self%energy_exchanges(2)
      Qsw_absorbed_wall_tstepFA                       = self%energy_exchanges(3)
      Qsw_absorbed_roof_tstepFA                       = self%energy_exchanges(4)
      Qlw_net_wall_tstepFA                            = self%energy_exchanges(5)
      Qlw_net_roof_tstepFA                            = self%energy_exchanges(6)
      Qlw_net_window_tstepFA                          = self%energy_exchanges(7)
      Qlw_net_exttankwall_to_indoormass_tstepFA       = self%energy_exchanges(8)
      Qlw_net_extvesselwall_to_indoormass_tstepFA     = self%energy_exchanges(9)
      QHconv_extwall_to_outair_tstepFA                = self%energy_exchanges(10)
      QHconv_extroof_to_outair_tstepFA                = self%energy_exchanges(11)
      QHconv_extwindow_to_outair_tstepFA              = self%energy_exchanges(12)
      QHconv_indair_to_intwall_tstepFA                = self%energy_exchanges(13)
      QHconv_indair_to_introof_tstepFA                = self%energy_exchanges(14)
      QHconv_indair_to_intwindow_tstepFA              = self%energy_exchanges(15)
      QHconv_indair_to_intgroundfloor_tstepFA         = self%energy_exchanges(16)
      QHconv_indair_to_indoormass_tstepFA             = self%energy_exchanges(17)
      QHconv_exttankwall_to_indair_tstepFA            = self%energy_exchanges(18)
      QHconv_water_to_inttankwall_tstepFA             = self%energy_exchanges(19)
      QHconv_water_to_intvesselwall_tstepFA           = self%energy_exchanges(20)
      QHconv_extvesselwall_to_indair_tstepFA          = self%energy_exchanges(21)
      QHcond_wall_tstepFA                             = self%energy_exchanges(22)
      QHcond_roof_tstepFA                             = self%energy_exchanges(23)
      QHcond_window_tstepFA                           = self%energy_exchanges(24)
      QHcond_groundfloor_tstepFA                      = self%energy_exchanges(25)
      QHcond_ground_tstepFA                           = self%energy_exchanges(26)
      QHcond_tankwall_tstepFA                         = self%energy_exchanges(27)
      QHcond_vesselwall_tstepFA                       = self%energy_exchanges(28)
      QH_appliance_tstepFA                            = self%energy_exchanges(29)
      QH_lighting_tstepFA                             = self%energy_exchanges(30)
      QH_metabolism_tstepFA                           = self%energy_exchanges(31)
      QHwaste_heating_tstepFA                         = self%energy_exchanges(32)
      QHwaste_dhw_tstepFA                             = self%energy_exchanges(33)
      QH_ventilation_tstepFA                          = self%energy_exchanges(34)
      QHload_heating_tstepFA                          = self%energy_exchanges(35)
      QHload_cooling_tstepFA                          = self%energy_exchanges(36)
      QHload_dhw_tstepFA                              = self%energy_exchanges(37)
      QHwaste_cooling_tstepFA                         = self%energy_exchanges(38)
      Qloss_drain_tstepFA                             = self%energy_exchanges(39)
      QS_wall_tstepFA                                 = self%energy_exchanges(40)
      QS_roof_tstepFA                                 = self%energy_exchanges(41)
      QS_groundfloor_tstepFA                          = self%energy_exchanges(42)
      QS_window_tstepFA                               = self%energy_exchanges(43)
      QS_indoormass_tstepFA                           = self%energy_exchanges(44)
      QS_air_tstepFA                                  = self%energy_exchanges(45)
      QN_bldg_tstepFA      = self%QN_bldg_tstepFA
      QEC_bldg_tstepFA     = self%QEC_bldg_tstepFA
      QS_total_tstepFA     = self%QS_total_tstepFA
      QH_bldg_tstepFA      = self%QH_bldg_tstepFA
      QBAE_bldg_tstepFA    = self%QBAE_bldg_tstepFA
      QWaste_bldg_tstepFA  = self%QWaste_bldg_tstepFA
      QS_bldg_tstepFA      = self%QS_bldg_tstepFA
      QS_dhw_tstepFA       = self%QS_dhw_tstepFA
      QS_ground_tstepFA    = self%QS_ground_tstepFA
      QEC_heating_tstepFA  = self%QEC_heating_tstepFA
      QEC_cooling_tstepFA  = self%QEC_cooling_tstepFA
      QEC_dhw_tstepFA      = self%QEC_dhw_tstepFA

      Twater_tank = self%Twater_tank
      Twater_vessel = self%Twater_vessel
      Vwater_vessel = self%Vwater_vessel
      Vwater_tank = self%Vwater_tank

      !    bem_qf_1 = (/self%Qtotal_heating, self%Qtotal_cooling, self%energy_exchanges(8), &
      !                 self%Qtotal_water_tank, self%Qmetabolic_sensible, self%Qmetabolic_latent/)
      !    bem_qf_1 = bem_qf_1/float(sout%timestep)
      !    qfm_dom = bem_qf_1(5) + bem_qf_1(6)
      !    qheat_dom = bem_qf_1(1)
      !    qcool_dom = bem_qf_1(2)
      !    qfb_hw_dom = bem_qf_1(4)
      !    qfb_dom_air = 0
      !    dom_temp = self%Tair_ind - 273.15 ! [K] to deg.
      !    energyEx = self%energy_exchanges(:)/float(sout%timestep)
      !    !
      !    Qsw_transmitted_window = energyEx(1)/Area ! # transmitted solar radiation through windows [W m-2]
      !    Qsw_absorbed_window = energyEx(2)/Area ! # absorbed solar radiation by windows [W m-2]
      !    Qsw_absorbed_wallroof = energyEx(3)/Area ! #absorbed solar heat by walls [W m-2]
      !    Qlw_net_extwallroof_to_outair = energyEx(18)/Area ! # longwave radiation at external wall [W m-2]
      !    Qlw_net_extwindow_to_outair = energyEx(19)/Area ! #longwave radiation at external windows [W m-2]
      !    QStar = Qsw_transmitted_window + Qsw_absorbed_window + Qsw_absorbed_wallroof &
      !            - Qlw_net_extwallroof_to_outair - Qlw_net_extwindow_to_outair
      !    ! WRITE(*, *) 'Test: ', Qsw_transmitted_window, Qsw_absorbed_window, Qsw_absorbed_wallroof, &
      !    !  Qlw_net_extwallroof_to_outair, Qlw_net_extwindow_to_outair
      !    ! WRITE(*, *) '2: ', Qstar
      !    qinternal = (energyEx(8) + bem_qf_1(5))/Area ! #sensible internal appliance gain and sensible metabolism [W m-2]
      !    qe_cool = qcool_dom/self%coeff_performance_cooling/Area ! #energy use by cooling  [W m-2]
      !    qe_heat = qheat_dom/self%heating_efficiency_air/Area ! #energy use by heating [W m-2]
      !    QEC = qinternal + qe_cool + qe_heat ! # [W m-2] , Notice: energy use by hot water has not been added yet
      !    Qconv_extwindow_to_outair = energyEx(21)/Area ! #convection at windows [W m-2]
      !    Qconv_extwallroof_to_outair = energyEx(20)/Area ! #convection at wall [W m-2]
      !    QH = Qconv_extwallroof_to_outair + Qconv_extwindow_to_outair ! #[W m-2]
      !    qs = energyEx(23)/Area ! #heat storage/release by building fabric and indoor air  [W m-2]
      !    Qcond_ground = energyEx(17)/Area ! #conduction to external ground [W m-2], if assume ground floor is close to isolated, this flux should be close to 0
      !    QS = qs + Qcond_ground ! #[W m-2]
      !    Q_ventilation = energyEx(9)/Area ! #ventilation and infiltration
      !    QBAE = -Q_ventilation ! #[W m-2]
      !    q_waste = energyEx(22)/Area ! # waste heat from cooling  include energy consumption
      !    QWaste = q_waste ! #[W m-2]
      !    Textwallroof = self%Textwallroof ! # external surface temperature of wall [K]
      !    Tintwallroof = self%Tintwallroof ! # internal surface temperature of wall [K]
      !    Textwindow = self%t_ext_window ! # external surface temperature of window [K]
      !    Tintwindow = self%t_int_window ! # internal surface temperature of window [K]
      !    Tair_ind = self%Tair_ind ! # Indoor air temperature [K]
   END DO
   ! self%qfm_dom = qfm_dom
   ! self%qheat_dom = qheat_dom
   ! self%qcool_dom = qcool_dom
   ! self%qfb_hw_dom = qfb_hw_dom
   ! self%dom_temp = dom_temp
   ! self%QStar = QStar
   ! self%QEC = QEC
   ! self%QH = QH
   ! self%QS = QS
   ! self%QBAE = QBAE
   ! self%QWaste = QWaste
   ! self%flginit = 1
   RETURN
END SUBROUTINE suewsstebbscouple
SUBROUTINE timeStepCalculation(self, air, Tair_out, Tair_out_bh, Tair_out_hbh, Tground_deep, Tsurf, &
                               density_air_out, cp_air_out, &
                               Qsw_dn_extroof, Qsw_dn_extwall, &
                               Qlw_dn_extwall, Qlw_dn_extroof, &
                               timestep, resolution, datetimeLine &
                              !  flginit &
                               )
   USE module_phys_stebbs_precision
   USE module_phys_stebbs_couple, ONLY: outdoor_air_coupling
   USE module_ctrl_type, ONLY: STEBBS_BLDG
   IMPLICIT NONE
   TYPE(outdoor_air_coupling), INTENT(INOUT) :: air
   INTEGER :: timestep, resolution
   ! INTEGER, INTENT(in) :: flginit
   REAL(KIND(1D0)) :: Tair_out, Tair_out_bh, Tair_out_hbh, Tground_deep, Tsurf, density_air_out, &
                      cp_air_out, Qsw_dn_extroof, Qsw_dn_extwall, &
                      Qlw_dn_extwall, Qlw_dn_extroof
   REAL(KIND(1D0)), DIMENSION(5), INTENT(in) :: datetimeLine
   TYPE(STEBBS_BLDG) :: self
   ! Local variables to hold computed flow rates:
   ! tstep WRITES to flowrate_water_supply and flowrate_water_drain
   ! (lines 1870/1874), so passing an expression directly is UB
   ! (gfortran 14 creates a read-only temporary -> SIGSEGV).
   REAL(KIND(1D0)) :: local_flowrate_supply, local_flowrate_drain
   local_flowrate_supply = self%flowrate_water_supply * self%frac_hotwater
   local_flowrate_drain = self%flowrate_water_supply * self%frac_hotwater
   CALL tstep( &
      ! flginit,
      datetimeLine, air, Tair_out, Tair_out_bh, Tair_out_hbh, Tground_deep, Tsurf, &
      density_air_out, cp_air_out, &
      Qsw_dn_extroof, Qsw_dn_extwall, &
      Qlw_dn_extwall, Qlw_dn_extroof, &
      self%witar(1), self%witar(2), self%witar(3), &
      self%waTAR(1), self%waTAR(2), self%waTAR(3), &
      self%roofTAR(1), self%roofTAR(2), self%roofTAR(3), &
      self%height_building, self%ratio_window_wall, self%thickness_wall, self%thickness_roof, &
      self%thickness_groundfloor, self%depth_ground, self%thickness_window, &
      self%h_o(1), self%h_o(2), self%h_o(3), &
      self%h_i(1), self%h_i(2), self%h_i(3), self%h_i(4), self%h_i(5),&
      self%conductivity_wall, self%conductivity_roof, self%conductivity_groundfloor, &
      self%conductivity_window, self%conductivity_ground, &
      self%density_wall, self%density_roof, self%density_groundfloor, &
      self%density_window, self%density_indoormass, self%density_air_ind, &
      self%cp_wall, self%cp_roof, self%cp_groundfloor, self%cp_window, &
      self%cp_indoormass, self%cp_air_ind, &
   self%emissivity_extwall, self%emissivity_extroof, self%emissivity_intwall, self%emissivity_introof, self%emissivity_indoormass, &
      self%emissivity_extwindow, self%emissivity_intwindow, &
      self%window_transmissivity, self%window_absorptivity, self%window_reflectivity, &
      self%wall_transmissivity_state, self%wall_absorptivity, self%wall_reflectivity, &
      self%roof_transmissivity_state, self%roof_absorptivity, self%roof_reflectivity, &
      self%internal_shading, self%reduction_factor_shading, &
      self%temperature_threshold_shading, self%radiation_threshold_shading, &
      self%occupants_state, self%metabolic_rate, self%ratio_metabolic_latent_sensible, &
      self%appliance_power_rating, self%lighting_power_rating,&
      self%maxheatingpower_air, self%heating_efficiency_air, self%destination_waste_heat, &
      self%fraction_convective_heating, &
      self%maxcoolingpower_air, self%coeff_performance_cooling, &
      self%Vair_ind, self%ventilation_rate, self%a_wall, self%a_roof, &
      self%v_wall, self%v_roof, self%a_footprint, self%v_ground_floor, &
      self%a_window, self%v_window, self%wall_surface_active, self%window_surface_active, &
      self%v_indoor_mass, self%a_indoor_mass, &
      self%Tair_ind, self%t_indoor_mass, self%t_int_wall, self%t_int_roof, self%t_ext_wall, self%t_ext_roof, &
      self%t_int_window, self%t_ext_window, self%t_int_ground_floor, self%t_ext_ground_floor, &
      self%ts, &
      timestep, resolution, &
      self%Twater_tank, self%Tintwall_tank, &
      self%Textwall_tank, self%thickness_tankwall, self%Tincomingwater_tank, &
      self%Vwater_tank, self%Asurf_tank, self%Vwall_tank, self%setTwater_tank, &
      self%Twater_vessel, self%Tintwall_vessel, self%Textwall_vessel, &
      self%thickness_wall_vessel, self%Vwater_vessel, self%Awater_vessel, &
      self%Vwall_vessel, local_flowrate_supply, local_flowrate_drain, &
      self%cp_water, self%cp_wall_tank, self%cp_wall_vessel, &
      self%density_water, self%density_wall_tank, self%density_wall_vessel, &
      self%BVF_tank, self%MVF_tank, self%conductivity_wall_tank, &
      self%conv_coeff_intwall_tank, self%conv_coeff_extwall_tank, &
      self%emissivity_extwall_tank, self%conductivity_wall_vessel, &
      self%conv_coeff_intwall_vessel, self%conv_coeff_extwall_vessel, &
      self%emissivity_extwall_vessel, self%HeatingPower_DHW, &
      self%heating_efficiency_water, &
      !self%minVwater_vessel, self%maxVwater_vessel, &
      self%weighting_factor_heatcapacity_wall, self%weighting_factor_heatcapacity_roof, &
      !
      ! Output only variables
      !
      self%energy_exchanges(1),  & !Qsw_transmitted_window_tstepFA
      self%energy_exchanges(2),  & !Qsw_absorbed_window_tstepFA
      self%energy_exchanges(3),  & !Qsw_absorbed_wall_tstepFA
      self%energy_exchanges(4),  & !Qsw_absorbed_roof_tstepFA
      self%energy_exchanges(5),  & !Qlw_net_wall_tstepFA
      self%energy_exchanges(6),  & !Qlw_net_roof_tstepFA
      self%energy_exchanges(7),  & !Qlw_net_window_tstepFA
      self%energy_exchanges(8),  & !Qlw_net_exttankwall_to_indoormass_tstepFA
      self%energy_exchanges(9),  & !Qlw_net_extvesselwall_to_indoormass_tstepFA
      self%energy_exchanges(10), & !QHconv_extwall_to_outair_tstepFA
      self%energy_exchanges(11), & !QHconv_extroof_to_outair_tstepFA
      self%energy_exchanges(12), & !QHconv_extwindow_to_outair_tstepFA
      self%energy_exchanges(13), & !QHconv_indair_to_intwall_tstepFA
      self%energy_exchanges(14), & !QHconv_indair_to_introof_tstepFA
      self%energy_exchanges(15), & !QHconv_indair_to_intwindow_tstepFA
      self%energy_exchanges(16), & !QHconv_indair_to_intgroundfloor_tstepFA
      self%energy_exchanges(17), & !QHconv_indair_to_indoormass_tstepFA
      self%energy_exchanges(18), & !QHconv_exttankwall_to_indair_tstepFA
      self%energy_exchanges(19), & !QHconv_water_to_inttankwall_tstepFA
      self%energy_exchanges(20), & !QHconv_water_to_intvesselwall_tstepFA
      self%energy_exchanges(21), & !QHconv_extvesselwall_to_indair_tstepFA
      self%energy_exchanges(22), & !QHcond_wall_tstepFA
      self%energy_exchanges(23), & !QHcond_roof_tstepFA
      self%energy_exchanges(24), & !QHcond_window_tstepFA
      self%energy_exchanges(25), & !QHcond_groundfloor_tstepFA
      self%energy_exchanges(26), & !QHcond_ground_tstepFA
      self%energy_exchanges(27), & !QHcond_tankwall_tstepFA
      self%energy_exchanges(28), & !QHcond_vesselwall_tstepFA
      self%energy_exchanges(29), & !QH_appliance_tstepFA
      self%energy_exchanges(30), & !QH_lighting_tstepFA
      self%energy_exchanges(31), & !QH_metabolism_tstepFA
      self%energy_exchanges(32), & !QHwaste_heating_tstepFA
      self%energy_exchanges(33), & !QHwaste_dhw_tstepFA
      self%energy_exchanges(34), & !QH_ventilation_tstepFA
      self%energy_exchanges(35), & !QHload_heating_tstepFA
      self%energy_exchanges(36), & !QHload_cooling_tstepFA
      self%energy_exchanges(37), & !QHload_dhw_tstepFA
      self%energy_exchanges(38), & !QHwaste_cooling_tstepFA
      self%energy_exchanges(39), & !Qloss_drain_tstepFA
      self%energy_exchanges(40), & !QS_wall_tstepFA
      self%energy_exchanges(41), & !QS_roof_tstepFA
      self%energy_exchanges(42), & !QS_groundfloor_tstepFA
      self%energy_exchanges(43), & !QS_window_tstepFA
      self%energy_exchanges(44), & !QS_indoormass_tstepFA
      self%energy_exchanges(45), & !QS_air_tstepFA
      self%QN_bldg_tstepFA, & ! QN_bldg_tstepFA
      self%QEC_bldg_tstepFA, & ! QEC_bldg_tstepFA
      self%QS_total_tstepFA, & ! QS_total_tstepFA
      self%QH_bldg_tstepFA, & ! QH_bldg_tstepFA
      self%QBAE_bldg_tstepFA, & ! QBAE_bldg_tstepFA
      self%QWaste_bldg_tstepFA, & ! QWaste_bldg_tstepFA
      self%QS_bldg_tstepFA, & ! QS_bldg_tstepFA
      self%QS_dhw_tstepFA, & ! QS_dhw_tstepFA
      self%QS_ground_tstepFA, & ! QS_ground_tstepFA
      self%QEC_heating_tstepFA, & ! QEC_heating_tstepFA
      self%QEC_cooling_tstepFA, & ! QEC_cooling_tstepFA
      self%QEC_dhw_tstepFA) ! QEC_dhw_tstepFA
   RETURN
END SUBROUTINE timeStepCalculation

SUBROUTINE tstep( &
   ! flginit,
   datetimeLine, air, Tair_out, Tair_out_bh, Tair_out_hbh, Tground_deep, Tsurf, &
   density_air_out, cp_air_out, &
   Qsw_dn_extroof, Qsw_dn_extwall, &
   Qlw_dn_extwall, Qlw_dn_extroof, &
   winT, winA, winR, walT, walA, walR, roofT, roofA, roofR, &
   height_building, ratio_window_wall, thickness_wall, thickness_roof, &
   thickness_groundfloor, depth_ground, thickness_window, &
   conv_coeff_extwall, conv_coeff_extroof, conv_coeff_extwindow, &
   conv_coeff_intwall, conv_coeff_introof, conv_coeff_intwindow, &
   conv_coeff_intgroundfloor, conv_coeff_indoormass, &
   conductivity_wall, conductivity_roof, conductivity_groundfloor, &
   conductivity_window, conductivity_ground, & 
   density_wall, density_roof, density_groundfloor, &
   density_window, density_indoormass, density_air_ind, &
   cp_wall, cp_roof, cp_groundfloor, cp_window, cp_indoormass, cp_air_ind, &
   emissivity_extwall, emissivity_extroof, emissivity_intwall, emissivity_introof, emissivity_indoormass, &
   emissivity_extwindow, emissivity_intwindow, &
   windowTransmissivity, windowAbsorbtivity, windowReflectivity, &
   wallTransmisivity, wallAbsorbtivity, wallReflectivity, &
   roofTransmisivity, roofAbsorbtivity, roofReflectivity, &
   internal_shading, reduction_factor_shading, &
   temperature_threshold_shading, radiation_threshold_shading, &
   occupants, metabolic_rate, ratio_metabolic_latent_sensible, &
   appliance_power_rating, lighting_power_rating, &
   maxheatingpower_air, heating_efficiency_air, destination_waste_heat, &
   fraction_convective_heating, &
   maxcoolingpower_air, coeff_performance_cooling, &
   Vair_ind, ventilation_rate, Awall, Aroof, &
   Vwall, Vroof, Afootprint, Vgroundfloor, &
   Awindow, Vwindow, wall_surface_active, window_surface_active, &
   Vindoormass, Aindoormass, &
   Tair_ind, Tindoormass, Tintwall, Tintroof, Textwall, Textroof, & !IO
   Tintwindow, Textwindow, Tintgroundfloor, Textgroundfloor, & !IO
   Ts, & !IO
   !  Ts(1), Ts(2),                                                          &
   timestep, resolution, &
   Twater_tank, Tintwall_tank, & !IO
   Textwall_tank, thickness_tankwall, Tincomingwater_tank, & !IO
   Vwater_tank, Asurf_tank, Vwall_tank, setTwater_tank, & !IO
   Twater_vessel, Tintwall_vessel, Textwall_vessel, & !IO
   thickness_wall_vessel, Vwater_vessel, Awater_vessel, & !IO
   Vwall_vessel, flowrate_water_supply, flowrate_water_drain, &
   cp_water, cp_wall_tank, cp_wall_vessel, &
   density_water, density_wall_tank, density_wall_vessel, &
   BVF_tank, MVF_tank, conductivity_wall_tank, &
   conv_coeff_intwall_tank, conv_coeff_extwall_tank, &
   emissivity_extwall_tank, conductivity_wall_vessel, &
   conv_coeff_intwall_vessel, conv_coeff_extwall_vessel, &
   emissivity_extwall_vessel, maxheatingpower_water, &
   heating_efficiency_water, &
   !minVwater_vessel, maxVwater_vessel, &
   weighting_factor_heatcapacity_wall, weighting_factor_heatcapacity_roof, &
   !
   ! Output only variables
   !
   Qsw_transmitted_window_tstepFA, & !EE(1)
   Qsw_absorbed_window_tstepFA, & !EE(2)
   Qsw_absorbed_wall_tstepFA, & !EE(3)
   Qsw_absorbed_roof_tstepFA, & !EE(4)
   Qlw_net_wall_tstepFA, & !EE(5)
   Qlw_net_roof_tstepFA, & !EE(6)
   Qlw_net_window_tstepFA, & !EE(7)
   Qlw_net_exttankwall_to_indoormass_tstepFA, & !EE(8)
   Qlw_net_extvesselwall_to_indoormass_tstepFA, & !EE(9)
   QHconv_extwall_to_outair_tstepFA, & !EE(10)
   QHconv_extroof_to_outair_tstepFA, & !EE(11)
   QHconv_extwindow_to_outair_tstepFA, & !EE(12)
   QHconv_indair_to_intwall_tstepFA, & !EE(13)
   QHconv_indair_to_introof_tstepFA, & !EE(14)
   QHconv_indair_to_intwindow_tstepFA, & !EE(15)
   QHconv_indair_to_intgroundfloor_tstepFA, & !EE(16)
   QHconv_indair_to_indoormass_tstepFA, & !EE(17)
   QHconv_exttankwall_to_indair_tstepFA, & !EE(18)
   QHconv_water_to_inttankwall_tstepFA, & !EE(19)
   QHconv_water_to_intvesselwall_tstepFA, & !EE(20)
   QHconv_extvesselwall_to_indair_tstepFA, & !EE(21)
   QHcond_wall_tstepFA, & !EE(22)
   QHcond_roof_tstepFA, & !EE(23)
   QHcond_window_tstepFA, & !EE(24)
   QHcond_groundfloor_tstepFA, & !EE(25)
   QHcond_ground_tstepFA, & !EE(26)
   QHcond_tankwall_tstepFA, & !EE(27)
   QHcond_vesselwall_tstepFA, & !EE(28)
   QH_appliance_tstepFA, & !EE(29)
   QH_lighting_tstepFA, & !EE(30)
   QH_metabolism_tstepFA, & !EE(31)
   QHwaste_heating_tstepFA, & !EE(32)
   QHwaste_dhw_tstepFA, & !EE(33)
   QH_ventilation_tstepFA, & !EE(34)
   QHload_heating_tstepFA, & !EE(35)
   QHload_cooling_tstepFA, & !EE(36)
   QHload_dhw_tstepFA, & !EE(37)
   QHwaste_cooling_tstepFA, & !EE(38)
   Qloss_drain_tstepFA, & !EE(39)
   QS_wall_tstepFA, & !EE(40)
   QS_roof_tstepFA, & !EE(41)
   QS_groundfloor_tstepFA, & !EE(42)
   QS_window_tstepFA, & !EE(43)
   QS_indoormass_tstepFA, & !EE(44)
   QS_air_tstepFA, & !EE(45)

   QN_bldg_tstepFA, &
   QEC_bldg_tstepFA, &
   QS_total_tstepFA, &
   QH_bldg_tstepFA, &
   QBAE_bldg_tstepFA, &
   QWaste_bldg_tstepFA, &
   QS_bldg_tstepFA, &
   QS_dhw_tstepFA, &
   QS_ground_tstepFA, &
   QEC_heating_tstepFA, &
   QEC_cooling_tstepFA, &
   QEC_dhw_tstepFA) 
   USE module_phys_stebbs_precision
   USE module_phys_stebbs_func
   USE module_phys_stebbs_couple, ONLY: outdoor_air_coupling
   USE module_ctrl_const_physconst, ONLY: C2K
   IMPLICIT NONE
   ! INTEGER, INTENT(in) :: flginit
   REAL(KIND(1D0)), DIMENSION(5), INTENT(in) :: datetimeLine
   TYPE(outdoor_air_coupling), INTENT(INOUT) :: air ! outdoor air temperature solved with the building storage
   REAL(KIND(1D0)) :: UA_bh, UA_hbh ! heat conductance between outdoor air at each height and the building [W K-1]
   REAL(KIND(1D0)) :: QS_no_outair ! building storage heat flux without the exchange with outdoor air [W]
   REAL(KIND(1D0)) :: QS_ref ! building storage heat flux with the outdoor air at forcing temperature [W]
   REAL(KIND(1D0)) :: Tair_out_bh_tstepTotal, Tair_out_hbh_tstepTotal ! time integrals of the outdoor air temperature [K s]
   INTEGER :: i
   REAL(KIND(1D0)) :: Tair_out, Tair_out_bh, Tair_out_hbh, Tground_deep, Tsurf, &
                      density_air_out, cp_air_out, Qsw_dn_extroof, &
                      Qsw_dn_extwall, Qlw_dn_extwall, Qlw_dn_extroof
   REAL(KIND(1D0)) :: Twater_tank, & ! Water temperature in Hot Water Tank [K]
                      Tintwall_tank, & ! Hot water tank internal wall temperature [K]
                      Textwall_tank ! Hot water tank external wall temperature [K]
   REAL(KIND(1D0)) :: dTwater_tank, dTintwall_tank, dTextwall_tank
   REAL(KIND(1D0)) :: thickness_tankwall ! Hot water tank wall thickness [m]
   REAL(KIND(1D0)) :: Tincomingwater_tank ! Water temperature of Water coming into the Water Tank [K]
   REAL(KIND(1D0)) :: Vwater_tank, & ! Volume of Water in Hot Water Tank [m3]
                      Asurf_tank, & ! Surface Area of Hot Water Tank [m2]
                      Vwall_tank, & ! Wall volume of Hot Water Tank [m3]
                      setTwater_tank ! Water Tank setpoint temperature [K]
   REAL(KIND(1D0)) :: Twater_vessel, & ! Water temperature of water held in use in Building [K]
                      Tintwall_vessel, & ! Hot water tank internal wall temperature [K]
                      Textwall_vessel ! Hot water tank external wall temperature [K]
   REAL(KIND(1D0)) :: dTwater_vessel, dTintwall_vessel, dTextwall_vessel
   REAL(KIND(1D0)) :: thickness_wall_vessel ! DHW vessels wall thickness [m]
   REAL(KIND(1D0)) :: Vwater_vessel ! Volume of water held in use in building [m3]
   REAL(KIND(1D0)) :: dVwater_vessel
   REAL(KIND(1D0)) :: Awater_vessel, & ! Surface Area of Hot Water in Vessels in Building [m2]
                      Vwall_vessel, & ! Wall volume of Hot water Vessels in Building [m3]
                      flowrate_water_supply, & ! Hot Water Flow Rate [m3 s-1]
                      flowrate_water_drain ! Draining of Domestic Hot Water held in building [m3 s-1]
   REAL(KIND(1D0)) :: cp_water, & ! Specific Heat Capacity of Domestic Hot Water [J kg-1 K-1]
                      cp_wall_tank, & ! Specific Heat Capacity of Hot Water Tank wall [J kg-1 K-1]
                      cp_wall_vessel ! Specific Heat Capacity of Vessels containing DHW in use in Building [J kg-1 K-1]
   REAL(KIND(1D0)) :: density_water, & ! Density of water [kg m-3]
                      density_wall_tank, & ! Density of hot water tank wall [kg m-3]
                      density_wall_vessel ! Density of vessels containing DHW in use in buildings [kg m-3]
   REAL(KIND(1D0)) :: BVF_tank, & ! water tank - building wall view factor [-]
                      MVF_tank! water tank - building internal mass view factor [-]
   REAL(KIND(1D0)) :: conductivity_wall_tank, & ! Effective Wall conductivity of the Hot Water Tank [W m-1 K-1]
                      conv_coeff_intwall_tank, & ! Effective Internal Wall convection coefficient of the Hot Water Tank [W m-2 K-1]
                      conv_coeff_extwall_tank, & ! Effective External Wall convection coefficient of the Hot Water Tank [W m-2 K-1]
                      emissivity_extwall_tank, & ! Effective External Wall emissivity of the Hot Water Tank [-]
                      conductivity_wall_vessel, & ! Effective Conductivity of vessels containing DHW in use in Building [W m-1 K-1]
                      conv_coeff_intwall_vessel, & ! Effective Internal Wall convection coefficient of the Vessels holding DHW in use in Building [W m-2 K-1]
                      conv_coeff_extwall_vessel, & ! Effective Enternal Wall convection coefficient of the Vessels holding DHW in use in Building [W m-2 K-1]
                      emissivity_extwall_vessel ! Effective External Wall emissivity of hot water being used within building [-]
   REAL(KIND(1D0)) :: maxheatingpower_water, & ! [deg C]
                      heating_efficiency_water ! [-]
   REAL(KIND(1D0)) :: winT, & ! // window transmisivity [-]
                      winA, & ! // window absorptivity [-]
                      winR, & ! // window reflectivity [-]
                      walT, & ! // wall transmisivity [-]
                      walA, & ! // wall absorptivity [-]
                      walR, & ! // wall reflectivity [-]
                 roofT, & ! // roof transmisivity [-]
                 roofA, & ! // roof absorptivity [-]
                 roofR ! // roof reflectivity [-]
   INTEGER, INTENT(IN) :: internal_shading ! Internal window shading mode [-]
   INTEGER, INTENT(IN) :: destination_waste_heat ! Space-heating waste-heat destination: 0 indoor, 1 outdoor [-]
   REAL(KIND(1D0)), INTENT(IN) :: fraction_convective_heating ! Fraction of useful heating delivered to indoor air [-]
   REAL(KIND(1D0)), INTENT(IN) :: reduction_factor_shading, & ! Active transmitted fraction [-]
                                  temperature_threshold_shading, & ! Indoor-air threshold [degC]
                                  radiation_threshold_shading ! Wall/window shortwave threshold [W m-2]
   REAL(KIND(1D0)) :: QHload_heating_tstepTotal, & ! // currently only sensible but this needs to be  split into sensible and latent heat components
                      QHload_cooling_tstepTotal, & ! // currently only sensible but this needs to be  split into sensible and latent heat components
                      QHload_dhw_tstepTotal, & ! total heat input into water of hot water tank over simulation, hence do not equate to zero
                      QHwaste_dhw_tstepTotal
   REAL(KIND(1D0)) :: height_building, ratio_window_wall, & ! [m], [-]
                      thickness_wall, thickness_roof, thickness_groundfloor, depth_ground, thickness_window, & ! [m] [m], [m], [m], [m]
                      !    //float height_building, width, depth, ratio_window_wall, thickness_wallroof, thickness_groundfloor, depth_ground, thickness_window;
                      conv_coeff_intwall, conv_coeff_introof, conv_coeff_indoormass, & ! [W m-2 K-1], [W m-2 K-1], [W m-2 K-1]
                      conv_coeff_intgroundfloor, conv_coeff_intwindow, & ! [W m-2 K-1], [W m-2 K-1]
                      conv_coeff_extwall, conv_coeff_extroof, conv_coeff_extwindow, & ! [W m-2 K-1], [W m-2 K-1], [W m-2 K-1]
                      conductivity_wall, conductivity_roof, conductivity_groundfloor, & ! [W m-1 K-1], [W m-1 K-1],[W m-1 K-1]
                      conductivity_window, conductivity_ground, & ! [W m-1 K-1], [W m-1 K-1]
                      density_wall, density_roof, density_groundfloor, density_window, & ! [kg m-3], [kg m-3], [kg m-3], [kg m-3]
                      density_indoormass, density_air_ind, & ! [kg m-3], [kg m-3]
                      cp_wall, cp_roof, cp_groundfloor, cp_window, & ! [J kg-1 K-1], [J kg-1 K-1], [J kg-1 K-1], [J kg-1 K-1]
                      cp_indoormass, cp_air_ind, & ! [J kg-1 K-1], [J kg-1 K-1]
                      emissivity_extwall, emissivity_extroof, emissivity_intwall, emissivity_introof, & ! [-], [-] [-], [-]
                      emissivity_indoormass, emissivity_extwindow, emissivity_intwindow, & ! [-], [-], [-]
                      windowTransmissivity, windowAbsorbtivity, windowReflectivity, & ! [-], [-], [-]
                      wallTransmisivity, wallAbsorbtivity, wallReflectivity, & ! [-], [-], [-]
                 roofTransmisivity, roofAbsorbtivity, roofReflectivity ! [-], [-], [-]
   REAL(KIND(1D0)) :: occupants! Number of occupants [-]
   LOGICAL :: internal_shading_active
   REAL(KIND(1D0)) :: metabolic_rate, ratio_metabolic_latent_sensible, & ! [W], [-]
                      appliance_power_rating, lighting_power_rating ! [W]
   REAL(KIND(1D0)) :: maxheatingpower_air, heating_efficiency_air, & ! [W], [-]
                      maxcoolingpower_air, coeff_performance_cooling, & ! [W], [-]
                      Vair_ind, ventilation_rate, & ! Fixed at begining to have no natural ventilation.
                      Awall, Vwall, & ! [m2], [m3]
                 Aroof, Vroof, & ! [m2], [m3]
                      Afootprint, Vgroundfloor, & ! [m2], [m3]
                      Awindow, Vwindow, & ! [m2], [m3]
                      Vindoormass, Aindoormass ! Internal mass volume and prescribed exchange area [m3], [m2]
   LOGICAL, INTENT(IN) :: wall_surface_active, window_surface_active
   REAL(KIND(1D0)) :: Tair_ind, Tindoormass, Tintwall, Tintroof, Textwall, Textroof, & ! [K], [K], [K], [K], [K], [K]
                      Tintwindow, Textwindow, Tintgroundfloor, Textgroundfloor ! [K], [K], [K], [K]
   REAL(KIND(1D0)) :: dTair_ind, dTindoormass, dTintwall, dTintroof, & ! [K], [K], [K]
                      dTextwall, dTextroof, dTintwindow, dTextwindow, & ! [K], [K], [K], [K]
                      dTintgroundfloor, dTextgroundfloor ! [K], [K]
   REAL(KIND(1D0)) :: QHconv_water_to_inttankwall, & ! heat flux to internal wall of hot water tank
                      QHconv_exttankwall_to_indair, & ! convective heat flux to external wall of hot water tank
                      Qlw_net_exttankwall_to_indoormass, & ! radiative heat flux to external wall of hot water tank
                      QHcond_tankwall, & ! heat flux through wall of hot water tank
                      QHconv_water_to_intvesselwall, & ! heat flux to internal wall of vessels holding DHW in use in building
                      QHcond_vesselwall, & ! heat flux through wall of vessels holding DHW in use in building
                      QHconv_extvesselwall_to_indair, & ! convective heat flux to external wall of vessels holding DHW in use in building
                      Qlw_net_extvesselwall_to_wall, &
                      Qlw_net_extvesselwall_to_indoormass, & ! radiative heat flux to external wall of vessels holding DHW in use in building
                      Qloss_drain, & ! Heat loss as water held in use in building drains to sewer [W]
                      QHwaste_dhw ! additional heat release from efficieny losses/gains of heating hot water

   REAL(KIND(1D0)) :: Qtotal_net_water_tank, Qtotal_net_intwall_tank, &
                      Qtotal_net_extwall_tank, Qtotal_net_water_vessel, &
                      Qtotal_net_intwall_vessel, Qtotal_net_extwall_vessel
   REAL(KIND(1D0)) :: qhwt_timestep
   REAL(KIND(1D0)) :: VARatio_water_vessel
   !REAL(KIND(1D0)) :: minVwater_vessel
   !REAL(KIND(1D0)) :: maxVwater_vessel
   REAL(KIND(1D0)) :: weighting_factor_heatcapacity_wall, weighting_factor_heatcapacity_roof
   REAL(KIND(1D0)), DIMENSION(2) :: Ts ! Heating and Cooling setpoint temperature (K)s, respectively
   REAL(KIND(1D0)), DIMENSION(2) :: Qm ! Metabolic heat, sensible(1) and latent(2)
   INTEGER :: timestep, resolution
   REAL(KIND(1D0)) :: Qf_ground_timestep, &
                 QHload_heating_timestep, &
                 QHload_cooling_timestep
   REAL(KIND(1D0)) :: Qsw_transmitted_window, Qsw_absorbed_window, Qsw_absorbed_wall, Qsw_absorbed_roof, &
     QHconv_indair_to_indoormass, Qlw_net_intwall_to_allotherindoorsurfaces, Qlw_net_introof_to_allotherindoorsurfaces, &
                      Qlw_net_intwindow_to_allotherindoorsurfaces, Qlw_net_intgroundfloor_to_allotherindoorsurfaces
   REAL(KIND(1D0)) :: QH_appliance, QH_lighting, QH_ventilation, QHconv_indair_to_intwall, QHconv_indair_to_introof, &
                      QHconv_indair_to_intwindow, QHconv_indair_to_intgroundfloor
   REAL(KIND(1D0)) :: QHwaste_heating, QHwaste_heating_to_indoor, &
                      QHcond_wall, QHcond_roof, QHcond_window, &
                      QHcond_groundfloor, QHcond_ground
   REAL(KIND(1D0)) :: QH_heating_to_indair, QH_heating_to_indoormass, QH_heating_to_intwall
   REAL(KIND(1D0)) :: Qlw_net_wall, Qlw_net_roof, Qlw_net_window, &
                      QHconv_extwall_to_outair, QHconv_extroof_to_outair, QHconv_extwindow_to_outair
   REAL(KIND(1D0)) :: QS_bldg, QS_wall, QS_roof, QS_groundfloor, QS_window, QS_indoormass, QS_air
   REAL(KIND(1D0)) :: Qsw_transmitted_window_tstepTotal, &
                                     Qsw_absorbed_window_tstepTotal, &
                                     Qsw_absorbed_wall_tstepTotal, &
                                Qsw_absorbed_roof_tstepTotal, &
                                     QHconv_indair_to_indoormass_tstepTotal, &
                                     Qlw_net_intwall_to_allotherindoorsurfaces_tstepTotal, &
                                Qlw_net_introof_to_allotherindoorsurfaces_tstepTotal, &
                                     Qlw_net_intwindow_to_allotherindoorsurfaces_tstepTotal, &
                                     Qlw_net_intgroundfloor_to_allotherindoorsurfaces_tstepTotal
   REAL(KIND(1D0)) :: QH_appliance_tstepTotal, QH_lighting_tstepTotal,&
                                     QH_ventilation_tstepTotal, &
                                     QHconv_indair_to_intwall_tstepTotal, &
                                QHconv_indair_to_introof_tstepTotal, &
                                     QHconv_indair_to_intwindow_tstepTotal, &
                                     QHconv_indair_to_intgroundfloor_tstepTotal
   REAL(KIND(1D0)) :: QHwaste_heating_tstepTotal, &
                                     QHcond_wall_tstepTotal, &
                                QHcond_roof_tstepTotal, &
                                     QHcond_window_tstepTotal, &
                                     QHcond_groundfloor_tstepTotal, &
                                     QHcond_ground_tstepTotal, &
                                     QHcond_tankwall_tstepTotal, &
                                     QHcond_vesselwall_tstepTotal
   REAL(KIND(1D0)) :: Qlw_net_wall_tstepTotal, &
                                Qlw_net_roof_tstepTotal, &
                                     Qlw_net_window_tstepTotal, &
                                     QHconv_extwall_to_outair_tstepTotal, &
                                QHconv_extroof_to_outair_tstepTotal, &
                                     QHconv_extwindow_to_outair_tstepTotal
   REAL(KIND(1D0)) :: QHwaste_cooling_tstepTotal, &
                                     QH_metabolism_tstepTotal, &
                                     QE_metabolism_tstepTotal
   REAL(KIND(1D0)) :: QS_bldg_tstepTotal, QS_wall_tstepTotal, QS_roof_tstepTotal, &
                     QS_groundfloor_tstepTotal, QS_window_tstepTotal, QS_indoormass_tstepTotal, QS_air_tstepTotal
   REAL(KIND(1D0)) :: Qloss_drain_tstepTotal, &
                        Qlw_net_exttankwall_to_indoormass_tstepTotal, Qlw_net_extvesselwall_to_indoormass_tstepTotal, &
                        QHconv_exttankwall_to_indair_tstepTotal, QHconv_water_to_inttankwall_tstepTotal, &
                        QHconv_water_to_intvesselwall_tstepTotal, QHconv_extvesselwall_to_indair_tstepTotal

   !normalised output
   REAL(KIND(1D0)), INTENT(inout) :: Qsw_transmitted_window_tstepFA, &
                                    Qsw_absorbed_window_tstepFA, &
                                    Qsw_absorbed_wall_tstepFA, &
                                    Qsw_absorbed_roof_tstepFA, &
                                    Qlw_net_wall_tstepFA, &
                                    Qlw_net_roof_tstepFA, &
                                    Qlw_net_window_tstepFA, &
                                    Qlw_net_exttankwall_to_indoormass_tstepFA, &
                                    Qlw_net_extvesselwall_to_indoormass_tstepFA, &
                                    QHconv_extwall_to_outair_tstepFA, &
                                    QHconv_extroof_to_outair_tstepFA, &
                                    QHconv_extwindow_to_outair_tstepFA, &
                                    QHconv_indair_to_intwall_tstepFA, &
                                    QHconv_indair_to_introof_tstepFA, &
                                    QHconv_indair_to_intwindow_tstepFA, &
                                    QHconv_indair_to_intgroundfloor_tstepFA, &
                                    QHconv_indair_to_indoormass_tstepFA, &
                                    QHconv_exttankwall_to_indair_tstepFA, &
                                    QHconv_water_to_inttankwall_tstepFA, &
                                    QHconv_water_to_intvesselwall_tstepFA, &
                                    QHconv_extvesselwall_to_indair_tstepFA, &
                                    QHcond_wall_tstepFA, &
                                    QHcond_roof_tstepFA, &
                                    QHcond_window_tstepFA, &
                                    QHcond_groundfloor_tstepFA, &
                                    QHcond_ground_tstepFA, &
                                    QHcond_tankwall_tstepFA, &
                                    QHcond_vesselwall_tstepFA, &
                                    QH_appliance_tstepFA, &
                                    QH_lighting_tstepFA, &
                                    QH_metabolism_tstepFA, &
                                    QHwaste_heating_tstepFA, &
                                    QHwaste_dhw_tstepFA, &
                                    QH_ventilation_tstepFA, &
                                    QHload_heating_tstepFA, &
                                    QHload_cooling_tstepFA, &
                                    QHload_dhw_tstepFA, &
                                    QHwaste_cooling_tstepFA, &
                                    Qloss_drain_tstepFA, &
                                    QS_wall_tstepFA, &
                                    QS_roof_tstepFA, &
                                    QS_groundfloor_tstepFA, &
                                    QS_window_tstepFA, &
                                    QS_indoormass_tstepFA, &
                                    QS_air_tstepFA, &
                                    QN_bldg_tstepFA, &
                                    QEC_bldg_tstepFA, &
                                    QS_total_tstepFA, &
                                    QH_bldg_tstepFA, &
                                    QBAE_bldg_tstepFA, &
                                    QWaste_bldg_tstepFA, &
                                    QS_bldg_tstepFA, &
                                    QS_dhw_tstepFA, &
                                    QS_ground_tstepFA, &
                                    QEC_heating_tstepFA, &
                                    QEC_cooling_tstepFA, &
                                    QEC_dhw_tstepFA     

   REAL(KIND(1D0)) :: Qlw_net_intwall_to_allotherindoorsurfaces_tstepFA, &
                        Qlw_net_introof_to_allotherindoorsurfaces_tstepFA, &
                        Qlw_net_intwindow_to_allotherindoorsurfaces_tstepFA, &
                        Qlw_net_intgroundfloor_to_allotherindoorsurfaces_tstepFA, &
                        QE_metabolism_tstepFA

   REAL(KIND(1D0)) :: QH_metabolism, QE_metabolism
   REAL(KIND(1D0)) :: QStotal_net_indoormass, QStotal_net_indair, &
                      QStotal_net_intwall, QStotal_net_introof, QStotal_net_extwall, QStotal_net_extroof, &
                      QStotal_net_intwindow, QStotal_net_extwindow, &
                      QStotal_net_intgroundfloor, QStotal_net_extgroundfloor
   CHARACTER(len=256) :: fout

   ! Explicit zero-init for variables that formerly had implicit SAVE
   ! via `= 0.0` in declarations (Fortran standard: initialiser in
   ! declaration implies SAVE, so values persisted across calls).
   dTwater_tank = 0.0; dTintwall_tank = 0.0; dTextwall_tank = 0.0
   dTwater_vessel = 0.0; dTintwall_vessel = 0.0; dTextwall_vessel = 0.0
   dVwater_vessel = 0.0
   dTair_ind = 0.0; dTindoormass = 0.0; dTintwall = 0.0; dTintroof = 0.0
   dTextwall = 0.0; dTextroof = 0.0; dTintwindow = 0.0; dTextwindow = 0.0
   dTintgroundfloor = 0.0; dTextgroundfloor = 0.0
   QHconv_water_to_inttankwall = 0.0; QHconv_exttankwall_to_indair = 0.0
   Qlw_net_exttankwall_to_indoormass = 0.0; QHcond_tankwall = 0.0
   QHconv_water_to_intvesselwall = 0.0; QHcond_vesselwall = 0.0
   QHconv_extvesselwall_to_indair = 0.0
   Qlw_net_extvesselwall_to_wall = 0.0; Qlw_net_extvesselwall_to_indoormass = 0.0
   QHwaste_dhw = 0.0
   Qtotal_net_water_tank = 0.0; Qtotal_net_intwall_tank = 0.0
   Qtotal_net_extwall_tank = 0.0; Qtotal_net_water_vessel = 0.0
   Qtotal_net_intwall_vessel = 0.0; Qtotal_net_extwall_vessel = 0.0
   qhwt_timestep = 0.0; VARatio_water_vessel = 0.0
   Qf_ground_timestep = 0.0; QHload_heating_timestep = 0.0; QHload_cooling_timestep = 0.0
   Qsw_transmitted_window = 0.0; Qsw_absorbed_window = 0.0
   Qsw_absorbed_wall = 0.0; Qsw_absorbed_roof = 0.0
   QHconv_indair_to_indoormass = 0.0
   Qlw_net_intwall_to_allotherindoorsurfaces = 0.0
   Qlw_net_introof_to_allotherindoorsurfaces = 0.0
   Qlw_net_intwindow_to_allotherindoorsurfaces = 0.0
   Qlw_net_intgroundfloor_to_allotherindoorsurfaces = 0.0
   QH_appliance = 0.0; QH_lighting = 0.0;QH_ventilation = 0.0
   QHconv_indair_to_intwall = 0.0; QHconv_indair_to_introof = 0.0
   QHconv_indair_to_intwindow = 0.0; QHconv_indair_to_intgroundfloor = 0.0
   QHwaste_heating = 0.0; QHcond_wall = 0.0; QHcond_roof = 0.0; QHcond_window = 0.0
   QHcond_groundfloor = 0.0; QHcond_ground = 0.0
   Qlw_net_wall = 0.0; Qlw_net_roof = 0.0; Qlw_net_window = 0.0
   QHconv_extwall_to_outair = 0.0; QHconv_extroof_to_outair = 0.0; QHconv_extwindow_to_outair = 0.0
   QS_bldg = 0.0; QS_wall = 0.0; QS_roof = 0.0; QS_groundfloor = 0.0
   QS_window = 0.0; QS_indoormass = 0.0; QS_air = 0.0
   QH_metabolism = 0.0; QE_metabolism = 0.0
   QStotal_net_indoormass = 0.0; QStotal_net_indair = 0.0
   QStotal_net_intwall = 0.0; QStotal_net_introof = 0.0
   QStotal_net_extwall = 0.0; QStotal_net_extroof = 0.0
   QStotal_net_intwindow = 0.0; QStotal_net_extwindow = 0.0
   QStotal_net_intgroundfloor = 0.0; QStotal_net_extgroundfloor = 0.0

   Tair_out_bh_tstepTotal = 0.0D0
   Tair_out_hbh_tstepTotal = 0.0D0
   Qsw_transmitted_window_tstepTotal = 0.0
   Qsw_absorbed_window_tstepTotal = 0.0
   Qsw_absorbed_wall_tstepTotal = 0.0
   Qsw_absorbed_roof_tstepTotal = 0.0
   Qlw_net_wall_tstepTotal = 0.0
   Qlw_net_roof_tstepTotal = 0.0
   Qlw_net_window_tstepTotal = 0.0
   Qlw_net_intwall_to_allotherindoorsurfaces_tstepTotal = 0.0
   Qlw_net_introof_to_allotherindoorsurfaces_tstepTotal = 0.0
   Qlw_net_intwindow_to_allotherindoorsurfaces_tstepTotal = 0.0
   Qlw_net_intgroundfloor_to_allotherindoorsurfaces_tstepTotal = 0.0
   QH_appliance_tstepTotal = 0.0
   QH_lighting_tstepTotal = 0.0
   QH_ventilation_tstepTotal = 0.0
   QHconv_indair_to_indoormass_tstepTotal = 0.0
   QHconv_indair_to_intwall_tstepTotal = 0.0
   QHconv_indair_to_introof_tstepTotal = 0.0
   QHconv_indair_to_intwindow_tstepTotal = 0.0
   QHconv_indair_to_intgroundfloor_tstepTotal = 0.0
   QHcond_wall_tstepTotal = 0.0
   QHcond_roof_tstepTotal = 0.0
   QHcond_window_tstepTotal = 0.0
   QHcond_groundfloor_tstepTotal = 0.0
   QHcond_ground_tstepTotal = 0.0
   QHcond_tankwall_tstepTotal = 0.0
   QHcond_vesselwall_tstepTotal = 0.0
   QHconv_extwall_to_outair_tstepTotal = 0.0
   QHconv_extroof_to_outair_tstepTotal = 0.0
   QHconv_extwindow_to_outair_tstepTotal = 0.0
   QHwaste_heating_tstepTotal = 0.0
   QHwaste_cooling_tstepTotal = 0.0
   QHwaste_dhw_tstepTotal = 0.0
   QH_metabolism_tstepTotal = 0.0
   QE_metabolism_tstepTotal = 0.0
   QHload_heating_tstepTotal = 0.0
   QHload_cooling_tstepTotal = 0.0
   QHload_dhw_tstepTotal = 0.0
   QS_bldg_tstepTotal = 0.0
   QS_wall_tstepTotal = 0.0
   QS_roof_tstepTotal = 0.0
   QS_groundfloor_tstepTotal = 0.0
   QS_window_tstepTotal = 0.0
   QS_indoormass_tstepTotal = 0.0
   QS_air_tstepTotal = 0.0
   Qloss_drain_tstepTotal = 0.0
   Qlw_net_exttankwall_to_indoormass_tstepTotal = 0.0
   Qlw_net_extvesselwall_to_indoormass_tstepTotal = 0.0
   QHconv_exttankwall_to_indair_tstepTotal = 0.0
   QHconv_water_to_inttankwall_tstepTotal = 0.0
   QHconv_water_to_intvesselwall_tstepTotal = 0.0
   QHconv_extvesselwall_to_indair_tstepTotal = 0.0
   ! Used to recalculate Area of DHW in use
   IF (Awater_vessel > 0.0) THEN
      VARatio_water_vessel = Vwater_vessel/Awater_vessel
   END IF

   IF (MOD(timestep, resolution) == 0) THEN
      looptime: DO i = 1, INT(timestep/resolution), 1
         internal_shading_active = .FALSE.
         SELECT CASE (internal_shading)
         CASE (1)
            internal_shading_active = .TRUE.
         CASE (2)
            IF ((Tair_ind - C2K) >= temperature_threshold_shading .AND. &
                Qsw_dn_extwall >= radiation_threshold_shading) THEN
               internal_shading_active = .TRUE.
            END IF
         END SELECT

         IF (window_surface_active) THEN
            Qsw_transmitted_window = windowInsolation(Qsw_dn_extwall, winT, Awindow)
            IF (internal_shading_active) THEN
               Qsw_transmitted_window = reduction_factor_shading*Qsw_transmitted_window
            END IF
            Qsw_absorbed_window = windowInsolation(Qsw_dn_extwall, winA, Awindow)
            Qlw_net_intwindow_to_allotherindoorsurfaces = indoorRadiativeHeatTransfer() ! //  for window internal radiative exchange - TODO: currently no distinction in internal radiative exchanges
            QHconv_indair_to_intwindow = &
               indoorConvectionHeatTransfer(conv_coeff_intwindow, Awindow, Tintwindow, Tair_ind)
            QHcond_window = &
               windowConduction(conductivity_window, Awindow, Tintwindow, Textwindow, thickness_window)
            Qlw_net_window = lwoutdoorRadiativeHeatTransfer(Awindow, emissivity_extwindow, Textwindow, Qlw_dn_extwall)
         ELSE
            Qsw_transmitted_window = 0.0D0
            Qsw_absorbed_window = 0.0D0
            Qlw_net_intwindow_to_allotherindoorsurfaces = 0.0D0
            QHconv_indair_to_intwindow = 0.0D0
            QHcond_window = 0.0D0
            Qlw_net_window = 0.0D0
         END IF

         IF (wall_surface_active) THEN
            Qsw_absorbed_wall = wallInsolation(Qsw_dn_extwall, walA, Awall) !//wall
            Qlw_net_intwall_to_allotherindoorsurfaces = indoorRadiativeHeatTransfer() ! //  for wall internal radiative exchange
            QHconv_indair_to_intwall = &
               indoorConvectionHeatTransfer(conv_coeff_intwall, Awall, Tintwall, Tair_ind)
            QHcond_wall = &
               wallConduction(conductivity_wall, Awall, Tintwall, Textwall, thickness_wall)
            Qlw_net_wall = &
               lwoutdoorRadiativeHeatTransfer(Awall, emissivity_extwall, Textwall, Qlw_dn_extwall)
         ELSE
            Qsw_absorbed_wall = 0.0D0
            Qlw_net_intwall_to_allotherindoorsurfaces = 0.0D0
            QHconv_indair_to_intwall = 0.0D0
            QHcond_wall = 0.0D0
            Qlw_net_wall = 0.0D0
         END IF

         Qsw_absorbed_roof = wallInsolation(Qsw_dn_extroof, roofA, Aroof) !//roof
         Qlw_net_introof_to_allotherindoorsurfaces = indoorRadiativeHeatTransfer() ! //  for roof internal radiative exchange
         Qlw_net_intgroundfloor_to_allotherindoorsurfaces = indoorRadiativeHeatTransfer() ! //  for ground floor internal radiative exchange - TODO: currently no distinction in internal radiative exchanges
         QH_appliance = appliance_power_rating
         QH_lighting = lighting_power_rating
         QHconv_indair_to_introof = &
            indoorConvectionHeatTransfer(conv_coeff_introof, Aroof, Tintroof, Tair_ind)
         QHconv_indair_to_intgroundfloor = &
            indoorConvectionHeatTransfer(conv_coeff_intgroundfloor, Afootprint, Tintgroundfloor, Tair_ind)
         QHconv_indair_to_indoormass = &
            internalConvectionHeatTransfer(conv_coeff_indoormass, Aindoormass, Tindoormass, Tair_ind)

         QHload_heating_timestep = heating(Ts(1), Tair_ind, maxheatingpower_air)
         ! Distribute useful heating; system waste heat is handled separately.
         QH_heating_to_indair = fraction_convective_heating*QHload_heating_timestep
         IF (wall_surface_active) THEN
            QH_heating_to_indoormass = 0.5D0*(1.0D0 - fraction_convective_heating)*QHload_heating_timestep
            QH_heating_to_intwall = QH_heating_to_indoormass
         ELSE
            ! With no opaque wall, indoor mass receives the entire remainder.
            QH_heating_to_indoormass = (1.0D0 - fraction_convective_heating)*QHload_heating_timestep
            QH_heating_to_intwall = 0.0D0
         END IF
         QHload_cooling_timestep = cooling(Ts(2), Tair_ind, maxcoolingpower_air)
         !internalOccupancyGains(occupants, metabolic_rate, ratio_metabolic_latent_sensible, Qmetabolic_sensible, Qmetabolic_latent)
         Qm = internalOccupancyGains(metabolic_rate, ratio_metabolic_latent_sensible)
         QH_metabolism = Qm(1)
         QE_metabolism = Qm(2)
         QHwaste_heating = &
            additionalSystemHeatingEnergy(QHload_heating_timestep, heating_efficiency_air)
         IF (destination_waste_heat == 1) THEN
            QHwaste_heating_to_indoor = 0.0D0
         ELSE
            QHwaste_heating_to_indoor = QHwaste_heating
         END IF
         QHcond_roof = &
            wallConduction(conductivity_roof, Aroof, Tintroof, Textroof, thickness_roof)
         QHcond_groundfloor = &
            wallConduction(conductivity_groundfloor, Afootprint, Tintgroundfloor, Textgroundfloor, thickness_groundfloor)
         QHcond_ground = &
            wallConduction(conductivity_ground, Afootprint, Textgroundfloor, Tground_deep, depth_ground)
         ! ; // conduction from ground floor to external ground - depth of the ground can be set (depth_ground) and ground temperature should be determined accordingly..
         ! //add the longwave radiation between sky and external envelope; Assume surrounding surface and ground surface temperature is the same (e.g. assumed outdoor air temperature as in EnergyPlus)
         ! // Qlw_net_extwallroof_to_outair = outdoorRadiativeHeatTransfer(BVF_extwall, Awallroof, emissivity_extwallroof, Textwallroof, Tsurf)+outdoorRadiativeHeatTransfer(SVF_extwall, Awallroof, emissivity_extwallroof, Textwallroof, Tsky);
         ! // Qlw_net_extwindow_to_outair = outdoorRadiativeHeatTransfer(BVF_extwall, Awindow, emissivity_extwindow, Textwindow, Tsurf)+outdoorRadiativeHeatTransfer(SVF_extwall, Awindow, emissivity_extwindow, Textwindow, Tsky);
         ! // call outdoorRadiativeHeatTransfer with LW instead of temp
         Qlw_net_roof = &
            lwoutdoorRadiativeHeatTransfer(Aroof, emissivity_extroof, Textroof, Qlw_dn_extroof)

         ifVwater_tank: IF (Vwater_tank > 0.0) THEN
            ! // convective heat flux to internal wall of hot water tank
            QHconv_water_to_inttankwall = &
               indoorConvectionHeatTransfer &
               (conv_coeff_intwall_tank, Asurf_tank, Tintwall_tank, Twater_tank)

            ! // heat flux by conduction through wall of hot water tank
            QHcond_tankwall = &
               wallConduction &
               (conductivity_wall_tank, Asurf_tank, Tintwall_tank, Textwall_tank, thickness_tankwall)

            ! // convective heat flux for external wall of hot water tank
            QHconv_exttankwall_to_indair = &
               outdoorConvectionHeatTransfer &
               (conv_coeff_extwall_tank, Asurf_tank, Textwall_tank, Tair_ind)
            ! // radiative heat flux for external wall of hot water tank
            ! //TODO: Should expand to consider windows and floor as well.

            ! assume all of longwave radiation from tank/vessel goes to internal mass only
            !Qlw_net_exttankwall_to_intwall = &
            !   outdoorRadiativeHeatTransfer &
            !   (BVF_tank, Asurf_tank, emissivity_extwall_tank, Textwall_tank, Tintwall) ! // to building walls
            Qlw_net_exttankwall_to_indoormass = &
               outdoorRadiativeHeatTransfer &
               (MVF_tank, Asurf_tank, emissivity_extwall_tank, Textwall_tank, Tindoormass) ! // to internal mass

            ! // heat input into water of hot water tank
            qhwt_timestep = &
               heating &
               (setTwater_tank, Twater_tank, maxheatingpower_water)

            ! //Heat release from hot water heating due to efficiency losses
            QHwaste_dhw = &
               additionalSystemHeatingEnergy(qhwt_timestep, heating_efficiency_water)
         END IF ifVwater_tank
         ifVwater_vessel: IF (Vwater_vessel > 0.0) THEN
            ! // heat flux to internal wall of vessels holding DHW in use in building
            QHconv_water_to_intvesselwall = &
               indoorConvectionHeatTransfer &
               (conv_coeff_intwall_vessel, Awater_vessel, Tintwall_vessel, Twater_vessel)

            ! // heat flux by conduction through wall of vessels holding DHW in use in building
            QHcond_vesselwall = &
               wallConduction &
               (conductivity_wall_vessel, Awater_vessel, Tintwall_vessel, Textwall_vessel, thickness_wall_vessel)

            ! // convective heat flux to external wall of vessels holding DHW in use in building
            QHconv_extvesselwall_to_indair = &
               outdoorConvectionHeatTransfer &
               (conv_coeff_extwall_vessel, Awater_vessel, Textwall_vessel, Tair_ind)
            ! // radiative heat flux to external wall of vessels holding DHW in use in building
            ! // TODO: Should expand to consider windows and floor as well.
            !longwave radiation from vessel goes to internal mass only
            !Qlw_net_extvesselwall_to_wall = &
            !  outdoorRadiativeHeatTransfer &
            !   (BVF_tank, Awater_vessel, emissivity_extwall_vessel, Textwall_vessel, Tintwall)
            Qlw_net_extvesselwall_to_indoormass = &
               outdoorRadiativeHeatTransfer &
               (MVF_tank, Awater_vessel, emissivity_extwall_vessel, Textwall_vessel, Tindoormass)

            ! Heat transfer due to use and replacement of water
            ! qhwt_v = waterUseHeatTransfer(density_water, cp_water, flowrate_water_supply, Tincomingwater_tank, Twater_tank)
         !ELSEIF (Vwater_vessel == minVwater_vessel .AND. &
         !        flowrate_water_supply < flowrate_water_drain) THEN
            ! Set drain flow rate to match supply to prevent volume going below minimum (minVwater_vessel)
         !   flowrate_water_drain = flowrate_water_supply
         !ELSEIF (maxVwater_vessel > 0.0D0 .AND. Vwater_vessel >= maxVwater_vessel .AND. &
         !        flowrate_water_supply > flowrate_water_drain) THEN
            ! Set supply flow rate to match drain to prevent volume exceeding maximum (maxVwater_vessel) - GH-340
         !   flowrate_water_supply = flowrate_water_drain
         END IF ifVwater_vessel

         Qtotal_net_water_tank = qhwt_timestep - QHconv_water_to_inttankwall
         Qtotal_net_intwall_tank = QHconv_water_to_inttankwall - QHcond_tankwall
         Qtotal_net_extwall_tank = &
            QHcond_tankwall - QHconv_exttankwall_to_indair - Qlw_net_exttankwall_to_indoormass
         Qtotal_net_water_vessel = -QHconv_water_to_intvesselwall
         Qtotal_net_intwall_vessel = QHconv_water_to_intvesselwall - QHcond_vesselwall

         Qtotal_net_extwall_vessel = &
            QHcond_vesselwall - QHconv_extvesselwall_to_indair - &
            Qlw_net_extvesselwall_to_wall - Qlw_net_extvesselwall_to_indoormass

         ! Net heat flux into each part of the building; the exchange with outdoor
         ! air is added below, once the outdoor air temperature is known.
         QStotal_net_indoormass = &
            QH_heating_to_indoormass + Qsw_transmitted_window + QHconv_indair_to_indoormass + &
            Qlw_net_intwall_to_allotherindoorsurfaces + Qlw_net_introof_to_allotherindoorsurfaces + &
            Qlw_net_exttankwall_to_indoormass + Qlw_net_extvesselwall_to_indoormass
         QStotal_net_indair = &
            QH_appliance + QH_lighting + QH_metabolism + &
            QH_heating_to_indair - QHload_cooling_timestep - QHconv_indair_to_indoormass - &
            Qlw_net_intwall_to_allotherindoorsurfaces - Qlw_net_introof_to_allotherindoorsurfaces - &
            QHconv_indair_to_intwall - QHconv_indair_to_introof - &
            QHconv_indair_to_intwindow - QHconv_indair_to_intgroundfloor + &
            QHwaste_heating_to_indoor + QHconv_exttankwall_to_indair + &
            QHconv_extvesselwall_to_indair + QHwaste_dhw
         IF (wall_surface_active) THEN
            QStotal_net_intwall = &
               QH_heating_to_intwall + QHconv_indair_to_intwall - QHcond_wall - &
               Qlw_net_intwall_to_allotherindoorsurfaces + Qlw_net_extvesselwall_to_wall
            QStotal_net_extwall = &
               QHcond_wall + Qsw_absorbed_wall - &
               Qlw_net_wall
         ELSE
            QStotal_net_intwall = 0.0D0
            QStotal_net_extwall = 0.0D0
         END IF
         QStotal_net_introof = &
            QHconv_indair_to_introof - QHcond_roof - &
            Qlw_net_introof_to_allotherindoorsurfaces
         QStotal_net_extroof = &
            QHcond_roof + Qsw_absorbed_roof - &
            Qlw_net_roof
         IF (window_surface_active) THEN
            QStotal_net_intwindow = &
               QHconv_indair_to_intwindow - QHcond_window - &
               Qlw_net_intwindow_to_allotherindoorsurfaces
            QStotal_net_extwindow = &
               QHcond_window + Qsw_absorbed_window - &
               Qlw_net_window
         ELSE
            QStotal_net_intwindow = 0.0D0
            QStotal_net_extwindow = 0.0D0
         END IF
         QStotal_net_intgroundfloor = &
            QHconv_indair_to_intgroundfloor - QHcond_groundfloor - &
            Qlw_net_intgroundfloor_to_allotherindoorsurfaces
         QStotal_net_extgroundfloor = QHcond_groundfloor - QHcond_ground

         IF (air%is_coupled) THEN
            UA_bh = conv_coeff_extroof*Aroof
            UA_hbh = density_air_ind*cp_air_ind*ventilation_rate
            QS_no_outair = &
               QStotal_net_extwall + QStotal_net_intwall + &
               QStotal_net_extroof + QStotal_net_introof + &
               QStotal_net_extwindow + QStotal_net_intwindow + &
               QStotal_net_extgroundfloor + QStotal_net_intgroundfloor + &
               QStotal_net_indoormass + QStotal_net_indair
            QS_ref = QS_no_outair &
                     - outdoorConvectionHeatTransfer(conv_coeff_extroof, Aroof, Textroof, air%Tair_ref) &
                     + ventilationHeatTransfer(density_air_ind, cp_air_ind, ventilation_rate, air%Tair_ref, Tair_ind)
            IF (wall_surface_active) THEN
               UA_hbh = UA_hbh + conv_coeff_extwall*Awall
               QS_ref = QS_ref - outdoorConvectionHeatTransfer(conv_coeff_extwall, Awall, Textwall, air%Tair_ref)
            END IF
            IF (window_surface_active) THEN
               UA_hbh = UA_hbh + conv_coeff_extwindow*Awindow
               QS_ref = QS_ref - outdoorConvectionHeatTransfer(conv_coeff_extwindow, Awindow, Textwindow, air%Tair_ref)
            END IF
            CALL solve_outdoor_air( &
               air%Tair_ref, air%R_bh, air%R_hbh, air%QH_prev, air%QS_prev, air%frac_bldg, &
               UA_bh/Afootprint, UA_hbh/Afootprint, QS_ref/Afootprint, &
               Tair_out_bh, Tair_out_hbh)
         END IF
         Tair_out_bh_tstepTotal = Tair_out_bh_tstepTotal + Tair_out_bh*resolution
         Tair_out_hbh_tstepTotal = Tair_out_hbh_tstepTotal + Tair_out_hbh*resolution

         ! Exchange with outdoor air
         QHconv_extwall_to_outair = 0.0D0
         QHconv_extwindow_to_outair = 0.0D0
         IF (wall_surface_active) THEN
            QHconv_extwall_to_outair = &
               outdoorConvectionHeatTransfer(conv_coeff_extwall, Awall, Textwall, Tair_out_hbh)
            QStotal_net_extwall = QStotal_net_extwall - QHconv_extwall_to_outair
         END IF
         IF (window_surface_active) THEN
            QHconv_extwindow_to_outair = &
               outdoorConvectionHeatTransfer(conv_coeff_extwindow, Awindow, Textwindow, Tair_out_hbh)
            QStotal_net_extwindow = QStotal_net_extwindow - QHconv_extwindow_to_outair
         END IF
         QHconv_extroof_to_outair = outdoorConvectionHeatTransfer(conv_coeff_extroof, Aroof, Textroof, Tair_out_bh)
         QStotal_net_extroof = QStotal_net_extroof - QHconv_extroof_to_outair
         QH_ventilation = &
            ventilationHeatTransfer(density_air_ind, cp_air_ind, ventilation_rate, Tair_out_hbh, Tair_ind)
         QStotal_net_indair = QStotal_net_indair + QH_ventilation

         QS_wall = QStotal_net_extwall + QStotal_net_intwall 
         QS_roof =  QStotal_net_extroof + QStotal_net_introof
         QS_groundfloor = QStotal_net_extgroundfloor + QStotal_net_intgroundfloor 
         QS_window =  QStotal_net_extwindow + QStotal_net_intwindow
         QS_indoormass = QStotal_net_indoormass
         QS_air = QStotal_net_indair

         QS_bldg = &
            QStotal_net_extwall + QStotal_net_intwall + &
            QStotal_net_extroof + QStotal_net_introof + &
            QStotal_net_extwindow + QStotal_net_intwindow + &
            QStotal_net_extgroundfloor + QStotal_net_intgroundfloor + &
            QStotal_net_indoormass + QStotal_net_indair

         Qf_ground_timestep = QHcond_ground*resolution
         Qsw_transmitted_window_tstepTotal = &
            Qsw_transmitted_window_tstepTotal + Qsw_transmitted_window*resolution
         Qsw_absorbed_window_tstepTotal = &
            Qsw_absorbed_window_tstepTotal + Qsw_absorbed_window*resolution
         Qsw_absorbed_wall_tstepTotal = &
            Qsw_absorbed_wall_tstepTotal + Qsw_absorbed_wall*resolution
         Qsw_absorbed_roof_tstepTotal = &
            Qsw_absorbed_roof_tstepTotal + Qsw_absorbed_roof*resolution
         QHconv_indair_to_indoormass_tstepTotal = &
            QHconv_indair_to_indoormass_tstepTotal + QHconv_indair_to_indoormass*resolution
         Qlw_net_intwall_to_allotherindoorsurfaces_tstepTotal = &
            Qlw_net_intwall_to_allotherindoorsurfaces_tstepTotal + &
            Qlw_net_intwall_to_allotherindoorsurfaces*resolution
         Qlw_net_introof_to_allotherindoorsurfaces_tstepTotal = &
            Qlw_net_introof_to_allotherindoorsurfaces_tstepTotal + &
            Qlw_net_introof_to_allotherindoorsurfaces*resolution
         Qlw_net_intwindow_to_allotherindoorsurfaces_tstepTotal = &
            Qlw_net_intwindow_to_allotherindoorsurfaces_tstepTotal + &
            Qlw_net_intwindow_to_allotherindoorsurfaces*resolution
         Qlw_net_intgroundfloor_to_allotherindoorsurfaces_tstepTotal = &
            Qlw_net_intgroundfloor_to_allotherindoorsurfaces_tstepTotal + &
            Qlw_net_intgroundfloor_to_allotherindoorsurfaces*resolution
         Qlw_net_exttankwall_to_indoormass_tstepTotal = &
            Qlw_net_exttankwall_to_indoormass_tstepTotal + &
            Qlw_net_exttankwall_to_indoormass*resolution
         Qlw_net_extvesselwall_to_indoormass_tstepTotal = &
            Qlw_net_extvesselwall_to_indoormass_tstepTotal + &
            Qlw_net_extvesselwall_to_indoormass*resolution         
         QH_appliance_tstepTotal = QH_appliance_tstepTotal + QH_appliance*resolution
         QH_lighting_tstepTotal = QH_lighting_tstepTotal + QH_lighting*resolution
         QH_ventilation_tstepTotal = QH_ventilation_tstepTotal + QH_ventilation*resolution

         QHconv_indair_to_intwall_tstepTotal = &
            QHconv_indair_to_intwall_tstepTotal + &
            QHconv_indair_to_intwall*resolution
         QHconv_indair_to_introof_tstepTotal = &
            QHconv_indair_to_introof_tstepTotal + &
            QHconv_indair_to_introof*resolution
         QHconv_indair_to_intwindow_tstepTotal = &
            QHconv_indair_to_intwindow_tstepTotal + QHconv_indair_to_intwindow*resolution
         QHconv_indair_to_intgroundfloor_tstepTotal = &
            QHconv_indair_to_intgroundfloor_tstepTotal + QHconv_indair_to_intgroundfloor*resolution
         QHconv_exttankwall_to_indair_tstepTotal = &
            QHconv_exttankwall_to_indair_tstepTotal + &
            QHconv_exttankwall_to_indair*resolution         
         QHconv_water_to_inttankwall_tstepTotal = &
            QHconv_water_to_inttankwall_tstepTotal + &
            QHconv_water_to_inttankwall*resolution        
         QHconv_water_to_intvesselwall_tstepTotal = &
            QHconv_water_to_intvesselwall_tstepTotal + &
            QHconv_water_to_intvesselwall*resolution    
         QHconv_extvesselwall_to_indair_tstepTotal = &
            QHconv_extvesselwall_to_indair_tstepTotal + &
            QHconv_extvesselwall_to_indair*resolution   

         QHcond_wall_tstepTotal = QHcond_wall_tstepTotal + QHcond_wall*resolution
         QHcond_roof_tstepTotal = QHcond_roof_tstepTotal + QHcond_roof*resolution

         QHcond_window_tstepTotal = QHcond_window_tstepTotal + QHcond_window*resolution

         QHcond_groundfloor_tstepTotal = QHcond_groundfloor_tstepTotal + QHcond_groundfloor*resolution
         QHcond_ground_tstepTotal = QHcond_ground_tstepTotal + QHcond_ground*resolution
         QHcond_tankwall_tstepTotal = QHcond_tankwall_tstepTotal + QHcond_tankwall*resolution
         QHcond_vesselwall_tstepTotal = QHcond_vesselwall_tstepTotal + QHcond_vesselwall*resolution   
         Qlw_net_wall_tstepTotal = &
            Qlw_net_wall_tstepTotal + Qlw_net_wall*resolution

         Qlw_net_roof_tstepTotal = &
            Qlw_net_roof_tstepTotal + Qlw_net_roof*resolution

         Qlw_net_window_tstepTotal = &
            Qlw_net_window_tstepTotal + Qlw_net_window*resolution

         QHconv_extwall_to_outair_tstepTotal = &
            QHconv_extwall_to_outair_tstepTotal + QHconv_extwall_to_outair*resolution

         QHconv_extroof_to_outair_tstepTotal = &
            QHconv_extroof_to_outair_tstepTotal + QHconv_extroof_to_outair*resolution

         QHconv_extwindow_to_outair_tstepTotal = &
            QHconv_extwindow_to_outair_tstepTotal + QHconv_extwindow_to_outair*resolution

         QH_metabolism_tstepTotal = QH_metabolism_tstepTotal + QH_metabolism*resolution

         QE_metabolism_tstepTotal = QE_metabolism_tstepTotal + QE_metabolism*resolution
         QS_bldg_tstepTotal = QS_bldg_tstepTotal + QS_bldg*resolution
         QS_wall_tstepTotal = QS_wall_tstepTotal + QS_wall*resolution
         QS_roof_tstepTotal = QS_roof_tstepTotal + QS_roof*resolution
         QS_groundfloor_tstepTotal = QS_groundfloor_tstepTotal + QS_groundfloor*resolution
         QS_window_tstepTotal = QS_window_tstepTotal + QS_window*resolution
         QS_indoormass_tstepTotal = QS_indoormass_tstepTotal + QS_indoormass*resolution
         QS_air_tstepTotal = QS_air_tstepTotal + QS_air*resolution

         QHload_heating_tstepTotal = QHload_heating_tstepTotal + (QHload_heating_timestep*resolution)!heating load
         QHload_cooling_tstepTotal = QHload_cooling_tstepTotal + (QHload_cooling_timestep*resolution)!cooling load
         QHload_dhw_tstepTotal = QHload_dhw_tstepTotal + (qhwt_timestep*resolution)
         !Waste heat from cooling and heating system
         QHwaste_cooling_tstepTotal = &
            QHwaste_cooling_tstepTotal + &
            (QHload_cooling_timestep + additionalSystemCoolingEnergy(QHload_cooling_timestep, coeff_performance_cooling))*resolution

         QHwaste_heating_tstepTotal = &
            QHwaste_heating_tstepTotal + QHwaste_heating*resolution

         QHwaste_dhw_tstepTotal = &
            QHwaste_dhw_tstepTotal + QHwaste_dhw*resolution
         
         IF (Vwater_vessel > 0.0) THEN
            dTwater_vessel = &
               (Qtotal_net_water_vessel/((density_water*cp_water)*Vwater_vessel))*resolution

            Twater_vessel = Twater_vessel + dTwater_vessel
         END IF
         IF (Vwall_vessel > 0.0) THEN
            dTintwall_vessel = &
               (Qtotal_net_intwall_vessel/((density_wall_vessel*cp_wall_vessel)*(Vwall_vessel/2)))*resolution
            Tintwall_vessel = Tintwall_vessel + dTintwall_vessel

            dTextwall_vessel = &
               (Qtotal_net_extwall_vessel/((density_wall_vessel*cp_wall_vessel)*(Vwall_vessel/2)))*resolution
            Textwall_vessel = Textwall_vessel + dTextwall_vessel
         END IF
         Qloss_drain = &
            waterUseEnergyLossToDrains(density_water, cp_water, flowrate_water_drain, Twater_vessel, Tincomingwater_tank)
         Qloss_drain_tstepTotal = Qloss_drain_tstepTotal + Qloss_drain*resolution
         dVwater_vessel = (flowrate_water_supply - flowrate_water_drain)*resolution
         Vwater_vessel = Vwater_vessel + dVwater_vessel
         !IF (Vwater_vessel < minVwater_vessel) THEN
         !   Vwater_vessel = minVwater_vessel
         !END IF
         ! Maximum volume cap as safety net (GH-340)
         !IF (maxVwater_vessel > 0.0D0 .AND. Vwater_vessel > maxVwater_vessel) THEN
         !   Vwater_vessel = maxVwater_vessel
         !END IF
         Twater_vessel = &
            (((flowrate_water_supply*resolution)*Twater_tank) + &
             ((Vwater_vessel - (flowrate_water_supply*resolution))*Twater_vessel))/Vwater_vessel
         IF (Vwater_vessel > 0.0 .AND. VARatio_water_vessel > 0.0) THEN
            Awater_vessel = Vwater_vessel/VARatio_water_vessel
         ELSE
            Awater_vessel = 0.0
         END IF
         Vwall_vessel = Awater_vessel*thickness_wall_vessel
         IF (Vwater_tank > 0.0) THEN
            dTwater_tank = (Qtotal_net_water_tank/((density_water*cp_water)*Vwater_tank))*resolution !//(Q_hwt/((density_water*cp_water)*Vwater_tank))*resolution ! // resolution in seconds
            Twater_tank = Twater_tank + dTwater_tank
         END IF
         dTintwall_tank = &
            (Qtotal_net_intwall_tank/((density_wall_tank*cp_wall_tank)*(Vwall_tank/2)))*resolution
         Tintwall_tank = Tintwall_tank + dTintwall_tank
         dTextwall_tank = &
            (Qtotal_net_extwall_tank/((density_wall_tank*cp_wall_tank)*(Vwall_tank/2)))*resolution
         Textwall_tank = Textwall_tank + dTextwall_tank
         Twater_tank = &
            (((flowrate_water_supply*resolution)*Tincomingwater_tank) + &
             ((Vwater_tank - (flowrate_water_supply*resolution))*Twater_tank))/Vwater_tank
         dTindoormass = (QStotal_net_indoormass/((density_indoormass*cp_indoormass)*Vindoormass))*resolution ! // resolution in seconds
         Tindoormass = Tindoormass + dTindoormass
         dTair_ind = (QStotal_net_indair/((density_air_ind*cp_air_ind)*Vair_ind))*resolution ! // resolution in seconds
         Tair_ind = Tair_ind + dTair_ind
         IF (wall_surface_active) THEN
            dTintwall = &
               (QStotal_net_intwall/((density_wall*cp_wall)* &
                                    (Vwall*(1 - weighting_factor_heatcapacity_wall))))*resolution ! // resolution in seconds
            dTextwall = &
               (QStotal_net_extwall/((density_wall*cp_wall)* &
                                    (Vwall*weighting_factor_heatcapacity_wall)))*resolution !  // resolution in seconds
            Tintwall = Tintwall + dTintwall
            Textwall = Textwall + dTextwall
         ELSE
            dTintwall = 0.0D0
            dTextwall = 0.0D0
         END IF
         dTintroof = &
            (QStotal_net_introof/((density_roof*cp_roof)* &
                                 (Vroof*(1 - weighting_factor_heatcapacity_roof))))*resolution ! // resolution in seconds
         Tintroof = Tintroof + dTintroof
         dTextroof = &
            (QStotal_net_extroof/((density_roof*cp_roof)* &
                                 (Vroof*weighting_factor_heatcapacity_roof)))*resolution !  // resolution in seconds
         Textroof = Textroof + dTextroof
         IF (window_surface_active) THEN
            dTintwindow = (QStotal_net_intwindow/((density_window*cp_window)*(Vwindow/2)))*resolution ! // resolution in seconds
            Tintwindow = Tintwindow + dTintwindow
            dTextwindow = (QStotal_net_extwindow/((density_window*cp_window)*(Vwindow/2)))*resolution ! // resolution in seconds
            Textwindow = Textwindow + dTextwindow
         ELSE
            dTintwindow = 0.0D0
            dTextwindow = 0.0D0
         END IF
         dTintgroundfloor = &
            (QStotal_net_intgroundfloor/((density_groundfloor*cp_groundfloor)*(Vgroundfloor/2)))* &
            resolution ! // resolution in seconds
         Tintgroundfloor = Tintgroundfloor + dTintgroundfloor
         dTextgroundfloor = &
            (QStotal_net_extgroundfloor/((density_groundfloor*cp_groundfloor)*(Vgroundfloor/2)))* &
            resolution !  // resolution in seconds
         Textgroundfloor = Textgroundfloor + dTextgroundfloor

      END DO looptime
      air%Tair_bh_mean = Tair_out_bh_tstepTotal/timestep
      air%Tair_hbh_mean = Tair_out_hbh_tstepTotal/timestep
      !normalise the heat flux by timestep and footprint area
      !Radiation （9）
      Qsw_transmitted_window_tstepFA = Qsw_transmitted_window_tstepTotal / timestep / Afootprint
      Qsw_absorbed_window_tstepFA = Qsw_absorbed_window_tstepTotal / timestep / Afootprint
      Qsw_absorbed_wall_tstepFA = Qsw_absorbed_wall_tstepTotal / timestep / Afootprint
      Qsw_absorbed_roof_tstepFA = Qsw_absorbed_roof_tstepTotal / timestep / Afootprint
      Qlw_net_wall_tstepFA = Qlw_net_wall_tstepTotal / timestep / Afootprint
      Qlw_net_roof_tstepFA = Qlw_net_roof_tstepTotal / timestep / Afootprint
      Qlw_net_window_tstepFA = Qlw_net_window_tstepTotal / timestep / Afootprint
      Qlw_net_exttankwall_to_indoormass_tstepFA = Qlw_net_exttankwall_to_indoormass_tstepTotal / timestep / Afootprint
      Qlw_net_extvesselwall_to_indoormass_tstepFA = Qlw_net_extvesselwall_to_indoormass_tstepTotal / timestep / Afootprint
      !Qlw_net_intwall_to_allotherindoorsurfaces_tstepFA = Qlw_net_intwall_to_allotherindoorsurfaces_tstepTotal / timestep / Afootprint
      !Qlw_net_introof_to_allotherindoorsurfaces_tstepFA = Qlw_net_introof_to_allotherindoorsurfaces_tstepTotal / timestep / Afootprint
      !Qlw_net_intwindow_to_allotherindoorsurfaces_tstepFA = Qlw_net_intwindow_to_allotherindoorsurfaces_tstepTotal / timestep / Afootprint
      !Qlw_net_intgroundfloor_to_allotherindoorsurfaces_tstepFA = Qlw_net_intgroundfloor_to_allotherindoorsurfaces_tstepTotal / timestep / Afootprint
      !Convection （12）
      QHconv_extwall_to_outair_tstepFA = QHconv_extwall_to_outair_tstepTotal / timestep / Afootprint
      QHconv_extroof_to_outair_tstepFA = QHconv_extroof_to_outair_tstepTotal / timestep / Afootprint
      QHconv_extwindow_to_outair_tstepFA = QHconv_extwindow_to_outair_tstepTotal / timestep / Afootprint
      QHconv_indair_to_indoormass_tstepFA = QHconv_indair_to_indoormass_tstepTotal / timestep / Afootprint
      QHconv_indair_to_intwall_tstepFA = QHconv_indair_to_intwall_tstepTotal / timestep / Afootprint
      QHconv_indair_to_introof_tstepFA = QHconv_indair_to_introof_tstepTotal / timestep / Afootprint
      QHconv_indair_to_intwindow_tstepFA = QHconv_indair_to_intwindow_tstepTotal / timestep / Afootprint
      QHconv_indair_to_intgroundfloor_tstepFA = QHconv_indair_to_intgroundfloor_tstepTotal / timestep / Afootprint
      QHconv_exttankwall_to_indair_tstepFA = QHconv_exttankwall_to_indair_tstepTotal / timestep / Afootprint
      QHconv_water_to_inttankwall_tstepFA = QHconv_water_to_inttankwall_tstepTotal / timestep / Afootprint
      QHconv_water_to_intvesselwall_tstepFA = QHconv_water_to_intvesselwall_tstepTotal / timestep / Afootprint
      QHconv_extvesselwall_to_indair_tstepFA = QHconv_extvesselwall_to_indair_tstepTotal / timestep / Afootprint
      ! Conduction (7)
      QHcond_wall_tstepFA = QHcond_wall_tstepTotal / timestep / Afootprint
      QHcond_roof_tstepFA = QHcond_roof_tstepTotal / timestep / Afootprint
      QHcond_window_tstepFA = QHcond_window_tstepTotal / timestep / Afootprint
      QHcond_groundfloor_tstepFA = QHcond_groundfloor_tstepTotal / timestep / Afootprint
      QHcond_ground_tstepFA = QHcond_ground_tstepTotal / timestep / Afootprint
      QHcond_tankwall_tstepFA = QHcond_tankwall_tstepTotal / timestep / Afootprint
      QHcond_vesselwall_tstepFA = QHcond_vesselwall_tstepTotal / timestep / Afootprint
      
      ! Internal heat gains (3)
      QH_appliance_tstepFA = QH_appliance_tstepTotal / timestep / Afootprint
      QH_lighting_tstepFA = QH_lighting_tstepTotal / timestep / Afootprint
      QH_metabolism_tstepFA = QH_metabolism_tstepTotal / timestep / Afootprint
      !QE_metabolism_tstepFA = QE_metabolism_tstepTotal / timestep / Afootprint
      ! HVAC related (5)
      QH_ventilation_tstepFA = QH_ventilation_tstepTotal / timestep / Afootprint
      QHload_heating_tstepFA = QHload_heating_tstepTotal / timestep / Afootprint
      QHload_cooling_tstepFA = QHload_cooling_tstepTotal / timestep / Afootprint
      QHwaste_cooling_tstepFA = QHwaste_cooling_tstepTotal / timestep / Afootprint
      QHwaste_heating_tstepFA = QHwaste_heating_tstepTotal / timestep / Afootprint
      ! DHW related
      QHload_dhw_tstepFA = QHload_dhw_tstepTotal / timestep / Afootprint
      QHwaste_dhw_tstepFA = QHwaste_dhw_tstepTotal / timestep / Afootprint
      Qloss_drain_tstepFA =  Qloss_drain_tstepTotal / timestep / Afootprint
      ! components of building heat storage 
      QS_wall_tstepFA = QS_wall_tstepTotal / timestep / Afootprint
      QS_roof_tstepFA = QS_roof_tstepTotal / timestep / Afootprint     
      QS_groundfloor_tstepFA = QS_groundfloor_tstepTotal / timestep / Afootprint     
      QS_window_tstepFA = QS_window_tstepTotal / timestep / Afootprint     
      QS_indoormass_tstepFA = QS_indoormass_tstepTotal / timestep / Afootprint     
      QS_air_tstepFA = QS_air_tstepTotal / timestep / Afootprint     

      !Summarise energy balance fluxes 
      !Net all-wave radiation: note Qlwnet is [outgoing - incoming] in STEBBS. 
      QN_bldg_tstepFA = Qsw_transmitted_window_tstepFA + Qsw_absorbed_window_tstepFA + Qsw_absorbed_wall_tstepFA + Qsw_absorbed_roof_tstepFA - Qlw_net_wall_tstepFA - Qlw_net_roof_tstepFA - Qlw_net_window_tstepFA
      !energy consumption components (including sensible metabolism)
      QEC_heating_tstepFA = QHload_heating_tstepFA / heating_efficiency_air
      QEC_cooling_tstepFA = QHload_cooling_tstepFA / coeff_performance_cooling
      QEC_dhw_tstepFA = QHload_dhw_tstepFA / heating_efficiency_water
      QEC_bldg_tstepFA = QEC_heating_tstepFA + QEC_cooling_tstepFA + QEC_dhw_tstepFA + QH_metabolism_tstepFA + QH_appliance_tstepFA + QH_lighting_tstepFA
      !Convection
      QH_bldg_tstepFA = QHconv_extwall_to_outair_tstepFA + QHconv_extroof_to_outair_tstepFA + QHconv_extwindow_to_outair_tstepFA
      !Building air exchange (ventilation)
      QBAE_bldg_tstepFA = - QH_ventilation_tstepFA !QBAE is heat emission, opposite sign to QH_ventilation
      ! Waste heat rejected to outdoor air: cooling plus space-heating losses
      ! when destination_waste_heat selects the outdoor destination.
      IF (destination_waste_heat == 0) THEN
         QWaste_bldg_tstepFA = QHwaste_cooling_tstepFA
      ELSE
         QWaste_bldg_tstepFA = QHwaste_cooling_tstepFA + QHwaste_heating_tstepFA
      END IF
      !Net storage heat flux, including building, soil and hot water and building
      QS_dhw_tstepFA = Qloss_drain_tstepFA 
      QS_ground_tstepFA = QHcond_ground_tstepFA
      QS_bldg_tstepFA = QS_bldg_tstepTotal / timestep / Afootprint
      QS_total_tstepFA = QS_bldg_tstepFA + QS_ground_tstepFA + QS_dhw_tstepFA

   ELSE !iftimestepresolution
      !  printf("Timestep: %i not equally divisible by given resolution: %i.\n", timestep, resolution)
#ifdef wrf
      WRITE (*, *) "Timestep: ", timestep, " not equally divisible by given resolution: ", resolution
#endif
   END IF
END SUBROUTINE tstep

SUBROUTINE gen_building(stebbsState, stebbsPrm, building_archtype, config, self, num_layer, errorState)

   USE module_ctrl_type, ONLY: BUILDING_ARCHETYPE_PRM, STEBBS_STATE, STEBBS_PRM, STEBBS_BLDG, SUEWS_CONFIG, error_state
   USE module_ctrl_const_options, ONLY: &
      SETPOINT_SCHEDULED, RC_DEFAULT, RC_PROVIDED, RC_PARAMETERISE, &
      STEBBS_DEFAULT, STEBBS_PROVIDED
   USE module_ctrl_error_state, ONLY: supy_error_flag
   USE module_phys_stebbs_func, ONLY: calculate_x1
   USE module_ctrl_const_physconst, ONLY: C2K, sec_per_hour
   IMPLICIT NONE

   TYPE(STEBBS_BLDG) :: self
   TYPE(error_state), INTENT(INOUT) :: errorState ! per-grid warning log (GH#1737)
   TYPE(SUEWS_CONFIG), INTENT(IN) :: config
   TYPE(STEBBS_STATE), INTENT(IN) :: stebbsState
   TYPE(BUILDING_ARCHETYPE_PRM), INTENT(IN) :: building_archtype
   TYPE(STEBBS_PRM), INTENT(IN) :: stebbsPrm
   ! self%id_lbm = bldgState%building_name

   INTEGER, INTENT(IN) :: num_layer

   CALL self%ALLOCATE(num_layer)

   ! Keep Textroof_C / Textwall_C allocated (zero-initialised) so downstream
   ! ASSOCIATE / ALLOCATED checks stay safe under gfortran 14+, without
   ! reading or validating inactive STEBBS / archetype parameters (#2363).
   IF (config%stebbsmethod /= STEBBS_DEFAULT .AND. config%stebbsmethod /= STEBBS_PROVIDED) THEN
      RETURN
   END IF

   self%Textwall_C = stebbsState%wall_outdoor_surface_temperature
   self%Textroof_C = stebbsState%roof_outdoor_surface_temperature

   self%QHload_heating_tstepFA = 0.0 ! currently only sensible but this needs to be  split into sensible and latent heat components
   self%QHload_cooling_tstepFA = 0.0 ! currently only sensible but this needs to be  split into sensible and latent heat components

   self%QH_metabolism = 0.0 ! # Sensible heat flux from people in building
   self%QE_metabolism = 0.0 ! # Latent heat flux from people in building

   self%QHload_dhw_tstepFA = 0.0
   self%Qloss_drain_tstepFA = 0.0
   self%energy_exchanges(:) = 0.0

   ! self%building_type = bldgState%building_type
   ! self%building_name = bldgState%building_name
   self%a_footprint = building_archtype%footprint_area
   self%height_building = building_archtype%stebbs_Height
   self%wall_external_area = building_archtype%wall_external_area
   self%internal_volume_ratio = building_archtype%internal_volume_ratio
   self%a_indoor_mass = building_archtype%internal_mass_area
   self%ratio_window_wall = building_archtype%WWR
   self%thickness_wall = building_archtype%wall_thickness
   self%thickness_wallext = building_archtype%wall_external_thickness
   self%thickness_roof = building_archtype%roof_thickness
   self%thickness_roofext = building_archtype%roof_external_thickness
   self%thickness_groundfloor = building_archtype%ground_floor_thickness
   self%depth_ground = stebbsPrm%ground_depth
   self%thickness_window = building_archtype%window_thickness
   self%conv_coeff_intwall = stebbsPrm%wall_internal_convection_coefficient
   self%conv_coeff_introof = stebbsPrm%roof_internal_convection_coefficient
   self%conv_coeff_indoormass = stebbsPrm%internal_mass_convection_coefficient
   self%conv_coeff_intgroundfloor = stebbsPrm%floor_internal_convection_coefficient
   self%conv_coeff_intwindow = stebbsPrm%window_internal_convection_coefficient
   self%conv_coeff_extwall = stebbsPrm%wall_external_convection_coefficient
   self%conv_coeff_extroof = stebbsPrm%roof_external_convection_coefficient
   self%conv_coeff_extwindow = stebbsPrm%window_external_convection_coefficient
   self%conductivity_wall = building_archtype%wall_effective_conductivity
   self%conductivity_wallext = building_archtype%wall_external_effective_conductivity
   self%conductivity_roof = building_archtype%roof_effective_conductivity
   self%conductivity_roofext = building_archtype%roof_external_effective_conductivity
   self%conductivity_groundfloor = building_archtype%ground_floor_effective_conductivity
   self%conductivity_window = building_archtype%window_effective_conductivity
   self%conductivity_ground = stebbsPrm%external_ground_conductivity
   self%density_wall = building_archtype%wall_density
   self%density_wallext = building_archtype%wall_external_density
   self%density_roof = building_archtype%roof_density
   self%density_roofext = building_archtype%roof_external_density
   self%density_groundfloor = building_archtype%ground_floor_density
   self%density_window = building_archtype%window_density
   self%density_indoormass = building_archtype%internal_mass_density
   self%cp_wall = building_archtype%wall_specific_heat_capacity
   self%cp_wallext = building_archtype%wall_external_specific_heat_capacity
   self%cp_roof = building_archtype%roof_specific_heat_capacity
   self%cp_roofext = building_archtype%roof_external_specific_heat_capacity
   self%cp_groundfloor = building_archtype%ground_floor_specific_heat_capacity
   self%cp_window = building_archtype%window_specific_heat_capacity
   self%cp_indoormass = building_archtype%internal_mass_specific_heat_capacity
   self%emissivity_extwall = building_archtype%wall_external_emissivity
   self%emissivity_intwall = building_archtype%wall_internal_emissivity
   self%emissivity_extroof = building_archtype%roof_external_emissivity
   self%emissivity_introof = building_archtype%roof_internal_emissivity
   self%emissivity_indoormass = building_archtype%internal_mass_emissivity
   self%emissivity_extwindow = building_archtype%window_external_emissivity
   self%emissivity_intwindow = building_archtype%window_internal_emissivity
   self%window_transmissivity = building_archtype%window_transmissivity
   self%window_absorptivity = building_archtype%window_absorptivity
   self%window_reflectivity = building_archtype%window_reflectivity
   self%wall_transmissivity_state = building_archtype%wall_transmissivity
   self%wall_absorptivity = building_archtype%wall_absorptivity
   self%wall_reflectivity = building_archtype%wall_reflectivity
   self%roof_transmissivity_state = building_archtype%roof_transmissivity
   self%roof_absorptivity = building_archtype%roof_absorptivity
   self%roof_reflectivity = building_archtype%roof_reflectivity
   self%occupants_state = building_archtype%occupants_state
   self%metabolism_threshold = stebbsPrm%metabolism_threshold
   self%ratio_metabolic_latent_sensible = stebbsPrm%latent_sensible_ratio
   self%internal_shading = stebbsPrm%internal_shading
   self%reduction_factor_shading = stebbsPrm%reduction_factor_shading
   self%temperature_threshold_shading = stebbsPrm%temperature_threshold_shading
   self%radiation_threshold_shading = stebbsPrm%radiation_threshold_shading
   self%maxheatingpower_air = building_archtype%max_heating_power
   self%heating_efficiency_air = stebbsPrm%heating_system_efficiency
   self%destination_waste_heat = stebbsPrm%destination_waste_heat
   self%fraction_convective_heating = stebbsPrm%fraction_convective_heating
   self%maxcoolingpower_air = stebbsPrm%max_cooling_power
   self%coeff_performance_cooling = stebbsPrm%cooling_system_cop
   self%Vair_ind = &
      (self%a_footprint*self%height_building)* &
      (1 - self%internal_volume_ratio) ! # Multiplied by factor that accounts for internal mass
   self%ventilation_rate = self%Vair_ind*stebbsPrm%ventilation_rate/sec_per_hour ! Fixed at begining to have no natural ventilation. Given in units of volume of air per second
   self%a_wall = (self%wall_external_area*(1 - self%ratio_window_wall))
   self%a_roof = self%a_footprint
   self%v_wall = self%a_wall*self%thickness_wall
   self%v_roof = self%a_roof*self%thickness_roof
   self%v_ground_floor = self%a_footprint*self%thickness_groundfloor
   self%a_window = self%wall_external_area*self%ratio_window_wall
   self%v_window = self%a_window*self%thickness_window
   IF (self%ratio_window_wall == 0.0D0) THEN
      self%wall_surface_active = .TRUE.
      self%window_surface_active = .FALSE.
   ELSEIF (self%ratio_window_wall == 1.0D0) THEN
      self%wall_surface_active = .FALSE.
      self%window_surface_active = .TRUE.
   ELSE
      self%wall_surface_active = .TRUE.
      self%window_surface_active = .TRUE.
   END IF
   self%v_indoor_mass = self%Vair_ind*self%internal_volume_ratio ! # Multiplied by factor that accounts for internal mass as proportion of total air volume
   self%h_i = (/self%conv_coeff_intwall, self%conv_coeff_introof, self%conv_coeff_intwindow, self%conv_coeff_intgroundfloor , &
                self%conv_coeff_indoormass/)

   self%h_o = (/self%conv_coeff_extwall, self%conv_coeff_extroof, self%conv_coeff_extwindow/)
   self%k_eff = (/self%conductivity_wall, self%conductivity_roof, self%conductivity_groundfloor, &
                  self%conductivity_window, self%conductivity_ground/)

   self%rho = (/self%density_wall, self%density_roof, self%density_groundfloor, &
                self%density_window, self%density_indoormass, &
                self%density_air_ind/)
   self%cp = (/self%cp_wall, self%cp_roof, self%cp_groundfloor, self%cp_window, &
               self%cp_indoormass, self%cp_air_ind/)
   self%emis = (/self%emissivity_extwall, self%emissivity_extroof, self%emissivity_intwall, self%emissivity_introof, &
                 self%emissivity_indoormass, self%emissivity_extwindow, &
                 self%emissivity_intwindow/)
   self%witar = (/self%window_transmissivity, self%window_absorptivity, self%window_reflectivity/)
   self%waTAR = (/self%wall_transmissivity_state, self%wall_absorptivity, self%wall_reflectivity/)
   self%roofTAR = (/self%roof_transmissivity_state, self%roof_absorptivity, self%roof_reflectivity/)


   self%Tair_ind = stebbsState%indoor_air_start_temperature + C2K ! # Indoor air temperature (K)
   self%t_indoor_mass = stebbsState%indoor_mass_start_temperature + C2K ! # Indoor mass temperature (K)
   self%t_int_wall = stebbsState%wall_indoor_surface_temperature + C2K ! # Wall indoor surface temperature (K)
   self%t_int_roof = stebbsState%roof_indoor_surface_temperature + C2K ! # Roof indoor surface temperature (K)
   self%t_ext_wall = stebbsState%wall_outdoor_surface_temperature + C2K ! # Wall outdoor surface temperature (K)
   self%t_ext_roof = stebbsState%roof_outdoor_surface_temperature + C2K ! # Roof outdoor surface temperature (K)
   self%t_int_window = stebbsState%window_indoor_surface_temperature + C2K ! # Window indoor surface temperature (K)
   self%t_ext_window = stebbsState%window_outdoor_surface_temperature + C2K ! # Window outdoor surface temperature (K)
   self%t_int_ground_floor = stebbsState%ground_floor_indoor_surface_temperature + C2K ! # Ground floor indoor surface temperature (K)
   self%t_ext_ground_floor = stebbsState%ground_floor_outdoor_surface_temperature + C2K ! # Ground floor outdoor surface temperature (K)
   IF (config%setpointmethod == SETPOINT_SCHEDULED) THEN
      self%ts = (/building_archtype%heating_setpoint_temperature_profile(0, 1) + C2K, &
                   building_archtype%cooling_setpoint_temperature_profile(0, 1) + C2K/)
   ELSE
      self%ts = (/building_archtype%heating_setpoint_temperature + C2K, &
                   building_archtype%cooling_setpoint_temperature + C2K/)
   END IF
   self%initTs = self%ts
   self%h_ts_average = (/18 + C2K, 18 + C2K, 18 + C2K/) ! #
   self%HWTsAverage = (/10 + C2K, 10 + C2K, 10 + C2K/)

   self%Twater_tank = stebbsState%water_tank_temperature_state + C2K ! # Water temperature (K) in Hot Water Tank
   self%Tintwall_tank = stebbsState%internal_wall_water_tank_temperature + C2K ! # Hot water tank internal wall temperature (K)
   self%Textwall_tank = stebbsState%external_wall_water_tank_temperature + C2K ! # Hot water tank external wall temperature (K)
   self%thickness_tankwall = stebbsPrm%hot_water_tank_wall_thickness ! # Hot water tank wall thickness (m)
   self%Tincomingwater_tank = stebbsState%mains_water_temperature + C2K ! # Water temperature (K) of Water coming into the Water Tank
   self%Vwater_tank = building_archtype%hot_water_tank_volume ! # Volume of Water in Hot Water Tank (m^3)  h = 1.5, (2/(1.5*3.14))^0.5 = r =
   self%Asurf_tank = stebbsPrm%hot_water_tank_surface_area ! # Surface Area of Hot Water Tank(m^2) - cylinder h= 1.5
   self%Vwall_tank = self%Asurf_tank*self%thickness_tankwall ! # Wall volume of Hot Water Tank(m^2)
   self%setTwater_tank = stebbsPrm%hot_water_heating_setpoint_temperature + C2K ! # Water Tank setpoint temperature (K)
   self%init_wtTs = stebbsPrm%hot_water_heating_setpoint_temperature + C2K ! # Initial Water Tank setpoint temperature (K)
   self%Twater_vessel = stebbsState%domestic_hot_water_temperature_in_use_in_building + C2K ! # Water temperature (K) of water held in use in Building
   self%Tintwall_vessel = stebbsState%internal_wall_dhw_vessel_temperature + C2K ! # Hot water vessel internal wall temperature (K)
   self%Textwall_vessel = stebbsState%external_wall_dhw_vessel_temperature + C2K ! # Hot water vessel external wall temperature (K)
   self%thickness_wall_vessel = stebbsPrm%hot_water_vessel_wall_thickness ! # DHW vessels wall thickness (m)

   self%Vwater_vessel = stebbsPrm%hot_water_volume ! # Volume of water held in use in building (m^3)
   self%Awater_vessel = stebbsPrm%hot_water_surface_area ! # Surface Area of Hot Water in Vessels in Building (m^2)
   self%Vwall_vessel = self%Awater_vessel*self%thickness_wall_vessel ! # Wall volume of Hot water Vessels in Building
   self%flowrate_water_supply = stebbsPrm%hot_water_flow_rate ! # Hot Water Flow Rate in m^3 / s
   self%flowrate_water_supply_profile = stebbsPrm%hot_water_flow_profile ! # Diurnal profile of hot water usage [0-1]
   !self%flowrate_water_drain = stebbsPrm%DHWDrainFlowRate ! # Draining of Domestic Hot Water held in building

   self%single_flowrate_water_supply = stebbsPrm%hot_water_flow_rate ! # Hot Water Flow Rate in m^3 s^-1 for a single HW unit
   !self%flowrate_water_drain = stebbsPrm%DHWDrainFlowRate ! # Draining of Domestic Hot Water held in building

   self%cp_water = stebbsPrm%hot_water_specific_heat_capacity ! # Specific Heat Capacity of Domestic Hot Water (J/kg K)
   self%cp_wall_tank = stebbsPrm%hot_water_tank_specific_heat_capacity ! # Specific Heat Capacity of Hot Water Tank wall
   self%cp_wall_vessel = stebbsPrm%hot_water_vessel_specific_heat_capacity ! # Specific Heat Capacity of Vessels containing DHW in use in Building (value here is based on MDPE)

   self%density_water = stebbsPrm%hot_water_density ! # Density of water
   self%density_wall_tank = stebbsPrm%hot_water_tank_wall_density ! # Density of hot water tank wall
   self%density_wall_vessel = stebbsPrm%hot_water_vessel_density ! # Density of vessels containing DHW in use in buildings

   self%BVF_tank = 0.0 ! # water tank - building wall view factor
   self%MVF_tank = 1.0 ! # water tank - building internal mass view factor

   self%conductivity_wall_tank = stebbsPrm%hot_water_tank_wall_conductivity ! # Effective Wall conductivity of the Hot Water Tank
   self%conv_coeff_intwall_tank = stebbsPrm%hot_water_tank_internal_wall_convection_coefficient ! # Effective Internal Wall convection coefficient of the Hot Water Tank
   self%conv_coeff_extwall_tank = stebbsPrm%hot_water_tank_external_wall_convection_coefficient ! # Effective External Wall convection coefficient of the Hot Water Tank

   self%emissivity_extwall_tank = stebbsPrm%hot_water_tank_wall_emissivity
   self%conductivity_wall_vessel = stebbsPrm%hot_water_vessel_wall_conductivity
   self%conv_coeff_intwall_vessel = stebbsPrm%hot_water_vessel_internal_wall_convection_coefficient
   self%conv_coeff_extwall_vessel = stebbsPrm%hot_water_vessel_external_wall_convection_coefficient ! # Effective Enternal Wall convection coefficient of the Vessels holding DHW in use in Building
   self%emissivity_extwall_vessel = stebbsPrm%hot_water_vessel_wall_emissivity ! # Effective External Wall emissivity of hot water being used within building

   self%maxheatingpower_water = building_archtype%maximum_hot_water_heating_power ! # Watts
   self%heating_efficiency_water = stebbsPrm%hot_water_heating_efficiency

   self%minHeatingPower_DHW = building_archtype%maximum_hot_water_heating_power
   self%HeatingPower_DHW = building_archtype%maximum_hot_water_heating_power

   self%hw_power_average = (/30000, 30000, 30000/)

   IF (config%rcmethod  == RC_DEFAULT) THEN !default value
      self%weighting_factor_heatcapacity_wall = 0.5
      self%weighting_factor_heatcapacity_roof = 0.5

   ELSEIF (config%rcmethod  == RC_PROVIDED) THEN !provided fractional value
      self%weighting_factor_heatcapacity_wall = building_archtype%wall_outer_heat_capacity_fraction
      self%weighting_factor_heatcapacity_roof = building_archtype%roof_outer_heat_capacity_fraction  

   ELSEIF (config%rcmethod == RC_PARAMETERISE) THEN !recalculate the weighting factor for splitting heat capacity (OuterCapFrac) by parameterisation
      self%weighting_factor_heatcapacity_wall = calculate_x1(self%thickness_wall, self%cp_wall, self%density_wall, &
                                             self%thickness_wallext, self%cp_wallext, self%density_wallext, self%conductivity_wallext)
      IF (supy_error_flag()) RETURN
      self%weighting_factor_heatcapacity_roof = calculate_x1(self%thickness_roof, self%cp_roof, self%density_roof, &
                                             self%thickness_roofext, self%cp_roofext, self%density_roofext, self%conductivity_roofext)
      IF (supy_error_flag()) RETURN
      IF (self%weighting_factor_heatcapacity_wall > 1) THEN
         CALL errorState%report( &
            message='Wall_OuterCapFrac > 1, parameterisation should not be used, check thermal property of material external to insulation layer', &
            location='gen_building', is_fatal=.FALSE.)
      END IF
      IF (self%weighting_factor_heatcapacity_roof > 1) THEN
         CALL errorState%report( &
            message='Roof_OuterCapFrac > 1, parameterisation should not be used, check thermal property of material external to insulation layer', &
            location='gen_building', is_fatal=.FALSE.)
      END IF

   ELSE
      CALL errorState%report( &
         message='unrecognised rcmethod value, defaulting to 0.5', &
         location='gen_building', is_fatal=.FALSE.)
      self%weighting_factor_heatcapacity_wall = 0.5
      self%weighting_factor_heatcapacity_roof = 0.5
   END IF
END SUBROUTINE gen_building
