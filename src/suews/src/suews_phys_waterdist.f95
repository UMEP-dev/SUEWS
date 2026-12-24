! Main module following naming standard: matches filename
MODULE module_phys_waterdist
   USE, INTRINSIC :: ieee_arithmetic, ONLY: ieee_is_finite
   USE module_ctrl_const_allocate, ONLY: nsurf, &
                            PavSurf, BldgSurf, &
                            ConifSurf, DecidSurf, GrassSurf, &
                            BSoilSurf, WaterSurf, ExcessSurf
   USE module_ctrl_const_options, ONLY: SHM_EHC, SMD_MODELLED, SNOW_DISABLED, &
                                        WATER_USE_MODELLED, WATER_USE_OBSERVED
   USE module_ctrl_error_state, ONLY: supy_error_flag, set_supy_error
   USE module_ctrl_error, ONLY: ErrorHint
   USE module_ctrl_type, ONLY: SUEWS_STATE
   IMPLICIT NONE
CONTAINS

   !------------------------------------------------------------------------------
   SUBROUTINE drainage( &
      is, & !input
      state_is, &
      StorCap, &
      DrainEq, &
      DrainCoef1, &
      DrainCoef2, &
      nsh_real, &
      drain_is, & !output
      modState) !optional: for thread-safe error logging

      !Calculation of drainage for each land surface.
      !INPUT: Storage capacity, type of drainage equation used, drainage coefficients
      !       used in the equation
      !Modified by HCW 16 Feb 2015
      !  Removed option of Eq 4 (calculation needs to be checked before re-implementing).
      !  Code writes an error if calculated drainage exceeds surface state_id (but code continues).
      !  This may indicate inappropriate drainage equation, storage capacities or model tstep.
      !Modified by LJ in Aug 2011. Drainage cannot exceed the surface storage.
      !Modified LJ in 10/2010
      !------------------------------------------------------------------------------

      IMPLICIT NONE
      INTEGER, INTENT(in) :: is ! surface type number

      REAL(KIND(1D0)), INTENT(in) :: state_is !Wetness status of surface type "is" [mm]
      REAL(KIND(1D0)), INTENT(in) :: StorCap !current storage capacity [mm]
      REAL(KIND(1D0)), INTENT(in) :: DrainCoef1 !Drainage coeff 1 [units depend on choice of eqn]
      REAL(KIND(1D0)), INTENT(in) :: DrainCoef2 !Drainage coeff 2 [units depend on choice of eqn]
      REAL(KIND(1D0)), INTENT(in) :: DrainEq !Drainage equation to use
      REAL(KIND(1D0)), INTENT(in) :: nsh_real !nsh cast as a real for use in calculations
      REAL(KIND(1D0)), INTENT(out) :: drain_is !Drainage of surface type "is" [mm]
      TYPE(SUEWS_STATE), INTENT(INOUT), OPTIONAL :: modState

      ! Always initialise INTENT(OUT) before branching so unset/unsupported
      ! selectors (e.g. DrainEq == 0 on a wet zero-area surface) never leave
      ! drain_is undefined prior to the bounds check below.
      drain_is = 0.0D0

      !If surface is dry, no drainage occurs
      IF (state_is < 0.000000001) THEN
         drain_is = 0.0D0
      ELSEIF (ieee_is_finite(DrainEq)) THEN
         IF (DrainEq < 1.0D0 .OR. DrainEq >= 4.0D0) THEN
            ! Unset (0) or unsupported drainage selector: no drainage occurs.
            drain_is = 0.0D0
         ELSEIF (INT(DrainEq) == 1) THEN !Falk and Niemczynowicz (1978): Drainage equation for paved, buildings and irrigated grass

            IF (state_is < StorCap) THEN
               drain_is = 0 !No drainage if state_id is less than storage capacity
            ELSE
               drain_is = (DrainCoef1*(state_is - StorCap)**DrainCoef2)/nsh_real
            END IF

         ELSEIF (INT(DrainEq) == 2) THEN !Rutter eqn corrected for c=0, see Eq 9 of Calder & Wright 1986
            drain_is = (DrainCoef1*(EXP(DrainCoef2*state_is) - 1))/nsh_real
            ! N.B. -1 is correct here but brackets are wrong in G&O 1991 Eq 5 & Ja11 Eq 18.

         ELSEIF (INT(DrainEq) == 3) THEN !Falk and Niemczynowicz (1978)
            drain_is = (DrainCoef1*(state_is**DrainCoef2))/nsh_real

         ELSE
            drain_is = 0.0D0
         END IF

         ! Check value obtained is physically reasonable
         ! More water cannot drain than is in the surface state_id
         ! although high initial rate of drainage tries to drain more water than is in state_id within tstep
         ! May indicate shorter tstep needed, or a more suitable equation
         IF (drain_is > state_is) THEN
            !write(*,*) 'Drainage:', is, drain(is), state_id(is), drain(is)-state_id(is), DrainEq, DrainCoef1, DrainCoef2, nsh_real
            CALL ErrorHint(61, 'SUEWS_drain: drain_is > state_is for surface is ', drain_is, state_is, is, modState)
            drain_is = state_is !All water in state_id is drained (but no more)
         ELSEIF (drain_is < 0.0001) THEN
            drain_is = 0
         END IF
      END IF

      RETURN

   END SUBROUTINE drainage
   !------------------------------------------------------------------------------

   !--------------Calculation of water storage change of specific land cover------------------------------
   SUBROUTINE cal_water_storage( &
      is, sfr_surf, PipeCapacity, RunoffToWater, pin, & ! input:
      WU_surf, &
      drain_surf, AddWater, addImpervious, nsh_real, state_in, frac_water2runoff, &
      addVeg, SoilStoreCap, addWaterBody, FlowChange, StateLimit, &
      runoffAGimpervious, runoffAGveg, runoffPipes, ev, soilstore, & ! inout:
      surplusWaterBody, ev_shortfall_imperv, runoffWaterBody, & ! inout:
      runoff, state_out, & !output:
      modState) !optional: for thread-safe error logging
      !------------------------------------------------------------------------------
      !Calculation of storage change
      ! TS 30 Nov 2019
      !   - Allow irrigation on all surfaces (previously only on vegetated surfaces)
      ! LJ 27 Jan 2016
      !   - Removed tabs and cleaned the code
      ! HCW 08 Dec 2015
      !   -Added if-loop check for no Paved surfaces
      ! LJ 6 May 2015
      !   - Calculations of the piperunoff exceedings moved to separate subroutine updateFlood.
      !   - Now also called from snow subroutine
      !   - Evaporation is modified using EvapPart
      !   - when no water on impervious surfaces, evap occurs above pervious surfaces instead
      ! Rewritten by HCW 12 Feb 2015
      !   - Old variable 'p' for water input to the surface renamed to 'p_mm'
      !   - All water now added to p_mm first, before threshold checks or other calculations
      !   - Water from other grids now added to p_mm (instead of state_id for impervious surfaces)
      !   - Removed division of runoff by nsh, as whole model now runs at the same timestep
      !   - Adjusted transfer of ev between surfaces to conserve mass (not depth)
      !   - Volumes used for water transport between grids to account for SurfaceArea changing between grids
      !   - Added threshold check for state_id(WaterSurf) - was going negative
      ! Last modified HCW 09 Feb 2015
      !   - Removed StorCap input because it is provided by module allocateArray
      !   - Tidied and commented code
      ! Modified by LJ in November 2012:
      !   - P>10 was not taken into account for impervious surfaces - Was fixed.
      !   - Above impervious surfaces possibility of the state_id to exceed max capacity was limited
      !     although this should be possible - was fixed
      ! Modified by LJ 10/2010
      ! Rewritten mostly by LJ in 2010
      ! To do:
      !   - Finish area normalisation for RG2G & finish coding GridConnections
      !   - What is the 10 mm hr-1 threshold for?
      !  - Decide upon and correct storage capacities here & in evap subroutine
      !  - FlowChange units should be mm hr-1 - need to update everywhere
      !   - Add SurfaceFlood(is)?
      !   - What happens if sfr_surf(is) = 0 or 1?
      !   - Consider how irrigated trees actually works...
      !------------------------------------------------------------------------------

      IMPLICIT NONE

      !Stores flood water when surface state_id exceeds storage capacity [mm]
      INTEGER, INTENT(in) :: is ! surface type

      REAL(KIND(1D0)), DIMENSION(nsurf), INTENT(in) :: sfr_surf ! surface fractions
      REAL(KIND(1D0)), DIMENSION(nsurf), INTENT(in) :: AddWater !Water from other surfaces (WGWaterDist in SUEWS_ReDistributeWater.f95) [mm]
      REAL(KIND(1D0)), DIMENSION(nsurf), INTENT(in) :: state_in !Wetness status of each surface type from previous timestep [mm]
      REAL(KIND(1D0)), DIMENSION(nsurf), INTENT(in) :: frac_water2runoff !Fraction of water going to runoff/sub-surface soil (WGWaterDist) [-]
      REAL(KIND(1D0)), DIMENSION(nsurf), INTENT(in) :: SoilStoreCap !Capacity of soil store for each surface [mm]
      REAL(KIND(1D0)), DIMENSION(nsurf), INTENT(in) :: StateLimit !Limit for state_id of each surface type [mm] (specified in input files)
      REAL(KIND(1D0)), DIMENSION(nsurf), INTENT(in) :: drain_surf !Drainage of each surface type [mm]
      REAL(KIND(1D0)), DIMENSION(nsurf), INTENT(in) :: WU_surf !external water use of each surface type [mm]

      REAL(KIND(1D0)), INTENT(in) :: PipeCapacity !Capacity of pipes to transfer water [mm h-1]
      REAL(KIND(1D0)), INTENT(in) :: RunoffToWater !Fraction of surface runoff going to water body
      REAL(KIND(1D0)), INTENT(in) :: pin !Rain per time interval
      REAL(KIND(1D0)), INTENT(in) :: addImpervious !Water from impervious surfaces of other grids [mm] for whole surface area
      REAL(KIND(1D0)), INTENT(in) :: nsh_real !nsh cast as a real for use in calculations
      REAL(KIND(1D0)), INTENT(in) :: addVeg !Water from vegetated surfaces of other grids [mm] for whole surface area
      REAL(KIND(1D0)), INTENT(in) :: addWaterBody !Water from water surface of other grids [mm] for whole surface area
      REAL(KIND(1D0)), INTENT(in) :: FlowChange !Difference between the input and output flow in the water body

      REAL(KIND(1D0)), DIMENSION(nsurf), INTENT(inout) :: soilstore !Soil moisture of each surface type [mm]
      REAL(KIND(1D0)), DIMENSION(2), INTENT(inout) :: ev_shortfall_imperv !Evaporation shortfall that impervious surfaces could not supply [mm]

      REAL(KIND(1D0)), DIMENSION(nsurf) :: chang !Change in state_id [mm]
      REAL(KIND(1D0)), DIMENSION(nsurf), INTENT(out) :: runoff !Runoff from each surface type [mm]
      REAL(KIND(1D0)), DIMENSION(nsurf), INTENT(out) :: state_out !Wetness status of each surface type [mm]

      ! =============================
      ! TS 01 Apr 2022:
      !   these variables were used as inout variables in the original code for water transfer between grids
      !  but they are not used in the new code, so they are removed here
      REAL(KIND(1D0)), INTENT(inout) :: surplusWaterBody !Extra runoff that goes to water body [mm] as specified by RunoffToWater
      REAL(KIND(1D0)), INTENT(inout) :: runoffAGimpervious !Above ground runoff from impervious surface [mm] for whole surface area
      REAL(KIND(1D0)), INTENT(inout) :: runoffAGveg !Above ground runoff from vegetated surfaces [mm] for whole surface area
      REAL(KIND(1D0)), INTENT(inout) :: runoffPipes !Runoff in pipes [mm] for whole surface area
      REAL(KIND(1D0)), INTENT(inout) :: ev !Evaporation
      REAL(KIND(1D0)), INTENT(inout) :: runoffWaterBody !Above ground runoff from water surface [mm] for whole surface area
      TYPE(SUEWS_STATE), INTENT(INOUT), OPTIONAL :: modState

      REAL(KIND(1D0)) :: p_mm !Inputs to surface water balance

      !Evaporation demand [mm] transferred from paved and building surfaces per unit receiving land-pervious area
      REAL(KIND(1D0)) :: ev_from_imperv
      REAL(KIND(1D0)) :: land_perv_fraction !Sum of land-pervious surface cover fractions (ConifSurf:BSoilSurf) [-]
      REAL(KIND(1D0)), PARAMETER :: NotUsed = -55.5

      !Threshold for intense precipitation [mm hr-1]
      REAL(KIND(1D0)), PARAMETER :: IPThreshold_mmhr = 10 ! NB:this should be an input and can be specified. SG 25 Apr 2018

      !Initialise transferred evaporation demand to zero
      ev_from_imperv = 0.0D0

      !Initialise runoff to zero
      runoff(is) = 0

      !SurfaceFlood(is) = 0 !!This probably needs to be carried over between timesteps, but reset for now

      !==================================================================
      ! Combine water inputs to the current surface
      ! Add external water use for each surface type
      p_mm = pin + WU_surf(is)

      ! Add water from other surfaces within the same grid (RS2S) ----
      ! AddWater is the water supplied to the current surface from other surfaces
      !  i.e. drain*WaterDist (see SUEWS_ReDistributeWater)
      p_mm = p_mm + AddWater(is)
      !==================================================================

      !========surface-specific calculation=========================
      SELECT CASE (is)
      CASE (PavSurf, BldgSurf)
         !==== Impervious surfaces (Paved, Buildings) ======================
         ! Add water from neighbouring grids (RG2G)
         ! Add to PavSurf only, as water cannot flow onto buildings
         IF (is == PavSurf) THEN
            IF (sfr_surf(PavSurf) /= 0) THEN ! If loop added HCW 08 Dec 2015
               p_mm = p_mm + addImpervious/sfr_surf(PavSurf)
            END IF
         END IF

         ! Calculate change in surface state_id (inputs - outputs)
         chang(is) = p_mm - (drain_surf(is) + ev)

         ! If p_mm is too large, excess goes to runoff (i.e. the rate of water supply is too fast)
         ! and does not affect state_id
         IF (p_mm > IPThreshold_mmhr/nsh_real) THEN
            runoff(is) = runoff(is) + (p_mm - IPThreshold_mmhr/nsh_real)
            chang(is) = IPThreshold_mmhr/nsh_real - (drain_surf(is) + ev)
         END IF

         ! Calculate updated state_id using chang
         state_out(is) = state_in(is) + chang(is)

         ! Check state_id is within physical limits between zero (dry) and max. storage capacity
         IF (state_out(is) < 0.0) THEN ! Cannot have a negative surface state_id
            ! If there is not sufficient water on the surface, then don't allow this evaporation to happen
            ! Allow evaporation only until surface is dry (state_id(is)=0); unmet demand -> impervious shortfall
            ev_shortfall_imperv(is) = ABS(state_out(is)) !Evaporation shortfall that paved/building surface could not supply
            ev = ev - ev_shortfall_imperv(is) !Limit evaporation according to water availability
            state_out(is) = 0.0 !Now surface is dry
            ! elseif (state_id(is)>StoreDrainPrm(6,is)) then   !!This should perhaps be StateLimit(is)
            !    !! If state_id exceeds the storage capacity, then the excess goes to surface flooding
            !    !SurfaceFlood(is)=SurfaceFlood(is)+(state_id(is)-StoreDrainPrm(6,is))   !!Need to deal with this properly
            !    runoff(is)=runoff(is)+(state_id(is)-StoreDrainPrm(6,is))   !!needs to go to flooding
            !    state_id(is)=StoreDrainPrm(6,is)              !Now surface state_id is at max (storage) capacity
         END IF

         ! Recalculate change in surface state_id from difference with previous timestep
         chang(is) = state_out(is) - state_in(is)

         ! Runoff -------------------------------------------------------
         ! For impervious surfaces, some of drain(is) becomes runoff
         runoff(is) = runoff(is) + drain_surf(is)*frac_water2runoff(is) !Drainage (that is not flowing to other surfaces) goes to runoff

         !So, up to this point, runoff(is) can have contributions if
         ! p_mm > ipthreshold (water input too fast)
         ! state_id > StoreDrainPrm(6,is) (net water exceeds storage capacity)
         ! WaterDist specifies some fraction of drain(is) -> runoff

      CASE (ConifSurf:BSoilSurf)
         !==== For Conif, Decid, Grass, BSoil surfaces ==================
         ! Transfer evaporation shortfall from impervious surfaces to land-pervious surfaces
         ! (ConifSurf:BSoilSurf only; open water does not receive ev_from_imperv, gh#1951).
         land_perv_fraction = SUM(sfr_surf(ConifSurf:BSoilSurf))
         IF (land_perv_fraction > 0.0D0) THEN
            ev_from_imperv = DOT_PRODUCT(ev_shortfall_imperv(PavSurf:BldgSurf), &
                                         sfr_surf(PavSurf:BldgSurf))/land_perv_fraction
         ELSE
            ev_from_imperv = 0.0D0
         END IF
         ! Add transferred evaporation demand to ev for this land-pervious surface
         ev = ev + ev_from_imperv

         ! ---- Add water from neighbouring grids (RG2G) ----
         ! Add to Grass and BSoil only, as water cannot flow onto trees
         IF (is == GrassSurf .OR. is == BSoilSurf) THEN
            IF ((sfr_surf(GrassSurf) + sfr_surf(BSoilSurf)) /= 0) THEN
               p_mm = p_mm + addVeg/(sfr_surf(GrassSurf) + sfr_surf(BSoilSurf))
            END IF
         END IF

         ! Calculate change in surface state_id (inputs - outputs)
         chang(is) = p_mm - (drain_surf(is) + ev)

         ! If p_mm is too large, excess goes to runoff (i.e. the rate of water supply is too fast)
         !  and does not affect state_id
         IF (p_mm > IPThreshold_mmhr/nsh_real) THEN
            runoff(is) = runoff(is) + (p_mm - IPThreshold_mmhr/nsh_real)
            chang(is) = IPThreshold_mmhr/nsh_real - (drain_surf(is) + ev)
         END IF

         ! Calculate updated state_id using chang
         state_out(is) = state_in(is) + chang(is)

         ! Check state_id is within physical limits between zero (dry) and max. storage capacity
         IF (state_out(is) < 0.0) THEN ! Cannot have a negative surface state_id
            ! If there is not sufficient water on the surface, then remove water from soilstore
            ! Allow evaporation until soilstore_id is depleted and surface is dry
            IF ((soilstore(is) + state_out(is)) >= 0) THEN
               soilstore(is) = soilstore(is) + state_out(is)
               state_out(is) = 0.0
               ! If there is not sufficient water on the surface or soilstore, then don't allow this evaporation to happen
            ELSE
               ev = ev - ABS(state_out(is)) !Limit evaporation according to water availability
               state_out(is) = 0.0 !Now surface is dry
            END IF

            !elseif (state_id(is)>StoreDrainPrm(6,is)) then   !!This should perhaps be StateLimit(is)
            !   !! If state_id exceeds the storage capacity, then the excess goes to surface flooding
            !   !SurfaceFlood(is)=SurfaceFlood(is)+(state_id(is)-StoreDrainPrm(6,is))   !!Need to deal with this properly
            !   runoff(is)=runoff(is)+(state_id(is)-StoreDrainPrm(6,is))   !!needs to go to flooding
            !   state_id(is)=StoreDrainPrm(6,is)              !Now surface state_id is at max (storage) capacity
         END IF

         ! Recalculate change in surface state_id from difference with previous timestep
         chang(is) = state_out(is) - state_in(is)

         !Where should this go? Used to be before previous part!!
         ! soilstore_id -------------------------------------------------
         ! For pervious surfaces (not water), some of drain(is) goes to soil storage
         ! Drainage (that is not flowing to other surfaces) goes to soil storages
         soilstore(is) = soilstore(is) + drain_surf(is)*frac_water2runoff(is)

         ! If soilstore is full, the excess will go to runoff
         IF (soilstore(is) > SoilStoreCap(is)) THEN ! TODO: this should also go to flooding of some sort
            runoff(is) = runoff(is) + (soilstore(is) - SoilStoreCap(is))
            soilstore(is) = SoilStoreCap(is)
         ELSEIF (soilstore(is) < 0) THEN !! QUESTION: But where does this lack of water go? !!Can this really happen here?
            CALL ErrorHint(62, 'SUEWS_store: soilstore_id(is) < 0 ', soilstore(is), NotUsed, is, modState)
            IF (supy_error_flag()) RETURN
            ! Code this properly - soilstore_id(is) < 0 shouldn't happen given the above loops
            !soilstore_id(is)=0   !Groundwater / deeper soil should kick in
         END IF

      CASE (WaterSurf)
         IF (sfr_surf(WaterSurf) /= 0) THEN

            ! ---- Add water from neighbouring grids (RG2G) ----
            p_mm = p_mm + addWaterBody/sfr_surf(WaterSurf)

            ! Calculate change in surface state_id (inputs - outputs)
            ! No drainage for water surface
            ! FlowChange is the difference in input and output flows [mm hr-1]
            chang(is) = p_mm + FlowChange/nsh_real - ev

            ! Calculate updated state_id using chang
            state_out(is) = state_in(is) + chang(is)

            ! Check state_id is within physical limits between zero (dry) and max. storage capacity
            IF (state_out(is) < 0.0) THEN ! Cannot have a negative surface state_id
               ! If there is not sufficient water on the surface, then don't allow this evaporation to happen
               ev = ev - ABS(state_out(is)) !Limit evaporation according to water availability
               state_out(is) = 0.0 !Now surface is dry
               !elseif (state_id(is)>StoreDrainPrm(6,is)) then   !!This should perhaps be StateLimit(is)
               !   !! If state_id exceeds the storage capacity, then the excess goes to surface flooding
               !   !SurfaceFlood(is)=SurfaceFlood(is)+(state_id(is)-StoreDrainPrm(6,is))   !!Need to deal with this properly
               !   runoff(is)=runoff(is)+(state_id(is)-StoreDrainPrm(6,is))   !!needs to go to flooding
               !   state_id(is)=StoreDrainPrm(6,is)              !Now surface state_id is at max (storage) capacity
            END IF

            ! Recalculate change in surface state_id from difference with previous timestep
            chang(is) = state_out(is) - state_in(is)

            ! If state_id exceeds limit, then excess goes to runoff (currently applies to water StoreDrainPrm only)
            IF (state_out(WaterSurf) > StateLimit(WaterSurf)) THEN
               runoff(WaterSurf) = runoff(WaterSurf) + (state_out(WaterSurf) - StateLimit(WaterSurf))
               state_out(WaterSurf) = StateLimit(WaterSurf)
               runoffWaterBody = runoffWaterBody + runoff(WaterSurf)*sfr_surf(WaterSurf)
            ELSE
               state_out(WaterSurf) = state_out(WaterSurf) + surplusWaterBody
               IF (state_out(WaterSurf) > StateLimit(WaterSurf)) THEN
                  runoffWaterBody = runoffWaterBody + (state_out(WaterSurf) - StateLimit(WaterSurf))*sfr_surf(WaterSurf)
                  state_out(WaterSurf) = StateLimit(WaterSurf)
               END IF
            END IF

            ! Recalculate change in surface state_id from difference with previous timestep
            chang(is) = state_out(is) - state_in(is)
         END IF
      END SELECT
      !==================================================================

      !==== RUNOFF ======================================================
      ! TODO: to consider areas here - SurfaceArea may vary between grids too
      ! - also implement where water for next surface is calculated (RunoffFromGrid subroutine)
      ! Calculations of the piperunoff exceedensances moved to separate subroutine so that from snow same
      ! calculations can be made. LJ in May 2015

      IF (is < WaterSurf) THEN !Not for water body
         !  CALL updateFlood
         CALL updateFlood( &
            is, runoff, & ! input:
            sfr_surf, PipeCapacity, RunoffToWater, nsh_real, &
            runoffAGimpervious, surplusWaterBody, runoffAGveg, runoffPipes) ! inout:
      END IF

   END SUBROUTINE cal_water_storage
   !------------------------------------------------------------------------------

   ! TODO: continue here  for the multi-facet case
   SUBROUTINE cal_water_storage_surf( &
      pin, nsh_real, SnowFrac_in, & ! input:
      PipeCapacity, RunoffToWater, &
      addImpervious, addVeg, addWaterBody, FlowChange, &
      SoilStoreCap_surf, StateLimit_surf, &
      sfr_surf, drain_surf, AddWater_surf, frac_water2runoff_surf, WU_surf, &
      ev_surf_in, state_surf_in, soilstore_surf_in, &
      runoffAGimpervious_grid, runoffAGveg_grid, runoffPipes_grid, runoffWaterBody_grid, & ! inout
      ev_surf_out, state_surf_out, soilstore_surf_out, & ! output:
      runoff_surf, & !output:
      ev_bldg_facet, state_bldg_facet, soilstore_bldg_facet, runoff_bldg_facet & ! optional input:
      )
      IMPLICIT NONE

      !Stores flood water when surface state_id exceeds storage capacity [mm]
      INTEGER :: is ! surface type

      REAL(KIND(1D0)), DIMENSION(nsurf), INTENT(in) :: sfr_surf ! surface fractions
      REAL(KIND(1D0)), DIMENSION(nsurf), INTENT(in) :: AddWater_surf !Water from other surfaces (WGWaterDist in SUEWS_ReDistributeWater.f95) [mm]
      REAL(KIND(1D0)), DIMENSION(nsurf), INTENT(in) :: state_surf_in !Wetness status of each surface type from previous timestep [mm]
      REAL(KIND(1D0)), DIMENSION(nsurf), INTENT(in) :: frac_water2runoff_surf !Fraction of water going to runoff/sub-surface soil (WGWaterDist) [-]
      REAL(KIND(1D0)), DIMENSION(nsurf), INTENT(in) :: SoilStoreCap_surf !Capacity of soil store for each surface [mm]
      REAL(KIND(1D0)), DIMENSION(nsurf), INTENT(in) :: StateLimit_surf !Limit for state_id of each surface type [mm] (specified in input files)
      REAL(KIND(1D0)), DIMENSION(nsurf), INTENT(in) :: drain_surf !Drainage of each surface type [mm]
      REAL(KIND(1D0)), DIMENSION(nsurf), INTENT(in) :: WU_surf !external water use of each surface type [mm]
      REAL(KIND(1D0)), DIMENSION(nsurf), INTENT(in) :: ev_surf_in !Evaporation
      REAL(KIND(1D0)), DIMENSION(nsurf), INTENT(in) :: soilstore_surf_in !soil moisture of each surface type [mm]
      REAL(KIND(1D0)), DIMENSION(nsurf), INTENT(in) :: SnowFrac_in !needed whether storage was already calculated in snow equations

      ! REAL(KIND(1D0)), INTENT(in) :: NonWaterFraction !Capacity of pipes to transfer water
      REAL(KIND(1D0)), INTENT(in) :: PipeCapacity !Capacity of pipes to transfer water [mm h-1]
      REAL(KIND(1D0)), INTENT(in) :: RunoffToWater !Fraction of surface runoff going to water body
      REAL(KIND(1D0)), INTENT(in) :: pin !Rain per time interval
      REAL(KIND(1D0)), INTENT(in) :: addImpervious !Water from impervious surfaces of other grids [mm] for whole surface area
      REAL(KIND(1D0)), INTENT(in) :: nsh_real !nsh cast as a real for use in calculations
      REAL(KIND(1D0)), INTENT(in) :: addVeg !Water from vegetated surfaces of other grids [mm] for whole surface area
      REAL(KIND(1D0)), INTENT(in) :: addWaterBody !Water from water surface of other grids [mm] for whole surface area
      REAL(KIND(1D0)), INTENT(in) :: FlowChange !Difference between the input and output flow in the water body

      REAL(KIND(1D0)), INTENT(out) :: runoffAGimpervious_grid !Above ground runoff from impervious surface [mm] for whole surface area
      REAL(KIND(1D0)), INTENT(out) :: runoffAGveg_grid !Above ground runoff from vegetated surfaces [mm] for whole surface area
      REAL(KIND(1D0)), INTENT(inout) :: runoffPipes_grid !Runoff in pipes [mm] for whole surface area; holds the inflow from other grids on entry
      REAL(KIND(1D0)), INTENT(out) :: runoffWaterBody_grid !Above ground runoff from water surface [mm] for whole surface area
      ! REAL(KIND(1D0)), INTENT(out) :: NWstate_grid !Above ground runoff from water surface [mm] for whole surface area

      REAL(KIND(1D0)), DIMENSION(nsurf), INTENT(out) :: ev_surf_out !evaporation each surface type [mm]
      REAL(KIND(1D0)), DIMENSION(nsurf), INTENT(out) :: state_surf_out !Wetness status of each surface type [mm]
      REAL(KIND(1D0)), DIMENSION(nsurf), INTENT(out) :: soilstore_surf_out !Wetness status of each surface type [mm]

      REAL(KIND(1D0)), DIMENSION(nsurf), INTENT(out) :: runoff_surf !Runoff from each surface type [mm]

      ! Building water balance already resolved by the roof and wall facets
      ! (cal_water_storage_building, gh#2196), per unit building plan area [mm].
      ! When present, the building surface takes these values in place of the
      ! single-store impervious balance and only its runoff is routed.
      REAL(KIND(1D0)), INTENT(in), OPTIONAL :: ev_bldg_facet
      REAL(KIND(1D0)), INTENT(in), OPTIONAL :: state_bldg_facet
      REAL(KIND(1D0)), INTENT(in), OPTIONAL :: soilstore_bldg_facet
      REAL(KIND(1D0)), INTENT(in), OPTIONAL :: runoff_bldg_facet

      REAL(KIND(1D0)), DIMENSION(nsurf) :: soilstore !Soil moisture of each surface type [mm]
      LOGICAL :: use_bldg_facet ! building balance supplied by the facets
      REAL(KIND(1D0)), DIMENSION(2) :: ev_shortfall_imperv !Evaporation shortfall that impervious surfaces could not supply [mm]

      ! =============================
      ! TS 01 Apr 2022:
      !   these variables were used as inout variables in the original code for water transfer between grids
      !  but they are not used in the new code, so they are removed here
      REAL(KIND(1D0)) :: surplusWaterBody !Extra runoff that goes to water body [mm] as specified by RunoffToWater

      ! REAL(KIND(1D0)) :: p_mm !Inputs to surface water balance

      REAL(KIND(1D0)), DIMENSION(nsurf) :: ev_surf !Evaporation

      REAL(KIND(1D0)), PARAMETER :: NotUsed = -55.5

      !Threshold for intense precipitation [mm hr-1]
      REAL(KIND(1D0)), PARAMETER :: IPThreshold_mmhr = 10 ! NB:this should be an input and can be specified. SG 25 Apr 2018

      ! the four facet aggregates describe one building balance: all or none
      use_bldg_facet = PRESENT(ev_bldg_facet) .AND. PRESENT(state_bldg_facet) &
                       .AND. PRESENT(soilstore_bldg_facet) .AND. PRESENT(runoff_bldg_facet)
      IF (.NOT. use_bldg_facet .AND. (PRESENT(ev_bldg_facet) .OR. PRESENT(state_bldg_facet) &
                                      .OR. PRESENT(soilstore_bldg_facet) .OR. PRESENT(runoff_bldg_facet))) THEN
         CALL set_supy_error(121, &
                             'cal_water_storage_surf: building facet aggregates must be supplied all together or not at all')
         ev_surf_out = -999.0D0
         state_surf_out = -999.0D0
         soilstore_surf_out = -999.0D0
         runoff_surf = -999.0D0
         runoffAGimpervious_grid = -999.0D0
         runoffAGveg_grid = -999.0D0
         runoffPipes_grid = -999.0D0
         runoffWaterBody_grid = -999.0D0
         RETURN
      END IF

      ev_surf = ev_surf_in
      soilstore = soilstore_surf_in

      ev_shortfall_imperv = 0.0D0
      surplusWaterBody = 0

      ! totals of this timestep, accumulated over the surfaces below
      runoffAGimpervious_grid = 0.0D0
      runoffAGveg_grid = 0.0D0
      runoffWaterBody_grid = 0.0D0

      runoff_surf = 0
      state_surf_out = 0

      DO is = 1, nsurf !For each surface in turn
         IF (is == BldgSurf .AND. use_bldg_facet) THEN
            IF (sfr_surf(is) > 0) THEN
               ev_surf(is) = ev_bldg_facet
               state_surf_out(is) = state_bldg_facet
               soilstore(is) = soilstore_bldg_facet
               runoff_surf(is) = runoff_bldg_facet
               CALL updateFlood( &
                  is, runoff_surf, & ! input:
                  sfr_surf, PipeCapacity, RunoffToWater, nsh_real, &
                  runoffAGimpervious_grid, surplusWaterBody, runoffAGveg_grid, runoffPipes_grid) ! inout:
            END IF
         ELSEIF (SnowFrac_in(is) == 0 .AND. sfr_surf(is) > 0) THEN

            !Surface water balance and soil store updates (can modify ev, updates state_id)
            CALL cal_water_storage( &
               is, sfr_surf, PipeCapacity, RunoffToWater, pin, & ! input:
               WU_surf, &
               drain_surf, AddWater_surf, addImpervious, nsh_real, state_surf_in, frac_water2runoff_surf, &
               addVeg, SoilStoreCap_surf, addWaterBody, FlowChange, StateLimit_surf, &
               runoffAGimpervious_grid, runoffAGveg_grid, runoffPipes_grid, ev_surf(is), soilstore, & ! inout:
               surplusWaterBody, ev_shortfall_imperv, runoffWaterBody_grid, & ! inout:
               runoff_surf, state_surf_out) !output:
         END IF

      END DO !end loop over surfaces

      ! update soilstore
      soilstore_surf_out = soilstore

      ! update evaporation
      ev_surf_out = ev_surf
      ! print *, 'cal_water_storage_surf: exiting'

   END SUBROUTINE cal_water_storage_surf

   FUNCTION use_building_facet_hydrology(storage_heat_method, net_radiation_method, snow_use, sfr_bldg) &
      RESULT(flag)
      ! Whether the building surface water balance is carried by the multi-layer
      ! roof and wall stores (EHC storage heat with SPARTACUS facets, gh#2196).
      ! The snow path keeps the single-store building balance of SnowCalc.
      IMPLICIT NONE
      INTEGER, INTENT(in) :: storage_heat_method
      INTEGER, INTENT(in) :: net_radiation_method
      INTEGER, INTENT(in) :: snow_use
      REAL(KIND(1D0)), INTENT(in) :: sfr_bldg ! building plan-area fraction [-]
      LOGICAL :: flag

      flag = storage_heat_method == SHM_EHC .AND. net_radiation_method > 1000 &
             .AND. snow_use == SNOW_DISABLED .AND. sfr_bldg > 0.0D0
   END FUNCTION use_building_facet_hydrology

   FUNCTION cal_building_facet_soilstore_cap( &
      nlayer, sfr_bldg, sfr_roof, SoilStoreCap_roof, sfr_wall, SoilStoreCap_wall) RESULT(cap_building)
      ! Soil-store capacity of all roof and wall facets, per unit building plan area [mm].
      ! Shared by the facet water balance and the grid soil-moisture capacity so the two
      ! use one definition (gh#2196).
      IMPLICIT NONE
      INTEGER, INTENT(in) :: nlayer
      REAL(KIND(1D0)), INTENT(in) :: sfr_bldg ! building plan-area fraction [-]
      REAL(KIND(1D0)), DIMENSION(nlayer), INTENT(in) :: sfr_roof ! roof area per grid area [-]
      REAL(KIND(1D0)), DIMENSION(nlayer), INTENT(in) :: SoilStoreCap_roof ! [mm]
      REAL(KIND(1D0)), DIMENSION(nlayer), INTENT(in) :: sfr_wall ! wall area per grid area [-]
      REAL(KIND(1D0)), DIMENSION(nlayer), INTENT(in) :: SoilStoreCap_wall ! [mm]
      REAL(KIND(1D0)) :: cap_building

      cap_building = cal_building_facet_aggregate( &
                     nlayer, sfr_bldg, sfr_roof, SoilStoreCap_roof, sfr_wall, SoilStoreCap_wall)
   END FUNCTION cal_building_facet_soilstore_cap

   FUNCTION cal_building_facet_aggregate( &
      nlayer, sfr_bldg, sfr_roof, x_roof, sfr_wall, x_wall) RESULT(x_building)
      ! Area-weighted total of a per-facet depth over all roof and wall facets, per unit
      ! building plan area [mm]. The one definition of every facet-to-building aggregate
      ! (gh#2196), so the ledger reconciled at the start of a step equals, bit for bit,
      ! the aggregate the facet water balance wrote at the end of the previous step.
      IMPLICIT NONE
      INTEGER, INTENT(in) :: nlayer
      REAL(KIND(1D0)), INTENT(in) :: sfr_bldg ! building plan-area fraction [-]
      REAL(KIND(1D0)), DIMENSION(nlayer), INTENT(in) :: sfr_roof ! roof area per grid area [-]
      REAL(KIND(1D0)), DIMENSION(nlayer), INTENT(in) :: x_roof ! depth per unit roof area [mm]
      REAL(KIND(1D0)), DIMENSION(nlayer), INTENT(in) :: sfr_wall ! wall area per grid area [-]
      REAL(KIND(1D0)), DIMENSION(nlayer), INTENT(in) :: x_wall ! depth per unit wall area [mm]
      REAL(KIND(1D0)) :: x_building

      IF (sfr_bldg > 0.0D0) THEN
         x_building = (DOT_PRODUCT(x_roof, sfr_roof) + DOT_PRODUCT(x_wall, sfr_wall))/sfr_bldg
      ELSE
         x_building = 0.0D0
      END IF
   END FUNCTION cal_building_facet_aggregate

   SUBROUTINE reconcile_building_facet_ledger( &
      storage_heat_method, net_radiation_method, snow_use, nlayer, & ! input:
      sfr_surf, sfr_roof, sfr_wall, & ! input:
      state_roof, soilstore_roof, state_wall, soilstore_wall, & ! input:
      state_surf, soilstore_surf) ! inout:
      ! Under EHC + SPARTACUS facets the roof and wall stores are the building water
      ! (gh#2196): set the building entries of the seven-surface ledger to their
      ! aggregate before any process reads them. On the first step this replaces the
      ! independently initialised single-store building state, so the storage change of
      ! that step is measured from the facet stores the step starts from; afterwards the
      ! ledger already holds this aggregate and the assignment changes nothing.
      ! Other regimes are left untouched.
      IMPLICIT NONE
      INTEGER, INTENT(in) :: storage_heat_method
      INTEGER, INTENT(in) :: net_radiation_method
      INTEGER, INTENT(in) :: snow_use
      INTEGER, INTENT(in) :: nlayer
      REAL(KIND(1D0)), DIMENSION(nsurf), INTENT(in) :: sfr_surf ! surface fractions [-]
      REAL(KIND(1D0)), DIMENSION(nlayer), INTENT(in) :: sfr_roof ! roof area per grid area [-]
      REAL(KIND(1D0)), DIMENSION(nlayer), INTENT(in) :: sfr_wall ! wall area per grid area [-]
      REAL(KIND(1D0)), DIMENSION(nlayer), INTENT(in) :: state_roof ! roof surface water [mm]
      REAL(KIND(1D0)), DIMENSION(nlayer), INTENT(in) :: soilstore_roof ! roof soil store [mm]
      REAL(KIND(1D0)), DIMENSION(nlayer), INTENT(in) :: state_wall ! wall surface water [mm]
      REAL(KIND(1D0)), DIMENSION(nlayer), INTENT(in) :: soilstore_wall ! wall soil store [mm]
      REAL(KIND(1D0)), DIMENSION(nsurf), INTENT(inout) :: state_surf ! surface water of each surface [mm]
      REAL(KIND(1D0)), DIMENSION(nsurf), INTENT(inout) :: soilstore_surf ! soil store of each surface [mm]

      IF (.NOT. use_building_facet_hydrology( &
          storage_heat_method, net_radiation_method, snow_use, sfr_surf(BldgSurf))) RETURN

      state_surf(BldgSurf) = cal_building_facet_aggregate( &
                             nlayer, sfr_surf(BldgSurf), sfr_roof, state_roof, sfr_wall, state_wall)
      soilstore_surf(BldgSurf) = cal_building_facet_aggregate( &
                                 nlayer, sfr_surf(BldgSurf), sfr_roof, soilstore_roof, sfr_wall, soilstore_wall)
   END SUBROUTINE reconcile_building_facet_ledger

   SUBROUTINE cal_facet_water_balance( &
      p_in, threshold, storage_drain_params, nsh_real, & ! input:
      state_in, soilstore_in, soilstore_cap, & ! input:
      ev, & ! inout:
      state_out, soilstore_out, runoff) ! output:
      ! Water balance of one roof or wall facet, all depths per unit facet area [mm].
      ! Closes exactly: state_out + soilstore_out - state_in - soilstore_in = p_in - ev - runoff.
      ! The surface store drains at the rate of an ordinary building surface, not by a
      ! fixed share per timestep (gh#3262). What drains fills the soil store of the
      ! facet first; the excess is runoff.
      IMPLICIT NONE
      REAL(KIND(1D0)), INTENT(in) :: p_in ! water reaching the facet [mm]
      REAL(KIND(1D0)), INTENT(in) :: threshold ! input above which water runs off at once [mm]
      REAL(KIND(1D0)), DIMENSION(6), INTENT(in) :: storage_drain_params ! storage and drainage parameters of the building surface
      REAL(KIND(1D0)), INTENT(in) :: nsh_real ! timesteps per hour
      REAL(KIND(1D0)), INTENT(in) :: state_in ! surface water at the start of the step [mm]
      REAL(KIND(1D0)), INTENT(in) :: soilstore_in ! soil store at the start of the step [mm]
      REAL(KIND(1D0)), INTENT(in) :: soilstore_cap ! soil store capacity [mm]
      REAL(KIND(1D0)), INTENT(inout) :: ev ! evaporation, limited by available water [mm]
      REAL(KIND(1D0)), INTENT(out) :: state_out ! surface water at the end of the step [mm]
      REAL(KIND(1D0)), INTENT(out) :: soilstore_out ! soil store at the end of the step [mm]
      REAL(KIND(1D0)), INTENT(out) :: runoff ! water leaving the facet [mm]

      REAL(KIND(1D0)) :: drain ! surface water drained to the soil store [mm]

      ! intense input runs off without reaching the surface store
      runoff = MAX(p_in - threshold, 0.0D0)

      ! drainage of the surface store. No modState: SUEWS_cal_Water checks whether the
      ! equation is too fast for the timestep, on the mean water of the building, which
      ! can miss a single facet that empties within the step.
      CALL drainage( &
         BldgSurf, state_in, storage_drain_params(6), storage_drain_params(2), & ! input:
         storage_drain_params(3), storage_drain_params(4), nsh_real, &
         drain) ! output:
      soilstore_out = soilstore_in + drain
      state_out = state_in + (p_in - runoff) - ev - drain

      IF (state_out < 0.0D0) THEN
         IF (soilstore_out + state_out >= 0.0D0) THEN
            ! the soil store supplies the surface deficit
            soilstore_out = soilstore_out + state_out
         ELSE
            ! not enough water: evaporation takes all the surface and soil water,
            ! so it stays continuous as demand crosses the water available
            ev = ev + state_out + soilstore_out
            soilstore_out = 0.0D0
         END IF
         state_out = 0.0D0
      END IF

      ! a saturated soil store sheds its excess as runoff
      IF (soilstore_out > soilstore_cap) THEN
         runoff = runoff + (soilstore_out - soilstore_cap)
         soilstore_out = soilstore_cap
      END IF
   END SUBROUTINE cal_facet_water_balance

   SUBROUTINE cal_water_storage_building( &
      pin, nsh_real, nlayer, sfr_bldg, water_in_bldg, storage_drain_params, & ! input:
      sfr_roof, SoilStoreCap_roof, & ! input:
      ev_roof, state_roof_in, soilstore_roof_in, & ! input:
      sfr_wall, SoilStoreCap_wall, & ! input:
      ev_wall, state_wall_in, soilstore_wall_in, & ! input:
      state_roof_out, soilstore_roof_out, runoff_roof, & ! general output:
      state_wall_out, soilstore_wall_out, runoff_wall, & ! general output:
      state_building, soilstore_building, runoff_building, ev_building, SoilStoreCap_building)
      ! Mass-conserving water balance of the multi-layer roof and wall facets (gh#2196).
      !
      ! Facet depths are per unit facet area; sfr_roof and sfr_wall convert them to
      ! volumes per unit grid area. The building aggregates are returned per unit
      ! building plan area (sfr_bldg), the convention of every other surface in the
      ! seven-surface ledger, so that
      !   d(state_building + soilstore_building) = pin + water_in_bldg - ev_building - runoff_building.
      ! Rain and water arriving on the building fall on the roofs (the plan-projected
      ! building area). Roof runoff leaves the building: gutters carry it past the
      ! walls (Grimmond and Oke, 1991, doi:10.1029/91WR00557, p. 1740), so walls
      ! receive no water and only lose what they start with (gh#3262).

      IMPLICIT NONE

      INTEGER, INTENT(in) :: nlayer !number of layers
      REAL(KIND(1D0)), INTENT(in) :: pin !Rain per time interval [mm]
      REAL(KIND(1D0)), INTENT(in) :: nsh_real !timesteps per hour
      REAL(KIND(1D0)), INTENT(in) :: sfr_bldg ! building plan-area fraction [-]
      REAL(KIND(1D0)), INTENT(in) :: water_in_bldg ! water use and drainage from other surfaces on to buildings [mm]
      REAL(KIND(1D0)), DIMENSION(6), INTENT(in) :: storage_drain_params ! storage and drainage parameters of the building surface

      ! input for generic roof facets
      REAL(KIND(1D0)), DIMENSION(nlayer), INTENT(in) :: sfr_roof ! roof area per grid area [-]
      REAL(KIND(1D0)), DIMENSION(nlayer), INTENT(in) :: SoilStoreCap_roof
      REAL(KIND(1D0)), DIMENSION(nlayer), INTENT(in) :: state_roof_in
      REAL(KIND(1D0)), DIMENSION(nlayer), INTENT(in) :: soilstore_roof_in
      REAL(KIND(1D0)), DIMENSION(nlayer), INTENT(inout) :: ev_roof

      ! input for generic wall facets
      REAL(KIND(1D0)), DIMENSION(nlayer), INTENT(in) :: sfr_wall ! wall area per grid area [-]
      REAL(KIND(1D0)), DIMENSION(nlayer), INTENT(in) :: SoilStoreCap_wall
      REAL(KIND(1D0)), DIMENSION(nlayer), INTENT(in) :: state_wall_in
      REAL(KIND(1D0)), DIMENSION(nlayer), INTENT(in) :: soilstore_wall_in
      REAL(KIND(1D0)), DIMENSION(nlayer), INTENT(inout) :: ev_wall

      ! output for generic roof facets
      REAL(KIND(1D0)), DIMENSION(nlayer), INTENT(out) :: state_roof_out
      REAL(KIND(1D0)), DIMENSION(nlayer), INTENT(out) :: soilstore_roof_out
      REAL(KIND(1D0)), DIMENSION(nlayer), INTENT(out) :: runoff_roof

      ! output for generic wall facets
      REAL(KIND(1D0)), DIMENSION(nlayer), INTENT(out) :: state_wall_out
      REAL(KIND(1D0)), DIMENSION(nlayer), INTENT(out) :: soilstore_wall_out
      REAL(KIND(1D0)), DIMENSION(nlayer), INTENT(out) :: runoff_wall

      ! aggregates per unit building plan area
      REAL(KIND(1D0)), INTENT(out) :: state_building !surface water of building facets [mm]
      REAL(KIND(1D0)), INTENT(out) :: soilstore_building !soil store of building facets [mm]
      REAL(KIND(1D0)), INTENT(out) :: runoff_building !runoff leaving the building facets [mm]
      REAL(KIND(1D0)), INTENT(out) :: ev_building !evaporation from building facets [mm]
      REAL(KIND(1D0)), INTENT(out) :: SoilStoreCap_building !soil store capacity of building facets [mm]

      !Threshold for intense precipitation [mm hr-1]
      REAL(KIND(1D0)), PARAMETER :: IPThreshold_mmhr = 10 ! NB:this should be an input and can be specified. SG 25 Apr 2018

      REAL(KIND(1D0)) :: IPThreshold ! intense-precipitation threshold per timestep [mm]
      REAL(KIND(1D0)) :: sfr_roof_total ! total roof area per grid area [-]
      REAL(KIND(1D0)) :: p_roof ! water reaching each roof [mm]
      REAL(KIND(1D0)) :: runoff_vol ! runoff leaving the building per grid area [mm]
      INTEGER :: i_layer

      IPThreshold = IPThreshold_mmhr/nsh_real
      sfr_roof_total = SUM(sfr_roof)
      runoff_vol = 0.0D0

      ! water reaching the building plan area falls on the roofs
      IF (sfr_roof_total > 0.0D0) THEN
         p_roof = (pin + water_in_bldg)*sfr_bldg/sfr_roof_total
      ELSE
         p_roof = 0.0D0
         runoff_vol = (pin + water_in_bldg)*sfr_bldg
      END IF

      DO i_layer = 1, nlayer
         ! ===== roof part =====
         CALL cal_facet_water_balance( &
            p_roof, IPThreshold, storage_drain_params, nsh_real, & ! input:
            state_roof_in(i_layer), soilstore_roof_in(i_layer), SoilStoreCap_roof(i_layer), &
            ev_roof(i_layer), & ! inout:
            state_roof_out(i_layer), soilstore_roof_out(i_layer), runoff_roof(i_layer)) ! output:

         ! ===== wall part =====
         ! no water reaches the walls
         CALL cal_facet_water_balance( &
            0.0D0, IPThreshold, storage_drain_params, nsh_real, & ! input:
            state_wall_in(i_layer), soilstore_wall_in(i_layer), SoilStoreCap_wall(i_layer), &
            ev_wall(i_layer), & ! inout:
            state_wall_out(i_layer), soilstore_wall_out(i_layer), runoff_wall(i_layer)) ! output:
         runoff_vol = runoff_vol + runoff_roof(i_layer)*sfr_roof(i_layer) + runoff_wall(i_layer)*sfr_wall(i_layer)
      END DO

      ! aggregated values per unit building plan area
      SoilStoreCap_building = cal_building_facet_soilstore_cap( &
                              nlayer, sfr_bldg, sfr_roof, SoilStoreCap_roof, sfr_wall, SoilStoreCap_wall)
      state_building = cal_building_facet_aggregate( &
                       nlayer, sfr_bldg, sfr_roof, state_roof_out, sfr_wall, state_wall_out)
      soilstore_building = cal_building_facet_aggregate( &
                           nlayer, sfr_bldg, sfr_roof, soilstore_roof_out, sfr_wall, soilstore_wall_out)
      ev_building = cal_building_facet_aggregate( &
                    nlayer, sfr_bldg, sfr_roof, ev_roof, sfr_wall, ev_wall)
      IF (sfr_bldg > 0.0D0) THEN
         runoff_building = runoff_vol/sfr_bldg
      ELSE
         runoff_building = 0.0D0
      END IF

   END SUBROUTINE cal_water_storage_building

   !------------------------------------------------------------------------------
   SUBROUTINE updateFlood( &
      is, runoff, & ! input:
      sfr_surf, PipeCapacity, RunoffToWater, nsh_real, &
      runoffAGimpervious, surplusWaterBody, runoffAGveg, runoffPipes) ! inout:

      IMPLICIT NONE

      INTEGER, INTENT(in) :: is
      REAL(KIND(1D0)), INTENT(in) :: sfr_surf(nsurf), runoff(nsurf), RunoffToWater
      REAL(KIND(1D0)), INTENT(in) :: PipeCapacity ! capacity of pipes to transfer water [mm h-1]
      REAL(KIND(1D0)), INTENT(in) :: nsh_real ! number of timesteps per hour
      REAL(KIND(1D0)), INTENT(inout) :: runoffAGimpervious, surplusWaterBody, runoffAGveg, runoffPipes

      REAL(KIND(1D0)) :: capacity ! water the pipes can take in one timestep [mm]

      capacity = PipeCapacity/nsh_real

      ! Add runoff to pipes
      runoffPipes = runoffPipes + (runoff(is)*sfr_surf(is))

      ! If pipe capacity is full, surface runoff occurs
      ! N.B. this will happen each loop (replicates pipes filling up)
      IF (runoffPipes > capacity) THEN

         !------Paved and building surface
         IF (is == PavSurf .OR. is == BldgSurf) THEN
            IF (sfr_surf(WaterSurf) > 0.0000001) THEN
               ! If there is some water present, the water surface will take some of the flood water (fraction RunoffToWater)
               ! RunoffToWater is specified in SUEWS_SiteSelect.txt
               runoffAGimpervious = runoffAGimpervious + (runoffPipes - capacity)*(1 - RunoffToWater)
               surplusWaterBody = surplusWaterBody + (runoffPipes - capacity)*RunoffToWater
            ELSE
               ! Otherwise, all flood water must go to runoff
               runoffAGimpervious = runoffAGimpervious + (runoffPipes - capacity)
            END IF
            !------other surfaces
         ELSEIF (is >= ConifSurf .AND. is <= BSoilSurf) THEN
            IF (sfr_surf(WaterSurf) > 0.0000001) THEN
               ! If there is some water present, the water surface will take some of the flood water (fraction RunoffToWater)
               runoffAGveg = runoffAGveg + (runoffPipes - capacity)*(1 - RunoffToWater)
               surplusWaterBody = surplusWaterBody + (runoffPipes - capacity)*RunoffToWater
            ELSE
               ! Otherwise, all flood water must go to runoff
               runoffAGveg = runoffAGveg + (runoffPipes - capacity)
            END IF
         END IF

         runoffPipes = capacity !Pipes are at their max capacity

      END IF !If runoff exceed pipe capacity

   END SUBROUTINE updateFlood
   !------------------------------------------------------------------------------

   !------------------------------------------------------------------------------
   SUBROUTINE cal_waterdist_infiltration_first( &
      sfr_surf, drain_surf, soilstore_surf, SoilStoreCap_surf, WaterDist_in, & ! input:
      WaterDist_eff) ! output:
      !------------------------------------------------------------------------------
      ! Infiltration before within-grid redistribution on pervious surfaces (gh#50).
      !
      ! Drainage from a land-pervious surface (ConifSurf:BSoilSurf) first enters
      ! that surface's soil store, up to the deficit of the store at the start of
      ! the timestep. Only the drainage left over after infiltration is routed by
      ! the WithinGridWaterDist fractions: its lateral shares go to the other
      ! surfaces, and its to_soilstore share enters the existing soil-storage and
      ! overflow calculation. Soil-supported evaporation in the same timestep can
      ! free room before the capacity clamp, so that share is not necessarily all
      ! runoff; only what still exceeds the capacity leaves through the overflow.
      ! When the start-of-step deficit accommodates all drainage, the configured
      ! fractions of that surface do not change the result.
      !
      ! This is expressed as a per-timestep effective distribution matrix: for each
      ! pervious contributor with drainage, the lateral rows are scaled by the
      ! post-infiltration share of drainage and the soil-store row takes the rest,
      ! so each column still sums to the same total. Downstream routines
      ! (ReDistributeWater, cal_water_storage, SnowCalc) are unchanged.
      !
      ! Two limits reproduce the previous behaviour exactly: a saturated soil store
      ! (deficit = 0) leaves the column unchanged, and to_soilstore = 1 has no
      ! lateral rows to scale. Impervious and water columns are never modified.
      !------------------------------------------------------------------------------
      IMPLICIT NONE

      REAL(KIND(1D0)), DIMENSION(nsurf), INTENT(in) :: sfr_surf !Surface fractions [-]
      REAL(KIND(1D0)), DIMENSION(nsurf), INTENT(in) :: drain_surf !Drainage of each surface type [mm]
      REAL(KIND(1D0)), DIMENSION(nsurf), INTENT(in) :: soilstore_surf !Soil store at the start of the timestep [mm]
      REAL(KIND(1D0)), DIMENSION(nsurf), INTENT(in) :: SoilStoreCap_surf !Capacity of soil store [mm]
      REAL(KIND(1D0)), DIMENSION(nsurf + 1, nsurf - 1), INTENT(in) :: WaterDist_in !Configured within-grid water distribution [-]
      REAL(KIND(1D0)), DIMENSION(nsurf + 1, nsurf - 1), INTENT(out) :: WaterDist_eff !Effective distribution for this timestep [-]

      INTEGER :: is
      REAL(KIND(1D0)) :: deficit !Soil store deficit [mm]
      REAL(KIND(1D0)) :: infil !Drainage infiltrated before redistribution [mm]
      REAL(KIND(1D0)) :: share_excess !Share of drainage left after infiltration [-]
      REAL(KIND(1D0)) :: lateral_in !Configured lateral share (rows 1:nsurf) [-]

      WaterDist_eff = WaterDist_in

      DO is = ConifSurf, BSoilSurf
         IF (sfr_surf(is) <= 0.0D0 .OR. drain_surf(is) <= 0.0D0) CYCLE

         deficit = MAX(SoilStoreCap_surf(is) - soilstore_surf(is), 0.0D0)
         infil = MIN(drain_surf(is), deficit)
         share_excess = (drain_surf(is) - infil)/drain_surf(is)

         lateral_in = SUM(WaterDist_in(1:nsurf, is))
         WaterDist_eff(1:nsurf, is) = WaterDist_in(1:nsurf, is)*share_excess
         WaterDist_eff(nsurf + 1, is) = WaterDist_in(nsurf + 1, is) + lateral_in*(1.0D0 - share_excess)
      END DO

   END SUBROUTINE cal_waterdist_infiltration_first
   !------------------------------------------------------------------------------

   !------------------------------------------------------------------------------
   SUBROUTINE ReDistributeWater( &
      SnowUse, WaterDist, sfr_surf, Drain, & ! input:
      AddWaterRunoff, AddWater) ! output:
      !Drainage moves into different parts defined by WaterDistSS_YYYY.txt. LJ 2010
      !AddWater(is) is that amount of water that is gained for each surface
      !Latest update takes snow into account. 22/03/2013 LJ
      !-------------------------------------------------------------------

      IMPLICIT NONE
      INTEGER, INTENT(in) :: SnowUse !Snow part used (1) or not used (0)

      REAL(KIND(1D0)), INTENT(in) :: WaterDist(nsurf + 1, nsurf - 1) !Within-grid water distribution to other surfaces and runoff/soil store [-]
      REAL(KIND(1D0)), INTENT(in) :: sfr_surf(nsurf) !Surface fractions [-]
      REAL(KIND(1D0)), INTENT(in) :: Drain(nsurf) !Drainage of each surface type [mm]

      REAL(KIND(1D0)), INTENT(out) :: AddWaterRunoff(nsurf) !Fraction of water going to runoff/sub-surface soil (WGWaterDist) [-]
      REAL(KIND(1D0)), INTENT(out) :: AddWater(nsurf) !Water from other surfaces (WGWaterDist in SUEWS_ReDistributeWater.f95) [mm]

      INTEGER :: i_receiver, i_contributor, i_surface
      INTEGER, PARAMETER :: NSurfDoNotReceiveDrainage = 0 !Number of surfaces that do not receive drainage water (green roof)

      !Fractions that go to runoff from each surface
      DO i_surface = 1, nsurf - 1 !not water in the calculation
         AddWaterRunoff(i_surface) = WaterDist(8, i_surface)
      END DO
      AddWaterRunoff(WaterSurf) = 0
      AddWater = 0

      DO i_receiver = 1, nsurf - NSurfDoNotReceiveDrainage !go through surfaces from 1 to 7. These gain water through drainage
         DO i_contributor = 1, nsurf - (NSurfDoNotReceiveDrainage + 1) !From where surface ii can gain water - can't gain water from itself

            IF (sfr_surf(i_receiver) /= 0) THEN !Water movement takes place only if surface fraction exists

               IF (SnowUse == SNOW_DISABLED) THEN
                  !No snow calculations!
                  AddWater(i_receiver) = AddWater(i_receiver) + &
                                         (Drain(i_contributor)*sfr_surf(i_contributor) &
                                          /sfr_surf(i_receiver))*WaterDist(i_receiver, i_contributor) !Original

               ELSE
                  !Snow included, This needs to be fixed at some point. LJ Mar 2013
                  AddWaterRunoff(i_contributor) = AddWaterRunoff(i_contributor) &
                                                  + WaterDist(i_receiver, i_contributor) !No receiving surface -> runoff
               END IF

            ELSE
               !If no receiving surface exists, water fraction goes to AddWaterRunoff
               AddWaterRunoff(i_contributor) = AddWaterRunoff(i_contributor) &
                                               + WaterDist(i_receiver, i_contributor)
            END IF
         END DO
      END DO

   END SUBROUTINE ReDistributeWater
   !------------------------------------------------------------------------------


   SUBROUTINE SUEWS_update_SoilMoist( &
      clock, config, forcing, siteInfo, & ! input
      modState) ! input/output:

      USE module_ctrl_type, ONLY: SUEWS_SITE, SUEWS_CLOCK, SUEWS_CONFIG, SUEWS_FORCING, &
                               LC_PAVED_PRM, LC_BLDG_PRM, LC_EVETR_PRM, LC_DECTR_PRM, &
                               LC_GRASS_PRM, LC_BSOIL_PRM, LC_WATER_PRM, &
                               HYDRO_STATE, SUEWS_STATE

      IMPLICIT NONE

      TYPE(SUEWS_CLOCK), INTENT(IN) :: clock
      TYPE(SUEWS_CONFIG), INTENT(IN) :: config
      TYPE(SUEWS_FORCING), INTENT(IN) :: forcing
      TYPE(SUEWS_SITE), INTENT(IN) :: siteInfo

      TYPE(SUEWS_STATE), INTENT(inout) :: modState
      REAL(KIND(1D0)), DIMENSION(nsurf) :: soilstore_surf

      REAL(KIND(1D0)), DIMENSION(nsurf) :: SoilStoreCap

      INTEGER :: is

      ASSOCIATE (hydroState => modState%hydroState)

         ASSOCIATE ( &
            sfr_surf => siteInfo%sfr_surf, &
            NonWaterFraction => siteInfo%NonWaterFraction, &
            pavedPrm => siteInfo%lc_paved, &
            bldgPrm => siteInfo%lc_bldg, &
            evetrPrm => siteInfo%lc_evetr, &
            dectrPrm => siteInfo%lc_dectr, &
            grassPrm => siteInfo%lc_grass, &
            bsoilPrm => siteInfo%lc_bsoil, &
            waterPrm => siteInfo%lc_water, &
            SoilMoistCap => hydroState%soil_moist_cap, &
            SoilState => hydroState%soil_state, &
            vsmd => hydroState%vsmd, &
            smd => hydroState%smd)

            soilstore_surf = hydroState%soil_store_surf

            ! sfr_surf = [pavedPrm%sfr, bldgPrm%sfr, evetrPrm%sfr, dectrPrm%sfr, grassPrm%sfr, bsoilPrm%sfr, waterPrm%sfr]
            SoilStoreCap(1) = pavedPrm%soil%soil_store_capacity
            SoilStoreCap(2) = bldgPrm%soil%soil_store_capacity
            SoilStoreCap(3) = evetrPrm%soil%soil_store_capacity
            SoilStoreCap(4) = dectrPrm%soil%soil_store_capacity
            SoilStoreCap(5) = grassPrm%soil%soil_store_capacity
            SoilStoreCap(6) = bsoilPrm%soil%soil_store_capacity
            SoilStoreCap(7) = waterPrm%soil%soil_store_capacity
            ! Under EHC + SPARTACUS facets the building soil store is the roof and wall
            ! facet stores (gh#2196), so its capacity is theirs.
            IF (use_building_facet_hydrology( &
                config%StorageHeatMethod, config%NetRadiationMethod, config%SnowUse, sfr_surf(BldgSurf))) THEN
               SoilStoreCap(BldgSurf) = cal_building_facet_soilstore_cap( &
                                        siteInfo%nlayer, sfr_surf(BldgSurf), &
                                        siteInfo%sfr_roof, siteInfo%ehc%soil_store_capacity_roof, &
                                        siteInfo%sfr_wall, siteInfo%ehc%soil_store_capacity_wall)
            END IF

            SoilMoistCap = 0 !Maximum capacity of soil store [mm] for whole surface
            SoilState = 0 !Area-averaged soil moisture [mm] for whole surface

            IF (NonWaterFraction /= 0) THEN !Soil states only calculated if soil exists. LJ June 2017
               DO is = 1, nsurf - 1 !No water body included
                  SoilMoistCap = SoilMoistCap + (SoilStoreCap(is)*sfr_surf(is)/NonWaterFraction)
                  SoilState = SoilState + (soilstore_surf(is)*sfr_surf(is)/NonWaterFraction)
               END DO
            END IF

            !If loop removed HCW 26 Feb 2015
            smd = SoilMoistCap - SoilState
            vsmd = cal_smd_veg(SoilStoreCap, soilstore_surf, sfr_surf)
         END ASSOCIATE
      END ASSOCIATE

   END SUBROUTINE SUEWS_update_SoilMoist
   !------------------------------------------------------------------------------

   ! calculate soil moisture deficit for vegetated surfaces only (for use in surface conductance)
   FUNCTION cal_smd_veg(SoilStoreCap, soilstore_id, sfr_surf) RESULT(vsmd)
      IMPLICIT NONE

      REAL(KIND(1D0)), INTENT(in), DIMENSION(nsurf) :: SoilStoreCap, soilstore_id, sfr_surf
      REAL(KIND(1D0)) :: vsmd

      REAL(KIND(1D0)), DIMENSION(nsurf) :: smd_surf
      REAL(KIND(1D0)), DIMENSION(3) :: surf_veg, smd_veg
      INTEGER :: is

      vsmd = 0

      ! calculate the soil moisture deficit for each vegetated surface
      smd_surf = SoilStoreCap - soilstore_id
      smd_veg = [(smd_surf(is), is=ConifSurf, GrassSurf)]

      ! calculate the fraction of each vegetated surface among all vegetated surfaces
      surf_veg = [(sfr_surf(is), is=ConifSurf, GrassSurf)]
      surf_veg = surf_veg/SUM(surf_veg)

      ! calculate the weighted soil moisture deficit for vegetated surfaces
      vsmd = DOT_PRODUCT(smd_veg, surf_veg)

   END FUNCTION cal_smd_veg

   !========== Calculate soil moisture of a whole grid ============
   SUBROUTINE SUEWS_cal_SoilState( &
      SMDMethod, xsmd, NonWaterFraction, SoilMoistCap, & !input
      SoilStoreCap_surf, surf_chang_per_tstep, &
      soilstore_surf, soilstore_surf_in, sfr_surf, &
      smd, smd_surf, tot_chang_per_tstep, SoilState, & !output
      modState) !optional: for thread-safe error logging

      IMPLICIT NONE
      ! INTEGER, PARAMETER :: nsurf = 7

      INTEGER, INTENT(in) :: SMDMethod
      REAL(KIND(1D0)), INTENT(in) :: xsmd
      REAL(KIND(1D0)), INTENT(in) :: NonWaterFraction
      REAL(KIND(1D0)), INTENT(in) :: SoilMoistCap

      REAL(KIND(1D0)), INTENT(in) :: surf_chang_per_tstep
      REAL(KIND(1D0)), DIMENSION(nsurf), INTENT(in) :: soilstore_surf !Soil moisture of each surface type [mm]
      REAL(KIND(1D0)), DIMENSION(nsurf), INTENT(in) :: soilstore_surf_in !Soil moisture of each surface type from previous timestep [mm]
      REAL(KIND(1D0)), DIMENSION(nsurf), INTENT(in) :: sfr_surf
      REAL(KIND(1D0)), DIMENSION(nsurf), INTENT(in) :: SoilStoreCap_surf !Capacity of soil store for each surface [mm]

      REAL(KIND(1D0)), DIMENSION(nsurf), INTENT(out) :: smd_surf !smd for each surface
      REAL(KIND(1D0)), INTENT(out) :: SoilState !Area-averaged soil moisture [mm] for whole surface
      REAL(KIND(1D0)), INTENT(out) :: smd !One value for whole surface
      REAL(KIND(1D0)), INTENT(out) :: tot_chang_per_tstep !Change in surface state_id
      TYPE(SUEWS_STATE), INTENT(INOUT), OPTIONAL :: modState

      REAL(KIND(1D0)), PARAMETER :: NotUsed = -999
      REAL(KIND(1D0)), PARAMETER :: NAN = -999
      INTEGER :: is

      SoilState = 0 !Area-averaged soil moisture [mm] for whole surface
      IF (NonWaterFraction /= 0) THEN !Fixed for water surfaces only
         DO is = 1, nsurf - 1 !No water body included
            SoilState = SoilState + (soilstore_surf(is)*sfr_surf(is)/NonWaterFraction)
            IF (SoilState < 0) THEN
               CALL ErrorHint(62, 'SUEWS_Calculations: total SoilState < 0 (just added surface is) ', SoilState, NotUsed, is, modState)
               IF (supy_error_flag()) RETURN
            ELSEIF (SoilState > SoilMoistCap) THEN
               CALL ErrorHint(62, 'SUEWS_Calculations: total SoilState > capacity (just added surface is) ', SoilState, NotUsed, is, modState)
               IF (supy_error_flag()) RETURN
               !SoilMoist_state=SoilMoistCap !What is this LJ 10/2010 - QUESTION: SM exceeds capacity, but where does extra go?HCW 11/2014
            END IF
         END DO !end loop over surfaces
         ! SoilState = DOT_PRODUCT(soilstore_id(1:nsurf - 1), sfr_surf(1:nsurf - 1))/NonWaterFraction
         ! IF (SoilState < 0) THEN
         !    CALL ErrorHint(62, 'SUEWS_Calculations: total SoilState < 0 (just added surface is) ', SoilState, NotUsed, is)
         ! ELSEIF (SoilState > SoilMoistCap) THEN
         !    CALL ErrorHint(62, 'SUEWS_Calculations: total SoilState > capacity (just added surface is) ', SoilState, NotUsed, is)
         !    !SoilMoist_state=SoilMoistCap !What is this LJ 10/2010 - QUESTION: SM exceeds capacity, but where does extra go?HCW 11/2014
         ! ENDIF
      END IF

      ! Calculate soil moisture deficit
      smd = SoilMoistCap - SoilState !One value for whole surface
      smd_surf = SoilStoreCap_surf - soilstore_surf !smd for each surface

      ! Soil stores can change after horizontal water movements
      ! Calculate total change in surface and soil state_id
      tot_chang_per_tstep = surf_chang_per_tstep !Change in surface state_id
      DO is = 1, (nsurf - 1) !No soil for water surface (so change in soil moisture is zero)
         tot_chang_per_tstep = tot_chang_per_tstep + ((soilstore_surf(is) - soilstore_surf_in(is))*sfr_surf(is)) !Add change in soil state_id
      END DO

      IF (SMDMethod > SMD_MODELLED) THEN ! use observed value
         !  smd_nsurf=NAN
         smd_surf = NAN
         smd = xsmd
      END IF

   END SUBROUTINE SUEWS_cal_SoilState
   !===================================================================================

   SUBROUTINE SUEWS_cal_HorizontalSoilWater( &
      sfr_surf, & ! input: ! surface fractions
      SoilStoreCap_surf, & !Capacity of soil store for each surface [mm]
      SoilDepth_surf, & !Depth of sub-surface soil store for each surface [mm]
      SatHydraulicConduct_surf, & !Saturated hydraulic conductivity for each soil subsurface [mm s-1]
      SurfaceArea, & !Surface area of the study area [m2]
      NonWaterFraction, & ! sum of surface cover fractions for all except water surfaces
      tstep_real, & !tstep cast as a real for use in calculations
      soilstore_surf, & ! inout: !Soil moisture of each surface type [mm]
      runoffSoil_surf, & !Soil runoff from each soil sub-surface [mm]
      runoffSoil_per_tstep & !  output:!Runoff to deep soil per timestep [mm] (for whole surface, excluding water body)
      )
      !Transfers water in soil stores of land surfaces LJ (2010)
      !Change the model to use varying hydraulic conductivity instead of constant value LJ (7/2011)
      !If one of the surface's soil_depth is zero, no water movement is considered
      ! LJ  15/06/2017 Modification:   - Moved location of runoffSoil_per_tstep within previous if-loop to avoid dividing with zero with 100% water surface
      ! HCW 22/02/2017 Modifications:  - Minor bug fixed in VWC1/B_r1 comparison - if statements reversed
      ! HCW 13/08/2014 Modifications:  - Order of surfaces reversed (for both is and jj loops)
      !                                - Number of units (e.g. properties) added to distance calculation
      ! HCW 12/08/2014 Modifications:  - Distance changed from m to mm in dI_dt calculation
      !                                - dI_dt [mm s-1] multiplied by no. seconds in timestep -> dI [mm]
      !                                - if MatPot is set to max. value (100000 mm), Km set to 0 mm s-1
      !                                - Provide parameters for residual volumetric soil moisture [m3 m-3]
      !                                   (currently hard coded as 0.1 m3 m-3 for testing)
      !------------------------------------------------------

      IMPLICIT NONE

      REAL(KIND(1D0)), INTENT(in) :: sfr_surf(nsurf) ! surface fractions
      REAL(KIND(1D0)), INTENT(in) :: SoilStoreCap_surf(nsurf) !Capacity of soil store for each surface [mm]
      REAL(KIND(1D0)), INTENT(in) :: SoilDepth_surf(nsurf) !Depth of sub-surface soil store for each surface [mm]
      REAL(KIND(1D0)), INTENT(in) :: SatHydraulicConduct_surf(nsurf) !Saturated hydraulic conductivity for each soil subsurface [mm s-1]
      REAL(KIND(1D0)), INTENT(in) :: SurfaceArea !Surface area of the study area [m2]
      REAL(KIND(1D0)), INTENT(in) :: NonWaterFraction ! sum of surface cover fractions for all except water surfaces
      REAL(KIND(1D0)), INTENT(in) :: tstep_real !tstep cast as a real for use in calculations

      REAL(KIND(1D0)), DIMENSION(nsurf), INTENT(inout) :: soilstore_surf !Soil moisture of each surface type [mm]
      REAL(KIND(1D0)), DIMENSION(nsurf), INTENT(out) :: runoffSoil_surf !Soil runoff from each soil sub-surface [mm]

      REAL(KIND(1D0)), INTENT(out) :: runoffSoil_per_tstep !Runoff to deep soil per timestep [mm] (for whole surface, excluding water body)

      INTEGER :: jj, is
      REAL(KIND(1D0)) :: &
         DimenWaterCon1, DimenWaterCon2, &
         SoilMoistCap_Vol1, &
         SoilMoist_vol1, &
         SoilMoistCap_Vol2, &
         SoilMoist_vol2, &
         B_r1, MatPot1, Km1, &
         B_r2, MatPot2, Km2, &
         Distance, KmWeight, dI, &
         dI_dt !Water flow between two stores

      REAL(KIND(1D0)), PARAMETER :: &
         alphavG = 0.0005, & !Set alphavG to match value in van Genuchten (1980) [mm-1]
         NUnits = 1 !Can change to represent plot/base unit size

      ! SoilMoist_vol1,2     = Volumetric soil moisture [m3 m-3]
      ! SoilMoistCap_vol1,2  = Volumetric soil moisture capacity [m3 m-3] (from FunctionalTypes)
      ! MatPot1,2            = Water potential (i.e. pressure head) of store [mm]
      ! DimenWaterCon1,2     = Dimensionless water content, or relative saturation [-]
      ! Distance             = Distance between two stores [m]
      ! B_r1,2               = Residual volumetric soil moisture [m3 m-3]
      ! Km1,2                = Hydraulic conductivity of store [mm s-1]
      ! KmWeight             = Weighted hydraulic conductivity [mm s-1]
      ! alphavG              = Parameter (could depend on soil texture) [mm-1]
      ! dI                   = Water flow between stores [mm] dI = dI_dt * no. secs in each timestep
      !                         if dI > 0, first surface gains water, second surface loses water
      ! NUnits               = Number of repeating units (e.g. properties, blocks) for distance calculation [-]
      runoffSoil_surf = 0
      runoffSoil_per_tstep = 0

      DO is = 1, nsurf - 1 !nsurf-1,1,-1  !Loop through each surface, excluding water surface (runs backwards as of 13/08/2014, HCW)

         IF (sfr_surf(is) /= 0 .AND. SoilStoreCap_surf(is) > 0) THEN !If particular surface area exists
            ! and is capable of storing water (SoilStoreCap [mm])
            DO jj = is + 1, nsurf - 1 !is-1,1,-1  !Sub-loop through remaining surfaces (runs backwards as of 13/08/2014, HCW)

               IF (sfr_surf(jj) /= 0 .AND. SoilStoreCap_surf(jj) > 0) THEN !If other surface area exists
                  ! and is capable of storing water

                  ! ---- For surface 1 -----------------------------------------------------
                  ! Calculate non-saturated VWC
                  SoilMoistCap_Vol1 = SoilStoreCap_surf(is)/SoilDepth_surf(is) !Volumetric soil moisture capacity [m3 m-3] (i.e. saturated VWC)
                  SoilMoist_vol1 = soilstore_surf(is)/SoilDepth_surf(is) !Volumetric soil moisture [m3 m-3]

                  !B_r1=SoilMoistCap_Vol1-SoilMoist_vol1  !Residual soil moisture content [m3 m-3]
                  B_r1 = 0.1 !HCW 12/08/2014 Temporary fix
                  ! Need to add residual soil moisture values to FunctionalTypes
                  !B_r1=VolSoilMoistRes(is) !Residual soil moisture content [m3 m-3]

                  !Order of if statements reversed HCW 22 Feb 2017
                  !If soil moisture less than or equal to residual value, set MatPot to max and Km to 0 to suppress water movement
                  IF (B_r1 >= SoilMoist_vol1) THEN
                     MatPot1 = 100000
                     Km1 = 0 !Added by LJ in Nov 2013
                     ! Otherwise, there should be enough water in the soil to allow horizontal transfer
                  ELSE
                     DimenWaterCon1 = (SoilMoist_vol1 - B_r1)/(SoilMoistCap_Vol1 - B_r1) !Dimensionless water content [-]

                     ! If very large or very small, adjust for calculation of MatPot and Km
                     IF (DimenWaterCon1 > 0.99999) THEN
                        DimenWaterCon1 = DimenWaterCon1 - 0.0001 !This cannot equal 1
                     END IF

                     IF (DimenWaterCon1 < 0.00000005) THEN
                        DimenWaterCon1 = DimenWaterCon1 + 0.0000001 !Added HCW 22 Feb 2017
                     END IF

                     !van Genuchten (1980), with n=2 and m = 1-1/n = 1/2
                     !Water potential of first store [mm] (van Genuchten 1980, Eq 3 rearranged)
                     MatPot1 = SQRT(1/DimenWaterCon1**2 - 1)/alphavG

                     !Hydraulic conductivity of first store [mm s-1] (van Genuchten 1980, Eq 8)
                     Km1 = SatHydraulicConduct_surf(is)*SQRT(DimenWaterCon1)*(1 - (1 - DimenWaterCon1**2)**0.5)**2

                     !Check this value (HCW 12/08/2014)
                     IF (MatPot1 > 100000) THEN
                        MatPot1 = 100000 !Max. potential is 100000 mm (van Genuchten 1980)
                        Km1 = 0 !Added by HCW 12/08/2014
                     END IF

                  END IF

                  ! ---- For surface 2 -----------------------------------------------------
                  ! Calculate non-saturated VWC
                  SoilMoistCap_Vol2 = SoilStoreCap_surf(jj)/SoilDepth_surf(jj) !Volumetric soil moisture capacity [m3 m-3] (i.e. saturated VWC)
                  SoilMoist_vol2 = soilstore_surf(jj)/SoilDepth_surf(jj) !Volumetric soil moisture [m3 m-3]

                  !B_r2=SoilMoistCap_Vol2-SoilMoist_vol2  !Residual soil moisture content [m3 m-3]
                  B_r2 = 0.1 !HCW 12/08/2014 Temporary fix
                  ! Need to add residual soil moisture values to FunctionalTypes
                  !B_r2=VolSoilMoistRes(jj) !Residual soil moisture content [m3 m-3]

                  !If soil moisture below residual value, set MatPot to maximum
                  IF (B_r2 >= SoilMoist_vol2) THEN
                     MatPot2 = 100000
                     Km2 = 0 !Added by LJ in Nov 2013
                  ELSE
                     DimenWaterCon2 = (SoilMoist_vol2 - B_r2)/(SoilMoistCap_Vol2 - B_r2) !Dimensionless water content [-]

                     IF (DimenWaterCon2 > 0.99999) THEN
                        DimenWaterCon2 = DimenWaterCon2 - 0.0001 !This cannot equal 1
                     END IF

                     IF (DimenWaterCon2 < 0.00000005) THEN
                        DimenWaterCon2 = DimenWaterCon2 + 0.0000001 !Added HCW 22 Feb 2017
                     END IF
                     !van Genuchten (1980), with n=2 and m = 1-1/n = 1/2
                     !Water potential of second store [mm] (van Genuchten 1980, Eq 3 rearranged)
                     MatPot2 = SQRT(1/DimenWaterCon2**2 - 1)/alphavG

                     !Hydraulic conductivity of second store [mm s-1] (van Genuchten 1980, Eq 8)
                     Km2 = SatHydraulicConduct_surf(jj)*SQRT(DimenWaterCon2)*(1 - (1 - DimenWaterCon2**2)**0.5)**2

                     IF ((MatPot2) > 100000) THEN
                        MatPot2 = 100000 !Max. potential is 100000 mm (van Genuchten 1980)
                        Km2 = 0 !Added by HCW 12/08/2014
                     END IF

                  END IF

                  ! ------------------------------------------------------------------------

                  !Find distance between the two stores (see Jarvi et al. 2011)
                  !SurfaceArea in m2 (changed from ha to m2 n SUEWS_Initial), so Distance in m
                  Distance = (SQRT(sfr_surf(is)*SurfaceArea/NUnits) + SQRT(sfr_surf(jj)*SurfaceArea/NUnits))/2

                  !Calculate areally-weighted hydraulic conductivity [mm s-1]
                  KmWeight = (sfr_surf(is)*Km1 + sfr_surf(jj)*Km2)/(sfr_surf(is) + sfr_surf(jj))

                  !Find water flow between the two stores [mm s-1] (Green-Ampt equation, Hillel 1971)
                  !Multiply Distance by 1000 to convert m to mm (HCW 12/08/2014)
                  dI_dt = -(KmWeight)*(-MatPot1 + MatPot2)/(Distance*1000)

                  !Multiply dI_dt by number of seconds in timestep to convert mm s-1 to mm
                  !Added by HCW 12/08/2014
                  dI = dI_dt*tstep_real !Use dI instead of dI_dt in the following calculations

                  !Move water (in mm) ------------------------------------------------------
                  !Water moves only if (i) there is sufficient water to move and (ii) there is space to move it

                  ! If there is sufficient water in both surfaces, allow movement of dI to occur
                  IF ((soilstore_surf(jj) >= dI*sfr_surf(is)/sfr_surf(jj)) .AND. ((soilstore_surf(is) + dI) >= 0)) THEN
                     soilstore_surf(is) = soilstore_surf(is) + dI
                     soilstore_surf(jj) = soilstore_surf(jj) - dI*sfr_surf(is)/sfr_surf(jj) !Check (HCW 13/08/2014) - QUESTION: why adjust for jj and not is?

                     ! If insufficient water in first surface to move dI, instead move as much as possible
                  ELSEIF ((soilstore_surf(is) + dI) < 0) THEN
                     soilstore_surf(jj) = soilstore_surf(jj) + soilstore_surf(is)*sfr_surf(is)/sfr_surf(jj) !HCW 12/08/2014 switched order of these two lines
                     soilstore_surf(is) = 0 !Check (HCW 13/08/2014) - QUESTION: can SM actually go to zero, or is this inconsistent with SMres?

                     ! If insufficient water in second surface to move dI, instead move as much as possible
                  ELSE
                     soilstore_surf(is) = soilstore_surf(is) + soilstore_surf(jj)*sfr_surf(jj)/sfr_surf(is)
                     soilstore_surf(jj) = 0
                  END IF

                  !If soil moisture exceeds capacity, excess goes to soil runoff (first surface)
                  IF (soilstore_surf(is) > SoilStoreCap_surf(is)) THEN
                     runoffSoil_surf(is) = runoffSoil_surf(is) + (soilstore_surf(is) - SoilStoreCap_surf(is))
                     soilstore_surf(is) = SoilStoreCap_surf(is)
                     !elseif (soilstore_id(is)<0) then  !HCW 13/08/2014 commented out as should never be true here anyway...
                     !   soilstore_id(is)=0             ! ... and if so, need to do more here (i.e. account for other water too)
                  END IF

                  !If soil moisture exceeds capacity, excess goes to soil runoff (second surface)
                  IF (soilstore_surf(jj) > SoilStoreCap_surf(jj)) THEN
                     runoffSoil_surf(jj) = runoffSoil_surf(jj) + (soilstore_surf(jj) - SoilStoreCap_surf(jj))
                     soilstore_surf(jj) = SoilStoreCap_surf(jj)
                     !elseif (soilstore_id(jj)<0) then  !HCW 13/08/2014 commented out (as above)
                     !         soilstore_id(jj)=0
                  END IF

               END IF !end if second surface exists and is capable of storing water

            END DO !end jj loop over second surface

            runoffSoil_per_tstep = runoffSoil_per_tstep + (runoffSoil_surf(is)*sfr_surf(is)/NonWaterFraction) !Excludes water body. Moved here as otherwise code crashed when NonWaterFraction=0

         END IF !end if first surface exists and is capable of storing water

         !runoffSoil_per_tstep=runoffSoil_per_tstep+(runoffSoil(is)*sfr_surf(is)/NonWaterFraction)  !Excludes water body

      END DO !is loop over first surface

   END SUBROUTINE SUEWS_cal_HorizontalSoilWater

   !===================================================================================
   SUBROUTINE SUEWS_cal_WaterUse( &
      clock, config, forcing, siteInfo, & ! input
      modState) ! input/output:
      ! anthroEmisState, hydroState) ! INout:
      ! Conversion of water use (irrigation)
      ! Last modified:
      ! TS 30 Nov 2019  - allow external water use for all surfaces
      !                    (previously only on vegetated surfaces)
      ! TS 30 Oct 2018  - fixed a bug in external water use
      ! TS 08 Aug 2017  - addded explicit interface
      ! LJ  6 Apr 2017  - WUchoice changed to WaterUseMethod
      ! TK 14 Mar 2017  - Corrected the variable name WUAreaEveTr_m2 -> WUAreaGrass_m2 (row 35)
      !                   Corrected conversion from m to mm /1000 -> *1000 (row 47 and 60)
      ! LJ 27 Jan 2016  - Removing Tab:s and cleaning the code
      ! HCW 12 Feb 2015 - Water use [mm] now inidcates the amount of water supplied for each surface
      ! HCW 26 Jan 2015 - Water use [mm] is the same for each surface at the moment and indicates the
      !                    amount of water supplied for each irrigated area
      !
      ! To Do:
      !        - Add functionality for water on paved surfaces (street cleaning, fountains)
      !------------------------------------------------------------------------------

      USE module_ctrl_type, ONLY: SUEWS_SITE, SUEWS_CLOCK, SUEWS_CONFIG, SUEWS_FORCING, &
                               LC_PAVED_PRM, LC_BLDG_PRM, LC_EVETR_PRM, LC_DECTR_PRM, &
                               LC_GRASS_PRM, LC_BSOIL_PRM, LC_WATER_PRM, &
                               IRRIGATION_PRM, anthroEmis_STATE, &
                               HYDRO_STATE, SUEWS_STATE
      USE module_util_time, ONLY: cal_profile_hour, cal_weekday_index
      USE module_ctrl_input_profile, ONLY: get_Prof_SpecTime_sum
      USE module_ctrl_const_physconst, ONLY: sec_per_hour
      IMPLICIT NONE

      TYPE(SUEWS_CLOCK), INTENT(IN) :: clock
      TYPE(SUEWS_CONFIG), INTENT(IN) :: config
      TYPE(SUEWS_FORCING), INTENT(IN) :: forcing
      TYPE(SUEWS_SITE), INTENT(IN) :: siteInfo
      ! INTEGER, PARAMETER :: nsurf = 7
      TYPE(SUEWS_STATE), INTENT(INout) :: modState

      REAL(KIND(1D0)) :: SurfaceArea !Surface area of the study area [m2]

      REAL(KIND(1D0)), DIMENSION(0:23, 2) :: WUProfA_24hr !Automatic water use profiles at hourly scales
      REAL(KIND(1D0)), DIMENSION(0:23, 2) :: WUProfM_24hr !Manual water use profiles at hourly scales

      REAL(KIND(1D0)) :: wu_EveTr !Water use for evergreen trees/shrubs [mm]
      REAL(KIND(1D0)) :: wu_DecTr !Water use for deciduous trees/shrubs [mm]
      REAL(KIND(1D0)) :: wu_Grass !Water use for grass [mm]

      REAL(KIND(1D0)), DIMENSION(nsurf) :: IrrFrac !faction of irrigated part in each surface [-]
      REAL(KIND(1D0)), DIMENSION(nsurf) :: WUArea !water use area [m2] for each surface type

      REAL(KIND(1D0)) :: WUAreaTotal_m2
      REAL(KIND(1D0)) :: InternalWaterUse !Internal water use for the model timestep [mm]
      REAL(KIND(1D0)) :: flag_WuM ! assigned before use; no initialiser, which would imply SAVE (GH#1741)
      REAL(KIND(1D0)) :: wu !Water use for the model timestep [mm]
      INTEGER :: ih !Hour corrected for Daylight savings
      INTEGER :: iu !1=weekday OR 2=weekend
      INTEGER :: tstep ! timestep in second
      REAL(KIND(1D0)), PARAMETER :: NAN = -999.
      REAL(KIND(1D0)) :: OverUse
      REAL(KIND(1D0)) :: rain_cum_daily ! accumulated daily rainfall

      REAL(KIND(1D0)) :: WUProfA_tstep ! automatic water use profile value at tstep
      REAL(KIND(1D0)) :: WUProfM_tstep ! mannual water use profile value at tstep

      ASSOCIATE ( &
         anthroEmisState => modState%anthroEmisState, &
         hydroState => modState%hydroState &
         )
         ASSOCIATE ( &
            pavedPrm => siteInfo%lc_paved, &
            bldgPrm => siteInfo%lc_bldg, &
            grassPrm => siteInfo%lc_grass, &
            dectrPrm => siteInfo%lc_dectr, &
            evetrPrm => siteInfo%lc_evetr, &
            bsoilPrm => siteInfo%lc_bsoil, &
            waterPrm => siteInfo%lc_water, &
            irrPrm => siteInfo%irrigation &
            )
            ASSOCIATE ( &
               SurfaceArea => siteInfo%SurfaceArea, &
               sfr_surf => siteInfo%sfr_surf, &
               InternalWaterUse_h => irrPrm%InternalWaterUse_h, &
               HDD_id => anthroEmisState%HDD_id, &
               wu_day_auto => hydroState%wu_day_auto, &
               wu_day_manual => hydroState%wu_day_manual, &
               WaterUseMethod => config%WaterUseMethod, &
               wu_mm_paved => forcing%Wu_mm_paved, &
               wu_mm_bldgs => forcing%Wu_mm_bldgs, &
               wu_mm_evetr => forcing%Wu_mm_evetr, &
               wu_mm_dectr => forcing%Wu_mm_dectr, &
               wu_mm_grass => forcing%Wu_mm_grass, &
               wu_mm_bsoil => forcing%Wu_mm_bsoil, &
               wu_mm_water => forcing%Wu_mm_water, &
               wu_surf => hydroState%wu_surf, &
               wu_int => hydroState%wu_int, &
               wu_ext => hydroState%wu_ext, &
               it => clock%it_st, &
               nsh_real => clock%nsh_real, &
               NSH => clock%NSH, &
               DLS => clock%DLS, &
               imin => clock%imin_st &
               )

               ! sfr_surf = [pavedPrm%sfr, bldgPrm%sfr, evetrPrm%sfr, dectrPrm%sfr, grassPrm%sfr, bsoilPrm%sfr, waterPrm%sfr]
               WUProfA_24hr(:, 1) = irrPrm%wuprofa_24hr_working
               WUProfA_24hr(:, 2) = irrPrm%wuprofa_24hr_holiday
               WUProfM_24hr(:, 1) = irrPrm%wuprofm_24hr_working
               WUProfM_24hr(:, 2) = irrPrm%wuprofm_24hr_holiday
               ! NB: set OverUse as 0 as done module_constants, TS 22 Oct 2017
               ! and the logic for calculating OverUse to be determined
               OverUse = 0

               ! initialise wu
               wu = 0

               ! timestep in second
               tstep = INT(sec_per_hour/NSH)

               ! accumulated daily rainfall
               rain_cum_daily = HDD_id(11)

               ! Irrigated Fraction of each surface
               ! TS: as of 20191130, assuming irrigation fraction as ONE except for vegetated surfaces

               ! Irrigated Fraction of each surface
               ! TS: 20200409, add irrigation fractions for all surfaces
               IrrFrac = [pavedPrm%irrigation_fraction_paved, bldgPrm%irrigation_fraction_bldgs, &
                          evetrPrm%irrigation_fraction_evetr, dectrPrm%irrigation_fraction_dectr, grassPrm%irrigation_fraction_grass, &
                          bsoilPrm%irrigation_fraction_bsoil, waterPrm%irrigation_fraction_water]

               ! --------------------------------------------------------------------------------
               ! Resolved per-surface observed water-use inputs passed to the kernel
               ! are depths [mm] accumulated over the forcing interval.
               IF (WaterUseMethod == WATER_USE_OBSERVED) THEN !If water use is observed
                  ! Reset per-surface observed water use each timestep so a
                  ! surface whose forcing column is missing (-999 sentinel)
                  ! contributes zero rather than inheriting the previous
                  ! timestep's value (wu_surf is persistent hydro state).
                  wu_surf = 0.0D0
                  IF (Wu_mm_paved /= -999) THEN
                     wu_surf(1) = Wu_mm_paved
                  END IF
                  IF (Wu_mm_bldgs /= -999) THEN
                     wu_surf(2) = Wu_mm_bldgs
                  END IF
                  IF (Wu_mm_evetr /= -999) THEN
                     wu_surf(3) = Wu_mm_evetr
                  END IF
                  IF (Wu_mm_dectr /= -999) THEN
                     wu_surf(4) = Wu_mm_dectr
                  END IF
                  IF (Wu_mm_grass /= -999) THEN
                     wu_surf(5) = Wu_mm_grass
                  END IF
                  IF (Wu_mm_bsoil /= -999) THEN
                     wu_surf(6) = Wu_mm_bsoil
                  END IF
                  IF (Wu_mm_water /= -999) THEN
                     wu_surf(7) = Wu_mm_water
                  END IF
                  wu = DOT_PRODUCT(wu_surf, sfr_surf)

               ! --------------------------------------------------------------------------------
               ! If water use is modelled, calculate at timestep of model resolution [mm]
               ELSEIF (WaterUseMethod == WATER_USE_MODELLED) THEN !If water use is modelled

                  ! Profile-hour (daylight saving) and delivery-day weekday/weekend index
                  ! (GH#1559, GH#2381, GH#2333: derived once per step in SUEWS_cal_clock
                  ! so the closing 00:00 interval uses the same delivery day as the wu_day_* budgets).
                  ih = cal_profile_hour(it, DLS)
                  iu = cal_weekday_index(clock%deliv_dow_st)

                  ! ---- Automatic irrigation ----
                  WUProfA_tstep = get_Prof_SpecTime_sum(ih, imin, 0, WUProfA_24hr(:, iu), tstep)

                  ! ---- Manual irrigation ----
                  flag_WuM = 1 !Initialize flag_WuM to 1, but if raining, reduce manual fraction of water use
                  ! If cumulative daily precipitation exceeds 2 mm
                  IF (rain_cum_daily > 2) THEN !.and.WUDay(id-1,3)>0) then !Commented out HCW 23/01/2015
                     flag_WuM = 0 ! 0 -> No manual irrigation if raining
                  END IF

                  ! Add manual to automatic to find total irrigation
                  WUProfM_tstep = get_Prof_SpecTime_sum(ih, imin, 0, WUProfM_24hr(:, iu), tstep)

                  ! sum up irrigation amount of automatic and manual approaches
                  ! wu_day_auto and wu_day_manual are per-surface daily budgets [mm]
                  ! (non-vegetated slots are zero, see update_WaterUse)
                  wu_surf = WUProfA_tstep*wu_day_auto + WUProfM_tstep*wu_day_manual*flag_WuM
                  ! apply irrigation fraction: part of land covers are not irrigated
                  wu_surf = wu_surf*IrrFrac

                  ! Total water use for the whole study area [mm]
                  ! wu = wu_EveTr*sfr_surf(ConifSurf) + wu_DecTr*sfr_surf(DecidSurf) + wu_Grass*sfr_surf(GrassSurf)
                  wu = DOT_PRODUCT(wu_surf, sfr_surf)

               END IF !End WU_choice
               ! --------------------------------------------------------------------------------

               ! Internal water use is supplied in SUEWS_Irrigation in mm h-1
               ! Convert to mm for the model timestep
               InternalWaterUse = InternalWaterUse_h/nsh_real

               ! Remove InternalWaterUse from the total water use
               wu_ext = wu - (InternalWaterUse + OverUse)
               ! Check ext_wu cannot be negative
               IF (wu_ext < 0) THEN
                  overUse = ABS(wu_ext)
                  wu_ext = 0
               ELSE
                  OverUse = 0
               END IF

               wu_int = wu - wu_ext

               ! Decrease the water use for each surface by the same proportion, down to
               ! zero where internal use takes all of it
               IF (wu /= 0) THEN
                  wu_surf = wu_surf*wu_ext/wu
               END IF
            END ASSOCIATE
         END ASSOCIATE
      END ASSOCIATE
   END SUBROUTINE SUEWS_cal_WaterUse

END MODULE module_phys_waterdist
