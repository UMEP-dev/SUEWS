:doc-source: hand-written

.. _physics_schemes:

Parameterisations and sub-models within SUEWS
=============================================

.. _aerodynamic_resistance_limit:

Aerodynamic resistance and stability
------------------------------------

SUEWS (Surface Urban Energy and Water Balance Scheme) bounds stability in ``cal_Stab`` by clipping :math:`(z-d)/L` to :math:`[-2, 0.5]`.
The core aerodynamic-resistance calculation has no upper limit on :math:`r_a`; its former cap of 120 s |m^-1| has been removed.
The 0.001 m |s^-1| friction-velocity floor in ``cal_Stab`` is replaced by a numerical division guard of 1e-12 m |s^-1|.
The lower limit of 10 s |m^-1| on core :math:`r_a` is unchanged.
These changes do not remove the diagnostic MOST/RSL friction-velocity floors of 0.001 and 0.15 m |s^-1| or the RSL :math:`L_c/L` clip.

The inner stability calculation solves for :math:`(z-d)/L` consistent with the current sensible heat flux.
The flux sign selects the stable or unstable branch, and residual samples are taken outwards from neutral.
A positive sampled local minimum triggers golden-section minimisation over its neighbouring cells, including a descending final cell at the clip, so a pair of roots between positive scan points can be detected.
The first root is bracketed between the inner sample and the minimum, or between samples with opposite signs, and refined by Illinois false position until the residual magnitude or bracket width is at most :math:`10^{-12}`.
The root nearest neutral is selected; if there is no root before the branch limit, the calculation returns the stable clip of 0.5 or the unstable clip of -2.
Zero sensible heat flux gives neutral stability.
Friction velocity, temperature scale and Obukhov length are recomputed from the accepted stability parameter, including after relaxation.
For :math:`| (z-d)/L | \leq 10^{-12}`, Obukhov length is set to :math:`(z-d)/10^{-12}` with the sign of the stability parameter: downstream height-to-length ratios remain finite and effectively zero.
This avoids a zero or stale Obukhov length at neutral cancellation.

The clip bounds the product :math:`r_a U`, not :math:`r_a`, so resistance can exceed 120 s |m^-1| at light wind.
Without the cap, the outer surface-temperature iteration can alternate between unstable conditions with a low :math:`r_a` and the stable clip with a high :math:`r_a`, while residual sensible heat flux changes sign.
To damp this, :math:`(z-d)/L` is under-relaxed between passes of the iteration,

.. math::

   \zeta_n = \zeta_{n-1} + \alpha_n\,(\zeta^{*}_n - \zeta_{n-1}),

where :math:`\zeta^{*}_n` is solved from the current sensible heat flux and :math:`\zeta_{n-1}` was used in the previous pass.
The first pass of a timestep takes the solved value unchanged, and the following passes start with :math:`\alpha_n=0.3`.
The factor is multiplied by 0.7 each time the change :math:`\zeta^{*}_n - \zeta_{n-1}` has the opposite sign to that of the previous pass, that is, when the iteration has stepped across a solution or across a jump in the solved value.
While :math:`(z-d)/L` keeps moving in one direction the factor stays as it is, however many passes that takes.
Near the stable fold the solved value can jump from a small :math:`(z-d)/L` to the stable clip as downward sensible heat flux grows.

Surface temperatures are damped between passes as well: each pass moves them 30 % of the way to the temperature that would carry the latest sensible heat flux.
EHC with its default implicit coupling needs no such damping, because it solves the surface temperature together with the heat conduction.
Where :math:`r_a` is large, a step of 30 % can overshoot so far that the passes move apart.
Two set-ups therefore take a smaller step there: EHC with explicit coupling, and the surface variant of NARP (``net_radiation: {narp: {ldown: air, variant: surface}}``) with a storage heat method other than EHC, DyOHM and STEBBS.
Each surface, roof or wall then moves by the fraction :math:`1/(1+G)`, with

.. math::

   G = \frac{(4 \sigma T_s^3 + \Gamma)\, r_a}{\rho c_p},

wherever 30 % is more than 1.5 times this fraction.
Here :math:`T_s` is the surface temperature in kelvin and :math:`\Gamma` is the additional heat flux into the material below, averaged over the timestep, for each degree that the surface is warmer; it is taken as zero for the NARP surface variant.
With explicit EHC coupling and SPARTACUS-Surface radiation, the building surface as a whole keeps the step of 30 %, because its fluxes are those of its roofs and walls.
The step changes how the solution is reached, not the equations that are solved.

The outer iteration stops when the surface temperature changes by no more than 0.05 K between passes and, over the same pass, :math:`(z-d)/L` has changed by less than 0.005 and the free-convection velocity (below) by less than 0.005 m |s^-1|.
The temperature test uses the change before damping; with explicit EHC coupling it uses the change that a step of 30 % would give, so that a smaller step does not pass for a smaller error.
EHC with its default implicit coupling uses a tighter temperature limit of 0.01 K and also requires the heat balance of each solved surface to close to within 1 W |m^-2|; explicit coupling requires 5 W |m^-2|.
With SPARTACUS-Surface radiation, the roofs and walls stand for the building in this heat balance test; the temperature test covers the building surface as a whole as well.
With explicit coupling, the heat balance of the building surface as a whole must also close where a heat flux depends on its temperature: with the snow module enabled, and where buildings cover the whole site.
The temperature test alone can pass while the relaxed stability is still moving, which leaves :math:`r_a` alternating from one timestep to the next.
The iteration also goes on while the solved :math:`\zeta^{*}_n` and the relaxed :math:`\zeta_n` have opposite signs and :math:`\zeta^{*}_n` differs from :math:`\zeta_{n-1}` by more than 0.01, because the resistance would then belong to the wrong side of neutral for the heat flux.
A timestep that reaches the limit of 59 passes without meeting all tests carries the warning that its surface temperature iteration did not converge; see :ref:`troubleshooting_not_converged`.
The factor :math:`\alpha_n` can still become small enough to end the iteration on these tests without reaching a fixed point, for example where the solved value jumps to the stable clip.
Passing these tests does not establish a vanishing unrelaxed stability residual or bound differences from the unrelaxed model.
After the loop, any required flux-sign reconciliation uses the unrelaxed solve and recomputes its dependent scales.

The stability-corrected resistance before any velocity scale is added is

.. math::

   r_{a,0} = \frac{\left[\ln\left(\frac{z-d}{z_{0m}}\right) - \psi_m\right]\left[\ln\left(\frac{z-d}{z_{0v}}\right) - \psi_h\right]}{k^2 U},

where :math:`\psi_m` and :math:`\psi_h` are the stability functions for momentum and heat at :math:`(z-d)/L` less their values at :math:`z_{0m}/L` and :math:`z_{0v}/L`.
The neutral equation, used when :math:`(z-d)/L` is zero or :math:`u_* = 0`, takes :math:`\psi_m = \psi_h = 0`.

On the unstable branch, :math:`r_a` includes a free-convection velocity scale.
At light wind, the mean wind :math:`U` understates the exchange that convective eddies maintain, so stability alone would let :math:`r_a` grow as :math:`1/U`.
The velocity scale is

.. math::

   w_f = \left(\frac{g}{T_a}\,H\,(z-d)\right)^{1/3}, \qquad H = \frac{Q_H}{\rho c_p},

with :math:`Q_H` the sensible heat flux of the current pass and :math:`w_f = 0` when :math:`Q_H \leq 0`.
The resistance uses the effective wind :math:`U_e = \sqrt{U^2 + \max(w_{min}, w_f)^2}` in place of :math:`U`, where :math:`w_{min}` is the minimum velocity scale described below, so :math:`r_a` is :math:`r_{a,0}` multiplied by :math:`U/U_e`.
The interfacial part, :math:`\ln(z_{0m}/z_{0v})/(k u_*)`, scales the same way, through :math:`u_* U_e/U`; no further convective velocity is added to :math:`u_*`.
The roughness length for heat, :math:`z_{0v}`, keeps the original :math:`u_*`, and the friction velocity used elsewhere in the model is unchanged.
While :math:`w_f \leq w_{min}` the unstable resistance is :math:`r_{a,0}` multiplied by :math:`U/\sqrt{U^2 + w_{min}^2}`, and :math:`w_f` does not change it.
Because :math:`w_f` responds to :math:`Q_H^{1/3}`, feeding it straight back can make the outer iteration alternate; the unbounded slope as :math:`Q_H` approaches zero from above no longer reaches :math:`r_a`, since a :math:`w_f` below :math:`w_{min}` leaves it unchanged, but the slope break at :math:`w_f = w_{min}` and the response above it remain.
:math:`w_f` is therefore under-relaxed between passes by the same rule as :math:`(z-d)/L`, with a factor of its own; the first pass and the post-loop reconciliation take the value from the current heat flux.
The EHC storage heat method recomputes the resistance from the residual sensible heat flux within a pass; that call relaxes both :math:`(z-d)/L` and :math:`w_f` against the values accepted before the pass, so each pass applies one damping step, from the latest heat flux.
Once :math:`w_f` exceeds :math:`w_{min}`, the free-convection term lowers :math:`r_a` further, most at light wind, which raises evaporation from wet and open-water surfaces.

On every stability branch of the resistance, stable, neutral and unstable, :math:`r_a` also includes a minimum velocity scale :math:`w_{min} = 0.1` m |s^-1|; the legacy resistance methods without stability functions (Monteith 1965 and Thom and Oliver 1977) are unchanged.
At light wind the mean wind understates the exchange that unresolved motions, such as meandering and submeso motions, keep up, and without it :math:`r_a` grows as :math:`1/U`, on the stable side until the stability clip is reached.
The resistance uses the effective wind :math:`U_e = \sqrt{U^2 + w_{min}^2}` in place of :math:`U` on stable steps and in the neutral equation, and :math:`U_e = \sqrt{U^2 + \max(w_{min}, w_f)^2}` on unstable steps, so :math:`r_a` is :math:`r_{a,0}` multiplied by :math:`U/U_e`; no velocity scale is added to :math:`u_*`, and the friction-velocity calculation is unchanged.
The quadrature form follows the generalised velocity scale of :cite:t:`MS95` (their Eqs. 20 and 22), :math:`\langle V \rangle^2 = |\langle \mathbf{V} \rangle|^2 + w_{fc}^2 + V_{sg}^2`, in which the subgrid velocity scale :math:`V_{sg}` is added at every stability and the convective velocity is zero when the heat flux is downward.
On unstable steps SUEWS departs from their form: it adds the larger of :math:`w_{min}` and :math:`w_f`, not both, so wherever :math:`w_f \geq w_{min}` the resistance is that of the free-convection term alone, and only the light-wind steps with weaker convection take :math:`w_{min}`.
:math:`r_a` has a slope break, not a jump, where :math:`w_f` crosses :math:`w_{min}`.
SUEWS does not adopt the globally constant :math:`V_{sg} = 0.5` m |s^-1| suggested by :cite:t:`MS95` (p. 3040): their :math:`V_{sg}` is a spatial, grid-scale velocity from aircraft averages over 5 to 30 km that grows with grid size and is too large for hundred-metre urban grids.
Instead, :math:`w_{min} = 0.1` m |s^-1| is chosen as an empirical lower bound aligned with the practical measurement threshold of sonic anemometers under very stable conditions and with minimum wind speeds in the Urban-PLUMBER observations.
This choice carries uncertainty: the exact threshold depends on instrumentation, quality control and whether the forcing wind is already scalar-averaged (which may retain part of the meandering motion), and remains subject to multi-site evaluation.
Because the same :math:`w_{min}` acts on both sides of neutral and does not depend on :math:`(z-d)/L`, :math:`r_a` is continuous where :math:`(z-d)/L` changes sign whenever :math:`w_f \leq w_{min}`, and at fixed wind and roughness :math:`w_{min}` introduces no additional dip on the stable side: stable :math:`r_a` follows the stability functions, which themselves fall by a few parts in :math:`10^4` where their switch at :math:`|(z-d)/L| = 10^{-4}` acts on the roughness-height terms; a :math:`w_{min}` applied on the stable side only would either change :math:`r_a` at neutral by :math:`U_e/U`, about ten-fold at the 0.01 m |s^-1| wind floor, or, if faded in from neutral, make :math:`r_a` fall as stability grows at light wind.
A :math:`w_f` above :math:`w_{min}` retained by the between-pass relaxation can still make :math:`r_a` differ across the sign change, as a non-zero :math:`w_f` did before :math:`w_{min}` was added.
The neutral equation is used when the stability parameter :math:`(z-d)/L` is zero or :math:`u_* = 0`; :math:`L` itself must be non-zero, because the stability functions divide by it.
At the stable clip the resistance at light wind tends to a finite value, :math:`r_{a,0}` times :math:`U/w_{min}`, rather than growing as :math:`1/U`.

Net all-wave radiation, Q\*
---------------------------

There are several options for modelling or using observed radiation
components depending on the data available, selected with
``model.physics.net_radiation`` (see the generated
:ref:`net_radiation <net_radiation>` reference for the options). As a minimum,
SUEWS requires incoming shortwave radiation to be provided.

#. Observed net all-wave radiation can be provided as input instead of
   being calculated by the model.
#. Observed incoming shortwave and incoming longwave components can be
   provided as input, instead of incoming longwave being calculated by
   the model.
#. Other data can be provided as input, such as cloud fraction.
#. **NARP** (Net All-wave Radiation Parameterization) :cite:`O03,L11` scheme calculates outgoing
   shortwave and incoming and outgoing longwave radiation components
   based on incoming shortwave radiation, temperature, relative humidity
   and surface characteristics (albedo, emissivity).
#. **SPARTACUS-Surface (SS)** computes the 3D interaction of shortwave and longwave radiation with complex surface canopies, including vegetated and urban canopies (with or without vegetation). More details can be found in :ref:`the SPARTACUS-Surface section <spartacus_surface>`.
#. **BEERS** (Building Envelope Energy Radiation Scheme) estimates directional radiation fluxes and mean radiant temperature at a generic point in an idealised street canyon. It does not represent tree shading. More details can be found in :ref:`the BEERS section <beers_scheme>`.

.. _shortwave_partition:

Direct and diffuse shortwave partitioning
-----------------------------------------

For SPARTACUS-Surface net-radiation options, the SUEWS driver partitions
global horizontal irradiance (``kdown``) before passing the components to
SPARTACUS. Select the scheme with ``model.physics.kdown_split_method``:

.. list-table:: Shortwave partition options
   :header-rows: 1
   :widths: 15 85

   * - Option
     - Behaviour
   * - ``forcing``
     - Use direct-normal ``kdir`` and diffuse-horizontal ``kdiff`` forcing.
       Invalid components fall back to ``perez`` with a warning.
   * - ``constant``
     - Use the direct-horizontal fraction set by
       ``kdown_split_method.constant.sw_dn_direct_frac``.
   * - ``perez`` (default)
     - Use Perez et al. (1992) :cite:`P92DIRINT`: pressure-corrected DISC
       with a static DIRINT correction.
   * - ``reindl``
     - Use the Reindl et al. (1990) diffuse-fraction correlation
       :cite:`R90`, as implemented in BEERS.

For example, with incoming longwave estimated from air conditions (SPARTACUS
with buildings also needs a facet-resolved storage heat method, here EHC; see
:ref:`spartacus_surface`):

.. code-block:: yaml

   model:
     physics:
       net_radiation: {spartacus: {ldown: air}}
       kdown_split_method: reindl
       storage_heat: ehc
       ohm_inc_qf: exclude

EHC does not use ``ohm_inc_qf``; give ``exclude`` if ``suews validate`` asks for it.

Whichever option is selected, shortwave that arrives while the sun is at or
below the horizon enters the canopy as diffuse light only. This happens
mainly around sunrise and sunset, in twilight or because the forcing is an
average over a period in which the sun is up for only part of the time. Small
positive readings at night are treated in the same way.

The ``perez`` option keeps the default calculation.
It uses the no-time-series-correction DIRINT coefficients, without the
neighbouring-timestep variability correction. Here Perez refers to the
global-to-direct irradiance conversion method, not the separate Perez
sky-diffuse transposition model.
Schema ``2026.6.dev5`` renamed the option and provides a migration for older YAMLs; see
:ref:`schema_dev5_shortwave_migration` for the conversion command.

Reindl uses the extraterrestrial clearness index, solar altitude, air
temperature in degrees Celsius and relative humidity in percent. The
clearness index is ``kdown`` divided by extraterrestrial horizontal
irradiance, using the same 1370 W |m^-2| solar constant and Spencer orbital
correction as the ``perez`` splitter. It is not a clear-sky index. The
correlation has three ranges: :math:`K_t \leq 0.3`,
:math:`0.3 < K_t < 0.78`, and :math:`K_t \geq 0.78`.

The diffuse estimate is bounded between zero and ``kdown``. Direct-horizontal
irradiance is the remainder, so the two components sum to non-negative
``kdown``. At solar altitudes of 0.1 degrees or less, the direct component
is zero and any positive ``kdown`` is treated as diffuse. Non-positive
``kdown`` gives zero for both components. If temperature or humidity is
missing (at or below -99) or non-finite, the numerical helper uses BEERS'
clearness-index-only fallback. Normal forcing validation still applies.

BEERS' own radiation calculation is unchanged. Its legacy Earth-Sun
correction differs from the correction used here, and its separate low-sun
cap on direct-normal irradiance is not applied to the horizontal split.
Consequently, choosing ``reindl`` does not promise identical BEERS and
SPARTACUS radiation components. The selector affects SPARTACUS input
partitioning; it does not change NARP or BEERS method selection.

.. note::
   The Reindl correlation was developed from hourly measurements. SUEWS
   evaluates it at the model timestep; performance at shorter timesteps
   should be assessed against suitable direct/diffuse observations.

.. _beers_scheme:

BEERS (Building Envelope Energy Radiation Scheme)
-------------------------------------------------

**BEERS** is a one-dimensional port of the radiation scheme of SOLWEIG :cite:`F08`.
It estimates the shortwave and longwave radiation reaching a standing person from six directions (from above, from below and from the four cardinal directions) and the resulting mean radiant temperature (Tmrt).
SOLWEIG works on high-resolution digital surface models of buildings and vegetation.
BEERS has no such input: it represents each grid cell by an idealised street canyon derived from the bulk morphology of the cell, so its results describe a generic point in that canyon rather than a particular location.

.. warning::

   BEERS does not represent tree shading.
   Trees cast no shade on the point, the ground or the walls, and the vegetation terms of the radiation calculation are switched off (see **Vegetation** below), so BEERS Tmrt does not respond to tree shade.
   For tree-shading studies, or for Tmrt at specific locations, use SOLWEIG in UMEP with a vegetation canopy digital surface model :cite:`FG11`.

**When it runs:** BEERS has no on/off option.
The driver calls it at every timestep, after the surface energy balance has been solved, for every grid cell with a non-zero building fraction.
For a cell without buildings BEERS is not calculated, and its outputs should not be used.
The rest of SUEWS does not use its results, with one exception: when STEBBS is enabled with a net radiation option other than SPARTACUS-Surface, STEBBS takes its roof and wall irradiances from the BEERS fluxes of the previous timestep.

**Canyon geometry:** The canyon height-to-width ratio is :math:`H/W = 2\lambda_F/(1-\lambda_P)`, which assumes square buildings.
Here :math:`\lambda_P` is the building fraction relative to the building and paved fractions together, and :math:`\lambda_F` is the frontal area index from the roughness calculation.
The sky-view factors of the ground and of the roofs follow from :math:`H/W` through empirical relations fitted to New York City building data.
The sunlit fractions of the ground and of the walls are those of an infinitely long canyon, averaged over eight canyon orientations.
Roofs are treated as fully sunlit during the day.

**Vegetation:** The vegetation sky-view factors are fixed at 1, which stands for no vegetation, so the vegetation terms inherited from SOLWEIG have no effect.
Trees enter BEERS only through the geometry: where trees are present, :math:`\lambda_F` includes their frontal area, which raises :math:`H/W` as if the trees were building walls.

**Radiation and surface temperatures:** Global shortwave radiation is split into direct and diffuse components with the correlation of :cite:t:`R90`.
Downward longwave radiation combines the incoming longwave radiation from SUEWS, weighted by the roof sky-view factor, with emission and reflection from the surrounding walls.
Ground and wall surface temperatures are not obtained from an energy balance.
Their excess over air temperature follows an empirical diurnal cycle taken from SOLWEIG, scaled by the clearness of the sky and set to zero at night.

**Output:** The ``BEERS`` output group (:ref:`beers_output`) holds the solar position, the global, direct and diffuse irradiance, the shortwave and longwave fluxes from the six directions, Tmrt, the clearness index and clear-sky quantities, the sky-view factors, the sunlit fractions and the temperatures used in the calculation.
The output contract classifies this group as provisional, so saving it needs ``include_provisional: true`` in the output block (see :ref:`output-groups`).
Several variables hold something other than their names, or their descriptions in the output variable reference, suggest:

- ``SH_Ground`` and ``SH_Walls`` are sunlit fractions, not shadow fractions as their names suggest, and both are 0 at night. ``SH_Ground`` runs from 0 to 1 (fully sunlit). ``SH_Walls`` is averaged over the two facing walls of the canyon, one of which is always in shade, so it never exceeds 0.5.
- ``DirectRad`` is the direct-beam irradiance on a surface normal to the sun, not on the horizontal, so it can exceed ``GlobalRad`` when the sun is low; ``DiffuseRad`` is the diffuse irradiance on a horizontal surface, and ``DiffuseRad`` + ``DirectRad`` times the sine of the solar altitude equals ``GlobalRad``, except when the sun is less than 1 degree above the horizon, where ``DirectRad`` is capped at ``GlobalRad``. Output written before this was corrected has the two columns swapped.
- ``Tg`` and ``Tw`` are the excesses of ground and wall surface temperature over air temperature, not absolute surface temperatures.
- ``SVF_BdVeg`` equals ``SVF_Ground``, because the vegetation sky-view factor is fixed at 1.
- ``Ta`` is the forcing air temperature.
- ``Kdown2d`` and ``Ldown2d`` are computed with the roof sky-view factor, and the direct beam in ``Kdown2d`` is never shaded because the roof is treated as fully sunlit.

**Development status:** The source code marks the canyon-shading and surface-temperature routines as translations still to be checked, and the constant roof sunlit fraction as a placeholder for a dependence on building morphology and sun position.

Anthropogenic heat flux, :math:`Q_F`
------------------------------------


#. Two simple anthropogenic heat flux sub-models exist within SUEWS, selected with ``model.physics.emissions`` (see the generated :ref:`emissions <emissions>` reference):

   -  :cite:t:`J11` approach, based on heating and cooling degree days and population density (allows distinction between weekdays and weekends).
   -  :cite:t:`L11` approach, based on a linear piece-wise relation with air temperature.

#. Pre-calculated values can be supplied with the meteorological forcing data, either derived from knowledge of the study site, or obtained from other models, for example:

   -  **LUCY** :cite:`A11,L13`. A new version has been now included in UMEP. To distinguish it is referred to as `LQF`_
   -  **GreaterQF** :cite:`I11`. A new version has been now included in UMEP. To distinguish it is referred to as `GQF`_

#. |EXP| Anthropogenic heat flux calculated by the building energy model
   STEBBS can supply |QF| directly to the grid energy balance with
   ``emissions: stebbs``. See :ref:`STEBBS anthropogenic heat <stebbs_anthropogenic_heat>`
   for building-fraction scaling, required physics options and source accounting.

Storage heat flux, :math:`\Delta Q_S`
-------------------------------------

#. Several sub-models are available to estimate the storage heat flux, selected with ``model.physics.storage_heat`` (see the generated :ref:`storage_heat <storage_heat>` reference):

   -  **OHM** (Objective Hysteresis Model) :cite:`G91,GO99,GO02`. Storage heat flux is calculated using empirically-fitted relations with net all-wave radiation and the rate of change in net all-wave radiation.
   -  **ESTM** (Element Surface Temperature Method) :cite:`O05`. Heat transfer through urban facets (roof, wall, road, interior) is calculated from surface temperature measurements and knowledge of material properties. **Not available in this version:** the YAML interface carries no surface-temperature input for it, so selecting ``storage_heat: estm`` is rejected at validation; use EHC or DyOHM.
   -  **EHC** (Explicit Heat Conduction; ``storage_heat: ehc``). With SPARTACUS-Surface radiation (``net_radiation: {spartacus: ...}``), calculates storage heat flux through roof, wall, and solid non-building land-cover facets using all five material layers and their ``dz``, ``k``, and ``rho_cp`` values; EHC resolves every configured roof and wall vertical layer, the ``land_cover.bldgs`` thermal arrays are not used, and with the default implicit coupling open water is one mixed layer above its other thermal layers. With any other ``net_radiation`` (for example NARP), EHC instead lumps all land covers with a positive fraction and valid thermal layers, buildings and water included, into one plan-area slab weighted by surface fraction using each land cover's ``thermal_layers``; roof and wall layers are not used. The layers of buildings can come from ``building_archetype.envelope`` instead (see :ref:`layer_conventions_envelope`). See :ref:`EHC coupling and heat diagnostics <outputs_ehc>` for the surface coupling options and the EHC heat diagnostics.
   -  **DyOHM** (Dynamic Objective Hysteresis Model) :cite:`L26`. Calculates OHM coefficients dynamically from meteorological conditions and the outermost material layer. ``storage_heat: dyohm`` applies DyOHM to all SUEWS land-cover surfaces: buildings use material layer 0 of ``land_cover.bldgs``, and each non-building land cover uses its own material layer 0. ``storage_heat: stebbs`` uses STEBBS storage heat and temperatures for buildings, does not use ``land_cover.bldgs`` material layers, and applies DyOHM to non-building surfaces. ``storage_heat: dyohm_building`` uses material layer 0 of ``land_cover.bldgs`` for building DyOHM and ordinary OHM for non-building surfaces. Roof and wall material properties are not used by DyOHM. At a cold start DyOHM has no daily means yet, so every surface it covers uses the ordinary OHM coefficients (``ohm_coef``, blended across the summer/winter and wet/dry transitions as in :ref:`ohm_smooth_transitions`) until the running means of wind speed and net all-wave radiation cover a full day. The first dynamic coefficients are computed at the first midnight at or after that point: the next midnight for a run that starts at midnight, the second for a run that starts part-way through a day. Where the run has no air temperature from an earlier midnight, as in a run that starts at midnight, that first update takes the day-to-day change in midnight air temperature as zero. All three DyOHM methods therefore read the same land-cover OHM inputs as ordinary OHM (``storage_heat: ohm``): validation rejects a configuration that leaves out any land cover's ``ohm_coef``, and an omitted ``ohm_threshold_summer_winter`` or ``ohm_threshold_wet_dry`` takes its default. The exception is ``land_cover.bldgs`` under ``storage_heat: stebbs``, where STEBBS supplies the building storage heat throughout and these inputs are not read.

      Where DyOHM is active, the daily update of ``a3`` runs at the first timestep of each calendar day (midnight on a midnight-aligned grid) using the change in air temperature between successive daily updates, with each update reading the diagnostic temperatures from the preceding timestep. Buildings (under ``storage_heat: dyohm`` and ``storage_heat: dyohm_building``) use the air temperature at profile level 10 (``T_half_bldg_C``): with HF08, this sits at half the effective canopy height (:math:`z_H/2`); with MOST, it is an intermediate level of the MOST profile above :math:`z_d + z_0`. Non-building surfaces (under ``storage_heat: dyohm`` and ``storage_heat: stebbs``) use the near-surface air temperature ``T2``. With HF08 active, ``T2`` is diagnosed at 2 m above ground; with MOST, ``T2`` is diagnosed at 2 m above :math:`z_d + z_0`, subject to the forcing-height limit. With ``roughness_sublayer: variable`` (the default), HF08 is selected only when :math:`0.1 < \text{PAI} < 0.68` and :math:`z_H > 2\ \text{m}`; otherwise MOST is used, so the MOST reference height applies to ``T2``. Over tall urban canopies, ``T2`` under MOST can therefore lie well above 2 m above ground and even above half the building height. For DyOHM this is acceptable as a first-order approximation, because a persistent temperature offset between the two reference heights largely cancels when taking the day-to-day temperature difference; however, changes in nocturnal stability and vertical temperature gradients from one night to the next can introduce uncertainty into the temperature difference used to update ``a3``. See :ref:`reference heights of the near-surface diagnostics <rsl_diag_heights>` and :ref:`the roughness-sublayer profile section <rsl_mod>` for the reference-height definitions and scheme-selection criteria.

   The vertical-layer and material-layer indices are independent. See :ref:`layer_conventions` for their orientation, the input structure for five material layers, and a method-by-property decision table.

#. Alternatively, 'observed' storage heat flux can be supplied with the meteorological forcing data.

.. _ohm_smooth_transitions:

OHM Smooth Coefficient Transitions
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

For each surface, OHM :cite:`G91` uses four coefficient sets (summer-wet ``SW``,
summer-dry ``SD``, winter-wet ``WW``, and winter-dry ``WD``), each carrying
``a1``, ``a2``, and ``a3``. Rather than switching abruptly at thresholds, SUEWS
computes a summer weight ``w_s`` and a wet weight ``w_w`` and blends the four
sets continuously:

.. math::

   c = w_s w_w c_{SW} + w_s (1 - w_w) c_{SD}
       + (1 - w_s) w_w c_{WW} + (1 - w_s)(1 - w_w) c_{WD}

where ``c`` represents ``a1``, ``a2``, or ``a3``. The weights are clamped to
the interval from 0 to 1, so the configured coefficient sets are recovered
exactly outside the narrow transition zones.

- **Summer/winter transition:** ``w_s`` uses the 5-day running mean air
  temperature. The configured summer/winter threshold
  (``ohm_threshold_summer_winter``; legacy ``OHMThresh_SW``) is the centre of a 0.5 degC-wide transition: full
  winter weight at and below ``threshold - 0.25 degC``, full summer weight at
  and above ``threshold + 0.25 degC``.
- **Surface-wetness transition:** the calculated surface water store gives zero
  wet weight at 0 mm, increases linearly between 0 and 0.1 mm, and gives full
  wet weight at and above 0.1 mm for all non-snow surfaces (the only wet/dry
  route for paved and building surfaces, which have no soil store).
- **Soil-moisture transition:** for evergreen trees, deciduous trees, grass,
  and bare soil with positive soil-store capacity, the soil-moisture ratio also
  contributes a wet weight centred on the wet/dry threshold
  (``ohm_threshold_wet_dry``; legacy ``OHMThresh_WD``) over a 0.04-wide transition (full dry weight at
  and below ``threshold - 0.02``, full wet weight at and above
  ``threshold + 0.02``).
- **Combined wetness:** SUEWS uses the larger of the surface-wetness and
  soil-moisture wet weights, so a wet surface retains wet coefficients even
  when the underlying soil is dry.
- **Snow exception:** snow storage heat uses the winter-wet coefficient set
  directly without blending.

.. figure:: /assets/img/ohm_coefficient_transitions.png
   :alt: OHM coefficient transitions: previous abrupt switch compared with the clamped linear blend

   Blending of the OHM coefficient sets. Panels (a) to (c) show the summer
   weight ``w_s`` and wet weight ``w_w`` as functions of 5-day mean air
   temperature, surface water store, and soil-moisture ratio. The configured
   thresholds sit at the centres of the shaded transition zones, and clamping
   recovers the unblended coefficients outside them. Panel (d) shows ``a1`` on
   a dry surface varying continuously across the seasonal threshold. Generated
   by ``docs/plot_ohm_transitions.py``.

.. _outputs_ehc:

EHC coupling and heat diagnostics
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

SUEWS uses implicit surface coupling by default when ``model.physics.storage_heat`` selects EHC (``ehc``).
Surface temperatures and material-layer temperatures are solved together with backward Euler time stepping.
Other storage heat methods ignore the EHC coupling selectors.

With implicit coupling and SPARTACUS-Surface radiation, open water is one mixed layer with a single temperature, because wind, waves and cooling at night stir shallow water.
The layer is as deep as the water on the surface (``state``), up to 1 m, and its temperature is the surface temperature of the water.
It takes the place of the first configured thermal layer; the other four layers lie beneath it and conduct heat as in other surfaces.
Give these four layers the properties of what lies below the mixed layer: the bed and the ground of a shallow pond, or water where it is deeper than 1 m.
Give the depth of the water at the start in mm as ``initial_states.water.state``, and set ``land_cover.water.state_limit``, which has no default, at least as large, because water above that limit runs off.
The depth then changes with rain, evaporation, water from other surfaces, water supplied through the forcing column ``wuh_water``, and ``land_cover.water.flowchange`` (mm |h^-1|).
The initial ``state`` is 0 by default. Without water there is no mixed layer, and the surface is the top of the second thermal layer.
Water below 1 m only conducts heat, with the properties given for these layers; mixing below 1 m, layered lakes and ice are not represented.
Without SPARTACUS-Surface radiation, water is part of the shared slab and only conducts heat.
With explicit coupling and SPARTACUS-Surface radiation, water conducts heat through its own five layers with Crank--Nicolson time stepping.

To retain the legacy explicit EHC coupling and boundary treatment, set ``model.physics.ehc_surface_coupling: explicit``.
Four additional optional ``model.physics`` fields apply only to implicit EHC (defaults in brackets; see :ref:`schema_dev18_ehc_implicit` and the generated :ref:`ModelPhysics reference <modelphysics>`):

- ``control_ehc_stability`` (``off``): retains the ordinary stability iteration; ``relax`` and ``secant`` opt into late-pass acceleration followed by an undamped verification pass.
- ``control_ehc_initial_profile`` (``true``): prepares fresh roof/wall profiles in thermal-resistance coordinates, replacing configured roof/wall ``initial_states`` temperatures (set ``false`` to keep configured temperatures; :meth:`~supy.SUEWSSimulation.from_state` preserves supplied layer temperatures).
- ``resistance_ehc_indoor_roof`` (``0.10`` |m^2| K |W^-1|) and ``resistance_ehc_indoor_wall`` (``0.13`` |m^2| K |W^-1|): indoor surface resistances including radiative and convective exchange; ``0`` recovers the bare indoor boundary.

Deep-soil temperatures follow the annual thermal wave from ``properties.temperature_air_annual_mean`` and ``properties.temperature_air_month_mean_diffmax`` (defaulting to 10 degrees C and 10 K when omitted), and the indoor boundary uses STEBBS indoor temperature or ``properties.stebbs.temperature_air_indoor_initial`` (20 degrees C when zero), even when STEBBS is disabled.

Output contract 2.1.0 appends seven plan-area heat diagnostics to the provisional ``EHC`` output group (see :doc:`outputs/variables/ehc`; save with ``groups: [SUEWS, EHC]`` and ``include_provisional: true``): ``dUdt_EHC``, ``QBot_EHC``, ``QIndoor_EHC``, ``QF_Bldg``, ``QF_Air``, ``T_Indoor_EHC``, and ``T_Deep_EHC``.
``QBot_EHC`` is positive towards deep soil or indoors, ``QIndoor_EHC`` is heat conducted from indoors into the building envelope or shared-slab building branch, and ``QF_Air`` is ``QF - QIndoor_EHC`` (so :math:`Q^* + Q_F = Q_H + Q_E + Q_S` stays closed; ``QF_Air`` can be negative when ``QIndoor_EHC > QF``).

Turbulent heat fluxes, Q\ :sub:`H` and Q\ :sub:`E`
--------------------------------------------------

#. **LUMPS** (Local-scale Urban Meteorological Parameterization Scheme) :cite:`GO02` provides a simple means of estimating sensible and latent heat fluxes based on the proportion of vegetation in the study area.

#. **SUEWS** adopts a more biophysical approach to calculate the latent heat flux; the sensible heat flux is then calculated as the residual of the energy balance.
   The initial estimate of stability is based on the LUMPS calculations of sensible and latent heat flux.

Sensible and latent heat fluxes from both LUMPS and SUEWS are provided in the :ref:`output files <output_files>`.
Whether the turbulent heat fluxes are calculated using LUMPS or SUEWS can have a major impact on the results.
For SUEWS, an appropriate surface conductance parameterisation is also critical :cite:`J11` :cite:`W16`.

Water balance
-------------

The running water balance at each time step is based on the urban water balance model of :cite:t:`G86` and urban evaporation-interception scheme of :cite:t:`GO91`.

-  Precipitation is a required variable in the meteorological forcing file.
-  Irrigation can be modelled :cite:`J11` or observed values can be provided if data are available.
-  Drainage equations and coefficients to use must be specified in the input files.
-  Soil moisture can be calculated by the model.
-  Runoff is permitted:

   -  between surface types within each model grid
   -  between model grids (|NotAvail|)
   -  to deep soil
   -  to pipes.

Runoff Generation
~~~~~~~~~~~~~~~~~

SUEWS generates surface runoff through two primary mechanisms, both calculated at each model timestep:

1. **Infiltration Excess Runoff (Hortonian Overland Flow)**

   When the rate at which water reaches a surface exceeds the infiltration capacity (a fixed threshold of 10 mm |h^-1|, which is not a configuration setting), the excess becomes runoff. The water tested against the threshold is the total supplied to the surface in the timestep, not precipitation alone: precipitation plus external water use (irrigation), drainage redistributed from other surfaces in the grid, and water flowing in from neighbouring grids (always zero at present, because runoff between grids is not available):

   .. math::

      R_\text{I} = W_\text{in} - I_\text{th}

   where:

   - :math:`R_\text{I}` is the infiltration excess runoff rate
   - :math:`W_\text{in}` is the total water input to the surface at the current timestep (precipitation, irrigation, redistributed drainage and incoming water)
   - :math:`I_\text{th}` is the infiltration capacity threshold (adjusted for timestep duration)

   This mechanism applies to the impervious (paved, buildings) and pervious land surfaces; open water generates runoff only through the saturation excess below.

2. **Saturation Excess Runoff**

   Runoff is generated when soil or water-body storage is exceeded, and by drainage of impervious surfaces:

   - **Impervious surfaces** (paved, buildings): The part of the water drained from the surface store that the water-distribution settings send to runoff. With EHC and SPARTACUS-Surface, building runoff is instead what the roof and wall facets shed, and the water-distribution settings for buildings have no effect
   - **Pervious surfaces** (vegetation, bare soil): When soil moisture storage exceeds the soil storage capacity
   - **Water bodies**: When water level exceeds the defined state limit

   For pervious surfaces, the saturation excess is calculated as:

   .. math::

      R_\text{S} = \max(0, S - S_\text{max})

   where:

   - :math:`R_\text{S}` is the saturation excess runoff
   - :math:`S` is the current soil moisture storage
   - :math:`S_\text{max}` is the soil storage capacity

**Timestep Considerations**

All runoff calculations are performed at the model timestep (typically 5 minutes to 1 hour). The infiltration threshold is automatically adjusted based on the timestep duration to maintain consistency:

.. math::

   I_\text{th}(\Delta t) = \frac{I_\text{th,hourly}}{n}

where :math:`n` is the number of timesteps per hour.

**Water Routing**

After generation, runoff is routed according to each land cover's water distribution (``waterdist``), which specifies:

- Fractions going directly to runoff pipes
- Fractions redistributed between surfaces
- Fractions directed to soil storage (for pervious surfaces)

Runoff above the pipe capacity (``pipecapacity``) is routed to the water surface according to the site property ``runofftowater``.

The total runoff from a grid cell includes contributions from all surface types, subject to pipe capacity limitations. For YAML ``waterdist`` keys, active-surface requirements (``sfr > 0``), load-time zero normalisation, and post-load validation rules, see :ref:`waterdist_yaml_rules` and :doc:`/inputs/yaml/config-reference/waterdistribution`.

Snowmelt
--------

The snowmelt model is described in :cite:t:`J14`.
Changes since v2016a:
1) previously all surface states could freeze in 1-h time step, now the freezing surface state is
calculated similarly as melt water and can freeze within the snow pack.
2) Snowmelt-related coefficients have also slightly changed (see the generated :doc:`snow parameters reference </inputs/yaml/config-reference/snowparams>`).

Convective boundary layer
-------------------------

The convective boundary layer (CBL) slab model of earlier SUEWS releases :cite:`CG01,O15` is not available in this version.

.. SOLWEIG is fully removed since 2019a

.. Thermal comfort
.. ---------------

.. **SOLWEIG** (Solar and longwave environmental irradiance geometry model,
.. Lindberg et al. 2008 :cite:`F08`, Lindberg and Grimmond 2011 :cite:`FG11`) is a 2D
.. radiation model to estimate mean radiant temperature.

.. .. figure:: /assets/img/Bluews_2.jpg
..     :alt:  Overview of scales. Source: Onomura et al. (2015) :cite:`O15`

..     Overview of scales. Source: Onomura et al. (2015) :cite:`O15`




.. _LQF: https://umep-docs.readthedocs.io/en/latest/OtherManuals/LQF_Manual.html
.. _GQF: https://umep-docs.readthedocs.io/en/latest/OtherManuals/GQF_Manual.html

.. _rsl_mod:

Wind, Temperature and Humidity Profiles in the Roughness Sublayer
-----------------------------------------------------------------
A diagnostic RSL scheme for calculating the wind, temperature and humidity profiles in the roughness sublayer is implemented in 2020a following :cite:t:`HF07, HF08` and :cite:t:`T19`.
A recent application of this RSL scheme can be found in :cite:t:`T21`.

The diagnostic profiles are output at 30 levels between the surface and the forcing height.
Where the levels sit depends on the scheme selected by :ref:`roughness_sublayer <roughness_sublayer>`:

- With HF08, levels 1 to 19 lie within the canopy, level 20 at its top and the other 10 above it, whatever the mean height of roughness elements (buildings and trees, weighted by their plan area with trees counted by their non-porous fraction).
  The levels are placed on an effective canopy height :math:`z_H = \max(\text{mean height}, 2\ \text{m})`, so over a canopy lower than 2 m they do not follow the actual height.
  Because level 20 sits at :math:`z_H`, HF08 requires a finite forcing height strictly above :math:`z_H` (and therefore strictly above 2 m even over lower canopies) and above :math:`z_d`; configurations that do not meet this raise a fatal error.
  Level 1 is at 1% of :math:`z_H`, capped just below 2 m, levels 1 to 9 lie in the lower third of the canopy, level 10 is at :math:`z_H/2`, and levels 11 to 20 close in on the canopy top.
  Levels 21 to 30 run from just above :math:`z_H` to the forcing height and are also concentrated towards the canopy top.
- With MOST, the 30 levels are spaced logarithmically from just above :math:`z_d + z_0` (and at least 0.1 m) to the forcing height, where :math:`z_d` is the zero-plane displacement height and :math:`z_0` the roughness length for momentum.
  Where 2 m and 10 m fall within that range, the nearest levels are moved to exactly those heights.

With ``roughness_sublayer`` set to ``variable`` (the default), HF08 is used when the plan area index of buildings and trees, with trees counted by their non-porous fraction, is between 0.1 and 0.68 and :math:`z_H` exceeds 2 m; otherwise MOST is used.
The frontal area index does not enter this choice.
The ``flag_RSL`` column of the RSL output group records the outcome at each timestep: 1 when HF08 was used and 0 when MOST was used.
It is averaged when output is resampled, so a resampled value gives the fraction of timesteps that used HF08.


.. note::

   All the diagnostic profiles (wind speed, temperature and humidity) are calculated
   from the forcing data down into the canopy.
   Therefore it is assumed that the forcing temperature and humidity
   are above the blending height :math:`z_R = z_H + 1.5\,(D_x - L_x)`, where
   :math:`D_x` is the mean spacing of buildings and :math:`L_x` their mean plan
   dimension; the RSL correction to the profiles vanishes above :math:`z_R`.



Common near-surface diagnostics:

   -  T2: air temperature
   -  Q2: air specific humidity
   -  RH2: air relative humidity
   -  U10: wind speed

are calculated by the :ref:`RSL scheme <rsl_mod>` by interpolating the profiles to their reference heights, which differ between the two schemes.

.. _rsl_diag_heights:

.. important::

   **Reference heights of the near-surface diagnostics.**
   With HF08, T2, Q2 and RH2 are taken at 2 m and U10 at 10 m above ground.
   With MOST, they are taken at 2 m and 10 m above :math:`z_d + z_0`, the level at which the MOST wind profile falls to zero, that is at :math:`2 + z_d + z_0` and :math:`10 + z_d + z_0` above ground.
   Where :math:`z_d + z_0` is small the two sets of reference heights nearly coincide, but over a tall, dense canopy the MOST values sit well above ground: where :math:`z_d + z_0 = 16` m, for example, MOST reports T2, Q2 and RH2 at 18 m and U10 at 26 m above ground.
   Where such a height lies above the forcing height, the value at the forcing height is reported instead.
   The two schemes therefore report quantities at different heights under the same names.
   Bear this in mind when comparing runs with different ``roughness_sublayer`` settings, or grid cells for which ``variable`` selected different schemes.
   The :math:`z_d` and :math:`z_0` used at each timestep are reported as ``zd_RSL`` and ``z0_RSL`` in the RSL output group.


.. _spartacus_surface:

SPARTACUS-Surface (SS)
----------------------

.. warning:: This module is highly experimental and not yet fully tested: description here is not yet complete, either. Please refer to the original `SPARTACUS-Surface page <https://github.com/ecmwf/spartacus-surface>`_ for more details, which may differ from the coupled version in SUEWS described below due to possibly different implementations.


.. note:: Future Work

   -  Include snow

Introduction to SS
~~~~~~~~~~~~~~~~~~

The `SPARTACUS-Surface module <https://github.com/ecmwf/spartacus-surface>`_ computes the 3D interaction of shortwave and longwave radiation with complex surface canopies, including vegetated and urban canopies (with or without vegetation).


.. _SPARTACUS-Surface:
.. figure:: /assets/img/SUEWS002.jpg
	:alt: Multi-layer structure of SS

	Multi-layer structure (horizontal dashed lines) used in SS to characterise differences in the canopy (Cyan building, Green – vegetation). Source: `SPARTACUS-Surface GH page`_

It uses a multi-layer description of the canopy (:numref:`SPARTACUS-Surface`), with a statistical description of the horizontal distribution of trees and buildings.
Assumptions include:

-  Trees are randomly distributed.

-  Wall-to-wall separation distances follow an exponential probability distribution.

-  From a statistical representation of separation distances one can determine the probabilities of light being intercepted by trees, walls and the ground.

In the tree canopy (i.e. between buildings) there are two or three regions (based on user choice) (:numref:`schematic_tree_canopy`): clear-air and either one vegetated region or two vegetated regions of equal fractional cover but different extinction coefficient.
Assumptions include:

-  The rate of exchange of radiation between the clear and vegetated parts of a layer are assumed to be proportional to the length of the interface between them.

-  Likewise for the rate of interception of radiation by building walls.


.. _schematic_tree_canopy:
.. figure:: /assets/img/SUEWS003.jpg
   :alt: Areas between trees

   Areas between trees. Source: `SPARTACUS-Surface GH page`_

.. _SPARTACUS-Surface GH page: https://github.com/ecmwf/spartacus-surface


Each time light is intercepted it can undergo diffuse or specular reflection, be absorbed or be transmitted (as diffuse radiation).
The probabilities for buildings and the ground are determined by albedos and emissivities, and for trees are determined by extinction coefficients and single scattering albedos.

SUEWS-SS Characteristics
~~~~~~~~~~~~~~~~~~~~~~~~

-  Maximum of 15 SPARTACUS vertical layers.

-  The ``vertical_layers`` input divides the height range from ground level to the maximum building height into intervals bounded by horizontal planes. Roof entries remain horizontal facets and wall entries remain vertical facets; the layer index locates them within this height range. See :ref:`layer_conventions`.

-  Building and tree fractions, building and tree dimensions, building albedo and emissivity, and diffuse versus specular reflection, can be treated as vertically heterogeneous or uniform with height depending on parameter choices.

-  SPARTACUS-Surface uses the height-dependent roof and wall optical properties (``alb``, ``emis``, ``roof_albedo_dir_mult_fact``, and ``wall_specular_frac``). ``roof_albedo_dir_mult_fact`` has an effect only when ``use_sw_direct_albedo`` is on; it is off by default.

-  As tree fraction increases towards 1 it is assumed that the tree crown merges when calculating tree perimeters.

-  Representing horizontal heterogeneity in the tree crowns is optional. When represented it is assumed that heterogeneity in leaf area index is between the core and periphery of the tree, not between trees. Its strength is ``veg_fsd_const``, which has no default: a site with trees has to give it where the number of vegetation regions is 2.

-  The share of the tree edges that touches walls is ``veg_contact_fraction_const``. It has no default either: a site with trees and buildings has to give it.

-  When calculating building perimeters it is assumed that buildings do not touch (analogous to crown shyness) as building fraction increases towards 1.

-  Vegetation extinction coefficients (calculated from leaf area index, LAI) are the same in all vegetated layers of equal thickness, unless ``vertical_layers.veg_ext`` gives a value for a layer. If the vegetated layers differ in thickness, the calculated coefficient of a layer currently grows with its thickness. Use vegetated layers of equal thickness, or set ``veg_ext`` for each of them (uniform foliage gives LAI divided by twice the total depth of the vegetated layers); a value set there is fixed and does not follow LAI through the year.

-  SPARTACUS receives SUEWS heat-state surface-temperature arrays: ground temperature is calculated from the area-weighted non-building surface temperatures, while roof and wall temperatures are supplied from layer-resolved roof and wall surface-temperature arrays. These arrays depend on the selected storage-heat and temperature scheme, for example EHC, DyOHM, or STEBBS where enabled.

-  Vegetation (leaf) temperatures are currently set equal to the SPARTACUS vegetation-air temperature. When a valid RSL temperature profile is available, this temperature is interpolated to a representative vegetation height; otherwise it falls back to the forcing air temperature ``Temp_C``. The current implementation does not resolve separate leaf temperatures by canopy layer.


-  Ground albedo and emissivity are an area weighted average of SUEWS paved, grass, bare soil and water values.

-  Inputs from SUEWS include land-cover fractions (``sfr_surf``), solar zenith angle (``zenith_deg``), surface-temperature arrays (``tsfc_surf``, ``tsfc_roof`` and ``tsfc_wall``), incoming shortwave and longwave radiation (``kdown``, ``kdown_direct``, ``kdown_diffuse`` and ``ldown``), air temperature and optional RSL temperature-profile arrays (``Tair_C``, ``rsl_z`` and ``rsl_t_C``), surface albedo and emissivity (``alb_surf`` and ``emis_surf``), vegetation LAI (``LAI_id``), and SPARTACUS vertical-layer properties such as ``height``, ``building_frac``, ``veg_frac``, ``building_scale``, ``veg_scale`` and ``veg_ext``.

-  SS specific input parameters are set under ``sites[].properties.spartacus`` and ``sites[].properties.vertical_layers`` (see the generated :doc:`SPARTACUS parameters </inputs/yaml/config-reference/spartacusparams>` and :doc:`vertical layers </inputs/yaml/config-reference/verticallayers>` references).

-  Outputs passed back to SUEWS include net radiation and flux terms: bulk net radiation (``qn``), outgoing shortwave and longwave radiation (``kup`` and ``lup``), surface net radiation by land-cover class (``qn_surf``), layer-resolved roof and wall net radiation (``qn_roof`` and ``qn_wall``), and incoming roof and wall shortwave/longwave radiation diagnostics.

-  SPARTACUS also reports diagnostic top-of-canopy quantities such as ``alb``, ``emis`` and ``Lemission`` in the SPARTACUS output file. These are used internally to derive outgoing shortwave and longwave fluxes, but the quantities passed back into the SUEWS energy-balance calculations are the fluxes and net-radiation terms.

- Output variables (including multi-layer ones) are in the provisional ``SPARTACUS`` output group, written to ``{site}{grid}_YYYY_SPARTACUS_TT.txt`` (see :ref:`output-spartacus`).



RSL and SS Canopy Representation
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~


-  The RSL diagnostic profile contains 30 height levels. With HF08, levels 1 to 19 lie within the urban canopy, level 20 at its top, and the remaining 10 levels run from just above the canopy top to the forcing height (see :ref:`rsl_mod` for the MOST layout).
-  The RSL height levels are non-uniformly spaced: nine levels lie in the lower third of the canopy, one at half canopy height, and the rest are packed increasingly closely towards the canopy top, from below and from above (:numref:`SUEWS-RSL`).
-  The RSL calculation uses a representative canopy height and morphology. This is separate from the SPARTACUS vertical-layer description, where building and vegetation fractions can vary by layer.


.. _SUEWS-RSL:
.. figure:: /assets/img/SUEWS004.png
   :alt: SUEWS-RSL

   SUEWS-RSL module assumes the RSL has 30 layers that are spread between the canopy and within the atmosphere above


A maximum of 15 vertical layers can be used by SPARTACUS-Surface (:numref:`vertial_layers_SS`).
Layer heights are user defined, and the top of the SPARTACUS domain is given by the final value in the ``height`` array.
There is no fixed numeric maximum building height.
Building and vegetation fractions can vary between vertical layers.


.. _vertial_layers_SS:
.. figure:: /assets/img/SUEWS005.png
   :alt: Vertical layers used by SS

   Vertical layers used by SS

.. .. |SUEWS005|

How to use SUEWS-SS
~~~~~~~~~~~~~~~~~~~


.. rubric:: Inputs

To run SUEWS-SS, set in the YAML configuration:

- ``model.physics.net_radiation`` to ``{spartacus: {ldown: SOURCE}}``, with ``observed``, ``cloud`` or ``air`` for ``SOURCE`` (see :ref:`physics_option_forms`);

- with buildings present, ``model.physics.storage_heat`` to a facet-resolved method: ``ehc``, or ``stebbs`` with STEBBS enabled, which passes only ``suews validate --mode dev``; validation rejects other methods. These methods do not use ``model.physics.ohm_inc_qf``; give ``exclude`` if ``suews validate`` asks for it;

- the SS parameters under ``sites[].properties.spartacus`` and the vertical structure under ``sites[].properties.vertical_layers``.

.. note::

  Other SUEWS parameters also need appropriate values.
  For example, LAI, albedos and emissivities are used by SUEWS-SS as explained in :ref:`more_SS_details`.

.. rubric:: Outputs

See :ref:`output-spartacus`.



.. _more_SS_details:

More background information
~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. _Vegetation single scattering albedo (SSA):

.. rubric:: Vegetation single scattering albedo (SSA)

The **shortwave** broadband SSA is equal to the sum of the broadband reflectance :math:`R` and broadband transmittance :math:`T` :cite:`Yang2020Sep`.
Given reflectance :math:`r` and transmittance :math:`t` spectra the SSA is calculated to modify equation

.. math:: \text{SSA} = \ \frac{\int_{\sim 400\ \text{nm}}^{\sim 2200\ \text{nm}}{r \times S}\text{dλ}}{\int_{\sim 400\ \text{nm}}^{\sim 2200\ \text{nm}}S\text{dλ}} + \frac{\int_{\sim 400\ \text{nm}}^{\sim 2200\ \text{nm}}{t \times S}\text{dλ}}{\int_{\sim 400\ \text{nm}}^{\sim 2200\ \text{nm}}S\text{dλ}}

where :math:`S` is the clear-sky surface spectrum (see :numref:`rami5`).

The integrals are performed between 400 nm and 2200 nm because this is the spectral range that RAMI5\ :sup:`5` Järvselja birch stand forest spectra are available.
This is a reasonable approximation since it is where the majority of incoming SW energy resides (as seen from the clear-sky surface spectrum in Fig. 6).

Users can use the sample configuration's value of 0.46, from RAMI5 Järvselja birch stand forest tree types, or calculate their own SSA (:numref:`rami5`).
If ``veg_ssa_sw`` is left out, the model uses 0.5.
There are more tree R and T profiles `here <https://rami-benchmark.jrc.ec.europa.eu/_www/phase_descr.php?strPhase=RAMI5>`__\ :sup:`5`,




.. _rami5:
.. figure:: /assets/img/SUEWS006.png
	:alt: Overview of SUEWS

	RAMI5\ :sup:`5` data used to calculate R, T, and SSA, and R, T, and SSA values: (a) top-of-atmosphere incoming solar flux and clear-sky surface spectrum :cite:`Hogan2020Dec` (b) RAMI5 r and t spectra, and (c) calculated broadband R, T, and SSA values.


The **longwave** broadband SSA could be calculated in the same way but with the integral over the thermal infra-red (8-14 :math:`\mu`\ m), S replaced with the Plank function at Earth surface temperature, and r and t for the spectra for the thermal infra-red.
The approximation that R + T = 2R can be made.
r for different materials is available at https://speclib.jpl.nasa.gov/library.
The peak in the thermal infra-red is about 10 :math:`\mu`\ m.
Based on inspection of r profiles for several tree species, the sample configuration uses SSA=0.06.
If ``veg_ssa_lw`` is left out, the model uses 0.5.

.. rubric:: Building albedo and emissivity

Use broadband values in Table C.1 of :cite:t:`Kotthaus2014Aug`.
Full spectra can be found in the `spectral library documentation <https://micromet.reading.ac.uk/spectral-library/>`__.

.. rubric:: Ground albedo and emissivity

In SUEWS-SS this is calculated as:

.. code-block:: fortran

   (a(1)*sfr(PavSurf)+a(5)*sfr(GrassSurf)+a(6)*sfr(BSoilSurf)+a(7)*sfr(WaterSurf))/ (sfr(PavSurf) + sfr(GrassSurf) + sfr(BSoilSurf) + sfr(WaterSurf))

where ``a`` is either the ground albedo or emissivity.

Set these values under ``sites[].properties.land_cover`` (for example from the spectral library): ``alb`` and ``emis`` for the paved, bare-soil and water land covers, and ``alb_min``, ``alb_max`` and ``emis`` for grass, whose albedo varies with LAI between the two limits.

.. rubric:: Consistency of SUEWS and SS parameters

SPARTACUS-Surface uses vertical-layer plan-area fractions to describe the radiative geometry.
These layer fractions should be interpreted separately from the SUEWS land-cover fractions.

The SUEWS tree land-cover fraction is the total area fraction assigned to evergreen and deciduous trees: ``evetr.sfr`` + ``dectr.sfr`` in YAML (``Fr_EveTr`` + ``Fr_DecTr`` in legacy input files).
This fraction controls the ordinary SUEWS surface mix and may come from land-cover mapping.

The SPARTACUS vegetation profile, ``veg_frac``, describes the vegetation obstruction represented in each vertical layer.
The lowest element, ``veg_frac[0]``, may represent trunk or near-ground obstruction and can therefore be smaller than the total tree land-cover fraction.
Upper-layer ``veg_frac`` values may instead represent crown projected fraction.

For this reason, ``veg_frac[0]`` is not required to equal ``evetr.sfr`` + ``dectr.sfr``.
Users should review differences when land-cover and vertical morphology data come from different sources.
The per-layer geometry bound should still be respected: ``building_frac[i]`` + ``veg_frac[i]`` <= 1.
Vegetation also cannot extend above the tallest tree: set ``veg_frac`` and ``veg_scale`` to zero in every layer whose base is at or above the larger of ``height_deciduous_tree`` and ``height_evergreen_tree`` (under ``land_cover.dectr`` and ``land_cover.evetr``).
Validation rejects a non-zero value in any such layer above the lowest one, and a configuration whose tallest tree is higher than the top of the vertical layers.

.. rubric:: Leaf area index (LAI)

The total vertically integrated LAI provided by SUEWS is used in SS to determine the LAI and vegetation extinction coefficient in each layer. A value given in ``vertical_layers.veg_ext`` replaces the calculated coefficient for that layer.
Set appropriate LAI parameters (``lai``) for the evergreen-tree, deciduous-tree and grass land covers under ``sites[].properties.land_cover``.



.. References
.. ******************
.. .. un-cited:
.. Berrizbeitia SE, EJ Gago, T Muneer 2020: Empirical Models for the Estimation of Solar Sky-Diffuse Radiation.
.. A Review and Experimental Analysis.
.. *Energies*, 13, 701

.. Hogan RJ, T Quaife, R Braghiere 2018: Fast matrix treatment of 3-D radiative transfer in vegetation canopies: SPARTACUS-Vegetation 1.1.
.. *Geoscientific Model Development* 11.1, 339-350.

.. Hogan RJ 2019a: An exponential model of urban geometry for use in radiative transfer applications.
.. *Boundary-Layer Meteorology* 170.3, 357-372.

.. Hogan RJ 2019b: Flexible treatment of radiative transfer in complex urban canopies for use in weather and climate models.
.. *Boundary-Layer Meteorology* 173.1, 53-78.

.. Hogan RJ and M Matricardi 2020: Evaluating and improving the treatment of gases in radiation schemes: the Correlated K-Distribution Model
.. Intercomparison Project (CKDMIP).
.. *Geoscientific* *Model Development* 13, 6501–6521.
