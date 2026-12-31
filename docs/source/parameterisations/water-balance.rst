:doc-source: hand-written

Surface water balance and hydrology
===================================

The surface water balance describes how precipitation and external water use are partitioned between evaporation, runoff and changes in stored water.
It is coupled to the surface energy balance through evaporation, which appears in both budgets.
The budget is defined in :eq:`urban-surface-swb` of :doc:`urban-surface`.

This page first summarises the processes that control the water balance of urban surfaces, and then sets out their formulation in SUEWS: drainage and redistribution, irrigation, evaporation, runoff and the lateral flow of soil water.
Snow-free conditions are assumed throughout; the snowpack is treated in :doc:`snow`.

Water balance
-------------

Surface and soil water stores
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Water in an urban area is held in two types of store :cite:`G86`.
*Surface stores* comprise water intercepted by vegetation and retained on roofs, paved areas and other exposed surfaces.
Their capacities range from a few tenths of a millimetre to a few millimetres, and they fill and empty within hours.
*Soil stores* hold tens to hundreds of millimetres and vary over days to months.

Surface sealing decouples the two.
On pervious surfaces, water infiltrates from the surface store into the soil and may later return to the atmosphere by transpiration and soil evaporation.
On impervious surfaces, infiltration is negligible, and water is removed only by evaporation and runoff.

Drainage and infiltration
~~~~~~~~~~~~~~~~~~~~~~~~~

The rate at which water drains from a wet surface increases non-linearly with the depth of water stored.
In a spruce forest, for example, drainage from the canopy is small until about 2 mm is stored, and increases steeply above that depth :cite:`CW86`.

Runoff from pervious ground arises by two mechanisms.
*Infiltration-excess* runoff occurs when water is supplied faster than the soil can absorb it.
*Saturation-excess* runoff occurs when the soil store is already full.

Controls on evaporation
~~~~~~~~~~~~~~~~~~~~~~~

Evaporation from a wet surface is limited only by the available energy and by the efficiency of turbulent transport of water vapour.
Once the surface is dry, evaporation depends on the supply of water from the soil, mainly through transpiration.
This supply is regulated by the stomata, which close as the soil dries.

Internal and external water use
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Urban areas also receive piped water.
Internal (indoor) water use is discharged to the sewer system and has little effect on the surface water balance.
External (outdoor) water use, mainly irrigation, is an additional input to the surface, equivalent to precipitation :cite:`G86`.

Representation in SUEWS
-----------------------

State variables and notation
~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Each land cover :math:`i` has a surface store, and each land cover except open water also has a soil store.
All stores and fluxes are expressed as depths (mm) over the plan area of the cover concerned, not over the grid.
Fluxes are totals per model timestep, unless stated otherwise.
The principal symbols are listed below.

.. list-table::
   :header-rows: 1
   :widths: 14 52 12 22

   * - Symbol
     - Definition
     - Unit
     - Setting
   * - :math:`f_i`
     - Plan-area fraction of land cover :math:`i`
     - --
     - ``sfr``
   * - :math:`S_i`
     - Depth of water in the surface store
     - mm
     - --
   * - :math:`S_{\mathrm{cap},i}`
     - Storage capacity of the surface store
     - mm
     - ``store_cap``
   * - :math:`W_i`
     - Depth of water in the soil store
     - mm
     - --
   * - :math:`W_{\mathrm{cap},i}`
     - Capacity of the soil store
     - mm
     - ``soil_store_capacity``
   * - :math:`P`
     - Precipitation
     - mm
     - --
   * - :math:`I_i`
     - External water use
     - mm
     - --
   * - :math:`D_i`
     - Drainage from the surface store
     - mm
     - --
   * - :math:`A_i`
     - Water received from other land covers
     - mm
     - --
   * - :math:`E_i`
     - Evaporation
     - mm
     - --
   * - :math:`n`
     - Number of model timesteps per hour
     - --
     - --

The corresponding settings are given for each land cover under ``sites[].properties.land_cover``: ``soil_store_capacity`` and ``soil_depth`` describe the soil, ``storage_drain_params`` the surface store and its drainage, and ``waterdist`` the destination of the drained water.

The formulation rests on the following assumptions:

- the water on a land cover is represented by a single mean depth, so that partial wetting of a surface is not resolved;
- the soil is a single layer without a vertical moisture profile, and exchange with groundwater is not represented;
- the connections between land covers are constant in time and independent of slope and distance;
- each grid is hydrologically isolated, that is, runoff from one grid does not enter another.

.. src: src/suews/src/suews_type_hydro.f95::HYDRO_STATE
.. src: src/supy/data_model/core/surface.py::SurfaceProperties

Sequence of calculations
~~~~~~~~~~~~~~~~~~~~~~~~

The water balance is evaluated in the following order within each timestep:

#. the soil moisture deficit is calculated from the stores at the start of the timestep;
#. external water use is determined for each land cover;
#. drainage is calculated from the surface stores at the start of the timestep;
#. drained water infiltrates into the underlying soil, and the remainder is distributed among the other land covers;
#. the surface resistance is calculated from the deficit obtained in the first step;
#. the evaporative demand of each land cover is calculated from the surface wetness at the start of the timestep;
#. the surface and soil stores are updated, evaporation is limited to the water available, and runoff is determined;
#. soil water is exchanged laterally between land covers.

It follows that precipitation in one timestep contributes to drainage only from the next timestep, whereas water drained from one land cover reaches the others within the same timestep.

This sequence is repeated within a timestep while SUEWS iterates towards a consistent surface temperature.
The water stores are reset to their initial values before each iteration, so that water is conserved.

.. src: src/suews/src/suews_ctrl_driver.f95::SUEWS_cal_Main
.. src: src/suews/src/suews_ctrl_type.f95::check_and_reset_unsafe_states

Drainage and redistribution
---------------------------

Drainage from the surface store
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Drainage :math:`D_i` is a function of the depth of water in the surface store alone.
Three formulations are available, selected for each land cover by ``drain_eq``:

.. math::
   :label: water-balance-drainage

   D_i = \frac{1}{n}
   \begin{cases}
     c_1 \, (S_i - S_{\mathrm{cap},i})^{c_2} , \quad S_i \ge S_{\mathrm{cap},i}
       & \text{threshold power law} \\
     c_1 \left[ \exp(c_2 S_i) - 1 \right]
       & \text{modified Rutter} \\
     c_1 \, S_i^{\,c_2}
       & \text{power law}
   \end{cases}

where :math:`c_1` and :math:`c_2` are empirical coefficients (``drain_coef_1`` and ``drain_coef_2``).
For deciduous trees, :math:`S_{\mathrm{cap},i}` varies seasonally with leaf area.
Drainage cannot exceed the water stored, values below 0.0001 mm are set to zero, and open water does not drain.

.. warning::

   ``drain_eq`` should be specified for every land cover except open water.
   If it is omitted, no drainage is calculated and the surface store can increase without limit.

:cite:t:`GO91` applied the power law to paved surfaces, buildings and irrigated grass, and the modified Rutter form to trees and unirrigated grass.
With their coefficients, a paved surface storing 0.48 mm drains at approximately 1.1 mm |h^-1| (:math:`c_1 = 10`, :math:`c_2 = 3`), whereas unirrigated grass storing 1.3 mm drains at approximately 0.1 mm |h^-1| (:math:`c_1 = 0.013`, :math:`c_2 = 1.71`).
The modified Rutter form in :eq:`water-balance-drainage` follows :cite:t:`CW86`, for which drainage from a dry canopy is zero; the bracket is printed differently in :cite:t:`GO91` and :cite:t:`J11`.

.. src: src/suews/src/suews_phys_waterdist.f95::drainage
.. src: src/supy/data_model/core/hydro.py::StorageDrainParams

Infiltration into the underlying soil
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

For trees, grass and bare soil, drained water is first assigned to the soil store of the same land cover, up to its available capacity:

.. math::
   :label: water-balance-infiltration

   G_i = \min\left( D_i , \; W_{\mathrm{cap},i} - W_i \right) ,

where :math:`G_i` is the infiltration and :math:`W_i` is evaluated at the start of the timestep.
Only the remainder, :math:`D_i - G_i`, is distributed according to ``waterdist``.
The ``waterdist`` settings of a pervious land cover therefore have no effect while its soil store can accept all of the drainage.

This order prevents the export of water from a land cover whose own soil is unsaturated.
It is a modelling choice specific to SUEWS and is not derived from the studies cited on this page.
No infiltration is calculated for paved surfaces and buildings, which are assumed to be impermeable :cite:`J11`.

.. src: src/suews/src/suews_phys_waterdist.f95::cal_waterdist_infiltration_first

Redistribution between land covers
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The water received by land cover :math:`j` from the other land covers of the grid is

.. math::
   :label: water-balance-redistribution

   A_j = \sum_{i \ne j} D_i \, \phi_{i \to j} \, \frac{f_i}{f_j} ,

where :math:`\phi_{i \to j}` is the fraction of the drainage from land cover :math:`i` that is transferred to land cover :math:`j` after infiltration.
The ratio of plan-area fractions converts between depths over the two areas and conserves volume.
For example, if paved surfaces (:math:`f_i = 0.35`) transfer half of their drainage to grass (:math:`f_j = 0.10`), 1 mm of drainage from the paved surfaces supplies :math:`1 \times 0.5 \times 0.35 / 0.10 = 1.75` mm to the grass.

Drainage that is not transferred to other land covers becomes runoff for paved surfaces and buildings (``to_runoff``), and enters the soil store for the remaining land covers (``to_soilstore``).
Where a receiving land cover is absent from the grid, its fraction is added to ``to_runoff`` or ``to_soilstore``, respectively.
The rules for specifying these fractions are given in :ref:`waterdist_yaml_rules`, and the individual fields in :doc:`/inputs/yaml/config-reference/waterdistribution`.

.. src: src/suews/src/suews_phys_waterdist.f95::ReDistributeWater
.. src: src/supy/data_model/core/hydro.py::WaterDistribution

Irrigation and external water use
---------------------------------

External water use is either prescribed or modelled, as selected by ``model.physics.water_use``.
With ``observed``, the depth for each interval is read from the forcing file, either for individual land covers (for example ``wuh_grass``) or as a bulk value (``Wuh``).
The bulk value is applied as the same depth to every land cover without a column of its own.
With ``modelled``, irrigation is estimated from meteorological conditions using the relation proposed by :cite:t:`J11` for grass, which was subsequently extended to trees :cite:`W16`.

Daily irrigation depth
~~~~~~~~~~~~~~~~~~~~~~

The daily depths of automatic irrigation, :math:`I_a`, and manual irrigation, :math:`I_m`, are determined at the start of each day:

.. math::
   :label: water-balance-irrigation-daily

   I_a &= \max\left[ 0 , \; F_a \, (a_0 + a_1 \bar{T} + a_2 t_r) \, w \right] + I_h \\
   I_m &= \max\left[ 0 , \; (1 - F_a) \, (m_0 + m_1 \bar{T} + m_2 t_r) \, w \right] \\
   I_h &= \max\left[ 0 , \; W_{\mathrm{cap},i} + h - (S_i + W_i) \right]

where :math:`\bar{T}` is the mean air temperature of the previous day (degC), :math:`t_r` is the number of days since rain, :math:`F_a` is the fraction of irrigation that is automatic (``faut``), :math:`w` is the fraction of properties irrigated on the given day of the week (``daywatper``), and :math:`a_{0-2}` and :math:`m_{0-2}` are empirical coefficients.
Both depths are zero on days for which irrigation is not permitted (``daywat``) and outside the irrigation season (``ie_start`` to ``ie_end``).

A single set of coefficients applies to evergreen trees, deciduous trees and grass.
In the configuration this set is distributed over the three land covers: ``ie_a`` represents :math:`a_0` under ``evetr``, :math:`a_1` under ``dectr`` and :math:`a_2` under ``grass``, and ``ie_m`` represents :math:`m_0`, :math:`m_1` and :math:`m_2` in the same order.
The values are therefore not separate coefficients for each vegetation type, and all six are used even if a land cover is absent.

The term :math:`I_h` restores the water held by a land cover to a prescribed level, defined by :math:`h` (``h_maintain``) relative to the soil store capacity.
A positive value maintains standing water on the surface, whereas a negative value permits a deficit of that depth before water is added.
Because :math:`I_h` is independent of the irrigation coefficients, :math:`h = 0` refills the soil store on every day for which irrigation is permitted.
This term is not part of the relation of :cite:t:`J11`.

.. src: src/suews/src/suews_phys_dailystate.f95::update_WaterUse
.. src: src/suews/src/suews_phys_dailystate.f95::is_in_irrigation_season
.. src: src/supy/data_model/core/site.py::VegetatedSurfaceProperties

Sub-daily distribution and irrigated area
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The daily depths are distributed over the day by the hourly profiles ``wuprofa_24hr`` (automatic) and ``wuprofm_24hr`` (manual).
Manual irrigation is omitted for the entire day if precipitation on the previous day exceeded 2 mm; precipitation on the current day has no effect.

Modelled depths are multiplied by the ``irrigation_fraction`` of the land cover, whereas observed depths are not.
Irrigation of 10 mm over 30% of the grass is thus represented as 3 mm over the total grass area; irrigated and non-irrigated parts are not distinguished.

Internal water use (``internalwateruse_h``) is then subtracted from the total, and the depth for each land cover is reduced in proportion.
This correction is appropriate for metered totals that include internal use :cite:`G86`.
Modelled depths represent external use only, and ``internalwateruse_h`` should be zero when they are used.

.. src: src/suews/src/suews_phys_waterdist.f95::SUEWS_cal_WaterUse
.. src: src/suews/src/suews_util_profile.f95::get_Prof_SpecTime_sum

Evaporation and the water stores
--------------------------------

Surface resistance of wet and dry surfaces
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The latent heat flux of each land cover is calculated with the Penman-Monteith equation modified for urban areas :cite:`GO91,J11`:

.. math::
   :label: water-balance-penman-monteith

   Q_{E,i} = \frac{ s \, (Q^*_i + Q_F - \Delta Q_{S,i}) + \rho c_p V / r_a }
                  { s + \gamma \, (1 + r_i / r_a) } ,

where :math:`Q^*_i` is the net all-wave radiation, :math:`Q_F` the anthropogenic heat flux, :math:`\Delta Q_{S,i}` the storage heat flux, :math:`s` the slope of the saturation vapour pressure curve, :math:`\gamma` the psychrometric constant, :math:`\rho` the density and :math:`c_p` the specific heat capacity of air, :math:`V` the vapour pressure deficit and :math:`r_a` the aerodynamic resistance.
The available energy is specific to each land cover, whereas :math:`V` and :math:`r_a` are common to the grid.

The resistance :math:`r_i` depends on surface wetness.
For a dry surface (:math:`S_i \le 0.001` mm) it equals the surface resistance :math:`r_s`, which is common to all land covers in the grid.
For a wet surface it is reduced according to :cite:`S78,GO91,J11`

.. math::
   :label: water-balance-wet-resistance

   r_i &= \left[ \frac{\omega}{r_b'} + \frac{1 - \omega}{r_s + r_b'} \right]^{-1} - r_b' ,
   \qquad r_b' = r_b \left( \frac{s}{\gamma} + 1 \right) , \\
   \omega &= \frac{K - 1}{K - S_{w,i} / S_i} , \qquad
   K = \frac{r_s}{r_a} \, \frac{r_a - r_b}{r_s + r_b'} ,

where :math:`r_b` is the boundary-layer resistance, :math:`\omega` is a wetness factor and :math:`S_{w,i}` is the depth above which the surface is regarded as completely wet (``wet_threshold``, 0.5 mm by default).
For :math:`S_i \ge S_{w,i}`, or for :math:`r_s` below 25 s |m^-1|, :math:`\omega = 1` and :math:`r_i = 0`.
:cite:t:`J11` set this threshold equal to the surface storage capacity; it was introduced as a separate parameter by :cite:t:`W16`.

.. src: src/suews/src/suews_phys_evap.f95::cal_evap
.. src: src/suews/src/suews_ctrl_driver.f95::SUEWS_cal_QE

Water supply for evaporation
~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The evaporation :math:`E_i` derived from :eq:`water-balance-penman-monteith` is an evaporative demand, and the extent to which it is met depends on the water stored.
The surface store is updated as

.. math::
   :label: water-balance-surface-store

   S_i^{\mathrm{new}} = S_i + \min(p_i , p_t) - D_i - E_i , \qquad
   p_i = P + I_i + A_i ,

where :math:`p_i` is the total water input and :math:`p_t` is the maximum input accepted per timestep (see `Runoff generation`_).
If :math:`S_i^{\mathrm{new}}` is negative, the surface store is set to zero and the unmet demand is treated according to land cover:

- **Trees, grass and bare soil**: the unmet demand is supplied by the soil store of the same land cover.
  If the soil store holds less than the total unmet demand, no water is extracted and the demand is discarded.
- **Paved surfaces and buildings**: water cannot be extracted from the soil, except where roofs and walls are resolved (see `Water balance of resolved roofs and walls`_).
  The unmet demand is averaged by area and transferred to the trees, grass and bare soil of the grid, following the concept of :cite:t:`G86`.
- **Open water**: evaporation is limited to the water stored.

The latent heat flux is subsequently recalculated from the actual evaporation.
Negative evaporation (dewfall) is added to the surface store.

The soil store of trees, grass and bare soil is updated as

.. math::
   :label: water-balance-soil-store

   W_i^{\mathrm{new}} = \min\left( W_{\mathrm{cap},i} , \;
     W_i - E_{\mathrm{soil},i} + D_i \, \phi_{i \to \mathrm{soil}} \right) ,

where :math:`E_{\mathrm{soil},i}` is the evaporation supplied by the soil and :math:`\phi_{i \to \mathrm{soil}}` is the fraction of drainage that enters the soil, including the infiltration given by :eq:`water-balance-infiltration`.

.. src: src/suews/src/suews_phys_waterdist.f95::cal_water_storage_surf

Dependence of surface conductance on soil moisture
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The surface resistance :math:`r_s` is the inverse of the surface conductance, for which a single value is calculated for the grid (see :doc:`turbulent-fluxes`).
The effect of soil moisture on the conductance is represented by a factor :math:`g(\Delta\theta_v)` that decreases from approximately 1 to 0 as the soil dries:

.. math::
   :label: water-balance-conductance-deficit

   \Delta\theta_v &= \frac{ \sum_v f_v \, (W_{\mathrm{cap},v} - W_v) }{ \sum_v f_v } , \\
   g(\Delta\theta_v) &= \frac{ 1 - \exp\left[ G_{sm} (\Delta\theta_v - \Delta\theta_0) \right] }{ N } ,
   \qquad \Delta\theta_0 = \frac{S_1}{G_{sm}} + S_2 ,

where :math:`\Delta\theta_v` is the area-weighted mean soil moisture deficit of the vegetated land covers :math:`v` (evergreen trees, deciduous trees and grass), :math:`\Delta\theta_0` is the deficit at which the factor reaches zero, and :math:`G_{sm}`, :math:`S_1` and :math:`S_2` are empirical parameters (``g_sm``, ``s1`` and ``s2`` in ``conductance``).
The normalisation :math:`N` depends on ``surface_conductance``:

- with ``jarvi``, :math:`N = 1` :cite:`GO91,J11`;
- with ``ward``, :math:`N = 1 - \exp(-G_{sm} \Delta\theta_0)`, so that the factor equals 1 at zero deficit; :cite:t:`W16` express :math:`\Delta\theta_0` as a single wilting-point deficit.

The exponent follows :cite:t:`GO91`; the bracket is printed differently in :cite:t:`J11`.
A minimum conductance of 0.1 mm |s^-1| applies when :math:`\Delta\theta_v \ge \Delta\theta_0`, when there is no incoming shortwave radiation, and for grids without vegetation.

Because the conductance is common to the grid, the land covers are not independent.
Irrigation of grass, for example, reduces :math:`\Delta\theta_v` and thereby increases the conductance and the evaporation of all dry surfaces in the grid.
Bare soil is subject to the same conductance but does not contribute to :math:`\Delta\theta_v`.

With ``model.physics.soil_moisture: observed``, the deficit is derived from the forcing variable ``sm``.
It is calculated as the difference between the water held at field capacity (``soil_field_capacity``) and the observed soil water, limited to the range from zero to the store capacity.
The observations affect only the conductance and the reported deficit; the modelled soil stores continue to evolve and to limit evaporation.

.. src: src/suews/src/suews_phys_waterdist.f95::cal_smd_veg
.. src: src/suews/src/suews_phys_resist.f95::SurfaceResistance
.. src: src/supy/util/_forcing.py::convert_observed_soil_moisture

Runoff generation
-----------------

Four mechanisms generate surface runoff in SUEWS.

**Excess input rate.**
For all land covers except open water, the part of the water input :math:`p_i` that exceeds a fixed rate of 10 mm |h^-1| (:math:`p_t = 10/n` mm per timestep) becomes runoff immediately and does not enter the surface store.
The threshold applies to the total input, including water received from other land covers.
It is constant, cannot be configured, is independent of soil properties, and is not derived from the studies cited on this page.
For comparison, :cite:t:`J11` assume that infiltration keeps pace with drainage for rainfall below 10 mm in 5 minutes, a rate twelve times higher.
Simulated runoff from pervious land covers during intense rainfall should therefore be interpreted with caution.

**Drainage from impervious surfaces.**
The fraction of drainage from paved surfaces and buildings that is assigned to ``to_runoff`` becomes runoff.

**Saturation of the soil store.**
For trees, grass and bare soil, water in excess of the soil store capacity becomes runoff, corresponding to the upper limit in :eq:`water-balance-soil-store`.

**Overflow of open water.**
Water above the ``state_limit`` of the open-water cover becomes runoff.
The surface stores of the other land covers have no upper limit; an increase in stored water increases drainage but does not cause overflow.

Pipe flow and above-ground runoff
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Runoff from all land covers except open water enters the pipe network up to its capacity, ``pipecapacity`` (mm |h^-1| over the grid).
Where open water is present, a fraction ``runofftowater`` of the excess is transferred to it.
The remainder, or the entire excess where open water is absent, constitutes above-ground runoff.

The transfer to open water is added as a depth over the grid and is not rescaled to the area of open water, so that the resulting rise in water level is underestimated.
If the open water already exceeds its ``state_limit``, the transferred water is included neither in its depth nor in ``ROWater``.

The pipe network has no storage: it is empty at the start of each timestep, and travel time to an outlet is not represented.

.. src: src/suews/src/suews_phys_waterdist.f95::updateFlood

Lateral flow of soil water
--------------------------

After evaporation, soil water is exchanged laterally between land covers, from wetter to drier stores.
The exchange includes the soil beneath paved surfaces and buildings, for which it is the only gain or loss of water.
The flux between each pair of land covers follows a Darcy-type relation :cite:`J11`:

.. math::
   :label: water-balance-lateral-flow

   q_{i \to j} = \bar{K} \, \frac{\psi_j - \psi_i}{X_{ij}} , \qquad
   \psi = \frac{\sqrt{\Theta^{-2} - 1}}{\alpha} , \qquad
   K = K_s \, \Theta^{1/2} \left[ 1 - (1 - \Theta^2)^{1/2} \right]^2 ,

where :math:`\psi` is the soil water suction (mm), which increases as the soil dries, :math:`K` the hydraulic conductivity, :math:`K_s` its value at saturation, and :math:`\bar{K}` the area-weighted mean conductivity of the pair.
The distance :math:`X_{ij}` is half the sum of the side lengths of the two land covers, each treated as a single square.
The flux is expressed as a depth per unit time over land cover :math:`i`; the gain of land cover :math:`j` is :math:`f_i / f_j` times this value, which conserves volume.

The relative saturation is :math:`\Theta = (\theta - \theta_r) / (\theta_s - \theta_r)`, where :math:`\theta` and :math:`\theta_s` are the stored water and the store capacity, each divided by ``soil_depth``.
Two parameters are constant for all soils: :math:`\alpha = 0.0005` |mm^-1|, following :cite:t:`J11`, and the residual water content :math:`\theta_r = 0.1`.
A soil store at or below :math:`\theta_r` does not conduct water.
Water that would exceed the capacity of a store during the exchange is removed as runoff to deep soil.

Lateral flow is calculated only with ``snow_use: disabled``.
When snow is enabled, the redistribution of surface water between land covers is also omitted, and the corresponding fractions are assigned to runoff or to the soil store.

.. src: src/suews/src/suews_phys_waterdist.f95::SUEWS_cal_HorizontalSoilWater

Open water and resolved buildings
---------------------------------

Water balance of open water
~~~~~~~~~~~~~~~~~~~~~~~~~~~

Open water has a surface store but neither a soil store nor drainage.
Its depth changes in response to precipitation, evaporation, external water use, water received from other land covers, and a prescribed net inflow ``flowchange`` (mm |h^-1|, negative for net outflow).
Both the initial depth and ``state_limit`` should be specified, because evaporation from open water that is initially empty is limited to the water it subsequently receives.

.. src: src/suews/src/suews_phys_waterdist.f95::cal_water_storage

Water balance of resolved roofs and walls
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Each roof and wall layer has its own surface and soil stores when storage heat is calculated with ``ehc``, radiation is calculated with SPARTACUS-Surface, and snow is disabled.
Precipitation, external water use and water from other land covers are applied to the roofs only.
Walls receive no water, on the grounds that roof water is carried past them by gutters and that wetting by driving rain is negligible :cite:`GO91`.

Drainage from each facet first enters the soil store of that facet, as on a green roof, and the excess becomes runoff.
When the surface of a facet is dry, evaporation is supplied by its soil store until the store is empty, and no unmet demand is transferred to other land covers.
In this configuration buildings transfer no water to other land covers, their ``waterdist`` settings have no effect, and the soil beneath them is excluded from lateral flow.

.. src: src/suews/src/suews_phys_waterdist.f95::use_building_facet_hydrology
.. src: src/suews/src/suews_phys_waterdist.f95::cal_water_storage_building

Interpretation of model output
------------------------------

Interdependence of land covers
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The land covers of a grid share a surface conductance, exchange water, and may assume the unmet evaporative demand of one another.
The difference between two land covers in one simulation, for example irrigated grass and bare soil, is therefore not equivalent to the difference between two sites composed entirely of those covers.
The effect of a change in land cover or irrigation should be assessed from grid averages of simulations with and without the change.

Units and reference areas
~~~~~~~~~~~~~~~~~~~~~~~~~

In saved output, ``Rain``, ``Irr``, ``Evap``, ``RO``, ``TotCh``, ``Drainage`` and ``ROSoil`` are mean rates over the output interval, by default in kg |m^-2| |s^-1|; multiplication by the length of the interval in seconds gives the depth in mm.
``State``, ``NWtrState`` and ``SMD`` are amounts in kg |m^-2|, equivalent to mm (see :ref:`units_reference`).

``Rain``, ``Irr``, ``Evap``, ``RO``, ``TotCh`` and ``State`` are averages over the entire grid, whereas ``SMD``, ``Drainage``, ``NWtrState`` and ``ROSoil`` are averages over the part of the grid that is not open water.

Closure of the water balance
~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``RO`` is the runoff generated by all land covers before its division between pipes, above-ground runoff and open water.
It excludes ``ROSoil``, the loss to deep soil during lateral flow.
In the absence of snow, prescribed inflow to open water and transfer of excess runoff to open water, the water balance of the grid is

.. math::
   :label: water-balance-output-closure

   \mathtt{Rain} + \mathtt{Irr} = \mathtt{Evap} + \mathtt{RO}
     + (1 - f_{\mathrm{water}}) \, \mathtt{ROSoil} + \mathtt{TotCh} ,

where :math:`f_{\mathrm{water}}` is the plan-area fraction of open water.
The balance does not close when ``runofftowater`` transfers water to open water that is below its ``state_limit``, because this water is included in ``RO`` and part of it is counted again in ``TotCh``.

.. src: src/supy/data_model/output/suews_vars.py::SUEWS_VARIABLES
.. src: src/suews/src/suews_phys_waterdist.f95::SUEWS_cal_SoilState
