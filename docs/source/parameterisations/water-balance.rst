:doc-source: hand-written

Surface water balance and hydrology
===================================

A summer storm crosses the reference neighbourhood of :doc:`urban-surface`.
Within minutes the roofs shed water into gutters.
The lawns look almost unchanged, because most of what falls on them has already gone into the soil.
An hour later the roads are dry again, but the lawns and trees will live on that rain for days.

This page first explains why each surface treats the same rain so differently, and then follows the water through SUEWS, step by step.
One sentence holds the key to the second half: SUEWS stores water separately for each land cover, but evaporation from dry surfaces is controlled by one conductance shared by the whole grid.
The budget that all of this must satisfy, :eq:`urban-surface-swb`, is introduced in :doc:`urban-surface`.
The page describes runs without snow; :doc:`snow` covers the snowpack.

Water balance
-------------

Where water is held in a city
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Water in a neighbourhood is held in two kinds of place.
The first is on surfaces: films on leaves, puddles on asphalt, wet roof tiles.
These stores are small, from a few tenths of a millimetre to a few millimetres, and they fill and empty within hours.
The second is in the soil, which holds tens to hundreds of millimetres and changes over days to months.
:cite:t:`G86` built their urban water balance on this distinction, and it still underlies SUEWS.

Sealing the ground breaks the link between the two.
Rain on a lawn can pass from the surface to the soil and return to the air later through the grass.
Rain on a road cannot, so it either evaporates soon or runs off.

How surfaces shed and soak up water
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

A wet surface loses water downwards at a rate that grows quickly with the amount it holds.
Measurements in spruce forest show this well: drainage is slight until the canopy holds about 2 mm, and then rises steeply :cite:`CW86`.

Whether the ground can absorb the water that reaches it depends on two limits.
Water may arrive faster than the soil can take it in, which gives *infiltration-excess* runoff.
Or the soil may already be full, which gives *saturation-excess* runoff.

What controls evaporation from wet and dry surfaces
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Water lying on a surface evaporates freely, limited only by the energy available and by how well the air carries vapour away.
Once the surface is dry, water must come from the soil, mostly through plants.
Leaves regulate this flow through their stomata, which close as the soil dries.

Water that people add and carry away
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Cities also have a second water system, made of supply pipes, sewers and storm drains.
Mains water used indoors goes to the sewer and hardly touches the outdoor balance, whereas water used outdoors, chiefly for irrigation, acts like extra rain :cite:`G86`.

How SUEWS represents the water balance
--------------------------------------

Stores and symbols for each land cover
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Each land cover :math:`i`, with plan-area fraction :math:`f_i`, has a surface store :math:`S_i`, and each cover except open water also has a soil store :math:`W_i` with capacity :math:`W_{\mathrm{cap},i}`.
All are depths in mm over the area of that cover, not over the grid.
Fluxes below are depths per timestep, and :math:`n` is the number of timesteps in an hour.

These stores are the main simplification.
A surface store has one depth for the whole cover, so there are no separate puddles or dry patches.
A soil store is a single layer with no vertical profile and no groundwater below it.

The settings are given for each cover under ``sites[].properties.land_cover``: ``soil_store_capacity`` and ``soil_depth`` for the soil, ``storage_drain_params`` for the surface store and its drainage, and ``waterdist`` for where the drained water goes.

.. src: src/suews/src/suews_type_hydro.f95::HYDRO_STATE
.. src: src/supy/data_model/core/surface.py::SurfaceProperties

Order of the water calculations
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

In every timestep SUEWS takes the following steps:

#. find the soil moisture deficit from the stores as they stand at the start of the step;
#. find the irrigation for each cover;
#. drain each surface store, starting from its depth at the start of the step;
#. let drained water enter the soil beneath, and share out the rest among the other covers;
#. compute the surface resistance, using the deficit from the first step;
#. compute the evaporation that each cover could supply, given how wet its surface was at the start of the step;
#. update the surface and soil stores, cut evaporation where water runs out, and collect the runoff;
#. move soil water sideways between covers.

Rain that falls in one step can drain only from the next step onwards.
Water drained from one cover, however, reaches the others within the same step.

SUEWS repeats the steps within a timestep while it searches for a consistent surface temperature.
The water stores are set back to their starting values before each repeat, so no water is counted twice.

.. src: src/suews/src/suews_ctrl_driver.f95::SUEWS_cal_Main
.. src: src/suews/src/suews_ctrl_type.f95::check_and_reset_unsafe_states

Drainage and redistribution in SUEWS
------------------------------------

Drainage from a surface store
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The drainage :math:`D_i` of a cover depends only on the depth in its surface store.
Three forms are available, chosen for each cover with ``drain_eq``:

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

Here :math:`c_1` and :math:`c_2` are ``drain_coef_1`` and ``drain_coef_2``, and :math:`S_{\mathrm{cap},i}` is ``store_cap``.
For deciduous trees, ``store_cap`` follows leaf area through the year.
A cover never drains more than it holds, amounts below 0.0001 mm are ignored, and open water does not drain.

.. warning::

   Set ``drain_eq`` for every cover except open water.
   If it is left unset, the cover does not drain and its surface store can grow without limit.

:cite:t:`GO91` used the power law for paved surfaces, buildings and irrigated grass, and the Rutter form for trees and unirrigated grass.
A paved surface holding 0.48 mm drains at about 1.1 mm |h^-1| (:math:`c_1 = 10`, :math:`c_2 = 3`), whereas grass holding 1.3 mm drains at only about 0.1 mm |h^-1| (:math:`c_1 = 0.013`, :math:`c_2 = 1.71`).
The Rutter form follows :cite:t:`CW86`, in which a dry canopy does not drain; the bracket is printed differently in :cite:t:`GO91` and :cite:t:`J11`.

.. src: src/suews/src/suews_phys_waterdist.f95::drainage
.. src: src/supy/data_model/core/hydro.py::StorageDrainParams

Infiltration before redistribution
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Under trees, grass and bare soil, drained water first fills the soil of the same cover.
The amount that enters in this way is

.. math::
   :label: water-balance-infiltration

   G_i = \min\left( D_i , \; W_{\mathrm{cap},i} - W_i \right) ,

with :math:`W_i` taken at the start of the step.
Only the remainder, :math:`D_i - G_i`, is divided according to ``waterdist``.
While the soil has room for all the drainage, the ``waterdist`` settings of that cover therefore change nothing.

This order avoids sending water off a lawn whose own soil is still dry.
It is a modelling choice made in SUEWS and is not taken from the papers cited on this page.
Paved surfaces and buildings have no such step, because SUEWS assumes that no water seeps through them :cite:`J11`.

.. src: src/suews/src/suews_phys_waterdist.f95::cal_waterdist_infiltration_first

Water passed between land covers
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Let :math:`\phi_{i \to j}` be the fraction of the drainage of cover :math:`i` that is sent to cover :math:`j`, after the infiltration step.
The water that arrives on cover :math:`j` is

.. math::
   :label: water-balance-redistribution

   A_j = \sum_{i \ne j} D_i \, \phi_{i \to j} \, \frac{f_i}{f_j} .

The ratio of areas keeps the volume of water the same.
Suppose paved surfaces cover 35% of the grid and send half of their drainage to a lawn that covers 10%.
For each 1 mm drained from the paving, the lawn receives :math:`1 \times 0.5 \times 0.35 / 0.10 = 1.75` mm.

The drainage that is not sent to other covers goes to runoff from paved surfaces and buildings (``to_runoff``), and to the soil store from the other covers (``to_soilstore``).
If a receiving cover is absent from the grid, its share is added to that same runoff or soil share.
:ref:`waterdist_yaml_rules` gives the rules for writing these fractions, and :doc:`/inputs/yaml/config-reference/waterdistribution` lists them.

The fractions describe typical connections, such as downpipes that end on a lawn, and are fixed in time and do not depend on slope or distance.
Water is passed only within a grid: runoff between grids is not available.

.. src: src/suews/src/suews_phys_waterdist.f95::ReDistributeWater
.. src: src/supy/data_model/core/hydro.py::WaterDistribution

Irrigation and external water use
---------------------------------

``model.physics.water_use`` selects where outdoor water use comes from.
With ``observed``, the forcing file supplies the depth for each interval, either for each cover (such as ``wuh_grass``) or as one bulk column (``Wuh``), which is applied as the same depth to every cover without a column of its own.
With ``modelled``, SUEWS estimates irrigation from the weather with the equation that :cite:t:`J11` give for grass, later extended to trees :cite:`W16`.

Daily irrigation depth
~~~~~~~~~~~~~~~~~~~~~~

At the start of each day, SUEWS sets an automatic depth :math:`I_a` and a manual depth :math:`I_m` for the whole day:

.. math::
   :label: water-balance-irrigation-daily

   I_a &= \max\left[ 0 , \; F_a \, (a_0 + a_1 \bar{T} + a_2 t_r) \, w \right] + I_h \\
   I_m &= \max\left[ 0 , \; (1 - F_a) \, (m_0 + m_1 \bar{T} + m_2 t_r) \, w \right] \\
   I_h &= \max\left[ 0 , \; W_{\mathrm{cap},i} + h - (S_i + W_i) \right]

:math:`\bar{T}` is the mean air temperature of the previous day (degC), :math:`t_r` the number of days since rain, :math:`F_a` the automatic share (``faut``) and :math:`w` the fraction of properties that water on that day of the week (``daywatper``).
Both depths are zero on days when watering is not allowed (``daywat``) and outside the season from ``ie_start`` to ``ie_end``.

One set of coefficients serves evergreen trees, deciduous trees and grass alike.
The configuration spreads that set over the three covers: ``ie_a`` holds :math:`a_0` under ``evetr``, :math:`a_1` under ``dectr`` and :math:`a_2` under ``grass``, and ``ie_m`` holds the manual coefficients in the same order.
They are not separate settings for each vegetation type, and all six are read even when a cover is absent.

:math:`I_h` is a top-up that restores the water held by a cover to a level set by :math:`h` (``h_maintain``).
A positive value keeps water standing on the surface; a negative value lets the soil dry by that depth before water is added.
Because the top-up is added whatever the coefficients are, a value of zero refills the soil on every watering day.
This term is not in :cite:t:`J11`.

.. src: src/suews/src/suews_phys_dailystate.f95::update_WaterUse
.. src: src/suews/src/suews_phys_dailystate.f95::is_in_irrigation_season
.. src: src/supy/data_model/core/site.py::VegetatedSurfaceProperties

Timing and area of irrigation
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The daily depths are spread over the day by the hourly profiles ``wuprofa_24hr`` (automatic) and ``wuprofm_24hr`` (manual).
Manual watering is skipped for the whole day if more than 2 mm of rain fell on the previous day; rain on the day itself does not stop it.

The modelled result is multiplied by the ``irrigation_fraction`` of each cover; observed values are not.
If 30% of the grass is irrigated with 10 mm, SUEWS adds 3 mm to all of the grass.
It does not keep a watered part and a dry part.

Finally, indoor use (``internalwateruse_h``) is subtracted from the total, and each cover is reduced in proportion.
This suits metered totals that include indoor use :cite:`G86`; modelled depths already exclude it, so keep ``internalwateruse_h`` at zero with them.

.. src: src/suews/src/suews_phys_waterdist.f95::SUEWS_cal_WaterUse
.. src: src/suews/src/suews_util_profile.f95::get_Prof_SpecTime_sum

Evaporation and the water stores
--------------------------------

Resistance of wet and dry surfaces
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The latent heat flux of each cover comes from the Penman-Monteith equation in its urban form :cite:`GO91,J11`:

.. math::
   :label: water-balance-penman-monteith

   Q_{E,i} = \frac{ s \, (Q^*_i + Q_F - \Delta Q_{S,i}) + \rho c_p V / r_a }
                  { s + \gamma \, (1 + r_i / r_a) } ,

where :math:`s` is the slope of the saturation vapour pressure curve, :math:`\gamma` the psychrometric constant, :math:`V` the vapour pressure deficit and :math:`r_a` the aerodynamic resistance.
The available energy belongs to the cover, but :math:`V` and :math:`r_a` are shared by the grid.

The resistance :math:`r_i` depends on how wet the surface is.
On a dry surface (:math:`S_i \le 0.001` mm) it equals the surface resistance :math:`r_s`, which is the same for every cover in the grid.
On a wet surface it is lower :cite:`S78,GO91,J11`:

.. math::
   :label: water-balance-wet-resistance

   r_i &= \left[ \frac{\omega}{r_b'} + \frac{1 - \omega}{r_s + r_b'} \right]^{-1} - r_b' ,
   \qquad r_b' = r_b \left( \frac{s}{\gamma} + 1 \right) , \\
   \omega &= \frac{K - 1}{K - S_{w,i} / S_i} , \qquad
   K = \frac{r_s}{r_a} \, \frac{r_a - r_b}{r_s + r_b'} ,

with :math:`r_b` the boundary-layer resistance and :math:`\omega` a wetness factor.
Once :math:`S_i` reaches the threshold :math:`S_{w,i}` (``wet_threshold``, 0.5 mm by default), or if :math:`r_s` is below 25 s |m^-1|, :math:`\omega` is 1 and the resistance is zero.
:cite:t:`J11` used the storage capacity as this threshold; :cite:t:`W16` made it a separate setting.

.. src: src/suews/src/suews_phys_evap.f95::cal_evap
.. src: src/suews/src/suews_ctrl_driver.f95::SUEWS_cal_QE

Which store supplies the evaporation
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The evaporation :math:`E_i` found in this way is a demand, and the stores decide how much of it is met.
Each surface store is updated as

.. math::
   :label: water-balance-surface-store

   S_i^{\mathrm{new}} = S_i + \min(p_i , p_t) - D_i - E_i , \qquad
   p_i = P + I_i + A_i ,

where :math:`P` is rain, :math:`I_i` external water use, :math:`A_i` water from other covers and :math:`p_t` the input limit described under `Runoff generation`_.
If the result is negative, the surface has run dry and the unmet demand is handled as follows:

- **Trees, grass and bare soil** take the unmet demand from their own soil store.
  If the soil holds less than the whole unmet demand, SUEWS drops that demand and leaves the soil water in place.
- **Paved surfaces and buildings** cannot draw on soil (resolved roofs and walls can; see `Water on resolved roofs and walls`_).
  Their unmet demand is averaged by area and passed to the trees, grass and bare soil of the grid, an idea already present in :cite:t:`G86`.
- **Open water** evaporates only what it holds.

The latent heat flux is then recomputed from the evaporation that really took place.
Negative evaporation, which is dew, adds water to the surface store.

The soil store of trees, grass and bare soil gains what drainage supplies:

.. math::
   :label: water-balance-soil-store

   W_i^{\mathrm{new}} = \min\left( W_{\mathrm{cap},i} , \;
     W_i - E_{\mathrm{soil},i} + D_i \, \phi_{i \to \mathrm{soil}} \right) ,

where :math:`E_{\mathrm{soil},i}` is the evaporation taken from the soil and :math:`\phi_{i \to \mathrm{soil}}` includes the infiltration of :eq:`water-balance-infiltration`.

.. src: src/suews/src/suews_phys_waterdist.f95::cal_water_storage_surf

Feedback of soil moisture on conductance
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The surface resistance is the inverse of the surface conductance, which SUEWS computes once for the grid; see :doc:`turbulent-fluxes`.
One of its factors falls from near 1 to 0 as the soil dries.
It uses :math:`\Delta\theta_v`, the soil moisture deficit averaged over the vegetation :math:`v` (both tree covers and grass):

.. math::
   :label: water-balance-conductance-deficit

   \Delta\theta_v &= \frac{ \sum_v f_v \, (W_{\mathrm{cap},v} - W_v) }{ \sum_v f_v } , \\
   g(\Delta\theta_v) &= \frac{ 1 - \exp\left[ G_{sm} (\Delta\theta_v - \Delta\theta_0) \right] }{ N } ,
   \qquad \Delta\theta_0 = \frac{S_1}{G_{sm}} + S_2 .

:math:`G_{sm}`, :math:`S_1` and :math:`S_2` are ``g_sm``, ``s1`` and ``s2`` in ``conductance``.
Once the deficit reaches :math:`\Delta\theta_0`, or when there is no sunlight, only a minimum conductance of 0.1 mm |s^-1| remains.
The exponent follows :cite:t:`GO91`; its bracket is printed differently in :cite:t:`J11`.
With ``surface_conductance: jarvi``, :math:`N = 1` :cite:`GO91,J11`.
With ``ward``, :math:`N = 1 - \exp(-G_{sm} \Delta\theta_0)`, so that the factor is exactly 1 when the soil is full; :cite:t:`W16` write the limit as a single wilting-point deficit.

This closes a loop.
Watering the grass lowers :math:`\Delta\theta_v`, which raises the one shared conductance, which slightly raises evaporation from every dry surface in the grid.
Bare soil evaporates with the same conductance but does not enter :math:`\Delta\theta_v`.
A grid without vegetation keeps the minimum conductance.

With ``model.physics.soil_moisture: observed``, the deficit comes from the forcing column ``sm`` instead.
SUEWS subtracts the observed soil water from the water held at field capacity (``soil_field_capacity``) and limits the result to between zero and the store capacity.
The modelled soil stores still evolve and still limit evaporation; only the conductance and the reported deficit use the observations.

.. src: src/suews/src/suews_phys_waterdist.f95::cal_smd_veg
.. src: src/suews/src/suews_phys_resist.f95::SurfaceResistance
.. src: src/supy/util/_forcing.py::convert_observed_soil_moisture

Runoff generation
-----------------

SUEWS produces surface runoff in four ways.

**Water arriving too fast.**
On every cover except open water, the part of the input :math:`p_i` above a fixed 10 mm |h^-1| (:math:`p_t = 10/n` mm per timestep) becomes runoff at once and never enters the surface store.

The test uses all the water arriving on the cover, so a lawn that also receives water from paving reaches the limit sooner.
The value is not a setting, does not depend on the soil, and is not taken from the papers cited on this page.
:cite:t:`J11` instead assume that soil takes in all drainage as long as rainfall stays below 10 mm in 5 minutes, a rate twelve times higher.
Treat runoff from permeable ground in intense rain with care.

**Drainage from sealed surfaces.**
The share of drainage that ``waterdist`` assigns to ``to_runoff`` leaves paved surfaces and buildings as runoff.

**Full soil.**
Under trees, grass and bare soil, water above the capacity of the soil store becomes runoff; this is the part cut off by the minimum in :eq:`water-balance-soil-store`.

**Full water body.**
Open water above its ``state_limit`` runs off.
The surface stores of the other covers have no upper limit: a deep store drains faster, but it does not overflow.

Pipes and above-ground runoff
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Runoff from all covers except open water enters the pipes until they reach ``pipecapacity`` (mm |h^-1| over the grid).
If the grid contains open water, the fraction ``runofftowater`` of the excess goes there; the rest, or all of it where there is no open water, is above-ground runoff.
SUEWS adds the water sent to open water as a depth over the whole grid, without scaling it to the smaller area of the water, so the rise in water level is underestimated.
If the water body is already above its ``state_limit``, this water is added neither to its depth nor to ``ROWater``.

Pipes have no memory: each timestep starts with empty pipes, and there is no travel time to an outlet.

.. src: src/suews/src/suews_phys_waterdist.f95::updateFlood

Soil water moving between land covers
-------------------------------------

After evaporation, soil water moves sideways from wetter to drier stores, including the soil under paving and buildings.
This is the only way that soil under sealed surfaces gains or loses water.
For each pair of covers, SUEWS applies a Darcy-type law :cite:`J11`:

.. math::
   :label: water-balance-lateral-flow

   q_{i \to j} = \bar{K} \, \frac{\psi_j - \psi_i}{X_{ij}} , \qquad
   \psi = \frac{\sqrt{\Theta^{-2} - 1}}{\alpha} , \qquad
   K = K_s \, \Theta^{1/2} \left[ 1 - (1 - \Theta^2)^{1/2} \right]^2 .

:math:`\psi` is the suction, which is greater in drier soil, and :math:`K_s` is the saturated hydraulic conductivity of each cover.
:math:`\bar{K}` is the area-weighted mean conductivity of the pair, and :math:`X_{ij}` is half the sum of the side lengths of the two covers, each treated as one square.
The flux is a depth per unit time over cover :math:`i`; cover :math:`j` gains :math:`f_i / f_j` times as much, which conserves volume.
The relative saturation is :math:`\Theta = (\theta - \theta_r) / (\theta_s - \theta_r)`, with :math:`\theta` and :math:`\theta_s` the stored water and the capacity divided by ``soil_depth``.

Two values are fixed for all soils: :math:`\alpha = 0.0005` |mm^-1|, as in :cite:t:`J11`, and a residual water content :math:`\theta_r = 0.1`.
A store at or below :math:`\theta_r` does not conduct water, and water that would overfill a store during the exchange leaves as runoff to deep soil.

Lateral flow is computed only with ``snow_use: disabled``.
With snow enabled, no surface water is passed between covers either; those shares go to runoff or to the soil.

.. src: src/suews/src/suews_phys_waterdist.f95::SUEWS_cal_HorizontalSoilWater

Open water and resolved buildings
---------------------------------

Water level of the open-water cover
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Open water has a surface store but no soil store and no drainage.
Its depth changes with rain, evaporation, external water use, water from other covers, and a prescribed net inflow ``flowchange`` (mm |h^-1|, negative for outflow).
Set both the starting depth and ``state_limit``, because a pond that starts empty can evaporate only the water that reaches it later.

.. src: src/suews/src/suews_phys_waterdist.f95::cal_water_storage

Water on resolved roofs and walls
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

When storage heat uses ``ehc``, radiation uses SPARTACUS-Surface and snow is disabled, each roof and wall layer has its own surface and soil stores.
Rain, water use and water from other covers all fall on the roofs.
Walls receive none: gutters carry roof water past them, and driving rain is neglected :cite:`GO91`.
Each facet drains into its own soil store first, as on a green roof, and the excess is runoff.
When its surface is dry, a facet evaporates from that soil store until the store is empty, and passes no unmet demand to other covers.
Buildings then send no water to other covers, their ``waterdist`` settings have no effect, and their soil takes no part in lateral flow.

.. src: src/suews/src/suews_phys_waterdist.f95::use_building_facet_hydrology
.. src: src/suews/src/suews_phys_waterdist.f95::cal_water_storage_building

What this means when you read results
-------------------------------------

**Compare grids, not covers within a grid.**
Two covers of one grid share a conductance, exchange water, and can take over each other's evaporation demand.
The difference between irrigated grass and bare soil in one run is therefore not the difference between a site of grass and a site of bare soil.
To find the effect of a change, run the grid with and without it and compare the grid averages.

**Check the unit and the area of each output.**
In saved output, ``Rain``, ``Irr``, ``Evap``, ``RO``, ``TotCh``, ``Drainage`` and ``ROSoil`` are mean rates over the output interval, by default in kg |m^-2| |s^-1|; multiply by the length of the interval in seconds to get mm.
``State``, ``NWtrState`` and ``SMD`` are amounts in kg |m^-2|, equal to mm (see :ref:`units_reference`).
``Rain``, ``Irr``, ``Evap``, ``RO``, ``TotCh`` and ``State`` are averages over the whole grid.
``SMD``, ``Drainage``, ``NWtrState`` and ``ROSoil`` are averages over the part of the grid that is not open water.

**Close the budget with every term.**
``RO`` is the runoff of all covers before it is divided between pipes, above-ground flow and open water.
It does not include ``ROSoil``, the loss to deep soil during lateral flow.
Without snow, prescribed inflow or excess runoff sent to open water, the grid budget is

.. math::
   :label: water-balance-output-closure

   \mathtt{Rain} + \mathtt{Irr} = \mathtt{Evap} + \mathtt{RO}
     + (1 - f_{\mathrm{water}}) \, \mathtt{ROSoil} + \mathtt{TotCh} .

When ``runofftowater`` sends water to a water body that is not full, the two sides differ: ``RO`` already counts that water as lost, and part of it appears again in ``TotCh``.

.. src: src/supy/data_model/output/suews_vars.py::SUEWS_VARIABLES
.. src: src/suews/src/suews_phys_waterdist.f95::SUEWS_cal_SoilState
