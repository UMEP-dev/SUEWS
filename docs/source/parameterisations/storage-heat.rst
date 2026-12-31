:doc-source: hand-written

Storage heat flux
=================

The net storage heat flux, :math:`\Delta Q_S`, is the rate at which heat is taken up or released by the ground, buildings, vegetation and other materials of an urban area.
Heat is typically stored during the day and released after sunset, which delays the cooling of urban areas relative to their rural surroundings.
In densely built areas :math:`\Delta Q_S` can be comparable in magnitude to the turbulent heat fluxes :cite:`GO99,oke2017urban`.

This page first summarises the physical basis of urban heat storage, and then describes the methods available in SUEWS, which are selected by ``model.physics.storage_heat``.

Storage heat flux in the urban energy balance
---------------------------------------------

The surface energy balance of an urban area is

.. math::
   :label: storage-heat-energy-balance

   Q^* + Q_F = Q_H + Q_E + \Delta Q_S ,

where :math:`Q^*` is the net all-wave radiation, :math:`Q_F` the anthropogenic heat flux, and :math:`Q_H` and :math:`Q_E` the turbulent sensible and latent heat fluxes.
:math:`\Delta Q_S` is the net rate at which heat accumulates in all materials below and within the canopy: buildings, roads, vegetation, soil and water.
Horizontal advection of heat is neglected, as it is throughout SUEWS.

Three characteristics of urban areas increase this term :cite:`oke2017urban`:

- construction materials such as concrete, brick, stone and asphalt are dense and conduct heat well;
- walls and roofs increase the area in contact with the atmosphere, which can be several times the plan area;
- street canyons trap radiation, so that walls and roads absorb energy that would be lost from an open surface.

Conduction into the urban fabric
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Heat is transferred within a solid by conduction along the temperature gradient.
Fourier's law gives the conductive flux density :math:`G` at depth :math:`z` (positive downwards, into the material):

.. math::
   :label: storage-heat-fourier

   G = -k \frac{\partial T}{\partial z} ,

where :math:`k` is the thermal conductivity (W |m^-1| |K^-1|).
Conservation of energy in a thin slice then yields the one-dimensional heat equation,

.. math::
   :label: storage-heat-heat-equation

   \frac{\partial T}{\partial t} = \kappa \frac{\partial^2 T}{\partial z^2} ,
   \qquad \kappa = \frac{k}{C} ,

with :math:`C = \rho c_p` the volumetric heat capacity (J |m^-3| |K^-1|) and :math:`\kappa` the thermal diffusivity (|m^2| |s^-1|).
The conductivity determines the rate at which heat is transmitted, and the heat capacity the temperature change per unit of heat absorbed.
The storage heat flux of a facet is the conductive flux through its outer face, :math:`G` at :math:`z = 0`; it equals the rate of change of the heat content of the facet only when no heat passes through the inner face.

Thermal admittance of urban materials
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Consider a thick, uniform slab whose surface temperature oscillates with amplitude :math:`A_T` and angular frequency :math:`\omega`.
The solution of :eq:`storage-heat-heat-equation` is a temperature wave that decays with depth over the damping depth :math:`d`; the amplitude of the surface flux is :math:`G_0`:

.. math::
   :label: storage-heat-admittance

   d = \sqrt{2\kappa / \omega} , \qquad
   G_0 = \mu \sqrt{\omega}\, A_T , \qquad
   \mu = \sqrt{k \rho c_p} .

The thermal admittance :math:`\mu` (:math:`\mathrm{J\,m^{-2}\,s^{-1/2}\,K^{-1}}`) is the material property that determines the heat taken up by a surface for a given variation in its temperature :cite:`oke2017urban`.
Materials of high admittance, such as asphalt and solid masonry, absorb large fluxes with moderate surface warming.
Materials of low admittance, such as dry, loose soil and insulated roofs, warm rapidly at the surface but store little heat.
For a diurnal cycle, :math:`d` is of the order of ten centimetres in most building materials, so that most of the daily storage occurs in the outermost few centimetres of each facet.

Phase lag and hysteresis of storage heat
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The same solution shows that the surface flux leads the surface temperature by one eighth of a cycle, approximately three hours for a diurnal wave :cite:`oke2017urban`.
The storage heat flux therefore depends on the rate of change of the surface heating as well as on its magnitude.
As a result, the observed relation between :math:`\Delta Q_S` and :math:`Q^*` forms a hysteresis loop: for a given :math:`Q^*`, heat uptake is larger in the morning, when radiation is increasing, than in the afternoon, when it is decreasing, and the daily maximum of :math:`\Delta Q_S` precedes that of :math:`Q^*` :cite:`G91,GO99`.
A storage heat scheme must reproduce this hysteresis.

Control volume for urban heat storage
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

At the local scale, :math:`\Delta Q_S` is defined for a control volume that extends from the top of the roughness elements to the depth at which the diurnal temperature wave is negligible.
Two of its boundaries require particular attention.
At the lower boundary, in the ground, an annual temperature wave persists below the depth reached by the diurnal wave.
At the indoor boundary, building envelopes exchange heat with heated or cooled rooms as well as with the outdoor air.
A bulk scheme represents these effects implicitly through its parameters, whereas a facet-resolving scheme requires the indoor and deep-ground boundary conditions to be prescribed.

Representation in SUEWS
-----------------------

The storage heat method is selected by ``model.physics.storage_heat`` (see the generated :ref:`storage_heat <storage_heat>` reference).
The methods fall into three groups: empirical methods represent the area by a bulk hysteresis relation; dynamic methods retain this relation but derive its coefficients from material properties and weather; and the conduction method solves the heat equation for each facet or for an aggregated slab.
The material-layer and vertical-layer inputs required by these methods are described in :ref:`layer_conventions`.

Available methods
~~~~~~~~~~~~~~~~~

.. list-table:: Storage heat methods in SUEWS
   :header-rows: 1
   :widths: 16 30 30 24

   * - ``storage_heat``
     - Main inputs
     - Representation and coupling
     - Status
   * - ``observed``
     - ``qs`` column in the forcing file
     - Prescribed; no storage physics
     - Runs in the ``public`` profile
   * - ``ohm`` (default)
     - ``ohm_coef`` and thresholds per land cover
     - Empirical hysteresis on grid :math:`Q^*`
     - Runs in the ``public`` profile
   * - ``dyohm``
     - As ``ohm``, plus layer-0 thermal properties of every land cover and ``lambda_c``
     - Daily coefficients from material and weather, per surface
     - Runs in the ``public`` profile
   * - ``dyohm_building``
     - As ``ohm``, plus layer-0 building thermal properties and ``lambda_c``
     - Dynamic building coefficients; ordinary OHM elsewhere
     - Runs in the ``public`` profile
   * - ``ehc``
     - Five thermal layers per facet; roof and wall layers with SPARTACUS-Surface
     - Explicit heat conduction, implicitly coupled to the surface energy balance by default
     - Runs in the ``public`` profile; ``EHC`` output group provisional
   * - ``stebbs``
     - STEBBS enabled; SPARTACUS-Surface radiation
     - Building storage from STEBBS; DyOHM on other surfaces
     - Experimental: blocked in the ``public`` profile

.. src: src/supy/data_model/core/physics_families.py::_PHYSICS_NAME_SPECS
.. src: src/supy/data_model/core/model.py::ModelPhysics

In general, ``ohm`` is suited to sites for which locally fitted coefficients exist, ``dyohm`` to sites with known surface materials but no flux observations, and ``ehc`` to studies that require facet temperatures or examine the effect of construction on heat storage.

Prescribed storage heat flux
~~~~~~~~~~~~~~~~~~~~~~~~~~~~

With ``storage_heat: observed``, :math:`\Delta Q_S` is read from the ``qs`` column of the meteorological forcing and no storage processes are calculated.
This method permits the other components of the model to be evaluated against an energy balance in which storage has been estimated independently, for example as a residual.

.. src: src/suews/src/suews_ctrl_driver.f95::SUEWS_cal_Qs

Objective Hysteresis Model
~~~~~~~~~~~~~~~~~~~~~~~~~~

The Objective Hysteresis Model (OHM) represents the hysteresis described above by a linear relation :cite:`G91,GO99,GO02`:

.. math::
   :label: storage-heat-ohm

   \Delta Q_S = a_1 Q^* + a_2 \frac{\partial Q^*}{\partial t} + a_3 .

where :math:`a_1` (dimensionless) expresses the overall dependence of storage on radiation, :math:`a_2` (h) the phase lead and hence the width of the hysteresis loop, and :math:`a_3` (W |m^-2|) an offset, which typically makes nocturnal storage negative.
Coefficients fitted to observations are specified for each land cover in ``ohm_coef`` and are combined by surface fraction :math:`f_i`,

.. math::
   :label: storage-heat-ohm-areal

   a_j = \sum_i f_i \, a_{j,i} , \qquad j = 1, 2, 3 ,

after which :eq:`storage-heat-ohm` is applied once to the grid :math:`Q^*`.
When snow is enabled, the snow-covered part of each surface except buildings and water is excluded from this sum and assigned a separate storage flux.

.. src: src/suews/src/suews_phys_ohm.f95::OHM_coef_cal
.. src: src/suews/src/suews_phys_ohm.f95::OHM_QS_cal

A direct finite difference of :math:`Q^*` would amplify measurement and timestep noise.
:math:`Q^*` and its tendency are therefore smoothed in succession, using exponential weights that depend on the model timestep :math:`\Delta t`:

.. math::
   :label: storage-heat-ohm-tendency

   \bar{Q}^*_n = w_1 \bar{Q}^*_{n-1} + (1 - w_1)\, Q^*_n , \qquad
   \left(\frac{\partial Q^*}{\partial t}\right)_n
     = w_2 \left(\frac{\partial Q^*}{\partial t}\right)_{n-1}
     + (1 - w_2)\, \frac{\bar{Q}^*_n - \bar{Q}^*_{n-1}}{\Delta t} ,

where :math:`w_1 = \exp(-\Delta t/\tau_1)`, :math:`w_2 = \exp(-\Delta t/\tau_2)`, :math:`\tau_1 = 0.5` h (reduced to the elapsed time early in a simulation) and :math:`\tau_2 = 1` h.
The tendency is zero at the first timestep of a simulation.

.. src: src/suews/src/suews_phys_ohm.f95::OHM_dqndt_cal

The inclusion of the anthropogenic heat flux in the driving flux is controlled by ``ohm_inc_qf``, specified in YAML as ``storage_heat: {ohm: {include_qf: false}}`` (see :ref:`ohm_inc_qf <ohm_inc_qf>`).
By default |QF| is excluded, and OHM is driven by :math:`Q^*` alone.
Validation requires this exclusion for ``ohm`` and ``dyohm_building`` and accepts inclusion only for ``dyohm`` and ``stebbs``.
In the latter two methods, however, the flux of each surface is calculated from its own net all-wave radiation, which does not contain |QF|.

.. src: src/suews/src/suews_ctrl_driver.f95::SUEWS_cal_Qs
.. src: src/supy/data_model/validation/catalogue/physics_rules.py::validate_storageheatmethod_dependencies

.. _ohm_smooth_transitions:

OHM smooth coefficient transitions
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Because heat storage differs between seasons and between wet and dry surfaces, four coefficient sets are specified for each land cover: summer-wet (SW), summer-dry (SD), winter-wet (WW) and winter-dry (WD).
The four sets are blended continuously by a summer weight :math:`w_s` and a wetness weight :math:`w_w`, which avoids abrupt changes at the thresholds:

.. math::
   :label: storage-heat-ohm-blend

   c = w_s w_w c_{SW} + w_s (1 - w_w) c_{SD}
       + (1 - w_s) w_w c_{WW} + (1 - w_s)(1 - w_w) c_{WD} ,

where :math:`c` denotes :math:`a_1`, :math:`a_2` or :math:`a_3`.
Each weight is a linear function limited to the interval from 0 to 1:

.. math::
   :label: storage-heat-ohm-weights

   w_s = \frac{\bar{T}_{5d} - T_{sw} + 0.25}{0.5} , \qquad
   w_{surf} = \frac{S}{0.1} , \qquad
   w_{soil} = \frac{\theta - \theta_{wd} + 0.02}{0.04} , \qquad
   w_w = \max(w_{surf}, w_{soil}) .

The summer weight depends on the 5-day running mean air temperature :math:`\bar{T}_{5d}` (degC).
The threshold ``ohm_threshold_summer_winter`` (:math:`T_{sw}`) is the centre of a transition 0.5 degC wide: the winter coefficients apply fully at and below :math:`T_{sw} - 0.25` degC, and the summer coefficients at and above :math:`T_{sw} + 0.25` degC.

The wetness weight is the larger of two components.
The surface component :math:`w_{surf}` increases linearly from 0 to 1 as the surface water store :math:`S` increases from 0 to 0.1 mm.
The soil component :math:`w_{soil}` applies to evergreen trees, deciduous trees, grass and bare soil with a positive soil-store capacity; it depends on the soil-moisture ratio :math:`\theta` and is centred on ``ohm_threshold_wet_dry`` (:math:`\theta_{wd}`), with a transition 0.04 wide.
For paved surfaces and buildings, whose soil store is not used for this weight, only the surface component applies.
A vegetated surface wetted by rain is therefore assigned the wet coefficients even if the underlying soil is dry.

Outside the transition ranges the specified coefficient sets are recovered exactly.
The storage heat flux of snow uses the winter-wet set directly, without blending.

.. src: src/suews/src/suews_phys_ohm.f95::OHM_coef_surface
.. src: src/suews/src/suews_phys_ohm.f95::OHM

.. figure:: /assets/img/ohm_coefficient_transitions.png
   :alt: OHM coefficient transitions: previous abrupt switch compared with the clamped linear blend

   Blending of the OHM coefficient sets.
   Panels (a) to (c) show the summer weight :math:`w_s` and wet weight :math:`w_w` as functions of 5-day mean air temperature, surface water store and soil-moisture ratio.
   The configured thresholds sit at the centres of the shaded transition zones, and clamping recovers the unblended coefficients outside them.
   Panel (d) shows :math:`a_1` on a dry surface varying continuously across the seasonal threshold.
   Generated by ``docs/plot_ohm_transitions.py``.

Dynamic OHM coefficients
~~~~~~~~~~~~~~~~~~~~~~~~

Empirically fitted OHM coefficients are specific to the sites at which they were determined.
Dynamic OHM (DyOHM) instead derives the coefficients daily from the properties of the outermost material layer of a surface and from recent weather, following the parameterisation of :cite:t:`L26`.
Consistent with :eq:`storage-heat-admittance`, :math:`a_1` and :math:`a_2` are functions of the layer thickness :math:`\delta`, the volumetric heat capacity :math:`C`, the conductivity :math:`k` (hence :math:`\mu = \sqrt{Ck}` and :math:`\kappa = k/C`), the daily mean wind speed and the daily mean net all-wave radiation.
Both have a damped-oscillatory dependence on thickness; for :math:`a_1`,

.. math::
   :label: storage-heat-dyohm-a1

   a_1 = S + (y_0 - S)\, e^{-\vartheta \delta} \cos(\varpi \delta) ,

where :math:`y_0 = 0.01` is the thin-layer value and the asymptote :math:`S`, decay rate :math:`\vartheta` and wavenumber :math:`\varpi` are fitted functions of the thermal properties, wind speed and radiation.
The offset :math:`a_3` is derived from :math:`a_1`, the running daily mean net all-wave radiation :math:`\bar{Q}^*` and the change :math:`\Delta T_0` in air temperature between successive daily updates (using the diagnostics of the preceding timestep):

.. math::
   :label: storage-heat-dyohm-a3

   a_3 = a_1 \left( 5.2\, \lambda_c\, \Delta T_0 - \bar{Q}^* \right) .

This relation applies for non-zero :math:`\bar{Q}^*`, because the implementation divides by :math:`\bar{Q}^*` when forming the slope before multiplying by :math:`a_1 \bar{Q}^*`.
If the air temperature does not change from day to day, :math:`a_3 = -a_1 \bar{Q}^*`, and the radiation and offset terms cancel when the instantaneous radiation equals the running mean used to derive the coefficients.
An increase in air temperature shifts the balance towards net heat uptake.

.. src: src/suews/src/suews_phys_dyohm.f95::calculate_a1
.. src: src/suews/src/suews_phys_dyohm.f95::calculate_a2
.. src: src/suews/src/suews_phys_dyohm.f95::calculate_a3

For buildings, :math:`\lambda_c` is the ratio of building surface area to plan area (``properties.lambda_c``), the wind speed is the running daily mean, and :math:`\Delta T_0` is obtained from profile level 10 (``T_half_bldg_C``), which is located at half the effective canopy height under HF08 and at an intermediate profile height above :math:`z_d + z_0` under MOST.
For the other surfaces, :math:`\lambda_c = 1` and :math:`\Delta T_0` is obtained from the near-surface air temperature ``T2``.
Their wind speed is initialised to zero and reset to 0.1 m |s^-1| on the first call, so that this value is effective for all six surfaces.
The flux of each surface is then calculated from :eq:`storage-heat-ohm` with its own :math:`Q^*` and tendency, and the grid value is the sum weighted by surface fraction.

.. src: src/suews/src/suews_phys_ohm.f95::OHM
.. src: src/suews/src/suews_phys_dyohm.f95::OHM_yl_cal

Three methods use this formulation:

- ``storage_heat: dyohm`` applies DyOHM to all land covers, using layer 0 of ``land_cover.bldgs`` for buildings and layer 0 of the respective land cover for the other surfaces;
- ``storage_heat: dyohm_building`` applies DyOHM to buildings and ordinary OHM to the remainder of the grid;
- ``storage_heat: stebbs`` applies DyOHM to the non-building surfaces and obtains building storage from STEBBS (see :ref:`storage_heat_stebbs_handoff`).

The thermal layers of roofs and walls are not used by any DyOHM method.
For the two methods that apply DyOHM to buildings, validation requires the ``thermal_layers`` ``dz``, ``k`` and ``rho_cp`` of ``land_cover.bldgs`` to be non-empty lists of finite numbers, and ``lambda_c`` to be greater than zero.

.. src: src/supy/data_model/validation/catalogue/physics_rules.py::validate_dyohm_storage_inputs

DyOHM initialisation and daily update
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

DyOHM requires daily means, which are not available at the start of a simulation.
Until the running means of wind speed and net all-wave radiation cover a full day, all surfaces treated by DyOHM use their ordinary, blended ``ohm_coef`` values (:ref:`ohm_smooth_transitions`).
All three DyOHM methods therefore require the same land-cover OHM inputs as ``ohm``, except for ``land_cover.bldgs`` under ``stebbs``.

The dynamic coefficients are recalculated at the first timestep of each calendar day (midnight for a midnight-aligned grid), except at the first timestep of a simulation.
The first update occurs at the first midnight after a full day has elapsed: the next midnight for a simulation that starts at midnight, and the second midnight for one that starts part-way through a day.
If no midnight temperature from an earlier day is available, as in a simulation that starts at midnight, :math:`\Delta T_0 = 0` is used for the first update.
A simulation resumed from a checkpoint retains these counters and continues exactly as an uninterrupted simulation.

.. src: src/suews/src/suews_phys_ohm.f95::OHM

The two temperatures from which :math:`\Delta T_0` is calculated are diagnostics whose reference heights depend on the near-surface profile scheme.
With the HF08 roughness-sublayer profile, ``T2`` is diagnosed 2 m above ground.
With MOST, it is diagnosed 2 m above :math:`z_d + z_0` (subject to the forcing-height limit), which over a tall, dense canopy can be considerably more than 2 m above ground and may exceed half the building height.
Because :math:`\Delta T_0` is a day-to-day difference, a constant offset between reference heights largely cancels, but changes in stability from night to night can still introduce a bias.
The definitions and the criteria for scheme selection are given in :ref:`reference heights of the near-surface diagnostics <rsl_diag_heights>` and :ref:`the roughness-sublayer profile section <rsl_mod>`.

Explicit heat conduction
~~~~~~~~~~~~~~~~~~~~~~~~

Explicit Heat Conduction (EHC, ``storage_heat: ehc``) solves :eq:`storage-heat-heat-equation` numerically for columns of five material layers, each with a specified thickness ``dz``, conductivity ``k`` and volumetric heat capacity ``rho_cp``.
Under implicit coupling, and for the explicit plan-area slab, the storage heat flux of a column is the conductive flux through its upper face; for explicit facet columns, and for water, it is the rate of change of the heat content of the column.
In the facet-resolved configuration, the grid value combines the land covers by surface fraction :math:`f_i`, and the building value is itself the plan-area-weighted combination of roof and wall columns:

.. math::
   :label: storage-heat-ehc-sum

   \Delta Q_S = \sum_i f_i \, \Delta Q_{S,i} , \qquad
   f_b \, \Delta Q_{S,b} = \sum_l \left( r_l \, \Delta Q_{S,\mathrm{roof},l} + s_l \, \Delta Q_{S,\mathrm{wall},l} \right)
   + \mathbf{1}_{\mathrm{implicit}} Q_{\mathrm{Indoor,EHC}} ,

where :math:`r_l` and :math:`s_l` are the plan-area weights of the roof and wall of vertical layer :math:`l`, and :math:`Q_{\mathrm{Indoor,EHC}}` is the plan-area heat flux entering the building envelope from indoors (positive into the envelope), which is added under implicit coupling.
The implicit slab used without SPARTACUS-Surface includes this indoor contribution in the same way.
The configuration of the columns depends on the radiation scheme, because only SPARTACUS-Surface provides separate radiation for roofs and walls.

.. src: src/suews/src/suews_phys_ehc.f95::EHC

**Facet-resolved columns** are used with SPARTACUS-Surface radiation (``net_radiation`` set to ``ldown_ss_observed``, ``ldown_ss_cloud`` or ``ldown_ss_air``).
Each vertical layer has a separate roof column and wall column, defined by the roof and wall thermal layers, and each solid non-building land cover has a separate ground column.
The ``land_cover.bldgs`` thermal arrays are not used, because buildings are represented by their roofs and walls.
Water retains its own thermal layers and is integrated with the Crank--Nicolson scheme.
This configuration can distinguish buildings by their construction, for example insulated from uninsulated walls.

**A single plan-area slab** is used with all other net radiation methods (for example NARP).
It aggregates all land covers with a positive fraction and valid thermal layers, including buildings and water.
The layer heat capacities and interface conductances are averages of the ``thermal_layers`` of the land covers, weighted by surface fraction; roof and wall layers are not used.
Like OHM, this configuration represents the area by one bulk column, but storage is determined by conduction instead of fitted coefficients.

.. src: src/suews/src/suews_ctrl_driver.f95::SUEWS_cal_Qs
.. src: src/supy/data_model/validation/catalogue/physics_rules.py::validate_storageheatmethod_dependencies

.. _outputs_ehc:

EHC coupling and heat diagnostics
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The coupling between the upper face of each column and the atmosphere is selected by ``ehc_surface_coupling``.
With ``implicit`` (the default), the linearised surface energy balance is solved together with the layer temperatures as the upper boundary condition of each column.
The backward Euler scheme is used, so that all fluxes are evaluated at the end of the timestep and the heat budget of the column closes exactly.
Water in the facet-resolved configuration is an exception: it retains Crank--Nicolson conduction and a relaxed update of surface temperature.
With ``explicit``, the earlier scheme is used, in which conduction is driven by the current surface temperature, and this temperature is updated by a relaxed fixed-point iteration on the residual sensible heat flux.
The EHC coupling settings have no effect on other storage heat methods.

.. src: src/suews/src/suews_phys_ehc.f95::heatcond1d_seb_implicit
.. src: src/suews/src/suews_phys_ehc.f95::heatcond1d_vstep
.. src: src/suews/src/suews_phys_ehc.f95::heatcond1d_CN
.. src: src/supy/data_model/core/model.py::EHCSurfaceCoupling

Four further ``model.physics`` fields apply only to implicit EHC (see the generated :ref:`ModelPhysics reference <modelphysics>`):

- ``control_ehc_stability`` (default ``off``) retains the ordinary stability iteration; ``relax`` and ``secant`` accelerate late outer iterations, and a solution obtained in this way must then pass an undamped verification iteration.
- ``control_ehc_initial_profile`` (default ``true``) initialises roof and wall layers with a steady conduction profile between the outdoor air temperature of the first timestep and the indoor temperature, linear in cumulative thermal resistance; ``false`` retains the configured temperatures. Saved model states are always preserved, and the slab configuration ignores this field.
- ``resistance_ehc_indoor_roof`` (default 0.10 |m^2| K |W^-1|) and ``resistance_ehc_indoor_wall`` (default 0.13 |m^2| K |W^-1|) are indoor surface resistances in series with the innermost layer; a value of ``0`` removes the resistance.

.. src: src/supy/data_model/core/model.py::ModelPhysics
.. src: src/suews/src/suews_phys_ehc.f95::ehc_init_profile

Implicit coupling also prescribes the deep-ground and indoor boundary conditions of the control volume.
The temperature beneath each ground column is that of the annual wave in a homogeneous half-space, evaluated at the column depth :math:`z`:

.. math::
   :label: storage-heat-ehc-deep

   T_{deep}(z, t) = T_m - A\, e^{-z/d} \cos\!\left(\Omega (t - t_0) - z/d\right) ,
   \qquad d = \sqrt{2\kappa_c/\Omega} , \qquad \Omega = \frac{2\pi}{365.25\ \mathrm{d}} ,

where :math:`T_m` is ``properties.stebbs.temperature_air_annual_mean`` (default 10 degC), :math:`A` is half of ``properties.stebbs.temperature_air_month_mean_diffmax`` (default 10 K), :math:`\kappa_c` is the diffusivity of a uniform slab with the column's total resistance and heat capacity, and :math:`t_0` is 15 January in the northern hemisphere and half a year later in the southern.
The indoor boundary temperature of roofs, walls and the building part of the slab is the STEBBS indoor air temperature where STEBBS is active, and otherwise ``properties.stebbs.temperature_air_indoor_initial``, or 20 degC where that value is zero.
These properties are used even when STEBBS is disabled; the two climatological air-temperature values should therefore be set for the climate of the site.
Explicit coupling uses the configured inner temperatures (``tin``) instead.

.. src: src/suews/src/suews_ctrl_driver.f95::ehc_implicit_boundaries
.. src: src/supy/data_model/core/site.py::StebbsProperties

EHC diagnostics are written to the ``EHC`` output group, whose variables are listed in :doc:`/outputs/variables/ehc`.
The group is provisional, and its contents may change between releases; it is saved by setting ``groups: [SUEWS, EHC]`` and ``include_provisional: true`` in ``model.control.output`` (see :ref:`output-groups`).
Seven plan-area diagnostics in the group describe the boundary exchanges: the rate of change of column heat content, the conductive fluxes at the lower and indoor boundaries, the building energy-use component of |QF| and the component that enters the air directly, and the indoor and deep boundary temperatures.
Under implicit coupling, the heat received by the envelope from indoors is included in :math:`\Delta Q_S`, and only the remainder of |QF| (``QF_Air``, which can be negative) heats the canyon air, so that :eq:`storage-heat-energy-balance` remains closed.

.. src: src/supy/data_model/output/contract.py::OUTPUT_GROUP_SCOPES
.. src: src/supy/data_model/output/ehc_vars.py::EHC_VARIABLES
.. src: src/suews/src/suews_ctrl_driver.f95::ehc_implicit_qf_surface

.. _storage_heat_stebbs_handoff:

Building storage heat from STEBBS
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

STEBBS is the building energy model in SUEWS, which resolves indoor air, the building envelope and building heat use.
With ``storage_heat: stebbs``, the building contribution to :math:`\Delta Q_S` is obtained from STEBBS and weighted by the building fraction, while the other land covers use DyOHM.
Neither the thermal layers nor the OHM inputs of ``land_cover.bldgs`` are used.
Because STEBBS requires separate roof and wall temperatures, validation requires SPARTACUS-Surface net radiation and ``model.physics.stebbs.enabled: true``.
STEBBS is experimental; this method is therefore blocked in the ``public`` validation profile and is available only under ``dev``.
The building physics of STEBBS is outside the scope of this page.

.. src: src/suews/src/suews_ctrl_driver.f95::SUEWS_cal_Qs
.. src: src/supy/data_model/validation/catalogue/physics_rules.py::validate_storageheatmethod_dependencies
.. src: src/supy/data_model/validation/catalogue/rules_core.py::CANONICAL_BLOCKING_TABLE

Method status and limitations
-----------------------------

The suitability of a method for a given study depends on three separate aspects:

- **Physics availability**: ``observed``, ``ohm``, ``dyohm``, ``dyohm_building``, ``ehc`` and ``stebbs`` all have a working implementation.
- **Validation policy**: the default ``public`` profile blocks experimental schemes, in this case ``stebbs`` (and the snow storage branch, which follows the snow setting), whereas the ``dev`` profile reports them as warnings.
- **Output contract**: :math:`\Delta Q_S` belongs to the stable ``SUEWS`` output group, whereas the ``EHC`` diagnostics are provisional.

A method can therefore be available in the ``public`` profile and still produce provisional output, as is the case for ``ehc``.

.. src: src/supy/data_model/validation/catalogue/rules_core.py::STATIC_RULE_CATALOGUE
.. src: src/supy/data_model/output/contract.py::OUTPUT_GROUP_SCOPES

.. note::

   Storage heat methods that are no longer supported, or that cannot be run from a YAML configuration, are rejected at validation with a message naming the alternatives; see :doc:`/inputs/transition_guide` for the conversion of older configurations.

.. src: src/supy/data_model/core/model.py::ModelPhysics
.. src: src/suews/src/suews_ctrl_driver.f95::SUEWS_cal_Qs

The principal scientific limitations of the methods are as follows:

- **OHM**: the coefficients transfer poorly to areas that differ from those in which they were fitted, and the grid-scale relation does not separate the storage of individual surfaces.
- **DyOHM**: only the outermost material layer is considered, so that insulated and solid walls with the same outer layer are not distinguished.
- **EHC**: construction is resolved, but the results depend on realistic layer properties and, under implicit coupling, on the climatological boundary temperatures described above.
