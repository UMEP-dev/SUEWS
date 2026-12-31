:doc-source: hand-written

Storage heat flux
=================

Walk through a mid-latitude neighbourhood on a clear summer day: asphalt streets and paved forecourts, brick terraces (some recently insulated, some not), a row of plane trees, a park lawn over clay soil, and a canal along one edge.
By mid-morning much of the sunshine absorbed by this mixture is not warming the air at all.
It is soaking into the fabric: into the road base, the masonry walls, the roofs and the soil.
After sunset the same heat flows back out, keeping the streets warm long after the surrounding countryside has cooled.
That two-way exchange is the storage heat flux, :math:`\Delta Q_S`, and in dense cities it can rival the turbulent fluxes in size :cite:`GO99,oke2017urban`.

This page explains first why urban heat storage behaves as it does, and then how SUEWS represents it.
The physical principles hold whatever method is selected; the second half maps them on to the options of ``model.physics.storage_heat``.

Why cities store so much heat
-----------------------------

Within the neighbourhood energy balance,

.. math::
   :label: storage-heat-energy-balance

   Q^* + Q_F = Q_H + Q_E + \Delta Q_S ,

:math:`\Delta Q_S` is the net rate at which heat accumulates in everything below and within the canopy: buildings, roads, vegetation, soil and water.
Advection of heat across the sides of the neighbourhood is neglected here, as it is throughout SUEWS.
Three properties of cities make this term large.
Urban materials such as concrete, brick, stone and asphalt are dense and conduct heat well, so heat penetrates them readily.
Buildings multiply the area in contact with the air: walls and roofs can offer several square metres of active surface for every square metre of ground.
And street canyons trap radiation, so walls and roads keep absorbing energy that would escape from an open field :cite:`oke2017urban`.

Conduction into the urban fabric
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Inside a solid, heat moves by conduction down the temperature gradient.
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
Conductivity sets how quickly heat is passed on; heat capacity sets how much the material warms for each joule it receives.
The storage heat flux of a facet is the conductive flux through its outer face, :math:`G` at :math:`z = 0`; it equals the rate of change of the facet's heat content only when no heat leaves through the inner face.

Thermal admittance of urban materials
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Suppose the surface temperature of a thick, uniform slab oscillates through the day with amplitude :math:`A_T` and angular frequency :math:`\omega`.
The solution of :eq:`storage-heat-heat-equation` is a temperature wave that decays with depth over the damping depth :math:`d`, while the flux at the surface has amplitude :math:`G_0`:

.. math::
   :label: storage-heat-admittance

   d = \sqrt{2\kappa / \omega} , \qquad
   G_0 = \mu \sqrt{\omega}\, A_T , \qquad
   \mu = \sqrt{k \rho c_p} .

The thermal admittance :math:`\mu` (:math:`\mathrm{J\,m^{-2}\,s^{-1/2}\,K^{-1}}`) is the single material property that decides how much heat a surface takes up for a given swing in its temperature :cite:`oke2017urban`.
In our neighbourhood, the asphalt and the solid masonry have high admittance: they absorb large fluxes while their surfaces warm only moderately.
Dry, loose soil and the insulated loft of a refurbished house have low admittance: their surfaces heat up quickly but little energy goes below.
For a diurnal cycle, :math:`d` is of order ten centimetres in most building materials, which is why the outermost few centimetres of each facet carry most of the daily storage.

Phase lag and hysteresis of storage heat
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The same solution shows that the surface flux leads the surface temperature by one eighth of a cycle, about three hours for a daily wave :cite:`oke2017urban`.
Storage heat therefore responds to the rate at which the surface is being heated, not only to how strongly.
Plotted against net all-wave radiation :math:`Q^*`, observed :math:`\Delta Q_S` traces a loop: for the same :math:`Q^*`, storage uptake is larger in the morning, while radiation is rising, than in the afternoon, while it falls, and the daily peak of :math:`\Delta Q_S` comes before that of :math:`Q^*` :cite:`G91,GO99`.
This hysteresis is the signature that every SUEWS storage method has to reproduce.

The urban storage control volume
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Local-scale :math:`\Delta Q_S` is defined for a box that stretches from the top of the roughness elements down to a depth where the daily heat wave has died out.
In a city that box wraps more than outdoor surfaces.
Its lower face lies in the ground, where an annual temperature wave persists long after the daily one has vanished.
Inside it sit heated or cooled rooms, so building envelopes exchange heat with indoor air as well as with the street.
A bulk scheme must either parameterise all of this at once or resolve the facets and prescribe the indoor and deep-ground boundaries explicitly.
The methods below sit at different points along that spectrum.

How SUEWS represents storage heat
---------------------------------

SUEWS selects the storage method with ``model.physics.storage_heat`` (see the generated :ref:`storage_heat <storage_heat>` reference).
The empirical route treats the neighbourhood as one hysteretic black box; the dynamic route keeps that form but derives its coefficients from material properties and weather; the conduction route solves the heat equation through each facet.
The material-layer and vertical-layer inputs these methods read are described in :ref:`layer_conventions`.

Choosing a storage heat method
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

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

As a rule of thumb, ``ohm`` suits sites where locally fitted coefficients exist; ``dyohm`` suits sites with known surface materials but no flux observations; ``ehc`` suits studies that need facet temperatures or that ask how construction changes storage.

Observed storage heat from forcing
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

With ``storage_heat: observed``, SUEWS reads :math:`\Delta Q_S` from the ``qs`` column of the meteorological forcing and computes no storage physics.
This is useful for evaluating the rest of the model against an energy balance in which storage has been estimated independently, for example as a residual.

.. src: src/suews/src/suews_ctrl_driver.f95::SUEWS_cal_Qs

The Objective Hysteresis Model
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The Objective Hysteresis Model (OHM) captures the loop described above with one linear relation :cite:`G91,GO99,GO02`:

.. math::
   :label: storage-heat-ohm

   \Delta Q_S = a_1 Q^* + a_2 \frac{\partial Q^*}{\partial t} + a_3 .

Here :math:`a_1` (dimensionless) measures how strongly storage follows radiation, :math:`a_2` (h) sets the phase lead and so the width of the loop, and :math:`a_3` (W |m^-2|) shifts the whole curve, typically making night-time storage negative.
Each land cover carries its own coefficients in ``ohm_coef``, fitted to observations; SUEWS combines them by surface fraction :math:`f_i`,

.. math::
   :label: storage-heat-ohm-areal

   a_j = \sum_i f_i \, a_{j,i} , \qquad j = 1, 2, 3 ,

and applies :eq:`storage-heat-ohm` once to the grid :math:`Q^*`.
When snow is enabled, the snow-covered part of each surface except buildings and water is removed from this sum and given its own storage flux.

.. src: src/suews/src/suews_phys_ohm.f95::OHM_coef_cal
.. src: src/suews/src/suews_phys_ohm.f95::OHM_QS_cal

The rate of change of :math:`Q^*` is not taken as a raw difference, which would amplify sensor and timestep noise.
SUEWS first smooths :math:`Q^*` and then smooths its tendency, using exponential weights over the model timestep :math:`\Delta t`:

.. math::
   :label: storage-heat-ohm-tendency

   \bar{Q}^*_n = w_1 \bar{Q}^*_{n-1} + (1 - w_1)\, Q^*_n , \qquad
   \left(\frac{\partial Q^*}{\partial t}\right)_n
     = w_2 \left(\frac{\partial Q^*}{\partial t}\right)_{n-1}
     + (1 - w_2)\, \frac{\bar{Q}^*_n - \bar{Q}^*_{n-1}}{\Delta t} ,

with :math:`w_1 = \exp(-\Delta t/\tau_1)`, :math:`w_2 = \exp(-\Delta t/\tau_2)`, :math:`\tau_1 = 0.5` h (shortened to the elapsed time early in a run) and :math:`\tau_2 = 1` h.
The tendency is zero on the first timestep of a run.

.. src: src/suews/src/suews_phys_ohm.f95::OHM_dqndt_cal

Whether anthropogenic heat joins the driving flux is set by ``ohm_inc_qf``, written in YAML as ``storage_heat: {ohm: {include_qf: false}}`` (see :ref:`ohm_inc_qf <ohm_inc_qf>`).
The default excludes |QF|, so OHM is driven by :math:`Q^*` alone.
Validation requires the exclusion for ``ohm`` and ``dyohm_building`` and accepts inclusion only with ``dyohm`` and ``stebbs``.
In those two methods, however, each surface's flux is computed from that surface's own net all-wave radiation, which does not contain |QF|.

.. src: src/suews/src/suews_ctrl_driver.f95::SUEWS_cal_Qs
.. src: src/supy/data_model/validation/catalogue/physics_rules.py::validate_storageheatmethod_dependencies

.. _ohm_smooth_transitions:

OHM smooth coefficient transitions
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Storage behaves differently in summer and winter, and on wet and dry surfaces, so each land cover holds four coefficient sets: summer-wet (SW), summer-dry (SD), winter-wet (WW) and winter-dry (WD).
Rather than switching abruptly at thresholds, SUEWS computes a summer weight :math:`w_s` and a wet weight :math:`w_w` and blends the four sets continuously:

.. math::
   :label: storage-heat-ohm-blend

   c = w_s w_w c_{SW} + w_s (1 - w_w) c_{SD}
       + (1 - w_s) w_w c_{WW} + (1 - w_s)(1 - w_w) c_{WD} ,

where :math:`c` stands for :math:`a_1`, :math:`a_2` or :math:`a_3`.
Each weight is a linear ramp clamped to the interval from 0 to 1:

.. math::
   :label: storage-heat-ohm-weights

   w_s = \frac{\bar{T}_{5d} - T_{sw} + 0.25}{0.5} , \qquad
   w_{surf} = \frac{S}{0.1} , \qquad
   w_{soil} = \frac{\theta - \theta_{wd} + 0.02}{0.04} , \qquad
   w_w = \max(w_{surf}, w_{soil}) .

The summer weight uses the 5-day running mean air temperature :math:`\bar{T}_{5d}` (degC); the threshold ``ohm_threshold_summer_winter`` (:math:`T_{sw}`) sits at the centre of a 0.5 degC-wide transition, with full winter weight at and below :math:`T_{sw} - 0.25` degC and full summer weight at and above :math:`T_{sw} + 0.25` degC.
The surface-wetness weight rises linearly from zero at a surface water store :math:`S` of 0 mm to one at 0.1 mm; for paved and building surfaces, whose soil store is not used for this weight, it is the only wet/dry route.
For evergreen trees, deciduous trees, grass and bare soil with positive soil-store capacity, the soil-moisture ratio :math:`\theta` adds a second wet weight centred on ``ohm_threshold_wet_dry`` (:math:`\theta_{wd}`) over a 0.04-wide transition.
Taking the larger of the two means that a lawn wetted by an evening shower keeps its wet coefficients even when the clay beneath is dry.
Snow storage heat uses the winter-wet set directly, without blending.
Outside the narrow transition zones the configured coefficient sets are recovered exactly.

.. src: src/suews/src/suews_phys_ohm.f95::OHM_coef_surface
.. src: src/suews/src/suews_phys_ohm.f95::OHM

.. figure:: /assets/img/ohm_coefficient_transitions.png
   :alt: OHM coefficient transitions: previous abrupt switch compared with the clamped linear blend

   Blending of the OHM coefficient sets.
   Panels (a) to (c) show the summer weight :math:`w_s` and wet weight :math:`w_w` as functions of 5-day mean air temperature, surface water store and soil-moisture ratio.
   The configured thresholds sit at the centres of the shaded transition zones, and clamping recovers the unblended coefficients outside them.
   Panel (d) shows :math:`a_1` on a dry surface varying continuously across the seasonal threshold.
   Generated by ``docs/plot_ohm_transitions.py``.

Dynamic OHM coefficients from material properties
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Fitted OHM coefficients describe the site where they were measured.
Dynamic OHM (DyOHM) instead derives them each day from the outermost material layer of a surface and the recent weather, following the parameterisation of :cite:t:`L26`.
The admittance argument of :eq:`storage-heat-admittance` is built in: :math:`a_1` and :math:`a_2` are functions of the layer thickness :math:`\delta`, volumetric heat capacity :math:`C`, conductivity :math:`k` (hence :math:`\mu = \sqrt{Ck}` and :math:`\kappa = k/C`), daily mean wind speed and daily mean net all-wave radiation.
Both take a damped-oscillatory form in thickness; for :math:`a_1`,

.. math::
   :label: storage-heat-dyohm-a1

   a_1 = S + (y_0 - S)\, e^{-\vartheta \delta} \cos(\varpi \delta) ,

where :math:`y_0 = 0.01` is the thin-layer value and the asymptote :math:`S`, decay rate :math:`\vartheta` and wavenumber :math:`\varpi` are fitted functions of the thermal properties, wind speed and radiation.
The offset then follows from :math:`a_1`, the running daily mean net all-wave radiation :math:`\bar{Q}^*` and the change :math:`\Delta T_0` in air temperature between successive daily updates (using the preceding timestep's diagnostics):

.. math::
   :label: storage-heat-dyohm-a3

   a_3 = a_1 \left( 5.2\, \lambda_c\, \Delta T_0 - \bar{Q}^* \right) .

This applies for non-zero :math:`\bar{Q}^*`; the implementation divides by :math:`\bar{Q}^*` when forming the slope before multiplying by :math:`a_1 \bar{Q}^*`.
With no day-to-day warming, :math:`a_3 = -a_1 \bar{Q}^*`, so the radiation and offset terms cancel when instantaneous radiation equals the running mean used to derive the coefficients.
A warming spell tips the balance towards net uptake.

.. src: src/suews/src/suews_phys_dyohm.f95::calculate_a1
.. src: src/suews/src/suews_phys_dyohm.f95::calculate_a2
.. src: src/suews/src/suews_phys_dyohm.f95::calculate_a3

For buildings, :math:`\lambda_c` is the building surface to plan area ratio (``properties.lambda_c``), the wind is the running daily mean, and :math:`\Delta T_0` uses profile level 10 (``T_half_bldg_C``), which sits at half the effective canopy height under HF08 and at an intermediate profile height above :math:`z_d + z_0` under MOST.
For the other surfaces, :math:`\lambda_c = 1`, the non-building wind speed is initialised to zero and reset to 0.1 m |s^-1| on the first call (giving all six surfaces that effective wind speed), and :math:`\Delta T_0` uses the near-surface air temperature ``T2``.
Each surface then gets its own flux from :eq:`storage-heat-ohm` with its own :math:`Q^*` and tendency, and the grid value is the fraction-weighted sum.

.. src: src/suews/src/suews_phys_ohm.f95::OHM
.. src: src/suews/src/suews_phys_dyohm.f95::OHM_yl_cal

Three named methods share this machinery.
``storage_heat: dyohm`` applies DyOHM to every land cover, buildings using layer 0 of ``land_cover.bldgs`` and every other surface its own layer 0.
``storage_heat: dyohm_building`` applies DyOHM to buildings only and keeps ordinary OHM for the rest of the grid.
``storage_heat: stebbs`` applies DyOHM to the non-building surfaces and hands building storage to STEBBS (see :ref:`storage_heat_stebbs_handoff`).
Roof and wall thermal layers are not read by any DyOHM method.
For the two methods that treat buildings with DyOHM, validation requires the ``thermal_layers`` ``dz``, ``k`` and ``rho_cp`` of ``land_cover.bldgs`` to be non-empty lists of finite numbers, and a ``lambda_c`` above zero.

.. src: src/supy/data_model/validation/catalogue/physics_rules.py::validate_dyohm_storage_inputs

DyOHM cold start and daily update
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

DyOHM needs daily means, so a freshly started run has nothing to work with.
Until the running means of wind speed and net all-wave radiation cover a full day, every surface DyOHM covers uses its ordinary, blended ``ohm_coef`` values (:ref:`ohm_smooth_transitions`).
All three DyOHM methods therefore read the same land-cover OHM inputs as ``ohm``, except ``land_cover.bldgs`` under ``stebbs``.

The dynamic coefficients are recomputed at the first timestep of each calendar day, midnight on a midnight-aligned grid, but never on the first timestep of a run.
The first update falls at the first midnight once a full day has elapsed: the next midnight for a run that starts at midnight, the second for a run that starts part-way through a day.
If no midnight temperature from an earlier day is available, as in a run that starts at midnight, that first update takes :math:`\Delta T_0 = 0`.
A run resumed from a checkpoint carries these counters and continues exactly as an uninterrupted run would.

.. src: src/suews/src/suews_phys_ohm.f95::OHM

The two temperatures in :math:`\Delta T_0` are diagnostics whose reference heights depend on the near-surface profile scheme.
With the HF08 roughness-sublayer profile, ``T2`` is diagnosed 2 m above ground; with MOST, it is diagnosed 2 m above :math:`z_d + z_0` (subject to the forcing-height limit), so over a tall, dense canopy it can lie well above 2 m above ground and even above half the building height.
Because :math:`\Delta T_0` is a day-to-day difference, a persistent offset between reference heights largely cancels, but night-to-night changes in stability can still bias it.
See :ref:`reference heights of the near-surface diagnostics <rsl_diag_heights>` and :ref:`the roughness-sublayer profile section <rsl_mod>` for the definitions and the scheme-selection criteria.

EHC facet and slab conduction routes
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Explicit Heat Conduction (EHC, ``storage_heat: ehc``) abandons the hysteresis shortcut and solves :eq:`storage-heat-heat-equation` numerically through five material layers per column, each with its own thickness ``dz``, conductivity ``k`` and volumetric heat capacity ``rho_cp``.
Under implicit coupling, and for the explicit plan-area slab, the storage flux of a column is the conductive flux through its top face; for explicit facet columns, and for water, it is the rate of change of the column's heat content.
On the facet route the grid value combines land covers by surface fraction :math:`f_i`, the building tile being itself the plan-area-weighted combination of its roof and wall columns:

.. math::
   :label: storage-heat-ehc-sum

   \Delta Q_S = \sum_i f_i \, \Delta Q_{S,i} , \qquad
   f_b \, \Delta Q_{S,b} = \sum_l \left( r_l \, \Delta Q_{S,\mathrm{roof},l} + s_l \, \Delta Q_{S,\mathrm{wall},l} \right)
   + \mathbf{1}_{\mathrm{implicit}} Q_{\mathrm{Indoor,EHC}} ,

where :math:`r_l` and :math:`s_l` are the plan-area weights of the roof and wall of vertical layer :math:`l`, and :math:`Q_{\mathrm{Indoor,EHC}}` is the plan-area heat flux entering the building envelope from indoors (positive into the envelope), added under implicit coupling.
The implicit shared slab on the non-SPARTACUS route includes this indoor contribution in the same way.
Which columns exist depends on the radiation scheme, because only SPARTACUS-Surface supplies radiation to separate roofs and walls.

.. src: src/suews/src/suews_phys_ehc.f95::EHC

**With SPARTACUS-Surface radiation** (``net_radiation`` set to ``ldown_ss_observed``, ``ldown_ss_cloud`` or ``ldown_ss_air``), EHC is facet-resolved.
Every configured vertical layer has its own roof column and wall column, built from the roof and wall thermal layers; each solid non-building land cover has its own ground column.
The ``land_cover.bldgs`` thermal arrays are not used, because the building is represented by its roofs and walls.
Water keeps its own thermal layers and is integrated with the Crank--Nicolson scheme.
In our neighbourhood this is the route that distinguishes the insulated terrace from its solid-brick neighbour.

**With any other net radiation** (for example NARP), EHC lumps all land covers with a positive fraction and valid thermal layers, buildings and water included, into one plan-area slab.
Its layer heat capacities and interface conductances are the fraction-weighted aggregates of each land cover's ``thermal_layers``; roof and wall layers are not used.
This route behaves as a physically based counterpart to OHM: one bulk column, but with storage that follows from conduction rather than from fitted coefficients.

.. src: src/suews/src/suews_ctrl_driver.f95::SUEWS_cal_Qs
.. src: src/supy/data_model/validation/catalogue/physics_rules.py::validate_storageheatmethod_dependencies

.. _outputs_ehc:

EHC coupling and heat diagnostics
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

How the top of each column meets the atmosphere matters as much as the conduction itself.
By default (``ehc_surface_coupling: implicit``) SUEWS solves the linearised surface energy balance together with the layer temperatures as the top boundary of each column, stepping with backward Euler so that every flux is evaluated at the end of the step and the column budget closes exactly.
Water on the facet route is the exception: it retains Crank--Nicolson conduction and a relaxed surface-temperature update.
Setting ``ehc_surface_coupling: explicit`` restores the legacy scheme, in which conduction is driven by the current surface temperature and a relaxed fixed-point iteration on the residual sensible heat flux updates it.
Other storage methods ignore the EHC coupling selectors.

.. src: src/suews/src/suews_phys_ehc.f95::heatcond1d_seb_implicit
.. src: src/suews/src/suews_phys_ehc.f95::heatcond1d_vstep
.. src: src/suews/src/suews_phys_ehc.f95::heatcond1d_CN
.. src: src/supy/data_model/core/model.py::EHCSurfaceCoupling

Four further ``model.physics`` fields apply only to implicit EHC (see the generated :ref:`ModelPhysics reference <modelphysics>`):

- ``control_ehc_stability`` (default ``off``) keeps the ordinary stability iteration; ``relax`` and ``secant`` accelerate late outer passes, and a repaired solution must then pass an undamped verification pass.
- ``control_ehc_initial_profile`` (default ``true``) starts roof and wall layers on a steady conduction profile between the first-step outdoor air temperature and the indoor temperature, linear in cumulative thermal resistance; set ``false`` to keep configured temperatures. Saved model states are always preserved, and the shared slab ignores this field.
- ``resistance_ehc_indoor_roof`` (default 0.10 |m^2| K |W^-1|) and ``resistance_ehc_indoor_wall`` (default 0.13 |m^2| K |W^-1|) are indoor surface resistances added in series with the innermost layer; ``0`` recovers a bare indoor boundary.

.. src: src/supy/data_model/core/model.py::ModelPhysics
.. src: src/suews/src/suews_phys_ehc.f95::ehc_init_profile

Implicit coupling also closes the control volume of the earlier section.
Beneath each ground column it prescribes the annual temperature wave of a homogeneous half-space, evaluated at the column depth :math:`z`:

.. math::
   :label: storage-heat-ehc-deep

   T_{deep}(z, t) = T_m - A\, e^{-z/d} \cos\!\left(\Omega (t - t_0) - z/d\right) ,
   \qquad d = \sqrt{2\kappa_c/\Omega} , \qquad \Omega = \frac{2\pi}{365.25\ \mathrm{d}} ,

where :math:`T_m` is ``properties.stebbs.temperature_air_annual_mean`` (default 10 degC), :math:`A` is half of ``properties.stebbs.temperature_air_month_mean_diffmax`` (default 10 K), :math:`\kappa_c` is the diffusivity of a uniform slab with the column's total resistance and heat capacity, and :math:`t_0` is 15 January in the northern hemisphere and half a year later in the southern.
The indoor boundary of roofs, walls and the building part of the slab is the STEBBS indoor air temperature where STEBBS runs, and otherwise ``properties.stebbs.temperature_air_indoor_initial``, or 20 degC where that is zero.
These properties are read even when STEBBS is disabled; site users should set the two air-temperature climatology values for their climate.
Explicit coupling uses the configured inner temperatures (``tin``) instead.

.. src: src/suews/src/suews_ctrl_driver.f95::ehc_implicit_boundaries
.. src: src/supy/data_model/core/site.py::StebbsProperties

EHC writes its own diagnostics to the ``EHC`` output group, whose variables are listed in :doc:`/outputs/variables/ehc`.
The group is provisional, so its contents may still change between releases; save it with ``groups: [SUEWS, EHC]`` and ``include_provisional: true`` in ``model.control.output`` (see :ref:`output-groups`).
Seven plan-area heat diagnostics in the group make the boundary exchanges visible: the rate of change of column heat content, the conductive fluxes at the lower and indoor boundaries, the building energy-use part of |QF| and the part that enters the air directly, and the indoor and deep boundary temperatures.
Under implicit coupling the heat the envelope receives from indoors is counted in :math:`\Delta Q_S`, and only the remainder of |QF| (``QF_Air``, which can be negative) heats the canyon air, so that :eq:`storage-heat-energy-balance` stays closed.

.. src: src/supy/data_model/output/contract.py::OUTPUT_GROUP_SCOPES
.. src: src/supy/data_model/output/ehc_vars.py::EHC_VARIABLES
.. src: src/suews/src/suews_ctrl_driver.f95::ehc_implicit_qf_surface

.. _storage_heat_stebbs_handoff:

Building storage heat from STEBBS
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

STEBBS is the building energy model in SUEWS, which resolves indoor air, envelope and building heat use.
With ``storage_heat: stebbs`` the building share of :math:`\Delta Q_S` comes from STEBBS, weighted by the building fraction, while the other land covers use DyOHM.
The building thermal layers of ``land_cover.bldgs`` are not read, and neither are its OHM inputs.
Because STEBBS needs separate roof and wall temperatures, validation requires SPARTACUS-Surface net radiation and ``model.physics.stebbs.enabled: true``.
STEBBS is an experimental scheme, so this method is blocked in the ``public`` validation profile and runs only under ``dev``.
The building physics behind it will be described on a dedicated STEBBS page.

.. src: src/suews/src/suews_ctrl_driver.f95::SUEWS_cal_Qs
.. src: src/supy/data_model/validation/catalogue/physics_rules.py::validate_storageheatmethod_dependencies
.. src: src/supy/data_model/validation/catalogue/rules_core.py::CANONICAL_BLOCKING_TABLE

Storage heat method status and limits
-------------------------------------

Three separate questions decide whether a method is ready for a given study, and they should not be confused.
The first is physics availability: ``observed``, ``ohm``, ``dyohm``, ``dyohm_building``, ``ehc`` and ``stebbs`` all have a working kernel.
The second is validation policy: the default ``public`` profile blocks experimental schemes, which here means ``stebbs`` (and the snow storage branch, which follows the snow switch), while the ``dev`` profile reports them as warnings.
The third is the output contract: :math:`\Delta Q_S` itself sits in the stable ``SUEWS`` output group, whereas the ``EHC`` diagnostics are provisional.
A method can therefore be fully runnable in ``public`` and still write provisional output, as ``ehc`` does.

.. src: src/supy/data_model/validation/catalogue/rules_core.py::STATIC_RULE_CATALOGUE
.. src: src/supy/data_model/output/contract.py::OUTPUT_GROUP_SCOPES

.. note::

   Storage heat methods that SUEWS no longer offers, or that cannot run from a YAML configuration, are refused at validation with a message naming the methods to use instead; see :doc:`/inputs/transition_guide` for converting older configurations.

.. src: src/supy/data_model/core/model.py::ModelPhysics
.. src: src/suews/src/suews_ctrl_driver.f95::SUEWS_cal_Qs

Each method also carries limits of its own.
OHM coefficients transfer poorly to neighbourhoods unlike those where they were fitted, and the grid relation cannot separate the storage of one surface from another.
DyOHM sees only the outermost material layer, so it cannot tell an insulated wall from a solid one behind the same facing brick.
EHC resolves construction but depends on realistic layer properties and, under implicit coupling, on the climatological boundary temperatures above.
