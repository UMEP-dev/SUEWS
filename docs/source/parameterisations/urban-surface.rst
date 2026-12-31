:doc-source: hand-written

The urban surface and energy-water budgets
==========================================

This page defines the framework used by the process descriptions in this chapter.
It specifies the control volume that SUEWS treats as a single unit, the spatial scales at which this volume is representative, the energy and water budgets that apply to it, and the land covers and morphological parameters by which its surface is described.
The treatment follows the urban-climate framework of :cite:t:`oke2017urban`.

Scales of urban climate
-----------------------

Horizontal scales of urban climate
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

:cite:t:`oke2017urban` distinguish three horizontal scales.
At the *microscale*, which extends from individual facets to a single street canyon, conditions vary over metres, for example between the sunlit and shaded sides of a street.
At the *local* or *neighbourhood scale*, approximately :math:`10^2` to :math:`10^4` m, these contrasts are integrated into the characteristic response of an area with a similar mixture of buildings, vegetation and materials.
At the *mesoscale*, tens of kilometres, the city as a whole interacts with the surrounding region and the atmospheric boundary layer.

SUEWS applies to the local scale.
Individual buildings and street canyons are not resolved; the area is represented by the fractions of its surface types and a small number of bulk morphological parameters.
The simulated fluxes are area averages, comparable to those measured by a flux tower above the area.

Vertical layers of the urban atmosphere
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

A corresponding distinction applies in the vertical.
The *urban canopy layer* (UCL) extends from the ground to the mean height of the roughness elements, :math:`z_H`, and is dominated by microscale effects.
The *roughness sublayer* (RSL) above it extends to approximately two to five times :math:`z_H`; within it the flow is influenced by individual roughness elements, and fluxes vary with position.
In the *inertial sublayer* (ISL) above the RSL, turbulence has blended the contributions of many elements, fluxes are nearly constant with height, and Monin-Obukhov similarity theory applies.
The height at which the wakes of individual elements have merged is the *blending height*.

Forcing height
~~~~~~~~~~~~~~

A local-scale model requires meteorological forcing that is representative of the local scale.
Air temperature, humidity and wind speed measured within the canopy represent an individual street, whereas values above the blending height represent the integrated response of the area.
SUEWS therefore requires forcing at a specified height within the inertial sublayer, from which vertical profiles and near-surface diagnostics are derived downwards.
The roughness-sublayer scheme assumes that this height exceeds a blending height calculated from :math:`z_H` and the building spacing.
The definition of the blending height is given in :ref:`rsl_mod`, and guidance on the choice of forcing height in :ref:`met_forcing`.

.. src: src/supy/data_model/core/site.py::SiteProperties.z
.. src: src/suews/src/suews_phys_rslprof.f95::RSL_cal_prms

The urban surface energy balance
--------------------------------

Terms of the energy budget
~~~~~~~~~~~~~~~~~~~~~~~~~~

The energy balance is defined for a control volume that extends from the depth in the ground and building fabric at which diurnal heat exchange is negligible to a height within the inertial sublayer.
Conservation of energy for this volume, per unit plan area, gives :cite:`oke2017urban`

.. math::
   :label: urban-surface-seb

   Q^* + Q_F = Q_H + Q_E + \Delta Q_S + \Delta Q_A

where :math:`Q^*` is the net all-wave radiation, :math:`Q_F` the anthropogenic heat flux, :math:`Q_H` and :math:`Q_E` the turbulent sensible and latent heat fluxes through the top of the volume, :math:`\Delta Q_S` the net storage heat flux, and :math:`\Delta Q_A` the net advective heat flux through the sides.
The storage term represents the change in heat content of the air, buildings, vegetation and ground within the volume.

During the day, a substantial part of :math:`Q^*` typically enters storage in roofs, walls and roads, and the remainder is partitioned between :math:`Q_H` and :math:`Q_E` according to the water available for evaporation.
At night the stored heat is released and can sustain :math:`Q_H` after sunset.

Energy closure as implemented in SUEWS
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

SUEWS is a one-dimensional column model that exchanges energy only through its top and bottom; :math:`\Delta Q_A` is therefore not represented.
:math:`Q^*`, :math:`Q_F`, :math:`\Delta Q_S` and :math:`Q_E` are calculated by separate schemes, and the reported sensible heat flux is the residual of the budget.
When snow is modelled, the residual also includes the heat exchanged by melting, freezing and rain falling on snow:

.. math::
   :label: urban-surface-qh-residual

   Q_H = \left(Q^* + Q_F + Q_{m,r}\right)
         - \left(Q_E + \Delta Q_S + Q_m + Q_{m,f}\right)

where :math:`Q_m` is the snowmelt heat flux (negative when meltwater refreezes), :math:`Q_{m,f}` is the combined snow heat-storage flux and snow-free surface-water freezing flux, and :math:`Q_{m,r}` is the heat released by rain falling on snow.
All three terms are reset to zero at each timestep and remain zero unless the snow scheme is active.

.. src: src/suews/src/suews_ctrl_driver.f95::SUEWS_cal_QH
.. src: src/suews/src/suews_phys_snow.f95::MeltHeat

A second, resistance-based estimate of the sensible heat flux is calculated from the surface-air temperature difference and the aerodynamic resistance, and is available in extended output as ``QHresis``.
It is set to the residual value when the resistance is zero or when the air density or heat capacity is non-positive.
The residual :math:`Q_H` closes the budget by construction and therefore contains the errors of all other terms, whereas the resistance-based flux is a physical estimate that need not close the budget.
The difference between the two is a diagnostic of the internal consistency of a simulation, not of observational error.

The urban surface water balance
-------------------------------

Terms of the water budget
~~~~~~~~~~~~~~~~~~~~~~~~~

The water balance of the same volume, per unit plan area, is :cite:`G86,oke2017urban`

.. math::
   :label: urban-surface-swb

   P + I_e = E + R + \Delta S

where :math:`P` is precipitation, :math:`I_e` is external water use (mainly irrigation), :math:`E` is evapotranspiration, :math:`R` is runoff through drains and the soil, and :math:`\Delta S` is the change in water stored on surfaces and in the soil.

The latent heat flux in :eq:`urban-surface-seb` and the evaporation in :eq:`urban-surface-swb` represent the same exchange and couple the two budgets.
For snow-free evaporation, :math:`Q_E = L_v E`, where :math:`L_v` is the latent heat of vaporisation and :math:`E` is expressed as a mass flux in kg |m^-2| |s^-1|; for snow sublimation, the latent heat of sublimation :math:`L_s` applies.
More complete formulations also include water released by combustion and the net horizontal transport of moisture :cite:`oke2017urban`, neither of which is represented in SUEWS.

Water closure as implemented in SUEWS
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Each land cover has a surface water store, and each land cover except open water also has a soil store.
Precipitation and external water use are applied to each land cover separately.
Surface water evaporates or drains, and the drained water enters the soil store, is transferred to other land covers or becomes runoff.
For all land covers except open water, input above a fixed rate becomes runoff immediately; open water generates runoff when its depth exceeds ``state_limit``.
Transfer between the land covers of a grid follows user-specified distribution fractions.
When snow is not modelled, water is also exchanged laterally between the soil stores.
Total water use is divided into an internal component, consumed indoors, and the external component :math:`I_e` that reaches the surfaces.
The formulation of these processes is described in :doc:`water-balance`.

Equation :eq:`urban-surface-swb` assumes no prescribed net inflow to open water and no change in the snowpack.
SUEWS additionally permits a prescribed flow change for open water, and accounts for snowpack storage separately when snow is active.
In the output, ``TotCh`` is the sum of the changes in surface and soil water over all land covers; it differs from the total change in storage whenever the mass of the snowpack changes.

.. src: src/suews/src/suews_phys_waterdist.f95::cal_water_storage
.. src: src/suews/src/suews_phys_waterdist.f95::ReDistributeWater
.. src: src/suews/src/suews_phys_waterdist.f95::SUEWS_cal_HorizontalSoilWater
.. src: src/suews/src/suews_phys_waterdist.f95::SUEWS_cal_WaterUse
.. src: src/suews/src/suews_phys_waterdist.f95::SUEWS_cal_SoilState

The column is closed laterally at the grid boundary: runoff from one grid does not enter another, including when several grids are simulated together.

.. src: src/suews/src/suews_ctrl_driver.f95::SUEWS_cal_Water

.. note::

   Within the model, water amounts are expressed in mm per model timestep, equivalent to kg |m^-2|.
   Saved output reports water fluxes such as ``Rain``, ``Irr``, ``Evap``, ``RO`` and ``TotCh`` as interval-mean rates, by default in kg |m^-2| |s^-1|.
   See :ref:`units_reference`.

Land-cover classes
------------------

Plan-area fractions
~~~~~~~~~~~~~~~~~~~

The plan area is divided into seven land covers (also termed tiles), each with its own radiative, thermal, aerodynamic and hydrological parameters.
In the configuration file they are the entries of ``sites[].properties.land_cover``, listed here in the order of the internal surface index:

#. ``paved``: roads, pavements and car parks;
#. ``bldgs``: buildings, treated as roofs and walls;
#. ``evetr``: evergreen trees and shrubs;
#. ``dectr``: deciduous trees and shrubs;
#. ``grass``: lawns and other grassed areas;
#. ``bsoil``: bare soil;
#. ``water``: open water such as ponds, lakes and rivers.

.. src: src/suews/src/suews_ctrl_const.f95::module_ctrl_const_allocate
.. src: src/supy/data_model/core/site.py::LandCover

Each land cover is assigned a plan-area fraction ``sfr``, and the seven fractions of a site must sum to one.
The fractions specify the proportion of the area occupied by each land cover, but not its spatial arrangement.
Fluxes are calculated for each land cover and combined as averages weighted by these fractions.

.. src: src/supy/data_model/validation/catalogue/other_rules.py::validate_land_cover_consistency

.. figure:: /assets/img/SUEWS_SurfaceWaterBalance_v2_xxs.jpg
   :alt: The seven SUEWS land covers above a shared soil layer

   The seven land covers and the terms of the surface water balance: precipitation :math:`P`, external water use :math:`I_e`, evaporation :math:`E`, and runoff from the surface and the soil.
   The arrow for runoff between grids denotes a pathway that is not active in the current model.

Soil stores
~~~~~~~~~~~

Each land cover except open water has a soil store with a specified depth and capacity.
The soil store sustains evaporation from vegetated surfaces for days after rainfall.
Its availability accounts for much of the hydrological contrast between vegetated and sealed surfaces, because water that does not reach a soil store either evaporates within a short period or becomes runoff.
For open water, the surface store fulfils this role.

.. src: src/suews/src/suews_phys_waterdist.f95::SUEWS_cal_SoilState

Snow cover
~~~~~~~~~~

When snow is modelled, a snowpack can develop on the six land covers other than open water and may cover each of them partially, so that each is divided into a snow-covered and a snow-free fraction.
Open water has no partial snow cover: its snow fraction is either zero or one.
It follows a separate freezing pathway when the surface temperature is below zero and liquid water is available, with the amount of freezing calculated from air temperature.
Snow is activated by ``snow_use: enabled``; the scheme is regarded as experimental and is rejected by the default validation mode.

.. src: src/suews/src/suews_phys_snow.f95::MeltHeat
.. src: src/supy/data_model/validation/engine.py::check_public_mode_restrictions

Plan area and three-dimensional facet area
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The fractions defined above refer to plan area, whereas the surfaces that absorb radiation and store heat are three-dimensional, and the total wall area of buildings can exceed their roof area.
Some schemes use plan-area fractions only; others resolve roofs and walls in vertical layers whose facet areas differ from the plan area.
The treatment in each scheme is described in :doc:`radiation` and :doc:`storage-heat`, and the vertical layers are defined in :ref:`layer_conventions`.

Urban morphology parameters
---------------------------

In addition to the plan-area fractions, the three-dimensional form of an area is described by the following bulk parameters :cite:`GO99UrbanForm`:

- the plan-area fraction of buildings, :math:`\lambda_p`, equal to the ``sfr`` of ``bldgs``;
- the frontal-area index :math:`\lambda_f`, defined as the windward area of the elements per unit plan area and specified for buildings (``faibldg``), evergreen trees (``fai_evergreen_tree``) and deciduous trees (``fai_deciduous_tree``);
- the mean heights of buildings (``bldgh``), evergreen trees (``height_evergreen_tree``) and deciduous trees (``height_deciduous_tree``);
- the porosity of tree crowns, which reduces their effective area weight: the porosity of deciduous trees varies seasonally between ``porosity_min_deciduous`` and ``porosity_max_deciduous``, that of evergreen trees is fixed at 0.32, and that of buildings is zero;
- the number of buildings and the grid area, from which the roughness-sublayer scheme derives a mean building spacing.

The porosity-weighted plan-area index of buildings and trees is :math:`\mathrm{PAI} = \sum_i f_i (1 - p_i)`, and the corresponding mean element height, for positive :math:`\mathrm{PAI}`, is :math:`z_H = \sum_i f_i (1 - p_i) h_i / \mathrm{PAI}`, where :math:`f_i`, :math:`p_i` and :math:`h_i` are the plan-area fraction, porosity and mean height of element type :math:`i`.
These quantities determine the roughness length :math:`z_0`, the zero-plane displacement height :math:`z_d`, the blending height and the in-canopy profiles.
The methods for deriving :math:`z_0` and :math:`z_d`, and the choice between prescribed and derived frontal-area indices, are described in :doc:`surface-layer-profiles`.

.. src: src/suews/src/suews_phys_resist.f95::SUEWS_cal_RoughnessParameters
.. src: src/suews/src/suews_phys_dailystate.f95::update_Veg
.. src: src/suews/src/suews_phys_rslprof.f95::RSL_cal_prms

Sign conventions for the budget terms
-------------------------------------

.. list-table:: Sign conventions for energy and water budget terms
   :header-rows: 1
   :widths: 24 22 54

   * - Term
     - Unit
     - Positive when
   * - :math:`Q^*`
     - W |m^-2|
     - the surface gains radiant energy (downward)
   * - :math:`Q_F`
     - W |m^-2|
     - human activity releases heat into the column
   * - :math:`Q_H`, :math:`Q_E`
     - W |m^-2|
     - heat leaves the surface (upward)
   * - :math:`\Delta Q_S`
     - W |m^-2|
     - heat enters storage
   * - :math:`Q_m`
     - W |m^-2|
     - heat is consumed in melting snow (negative on refreezing)
   * - :math:`P`, :math:`I_e`
     - mm per timestep
     - water is added to the column
   * - :math:`E`, :math:`R`
     - mm per timestep
     - water leaves the column
   * - :math:`\Delta S`
     - mm per timestep
     - water held on surfaces and in the soil increases

.. src: src/supy/data_model/output/suews_vars.py::SUEWS_VARIABLES

Structure of the chapter
------------------------

The remaining pages describe the individual terms of :eq:`urban-surface-seb` and :eq:`urban-surface-swb`:

- :doc:`radiation`: the net all-wave radiation :math:`Q^*`, derived from incoming radiation and surface properties;
- :doc:`anthropogenic-emissions`: the anthropogenic heat flux :math:`Q_F`, estimated from human activity;
- :doc:`storage-heat`: the net storage heat flux :math:`\Delta Q_S`;
- :doc:`turbulent-fluxes`: the latent heat flux :math:`Q_E`, and the sensible heat flux :math:`Q_H` that closes the energy balance;
- :doc:`water-balance`: the surface and soil water stores, and runoff;
- :doc:`snow`: the snowpack and its energy terms;
- :doc:`surface-layer-profiles`: aerodynamic parameters and near-surface profiles derived from the morphology parameters;
- :doc:`mean-radiant-temperature`: the radiation field in relation to human thermal exposure;
- :doc:`model-integration`: the sequence of these schemes within each timestep.
