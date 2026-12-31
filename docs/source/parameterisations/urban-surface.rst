:doc-source: hand-written

The urban surface and energy-water budgets
==========================================

Every process page in this chapter answers one of two questions: where does
the energy that reaches an urban surface go, and where does the water go?
This page sets up the frame in which both are asked. It defines the column of
air and ground that SUEWS treats as a single unit, the scales at which that
column is meaningful, the energy and water budgets that must close inside it,
and the land-cover tiles into which its surface is divided. The treatment
follows the urban-climate framework of :cite:t:`oke2017urban`.

A reference urban neighbourhood
-------------------------------

To keep the argument concrete, the chapter returns repeatedly to one
neighbourhood. Picture a square kilometre of a mid-latitude city: paved roads
and pavements, two- to four-storey buildings with pitched and flat roofs,
street trees and a small park with evergreen conifers and deciduous broadleaf
trees, irrigated lawns, a patch of bare soil awaiting development, and a small
ornamental pond. On a clear summer afternoon the roofs and roads are hot, the
lawns evaporate water supplied partly by sprinklers, and warm, moist air rises
past the roof tops. On a winter night the same neighbourhood loses heat by
longwave radiation, gains it from space heating and traffic, and may carry a
thin snow cover on its lawns and roofs.

Nothing here is exotic: the neighbourhood already holds every ingredient SUEWS
must represent, from contrasting surfaces and trapped radiation to the heat and
water people add and the stores that fill and empty each day and season.

Scales of urban climate
-----------------------

Horizontal scales of urban climate
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

:cite:t:`oke2017urban` distinguish three horizontal scales. At the
*microscale*, from individual facets to a single street canyon, conditions
change over metres: one side of a street is sunlit while the other is shaded.
At the *local* or *neighbourhood scale*, roughly :math:`10^2` to
:math:`10^4` m, these contrasts blend into the characteristic response of a
district with a recognisable mix of buildings, vegetation and materials. At the
*mesoscale*, tens of kilometres, the whole city interacts with its region and
the atmospheric boundary layer.

SUEWS works at the local scale. It does not resolve individual buildings or
canyons; it represents a neighbourhood such as the reference one by the
fractions of its surface types and a handful of bulk morphological
descriptors, and predicts the area-averaged fluxes that a flux tower above that
neighbourhood would measure.

Vertical layers of the urban atmosphere
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The same separation applies in the vertical. Below the mean height of the
roughness elements, :math:`z_H`, lies the *urban canopy layer* (UCL), the air
among buildings and trees, where microscale effects dominate. Above it the
*roughness sublayer* (RSL) extends to roughly two to five times :math:`z_H`;
the flow still carries the imprint of individual elements and fluxes vary with
position. Above the RSL lies the *inertial sublayer* (ISL), where turbulence
has blended the contributions of many elements, fluxes are nearly constant
with height, and Monin-Obukhov similarity theory applies. The level at which
the individual wakes have merged is the *blending height*.

Why forcing must sit above the blending height
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

A local-scale model needs local-scale forcing. Air temperature, humidity and
wind measured inside the canopy describe one street, not the neighbourhood;
only above the blending height do they represent the mixed response of the
whole area. SUEWS therefore takes its meteorological forcing at a stated
forcing height within the inertial sublayer and derives profiles and
near-surface diagnostics downward from that level. The roughness-sublayer
scheme assumes that the forcing lies above a blending height computed from
:math:`z_H` and the building spacing; see :ref:`rsl_mod` for its definition and
:ref:`met_forcing` for guidance on choosing the forcing height.

.. src: src/supy/data_model/core/site.py::SiteProperties.z
.. src: src/suews/src/suews_phys_rslprof.f95::RSL_cal_prms

The urban surface energy balance
--------------------------------

Terms of the energy budget
~~~~~~~~~~~~~~~~~~~~~~~~~~

Consider a control volume that extends from a depth in the ground and building
fabric where the daily heat exchange becomes negligible up to a height in the
inertial sublayer. Conservation of energy for this volume, per unit plan area,
is :cite:`oke2017urban`

.. math::
   :label: urban-surface-seb

   Q^* + Q_F = Q_H + Q_E + \Delta Q_S + \Delta Q_A

Net all-wave radiation :math:`Q^*` and the anthropogenic heat flux
:math:`Q_F` supply energy. The turbulent sensible and latent heat fluxes
:math:`Q_H` and :math:`Q_E` carry it away through the top of the volume; the
net storage heat flux :math:`\Delta Q_S` warms or cools the air, buildings,
vegetation and ground inside it; and the net advective flux
:math:`\Delta Q_A` accounts for horizontal exchange through the sides. In the
reference neighbourhood at midday a substantial part of :math:`Q^*` enters
storage in roofs, walls and roads, and the remainder is shared between
:math:`Q_H` and :math:`Q_E` according to how much water the lawns and trees
can evaporate. At night the stored heat returns, sustaining :math:`Q_H` long
after sunset.

Energy closure as implemented in SUEWS
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

SUEWS is a one-dimensional column model, so :math:`\Delta Q_A` is not
represented: the column exchanges energy only through its top and bottom.
:math:`Q^*`, :math:`Q_F`, :math:`\Delta Q_S` and :math:`Q_E` are each
computed by their own scheme, and the reported sensible heat flux is the
residual that closes the budget. When snow is modelled, the residual also
carries the heat exchanged by melting, freezing and rain falling on snow:

.. math::
   :label: urban-surface-qh-residual

   Q_H = \left(Q^* + Q_F + Q_{m,r}\right)
         - \left(Q_E + \Delta Q_S + Q_m + Q_{m,f}\right)

where :math:`Q_m` is the snowmelt heat flux (negative when meltwater
refreezes), :math:`Q_{m,f}` is the combined snow heat-storage flux and
snow-free surface-water freezing flux, and :math:`Q_{m,r}` is the heat
released by rain falling on snow. All three are reset to zero at each
timestep and remain zero unless the snow scheme runs.

.. src: src/suews/src/suews_ctrl_driver.f95::SUEWS_cal_QH
.. src: src/suews/src/suews_phys_snow.f95::MeltHeat

SUEWS also evaluates a resistance-based sensible heat flux from the
surface-air temperature difference and the aerodynamic resistance, available
in extended output as ``QHresis``; it falls back to the residual whenever the
resistance is zero or the air density or heat capacity is non-positive. The
residual :math:`Q_H` closes the budget by
construction and absorbs every error in the other terms; the resistance-based
flux is a physical estimate that need not close it. Their difference is a
diagnostic of the internal consistency of a run, not of observational error.

The urban surface water balance
-------------------------------

Terms of the water budget
~~~~~~~~~~~~~~~~~~~~~~~~~

The water budget of the same volume, per unit plan area, is
:cite:`G86,oke2017urban`

.. math::
   :label: urban-surface-swb

   P + I_e = E + R + \Delta S

Precipitation :math:`P` and external water use :math:`I_e`, chiefly the
sprinklers on the reference lawns, supply water. Evapotranspiration :math:`E`
returns it to the atmosphere, runoff :math:`R` removes it laterally through
drains and the soil, and :math:`\Delta S` is the change in water held on
surfaces and in the soil. The latent heat flux in :eq:`urban-surface-seb` and
the evaporation here are one exchange seen through two budgets: for snow-free
evaporation, :math:`Q_E = L_v E` where :math:`L_v` is the latent heat of
vaporisation and :math:`E` is expressed as a mass flux in kg |m^-2| |s^-1|
(snow sublimation uses the latent heat of sublimation :math:`L_s`). This
shared term couples the energy and water balances of a city. Fuller
formulations also carry water released by combustion and net horizontal
transport of moisture :cite:`oke2017urban`; SUEWS represents neither.

Water closure as implemented in SUEWS
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Each land-cover tile holds water at its surface, and every tile except open
water also has a soil store beneath it. Precipitation and external water use
are added tile by tile; surface water evaporates or drains, and the drained
water enters the soil store, moves to other tiles or runs off. On every tile
except open water, input that arrives faster than a fixed limit runs off at
once; open water runs off above its ``state_limit``. Water leaving one tile
can be redistributed onto others in the same grid according to user-supplied
distribution fractions, and, when snow is not modelled, water also moves
laterally between the soil stores of neighbouring tiles. Total water use is
split into an internal part, consumed indoors, and the external part
:math:`I_e` that reaches the surfaces.
Equation :eq:`urban-surface-swb` assumes no prescribed net inflow to open
water and no changing snowpack; the kernel separately allows a prescribed
water-body flow change, and tracks snowpack storage separately when snow is
active. In the reported outputs, ``TotCh`` is the sum of the changes in
surface water and soil water over all tiles, which differs from the total
storage change whenever snowpack mass changes.

.. src: src/suews/src/suews_phys_waterdist.f95::cal_water_storage
.. src: src/suews/src/suews_phys_waterdist.f95::ReDistributeWater
.. src: src/suews/src/suews_phys_waterdist.f95::SUEWS_cal_HorizontalSoilWater
.. src: src/suews/src/suews_phys_waterdist.f95::SUEWS_cal_WaterUse
.. src: src/suews/src/suews_phys_waterdist.f95::SUEWS_cal_SoilState

The column is closed laterally at the grid boundary: runoff leaving one grid
does not enter another, even when several grids are run together.

.. src: src/suews/src/suews_ctrl_driver.f95::SUEWS_cal_Water

.. note::

   Inside the kernel, water amounts are tracked in mm per model timestep,
   equivalent to kg |m^-2|. Saved output reports water fluxes such as
   ``Rain``, ``Irr``, ``Evap``, ``RO`` and ``TotCh`` as interval-mean rates,
   by default in kg |m^-2| |s^-1|. See :ref:`units_reference`.

The seven land-cover tiles
--------------------------

Plan-area fractions of the tiles
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

SUEWS divides the plan area of a neighbourhood into seven land-cover tiles,
each with its own radiative, thermal, aerodynamic and hydrological parameters.
In the configuration file they are the entries of
``sites[].properties.land_cover``, listed here in the order of the model's
internal surface index:

#. ``paved``: roads, pavements and car parks;
#. ``bldgs``: buildings, treated as roofs and walls;
#. ``evetr``: evergreen trees and shrubs;
#. ``dectr``: deciduous trees and shrubs;
#. ``grass``: lawns and other grassed areas;
#. ``bsoil``: bare soil;
#. ``water``: open water such as ponds, lakes and rivers.

.. src: src/suews/src/suews_ctrl_const.f95::module_ctrl_const_allocate
.. src: src/supy/data_model/core/site.py::LandCover

Each tile carries a plan-area fraction ``sfr``, and the seven fractions of a
site must sum to one. The tiles are not mapped in space: SUEWS knows how much
of the neighbourhood is lawn, not where the lawns are. Fluxes are computed
tile by tile and combined as fraction-weighted averages. A plausible split for
the reference neighbourhood is a third paved, a quarter buildings and a fifth
grass, with the remainder shared between the two tree classes, bare soil and
the pond.

.. src: src/supy/data_model/validation/catalogue/other_rules.py::validate_land_cover_consistency

.. figure:: /assets/img/SUEWS_SurfaceWaterBalance_v2_xxs.jpg
   :alt: The seven SUEWS land-cover tiles above a shared soil layer

   The seven land-cover tiles and the terms of the surface water balance:
   precipitation :math:`P`, external water use :math:`I_e`, evaporation
   :math:`E`, and runoff from the surface and the soil. The arrow for runoff
   between grids marks a pathway that is not active in the current model.

Soil stores beneath the tiles
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Beneath every tile except open water sits a soil store with its own depth and
capacity. The soil store lets the reference lawns keep evaporating for days
after rain, and it is why paved and roofed areas behave so differently from
vegetated ones: water that cannot reach a soil store must evaporate quickly or
run off. The open-water tile has no soil store; its surface store plays that
role.

.. src: src/suews/src/suews_phys_waterdist.f95::SUEWS_cal_SoilState

Snow over the tiles
~~~~~~~~~~~~~~~~~~~

When snow is modelled, a snowpack can build up on the six non-water tiles and
cover each of them in part, so each is split into a snow-covered and a
snow-free fraction. The open-water tile does not carry partial snow cover: its
snow fraction is strictly zero or one, following a separate freezing pathway
when the surface temperature is below zero and liquid water is available, with
the freezing amount calculated from air temperature. Snow modelling is
switched on by ``snow_use: enabled``; it is treated as experimental and is
rejected by the default validation mode.

.. src: src/suews/src/suews_phys_snow.f95::MeltHeat
.. src: src/supy/data_model/validation/engine.py::check_public_mode_restrictions

Plan area and three-dimensional facet area
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The fractions above describe the city as seen from above, but the surfaces
that absorb radiation and store heat are three-dimensional: the walls of the
reference terraces can have a larger total area than their roofs. Some schemes
work only with plan fractions; others resolve roofs and walls in vertical
layers whose facet areas differ from plan area. :doc:`radiation` and
:doc:`storage-heat` explain how each scheme handles this, and
:ref:`layer_conventions` defines the vertical layers.

Urban morphology descriptors
----------------------------

Beyond the plan fractions, SUEWS describes the three-dimensional form of a
neighbourhood with a few bulk descriptors :cite:`GO99UrbanForm`:

- the plan-area fraction of buildings, :math:`\lambda_p`, which is the
  ``sfr`` of the ``bldgs`` tile;
- the frontal-area index :math:`\lambda_f`, the windward area of the elements
  per unit plan area, given for buildings (``faibldg``), evergreen trees
  (``fai_evergreen_tree``) and deciduous trees (``fai_deciduous_tree``);
- the mean heights of buildings (``bldgh``), evergreen trees
  (``height_evergreen_tree``) and deciduous trees (``height_deciduous_tree``);
- the porosity of tree crowns, which reduces their effective area weight:
  deciduous porosity varies through the year between
  ``porosity_min_deciduous`` and ``porosity_max_deciduous``, while evergreen
  porosity is fixed at 0.32 (building porosity is zero);
- the number of buildings and the grid area, from which the roughness-sublayer
  scheme infers a mean building spacing.

From these, SUEWS forms a porosity-weighted plan-area index of buildings and
trees, :math:`\mathrm{PAI} = \sum_i f_i (1 - p_i)`, and normalises the
porosity-weighted mean element height by it,
:math:`z_H = \sum_i f_i (1 - p_i) h_i / \mathrm{PAI}` for positive
:math:`\mathrm{PAI}`. Together these set
the roughness length :math:`z_0`, the zero-plane displacement height
:math:`z_d`, the blending height and the in-canopy profiles. The methods that
derive :math:`z_0` and :math:`z_d`, and the choice between supplied and
derived frontal-area indices, are described in :doc:`surface-layer-profiles`.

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

From budgets to process pages
-----------------------------

The rest of the chapter fills in each term of :eq:`urban-surface-seb` and
:eq:`urban-surface-swb`. :doc:`radiation` derives :math:`Q^*` from incoming
radiation and surface properties, and :doc:`anthropogenic-emissions`
estimates :math:`Q_F` from human activity. :doc:`storage-heat` treats
:math:`\Delta Q_S`, the term that most distinguishes cities from rural land.
:doc:`turbulent-fluxes` computes :math:`Q_E` and closes the energy budget for
:math:`Q_H`, :doc:`water-balance` follows water through the surface and soil
stores, and :doc:`snow` adds the snowpack and its energy terms.
:doc:`surface-layer-profiles` turns the morphology descriptors into
aerodynamic parameters and near-surface profiles, and
:doc:`mean-radiant-temperature` links the radiation field to human thermal
exposure. :doc:`model-integration` shows how SUEWS sequences these schemes
within each timestep.
