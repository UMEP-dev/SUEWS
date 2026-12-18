:doc-source: hand-written

Radiation and radiative transfer
================================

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
       net_radiation: ldown_ss_air
       kdown_split_method: reindl
       storage_heat: ehc

The ``perez`` option retains method number 3 and the default calculation.
It uses the no-time-series-correction DIRINT coefficients, without the
neighbouring-timestep variability correction. Here Perez refers to the
global-to-direct irradiance conversion method, not the separate Perez
sky-diffuse transposition model. Configurations using the previous text
selector for method 3 must now use ``perez`` or numeric ``3``.
Schema ``2026.6.dev5`` provides a migration for older YAMLs; see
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

.. _spartacus_surface:

SPARTACUS-Surface (SS)
----------------------

.. warning:: This module is highly experimental and not yet fully tested: description here is not yet complete, either. Please refer to the original `SPARTACUS-Surface page <https://github.com/ecmwf/spartacus-surface>`_ for more details, which may differ from the coupled version in SUEWS described below due to possibly different implementations.


.. note:: Future Work

   -  New SUEWS input table containing SPARTACUS profiles

   -  Include snow

Introduction to SS
~~~~~~~~~~~~~~~~~~

The `SPARTACUS-Surface module <https://github.com/ecmwf/spartacus-surface>`_ computes the 3D interaction of shortwave and longwave radiation with complex surface canopies, including vegetated and urban canopies (with or without vegetation).


.. _SPARTACUS-Surface:
.. figure:: /assets/img/SUEWS002.jpg
	:alt: Multi-layer structure of SS

	Multi-layer structure (horizontal dashed lines) used in SS to characterise differences in the canopy (Cyan building, Green -- vegetation). Source: `SPARTACUS-Surface GH page`_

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

-  SPARTACUS-Surface uses the height-dependent roof and wall optical properties (``alb``, ``emis``, ``roof_albedo_dir_mult_fact``, and ``wall_specular_frac``).

-  As tree fraction increases towards 1 it is assumed that the tree crown merges when calculating tree perimeters.

-  Representing horizontal heterogeneity in the tree crowns is optional. When represented it is assumed that heterogeneity in leaf area index is between the core and periphery of the tree, not between trees.

-  When calculating building perimeters it is assumed that buildings do not touch (analogous to crown shyness) as building fraction increases towards 1.

-  Vegetation extinction coefficients (calculated from leaf area index, LAI) are assumed to be the same in all vegetated layers.

-  SPARTACUS receives SUEWS heat-state surface-temperature arrays: ground temperature is calculated from the area-weighted non-building surface temperatures, while roof and wall temperatures are supplied from layer-resolved roof and wall surface-temperature arrays. These arrays depend on the selected storage-heat and temperature scheme, for example EHC, DyOHM, or STEBBS where enabled.

-  Vegetation (leaf) temperatures are currently set equal to the SPARTACUS vegetation-air temperature. When a valid RSL temperature profile is available, this temperature is interpolated to a representative vegetation height; otherwise it falls back to the forcing air temperature ``Temp_C``. The current implementation does not resolve separate leaf temperatures by canopy layer.


-  Ground albedo and emissivity are an area weighted average of SUEWS paved, grass, bare soil and water values.

-  Inputs from SUEWS include land-cover fractions (``sfr_surf``), solar zenith angle (``zenith_deg``), surface-temperature arrays (``tsfc_surf``, ``tsfc_roof`` and ``tsfc_wall``), incoming shortwave and longwave radiation (``kdown``, ``kdown_direct``, ``kdown_diffuse`` and ``ldown``), air temperature and optional RSL temperature-profile arrays (``Tair_C``, ``rsl_z`` and ``rsl_t_C``), surface albedo and emissivity (``alb_surf`` and ``emis_surf``), vegetation LAI (``LAI_id``), and SPARTACUS vertical-layer properties such as ``height``, ``building_frac``, ``veg_frac``, ``building_scale``, ``veg_scale`` and ``veg_ext``.

-  SS specific input parameters are set under ``sites[].properties.spartacus`` and ``sites[].properties.vertical_layers`` (see the generated :doc:`SPARTACUS parameters </inputs/yaml/config-reference/spartacusparams>` and :doc:`vertical layers </inputs/yaml/config-reference/verticallayers>` references).

-  Outputs passed back to SUEWS include net radiation and flux terms: bulk net radiation (``qn``), outgoing shortwave and longwave radiation (``kup`` and ``lup``), surface net radiation by land-cover class (``qn_surf``), layer-resolved roof and wall net radiation (``qn_roof`` and ``qn_wall``), and incoming roof and wall shortwave/longwave radiation diagnostics.

-  SPARTACUS also reports diagnostic top-of-canopy quantities such as ``alb_spc``, ``emis_spc`` and ``lw_emission_spc`` in the SPARTACUS output file. These are used internally to derive outgoing shortwave and longwave fluxes, but the quantities passed back into the SUEWS energy-balance calculations are the fluxes and net-radiation terms.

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

- ``model.physics.net_radiation`` to one of the SPARTACUS options (``ldown_ss_observed``, ``ldown_ss_cloud`` or ``ldown_ss_air``; see the generated :ref:`net_radiation <net_radiation>` reference);

- with buildings present, ``model.physics.storage_heat`` to a facet-resolved method: ``ehc`` (method 5), or ``stebbs`` (method 7) with STEBBS enabled; validation rejects other methods;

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

.. math:: \text{SSA} = \ \frac{\int_{\sim 400\ \text{nm}}^{\sim 2200\ \text{nm}}{r \times S}\text{d\lambda}}{\int_{\sim 400\ \text{nm}}^{\sim 2200\ \text{nm}}S\text{d\lambda}} + \frac{\int_{\sim 400\ \text{nm}}^{\sim 2200\ \text{nm}}{t \times S}\text{d\lambda}}{\int_{\sim 400\ \text{nm}}^{\sim 2200\ \text{nm}}S\text{d\lambda}}

where :math:`S` is the clear-sky surface spectrum (see :numref:`rami5`).

The integrals are performed between 400 nm and 2200 nm because this is the spectral range that RAMI5\ :sup:`5` Jarvselja birch stand forest spectra are available.
This is a reasonable approximation since it is where the majority of incoming SW energy resides (as seen from the clear-sky surface spectrum in Fig. 6).

Users can use the default value of 0.46, from RAMI5 Jarvselja birch stand forest tree types or calculate their own SSA (:numref:`rami5`).
There are more tree R and T profiles `here <https://rami-benchmark.jrc.ec.europa.eu/_www/phase_descr.php?strPhase=RAMI5>`__\ :sup:`5`,




.. _rami5:
.. figure:: /assets/img/SUEWS006.png
	:alt: Overview of SUEWS

	RAMI5\ :sup:`5` data used to calculate R, T, and SSA, and R, T, and SSA values: (a) top-of-atmosphere incoming solar flux and clear-sky surface spectrum :cite:`Hogan2020Dec` (b) RAMI5 r and t spectra, and (c) calculated broadband R, T, and SSA values.


The **longwave** broadband SSA could be calculated in the same way but with the integral over the thermal infra-red (8-14 :math:`\mu`\ m), S replaced with the Plank function at Earth surface temperature, and r and t for the spectra for the thermal infra-red.
The approximation that R + T = 2R can be made.
r for different materials is available at https://speclib.jpl.nasa.gov/library.
The peak in the thermal infra-red is about 10 :math:`\mu`\ m.
Based on inspection of r profiles for several tree species SSA=0.06 is the default value.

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

The total vertically integrated LAI provided by SUEWS is used in SS to determine the LAI and vegetation extinction coefficient in each layer.
Set appropriate LAI parameters (``lai``) for the evergreen-tree, deciduous-tree and grass land covers under ``sites[].properties.land_cover``.
