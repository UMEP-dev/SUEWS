:doc-source: generated
:doc-generator: docs/generate_rulebook_rst.py

.. _validation-rulebook-land-cover:

Land cover checks
=================

Scheduled checks covering ``sites[*].properties.land_cover`` and related surface-level inputs.

.. list-table:: Land cover checks (31 rules)
   :header-rows: 1
   :widths: 28 58 14
   :class: rulebook-table

   * - Rule
     - What it checks
     - Level
   * - :ref:`Area, radiation, soil, height and leaf area inputs <validation-rule-surface-inputs-present>`
     - Require the area of each surface and the values that a present one reads.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Biogenic CO2 inputs <validation-rule-biogenic-co2-inputs-present>`
     - Check photosynthesis, respiration and LAI powers above their area thresholds.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Building and tree morphology <validation-rule-morphology>`
     - Check plan fraction, height and frontal area index of buildings and trees.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Building frontal area for RSL <validation-rule-rsl-building-frontal-area>`
     - Require the building frontal area index under the variable RSL method.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Deciduous tree porosity limits <validation-rule-deciduous-porosity-range>`
     - Check the deciduous-tree porosity range.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Direct-beam albedo multipliers <validation-rule-spartacus-direct-albedo>`
     - Keep each albedo times its direct-albedo multiplier between 0 and 1.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Drainage coefficients <validation-rule-drainage-coefficients>`
     - Check the drainage block of active non-water surfaces.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Drainage settings present <validation-rule-drainage-blocks-present>` :bdg-secondary-line:`run-ready; Also checks forcing data, run period, or backend availability.`
     - Check that each active non-water surface has a drainage block.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`DyOHM building inputs <validation-rule-dyohm-storage-inputs>`
     - Require the building inputs of building DyOHM storage heat.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Inputs of roofs, walls and vertical layers <validation-rule-layer-inputs-present>`
     - Require what SPARTACUS reads of the roofs, walls and vertical layers.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`
     - Validate land-cover fractions and the parameters of active surfaces.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Non-zero soil depth <validation-rule-soil-depth-capacity>`
     - Reject ``soil_depth = 0`` under a positive soil-store capacity.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Observed soil moisture coverage <validation-rule-soil-observation-consistency>`
     - Check that observed soil moisture describes every contributing soil store.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`OHM coefficients <validation-rule-ohm-coefficients-present>` :bdg-secondary-line:`run-ready; Also checks forcing data, run period, or backend availability.`
     - Require the OHM coefficients that the storage heat scheme reads.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Positive maximum LAI <validation-rule-vegetation-lai-max-positive>`
     - Require a positive finite ``lai_max`` on active vegetated surfaces.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Positive thermal layer values <validation-rule-thermal-layers-positive>`
     - Require a positive ``dz``, ``k`` and ``rho_cp`` in every layer read.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Smallest leaf area with a negative exponent <validation-rule-vegetation-lai-min-positive>`
     - Require a leaf area that the growth of the leaves can start from.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Snow model inputs <validation-rule-snow-engine-inputs-present>`
     - Require the inputs without a usable default that the snow scheme reads.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Snow settings present <validation-rule-snow-block-present>`
     - Require a snow block on every site, and a snow profile where land has an area.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Soil water and vegetation in a saved state <validation-rule-saved-state-values>`
     - Refuse a saved state whose soil water or vegetation cannot be used.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`SPARTACUS inputs <validation-rule-spartacus-inputs-present>`
     - Require finite SPARTACUS inputs and valid stream and vegetation counts.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Surface conductance parameters <validation-rule-conductance-parameters-present>`
     - Require the surface conductance parameters of a site with vegetation.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Surface fractions sum to one <validation-rule-land-cover-sum-kernel>`
     - The seven surface fractions (``sfr``) of a site must sum to 1.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Usable scheme site values <validation-rule-site-scheme-scalars-present>`
     - Refuse scheme-gated site scalars the engine cannot use.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Water routing between surfaces <validation-rule-water-distribution-routing>`
     - Check each surface's within-grid water routing (``waterdist``).
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Water storage capacity <validation-rule-storage-capacity-present>` :bdg-secondary-line:`run-ready; Also checks forcing data, run period, or backend availability.`
     - Require the water storage capacity of a surface where the run needs it.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Building and layer water values agree <validation-rule-building-facet-water-agree>`
     - Warn when no roof or wall uses the water values given for the buildings.
     - :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`
   * - :ref:`Consistent LAI parameters <validation-rule-land-cover-parameters-present>`
     - Warn when the smallest leaf area is above the largest.
     - :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`
   * - :ref:`Drainage equation <validation-rule-drainage-equation>`
     - Warn when a land surface has no drainage equation.
     - :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`
   * - :ref:`Surface fraction rounding fix <validation-rule-land-cover-fraction-fix>` :bdg-success-line:`auto-fix; Can apply a unique non-physics fix automatically. Check applied_fix.`
     - When a site's surface fractions do not sum to 1.0 but the difference is no more than 1e-4, proposes adding the remainder to the ``sfr`` of the largest surface whose adjustment does not cross a building- or canopy-fraction threshold, so that the fractions sum to exactly 1.0.
     - :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`
   * - :ref:`Tree frontal area for the MacDonald method <validation-rule-macdonald-tree-frontal-area>`
     - Warn where the frontal area index of trees is too large for their cover.
     - :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`

.. _validation-rule-surface-inputs-present:

Area, radiation, soil, height and leaf area inputs
--------------------------------------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``surface_inputs_present``

Require the area of each surface and the values that a present one reads.

Each of the seven surfaces needs its fraction ``sfr``; one that the site does
not have is given 0. A surface with a fraction above zero needs its
emissivity, unless net radiation is observed and snow is off, and, where it
has no vegetation, its albedo. At a site with buildings the ground between
them counts as paved, so there ``paved`` needs both also with a fraction of
zero. Open water needs its ``state_limit``.

A surface other than water with a fraction above zero needs its soil store
capacity and, for the exchange of water between soils, its soil depth and
saturated hydraulic conductivity. That exchange does not run with snow on,
and buildings need none of the three where their roof and wall layers carry
the water. Observed soil moisture needs the depth and the capacity of each.
Buildings and trees also need their height, and their frontal area index where
``frontal_area_index`` takes it from the file.

Vegetation needs the limits of its albedo (``alb_min``, ``alb_max``) and leaf
area (``lai.lai_min``, ``lai.lai_max``), its ``max_conductance`` and, unless
leaf area is observed, the base temperatures and degree days that start its
growing season and its leaf fall. Deciduous trees also need the limits of
their porosity and storage capacity. These have no default: left out or null, there is
nothing to run with. If a surface has none of its ``lai`` values, the block
is reported once.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics <model.physics>` (6 settings), :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>` (74 settings)

.. _validation-rule-biogenic-co2-inputs-present:

Biogenic CO2 inputs
-------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``biogenic_co2_inputs_present``

*Applies when:* Vegetation is present and biogenic CO2 or modelled LAI reads its parameters.

Check photosynthesis, respiration and LAI powers above their area thresholds.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.emissions <modelphysics.emissions>`, :input:option:`model.physics.laimethod <modelphysics.laimethod>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>` (30 settings)

.. _validation-rule-morphology:

Building and tree morphology
----------------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``morphology``

*Applies when:* sites with buildings or trees (sfr > 0).

Check plan fraction, height and frontal area index of buildings and trees.

For buildings (``bldgs``), evergreen trees (``evetr``) and deciduous
trees (``dectr``) with ``sfr > 0``, a height of zero is an error, and so
is a frontal area index of zero when the model reads the supplied value
(``frontal_area_index: observed``). Under that option, a building
frontal area index far from the value the building geometry implies is a
warning: the estimate is ``bldgh * sqrt(n_buildings * bldgs.sfr /
surfacearea)`` for ``n_buildings`` square buildings, and the warning
fires outside a factor 1.5 of it, or below the single-building value
when ``n_buildings`` is 1. The rule reports the estimate and changes no
value.

- Missing heights and frontal area indices on active surfaces are
  reported by the ``land_cover`` rule, not here.
- Surfaces with ``sfr`` of zero are not checked: the model ignores
  their height and frontal area index, and the ``land_cover`` rule
  already notes that their parameters are unused.
- Tree frontal area indices get no geometry warning here. The
  ``macdonald_tree_frontal_area`` rule compares them with the crowns that
  their cover allows, for the one roughness method that reads them.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`land_cover.frontal_area`, :term:`value.out_of_range`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.frontal_area_index <modelphysics.frontal_area_index>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>` (9 settings), :input:option:`sites[*].properties.n_buildings <siteproperties.n_buildings>`, :input:option:`sites[*].properties.surfacearea <siteproperties.surfacearea>`

.. _validation-rule-rsl-building-frontal-area:

Building frontal area for RSL
-----------------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``rsl_building_frontal_area``

*Applies when:* roughness_sublayer is variable.

Require the building frontal area index under the variable RSL method.

The variable roughness-sublayer method (``roughness_sublayer: variable``)
reads the building frontal area index of every site with buildings, so each
site whose ``land_cover.bldgs.sfr`` is above 0 must set ``faibldg``.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.roughness_sublayer <modelphysics.roughness_sublayer>`, :input:option:`sites[*].properties.land_cover.bldgs.sfr <bldgsproperties.sfr>`, :input:option:`sites[*].properties.land_cover.bldgs.faibldg <bldgsproperties.faibldg>`

.. _validation-rule-deciduous-porosity-range:

Deciduous tree porosity limits
------------------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``deciduous_porosity_range``

*Applies when:* always; the order of the limits where dectr.sfr > 0.

Check the deciduous-tree porosity range.

``porosity_min_deciduous`` and ``porosity_max_deciduous`` must lie in
[0.1, 0.9]. Where the site has deciduous trees (``sfr > 0``), the minimum
must be strictly below the maximum.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`, :term:`value.not_finite`, :term:`value.out_of_range`, :term:`value.wrong_order`, :term:`value.wrong_type`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`sites[*].properties.land_cover.dectr.sfr <dectrproperties.sfr>`, :input:option:`sites[*].properties.land_cover.dectr.porosity_max_deciduous <dectrproperties.porosity_max_deciduous>`, :input:option:`sites[*].properties.land_cover.dectr.porosity_min_deciduous <dectrproperties.porosity_min_deciduous>`

.. _validation-rule-spartacus-direct-albedo:

Direct-beam albedo multipliers
------------------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``spartacus_direct_albedo``

*Applies when:* SPARTACUS active with use_sw_direct_albedo on.

Keep each albedo times its direct-albedo multiplier between 0 and 1.

With ``spartacus.use_sw_direct_albedo`` on, SPARTACUS multiplies the
albedo of every ground surface present (all but buildings and trees) by
``ground_albedo_dir_mult_fact``, and the albedo of every layer with an
exposed roof by that roof's ``roof_albedo_dir_mult_fact``.

- The albedo of grass changes with its leaf area, up to ``alb_max``, so
  ``alb_max`` is the value checked, whatever the season of the run and
  also where the leaf area is observed. Where ``lai_max`` is not greater
  than ``lai_min`` the albedo does not change and the value at the start
  counts.
- On a site of buildings and trees only, the multiplier applies to the
  mean albedo of the site, with the trees at their highest albedo.
- SPARTACUS does not use the albedo of snow.

*Continued runs:* when a run continues from a saved state, the starting
values judged are :ref:`those of the saved state
<validation-rulebook-saved-states>`.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`value.out_of_range`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.net_radiation <modelphysics.net_radiation>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>` (23 settings), :input:option:`sites[*].properties.spartacus.use_sw_direct_albedo <spartacusparams.use_sw_direct_albedo>`, :input:option:`sites[*].properties.spartacus.ground_albedo_dir_mult_fact <spartacusparams.ground_albedo_dir_mult_fact>`, :input:option:`sites[*].properties.vertical_layers.building_frac <verticallayers.building_frac>`, :input:option:`sites[*].properties.vertical_layers.roofs.*.alb <rooflayer.alb>`, :input:option:`sites[*].properties.vertical_layers.roofs.*.roof_albedo_dir_mult_fact <rooflayer.roof_albedo_dir_mult_fact>`, :input:option:`sites[*].initial_states <site.initial_states>` (6 settings)

.. _validation-rule-drainage-coefficients:

Drainage coefficients
---------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``drainage_coefficients``

*Applies when:* active non-water surfaces (sfr > 0).

Check the drainage block of active non-water surfaces.

On an active (``sfr > 0``) non-water surface with a
``storage_drain_params`` block, ``drain_eq`` must be an exact 32-bit
integer, and with ``drain_eq`` 1, 2 or 3 both ``drain_coef_1`` and
``drain_coef_2`` must be finite (zero allowed).

A missing block on an active surface is accepted here, as on load; the
engine handoff check refuses it before a run.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`, :term:`value.not_finite`, :term:`value.out_of_range`, :term:`value.wrong_type`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>` (36 settings)

.. _validation-rule-drainage-blocks-present:

Drainage settings present
-------------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.` :bdg-secondary-line:`run-ready; Also checks forcing data, run period, or backend availability.`  Rule ID: ``drainage_blocks_present``

*Applies when:* active non-water surfaces (sfr > 0).

Check that each active non-water surface has a drainage block.

The engine reads ``storage_drain_params`` on every active (``sfr > 0``)
non-water surface and infers no default, so a missing or empty block is
refused before a run. The values inside a supplied block are checked by
``drainage_coefficients``.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>` (36 settings)

.. _validation-rule-dyohm-storage-inputs:

DyOHM building inputs
---------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``dyohm_storage_inputs``

*Applies when:* storage_heat set to building DyOHM (dyohm or dyohm_building).

Require the building inputs of building DyOHM storage heat.

Building DyOHM (the ``storage_heat`` options ``dyohm`` and
``dyohm_building``) computes its coefficients from the building thermal
layers and the building surface-to-plan-area ratio, so every site needs a
``land_cover.bldgs`` block whose ``thermal_layers`` ``dz``, ``k`` and
``rho_cp`` are non-empty lists of finite numbers, and a
``properties.lambda_c`` above 0.

- The STEBBS storage-heat method (``stebbs``) reads none of these inputs; its
  SPARTACUS-Surface requirement is checked by ``option_dependencies``.
- An omitted ``lambda_c`` takes the schema default of 0, which building
  DyOHM refuses.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`, :term:`value.not_finite`, :term:`value.out_of_range`, :term:`value.wrong_type`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.storage_heat <modelphysics.storage_heat>`, :input:option:`sites[*].properties.land_cover.bldgs.thermal_layers.dz <thermallayers.dz>`, :input:option:`sites[*].properties.land_cover.bldgs.thermal_layers.k <thermallayers.k>`, :input:option:`sites[*].properties.land_cover.bldgs.thermal_layers.rho_cp <thermallayers.rho_cp>`, :input:option:`sites[*].properties.lambda_c <siteproperties.lambda_c>`

.. _validation-rule-layer-inputs-present:

Inputs of roofs, walls and vertical layers
------------------------------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``layer_inputs_present``

*Applies when:* net_radiation selects SPARTACUS.

Require what SPARTACUS reads of the roofs, walls and vertical layers.

With SPARTACUS radiation a run needs the layer boundaries ``height`` and the
``building_frac`` of each layer. A site with buildings also needs
``building_scale``, and the albedo and emissivity of each roof and wall. A
site with evergreen or deciduous trees needs ``veg_frac`` and ``veg_scale``;
with buildings too, it needs ``spartacus.veg_contact_fraction_const``.
``spartacus.veg_fsd_const`` is needed where the vegetation of a layer has two
regions (``n_vegetation_region_urban`` at a site with buildings,
``n_vegetation_region_forest`` elsewhere). With EHC storage heat the lists
``roofs`` and ``walls`` are needed at a site without buildings too. None of
these has a default. If the site has none of the values that it needs in
``vertical_layers``, the block is reported once.

- EHC storage heat without SPARTACUS needs none of them: no result depends on
  the layers there.
- A list of the wrong length and a null inside a list are left to
  ``vertical_layer_dimensions``, the thermal layers and the soil store of a
  roof or wall to ``ehc_facet_inputs_present``.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.net_radiation <modelphysics.net_radiation>`, :input:option:`model.physics.storage_heat <modelphysics.storage_heat>`, :input:option:`sites[*].properties.land_cover.bldgs.sfr <bldgsproperties.sfr>`, :input:option:`sites[*].properties.land_cover.dectr.sfr <dectrproperties.sfr>`, :input:option:`sites[*].properties.land_cover.evetr.sfr <evetrproperties.sfr>`, :input:option:`sites[*].properties.spartacus.n_vegetation_region_forest <spartacusparams.n_vegetation_region_forest>`, :input:option:`sites[*].properties.spartacus.n_vegetation_region_urban <spartacusparams.n_vegetation_region_urban>`, :input:option:`sites[*].properties.spartacus.veg_contact_fraction_const <spartacusparams.veg_contact_fraction_const>`, :input:option:`sites[*].properties.spartacus.veg_fsd_const <spartacusparams.veg_fsd_const>`, :input:option:`sites[*].properties.vertical_layers <siteproperties.vertical_layers>` (9 settings)

.. _validation-rule-land-cover:

Land cover fractions and parameters
-----------------------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``land_cover``

*Applies when:* always (per-site surface scanning runs when land_cover is valid and model.physics is resolved).

Validate land-cover fractions and the parameters of active surfaces.

For each site, the surface fractions (``sfr``) of the seven land-cover
types must sum to 1.0 within tolerance, and a surface with a nonzero
fraction must not set to null a parameter that has a default and that the
run reads. Some parameters have a rule of their own, which knows what the
chosen schemes read: ``surface_inputs_present``, ``ohm_coefficients_present``,
``storage_capacity_present``, ``drainage_coefficients``,
``biogenic_co2_inputs_present``, ``irrigation_engine_inputs_present`` and
``snow_engine_inputs_present``.

- A fraction that is left out or null is asked for by
  ``surface_inputs_present``. Until it is given, the sum of the others is
  an error only above 1.0.
- The fractions must sum to 1.0. Only a difference that computer rounding
  can cause (up to 1e-6) is accepted. When the difference is no more than
  1e-4, the error gives the corrected value for one surface, and
  ``--science-fixes apply`` writes it. All fractions zero is also an
  error.
- A null or empty parameter of a surface with ``sfr > 0`` is an error,
  unless no scheme reads it or another rule judges it.
- When a surface has ``sfr == 0`` and carries parameters beyond ``sfr``,
  a non-blocking warning (no ``suggested_value``) notes that
  active-surface completeness checks skip it while active schemes may
  still validate or read parameters under it; it never recommends
  raising ``sfr`` or removing parameters.
- On an active non-water surface, an initial ``soilstore`` from zero to
  ``soil_store_capacity`` is valid. A supplied value below 10 mm on a
  positive capacity is kept and reported as a dry start (warning). When
  the capacity is below 10 mm, zero included, a null value or one above
  the capacity (including the 150 mm default of an omitted value) is an
  error that needs user input. A store from a saved state is an error
  only above the capacity, and only where the model does not move the
  excess to runoff, as described below.
- The soil store capacity of a surface with cover must not be negative.
  This applies to the paved, building, evergreen, deciduous, grass and
  bare soil surfaces, not to water, whose soil store is not used.
- A paved or building surface must not start with more soil water than it
  can hold, with snow on or off, also when the run continues from a saved
  state. Otherwise the run can stop, or a surface can lose its soil water in
  the first timestep. This does not hold for a building whose soil water
  the model keeps on its roofs and walls (storage heat ``ehc`` with
  SPARTACUS radiation and snow off).
- With snow on, the same holds for an evergreen-tree, deciduous-tree,
  grass or bare soil surface that starts with ``snowfrac`` 1, whether or
  not it has a snowpack.
- ``--science-fixes apply`` lowers such a store to a capacity of at least
  10 mm, unless it comes from a saved state.
- With SPARTACUS on, the building and the tree cover are compared with the
  lowest entry of ``building_frac`` and ``veg_frac`` in
  ``vertical_layers``; a difference is a non-blocking warning. A list that
  is left out is not compared.

*Continued runs:* when a run continues from a saved state, the starting
values judged are :ref:`those of the saved state
<validation-rulebook-saved-states>`.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`, :term:`initial_state.soil_dry_start`, :term:`land_cover.all_fractions_zero`, :term:`land_cover.fraction_drift`, :term:`land_cover.fraction_sum`, :term:`land_cover.surface_inactive`, :term:`spartacus.lowest_layer_mismatch`, :term:`value.not_finite`, :term:`value.out_of_range`, :term:`value.wrong_type`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics <model.physics>` (7 settings), :input:option:`sites[*].initial_states <site.initial_states>` (10 settings), :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>` (370 settings), :input:option:`sites[*].properties.soil_observation <siteproperties.soil_observation>`, :input:option:`sites[*].properties.vertical_layers.building_frac <verticallayers.building_frac>`, :input:option:`sites[*].properties.vertical_layers.veg_frac <verticallayers.veg_frac>`

.. _validation-rule-soil-depth-capacity:

Non-zero soil depth
-------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``soil_depth_capacity``

*Applies when:* the run uses the soil depth of a non-water surface.

Reject ``soil_depth = 0`` under a positive soil-store capacity.

On an active (``sfr > 0``) non-water surface whose
``soil_store_capacity`` is positive, a zero ``soil_depth`` leaves the
capacity with no soil to hold it. The depth is judged where the run uses
it: for the exchange of water between the soils of the surfaces, which
runs with snow off and leaves out buildings whose roof and wall layers
carry the water, and for observed soil moisture.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`land_cover.soil_depth_zero`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.net_radiation <modelphysics.net_radiation>`, :input:option:`model.physics.snow_use <modelphysics.snow_use>`, :input:option:`model.physics.soil_moisture <modelphysics.soil_moisture>`, :input:option:`model.physics.storage_heat <modelphysics.storage_heat>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>` (18 settings)

.. _validation-rule-soil-observation-consistency:

Observed soil moisture coverage
-------------------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``soil_observation_consistency``

*Applies when:* soil_moisture is observed.

Check that observed soil moisture describes every contributing soil store.

With ``soil_moisture: observed``, each site needs a
``soil_observation`` block whose layer starts at the surface
(``layer_top`` 0) and reaches ``layer_depth`` equal to the
``soil_depth`` of every active non-water surface, with
``soil_not_rocks`` in (0, 1] and a positive ``bulk_density`` when
given. Each such surface needs positive ``soil_depth`` and
``soil_store_capacity`` and a ``soil_field_capacity`` in (0, 1] that
can hold the capacity. Sites sharing one forcing file must have
matching bounds and bulk capacity.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`soil_observation.inconsistent`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.soil_moisture <modelphysics.soil_moisture>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>` (24 settings), :input:option:`sites[*].properties.soil_observation.bulk_density <soilobservationconfig.bulk_density>`, :input:option:`sites[*].properties.soil_observation.layer_depth <soilobservationconfig.layer_depth>`, :input:option:`sites[*].properties.soil_observation.layer_top <soilobservationconfig.layer_top>`, :input:option:`sites[*].properties.soil_observation.soil_not_rocks <soilobservationconfig.soil_not_rocks>`

.. _validation-rule-ohm-coefficients-present:

OHM coefficients
----------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.` :bdg-secondary-line:`run-ready; Also checks forcing data, run period, or backend availability.`  Rule ID: ``ohm_coefficients_present``

*Applies when:* A surface has an area (sfr > 0) and storage_heat is ohm, dyohm, dyohm_building or stebbs (which does not read those of buildings).

Require the OHM coefficients that the storage heat scheme reads.

The scheme uses ``a1``, ``a2`` and ``a3`` of all four seasons on every
land cover with a fraction above zero. If such a land cover has none of
the twelve, its ``ohm_coef`` block is reported once. A file that leaves
them out can be loaded, but not run; one that sets them to null is refused
on loading too. A land cover without an area does not need them.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.storage_heat <modelphysics.storage_heat>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>` (91 settings)

.. _validation-rule-vegetation-lai-max-positive:

Positive maximum LAI
--------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``vegetation_lai_max_positive``

*Applies when:* active vegetated surfaces (sfr > 0).

Require a positive finite ``lai_max`` on active vegetated surfaces.

An explicit ``lai_max`` on an active (``sfr > 0``) evergreen-tree,
deciduous-tree or grass surface must be a finite number above zero. A
missing value is left to the missing-parameter checks.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`, :term:`value.not_finite`, :term:`value.out_of_range`, :term:`value.wrong_type`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>` (6 settings)

.. _validation-rule-thermal-layers-positive:

Positive thermal layer values
-----------------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``thermal_layers_positive``

*Applies when:* storage_heat is EHC, DyOHM, DyOHM building or STEBBS.

Require a positive ``dz``, ``k`` and ``rho_cp`` in every layer read.

- EHC reads all layers of every land-cover surface, whatever its fraction.
  With SPARTACUS radiation it reads the roof and wall facets instead of
  ``bldgs``.
- DyOHM reads the outermost layer of every surface, DyOHM building the
  outermost layer of ``bldgs``, and STEBBS the outermost layer of every
  surface except ``bldgs``.
- Under EHC, a column with ``dz`` of ``-999`` or ``rho_cp`` of 0 in every
  layer counts as absent: that surface or facet stores no heat, and the
  column is not judged. With explicit surface coupling, ``-999`` in the
  first ``dz`` is enough. One exception: with explicit coupling and
  SPARTACUS radiation, ``rho_cp`` of 0 in every layer of ``water`` is
  refused, because the run would never end.
- Anywhere else, ``-999`` is refused like any other non-positive value.
- With explicit EHC surface coupling the model gives no error for such a
  layer, but the layer is refused there too. With SPARTACUS radiation, a bad
  layer in ``water`` can keep the run from ever ending.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`value.out_of_range`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.ehc_surface_coupling <modelphysics.ehc_surface_coupling>`, :input:option:`model.physics.net_radiation <modelphysics.net_radiation>`, :input:option:`model.physics.storage_heat <modelphysics.storage_heat>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>` (21 settings), :input:option:`sites[*].properties.vertical_layers <siteproperties.vertical_layers>` (6 settings)

.. _validation-rule-vegetation-lai-min-positive:

Smallest leaf area with a negative exponent
-------------------------------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``vegetation_lai_min_positive``

*Applies when:* modelled LAI on active vegetated surfaces (sfr > 0) with a negative LAI growth or senescence exponent, or with a starting leaf area from a saved state.

Require a leaf area that the growth of the leaves can start from.

A vegetated surface whose LAI growth or senescence exponent is negative
must have a smallest and a starting leaf area (``lai_min`` and ``lai_id``)
of at least 0.001 m2 m-2. A starting leaf area from a saved state must not
be negative, whatever the exponents are.

Missing or null exponents, ``lai_min`` and ``lai_id`` are left to the
missing-parameter checks. A tiny number to a negative power is too large to
calculate; the limit is chosen for that and lies far below real values.
Whether too small an initial ``lai_id`` stops the run depends on the weather
of the first day, when growth or senescence may already be under way, so it
is refused whatever ``lai_min`` is. A ``lai_min`` that is large enough is
suggested in its place; it is never applied. For deciduous trees, applying
the scientific fixes replaces ``lai_id`` by the value for the season, so the
value is only announced then.

*Continued runs:* when a run continues from a saved state, the starting
values judged are :ref:`those of the saved state
<validation-rulebook-saved-states>`.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`value.out_of_range`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.laimethod <modelphysics.laimethod>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>` (12 settings), :input:option:`sites[*].initial_states.evetr.lai_id <initialstateevetr.lai_id>`, :input:option:`sites[*].initial_states.dectr.lai_id <initialstatedectr.lai_id>`, :input:option:`sites[*].initial_states.grass.lai_id <initialstategrass.lai_id>`

.. _validation-rule-snow-engine-inputs-present:

Snow model inputs
-----------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``snow_engine_inputs_present``

*Applies when:* snow_use is enabled.

Require the inputs without a usable default that the snow scheme reads.

These are the rain-snow temperature threshold, the minimum and maximum snow
density, the snowpack limit of each non-water surface with an area, and the
winter wet OHM coefficients when the storage heat method calls OHM.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.snow_use <modelphysics.snow_use>`, :input:option:`model.physics.storage_heat <modelphysics.storage_heat>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>` (12 settings), :input:option:`sites[*].properties.snow <siteproperties.snow>` (6 settings)

.. _validation-rule-snow-block-present:

Snow settings present
---------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``snow_block_present``

*Applies when:* snow_use is enabled.

Require a snow block on every site, and a snow profile where land has an area.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.snow_use <modelphysics.snow_use>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>` (7 settings), :input:option:`sites[*].properties.snow.snow_profile_24hr <snowparams.snow_profile_24hr>`

.. _validation-rule-saved-state-values:

Soil water and vegetation in a saved state
------------------------------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``saved_state_values``

*Applies when:* Runs that continue from a saved state, whatever the area of the vegetation. Albedo: always, except where net radiation is observed (``model.physics.net_radiation: observed``) and snow is off (``model.physics.snow: disabled``). Such a run does not use the saved albedo. Porosity: always. Every run uses it, also with a fixed roughness length, so the rule gives the same error with every ``model.physics.roughness_length_momentum`` and ``model.physics.roughness_sublayer``.

Refuse a saved state whose soil water or vegetation cannot be used.

A run that continues from a saved state starts from the soil store
(``soilstore``), leaf area (``lai_id``), albedo (``alb_id``) and deciduous
porosity (``porosity_id``) in it. A soil store that is not a number is an
error for every land cover except water, whatever its fraction: the soil
moisture deficit of the whole site would not be a number either. A negative
one is an error where the land cover has area. A leaf area that is not a
number is an error for every vegetated land cover, whatever its fraction.
This holds for observed leaf area too: the run starts from the saved one and
takes the observation at the end of each day.

When a run continues from a saved state, the saved albedo of evergreen
trees, deciduous trees and grass (``alb_id``) and the saved porosity of
deciduous trees (``porosity_id``) must be numbers wherever the run uses
them. The saved porosity must also lie from 0 to 1, which the configuration
already requires of a starting ``porosity_id``. The message names each value
that is refused.

A soil store of 0 mm is accepted. With modelled leaf area, a negative leaf
area is reported by ``vegetation_lai_min_positive``. A store above the
capacity is reported by ``land_cover`` where the model does not move the
excess to runoff. The soil stores of roofs and walls are not judged.

*Continued runs:* when a run continues from a saved state, the starting
values judged are :ref:`those of the saved state
<validation-rulebook-saved-states>`.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`value.not_finite`, :term:`value.out_of_range`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.net_radiation <modelphysics.net_radiation>`, :input:option:`model.physics.snow_use <modelphysics.snow_use>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>` (6 settings), :input:option:`sites[*].initial_states <site.initial_states>` (13 settings)

.. _validation-rule-spartacus-inputs-present:

SPARTACUS inputs
----------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``spartacus_inputs_present``

*Applies when:* SPARTACUS active or non-finite SPARTACUS input.

Require finite SPARTACUS inputs and valid stream and vegetation counts.

``layer_inputs_present`` asks for ``veg_contact_fraction_const`` and
``veg_fsd_const``, which have no default, where the run needs them.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`, :term:`field.unknown`, :term:`scheme.unknown_name`, :term:`value.invalid`, :term:`value.not_allowed`, :term:`value.not_finite`, :term:`value.out_of_range`, :term:`value.wrong_type`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.net_radiation <modelphysics.net_radiation>`, :input:option:`sites[*].properties.land_cover.evetr.sfr <evetrproperties.sfr>`, :input:option:`sites[*].properties.land_cover.dectr.sfr <dectrproperties.sfr>`, :input:option:`sites[*].properties.spartacus <siteproperties.spartacus>` (16 settings)

.. _validation-rule-conductance-parameters-present:

Surface conductance parameters
------------------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``conductance_parameters_present``

*Applies when:* A vegetated surface has an area (sfr > 0).

Require the surface conductance parameters of a site with vegetation.

The surface conductance scheme uses all eleven: ``g_max``, ``g_k``,
``g_q_base``, ``g_q_shape``, ``g_t``, ``g_sm``, ``kmax``, ``s1``, ``s2``,
``tl`` and ``th``. None has a default. If all are missing, the
``conductance`` block is reported once. A site whose evergreen trees,
deciduous trees and grass have no area does not need them.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`sites[*].properties.land_cover.evetr.sfr <evetrproperties.sfr>`, :input:option:`sites[*].properties.land_cover.dectr.sfr <dectrproperties.sfr>`, :input:option:`sites[*].properties.land_cover.grass.sfr <grassproperties.sfr>`, :input:option:`sites[*].properties.conductance <siteproperties.conductance>` (11 settings)

.. _validation-rule-land-cover-sum-kernel:

Surface fractions sum to one
----------------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``land_cover_sum_kernel``

The seven surface fractions (``sfr``) of a site must sum to 1. Only a
difference that computer rounding can cause (up to 0.000001) is accepted. When
the difference is no more than 0.0001, the message gives the corrected value
for one surface. All-zero, non-finite or out-of-range fractions are also
blocking errors.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`, :term:`land_cover.all_fractions_zero`, :term:`land_cover.fraction_drift`, :term:`land_cover.fraction_sum`, :term:`value.not_finite`, :term:`value.out_of_range`, :term:`value.wrong_type`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>` (7 settings)

.. _validation-rule-site-scheme-scalars-present:

Usable scheme site values
-------------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``site_scheme_scalars_present``

*Applies when:* always; range checks only where the scheme reads the scalar.

Refuse scheme-gated site scalars the engine cannot use.

``z0m_in`` and ``zdm_in`` (read with fixed momentum roughness or a
roughness sublayer method other than HF08), ``lambda_c`` (DyOHM storage
heat), ``pipecapacity`` and ``runofftowater`` (non-water surfaces and their
drainage to open water), ``n_buildings`` and ``h_std`` (where the
roughness sublayer can run), ``temperature_air_annual_mean`` (STEBBS, or
any storage heat method other than OHM and building-only DyOHM) and
``temperature_air_month_mean_diffmax`` (STEBBS or implicit EHC) must be
finite numbers within range where they are read, and must not be NaN or
infinite anywhere.

- ``lambda_c``, ``n_buildings``, ``h_std`` and the two air temperatures
  take their model defaults when omitted.
- For ``storage_heat`` ``dyohm`` and ``dyohm_building``,
  ``dyohm_storage_inputs`` checks ``lambda_c`` and requires a strictly
  positive value.
- Missing or null ``z0m_in``, ``zdm_in``, ``pipecapacity`` or
  ``runofftowater`` values are reported by ``site_required_scheme_fields``.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`, :term:`value.not_finite`, :term:`value.out_of_range`, :term:`value.wrong_type`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics <model.physics>` (5 settings), :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>` (7 settings), :input:option:`sites[*].properties.lambda_c <siteproperties.lambda_c>`, :input:option:`sites[*].properties.h_std <siteproperties.h_std>`, :input:option:`sites[*].properties.n_buildings <siteproperties.n_buildings>`, :input:option:`sites[*].properties.temperature_air_annual_mean <siteproperties.temperature_air_annual_mean>`, :input:option:`sites[*].properties.temperature_air_month_mean_diffmax <siteproperties.temperature_air_month_mean_diffmax>`, :input:option:`sites[*].properties.pipecapacity <siteproperties.pipecapacity>`, :input:option:`sites[*].properties.runofftowater <siteproperties.runofftowater>`, :input:option:`sites[*].properties.z0m_in <siteproperties.z0m_in>`, :input:option:`sites[*].properties.zdm_in <siteproperties.zdm_in>`

.. _validation-rule-water-distribution-routing:

Water routing between surfaces
------------------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``water_distribution_routing``

*Applies when:* always; the sum of the shares where sfr > 0.

Check each surface's within-grid water routing (``waterdist``).

A supplied block may route only to the destinations its surface owns;
each supplied fraction is finite in [0, 1]. On an active surface
(``sfr > 0``) every owning destination is present and they sum to 1.0;
on an inactive one the sum is free. The water surface takes no block. An
explicit zero on a destination the surface does not own is accepted, as on
load, and an omitted block takes the model's defaults.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`land_cover.water_routing`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>` (61 settings)

.. _validation-rule-storage-capacity-present:

Water storage capacity
----------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.` :bdg-secondary-line:`run-ready; Also checks forcing data, run period, or backend availability.`  Rule ID: ``storage_capacity_present``

*Applies when:* A surface has an area (sfr > 0), and its drain_eq is 1 (not water) or evapmethod is 1.

Require the water storage capacity of a surface where the run needs it.

``store_cap`` is needed with drainage equation 1 (``drain_eq: 1``, not of
water), and of every surface with an area under the Rutter evaporation
scheme. Without it the model takes ``store_max``, so one of the two must be
given. Otherwise neither is needed. A file without them can be loaded, but
not run.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.evapmethod <modelphysics.evapmethod>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>` (27 settings)

.. _validation-rule-building-facet-water-agree:

Building and layer water values agree
-------------------------------------

.. container:: rulebook-meta

   :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`  Rule ID: ``building_facet_water_agree``

*Applies when:* EHC storage heat with SPARTACUS radiation and snow off, at sites where bldgs.sfr > 0.

Warn when no roof or wall uses the water values given for the buildings.

When roofs and walls carry the building's water balance, a roof or wall
layer without its own ``state_limit`` or ``wet_threshold`` uses the value
given for ``land_cover.bldgs`` (#2933). Values given for the layers are
kept, ``land_cover.bldgs`` then takes their area-weighted mean, and a
``land_cover.bldgs`` value that no layer uses is reported if it differs
from that mean by more than one part in a million. The run is not stopped.

- Each property is settled alone, and each site alone. There is one
  finding for the property, not one for each layer.
- Where only some layers have a value, the others use the building value
  and nothing is reported.
- Where ``land_cover.bldgs`` has no value, layers without one use its
  schema default. Nothing is reported.
- A value written in the configuration counts as given, even when it equals
  the schema default. Zero is a valid value.
- Where a layer value is negative no mean is taken, and nothing is reported
  about that property.
- The areas are those the model uses: for roofs, the part of
  ``building_frac`` not covered by the layer above; for walls,
  ``4 * building_frac / building_scale`` times the depth of the layer.
- ``soil_store_capacity`` is not shared. For ``land_cover.bldgs`` it is the
  soil beneath the building; for a roof or wall it is water held in the
  layer itself.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`building.facet_water_mismatch`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.net_radiation <modelphysics.net_radiation>`, :input:option:`model.physics.snow_use <modelphysics.snow_use>`, :input:option:`model.physics.storage_heat <modelphysics.storage_heat>`, :input:option:`sites[*].properties.land_cover.bldgs.sfr <bldgsproperties.sfr>`, :input:option:`sites[*].properties.land_cover.bldgs.state_limit <bldgsproperties.state_limit>`, :input:option:`sites[*].properties.land_cover.bldgs.wet_threshold <bldgsproperties.wet_threshold>`, :input:option:`sites[*].properties.vertical_layers <siteproperties.vertical_layers>` (8 settings)

.. _validation-rule-land-cover-parameters-present:

Consistent LAI parameters
-------------------------

.. container:: rulebook-meta

   :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`  Rule ID: ``land_cover_parameters_present``

*Applies when:* active vegetated surfaces (sfr > 0).

Warn when the smallest leaf area is above the largest.

For each evergreen-tree, deciduous-tree or grass surface not switched
off (``sfr`` not zero), warns when ``lai_min`` exceeds ``lai_max``.

Missing land-cover parameters on active surfaces are errors of the
``land_cover`` rule and are not repeated here.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`value.wrong_order`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>` (9 settings)

.. _validation-rule-drainage-equation:

Drainage equation
-----------------

.. container:: rulebook-meta

   :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`  Rule ID: ``drainage_equation``

*Applies when:* active non-water surfaces (sfr > 0).

Warn when a land surface has no drainage equation.

The drainage equation of a land surface,
``land_cover.<surface>.storage_drain_params.drain_eq``, must be 1, 2 or 3.
With any other number, or when it is left out, water on that surface does
not drain, so evaporation is far too high and runoff far too low. The run
is not stopped.

- A ``drain_eq`` that is left out counts as its schema default, 0.
  ``-999`` counts as any other number.
- Open water and surfaces without area are not looked at.
- A missing or empty ``storage_drain_params``, and a ``drain_eq`` that is
  null or not a whole number, are reported by other checks, not here.
- With ``drain_eq`` 1, 2 or 3 the two coefficients are left to
  ``drainage_coefficients``.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`land_cover.no_drainage_equation`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>` (36 settings)

.. _validation-rule-land-cover-fraction-fix:

Surface fraction rounding fix
-----------------------------

.. container:: rulebook-meta

   :bdg-info:`Advisory; Guidance only. Errors do not block either mode.` :bdg-success-line:`auto-fix; Can apply a unique non-physics fix automatically. Check applied_fix.`  Rule ID: ``land_cover_fraction_fix``

*Applies when:* surface fractions off by no more than 1e-4.

When a site's surface fractions do not sum to 1.0 but the difference is no more
than 1e-4, proposes adding the remainder to the ``sfr`` of the largest surface
whose adjustment does not cross a building- or canopy-fraction threshold, so
that the fractions sum to exactly 1.0.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`land_cover.fraction_drift`, :term:`validator.fix_oscillation`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>` (7 settings)

   :bdg-secondary-line:`May update; YAML paths this rule can change when a fix is applied.` :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>`

.. _validation-rule-macdonald-tree-frontal-area:

Tree frontal area for the MacDonald method
------------------------------------------

.. container:: rulebook-meta

   :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`  Rule ID: ``macdonald_tree_frontal_area``

*Applies when:* roughness_length_momentum is macdonald and frontal_area_index is observed.

Warn where the frontal area index of trees is too large for their cover.

The MacDonald method takes its roughness length from the frontal area
index. A value that stays the same while the trees become few makes a site
with hardly any trees as rough as a wood. The warning fires above three
times the index that ``frontal_area_index: modelled`` gives solid crowns,
1.655 times the fraction of the trees.

- Trees with a fraction of zero are not checked: the model does not read
  their frontal area index.
- A missing, null or non-numeric input is left to its own checks.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`land_cover.frontal_area`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.frontal_area_index <modelphysics.frontal_area_index>`, :input:option:`model.physics.roughness_length_momentum <modelphysics.roughness_length_momentum>`, :input:option:`sites[*].properties.land_cover.evetr.sfr <evetrproperties.sfr>`, :input:option:`sites[*].properties.land_cover.dectr.sfr <dectrproperties.sfr>`, :input:option:`sites[*].properties.land_cover.evetr.fai_evergreen_tree <evetrproperties.fai_evergreen_tree>`, :input:option:`sites[*].properties.land_cover.dectr.fai_deciduous_tree <dectrproperties.fai_deciduous_tree>`
