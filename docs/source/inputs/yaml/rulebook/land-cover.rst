:doc-source: generated
:doc-generator: docs/generate_rulebook_rst.py

.. _validation-rulebook-land-cover:

Land cover checks
=================

Scheduled checks covering ``sites[*].properties.land_cover`` and related surface-level inputs.

.. list-table:: Land cover checks (25 rules)
   :header-rows: 1
   :widths: 28 58 14
   :class: rulebook-table

   * - Rule
     - What it checks
     - Level
   * - :ref:`Biogenic CO2 inputs <validation-rule-biogenic-co2-inputs-present>`
     - Check photosynthesis, respiration and LAI powers above their area thresholds.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Building and tree morphology <validation-rule-morphology>`
     - Check plan fraction, height and frontal area index of buildings and trees.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Building frontal area for RSL <validation-rule-rsl-building-frontal-area>`
     - Require the building frontal area index under the variable RSL method.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Canopy for the forced RSL profile <validation-rule-forced-rsl-canopy>`
     - Refuse the forced RSL profile on a site with no buildings or trees.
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
   * - :ref:`EHC facet and layer inputs <validation-rule-ehc-facet-inputs-present>`
     - Check material layers, exposed facet soil stores and initial temperatures.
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
   * - :ref:`Positive maximum LAI <validation-rule-vegetation-lai-max-positive>`
     - Require a positive finite ``lai_max`` on active vegetated surfaces.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Positive minimum LAI <validation-rule-vegetation-lai-min-positive>`
     - Require LAI above zero where an LAI growth or senescence exponent is negative.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Positive thermal layer values <validation-rule-thermal-layers-positive>`
     - Require a positive ``dz``, ``k`` and ``rho_cp`` in every layer read.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Roughness length of the MacDonald method <validation-rule-macdonald-roughness-length>`
     - Refuse the MacDonald method where it gives a roughness length of zero.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`SPARTACUS inputs <validation-rule-spartacus-inputs-present>`
     - Require finite SPARTACUS inputs and valid stream and vegetation counts.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Surface fractions sum to one <validation-rule-land-cover-sum-kernel>`
     - For each site, sums the surface fractions (``sfr``) under ``properties.land_cover``.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Usable scheme site values <validation-rule-site-scheme-scalars-present>`
     - Refuse scheme-gated site scalars the engine cannot use.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Water routing between surfaces <validation-rule-water-distribution-routing>`
     - Check each surface's within-grid water routing (``waterdist``).
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Snow model inputs <validation-rule-snow-engine-inputs-present>`
     - Require active snow scalars, surface limits and winter wet OHM inputs.
     - :bdg-warning:`Experimental; Errors block public mode and warn in dev mode.`
   * - :ref:`Snow settings present <validation-rule-snow-block-present>`
     - Require snow parameters and a profile where non-water surfaces are active.
     - :bdg-warning:`Experimental; Errors block public mode and warn in dev mode.`
   * - :ref:`Consistent LAI parameters <validation-rule-land-cover-parameters-present>`
     - Warn about inconsistent LAI parameters on vegetated surfaces.
     - :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`
   * - :ref:`Surface fraction rounding fix <validation-rule-land-cover-fraction-fix>` :bdg-success-line:`auto-fix; Can apply a unique non-physics fix automatically. Check applied_fix.`
     - When a site's surface fractions sum to within 1e-4 of 1.0 but not within 1e-6, proposes adding the remainder to the ``sfr`` of the largest surface whose adjustment does not cross a building- or canopy-fraction threshold, so that the fractions sum to exactly 1.0.
     - :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`

.. _validation-rule-biogenic-co2-inputs-present:

Biogenic CO2 inputs
-------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``biogenic_co2_inputs_present``

*Applies when:* Vegetation is present and biogenic CO2 or modelled LAI reads its parameters.

Check photosynthesis, respiration and LAI powers above their area thresholds.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.emissions <modelphysics.emissions>`, :input:option:`model.physics.laimethod <modelphysics.laimethod>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>`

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
- Tree frontal area indices get no geometry warning, since tree crowns
  have no plan-geometry estimate comparable to the building one.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`land_cover.frontal_area`, :term:`value.out_of_range`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`model.physics.frontal_area_index <modelphysics.frontal_area_index>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>`, :input:option:`sites[*].properties.surfacearea <siteproperties.surfacearea>`, :input:option:`sites[*].properties.n_buildings <siteproperties.n_buildings>`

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

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`model.physics.roughness_sublayer <modelphysics.roughness_sublayer>`, :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`sites[*].properties.land_cover.bldgs <landcover.bldgs>`

.. _validation-rule-forced-rsl-canopy:

Canopy for the forced RSL profile
---------------------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``forced_rsl_canopy``

*Applies when:* roughness_sublayer is HF08 (the forced RSL profile).

Refuse the forced RSL profile on a site with no buildings or trees.

The canopy drag length of the RSL profile divides by the plan area index of
buildings and trees, so it has no value where that index is zero.

- The plan area index adds ``bldgs.sfr`` and the tree fractions weighted by
  one minus their porosity.
- A fraction that is null or not a number is left to the land-cover checks.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`scheme.incompatible`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`model.physics.roughness_sublayer <modelphysics.roughness_sublayer>`, :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`sites[*].properties.land_cover.bldgs.sfr <bldgsproperties.sfr>`, :input:option:`sites[*].properties.land_cover.evetr.sfr <evetrproperties.sfr>`, :input:option:`sites[*].properties.land_cover.dectr.sfr <dectrproperties.sfr>`, :input:option:`sites[*].initial_states.dectr.porosity_id <initialstatedectr.porosity_id>`

.. _validation-rule-deciduous-porosity-range:

Deciduous tree porosity limits
------------------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``deciduous_porosity_range``

Check the deciduous-tree porosity range.

``porosity_min_deciduous`` and ``porosity_max_deciduous`` must lie in
[0.1, 0.9], and the minimum must be strictly below the maximum.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`, :term:`value.not_finite`, :term:`value.out_of_range`, :term:`value.wrong_order`, :term:`value.wrong_type`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`sites[*].properties.land_cover.dectr <landcover.dectr>`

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

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`value.out_of_range`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.net_radiation <modelphysics.net_radiation>`, :input:option:`sites[*].properties.spartacus <siteproperties.spartacus>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>`, :input:option:`sites[*].properties.vertical_layers.building_frac <verticallayers.building_frac>`, :input:option:`sites[*].properties.vertical_layers.roofs <verticallayers.roofs>`, :input:option:`sites[*].initial_states.grass.alb_id <initialstategrass.alb_id>`, :input:option:`sites[*].initial_states.grass.lai_id <initialstategrass.lai_id>`, :input:option:`sites[*].initial_states.evetr.alb_id <initialstateevetr.alb_id>`, :input:option:`sites[*].initial_states.evetr.lai_id <initialstateevetr.lai_id>`, :input:option:`sites[*].initial_states.dectr.alb_id <initialstatedectr.alb_id>`, :input:option:`sites[*].initial_states.dectr.lai_id <initialstatedectr.lai_id>`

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

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>`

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

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`sites[*].properties.land_cover.paved.sfr <pavedproperties.sfr>`, :input:option:`sites[*].properties.land_cover.paved.storage_drain_params <pavedproperties.storage_drain_params>`, ``sites[*].properties.land_cover.paved.storedrainprm`` (see :input:option:`paved <landcover.paved>`), :input:option:`sites[*].properties.land_cover.bldgs.sfr <bldgsproperties.sfr>`, :input:option:`sites[*].properties.land_cover.bldgs.storage_drain_params <bldgsproperties.storage_drain_params>`, ``sites[*].properties.land_cover.bldgs.storedrainprm`` (see :input:option:`bldgs <landcover.bldgs>`), :input:option:`sites[*].properties.land_cover.evetr.sfr <evetrproperties.sfr>`, :input:option:`sites[*].properties.land_cover.evetr.storage_drain_params <evetrproperties.storage_drain_params>`, ``sites[*].properties.land_cover.evetr.storedrainprm`` (see :input:option:`evetr <landcover.evetr>`), :input:option:`sites[*].properties.land_cover.dectr.sfr <dectrproperties.sfr>`, :input:option:`sites[*].properties.land_cover.dectr.storage_drain_params <dectrproperties.storage_drain_params>`, ``sites[*].properties.land_cover.dectr.storedrainprm`` (see :input:option:`dectr <landcover.dectr>`), :input:option:`sites[*].properties.land_cover.grass.sfr <grassproperties.sfr>`, :input:option:`sites[*].properties.land_cover.grass.storage_drain_params <grassproperties.storage_drain_params>`, ``sites[*].properties.land_cover.grass.storedrainprm`` (see :input:option:`grass <landcover.grass>`), :input:option:`sites[*].properties.land_cover.bsoil.sfr <bsoilproperties.sfr>`, :input:option:`sites[*].properties.land_cover.bsoil.storage_drain_params <bsoilproperties.storage_drain_params>`, ``sites[*].properties.land_cover.bsoil.storedrainprm`` (see :input:option:`bsoil <landcover.bsoil>`)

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

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`model.physics.storage_heat <modelphysics.storage_heat>`, :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`sites[*].properties.land_cover.bldgs <landcover.bldgs>`, :input:option:`sites[*].properties.lambda_c <siteproperties.lambda_c>`

.. _validation-rule-ehc-facet-inputs-present:

EHC facet and layer inputs
--------------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``ehc_facet_inputs_present``

*Applies when:* EHC active or invalid thermal inputs read by another scheme.

Check material layers, exposed facet soil stores and initial temperatures.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`, :term:`value.not_finite`, :term:`value.out_of_range`, :term:`value.wrong_type`, :term:`vertical_layers.dimension_mismatch`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.storage_heat <modelphysics.storage_heat>`, :input:option:`model.physics.net_radiation <modelphysics.net_radiation>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>`, :input:option:`sites[*].properties.vertical_layers <siteproperties.vertical_layers>`, :input:option:`sites[*].initial_states <site.initial_states>`

.. _validation-rule-land-cover:

Land cover fractions and parameters
-----------------------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``land_cover``

*Applies when:* always (per-site surface scanning runs when land_cover is valid and model.physics is resolved).

Validate land-cover fractions and the parameters of active surfaces.

For each site, the surface fractions (``sfr``) of the seven land-cover
types must sum to 1.0 within tolerance, and every surface with a
nonzero fraction must carry the parameters SUEWS needs to model it.
Biogenic CO2 parameters are required only when the emissions method
enables biogenic CO2.

- Fractions are read as the model builds them: an omitted surface, an
  empty ``{}`` surface or a surface without ``sfr`` contributes the
  model default 1/7, while an explicit ``null`` surface or ``sfr: null``
  contributes nothing.
- A fraction sum within 1e-6 of 1.0 passes; a deviation up to 1e-4 is
  a non-blocking warning that ``--science-fixes apply`` can normalise;
  a larger deviation, or all fractions zero or missing, is an error.
- A required parameter missing from a surface with ``sfr > 0`` is an
  error.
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
  error that needs user input.
- The soil store capacity of a surface with cover must not be negative.
  This applies to the paved, building, evergreen, deciduous, grass and
  bare soil surfaces, not to water, whose soil store is not used.
- With snow on, the soil store that a paved or building surface starts
  with must not exceed the capacity of that surface. ``--science-fixes
  apply`` lowers it to a capacity of at least 10 mm.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`, :term:`initial_state.soil_dry_start`, :term:`land_cover.all_fractions_zero`, :term:`land_cover.fraction_drift`, :term:`land_cover.fraction_sum`, :term:`land_cover.surface_inactive`, :term:`spartacus.lowest_layer_mismatch`, :term:`value.not_finite`, :term:`value.out_of_range`, :term:`value.wrong_type`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`model.physics <model.physics>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>`, :input:option:`sites[*].properties.vertical_layers <siteproperties.vertical_layers>`, :input:option:`sites[*].initial_states <site.initial_states>`

.. _validation-rule-soil-depth-capacity:

Non-zero soil depth
-------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``soil_depth_capacity``

*Applies when:* active non-water surfaces (sfr > 0).

Reject ``soil_depth = 0`` under a positive soil-store capacity.

On an active (``sfr > 0``) non-water surface whose
``soil_store_capacity`` is positive, a zero ``soil_depth`` leaves the
capacity with no soil to hold it.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`land_cover.soil_depth_zero`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>`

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

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.soil_moisture <modelphysics.soil_moisture>`, :input:option:`sites[*].properties.soil_observation <siteproperties.soil_observation>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>`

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

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>`

.. _validation-rule-vegetation-lai-min-positive:

Positive minimum LAI
--------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``vegetation_lai_min_positive``

*Applies when:* modelled LAI on active vegetated surfaces (sfr > 0) with a negative LAI growth or senescence exponent.

Require LAI above zero where an LAI growth or senescence exponent is negative.

When ``lai_power.growth_lai`` or ``lai_power.senescence_lai`` of an active
evergreen-tree, deciduous-tree or grass surface is negative, ``lai_min``
must be above zero. An initial ``lai_id`` below zero is reported too, and
one of zero when ``lai_min`` is not above zero either.

Missing or null exponents, ``lai_min`` and ``lai_id`` are left to the
missing-parameter checks. An initial ``lai_id`` of zero with a positive
``lai_min`` can still stop the run when growth or senescence is under way
on the first day (``gdd_id`` or ``sdd_id`` reaches its base that day).

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`value.out_of_range`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.laimethod <modelphysics.laimethod>`, :input:option:`sites[*].properties.land_cover.evetr.sfr <evetrproperties.sfr>`, :input:option:`sites[*].properties.land_cover.evetr.lai <evetrproperties.lai>`, :input:option:`sites[*].properties.land_cover.dectr.sfr <dectrproperties.sfr>`, :input:option:`sites[*].properties.land_cover.dectr.lai <dectrproperties.lai>`, :input:option:`sites[*].properties.land_cover.grass.sfr <grassproperties.sfr>`, :input:option:`sites[*].properties.land_cover.grass.lai <grassproperties.lai>`, :input:option:`sites[*].initial_states.evetr.lai_id <initialstateevetr.lai_id>`, :input:option:`sites[*].initial_states.dectr.lai_id <initialstatedectr.lai_id>`, :input:option:`sites[*].initial_states.grass.lai_id <initialstategrass.lai_id>`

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

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.storage_heat <modelphysics.storage_heat>`, :input:option:`model.physics.net_radiation <modelphysics.net_radiation>`, :input:option:`model.physics.ehc_surface_coupling <modelphysics.ehc_surface_coupling>`, ``sites[*].properties.land_cover.*.thermal_layers`` (see :input:option:`land_cover <siteproperties.land_cover>`), :input:option:`sites[*].properties.vertical_layers.roofs <verticallayers.roofs>`, :input:option:`sites[*].properties.vertical_layers.walls <verticallayers.walls>`

.. _validation-rule-macdonald-roughness-length:

Roughness length of the MacDonald method
----------------------------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``macdonald_roughness_length``

*Applies when:* roughness_length_momentum is macdonald.

Refuse the MacDonald method where it gives a roughness length of zero.

The method lowers the roughness length towards zero as the building
fraction nears 1 or the frontal area index nears zero. Paved, grass, bare
soil and water surfaces add their own roughness; without them nothing is
left, and the wind profile has no value.

- The porosity of deciduous trees changes with their leaves. The roughness
  length is judged at the porosity they start with and at both limits they
  can reach.
- A missing, null or non-numeric input is left to its own checks.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`scheme.incompatible`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`model.physics.roughness_length_momentum <modelphysics.roughness_length_momentum>`, :input:option:`model.physics.frontal_area_index <modelphysics.frontal_area_index>`, :input:option:`sites[*].properties.surfacearea <siteproperties.surfacearea>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>`, :input:option:`sites[*].initial_states.dectr.porosity_id <initialstatedectr.porosity_id>`, :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`

.. _validation-rule-spartacus-inputs-present:

SPARTACUS inputs
----------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``spartacus_inputs_present``

*Applies when:* SPARTACUS active or non-finite SPARTACUS input.

Require finite SPARTACUS inputs and valid stream and vegetation counts.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`, :term:`field.unknown`, :term:`scheme.unknown_name`, :term:`value.invalid`, :term:`value.not_allowed`, :term:`value.not_finite`, :term:`value.out_of_range`, :term:`value.wrong_type`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.net_radiation <modelphysics.net_radiation>`, :input:option:`sites[*].properties.spartacus <siteproperties.spartacus>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>`

.. _validation-rule-land-cover-sum-kernel:

Surface fractions sum to one
----------------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``land_cover_sum_kernel``

For each site, sums the surface fractions (``sfr``) under
``properties.land_cover``. A total within 1e-6 of 1.0 passes, a total within
1e-4 is a non-blocking warning, and a larger difference is a blocking error.
All-zero, non-finite or out-of-range fractions are also blocking errors.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`, :term:`land_cover.all_fractions_zero`, :term:`land_cover.fraction_drift`, :term:`land_cover.fraction_sum`, :term:`value.not_finite`, :term:`value.out_of_range`, :term:`value.wrong_type`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>`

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

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`model.physics.storage_heat <modelphysics.storage_heat>`, :input:option:`model.physics.roughness_length_momentum <modelphysics.roughness_length_momentum>`, :input:option:`model.physics.roughness_sublayer <modelphysics.roughness_sublayer>`, :input:option:`model.physics.ehc_surface_coupling <modelphysics.ehc_surface_coupling>`, :input:option:`model.physics.stebbs <modelphysics.stebbs>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>`, :input:option:`sites[*].properties.z0m_in <siteproperties.z0m_in>`, :input:option:`sites[*].properties.zdm_in <siteproperties.zdm_in>`, :input:option:`sites[*].properties.lambda_c <siteproperties.lambda_c>`, :input:option:`sites[*].properties.pipecapacity <siteproperties.pipecapacity>`, :input:option:`sites[*].properties.runofftowater <siteproperties.runofftowater>`, :input:option:`sites[*].properties.n_buildings <siteproperties.n_buildings>`, :input:option:`sites[*].properties.h_std <siteproperties.h_std>`, :input:option:`sites[*].properties.temperature_air_annual_mean <siteproperties.temperature_air_annual_mean>`, :input:option:`sites[*].properties.temperature_air_month_mean_diffmax <siteproperties.temperature_air_month_mean_diffmax>`, :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`

.. _validation-rule-water-distribution-routing:

Water routing between surfaces
------------------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``water_distribution_routing``

Check each surface's within-grid water routing (``waterdist``).

A supplied block may route only to the destinations its surface owns;
each supplied fraction is finite in [0, 1]. On an active surface
(``sfr > 0``) every owning destination is present and they sum to 1.0;
on an inactive one the sum may not exceed 1.0. The water surface takes
no block. An explicit zero on a destination the surface does not own is
accepted, as on load, and an omitted block takes the model's defaults.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`land_cover.water_routing`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>`

.. _validation-rule-snow-engine-inputs-present:

Snow model inputs
-----------------

.. container:: rulebook-meta

   :bdg-warning:`Experimental; Errors block public mode and warn in dev mode.`  Rule ID: ``snow_engine_inputs_present``

*Applies when:* snow_use is enabled.

Require active snow scalars, surface limits and winter wet OHM inputs.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`model.physics.snow_use <modelphysics.snow_use>`, :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.storage_heat <modelphysics.storage_heat>`, :input:option:`sites[*].properties.snow <siteproperties.snow>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>`

.. _validation-rule-snow-block-present:

Snow settings present
---------------------

.. container:: rulebook-meta

   :bdg-warning:`Experimental; Errors block public mode and warn in dev mode.`  Rule ID: ``snow_block_present``

*Applies when:* snow_use is enabled.

Require snow parameters and a profile where non-water surfaces are active.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`model.physics.snow_use <modelphysics.snow_use>`, :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`sites[*].properties.snow <siteproperties.snow>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>`

.. _validation-rule-land-cover-parameters-present:

Consistent LAI parameters
-------------------------

.. container:: rulebook-meta

   :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`  Rule ID: ``land_cover_parameters_present``

*Applies when:* active vegetated surfaces (sfr > 0).

Warn about inconsistent LAI parameters on vegetated surfaces.

For each evergreen-tree, deciduous-tree or grass surface not switched
off (``sfr`` not zero), warns when ``lai_min`` exceeds ``lai_max`` or
``base_temperature`` exceeds ``gdd_full``.

Missing land-cover parameters on active surfaces are errors of the
``land_cover`` rule and are not repeated here.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`value.wrong_order`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>`

.. _validation-rule-land-cover-fraction-fix:

Surface fraction rounding fix
-----------------------------

.. container:: rulebook-meta

   :bdg-info:`Advisory; Guidance only. Errors do not block either mode.` :bdg-success-line:`auto-fix; Can apply a unique non-physics fix automatically. Check applied_fix.`  Rule ID: ``land_cover_fraction_fix``

*Applies when:* land-cover sum drift within 1e-4.

When a site's surface fractions sum to within 1e-4 of 1.0 but not within 1e-6,
proposes adding the remainder to the ``sfr`` of the largest surface whose
adjustment does not cross a building- or canopy-fraction threshold, so that the
fractions sum to exactly 1.0.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`land_cover.fraction_drift`, :term:`validator.fix_oscillation`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>`

   :bdg-secondary-line:`May update; YAML paths this rule can change when a fix is applied.` :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>`
