:doc-source: generated
:doc-generator: docs/generate_rulebook_rst.py

.. _validation-rulebook-building:

Building and STEBBS checks
==========================

Scheduled checks covering ``sites[*].properties.building_archetype`` and ``sites[*].properties.stebbs``.

.. list-table:: Building and STEBBS checks (26 rules)
   :header-rows: 1
   :widths: 28 58 14
   :class: rulebook-table

   * - Rule
     - What it checks
     - Level
   * - :ref:`Building envelope layers <validation-rule-building-envelope-layers>`
     - Check the layers that ``building_archetype.envelope`` gives.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Building radiation properties <validation-rule-archetype-properties>`
     - Validate the radiation properties of the building archetype.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Building slab from the envelope <validation-rule-envelope-building-slab>`
     - Check what the envelope gives for the slab of the building.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Complete ten-minute profiles <validation-rule-stebbs-ten-minute-profiles-complete>`
     - Require a finite number for all 144 steps of both days of each profile that is read.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Daylight control settings <validation-rule-daylight-control>`
     - Validate the STEBBS daylight-control switch.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`EHC facet and layer inputs <validation-rule-ehc-facet-inputs-present>`
     - Check material layers, exposed facet soil stores and initial temperatures.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Heat capacity outside the insulation <validation-rule-stebbs-outer-capacity-share>`
     - Refuse a calculated share of heat capacity that is not between 0 and 1.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Heating and cooling setpoints <validation-rule-setpoint>`
     - Validate the heating and cooling setpoint configuration.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Hot water flow profile <validation-rule-stebbs-props>`
     - Validate the STEBBS hot-water flow profile.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Internal window shading <validation-rule-internal-shading>`
     - Validate the STEBBS internal window-shading controls.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Material inputs for heat capacity <validation-rule-rcmethod>`
     - Validate building-material inputs for the STEBBS capacitance option.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Occupancy and metabolism <validation-rule-occupants-metabolism>`
     - Check that occupancy and the metabolism profile agree.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Positive thermal layer values <validation-rule-thermal-layers-positive>`
     - Require a positive ``dz``, ``k`` and ``rho_cp`` in every layer read.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - Require every STEBBS and building archetype input that the selected options read.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`SPARTACUS geometry <validation-rule-spartacus-geometry>`
     - Check the layer boundaries, the content of each layer and the canopy.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`STEBBS blocks present <validation-rule-stebbs-blocks-present>`
     - Require a ``stebbs`` and a ``building_archetype`` block at every site.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Ten-minute profile time keys <validation-rule-ten-minute-profile-keys>`
     - Require unambiguous 10-minute step keys even in inactive profiles.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Uniform wall and roof layers <validation-rule-same-surface-property-uniform>`
     - Require the same albedo or emissivity in all wall or roof layers and the archetype.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Building and tree heights agree <validation-rule-building-tree-heights-agree>`
     - Warn when the heights given for the same buildings, or trees, do not match.
     - :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`
   * - :ref:`Building envelope not used by the run <validation-rule-building-envelope-unused>`
     - Tell the user when the run does not use ``building_archetype.envelope``.
     - :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`
   * - :ref:`Clear unused setpoint inputs <validation-rule-setpoint-cleanup>` :bdg-primary-line:`suggest; Can propose a fix. Applied only with --accept or --science-fixes apply.`
     - When STEBBS is active, removes the setpoint inputs the selected ``model.physics.stebbs.setpoint`` option does not use: with ``scheduled`` it proposes nulling the scalar ``setpoint_temperature_heating_air`` and ``setpoint_temperature_cooling_air``; with ``constant`` or ``dependent`` it proposes nulling the corresponding ``profile_setpoint_temperature_*`` profiles.
     - :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`
   * - :ref:`External heat capacity fix <validation-rule-rcmethod-capacity-fix>` :bdg-primary-line:`suggest; Can propose a fix. Applied only with --accept or --science-fixes apply.`
     - When STEBBS is active and ``model.physics.stebbs.capacitance`` is ``default``, proposes setting the archetype's external heat-capacity fractions of roof and wall, ``fraction_heat_capacity_roof_external`` and ``fraction_heat_capacity_wall_external``, to 0.5.
     - :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`
   * - :ref:`Facet albedos not checked <validation-rule-same-albedo>`
     - Advise when facet albedos are not checked against the archetype.
     - :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`
   * - :ref:`Facet emissivities not checked <validation-rule-same-emissivity>`
     - Advise when facet emissivities are not checked against the archetype.
     - :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`
   * - :ref:`Roof and wall layers agree with the envelope <validation-rule-envelope-facet-layers-agree>`
     - Warn when the envelope replaces thermal layers given for a roof or wall.
     - :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`
   * - :ref:`Unused window or external-wall inputs <validation-rule-wwr-wall-window-cleanup>` :bdg-primary-line:`suggest; Can propose a fix. Applied only with --accept or --science-fixes apply.`
     - When STEBBS is active, reads each site's ``building_archetype.ratio_window_to_wall``.
     - :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`

.. _validation-rule-building-envelope-layers:

Building envelope layers
------------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``building_envelope_layers``

*Applies when:* sites that give building_archetype.envelope.

Check the layers that ``building_archetype.envelope`` gives.

Every layer gives its thickness, conductivity, density and specific heat
capacity, all above zero. Internal mass gives its density and specific heat
capacity, both above zero. With EHC storage heat and SPARTACUS radiation,
``wall_by_height`` and ``roof_by_height`` have one entry for each vertical
layer. An element with more than one layer marked as insulation gives a
warning.

- No other scheme reads the lists by height, so their length does not matter
  there.
- No scheme reads the mark for insulation yet, so the run goes ahead.
- Where the run takes thermal layers from the envelope, numbers from which none
  can be computed, such as a thickness of 1e300, are an error as well.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`building.envelope_height_mismatch`, :term:`building.several_insulation_layers`, :term:`value.out_of_range`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.net_radiation <modelphysics.net_radiation>`, :input:option:`model.physics.storage_heat <modelphysics.storage_heat>`, :input:option:`sites[*].properties.building_archetype <siteproperties.building_archetype>` (6 settings), :input:option:`sites[*].properties.vertical_layers.nlayer <verticallayers.nlayer>`

.. _validation-rule-archetype-properties:

Building radiation properties
-----------------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``archetype_properties``

*Applies when:* STEBBS active.

Validate the radiation properties of the building archetype.

Applies when STEBBS is active. For the wall and the
roof of each site's ``building_archetype``, the external reflectivity,
absorptivity and transmissivity must sum to 1. A reflectivity or
transmissivity that is left out takes the model's default. A wall or roof
without its absorptivity, or with a null value, is left to
``stebbs_required_parameters``.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`building.facet_radiation_sum`, :term:`field.missing`, :term:`field.needed_by_scheme`, :term:`value.not_finite`, :term:`value.out_of_range`, :term:`value.wrong_type`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.stebbs.enabled <stebbsphysics.enabled>`, :input:option:`sites[*].properties.building_archetype <siteproperties.building_archetype>` (6 settings)

.. _validation-rule-envelope-building-slab:

Building slab from the envelope
-------------------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``envelope_building_slab``

*Applies when:* EHC storage heat without SPARTACUS radiation, at sites with buildings that give the wall or the roof in building_archetype.envelope.

Check what the envelope gives for the slab of the building.

With EHC storage heat and no SPARTACUS radiation, the model solves heat
conduction through one five-layer slab for the whole building. Where
``building_archetype.envelope`` gives the layers of both the wall and the
roof, the slab is derived from them (#3320), and
``land_cover.bldgs.thermal_layers`` can be left out. Values given there that
differ by more than one part in a million are not used, and the validator
warns.

The slab weights the wall by ``area_wall_external / area_footprint`` of
``building_archetype``. An area that is left out, or not a number above zero, is
an error.

- A site without buildings keeps its ``land_cover.bldgs.thermal_layers``.
- Where the envelope gives only one of the wall and the roof, the run keeps
  ``land_cover.bldgs.thermal_layers``, and the validator names what is missing.
- Wall and roof are each cut into five layers. Their first layers act in
  parallel, and so do the second ones and so on. The heat capacity per building
  plan area does not change. The cuts are those with which the daily heat flux
  and the steady heat loss come closest to the wall and the roof added up.
- Numbers from which no slab can be computed, such as a thickness of 1e300, are
  an error at the envelope.
- ``wall_by_height`` and ``roof_by_height`` are not used for the slab.
- ``area_wall_external`` includes the windows. The whole of it counts as wall.
- A list that is missing, too short or holds a value that is no number is not
  compared.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`building.envelope_incomplete`, :term:`building.slab_layers_mismatch`, :term:`field.needed_by_scheme`, :term:`value.out_of_range`, :term:`value.wrong_type`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.net_radiation <modelphysics.net_radiation>`, :input:option:`model.physics.storage_heat <modelphysics.storage_heat>`, :input:option:`sites[*].properties.land_cover.bldgs.sfr <bldgsproperties.sfr>`, :input:option:`sites[*].properties.land_cover.bldgs.thermal_layers.dz <thermallayers.dz>`, :input:option:`sites[*].properties.land_cover.bldgs.thermal_layers.k <thermallayers.k>`, :input:option:`sites[*].properties.land_cover.bldgs.thermal_layers.rho_cp <thermallayers.rho_cp>`, :input:option:`sites[*].properties.building_archetype <siteproperties.building_archetype>` (10 settings)

.. _validation-rule-stebbs-ten-minute-profiles-complete:

Complete ten-minute profiles
----------------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``stebbs_ten_minute_profiles_complete``

*Applies when:* STEBBS active.

Require a finite number for all 144 steps of both days of each profile that is read.

A supplied non-null profile that is not a mapping (such as ``[]``) is
reported here once. An explicit ``null`` profile is left to
``stebbs_required_parameters``, and any non-mapping scheduled setpoint
profile to ``setpoint``, so each malformed container gives one finding.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`, :term:`field.unknown`, :term:`profile.bad_keys`, :term:`profile.incomplete`, :term:`scheme.unknown_name`, :term:`value.invalid`, :term:`value.not_allowed`, :term:`value.not_finite`, :term:`value.out_of_range`, :term:`value.wrong_type`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.stebbs.enabled <stebbsphysics.enabled>`, :input:option:`model.physics.stebbs.setpoint <stebbsphysics.setpoint>`, :input:option:`sites[*].properties.building_archetype <siteproperties.building_archetype>` (6 settings), :input:option:`sites[*].properties.stebbs.profile_appliance.working_day <tenminuteprofile.working_day>`, :input:option:`sites[*].properties.stebbs.profile_appliance.holiday <tenminuteprofile.holiday>`, :input:option:`sites[*].properties.stebbs.profile_flow_hot_water.working_day <tenminuteprofile.working_day>`, :input:option:`sites[*].properties.stebbs.profile_flow_hot_water.holiday <tenminuteprofile.holiday>`

.. _validation-rule-daylight-control:

Daylight control settings
-------------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``daylight_control``

*Applies when:* STEBBS active.

Validate the STEBBS daylight-control switch.

Applies when STEBBS is active. When set,
``daylight_control`` must be 0 (off) or 1 (on); when it is 1,
``threshold_lighting_illuminance`` must be provided. An unset switch is
not reported by this rule.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`, :term:`value.not_allowed`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.stebbs.enabled <stebbsphysics.enabled>`, :input:option:`sites[*].properties.stebbs.daylight_control <stebbsproperties.daylight_control>`, :input:option:`sites[*].properties.stebbs.threshold_lighting_illuminance <stebbsproperties.threshold_lighting_illuminance>`

.. _validation-rule-ehc-facet-inputs-present:

EHC facet and layer inputs
--------------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``ehc_facet_inputs_present``

*Applies when:* always. The boundary temperature (``tin``) check applies at each site with ``storage_heat: ehc`` and ``ehc_surface_coupling: explicit``. Check the land covers with area. With SPARTACUS, check each roof and wall in place of the lumped building, including roofs with no exposed area. A restart still reads this boundary from the configuration.

Check material layers, exposed facet soil stores and initial temperatures.

A surface whose thermal layers are read by the chosen storage heat scheme must
have all three lists: thickness (``dz``), conductivity (``k``) and heat capacity
(``rho_cp``). A missing list is an error. ``ehc`` and ``dyohm`` read them for
every surface, ``dyohm_building`` for ``bldgs`` only and ``stebbs`` for every
surface except ``bldgs``. Under ``dyohm`` and ``dyohm_building``,
``dyohm_storage_inputs`` reports the lists of ``bldgs``. The lists of a roof
or wall, and those of ``bldgs`` with ``ehc`` without SPARTACUS, can be left out
where the run takes them from ``building_archetype.envelope``.

A null temperature is an error where its field needs a value.

When explicit EHC needs a boundary temperature (``tin``), supply a temperature
in degrees Celsius. The missing value flag ``-999`` is an error, just like ``null``.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`, :term:`value.not_finite`, :term:`value.out_of_range`, :term:`value.wrong_type`, :term:`vertical_layers.dimension_mismatch`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.ehc_surface_coupling <modelphysics.ehc_surface_coupling>`, :input:option:`model.physics.net_radiation <modelphysics.net_radiation>`, :input:option:`model.physics.storage_heat <modelphysics.storage_heat>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>` (28 settings), :input:option:`sites[*].properties.vertical_layers <siteproperties.vertical_layers>` (9 settings), :input:option:`sites[*].properties.building_archetype <siteproperties.building_archetype>` (16 settings), :input:option:`sites[*].initial_states <site.initial_states>` (27 settings)

.. _validation-rule-stebbs-outer-capacity-share:

Heat capacity outside the insulation
------------------------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``stebbs_outer_capacity_share``

*Applies when:* STEBBS on and ``capacitance: parameterise``.

Refuse a calculated share of heat capacity that is not between 0 and 1.

With ``capacitance: parameterise``, the model calculates which share of the
heat capacity of the walls and of the roof lies outside the insulation. Each
share must lie between 0 and 1.

- The model stops with code 102 when a share is 0 or less, or 1 or more. The
  check repeats the formula of the model (``calculate_x1``).
- A thin outer layer that conducts well, such as 3 mm of aluminium, gives a
  share below 0. A thick outer layer, or a thin concrete wall without
  insulation, gives a share above 1.
- Another check reports a value that is missing, zero or negative.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`stebbs.capacity_share_out_of_range`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.stebbs.capacitance <stebbsphysics.capacitance>`, :input:option:`model.physics.stebbs.enabled <stebbsphysics.enabled>`, :input:option:`sites[*].properties.building_archetype <siteproperties.building_archetype>` (14 settings)

.. _validation-rule-setpoint:

Heating and cooling setpoints
-----------------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``setpoint``

*Applies when:* STEBBS active.

Validate the heating and cooling setpoint configuration.

Applies when STEBBS is active. The inputs checked
depend on the STEBBS ``setpoint`` option.

- With ``setpoint: constant`` or ``setpoint: dependent``,
  ``setpoint_temperature_heating_air`` and
  ``setpoint_temperature_cooling_air`` must be set in each site's
  ``building_archetype``, each where the maximum power of its system is
  above zero.
- With ``setpoint: scheduled``, require heating and cooling profile mappings.
  The profile completeness rule checks their days and slots. Warn
  for finite heating values >= 30.0 degC and cooling values <= 15.0 degC.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`, :term:`stebbs.setpoint_unusual`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`model.physics.stebbs.enabled <stebbsphysics.enabled>`, :input:option:`model.physics.stebbs.setpoint <stebbsphysics.setpoint>`, :input:option:`sites[*].properties.building_archetype <siteproperties.building_archetype>` (7 settings), :input:option:`sites[*].properties.stebbs.max_power_cooling_system_air <stebbsproperties.max_power_cooling_system_air>`

.. _validation-rule-stebbs-props:

Hot water flow profile
----------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``stebbs_props``

*Applies when:* STEBBS active.

Validate the STEBBS hot-water flow profile.

Applies when STEBBS is active. Every step of ``profile_flow_hot_water`` in
the ``working_day`` and ``holiday`` profiles must be a number from 0 to 1:
the share of ``rate_flow_hot_water`` that flows during that step. Null and
missing steps are left to ``stebbs_ten_minute_profiles_complete``.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`value.not_finite`, :term:`value.out_of_range`, :term:`value.wrong_type`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.stebbs.enabled <stebbsphysics.enabled>`, :input:option:`sites[*].properties.stebbs.profile_flow_hot_water.working_day <tenminuteprofile.working_day>`, :input:option:`sites[*].properties.stebbs.profile_flow_hot_water.holiday <tenminuteprofile.holiday>`

.. _validation-rule-internal-shading:

Internal window shading
-----------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``internal_shading``

*Applies when:* STEBBS active.

Validate the STEBBS internal window-shading controls.

Applies when STEBBS is active. When set,
``internal_shading`` must be 0, 1 or 2, and the shading inputs the
selected mode needs (``reduction_factor_shading``,
``temperature_threshold_shading`` and ``radiation_threshold_shading``)
must be set and within bounds, checked with the same invariant the data
model applies.
An unset mode is not reported by this rule.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`, :term:`value.not_allowed`, :term:`value.not_finite`, :term:`value.out_of_range`, :term:`value.wrong_type`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.stebbs.enabled <stebbsphysics.enabled>`, :input:option:`sites[*].properties.stebbs.internal_shading <stebbsproperties.internal_shading>`, :input:option:`sites[*].properties.stebbs.radiation_threshold_shading <stebbsproperties.radiation_threshold_shading>`, :input:option:`sites[*].properties.stebbs.reduction_factor_shading <stebbsproperties.reduction_factor_shading>`, :input:option:`sites[*].properties.stebbs.temperature_threshold_shading <stebbsproperties.temperature_threshold_shading>`

.. _validation-rule-rcmethod:

Material inputs for heat capacity
---------------------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``rcmethod``

*Applies when:* STEBBS enabled.

Validate building-material inputs for the STEBBS capacitance option.

Applies when STEBBS is enabled. With ``capacitance: provided``, the outer
heat-capacity fraction of the roof and of the wall must be provided and
lie strictly between 0 and 1. With ``capacitance: parameterise``, the outer
layer thickness, conductivity, density and specific heat capacity of the
roof and wall must be provided and non-null, and the values that will be
used are listed for review.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`, :term:`stebbs.facet_parameters_used`, :term:`value.not_finite`, :term:`value.out_of_range`, :term:`value.wrong_type`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.stebbs.capacitance <stebbsphysics.capacitance>`, :input:option:`model.physics.stebbs.enabled <stebbsphysics.enabled>`, :input:option:`sites[*].properties.building_archetype <siteproperties.building_archetype>` (10 settings)

.. _validation-rule-occupants-metabolism:

Occupancy and metabolism
------------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``occupants_metabolism``

*Applies when:* STEBBS active.

Check that occupancy and the metabolism profile agree.

Applies when STEBBS is active. When a site's
``building_archetype.occupants`` is 0, every step of
``profile_metabolism`` in the ``working_day`` and ``holiday`` profiles
must be 0. A profile that is left out takes the model's default, which is
not 0. Null and missing steps are left to
``stebbs_ten_minute_profiles_complete``.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`stebbs.metabolism_without_occupants`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.stebbs.enabled <stebbsphysics.enabled>`, :input:option:`sites[*].properties.building_archetype.occupants <archetypeproperties.occupants>`, :input:option:`sites[*].properties.building_archetype.profile_metabolism.working_day <tenminuteprofile.working_day>`, :input:option:`sites[*].properties.building_archetype.profile_metabolism.holiday <tenminuteprofile.holiday>`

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
- With EHC, a roof, a wall or ``bldgs`` whose layers the run takes from
  ``building_archetype.envelope`` is not judged by its own lists. Whether a
  list has five numbers is still checked (``ehc_facet_inputs_present``).
- Anywhere else, ``-999`` is refused like any other non-positive value.
- With explicit EHC surface coupling the model gives no error for such a
  layer, but the layer is refused there too. With SPARTACUS radiation, a bad
  layer in ``water`` can keep the run from ever ending.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`value.out_of_range`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.ehc_surface_coupling <modelphysics.ehc_surface_coupling>`, :input:option:`model.physics.net_radiation <modelphysics.net_radiation>`, :input:option:`model.physics.storage_heat <modelphysics.storage_heat>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>` (22 settings), :input:option:`sites[*].properties.building_archetype <siteproperties.building_archetype>` (16 settings), :input:option:`sites[*].properties.vertical_layers <siteproperties.vertical_layers>` (6 settings)

.. _validation-rule-stebbs-required-parameters:

Required STEBBS inputs
----------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``stebbs_required_parameters``

*Applies when:* STEBBS active.

Require every STEBBS and building archetype input that the selected options read.

A missing setpoint, shading input, outer layer, provided heat capacity
fraction or lighting threshold is reported by the rule of that option.

Whether most inputs of the walls and the windows are read depends on
``ratio_window_to_wall``. Without a usable ratio they are not asked for. The
efficiency of a heating or cooling system, and its setpoint, are needed where
the maximum power of that system is above zero.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.stebbs.capacitance <stebbsphysics.capacitance>`, :input:option:`model.physics.stebbs.enabled <stebbsphysics.enabled>`, :input:option:`sites[*].properties.building_archetype <siteproperties.building_archetype>` (47 settings), :input:option:`sites[*].properties.stebbs <siteproperties.stebbs>` (48 settings)

.. _validation-rule-spartacus-geometry:

SPARTACUS geometry
------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``spartacus_geometry``

*Applies when:* SPARTACUS active; bldgh where bldgs.sfr > 0, archetype_height with STEBBS on, and the height of a tree against the top of the layers where its sfr > 0.

Check the layer boundaries, the content of each layer and the canopy.

In ``vertical_layers``, ``height`` must start at 0, and each boundary must
lie above the one before it. No entry of ``veg_frac`` may be below 0
(#3081). In every SPARTACUS layer that contains buildings (``building_frac``
above 0), ``building_scale`` must be above zero. In every layer that
contains vegetation (``veg_frac`` above 0), ``veg_scale`` must be above
zero (#3148). ``bldgh`` and the heights of trees must fit below the top of the
layers where the site has buildings or those trees (``sfr`` above 0), and
``archetype_height`` wherever STEBBS is on. The building and vegetation fractions of
a layer must not exceed 1 together, and vegetation must reach the lowest
layer and end at the layer that holds the tallest tree. A tree that the site
does not have counts for this only while it ends within the layers.

- EHC storage heat without SPARTACUS does not read these arrays.
- A null, a text that is no number or an array of the wrong length is left
  to ``vertical_layer_dimensions``.
- An array that is left out is not judged; ``layer_inputs_present`` asks for
  it where the run needs it.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`spartacus.fraction_sum`, :term:`spartacus.ground_veg_missing`, :term:`spartacus.height_exceeds_domain`, :term:`spartacus.veg_above_canopy`, :term:`value.out_of_range`, :term:`value.wrong_order`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.net_radiation <modelphysics.net_radiation>`, :input:option:`model.physics.stebbs.enabled <stebbsphysics.enabled>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>` (6 settings), :input:option:`sites[*].properties.building_archetype.archetype_height <archetypeproperties.archetype_height>`, :input:option:`sites[*].properties.vertical_layers <siteproperties.vertical_layers>` (6 settings)

.. _validation-rule-stebbs-blocks-present:

STEBBS blocks present
---------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``stebbs_blocks_present``

*Applies when:* STEBBS active, or implicit EHC reads the initial indoor temperature.

Require a ``stebbs`` and a ``building_archetype`` block at every site.

When STEBBS is off but the EHC storage heat scheme uses the indoor air
temperature as its boundary, every site needs a ``stebbs`` block whose
initial indoor air temperature is a finite number.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`, :term:`value.not_finite`, :term:`value.out_of_range`, :term:`value.wrong_type`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.stebbs.enabled <stebbsphysics.enabled>`, :input:option:`model.physics.ehc_surface_coupling <modelphysics.ehc_surface_coupling>`, :input:option:`model.physics.storage_heat <modelphysics.storage_heat>`, :input:option:`sites[*].properties.building_archetype <siteproperties.building_archetype>`, :input:option:`sites[*].properties.stebbs.temperature_air_indoor_initial <stebbsproperties.temperature_air_indoor_initial>`

.. _validation-rule-ten-minute-profile-keys:

Ten-minute profile time keys
----------------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``ten_minute_profile_keys``

Require unambiguous 10-minute step keys even in inactive profiles.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`profile.bad_keys`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.stebbs.enabled <stebbsphysics.enabled>`, :input:option:`model.physics.stebbs.setpoint <stebbsphysics.setpoint>`, :input:option:`sites[*].properties.building_archetype <siteproperties.building_archetype>` (6 settings), :input:option:`sites[*].properties.stebbs.profile_appliance.working_day <tenminuteprofile.working_day>`, :input:option:`sites[*].properties.stebbs.profile_appliance.holiday <tenminuteprofile.holiday>`, :input:option:`sites[*].properties.stebbs.profile_flow_hot_water.working_day <tenminuteprofile.working_day>`, :input:option:`sites[*].properties.stebbs.profile_flow_hot_water.holiday <tenminuteprofile.holiday>`

.. _validation-rule-same-surface-property-uniform:

Uniform wall and roof layers
----------------------------

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``same_surface_property_uniform``

*Applies when:* STEBBS active and a same-surface switch enabled.

Require the same albedo or emissivity in all wall or roof layers and the archetype.

For each ``same_albedo_*`` or ``same_emissivity_*`` switch that is on, there
are layers, and all that have a value have the same one, which equals the
external reflectivity or emissivity of the wall or roof in the building
archetype. A missing archetype value that the run needs is left to
``stebbs_required_parameters``. ``layer_inputs_present`` asks for a value, or a
list of layers, that is missing and that the run needs.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`building.same_value_archetype_differs`, :term:`building.same_value_layers_differ`, :term:`building.same_value_no_layers`, :term:`field.missing`, :term:`field.needed_by_scheme`, :term:`value.not_finite`, :term:`value.out_of_range`, :term:`value.wrong_type`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics <model.physics>` (7 settings), :input:option:`sites[*].properties.land_cover.bldgs.sfr <bldgsproperties.sfr>`, :input:option:`sites[*].properties.building_archetype <siteproperties.building_archetype>` (5 settings), :input:option:`sites[*].properties.vertical_layers.roofs.*.alb <rooflayer.alb>`, :input:option:`sites[*].properties.vertical_layers.roofs.*.emis <rooflayer.emis>`, :input:option:`sites[*].properties.vertical_layers.walls.*.alb <walllayer.alb>`, :input:option:`sites[*].properties.vertical_layers.walls.*.emis <walllayer.emis>`

.. _validation-rule-building-tree-heights-agree:

Building and tree heights agree
-------------------------------

.. container:: rulebook-meta

   :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`  Rule ID: ``building_tree_heights_agree``

*Applies when:* per site and per comparison: bldgh against vertical_layers where bldgs.sfr > 0 under SPARTACUS radiation or EHC storage heat; bldgh against archetype_height where bldgs.sfr > 0 with STEBBS on; each tree height (dectr, evetr) with sfr > 0 against the vegetated layers under SPARTACUS radiation.

Warn when the heights given for the same buildings, or trees, do not match.

The heights a configuration gives for the same buildings, and for the
same trees, must match (#2931). The validator warns when the building
height ``land_cover.bldgs.bldgh`` differs from the mean building height
implied by ``vertical_layers``,
``sum(building_frac[i] * (height[i+1] - height[i])) / building_frac[0]``,
or, with STEBBS on, from ``building_archetype.archetype_height``. It also
warns when a tree height is above the top of the highest vertical layer
that holds vegetation (``veg_frac`` > 0). Values within 1e-6 m count as
equal; there is no other tolerance. No value is changed, and the run is
not stopped.

- A null or ``-999`` entry in ``vertical_layers.height`` or
  ``building_frac``, arrays of mismatched length, or ``building_frac[0]``
  not above 0 leave the building profile uncompared. A missing, ``-999`` or
  non-positive ``archetype_height``, ``bldgh`` or tree height leaves that
  comparison out.
- The tree comparison is left out when no layer holds vegetation:
  ``spartacus.lowest_layer_mismatch`` reports a ``veg_frac`` of zeros. It is
  also left out when the tree is above the whole domain
  (``spartacus_geometry`` reports that).
  Trees below the vegetated layers are reported by ``spartacus_geometry``.
- Where a field holds a value it never allows (a wrong type, a null or a
  number, such as a null in ``building_frac`` or a ``bldgh`` of -999), the
  whole rule waits for that site until the value is corrected. An error
  that depends on other fields or on the scheme (such as arrays of
  mismatched length) does not hold the rule back.
- An omitted ``archetype_height`` or ``vertical_layers`` array is not compared.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`building.height_archetype_mismatch`, :term:`building.height_profile_mismatch`, :term:`spartacus.tree_above_vegetation`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.stebbs.enabled <stebbsphysics.enabled>`, :input:option:`model.physics.net_radiation <modelphysics.net_radiation>`, :input:option:`model.physics.storage_heat <modelphysics.storage_heat>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>` (6 settings), :input:option:`sites[*].properties.building_archetype.archetype_height <archetypeproperties.archetype_height>`, :input:option:`sites[*].properties.vertical_layers.building_frac <verticallayers.building_frac>`, :input:option:`sites[*].properties.vertical_layers.height <verticallayers.height>`, :input:option:`sites[*].properties.vertical_layers.veg_frac <verticallayers.veg_frac>`

.. _validation-rule-building-envelope-unused:

Building envelope not used by the run
-------------------------------------

.. container:: rulebook-meta

   :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`  Rule ID: ``building_envelope_unused``

*Applies when:* sites that give building_archetype.envelope.

Tell the user when the run does not use ``building_archetype.envelope``.

This is so when no scheme chosen for the run reads an element that the block
gives. The run goes ahead with the thermal inputs given elsewhere.

- EHC storage heat reads the roof and the wall, with SPARTACUS radiation also
  by height. No scheme reads the other elements yet.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.unused_value`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.net_radiation <modelphysics.net_radiation>`, :input:option:`model.physics.storage_heat <modelphysics.storage_heat>`, :input:option:`sites[*].properties.building_archetype <siteproperties.building_archetype>` (8 settings)

.. _validation-rule-setpoint-cleanup:

Clear unused setpoint inputs
----------------------------

.. container:: rulebook-meta

   :bdg-info:`Advisory; Guidance only. Errors do not block either mode.` :bdg-primary-line:`suggest; Can propose a fix. Applied only with --accept or --science-fixes apply.`  Rule ID: ``setpoint_cleanup``

*Applies when:* STEBBS active with unused setpoint scalars or profiles.

When STEBBS is active, removes the setpoint inputs the selected
``model.physics.stebbs.setpoint`` option does not use: with ``scheduled`` it
proposes nulling the scalar ``setpoint_temperature_heating_air`` and
``setpoint_temperature_cooling_air``; with ``constant`` or ``dependent`` it
proposes nulling the corresponding ``profile_setpoint_temperature_*`` profiles.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.unused_value`, :term:`validator.fix_oscillation`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.stebbs.enabled <stebbsphysics.enabled>`, :input:option:`model.physics.stebbs.setpoint <stebbsphysics.setpoint>`, :input:option:`sites[*].properties.building_archetype <siteproperties.building_archetype>` (6 settings)

   :bdg-secondary-line:`May update; YAML paths this rule can change when a fix is applied.` :input:option:`sites[*].properties.building_archetype <siteproperties.building_archetype>`

.. _validation-rule-rcmethod-capacity-fix:

External heat capacity fix
--------------------------

.. container:: rulebook-meta

   :bdg-info:`Advisory; Guidance only. Errors do not block either mode.` :bdg-primary-line:`suggest; Can propose a fix. Applied only with --accept or --science-fixes apply.`  Rule ID: ``rcmethod_capacity_fix``

*Applies when:* STEBBS active and capacitance is default.

When STEBBS is active and ``model.physics.stebbs.capacitance`` is ``default``,
proposes setting the archetype's external heat-capacity fractions of roof and
wall, ``fraction_heat_capacity_roof_external`` and
``fraction_heat_capacity_wall_external``, to 0.5.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.omitted`, :term:`field.unused_value`, :term:`validator.fix_oscillation`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.stebbs.capacitance <stebbsphysics.capacitance>`, :input:option:`model.physics.stebbs.enabled <stebbsphysics.enabled>`, :input:option:`sites[*].properties.building_archetype.fraction_heat_capacity_roof_external <archetypeproperties.fraction_heat_capacity_roof_external>`, :input:option:`sites[*].properties.building_archetype.fraction_heat_capacity_wall_external <archetypeproperties.fraction_heat_capacity_wall_external>`

   :bdg-secondary-line:`May update; YAML paths this rule can change when a fix is applied.` :input:option:`sites[*].properties.building_archetype <siteproperties.building_archetype>`

.. _validation-rule-same-albedo:

Facet albedos not checked
-------------------------

.. container:: rulebook-meta

   :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`  Rule ID: ``same_albedo``

*Applies when:* STEBBS enabled.

Advise when facet albedos are not checked against the archetype.

Applies when STEBBS is enabled. When ``same_albedo_wall`` (or
``same_albedo_roof``) is ``disabled``, each site receives an advisory listing the
vertical-layer wall (or roof) albedos and the archetype's external
reflectivity, because their consistency is then not checked.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`building.same_value_unchecked`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.stebbs.enabled <stebbsphysics.enabled>`, :input:option:`model.physics.stebbs.same_albedo_roof <stebbsphysics.same_albedo_roof>`, :input:option:`model.physics.stebbs.same_albedo_wall <stebbsphysics.same_albedo_wall>`, :input:option:`sites[*].properties.building_archetype.reflectivity_roof_external <archetypeproperties.reflectivity_roof_external>`, :input:option:`sites[*].properties.building_archetype.reflectivity_wall_external <archetypeproperties.reflectivity_wall_external>`, :input:option:`sites[*].properties.vertical_layers.roofs.*.alb <rooflayer.alb>`, :input:option:`sites[*].properties.vertical_layers.walls.*.alb <walllayer.alb>`

.. _validation-rule-same-emissivity:

Facet emissivities not checked
------------------------------

.. container:: rulebook-meta

   :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`  Rule ID: ``same_emissivity``

*Applies when:* STEBBS enabled.

Advise when facet emissivities are not checked against the archetype.

Applies when STEBBS is enabled. When ``same_emissivity_wall`` (or
``same_emissivity_roof``) is ``disabled``, each site receives an advisory listing
the vertical-layer wall (or roof) emissivities and the archetype's
external emissivity, because their consistency is then not checked.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`building.same_value_unchecked`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.stebbs.enabled <stebbsphysics.enabled>`, :input:option:`model.physics.stebbs.same_emissivity_roof <stebbsphysics.same_emissivity_roof>`, :input:option:`model.physics.stebbs.same_emissivity_wall <stebbsphysics.same_emissivity_wall>`, :input:option:`sites[*].properties.building_archetype.emissivity_roof_external <archetypeproperties.emissivity_roof_external>`, :input:option:`sites[*].properties.building_archetype.emissivity_wall_external <archetypeproperties.emissivity_wall_external>`, :input:option:`sites[*].properties.vertical_layers.roofs.*.emis <rooflayer.emis>`, :input:option:`sites[*].properties.vertical_layers.walls.*.emis <walllayer.emis>`

.. _validation-rule-envelope-facet-layers-agree:

Roof and wall layers agree with the envelope
--------------------------------------------

.. container:: rulebook-meta

   :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`  Rule ID: ``envelope_facet_layers_agree``

*Applies when:* EHC storage heat with SPARTACUS radiation, at sites that give building_archetype.envelope.

Warn when the envelope replaces thermal layers given for a roof or wall.

With EHC storage heat and SPARTACUS radiation, the model solves heat
conduction through the five ``thermal_layers`` of every roof and wall in
``vertical_layers``. Where ``building_archetype.envelope`` gives the layers of
the roof or the wall, the five are derived from them (#3319), and the
``thermal_layers`` in ``vertical_layers`` can be left out. Values given there
that differ by more than one part in a million are not used, and the validator
warns. The run is not stopped.

- There is one finding for the roofs and one for the walls, which names the
  layers of ``vertical_layers`` concerned.
- ``wall_by_height`` and ``roof_by_height`` give each height its own layers.
  They take the place of ``wall`` and ``roof``.
- With up to five layers, every boundary between them is kept, and the layers
  that resolve the daily heat wave least are cut into thinner ones. With more,
  neighbouring layers are merged first, those whose merging changes the daily
  heat flux least. Total resistance and heat capacity do not change.
- Where the envelope does not give the roof, or the wall, ``vertical_layers``
  is used and nothing is reported.
- A list that is missing, too short or holds a value that is no number is not
  compared.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`building.facet_layers_mismatch`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.net_radiation <modelphysics.net_radiation>`, :input:option:`model.physics.storage_heat <modelphysics.storage_heat>`, :input:option:`sites[*].properties.building_archetype <siteproperties.building_archetype>` (16 settings), :input:option:`sites[*].properties.vertical_layers <siteproperties.vertical_layers>` (6 settings)

.. _validation-rule-wwr-wall-window-cleanup:

Unused window or external-wall inputs
-------------------------------------

.. container:: rulebook-meta

   :bdg-info:`Advisory; Guidance only. Errors do not block either mode.` :bdg-primary-line:`suggest; Can propose a fix. Applied only with --accept or --science-fixes apply.`  Rule ID: ``wwr_wall_window_cleanup``

*Applies when:* STEBBS active with WWR == 0 or WWR == 1.

When STEBBS is active, reads each site's
``building_archetype.ratio_window_to_wall``. At 0 it proposes nulling the
window properties; at 1 it proposes nulling the external-wall properties,
except the wall thickness, density and specific heat capacity when
``capacitance`` is ``parameterise``, which still reads them. A ratio of 1
together with ``same_albedo_wall`` or ``same_emissivity_wall`` set to
``enabled`` is a blocking contradiction, and no fixes are applied.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.unused_value`, :term:`validator.fix_oscillation`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.stebbs.capacitance <stebbsphysics.capacitance>`, :input:option:`model.physics.stebbs.enabled <stebbsphysics.enabled>`, :input:option:`model.physics.stebbs.same_albedo_wall <stebbsphysics.same_albedo_wall>`, :input:option:`model.physics.stebbs.same_emissivity_wall <stebbsphysics.same_emissivity_wall>`, :input:option:`sites[*].properties.building_archetype <siteproperties.building_archetype>` (19 settings), :input:option:`sites[*].properties.stebbs.convection_coefficient_wall_external <stebbsproperties.convection_coefficient_wall_external>`, :input:option:`sites[*].properties.stebbs.convection_coefficient_wall_internal <stebbsproperties.convection_coefficient_wall_internal>`, :input:option:`sites[*].properties.stebbs.convection_coefficient_window_external <stebbsproperties.convection_coefficient_window_external>`, :input:option:`sites[*].properties.stebbs.convection_coefficient_window_internal <stebbsproperties.convection_coefficient_window_internal>`

   :bdg-secondary-line:`May update; YAML paths this rule can change when a fix is applied.` :input:option:`sites[*].properties.building_archetype <siteproperties.building_archetype>`, :input:option:`sites[*].properties.stebbs <siteproperties.stebbs>`
