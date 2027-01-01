:doc-source: generated
:doc-generator: docs/generate_rulebook_rst.py

.. _validation-problem-codes:

Problem codes
=============

Every finding in a validation report carries one of the 105
lowercase ``domain.problem`` codes below (for example ``field.missing``).
Prefixes are grouped by topic below for easier browsing. The shared code
:term:`validator.rule_failed` can be emitted if any rule fails to run,
and :term:`validator.check_passed` is a passing marker rather than an error.

.. grid:: 1 2 3 3
   :gutter: 2
   :class-container: rulebook-domain-index

   .. grid-item::

      **File and configuration**

      - :ref:`document <validation-codes-document>`
      - :ref:`config <validation-codes-config>`

   .. grid-item::

      **Field and value**

      - :ref:`field <validation-codes-field>`
      - :ref:`value <validation-codes-value>`
      - :ref:`scheme <validation-codes-scheme>`
      - :ref:`profile <validation-codes-profile>`

   .. grid-item::

      **Run, forcing and output**

      - :ref:`forcing <validation-codes-forcing>`
      - :ref:`output <validation-codes-output>`
      - :ref:`run <validation-codes-run>`
      - :ref:`runtime <validation-codes-runtime>`

   .. grid-item::

      **Site and surface**

      - :ref:`site <validation-codes-site>`
      - :ref:`geography <validation-codes-geography>`
      - :ref:`land_cover <validation-codes-land-cover>`
      - :ref:`irrigation <validation-codes-irrigation>`
      - :ref:`soil_observation <validation-codes-soil-observation>`
      - :ref:`initial_state <validation-codes-initial-state>`
      - :ref:`vertical_layers <validation-codes-vertical-layers>`

   .. grid-item::

      **Building and radiation**

      - :ref:`building <validation-codes-building>`
      - :ref:`spartacus <validation-codes-spartacus>`
      - :ref:`stebbs <validation-codes-stebbs>`

   .. grid-item::

      **Validator operation**

      - :ref:`validator <validation-codes-validator>`

File and configuration codes
----------------------------

.. _validation-codes-document:

``document`` codes
~~~~~~~~~~~~~~~~~~

.. glossary::

   document.invalid
      Configuration document fails structural document-level constraints (such as duplicate YAML keys or disallowed graph aliases).

      *Reported by:* :ref:`Disallowed YAML document features <validation-rule-invalid-document>`

   document.normalisation_failed
      Configuration document could not be normalised to the current schema representation.

      *Reported by:* :ref:`Configuration form not recognised <validation-rule-normalisation-error>`

   document.not_found
      Configuration file path does not exist or cannot be located.

      *Reported by:* :ref:`Configuration file not found <validation-rule-file-not-found>`

   document.not_mapping
      Top-level YAML configuration document is not a key-value mapping.

      *Reported by:* :ref:`YAML top level not a mapping <validation-rule-yaml-not-mapping>`

   document.schema_older
      Configuration declares an older schema version that requires migration or compatibility handling.

      *Reported by:* :ref:`Older schema converted <validation-rule-schema-converted>`

   document.schema_unsupported
      Configuration declares a schema version unsupported by this validator.

      *Reported by:* :ref:`Unsupported schema version <validation-rule-schema-version>`

   document.unreadable
      Configuration file could not be read or decoded as UTF-8 text.

      *Reported by:* :ref:`Configuration file unreadable <validation-rule-read-error>`

   document.yaml_syntax
      Configuration file contains invalid YAML syntax.

      *Reported by:* :ref:`Invalid YAML syntax <validation-rule-yaml-parse-error>`

.. _validation-codes-config:

``config`` codes
~~~~~~~~~~~~~~~~

.. glossary::

   config.invalid_state
      Configuration fails a cross-field or model-level consistency invariant.

      *Reported by:* :ref:`Inconsistent in-memory configuration <validation-rule-invalid-model-state>`

   config.unavailable
      Validated configuration model could not be constructed for readiness or runtime checks.

      *Reported by:* :ref:`Configuration completeness <validation-rule-schema-completeness>`, :ref:`Field types and value limits <validation-rule-pydantic-model>`, :ref:`Restart and streaming output settings <validation-rule-restart-readiness>`

      *Related settings:* :input:option:`model.control.forcing.timestamp_reference <forcingcontrol.timestamp_reference>`, :input:option:`model.control.output <modelcontrol.output>`, :input:option:`model.control.tstep <modelcontrol.tstep>`

Field and value codes
---------------------

.. _validation-codes-field:

``field`` codes
~~~~~~~~~~~~~~~

.. glossary::

   field.legacy_name
      Configuration uses a retired or legacy parameter name instead of the current canonical name.

      *Reported by:* :ref:`Configuration completeness <validation-rule-schema-completeness>`

   field.missing
      Required configuration field read in every run is absent or null.

      *Reported by:* 54 rules. Use ``yaml_path`` and ``rule_id`` in your report to jump directly to the field and rule.

      .. dropdown:: Show all 54 reporting rules

         :ref:`Anthropogenic emission inputs <validation-rule-anthropogenic-emission-inputs-present>`, :ref:`Area, radiation, soil, height and leaf area inputs <validation-rule-surface-inputs-present>`, :ref:`Biogenic CO2 inputs <validation-rule-biogenic-co2-inputs-present>`, :ref:`Building frontal area for RSL <validation-rule-rsl-building-frontal-area>`, :ref:`Building radiation properties <validation-rule-archetype-properties>`, :ref:`Compatible physics options <validation-rule-option-dependencies>`, :ref:`Complete ten-minute profiles <validation-rule-stebbs-ten-minute-profiles-complete>`, :ref:`Configuration completeness <validation-rule-schema-completeness>`, :ref:`Daylight control settings <validation-rule-daylight-control>`, :ref:`Daylight saving dates <validation-rule-dls-schedule-mismatch>`, :ref:`Deciduous tree porosity limits <validation-rule-deciduous-porosity-range>`, :ref:`Drainage coefficients <validation-rule-drainage-coefficients>`, :ref:`Drainage settings present <validation-rule-drainage-blocks-present>`, :ref:`DyOHM building inputs <validation-rule-dyohm-storage-inputs>`, :ref:`EHC facet and layer inputs <validation-rule-ehc-facet-inputs-present>`, :ref:`Empty values read by active schemes <validation-rule-active-scheme-nulls>`, :ref:`Errors against an older schema <validation-rule-older-schema-validation>`, :ref:`Field types and value limits <validation-rule-pydantic-model>`, :ref:`Forcing measurement height <validation-rule-forcing-height>`, :ref:`Heat, population and traffic inputs <validation-rule-anthropogenic-heat-inputs-present>`, :ref:`Heating and cooling setpoints <validation-rule-setpoint>`, :ref:`Initial snow state limits <validation-rule-snow-initial-states-range>`, :ref:`Inputs of roofs, walls and vertical layers <validation-rule-layer-inputs-present>`, :ref:`Internal window shading <validation-rule-internal-shading>`, :ref:`Invalid field value <validation-rule-invalid-field-value>`, :ref:`Invalid profile time keys <validation-rule-profile-key-error>`, :ref:`Irrigation season window <validation-rule-irrigation>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Malformed sites section <validation-rule-site-structure>`, :ref:`Material inputs for heat capacity <validation-rule-rcmethod>`, :ref:`Metabolism, vehicle and CO2 values <validation-rule-co2-parameters-present>`, :ref:`OHM coefficients <validation-rule-ohm-coefficients-present>`, :ref:`Physics options not left empty <validation-rule-critical-physics-nulls>`, :ref:`Physics scheme fields set <validation-rule-physics-scheme-fields-present>`, :ref:`Positive maximum LAI <validation-rule-vegetation-lai-max-positive>`, :ref:`Required physics options <validation-rule-physics-params>`, :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`, :ref:`Required value left empty <validation-rule-non-null-value-error>`, :ref:`Site fields needed by schemes <validation-rule-site-required-scheme-fields>`, :ref:`Site location <validation-rule-geographic>`, :ref:`Snow model inputs <validation-rule-snow-engine-inputs-present>`, :ref:`Snow parameter limits <validation-rule-snow-parameter-order>`, :ref:`Snow settings present <validation-rule-snow-block-present>`, :ref:`SPARTACUS inputs <validation-rule-spartacus-inputs-present>`, :ref:`STEBBS blocks present <validation-rule-stebbs-blocks-present>`, :ref:`Surface conductance parameters <validation-rule-conductance-parameters-present>`, :ref:`Surface fractions sum to one <validation-rule-land-cover-sum-kernel>`, :ref:`Uniform wall and roof layers <validation-rule-same-surface-property-uniform>`, :ref:`Unsupported schema version <validation-rule-schema-version>`, :ref:`Usable irrigation inputs <validation-rule-irrigation-engine-inputs-present>`, :ref:`Usable scheme site values <validation-rule-site-scheme-scalars-present>`, :ref:`Vegetation albedo limits <validation-rule-vegetation-albedo-range>`, :ref:`Vertical layer dimensions <validation-rule-vertical-layer-dimensions>`, :ref:`Water storage capacity <validation-rule-storage-capacity-present>`

   field.needed_by_scheme
      Configuration field required by an active physics or model option is absent or null.

      *Reported by:* 55 rules. Use ``yaml_path`` and ``rule_id`` in your report to jump directly to the field and rule.

      .. dropdown:: Show all 55 reporting rules

         :ref:`Anthropogenic emission inputs <validation-rule-anthropogenic-emission-inputs-present>`, :ref:`Area, radiation, soil, height and leaf area inputs <validation-rule-surface-inputs-present>`, :ref:`Biogenic CO2 inputs <validation-rule-biogenic-co2-inputs-present>`, :ref:`Building frontal area for RSL <validation-rule-rsl-building-frontal-area>`, :ref:`Building radiation properties <validation-rule-archetype-properties>`, :ref:`Building slab from the envelope <validation-rule-envelope-building-slab>`, :ref:`Compatible physics options <validation-rule-option-dependencies>`, :ref:`Complete hourly profiles <validation-rule-hourly-profile-complete>`, :ref:`Complete ten-minute profiles <validation-rule-stebbs-ten-minute-profiles-complete>`, :ref:`Configuration completeness <validation-rule-schema-completeness>`, :ref:`Daylight control settings <validation-rule-daylight-control>`, :ref:`Daylight saving dates <validation-rule-dls-schedule-mismatch>`, :ref:`Deciduous tree porosity limits <validation-rule-deciduous-porosity-range>`, :ref:`Drainage coefficients <validation-rule-drainage-coefficients>`, :ref:`Drainage settings present <validation-rule-drainage-blocks-present>`, :ref:`DyOHM building inputs <validation-rule-dyohm-storage-inputs>`, :ref:`EHC facet and layer inputs <validation-rule-ehc-facet-inputs-present>`, :ref:`Empty values read by active schemes <validation-rule-active-scheme-nulls>`, :ref:`Errors against an older schema <validation-rule-older-schema-validation>`, :ref:`Field types and value limits <validation-rule-pydantic-model>`, :ref:`Forcing measurement height <validation-rule-forcing-height>`, :ref:`Heat, population and traffic inputs <validation-rule-anthropogenic-heat-inputs-present>`, :ref:`Heating and cooling setpoints <validation-rule-setpoint>`, :ref:`Initial snow state limits <validation-rule-snow-initial-states-range>`, :ref:`Inputs of roofs, walls and vertical layers <validation-rule-layer-inputs-present>`, :ref:`Internal window shading <validation-rule-internal-shading>`, :ref:`Invalid field value <validation-rule-invalid-field-value>`, :ref:`Invalid profile time keys <validation-rule-profile-key-error>`, :ref:`Irrigation season window <validation-rule-irrigation>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Malformed sites section <validation-rule-site-structure>`, :ref:`Material inputs for heat capacity <validation-rule-rcmethod>`, :ref:`Metabolism, vehicle and CO2 values <validation-rule-co2-parameters-present>`, :ref:`OHM coefficients <validation-rule-ohm-coefficients-present>`, :ref:`Physics options not left empty <validation-rule-critical-physics-nulls>`, :ref:`Physics scheme fields set <validation-rule-physics-scheme-fields-present>`, :ref:`Positive maximum LAI <validation-rule-vegetation-lai-max-positive>`, :ref:`Required physics options <validation-rule-physics-params>`, :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`, :ref:`Required value left empty <validation-rule-non-null-value-error>`, :ref:`Site fields needed by schemes <validation-rule-site-required-scheme-fields>`, :ref:`Site location <validation-rule-geographic>`, :ref:`Snow model inputs <validation-rule-snow-engine-inputs-present>`, :ref:`Snow parameter limits <validation-rule-snow-parameter-order>`, :ref:`Snow settings present <validation-rule-snow-block-present>`, :ref:`SPARTACUS inputs <validation-rule-spartacus-inputs-present>`, :ref:`STEBBS blocks present <validation-rule-stebbs-blocks-present>`, :ref:`Surface conductance parameters <validation-rule-conductance-parameters-present>`, :ref:`Surface fractions sum to one <validation-rule-land-cover-sum-kernel>`, :ref:`Uniform wall and roof layers <validation-rule-same-surface-property-uniform>`, :ref:`Usable irrigation inputs <validation-rule-irrigation-engine-inputs-present>`, :ref:`Usable scheme site values <validation-rule-site-scheme-scalars-present>`, :ref:`Vegetation albedo limits <validation-rule-vegetation-albedo-range>`, :ref:`Vertical layer dimensions <validation-rule-vertical-layer-dimensions>`, :ref:`Water storage capacity <validation-rule-storage-capacity-present>`

   field.omitted
      Optional or defaulted field was omitted and supplied with its model default or derived value.

      *Reported by:* :ref:`Default value applied <validation-rule-default-applied>`, :ref:`External heat capacity fix <validation-rule-rcmethod-capacity-fix>`, :ref:`Initial soil water store <validation-rule-soilstore-initialisation>`, :ref:`Site time zone from location <validation-rule-dls-timezone-fix>`

   field.spelling_clash
      Configuration specifies two conflicting spellings or aliases for the same parameter.

      *Reported by:* :ref:`Conflicting field spellings <validation-rule-spelling-clash>`, :ref:`Unsupported schema version <validation-rule-schema-version>`

   field.unknown
      Configuration contains an unrecognised field not permitted by the schema.

      *Reported by:* 8 rules. Use ``yaml_path`` and ``rule_id`` in your report to jump directly to the field and rule.

      .. dropdown:: Show all 8 reporting rules

         :ref:`Complete ten-minute profiles <validation-rule-stebbs-ten-minute-profiles-complete>`, :ref:`Configuration completeness <validation-rule-schema-completeness>`, :ref:`Errors against an older schema <validation-rule-older-schema-validation>`, :ref:`Field types and value limits <validation-rule-pydantic-model>`, :ref:`Invalid field value <validation-rule-invalid-field-value>`, :ref:`Physics scheme fields set <validation-rule-physics-scheme-fields-present>`, :ref:`SPARTACUS inputs <validation-rule-spartacus-inputs-present>`, :ref:`Unsupported schema version <validation-rule-schema-version>`

   field.unused_value
      Field carries a value that is unused under the selected model options and can be cleared.

      *Reported by:* :ref:`Building envelope not used by the run <validation-rule-building-envelope-unused>`, :ref:`Clear unused setpoint inputs <validation-rule-setpoint-cleanup>`, :ref:`External heat capacity fix <validation-rule-rcmethod-capacity-fix>`, :ref:`Unused STEBBS and CO2 inputs <validation-rule-disabled-scheme-nullification>`, :ref:`Unused window or external-wall inputs <validation-rule-wwr-wall-window-cleanup>`

      *Related settings:* :input:option:`model.physics.stebbs <modelphysics.stebbs>`, :input:option:`sites[*].properties.anthropogenic_emissions.co2 <anthropogenicemissions.co2>`

.. _validation-codes-value:

``value`` codes
~~~~~~~~~~~~~~~

.. glossary::

   value.invalid
      Parameter value fails a domain validation constraint.

      *Reported by:* 8 rules. Use ``yaml_path`` and ``rule_id`` in your report to jump directly to the field and rule.

      .. dropdown:: Show all 8 reporting rules

         :ref:`Complete ten-minute profiles <validation-rule-stebbs-ten-minute-profiles-complete>`, :ref:`Errors against an older schema <validation-rule-older-schema-validation>`, :ref:`Field types and value limits <validation-rule-pydantic-model>`, :ref:`Invalid field value <validation-rule-invalid-field-value>`, :ref:`Invalid leaf senescence state <validation-rule-senescence-state-error>`, :ref:`Physics scheme fields set <validation-rule-physics-scheme-fields-present>`, :ref:`SPARTACUS inputs <validation-rule-spartacus-inputs-present>`, :ref:`Unsupported schema version <validation-rule-schema-version>`

   value.not_allowed
      Parameter value is not among the allowed discrete values.

      *Reported by:* 12 rules. Use ``yaml_path`` and ``rule_id`` in your report to jump directly to the field and rule.

      .. dropdown:: Show all 12 reporting rules

         :ref:`Complete ten-minute profiles <validation-rule-stebbs-ten-minute-profiles-complete>`, :ref:`Daylight control settings <validation-rule-daylight-control>`, :ref:`Errors against an older schema <validation-rule-older-schema-validation>`, :ref:`Field types and value limits <validation-rule-pydantic-model>`, :ref:`Internal window shading <validation-rule-internal-shading>`, :ref:`Invalid field value <validation-rule-invalid-field-value>`, :ref:`Physics scheme fields set <validation-rule-physics-scheme-fields-present>`, :ref:`SPARTACUS inputs <validation-rule-spartacus-inputs-present>`, :ref:`Traffic rate basis <validation-rule-traffic-rate-basis>`, :ref:`Unsupported schema version <validation-rule-schema-version>`, :ref:`Vertical layer dimensions <validation-rule-vertical-layer-dimensions>`, :ref:`Water use weekdays <validation-rule-irrigation-weekday-flags>`

   value.not_finite
      Numeric parameter value is NaN, infinite, or overflows float range.

      *Reported by:* 31 rules. Use ``yaml_path`` and ``rule_id`` in your report to jump directly to the field and rule.

      .. dropdown:: Show all 31 reporting rules

         :ref:`Anthropogenic emission inputs <validation-rule-anthropogenic-emission-inputs-present>`, :ref:`Building radiation properties <validation-rule-archetype-properties>`, :ref:`Complete hourly profiles <validation-rule-hourly-profile-complete>`, :ref:`Complete ten-minute profiles <validation-rule-stebbs-ten-minute-profiles-complete>`, :ref:`Daylight saving dates <validation-rule-dls-schedule-mismatch>`, :ref:`Deciduous tree porosity limits <validation-rule-deciduous-porosity-range>`, :ref:`Drainage coefficients <validation-rule-drainage-coefficients>`, :ref:`DyOHM building inputs <validation-rule-dyohm-storage-inputs>`, :ref:`EHC facet and layer inputs <validation-rule-ehc-facet-inputs-present>`, :ref:`Field types and value limits <validation-rule-pydantic-model>`, :ref:`Forcing measurement height <validation-rule-forcing-height>`, :ref:`Hot water flow profile <validation-rule-stebbs-props>`, :ref:`Initial snow state limits <validation-rule-snow-initial-states-range>`, :ref:`Internal window shading <validation-rule-internal-shading>`, :ref:`Invalid field value <validation-rule-invalid-field-value>`, :ref:`Irrigation season window <validation-rule-irrigation>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Material inputs for heat capacity <validation-rule-rcmethod>`, :ref:`Physics scheme fields set <validation-rule-physics-scheme-fields-present>`, :ref:`Positive maximum LAI <validation-rule-vegetation-lai-max-positive>`, :ref:`Site location <validation-rule-geographic>`, :ref:`Snow parameter limits <validation-rule-snow-parameter-order>`, :ref:`Soil water and vegetation in a saved state <validation-rule-saved-state-values>`, :ref:`SPARTACUS inputs <validation-rule-spartacus-inputs-present>`, :ref:`STEBBS blocks present <validation-rule-stebbs-blocks-present>`, :ref:`Surface fractions sum to one <validation-rule-land-cover-sum-kernel>`, :ref:`Uniform wall and roof layers <validation-rule-same-surface-property-uniform>`, :ref:`Usable irrigation inputs <validation-rule-irrigation-engine-inputs-present>`, :ref:`Usable scheme site values <validation-rule-site-scheme-scalars-present>`, :ref:`Vegetation albedo limits <validation-rule-vegetation-albedo-range>`, :ref:`Vertical layer dimensions <validation-rule-vertical-layer-dimensions>`

   value.out_of_range
      Numeric or sequence parameter value lies outside its permitted bounds.

      *Reported by:* 40 rules. Use ``yaml_path`` and ``rule_id`` in your report to jump directly to the field and rule.

      .. dropdown:: Show all 40 reporting rules

         :ref:`Anthropogenic emission inputs <validation-rule-anthropogenic-emission-inputs-present>`, :ref:`Building and tree morphology <validation-rule-morphology>`, :ref:`Building envelope layers <validation-rule-building-envelope-layers>`, :ref:`Building radiation properties <validation-rule-archetype-properties>`, :ref:`Building slab from the envelope <validation-rule-envelope-building-slab>`, :ref:`Complete ten-minute profiles <validation-rule-stebbs-ten-minute-profiles-complete>`, :ref:`Daylight saving dates <validation-rule-dls-schedule-mismatch>`, :ref:`Deciduous tree porosity limits <validation-rule-deciduous-porosity-range>`, :ref:`Direct-beam albedo multipliers <validation-rule-spartacus-direct-albedo>`, :ref:`Drainage coefficients <validation-rule-drainage-coefficients>`, :ref:`DyOHM building inputs <validation-rule-dyohm-storage-inputs>`, :ref:`EHC facet and layer inputs <validation-rule-ehc-facet-inputs-present>`, :ref:`Errors against an older schema <validation-rule-older-schema-validation>`, :ref:`Field types and value limits <validation-rule-pydantic-model>`, :ref:`Forcing measurement height <validation-rule-forcing-height>`, :ref:`Hot water flow profile <validation-rule-stebbs-props>`, :ref:`Initial snow state limits <validation-rule-snow-initial-states-range>`, :ref:`Initial soil water store <validation-rule-soilstore-initialisation>`, :ref:`Internal window shading <validation-rule-internal-shading>`, :ref:`Invalid field value <validation-rule-invalid-field-value>`, :ref:`Irrigation season window <validation-rule-irrigation>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Material inputs for heat capacity <validation-rule-rcmethod>`, :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`, :ref:`Physics scheme fields set <validation-rule-physics-scheme-fields-present>`, :ref:`Positive maximum LAI <validation-rule-vegetation-lai-max-positive>`, :ref:`Positive thermal layer values <validation-rule-thermal-layers-positive>`, :ref:`Site location <validation-rule-geographic>`, :ref:`Smallest leaf area with a negative exponent <validation-rule-vegetation-lai-min-positive>`, :ref:`Snow parameter limits <validation-rule-snow-parameter-order>`, :ref:`Soil water and vegetation in a saved state <validation-rule-saved-state-values>`, :ref:`SPARTACUS geometry <validation-rule-spartacus-geometry>`, :ref:`SPARTACUS inputs <validation-rule-spartacus-inputs-present>`, :ref:`STEBBS blocks present <validation-rule-stebbs-blocks-present>`, :ref:`Surface fractions sum to one <validation-rule-land-cover-sum-kernel>`, :ref:`Uniform wall and roof layers <validation-rule-same-surface-property-uniform>`, :ref:`Usable irrigation inputs <validation-rule-irrigation-engine-inputs-present>`, :ref:`Usable scheme site values <validation-rule-site-scheme-scalars-present>`, :ref:`Vegetation albedo limits <validation-rule-vegetation-albedo-range>`, :ref:`Vertical layer dimensions <validation-rule-vertical-layer-dimensions>`

   value.wrong_order
      Paired parameter values violate a required ordering constraint.

      *Reported by:* 8 rules. Use ``yaml_path`` and ``rule_id`` in your report to jump directly to the field and rule.

      .. dropdown:: Show all 8 reporting rules

         :ref:`Consistent LAI parameters <validation-rule-land-cover-parameters-present>`, :ref:`Deciduous tree porosity limits <validation-rule-deciduous-porosity-range>`, :ref:`Forcing height above roughness <validation-rule-forcing-height-above-roughness>`, :ref:`Roughness length below displacement height <validation-rule-roughness-length-order>`, :ref:`Snow parameter limits <validation-rule-snow-parameter-order>`, :ref:`SPARTACUS geometry <validation-rule-spartacus-geometry>`, :ref:`Vegetation albedo limits <validation-rule-vegetation-albedo-range>`, :ref:`Vertical layer dimensions <validation-rule-vertical-layer-dimensions>`

   value.wrong_type
      Parameter value has the wrong data type for its schema field.

      *Reported by:* 37 rules. Use ``yaml_path`` and ``rule_id`` in your report to jump directly to the field and rule.

      .. dropdown:: Show all 37 reporting rules

         :ref:`Anthropogenic emission inputs <validation-rule-anthropogenic-emission-inputs-present>`, :ref:`Building radiation properties <validation-rule-archetype-properties>`, :ref:`Building slab from the envelope <validation-rule-envelope-building-slab>`, :ref:`Complete ten-minute profiles <validation-rule-stebbs-ten-minute-profiles-complete>`, :ref:`Daylight saving dates <validation-rule-dls-schedule-mismatch>`, :ref:`Deciduous tree porosity limits <validation-rule-deciduous-porosity-range>`, :ref:`Drainage coefficients <validation-rule-drainage-coefficients>`, :ref:`DyOHM building inputs <validation-rule-dyohm-storage-inputs>`, :ref:`EHC facet and layer inputs <validation-rule-ehc-facet-inputs-present>`, :ref:`Errors against an older schema <validation-rule-older-schema-validation>`, :ref:`Field types and value limits <validation-rule-pydantic-model>`, :ref:`Forcing measurement height <validation-rule-forcing-height>`, :ref:`Hot water flow profile <validation-rule-stebbs-props>`, :ref:`Initial snow state limits <validation-rule-snow-initial-states-range>`, :ref:`Internal window shading <validation-rule-internal-shading>`, :ref:`Invalid field value <validation-rule-invalid-field-value>`, :ref:`Invalid profile time keys <validation-rule-profile-key-error>`, :ref:`Irrigation season window <validation-rule-irrigation>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Malformed sites section <validation-rule-site-structure>`, :ref:`Material inputs for heat capacity <validation-rule-rcmethod>`, :ref:`Physics options not left empty <validation-rule-critical-physics-nulls>`, :ref:`Physics scheme fields set <validation-rule-physics-scheme-fields-present>`, :ref:`Positive maximum LAI <validation-rule-vegetation-lai-max-positive>`, :ref:`Required physics options <validation-rule-physics-params>`, :ref:`Required value left empty <validation-rule-non-null-value-error>`, :ref:`Site location <validation-rule-geographic>`, :ref:`Snow parameter limits <validation-rule-snow-parameter-order>`, :ref:`SPARTACUS inputs <validation-rule-spartacus-inputs-present>`, :ref:`STEBBS blocks present <validation-rule-stebbs-blocks-present>`, :ref:`Surface fractions sum to one <validation-rule-land-cover-sum-kernel>`, :ref:`Uniform wall and roof layers <validation-rule-same-surface-property-uniform>`, :ref:`Unsupported schema version <validation-rule-schema-version>`, :ref:`Usable irrigation inputs <validation-rule-irrigation-engine-inputs-present>`, :ref:`Usable scheme site values <validation-rule-site-scheme-scalars-present>`, :ref:`Vegetation albedo limits <validation-rule-vegetation-albedo-range>`, :ref:`Vertical layer dimensions <validation-rule-vertical-layer-dimensions>`

.. _validation-codes-scheme:

``scheme`` codes
~~~~~~~~~~~~~~~~

.. glossary::

   scheme.coefficients_mismatch
      Selected option needs coefficients fitted for it, and the usual ones may not be.

      *Reported by:* :ref:`Compatible physics options <validation-rule-option-dependencies>`

   scheme.experimental
      Configuration enables an experimental physics or model scheme.

      *Reported by:* :ref:`Experimental schemes in use <validation-rule-experimental-features>`

      *Related settings:* :input:option:`model.physics.snow_use <modelphysics.snow_use>`, :input:option:`model.physics.stebbs.enabled <stebbsphysics.enabled>`

   scheme.incompatible
      Selected physics or model options are incompatible with each other.

      *Reported by:* :ref:`Canopy for the forced RSL profile <validation-rule-forced-rsl-canopy>`, :ref:`Compatible physics options <validation-rule-option-dependencies>`, :ref:`Roughness length of the MacDonald method <validation-rule-macdonald-roughness-length>`, :ref:`Unsupported schema version <validation-rule-schema-version>`

   scheme.section_empty
      Physics configuration section is empty or missing required scheme selectors.

      *Reported by:* :ref:`Required physics options <validation-rule-physics-params>`

   scheme.unknown_name
      Physics option specifies an unrecognised scheme name or code.

      *Reported by:* 7 rules. Use ``yaml_path`` and ``rule_id`` in your report to jump directly to the field and rule.

      .. dropdown:: Show all 7 reporting rules

         :ref:`Complete ten-minute profiles <validation-rule-stebbs-ten-minute-profiles-complete>`, :ref:`Errors against an older schema <validation-rule-older-schema-validation>`, :ref:`Field types and value limits <validation-rule-pydantic-model>`, :ref:`Invalid field value <validation-rule-invalid-field-value>`, :ref:`Physics scheme fields set <validation-rule-physics-scheme-fields-present>`, :ref:`SPARTACUS inputs <validation-rule-spartacus-inputs-present>`, :ref:`Unsupported schema version <validation-rule-schema-version>`

   scheme.unsuited_site
      Selected option was derived for a kind of site that this one is not.

      *Reported by:* :ref:`Heat roughness option without buildings <validation-rule-heat-roughness-without-buildings>`

      *Related settings:* :input:option:`model.physics.roughness_length_heat <modelphysics.roughness_length_heat>`, :input:option:`sites[*].properties.land_cover.bldgs.sfr <bldgsproperties.sfr>`

.. _validation-codes-profile:

``profile`` codes
~~~~~~~~~~~~~~~~~

.. glossary::

   profile.bad_keys
      Diurnal or sub-hourly profile contains invalid or unrecognised slot keys.

      *Reported by:* :ref:`Complete hourly profiles <validation-rule-hourly-profile-complete>`, :ref:`Complete ten-minute profiles <validation-rule-stebbs-ten-minute-profiles-complete>`, :ref:`Field types and value limits <validation-rule-pydantic-model>`, :ref:`Invalid profile time keys <validation-rule-profile-key-error>`, :ref:`Ten-minute profile time keys <validation-rule-ten-minute-profile-keys>`

   profile.incomplete
      Diurnal or sub-hourly profile is missing required slots, malformed, or contains invalid or prohibited values.

      *Reported by:* :ref:`Complete hourly profiles <validation-rule-hourly-profile-complete>`, :ref:`Complete ten-minute profiles <validation-rule-stebbs-ten-minute-profiles-complete>`, :ref:`Field types and value limits <validation-rule-pydantic-model>`

Run, forcing and output codes
-----------------------------

.. _validation-codes-forcing:

``forcing`` codes
~~~~~~~~~~~~~~~~~

.. glossary::

   forcing.height_below_canopy
      Forcing measurement height lies at or below the urban canopy or displacement height.

      *Reported by:* :ref:`Forcing height above computed roughness <validation-rule-forcing-height-above-computed-roughness>`, :ref:`Forcing measurement height <validation-rule-forcing-height>`

      *Related settings:* :input:option:`sites[*].properties.z <siteproperties.z>`

   forcing.height_unchecked
      Forcing measurement height could not be checked against canopy height from the supplied inputs.

      *Reported by:* :ref:`Forcing measurement height <validation-rule-forcing-height>`

      *Related settings:* :input:option:`sites[*].properties.z <siteproperties.z>`

   forcing.height_unusual
      Forcing measurement height is outside the typical range for the configured canopy.

      *Reported by:* :ref:`Forcing measurement height <validation-rule-forcing-height>`

      *Related settings:* :input:option:`sites[*].properties.z <siteproperties.z>`

   forcing.invalid
      Forcing file reference or forcing data fails structural or content validation.

      *Reported by:* :ref:`Forcing files readable and valid <validation-rule-forcing-data>`

      *Related settings:* :input:option:`model.control.end_time <modelcontrol.end_time>`, :input:option:`model.control.forcing <modelcontrol.forcing>`, :input:option:`model.control.start_time <modelcontrol.start_time>`

   forcing.run_period
      Forcing preparation, run-period coverage, or physics validation failed for the configured simulation period.

      *Reported by:* :ref:`Forcing covers the run period <validation-rule-run-period>`

   forcing.runtime_warning
      Forcing check deferred or issued a non-blocking runtime warning.

      *Reported by:* :ref:`Forcing files readable and valid <validation-rule-forcing-data>`

      *Related settings:* :input:option:`model.control.end_time <modelcontrol.end_time>`, :input:option:`model.control.forcing <modelcontrol.forcing>`, :input:option:`model.control.start_time <modelcontrol.start_time>`

   forcing.sample_lacks_ldown
      Observed incoming longwave radiation is selected with the bundled sample forcing file, which lacks Ldown.

      *Reported by:* :ref:`Observed longwave radiation forcing <validation-rule-net-radiation-observed-ldown-sample-forcing>`

      *Related settings:* :input:option:`model.control.forcing.file <forcingcontrol.file>`, :input:option:`model.physics.net_radiation <modelphysics.net_radiation>`

   forcing.sunshine_at_night
      A forcing file has sunshine in an hour that is night at the site: the mean ``kdown`` of the hour is above 10 W m-2, and the centre of the sun stays more than 0.833 degrees below the horizon for all of it, so between sunset and sunrise. The hours are those of the clock of the file, or its rows if these are longer. Given only with SUEWS_VALIDATOR=graph.

      *Reported by:* :ref:`Forcing files readable and valid <validation-rule-forcing-data>`

      *Related settings:* :input:option:`model.control.forcing.timestamp_reference <forcingcontrol.timestamp_reference>`, :input:option:`sites[*].properties.lat <siteproperties.lat>`, :input:option:`sites[*].properties.lng <siteproperties.lng>`, :input:option:`sites[*].properties.timezone <siteproperties.timezone>`

   forcing.timestep_mismatch
      Forcing data cadence does not match the configured model timestep.

      *Reported by:* :ref:`Forcing files readable and valid <validation-rule-forcing-data>`

      *Related settings:* :input:option:`model.control.forcing <modelcontrol.forcing>`, :input:option:`model.control.tstep <modelcontrol.tstep>`

.. _validation-codes-output:

``output`` codes
~~~~~~~~~~~~~~~~

.. glossary::

   output.frequency_timestep
      Output frequency is not a positive integer multiple of the model timestep.

      *Reported by:* :ref:`Output frequency and timestep <validation-rule-output-frequency-timestep>`

      *Related settings:* :input:option:`model.control.output.freq <outputcontrol.freq>`, :input:option:`model.control.tstep <modelcontrol.tstep>`

   output.provisional_groups
      Output configuration selects provisional variable groups without explicitly enabling include_provisional.

      *Reported by:* :ref:`Provisional output groups <validation-rule-output-provisional-groups>`

      *Related settings:* :input:option:`model.control.output.groups <outputcontrol.groups>`, :input:option:`model.control.output.include_provisional <outputcontrol.include_provisional>`

   output.stream_chunk
      Streaming output chunk configuration is invalid or incompatible with other output settings.

      *Reported by:* :ref:`Output interval and clocks <validation-rule-output-stream-chunk>`

      *Related settings:* :input:option:`model.control.forcing.timestamp_reference <forcingcontrol.timestamp_reference>`, :input:option:`model.control.output <modelcontrol.output>`

   output.timestamp_reference
      Output timestamp reference conflicts with the site timezone or daylight saving configuration.

      *Reported by:* :ref:`Output time zone and daylight saving <validation-rule-output-daylight-timezone>`

      *Related settings:* :input:option:`model.control.output.timestamp_reference <outputcontrol.timestamp_reference>`, :input:option:`sites[*].properties.anthropogenic_emissions <siteproperties.anthropogenic_emissions>`, :input:option:`sites[*].properties.timezone <siteproperties.timezone>`

.. _validation-codes-run:

``run`` codes
~~~~~~~~~~~~~

.. glossary::

   run.bounds_invalid
      Simulation start or end date bounds are malformed or unordered.

      *Reported by:* :ref:`Invalid start or end time <validation-rule-simulation-bounds>`

   run.season_unknown
      Simulation season could not be determined from the configured start date and latitude.

      *Reported by:* :ref:`Start season unknown <validation-rule-seasonal-bounds-unavailable>`

.. _validation-codes-runtime:

``runtime`` codes
~~~~~~~~~~~~~~~~~

.. glossary::

   runtime.backend_unavailable
      Compiled SUEWS execution backend is unavailable in this environment.

      *Reported by:* :ref:`Simulation engine available <validation-rule-backend-readiness>`

   runtime.restart_grid_mismatch
      Checkpoint grid IDs do not match the configured site grid IDs.

      *Reported by:* :ref:`Restart and streaming output settings <validation-rule-restart-readiness>`

   runtime.restart_invalid
      Restart checkpoint, site grid IDs, or runtime preflight checks failed.

      *Reported by:* :ref:`Restart and streaming output settings <validation-rule-restart-readiness>`

Site and surface codes
----------------------

.. _validation-codes-site:

``site`` codes
~~~~~~~~~~~~~~

.. glossary::

   site.duplicate_gridiv
      Two or more configured sites share the same effective gridiv identifier.

      *Reported by:* :ref:`Unique site identifiers <validation-rule-site-gridiv-unique>`

      *Related settings:* :input:option:`sites[*].gridiv <site.gridiv>`

.. _validation-codes-geography:

``geography`` codes
~~~~~~~~~~~~~~~~~~~

.. glossary::

   geography.dls_incomplete
      Daylight saving configuration specifies only one of startdls and enddls.

      *Reported by:* :ref:`Site location <validation-rule-geographic>`

   geography.dls_lookup_unavailable
      Daylight saving schedule lookup could not run for the site coordinates.

      *Reported by:* :ref:`Site location <validation-rule-geographic>`

   geography.dls_schedule_mismatch
      Configured daylight saving dates do not match the expected schedule for the site location and year.

      *Reported by:* :ref:`Daylight saving dates <validation-rule-dls-schedule-mismatch>`

   geography.dls_unsupported_schedule
      Site timezone observes a daylight saving schedule not representable by a single startdls/enddls pair.

      *Reported by:* :ref:`Site location <validation-rule-geographic>`

   geography.timezone_mismatch
      Site UTC timezone offset is inconsistent with the location's standard UTC offset for the simulation year.

      *Reported by:* :ref:`Site time zone from location <validation-rule-dls-timezone-fix>`

.. _validation-codes-land-cover:

``land_cover`` codes
~~~~~~~~~~~~~~~~~~~~

.. glossary::

   land_cover.all_fractions_zero
      All seven land-cover surface fractions are zero or missing.

      *Reported by:* :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Surface fractions sum to one <validation-rule-land-cover-sum-kernel>`

   land_cover.fraction_drift
      Land-cover surface fractions do not sum to 1.0, by so little that a corrected value for one surface is proposed.

      *Reported by:* :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Surface fraction rounding fix <validation-rule-land-cover-fraction-fix>`, :ref:`Surface fractions sum to one <validation-rule-land-cover-sum-kernel>`

   land_cover.fraction_sum
      Land-cover surface fractions do not sum to 1.0.

      *Reported by:* :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Surface fractions sum to one <validation-rule-land-cover-sum-kernel>`

   land_cover.frontal_area
      Frontal area index is inconsistent with building or tree plan geometry.

      *Reported by:* :ref:`Building and tree morphology <validation-rule-morphology>`, :ref:`Tree frontal area for the MacDonald method <validation-rule-macdonald-tree-frontal-area>`

   land_cover.no_drainage_equation
      A surface has no drainage equation, so the water on it does not drain.

      *Reported by:* :ref:`Drainage equation <validation-rule-drainage-equation>`

   land_cover.soil_depth_zero
      Soil depth is zero on an active surface with positive soil store capacity.

      *Reported by:* :ref:`Non-zero soil depth <validation-rule-soil-depth-capacity>`

   land_cover.surface_inactive
      Surface has zero fraction while carrying parameters beyond sfr.

      *Reported by:* :ref:`Land cover fractions and parameters <validation-rule-land-cover>`

   land_cover.water_routing
      Surface water distribution fractions fail routing or sum constraints.

      *Reported by:* :ref:`Water routing between surfaces <validation-rule-water-distribution-routing>`

.. _validation-codes-irrigation:

``irrigation`` codes
~~~~~~~~~~~~~~~~~~~~

.. glossary::

   irrigation.season_unusual
      Irrigation start or end day of year is unusual for the site hemisphere.

      *Reported by:* :ref:`Irrigation season window <validation-rule-irrigation>`

      *Related settings:* :input:option:`model.control.start_time <modelcontrol.start_time>`, :input:option:`model.physics.water_use <modelphysics.water_use>`, :input:option:`sites[*].properties.lat <siteproperties.lat>`

   irrigation.window_incomplete
      Irrigation window specifies only one of ie_start and ie_end.

      *Reported by:* :ref:`Irrigation season window <validation-rule-irrigation>`

      *Related settings:* :input:option:`model.control.start_time <modelcontrol.start_time>`, :input:option:`model.physics.water_use <modelphysics.water_use>`, :input:option:`sites[*].properties.lat <siteproperties.lat>`

.. _validation-codes-soil-observation:

``soil_observation`` codes
~~~~~~~~~~~~~~~~~~~~~~~~~~

.. glossary::

   soil_observation.inconsistent
      Observed soil moisture configuration is internally inconsistent.

      *Reported by:* :ref:`Observed soil moisture coverage <validation-rule-soil-observation-consistency>`

      *Related settings:* :input:option:`model.physics.soil_moisture <modelphysics.soil_moisture>`, :input:option:`sites[*].properties.soil_observation <siteproperties.soil_observation>`

.. _validation-codes-initial-state:

``initial_state`` codes
~~~~~~~~~~~~~~~~~~~~~~~

.. glossary::

   initial_state.albedo_relaxed_bound
      Initial surface albedo lies outside [alb_min, alb_max] while strict initial-state bounds are disabled.

      *Reported by:* :ref:`Vegetation albedo limits <validation-rule-vegetation-albedo-range>`

      *Related settings:* :input:option:`strict_initial_state_bounds <suewsconfig.strict_initial_state_bounds>`

   initial_state.computed_at_run
      Initial state value is computed at run time and need not be supplied manually.

      *Reported by:* :ref:`Initial vegetation albedo set <validation-rule-veg-albedo>`

   initial_state.seasonal_value
      Initial state (LAI, albedo, or temperature) does not match the expected seasonal value for the start date.

      *Reported by:* :ref:`Initial temperatures from climate <validation-rule-initial-state-temperatures>`, :ref:`Seasonal initial LAI and albedo <validation-rule-seasonal-lai-albedo>`

   initial_state.soil_dry_start
      Initial soil water store starts unusually dry relative to soil store capacity.

      *Reported by:* :ref:`Land cover fractions and parameters <validation-rule-land-cover>`

.. _validation-codes-vertical-layers:

``vertical_layers`` codes
~~~~~~~~~~~~~~~~~~~~~~~~~

.. glossary::

   vertical_layers.dimension_mismatch
      Vertical or thermal layer array length does not match the required layer count.

      *Reported by:* :ref:`EHC facet and layer inputs <validation-rule-ehc-facet-inputs-present>`, :ref:`Vertical layer dimensions <validation-rule-vertical-layer-dimensions>`

      *Related settings:* :input:option:`model.physics.ehc_surface_coupling <modelphysics.ehc_surface_coupling>`, :input:option:`model.physics.net_radiation <modelphysics.net_radiation>`, :input:option:`model.physics.storage_heat <modelphysics.storage_heat>`

   vertical_layers.too_many
      Number of vertical layers exceeds the model maximum.

      *Reported by:* :ref:`Field types and value limits <validation-rule-pydantic-model>`, :ref:`Vertical layer dimensions <validation-rule-vertical-layer-dimensions>`

      *Related settings:* :input:option:`model.physics.net_radiation <modelphysics.net_radiation>`, :input:option:`model.physics.storage_heat <modelphysics.storage_heat>`

Building and radiation codes
----------------------------

.. _validation-codes-building:

``building`` codes
~~~~~~~~~~~~~~~~~~

.. glossary::

   building.envelope_height_mismatch
      A list of envelope layers by height does not have one entry for each vertical layer.

      *Reported by:* :ref:`Building envelope layers <validation-rule-building-envelope-layers>`

      *Related settings:* :input:option:`model.physics.net_radiation <modelphysics.net_radiation>`, :input:option:`model.physics.storage_heat <modelphysics.storage_heat>`

   building.envelope_incomplete
      The building envelope gives only one of the wall and the roof, so the slab of the building cannot be derived from it.

      *Reported by:* :ref:`Building slab from the envelope <validation-rule-envelope-building-slab>`

      *Related settings:* :input:option:`model.physics.net_radiation <modelphysics.net_radiation>`, :input:option:`model.physics.storage_heat <modelphysics.storage_heat>`

   building.facet_layers_mismatch
      Thermal layers given for the roofs or walls are not used, because the building envelope gives other ones.

      *Reported by:* :ref:`Roof and wall layers agree with the envelope <validation-rule-envelope-facet-layers-agree>`

      *Related settings:* :input:option:`model.physics.net_radiation <modelphysics.net_radiation>`, :input:option:`model.physics.storage_heat <modelphysics.storage_heat>`

   building.facet_radiation_sum
      Building facet reflectivity, absorptivity, and transmissivity do not sum to 1.0.

      *Reported by:* :ref:`Building radiation properties <validation-rule-archetype-properties>`

      *Related settings:* :input:option:`model.physics.stebbs.enabled <stebbsphysics.enabled>`

   building.facet_water_mismatch
      A water property of the buildings is not used, because every roof and wall layer has its own value and their area-weighted mean differs.

      *Reported by:* :ref:`Building and layer water values agree <validation-rule-building-facet-water-agree>`

      *Related settings:* :input:option:`model.physics.net_radiation <modelphysics.net_radiation>`, :input:option:`model.physics.snow_use <modelphysics.snow_use>`, :input:option:`model.physics.storage_heat <modelphysics.storage_heat>`

   building.height_archetype_mismatch
      Building height differs from the STEBBS building archetype height.

      *Reported by:* :ref:`Building and tree heights agree <validation-rule-building-tree-heights-agree>`

      *Related settings:* :input:option:`model.physics.net_radiation <modelphysics.net_radiation>`, :input:option:`model.physics.stebbs.enabled <stebbsphysics.enabled>`, :input:option:`model.physics.storage_heat <modelphysics.storage_heat>`

   building.height_profile_mismatch
      Building height differs from the mean building height implied by the vertical layer profile.

      *Reported by:* :ref:`Building and tree heights agree <validation-rule-building-tree-heights-agree>`

      *Related settings:* :input:option:`model.physics.net_radiation <modelphysics.net_radiation>`, :input:option:`model.physics.stebbs.enabled <stebbsphysics.enabled>`, :input:option:`model.physics.storage_heat <modelphysics.storage_heat>`

   building.same_value_archetype_differs
      Building archetype facet property differs from the uniform vertical layer value while same-value mode is enabled.

      *Reported by:* :ref:`Uniform wall and roof layers <validation-rule-same-surface-property-uniform>`

      *Related settings:* :input:option:`model.physics.net_radiation <modelphysics.net_radiation>`, :input:option:`model.physics.stebbs <modelphysics.stebbs>`, :input:option:`model.physics.storage_heat <modelphysics.storage_heat>`

   building.same_value_layers_differ
      Vertical layer wall or roof properties are not uniform across layers while same-value mode is enabled.

      *Reported by:* :ref:`Uniform wall and roof layers <validation-rule-same-surface-property-uniform>`

      *Related settings:* :input:option:`model.physics.net_radiation <modelphysics.net_radiation>`, :input:option:`model.physics.stebbs <modelphysics.stebbs>`, :input:option:`model.physics.storage_heat <modelphysics.storage_heat>`

   building.same_value_no_layers
      Same-value facade uniformity check cannot run because no vertical layers with valid property values are configured.

      *Reported by:* :ref:`Uniform wall and roof layers <validation-rule-same-surface-property-uniform>`

      *Related settings:* :input:option:`model.physics.net_radiation <modelphysics.net_radiation>`, :input:option:`model.physics.stebbs <modelphysics.stebbs>`, :input:option:`model.physics.storage_heat <modelphysics.storage_heat>`

   building.same_value_unchecked
      Same-value facade uniformity check was not run because the active scheme or input state leaves it unchecked.

      *Reported by:* :ref:`Facet albedos not checked <validation-rule-same-albedo>`, :ref:`Facet emissivities not checked <validation-rule-same-emissivity>`

      *Related settings:* :input:option:`model.physics.stebbs <modelphysics.stebbs>`

   building.several_insulation_layers
      More than one layer of a building element is marked as insulation.

      *Reported by:* :ref:`Building envelope layers <validation-rule-building-envelope-layers>`

      *Related settings:* :input:option:`model.physics.net_radiation <modelphysics.net_radiation>`, :input:option:`model.physics.storage_heat <modelphysics.storage_heat>`

   building.slab_layers_mismatch
      Thermal layers given for the buildings are not used, because the building envelope gives other ones.

      *Reported by:* :ref:`Building slab from the envelope <validation-rule-envelope-building-slab>`

      *Related settings:* :input:option:`model.physics.net_radiation <modelphysics.net_radiation>`, :input:option:`model.physics.storage_heat <modelphysics.storage_heat>`

.. _validation-codes-spartacus:

``spartacus`` codes
~~~~~~~~~~~~~~~~~~~

.. glossary::

   spartacus.fraction_sum
      SPARTACUS building and vegetation layer fractions exceed 1.0 in a vertical layer.

      *Reported by:* :ref:`SPARTACUS geometry <validation-rule-spartacus-geometry>`

      *Related settings:* :input:option:`model.physics.net_radiation <modelphysics.net_radiation>`, :input:option:`model.physics.stebbs.enabled <stebbsphysics.enabled>`

   spartacus.ground_veg_missing
      SPARTACUS upper layers contain vegetation while the ground-level vegetation fraction is zero.

      *Reported by:* :ref:`SPARTACUS geometry <validation-rule-spartacus-geometry>`

      *Related settings:* :input:option:`model.physics.net_radiation <modelphysics.net_radiation>`, :input:option:`model.physics.stebbs.enabled <stebbsphysics.enabled>`

   spartacus.height_exceeds_domain
      Building or tree height exceeds the top of the SPARTACUS vertical layer domain.

      *Reported by:* :ref:`SPARTACUS geometry <validation-rule-spartacus-geometry>`

      *Related settings:* :input:option:`model.physics.net_radiation <modelphysics.net_radiation>`, :input:option:`model.physics.stebbs.enabled <stebbsphysics.enabled>`

   spartacus.lowest_layer_mismatch
      Lowest SPARTACUS vertical layer fraction does not match the surface plan fraction.

      *Reported by:* :ref:`Land cover fractions and parameters <validation-rule-land-cover>`

   spartacus.tree_above_vegetation
      Tree height lies above the top of the highest SPARTACUS vertical layer that holds vegetation.

      *Reported by:* :ref:`Building and tree heights agree <validation-rule-building-tree-heights-agree>`

      *Related settings:* :input:option:`model.physics.net_radiation <modelphysics.net_radiation>`, :input:option:`model.physics.stebbs.enabled <stebbsphysics.enabled>`, :input:option:`model.physics.storage_heat <modelphysics.storage_heat>`

   spartacus.veg_above_canopy
      SPARTACUS layer contains nonzero vegetation fraction above the tallest configured tree height.

      *Reported by:* :ref:`SPARTACUS geometry <validation-rule-spartacus-geometry>`

      *Related settings:* :input:option:`model.physics.net_radiation <modelphysics.net_radiation>`, :input:option:`model.physics.stebbs.enabled <stebbsphysics.enabled>`

.. _validation-codes-stebbs:

``stebbs`` codes
~~~~~~~~~~~~~~~~

.. glossary::

   stebbs.capacity_share_out_of_range
      The share of the heat capacity of a wall or roof outside the insulation, as the model calculates it, is not between 0 and 1.

      *Reported by:* :ref:`Heat capacity outside the insulation <validation-rule-stebbs-outer-capacity-share>`

      *Related settings:* :input:option:`model.physics.stebbs <modelphysics.stebbs>`

   stebbs.facet_parameters_used
      STEBBS is active alongside supplied facet material parameters that should be reviewed.

      *Reported by:* :ref:`Material inputs for heat capacity <validation-rule-rcmethod>`

      *Related settings:* :input:option:`model.physics.stebbs <modelphysics.stebbs>`

   stebbs.metabolism_without_occupants
      STEBBS metabolism profile is nonzero while building occupant count is zero.

      *Reported by:* :ref:`Occupancy and metabolism <validation-rule-occupants-metabolism>`

      *Related settings:* :input:option:`model.physics.stebbs.enabled <stebbsphysics.enabled>`

   stebbs.setpoint_unusual
      STEBBS heating or cooling setpoint lies outside the typical comfort range.

      *Reported by:* :ref:`Heating and cooling setpoints <validation-rule-setpoint>`

      *Related settings:* :input:option:`model.physics.stebbs <modelphysics.stebbs>`

Validator operation codes
-------------------------

.. _validation-codes-validator:

``validator`` codes
~~~~~~~~~~~~~~~~~~~

.. glossary::

   validator.check_passed
      Validation check completed without reporting a problem.

      *Status:* passing check marker (not an error)

   validator.cleanup_warning
      Validator could not remove a temporary working artefact after a run.

      *Reported by:* :ref:`Temporary files not removed <validation-rule-cleanup-warning>`

   validator.fix_oscillation
      Iterative scientific fix planner detected oscillating patches and stopped.

      *Reported by:* 11 rules. Use ``yaml_path`` and ``rule_id`` in your report to jump directly to the field and rule.

      .. dropdown:: Show all 11 reporting rules

         :ref:`Automatic fix limit reached <validation-rule-fix-round-cap>`, :ref:`Automatic fixes repeating <validation-rule-fix-oscillation>`, :ref:`Clear unused setpoint inputs <validation-rule-setpoint-cleanup>`, :ref:`External heat capacity fix <validation-rule-rcmethod-capacity-fix>`, :ref:`Initial soil water store <validation-rule-soilstore-initialisation>`, :ref:`Initial temperatures from climate <validation-rule-initial-state-temperatures>`, :ref:`Seasonal initial LAI and albedo <validation-rule-seasonal-lai-albedo>`, :ref:`Site time zone from location <validation-rule-dls-timezone-fix>`, :ref:`Surface fraction rounding fix <validation-rule-land-cover-fraction-fix>`, :ref:`Unused STEBBS and CO2 inputs <validation-rule-disabled-scheme-nullification>`, :ref:`Unused window or external-wall inputs <validation-rule-wwr-wall-window-cleanup>`

   validator.init_failed
      Validation pipeline could not initialise from the supplied input.

      *Reported by:* :ref:`Checks could not start <validation-rule-validation-initialization>`

   validator.internal_error
      Unexpected internal validator error prevented normal check execution.

      *Reported by:* :ref:`Errors against an older schema <validation-rule-older-schema-validation>`, :ref:`Field types and value limits <validation-rule-pydantic-model>`, :ref:`Unexpected validator error <validation-rule-pipeline-exception>`

   validator.patch_conflict
      Two scientific fix proposals targeted the same YAML path with conflicting values.

      *Reported by:* :ref:`Conflicting automatic fixes <validation-rule-patch-conflict>`

   validator.rule_failed
      A validation rule raised an unexpected exception and did not finish.

      *Reported by:* any rule (shared failure code)

   validator.suggestion_not_applied
      The suggestions the user asked to accept were not applied, because the file has errors to correct first.

      *Reported by:* :ref:`Suggestion to accept not found or not applied <validation-rule-accepted-suggestion>`

   validator.suggestion_not_offered
      A suggestion the user asked to accept is not one the validator makes for this file.

      *Reported by:* :ref:`Suggestion to accept not found or not applied <validation-rule-accepted-suggestion>`

   validator.summary
      Summary record emitted at the end of a validation pass.

      *Reported by:* :ref:`Validation summary message <validation-rule-validation-summary>`
