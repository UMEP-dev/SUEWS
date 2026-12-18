:doc-source: generated
:doc-generator: docs/generate_rulebook_rst.py
:tocdepth: 2

.. _validation_rulebook:

Validation rulebook
===================

This page lists all 111 rules in the validator's rule catalogue,
generated from the rule metadata and rule docstrings in SuPy. For how to run
the validator and read its report, see :ref:`validation`. Every finding
emitted by the validator carries one of these rule identifiers together with
a lowercase ``domain.problem`` code listed in :ref:`Problem codes <validation-problem-codes>`.

Reading the rulebook
--------------------

Rules are grouped below by configuration section, and each rule
declares a *blocking class*. Only findings reported as errors can
block. An error blocks when the rule's class blocks in the validation
profile (``suews validate --mode public`` or ``--mode dev``);
otherwise it is reported as a warning. Separately, any finding whose
verdict is ``needs_input`` or ``incomplete`` stops the configuration
from being reported as runnable.

.. list-table:: Blocking classes
   :header-rows: 1
   :widths: 22 48 15 15

   * - Class
     - Covers
     - Blocks in ``public``
     - Blocks in ``dev``
   * - ``invariant``
     - Configurations that would crash or invalidate a run.
     - yes
     - yes
   * - ``experimental_feature``
     - Use of an experimental scheme.
     - yes
     - no
   * - ``inactive_scheme``
     - Parameters of a scheme that is switched off.
     - no
     - no
   * - ``advisory``
     - Scientific guidance.
     - no
     - no

Verdicts:

- ``auto_fix``: a unique, non-physics, non-destructive fix the validator may apply.
- ``suggest``: a unique fix that changes physics or removes values, applied only with consent.
- ``choose``: several possible fixes; the user chooses one.
- ``needs_input``: a blocking finding with no automatic fix; the user must edit the configuration.
- ``notice``: a non-blocking finding with no automatic fix.
- ``incomplete``: the rule could not finish; always blocks.

A rule's *fix* is ``none`` (no automatic fix), ``unique`` (one correct
fix) or ``multiple`` (several possible fixes). Together with whether the
fix changes physics or removes values, and whether the finding blocks,
it determines the verdict reported for a finding. Fixes that need
consent are applied only with ``suews validate --science-fixes apply``.

*Readiness level* is ``config_runnable`` for rules that decide whether
the configuration itself can run, and ``run_ready`` for rules that also
need the forcing data and run-time environment. *Reads* and *Writes* are
the configuration paths a rule inspects and may change (``*`` matches any
site); *Runs after* lists the rules whose results it depends on.

*Kind* distinguishes scheduled ``check`` rules (evaluated on every run
where applicable) from event-driven ``diagnostic`` entries (emitted only
when an entry, intake, model-input, or planner condition occurs, such as
a missing file or a conflicting fix). *Problem codes* lists each rule's
own domain problem codes; any rule may also report the shared execution
code ``validator.rule_failed``.

These fields state each rule's declared policy in the catalogue.
Built-in structural, forcing, model-compatibility, and scientific fix
checks set the verdict of their own findings, which can differ for an
individual finding; for example, a scientific fix that was applied is
reported as an applied update. The description of each rule says what
it reports.

Rule summary
------------

.. list-table:: All rules
   :header-rows: 1
   :widths: 26 28 16 18 12
   :class: rulebook-table

   * - Rule
     - Section
     - Category
     - Blocking class
     - Fix
   * - :ref:`schema_completeness <validation-rule-schema-completeness>`
     - Whole configuration
     - ``STRUCTURE``
     - ``invariant``
     - ``none``
   * - :ref:`site_gridiv_unique <validation-rule-site-gridiv-unique>`
     - Whole configuration
     - ``SITE``
     - ``invariant``
     - ``none``
   * - :ref:`pydantic_model <validation-rule-pydantic-model>`
     - Whole configuration
     - ``CONFIG_CONSISTENCY``
     - ``invariant``
     - ``none``
   * - :ref:`output_stream_chunk <validation-rule-output-stream-chunk>`
     - ``model.control``
     - ``MODEL_CONTROL``
     - ``invariant``
     - ``none``
   * - :ref:`output_provisional_groups <validation-rule-output-provisional-groups>`
     - ``model.control``
     - ``MODEL_CONTROL``
     - ``advisory``
     - ``none``
   * - :ref:`output_frequency_timestep <validation-rule-output-frequency-timestep>`
     - ``model.control``
     - ``MODEL_CONTROL``
     - ``invariant``
     - ``none``
   * - :ref:`output_daylight_timezone <validation-rule-output-daylight-timezone>`
     - ``model.control``
     - ``MODEL_CONTROL``
     - ``invariant``
     - ``none``
   * - :ref:`net_radiation_observed_ldown_sample_forcing <validation-rule-net-radiation-observed-ldown-sample-forcing>`
     - ``model.control``
     - ``MODEL_CONTROL``
     - ``advisory``
     - ``none``
   * - :ref:`forcing_data <validation-rule-forcing-data>`
     - ``model.control``
     - ``FORCING``
     - ``invariant``
     - ``none``
   * - :ref:`run_period <validation-rule-run-period>`
     - ``model.control``
     - ``FORCING``
     - ``invariant``
     - ``none``
   * - :ref:`restart_readiness <validation-rule-restart-readiness>`
     - ``model.control``
     - ``RUNTIME``
     - ``invariant``
     - ``none``
   * - :ref:`physics_params <validation-rule-physics-params>`
     - ``model.physics``
     - ``PHYSICS``
     - ``invariant``
     - ``none``
   * - :ref:`option_dependencies <validation-rule-option-dependencies>`
     - ``model.physics``
     - ``MODEL_OPTIONS``
     - ``invariant``
     - ``none``
   * - :ref:`physics_scheme_fields_present <validation-rule-physics-scheme-fields-present>`
     - ``model.physics``
     - ``PHYSICS``
     - ``invariant``
     - ``none``
   * - :ref:`experimental_features <validation-rule-experimental-features>`
     - ``model.physics``
     - ``POLICY``
     - ``experimental_feature``
     - ``none``
   * - :ref:`backend_readiness <validation-rule-backend-readiness>`
     - ``model.physics``
     - ``RUNTIME``
     - ``invariant``
     - ``none``
   * - :ref:`critical_physics_nulls <validation-rule-critical-physics-nulls>`
     - ``model.physics``
     - ``CONFIG_CONSISTENCY``
     - ``invariant``
     - ``none``
   * - :ref:`disabled_scheme_nullification <validation-rule-disabled-scheme-nullification>`
     - ``model.physics``
     - ``MODEL_OPTIONS``
     - ``advisory``
     - ``unique``
   * - :ref:`anthropogenic_emission_inputs_present <validation-rule-anthropogenic-emission-inputs-present>`
     - ``sites[*].properties``
     - ``EMISSIONS``
     - ``invariant``
     - ``none``
   * - :ref:`co2_parameters_present <validation-rule-co2-parameters-present>`
     - ``sites[*].properties``
     - ``EMISSIONS``
     - ``advisory``
     - ``none``
   * - :ref:`geographic <validation-rule-geographic>`
     - ``sites[*].properties``
     - ``GEOGRAPHY``
     - ``invariant``
     - ``none``
   * - :ref:`snow_parameter_order <validation-rule-snow-parameter-order>`
     - ``sites[*].properties``
     - ``MODEL_OPTIONS``
     - ``experimental_feature``
     - ``none``
   * - :ref:`site_required_scheme_fields <validation-rule-site-required-scheme-fields>`
     - ``sites[*].properties``
     - ``SITE``
     - ``invariant``
     - ``none``
   * - :ref:`roughness_length_order <validation-rule-roughness-length-order>`
     - ``sites[*].properties``
     - ``SITE``
     - ``invariant``
     - ``none``
   * - :ref:`dls_schedule_mismatch <validation-rule-dls-schedule-mismatch>`
     - ``sites[*].properties``
     - ``GEOGRAPHY``
     - ``advisory``
     - ``none``
   * - :ref:`conductance_parameters_present <validation-rule-conductance-parameters-present>`
     - ``sites[*].properties``
     - ``CONDUCTANCE``
     - ``advisory``
     - ``none``
   * - :ref:`forcing_height <validation-rule-forcing-height>`
     - ``sites[*].properties``
     - ``FORCING``
     - ``invariant``
     - ``none``
   * - :ref:`dls_timezone_fix <validation-rule-dls-timezone-fix>`
     - ``sites[*].properties``
     - ``GEOGRAPHY``
     - ``advisory``
     - ``unique``
   * - :ref:`rsl_building_frontal_area <validation-rule-rsl-building-frontal-area>`
     - ``sites[*].properties.land_cover``
     - ``MODEL_OPTIONS``
     - ``invariant``
     - ``none``
   * - :ref:`dyohm_storage_inputs <validation-rule-dyohm-storage-inputs>`
     - ``sites[*].properties.land_cover``
     - ``MODEL_OPTIONS``
     - ``invariant``
     - ``none``
   * - :ref:`spartacus_inputs_present <validation-rule-spartacus-inputs-present>`
     - ``sites[*].properties.land_cover``
     - ``PHYSICS``
     - ``invariant``
     - ``none``
   * - :ref:`ehc_facet_inputs_present <validation-rule-ehc-facet-inputs-present>`
     - ``sites[*].properties.land_cover``
     - ``PHYSICS``
     - ``invariant``
     - ``none``
   * - :ref:`land_cover <validation-rule-land-cover>`
     - ``sites[*].properties.land_cover``
     - ``LAND_COVER``
     - ``invariant``
     - ``none``
   * - :ref:`deciduous_porosity_range <validation-rule-deciduous-porosity-range>`
     - ``sites[*].properties.land_cover``
     - ``LAND_COVER``
     - ``invariant``
     - ``none``
   * - :ref:`water_distribution_routing <validation-rule-water-distribution-routing>`
     - ``sites[*].properties.land_cover``
     - ``LAND_COVER``
     - ``invariant``
     - ``none``
   * - :ref:`soil_depth_capacity <validation-rule-soil-depth-capacity>`
     - ``sites[*].properties.land_cover``
     - ``LAND_COVER``
     - ``invariant``
     - ``none``
   * - :ref:`vegetation_lai_max_positive <validation-rule-vegetation-lai-max-positive>`
     - ``sites[*].properties.land_cover``
     - ``LAND_COVER``
     - ``invariant``
     - ``none``
   * - :ref:`drainage_coefficients <validation-rule-drainage-coefficients>`
     - ``sites[*].properties.land_cover``
     - ``LAND_COVER``
     - ``invariant``
     - ``none``
   * - :ref:`drainage_blocks_present <validation-rule-drainage-blocks-present>`
     - ``sites[*].properties.land_cover``
     - ``LAND_COVER``
     - ``invariant``
     - ``none``
   * - :ref:`land_cover_parameters_present <validation-rule-land-cover-parameters-present>`
     - ``sites[*].properties.land_cover``
     - ``LAND_COVER``
     - ``advisory``
     - ``none``
   * - :ref:`soil_observation_consistency <validation-rule-soil-observation-consistency>`
     - ``sites[*].properties.land_cover``
     - ``SOIL_OBSERVATION``
     - ``invariant``
     - ``none``
   * - :ref:`biogenic_co2_inputs_present <validation-rule-biogenic-co2-inputs-present>`
     - ``sites[*].properties.land_cover``
     - ``EMISSIONS``
     - ``invariant``
     - ``none``
   * - :ref:`snow_block_present <validation-rule-snow-block-present>`
     - ``sites[*].properties.land_cover``
     - ``MODEL_OPTIONS``
     - ``experimental_feature``
     - ``none``
   * - :ref:`snow_engine_inputs_present <validation-rule-snow-engine-inputs-present>`
     - ``sites[*].properties.land_cover``
     - ``MODEL_OPTIONS``
     - ``experimental_feature``
     - ``none``
   * - :ref:`site_scheme_scalars_present <validation-rule-site-scheme-scalars-present>`
     - ``sites[*].properties.land_cover``
     - ``SITE``
     - ``invariant``
     - ``none``
   * - :ref:`morphology <validation-rule-morphology>`
     - ``sites[*].properties.land_cover``
     - ``LAND_COVER``
     - ``invariant``
     - ``none``
   * - :ref:`land_cover_sum_kernel <validation-rule-land-cover-sum-kernel>`
     - ``sites[*].properties.land_cover``
     - ``LAND_COVER``
     - ``invariant``
     - ``none``
   * - :ref:`land_cover_fraction_fix <validation-rule-land-cover-fraction-fix>`
     - ``sites[*].properties.land_cover``
     - ``LAND_COVER``
     - ``advisory``
     - ``unique``
   * - :ref:`active_scheme_nulls <validation-rule-active-scheme-nulls>`
     - ``sites[*].properties.irrigation``
     - ``LAND_COVER``
     - ``invariant``
     - ``none``
   * - :ref:`hourly_profile_complete <validation-rule-hourly-profile-complete>`
     - ``sites[*].properties.irrigation``
     - ``EMISSIONS``
     - ``invariant``
     - ``none``
   * - :ref:`irrigation_weekday_flags <validation-rule-irrigation-weekday-flags>`
     - ``sites[*].properties.irrigation``
     - ``IRRIGATION``
     - ``invariant``
     - ``none``
   * - :ref:`irrigation <validation-rule-irrigation>`
     - ``sites[*].properties.irrigation``
     - ``IRRIGATION``
     - ``invariant``
     - ``none``
   * - :ref:`irrigation_engine_inputs_present <validation-rule-irrigation-engine-inputs-present>`
     - ``sites[*].properties.irrigation``
     - ``IRRIGATION``
     - ``invariant``
     - ``none``
   * - :ref:`vertical_layer_dimensions <validation-rule-vertical-layer-dimensions>`
     - ``sites[*].properties.vertical_layers``
     - ``STRUCTURE``
     - ``invariant``
     - ``none``
   * - :ref:`spartacus_geometry <validation-rule-spartacus-geometry>`
     - ``sites[*].properties.building_archetype`` and ``stebbs``
     - ``PHYSICS``
     - ``invariant``
     - ``none``
   * - :ref:`archetype_properties <validation-rule-archetype-properties>`
     - ``sites[*].properties.building_archetype`` and ``stebbs``
     - ``Archetype``
     - ``invariant``
     - ``none``
   * - :ref:`occupants_metabolism <validation-rule-occupants-metabolism>`
     - ``sites[*].properties.building_archetype`` and ``stebbs``
     - ``MODEL_OPTIONS``
     - ``invariant``
     - ``none``
   * - :ref:`daylight_control <validation-rule-daylight-control>`
     - ``sites[*].properties.building_archetype`` and ``stebbs``
     - ``MODEL_OPTIONS``
     - ``invariant``
     - ``none``
   * - :ref:`internal_shading <validation-rule-internal-shading>`
     - ``sites[*].properties.building_archetype`` and ``stebbs``
     - ``MODEL_OPTIONS``
     - ``invariant``
     - ``none``
   * - :ref:`stebbs_props <validation-rule-stebbs-props>`
     - ``sites[*].properties.building_archetype`` and ``stebbs``
     - ``MODEL_OPTIONS``
     - ``invariant``
     - ``none``
   * - :ref:`ten_minute_profile_keys <validation-rule-ten-minute-profile-keys>`
     - ``sites[*].properties.building_archetype`` and ``stebbs``
     - ``MODEL_OPTIONS``
     - ``invariant``
     - ``none``
   * - :ref:`stebbs_blocks_present <validation-rule-stebbs-blocks-present>`
     - ``sites[*].properties.building_archetype`` and ``stebbs``
     - ``MODEL_OPTIONS``
     - ``experimental_feature``
     - ``none``
   * - :ref:`stebbs_ten_minute_profiles_complete <validation-rule-stebbs-ten-minute-profiles-complete>`
     - ``sites[*].properties.building_archetype`` and ``stebbs``
     - ``MODEL_OPTIONS``
     - ``experimental_feature``
     - ``none``
   * - :ref:`stebbs_required_parameters <validation-rule-stebbs-required-parameters>`
     - ``sites[*].properties.building_archetype`` and ``stebbs``
     - ``MODEL_OPTIONS``
     - ``experimental_feature``
     - ``none``
   * - :ref:`same_surface_property_uniform <validation-rule-same-surface-property-uniform>`
     - ``sites[*].properties.building_archetype`` and ``stebbs``
     - ``MODEL_OPTIONS``
     - ``experimental_feature``
     - ``none``
   * - :ref:`setpoint <validation-rule-setpoint>`
     - ``sites[*].properties.building_archetype`` and ``stebbs``
     - ``MODEL_OPTIONS``
     - ``invariant``
     - ``none``
   * - :ref:`rcmethod <validation-rule-rcmethod>`
     - ``sites[*].properties.building_archetype`` and ``stebbs``
     - ``MODEL_OPTIONS``
     - ``invariant``
     - ``none``
   * - :ref:`same_albedo <validation-rule-same-albedo>`
     - ``sites[*].properties.building_archetype`` and ``stebbs``
     - ``MODEL_OPTIONS``
     - ``advisory``
     - ``none``
   * - :ref:`same_emissivity <validation-rule-same-emissivity>`
     - ``sites[*].properties.building_archetype`` and ``stebbs``
     - ``MODEL_OPTIONS``
     - ``advisory``
     - ``none``
   * - :ref:`rcmethod_capacity_fix <validation-rule-rcmethod-capacity-fix>`
     - ``sites[*].properties.building_archetype`` and ``stebbs``
     - ``MODEL_OPTIONS``
     - ``advisory``
     - ``unique``
   * - :ref:`setpoint_cleanup <validation-rule-setpoint-cleanup>`
     - ``sites[*].properties.building_archetype`` and ``stebbs``
     - ``MODEL_OPTIONS``
     - ``advisory``
     - ``unique``
   * - :ref:`wwr_wall_window_cleanup <validation-rule-wwr-wall-window-cleanup>`
     - ``sites[*].properties.building_archetype`` and ``stebbs``
     - ``MODEL_OPTIONS``
     - ``advisory``
     - ``unique``
   * - :ref:`vegetation_albedo_range <validation-rule-vegetation-albedo-range>`
     - ``sites[*].initial_states``
     - ``LAND_COVER``
     - ``invariant``
     - ``none``
   * - :ref:`snow_initial_states_range <validation-rule-snow-initial-states-range>`
     - ``sites[*].initial_states``
     - ``MODEL_OPTIONS``
     - ``experimental_feature``
     - ``none``
   * - :ref:`veg_albedo <validation-rule-veg-albedo>`
     - ``sites[*].initial_states``
     - ``SEASONAL``
     - ``advisory``
     - ``none``
   * - :ref:`initial_state_temperatures <validation-rule-initial-state-temperatures>`
     - ``sites[*].initial_states``
     - ``SEASONAL``
     - ``advisory``
     - ``unique``
   * - :ref:`seasonal_lai_albedo <validation-rule-seasonal-lai-albedo>`
     - ``sites[*].initial_states``
     - ``SEASONAL``
     - ``advisory``
     - ``unique``
   * - :ref:`soilstore_initialisation <validation-rule-soilstore-initialisation>`
     - ``sites[*].initial_states``
     - ``INITIAL_STATES``
     - ``advisory``
     - ``unique``
   * - :ref:`file_not_found <validation-rule-file-not-found>`
     - Entry and validator diagnostics
     - ``PIPELINE``
     - ``invariant``
     - ``none``
   * - :ref:`read_error <validation-rule-read-error>`
     - Entry and validator diagnostics
     - ``PIPELINE``
     - ``invariant``
     - ``none``
   * - :ref:`yaml_parse_error <validation-rule-yaml-parse-error>`
     - Entry and validator diagnostics
     - ``PIPELINE``
     - ``invariant``
     - ``none``
   * - :ref:`yaml_not_mapping <validation-rule-yaml-not-mapping>`
     - Entry and validator diagnostics
     - ``STRUCTURE``
     - ``invariant``
     - ``none``
   * - :ref:`invalid_document <validation-rule-invalid-document>`
     - Entry and validator diagnostics
     - ``PIPELINE``
     - ``invariant``
     - ``none``
   * - :ref:`spelling_clash <validation-rule-spelling-clash>`
     - Entry and validator diagnostics
     - ``PIPELINE``
     - ``invariant``
     - ``none``
   * - :ref:`normalisation_error <validation-rule-normalisation-error>`
     - Entry and validator diagnostics
     - ``STRUCTURE``
     - ``invariant``
     - ``none``
   * - :ref:`schema_version <validation-rule-schema-version>`
     - Entry and validator diagnostics
     - ``PIPELINE``
     - ``invariant``
     - ``none``
   * - :ref:`schema_converted <validation-rule-schema-converted>`
     - Entry and validator diagnostics
     - ``PIPELINE``
     - ``advisory``
     - ``none``
   * - :ref:`older_schema_validation <validation-rule-older-schema-validation>`
     - Entry and validator diagnostics
     - ``PIPELINE``
     - ``invariant``
     - ``none``
   * - :ref:`invalid_field_value <validation-rule-invalid-field-value>`
     - Entry and validator diagnostics
     - ``VALIDATOR``
     - ``invariant``
     - ``none``
   * - :ref:`invalid_model_state <validation-rule-invalid-model-state>`
     - Entry and validator diagnostics
     - ``CONFIG_CONSISTENCY``
     - ``invariant``
     - ``none``
   * - :ref:`site_structure <validation-rule-site-structure>`
     - Entry and validator diagnostics
     - ``STRUCTURE``
     - ``invariant``
     - ``none``
   * - :ref:`default_applied <validation-rule-default-applied>`
     - Entry and validator diagnostics
     - ``DEFAULTS``
     - ``advisory``
     - ``none``
   * - :ref:`profile_key_error <validation-rule-profile-key-error>`
     - Entry and validator diagnostics
     - ``CONFIG_CONSISTENCY``
     - ``invariant``
     - ``none``
   * - :ref:`senescence_state_error <validation-rule-senescence-state-error>`
     - Entry and validator diagnostics
     - ``CONFIG_CONSISTENCY``
     - ``invariant``
     - ``none``
   * - :ref:`non_null_value_error <validation-rule-non-null-value-error>`
     - Entry and validator diagnostics
     - ``CONFIG_CONSISTENCY``
     - ``invariant``
     - ``none``
   * - :ref:`simulation_bounds <validation-rule-simulation-bounds>`
     - Entry and validator diagnostics
     - ``INITIALIZATION``
     - ``invariant``
     - ``none``
   * - :ref:`seasonal_bounds_unavailable <validation-rule-seasonal-bounds-unavailable>`
     - Entry and validator diagnostics
     - ``SEASONAL``
     - ``advisory``
     - ``none``
   * - :ref:`patch_conflict <validation-rule-patch-conflict>`
     - Entry and validator diagnostics
     - ``PATCH_CONFLICT``
     - ``invariant``
     - ``none``
   * - :ref:`fix_oscillation <validation-rule-fix-oscillation>`
     - Entry and validator diagnostics
     - ``OSCILLATION``
     - ``invariant``
     - ``none``
   * - :ref:`fix_round_cap <validation-rule-fix-round-cap>`
     - Entry and validator diagnostics
     - ``OSCILLATION``
     - ``invariant``
     - ``none``
   * - :ref:`apply_patches <validation-rule-apply-patches>`
     - Entry and validator diagnostics
     - ``VALIDATOR``
     - ``invariant``
     - ``none``
   * - :ref:`apply_science_suggestions <validation-rule-apply-science-suggestions>`
     - Entry and validator diagnostics
     - ``VALIDATOR``
     - ``invariant``
     - ``none``
   * - :ref:`fix_loop_fingerprint <validation-rule-fix-loop-fingerprint>`
     - Entry and validator diagnostics
     - ``VALIDATOR``
     - ``invariant``
     - ``none``
   * - :ref:`validation_initialization <validation-rule-validation-initialization>`
     - Entry and validator diagnostics
     - ``INITIALIZATION``
     - ``invariant``
     - ``none``
   * - :ref:`validation_summary <validation-rule-validation-summary>`
     - Entry and validator diagnostics
     - ``CONFIG_CONSISTENCY``
     - ``advisory``
     - ``none``
   * - :ref:`cleanup_warning <validation-rule-cleanup-warning>`
     - Entry and validator diagnostics
     - ``PIPELINE``
     - ``advisory``
     - ``none``
   * - :ref:`temporary_cleanup_failed <validation-rule-temporary-cleanup-failed>`
     - Entry and validator diagnostics
     - ``PIPELINE``
     - ``advisory``
     - ``none``
   * - :ref:`pipeline_exception <validation-rule-pipeline-exception>`
     - Entry and validator diagnostics
     - ``PIPELINE``
     - ``invariant``
     - ``none``
   * - :ref:`missing_yaml <validation-rule-missing-yaml>`
     - Entry and validator diagnostics
     - ``PIPELINE``
     - ``invariant``
     - ``none``
   * - :ref:`malformed_yaml_header <validation-rule-malformed-yaml-header>`
     - Entry and validator diagnostics
     - ``PIPELINE``
     - ``invariant``
     - ``none``
   * - :ref:`missing_report <validation-rule-missing-report>`
     - Entry and validator diagnostics
     - ``PIPELINE``
     - ``invariant``
     - ``none``

Whole configuration
-------------------

.. _validation-rule-schema-completeness:

``schema_completeness``
~~~~~~~~~~~~~~~~~~~~~~~

Compares the configuration with the ``SUEWSConfig`` schema, skipping parameters
of inactive schemes. Missing physics options are blocking errors; other missing
fields without a default, and keys that are not in the schema, are warnings.
When an unknown key is a unique, high-confidence typo of a strictly absent
sibling key (excluding explicit nulls, known legacy renames, moved paths, and
unknown keys strictly closer to an already-present valid sibling), it is
consolidated with that missing finding into a single ``field.unknown`` finding
with a rename suggestion, promoting severity to a blocking error when the
absorbed missing finding is an error. Outdated parameter names are not renamed:
they are keys not in the schema, and the model check refuses them as the loader
does. Observed soil moisture set the legacy way is a blocking error until the
configuration is converted.

:Category: ``STRUCTURE``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``config.unavailable``, ``field.legacy_name``, ``field.missing``, ``field.needed_by_scheme``, ``field.unknown``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: always
:Readiness level: ``config_runnable``
:Reads: ``model``, ``sites``
:Writes: ``model``, ``sites``
:Runs after: none

.. _validation-rule-site-gridiv-unique:

``site_gridiv_unique``
~~~~~~~~~~~~~~~~~~~~~~

In a configuration with two or more sites, every site must have a distinct
effective ``gridiv`` (where an omitted ``gridiv`` takes the model default of
``1``). Duplicate effective ``gridiv`` values are rejected at configuration
level before forcing checks run, naming each conflicting ID and all site
indices that share it once. Explicit ``null`` or non-integer ``gridiv`` values
are left to schema/model field validation.

:Category: ``SITE``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``site.duplicate_gridiv``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: when two or more sites are configured
:Readiness level: ``config_runnable``
:Reads: ``sites.*.gridiv``
:Runs after: none

.. _validation-rule-pydantic-model:

``pydantic_model``
~~~~~~~~~~~~~~~~~~

Builds a ``SUEWSConfig`` from the configuration and reports each data-model
validation error as a blocking error. An unknown key that is a renamed legacy
field is reported with its new name; an unknown key that uniquely matches a
strictly absent sibling typo (excluding explicit nulls, legacy renames, moved
paths, and unknown keys strictly closer to an already-present valid sibling) is
merged with the missing-field finding into one ``field.unknown`` error carrying
a rename suggestion, omitting the schema-version drift note (which stays
attached to unmatched unknown keys). ``vertical_layers.nlayer`` values above 15
are reported as ``vertical_layers.too_many``. Input rejected while preparing
the model, and failures of the final engine-contract check, are blocking errors
too.

:Category: ``CONFIG_CONSISTENCY``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``config.unavailable``, ``field.missing``, ``field.needed_by_scheme``, ``field.unknown``, ``profile.bad_keys``, ``profile.incomplete``, ``scheme.unknown_name``, ``validator.internal_error``, ``value.invalid``, ``value.not_allowed``, ``value.not_finite``, ``value.out_of_range``, ``value.wrong_type``, ``vertical_layers.too_many``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: always
:Readiness level: ``config_runnable``
:Reads: ``model``, ``sites``
:Runs after: none

``model.control``
-----------------

.. _validation-rule-output-stream-chunk:

``output_stream_chunk``
~~~~~~~~~~~~~~~~~~~~~~~

Check the output interval and both clocks in model validation order.

:Category: ``MODEL_CONTROL``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``output.stream_chunk``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: output.stream_chunk is set
:Readiness level: ``config_runnable``
:Reads: ``model.control.output.stream_chunk``, ``model.control.output.freq``, ``model.control.output.timestamp_reference``, ``model.control.forcing.timestamp_reference``
:Runs after: none
:Implementation: ``supy.data_model.validation.catalogue.other_rules.validate_output_stream_chunk``

.. _validation-rule-output-provisional-groups:

``output_provisional_groups``
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Warn when provisional output groups are requested without opt-in.

:Category: ``MODEL_CONTROL``
:Kind: ``check``
:Blocking class: ``advisory``
:Problem codes: ``output.provisional_groups``
:Errors block: no (all profiles)
:Fix: ``none``
:Verdict on an error: ``notice`` (all profiles)
:Applies when: always
:Readiness level: ``config_runnable``
:Reads: ``model.control.output.groups``, ``model.control.output.include_provisional``
:Runs after: none
:Implementation: ``supy.data_model.validation.catalogue.other_rules.validate_output_provisional_groups``

.. _validation-rule-output-frequency-timestep:

``output_frequency_timestep``
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Check output frequency against the model timestep.

:Category: ``MODEL_CONTROL``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``output.frequency_timestep``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: always
:Readiness level: ``config_runnable``
:Reads: ``model.control.output.freq``, ``model.control.tstep``
:Runs after: none
:Implementation: ``supy.data_model.validation.catalogue.other_rules.validate_output_frequency``

.. _validation-rule-output-daylight-timezone:

``output_daylight_timezone``
~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Report zero offsets and missing daylight-saving dates together.

:Category: ``MODEL_CONTROL``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``output.timestamp_reference``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: output.timestamp_reference is local_standard_time or daylight
:Readiness level: ``config_runnable``
:Reads: ``model.control.output.timestamp_reference``, ``sites.*.name``, ``sites.*.properties.timezone``, ``sites.*.properties.anthropogenic_emissions.startdls``, ``sites.*.properties.anthropogenic_emissions.enddls``
:Runs after: none
:Implementation: ``supy.data_model.validation.catalogue.other_rules.validate_output_daylight``

.. _validation-rule-net-radiation-observed-ldown-sample-forcing:

``net_radiation_observed_ldown_sample_forcing``
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Check the forcing filename for observed longwave radiation.

:Category: ``MODEL_CONTROL``
:Kind: ``check``
:Blocking class: ``advisory``
:Problem codes: ``forcing.sample_lacks_ldown``
:Errors block: no (all profiles)
:Fix: ``none``
:Verdict on an error: ``notice`` (all profiles)
:Applies when: net_radiation uses observed Ldown (1)
:Readiness level: ``config_runnable``
:Reads: ``model.physics.net_radiation``, ``model.control.forcing.file``
:Runs after: none
:Implementation: ``supy.data_model.validation.catalogue.other_rules.validate_observed_ldown``

.. _validation-rule-forcing-data:

``forcing_data``
~~~~~~~~~~~~~~~~

When forcing checks are enabled, each forcing file named in
``model.control.forcing`` must exist, load, and pass the forcing checks for the
selected physics, and the forcing must cover the run from
``model.control.start_time`` to ``model.control.end_time``. Failures are
blocking errors. A null file entry means forcing is supplied at run time; it is
reported as a warning and the check is deferred (recorded as ``blocked`` with
reason ``deferred_input``).

:Category: ``FORCING``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``forcing.invalid``, ``forcing.runtime_warning``, ``forcing.timestep_mismatch``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: forcing validation enabled
:Readiness level: ``run_ready``
:Reads: ``model.control.forcing``, ``model.control.start_time``, ``model.control.end_time``
:Runs after: none

.. _validation-rule-run-period:

``run_period``
~~~~~~~~~~~~~~

Loads the forcing as a run would (resampled to ``model.control.tstep``, with
several files merged), cuts it to the run period between
``model.control.start_time`` and ``model.control.end_time``, and repeats the
forcing checks on that period. Any failure is a blocking error. Runs only when
forcing checks are enabled and ``forcing_data`` passed.

:Category: ``FORCING``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``forcing.run_period``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: forcing validation enabled
:Readiness level: ``run_ready``
:Reads: ``model.control.forcing``, ``model.control.start_time``, ``model.control.end_time``, ``model.control.tstep``
:Runs after: none

.. _validation-rule-restart-readiness:

``restart_readiness``
~~~~~~~~~~~~~~~~~~~~~

Checks that site ``gridiv`` values are unique and that the streaming-output
settings under ``model.control.output`` are valid. When a checkpoint is
supplied, it must match the sites' grids, use the timestep
``model.control.tstep``, continue from the start of the forcing, and pass the
simulation backend's preflight check. Each failure is a blocking error.

:Category: ``RUNTIME``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``config.unavailable``, ``runtime.restart_grid_mismatch``, ``runtime.restart_invalid``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: run-ready evaluation enabled
:Readiness level: ``run_ready``
:Reads: ``model.control.output``, ``sites.*.initial_states``
:Runs after: none

``model.physics``
-----------------

.. _validation-rule-physics-params:

``physics_params``
~~~~~~~~~~~~~~~~~~

Validate that the required physics options are present and set.

Checks the ``model.physics`` section for every required physics option
and reports each one that is missing or null.

- A missing or empty ``model.physics`` section is reported as a warning
  and the remaining checks are skipped.
- Each required option that is missing or null is an error.
- A pass result is returned when every required option is set.

:Category: ``PHYSICS``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``field.missing``, ``field.needed_by_scheme``, ``scheme.section_empty``, ``value.wrong_type``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: always
:Readiness level: ``config_runnable``
:Reads: ``model.physics``
:Runs after: none
:Implementation: ``supy.data_model.validation.catalogue.physics_rules.validate_physics_parameters``

.. _validation-rule-option-dependencies:

``option_dependencies``
~~~~~~~~~~~~~~~~~~~~~~~

Validate the consistency of interdependent physics options.

Checks combinations of physics options that cannot be used together, or
that need supporting inputs.

- The roughness-sublayer method must be compatible with the stability
  method.
- The storage-heat method must be compatible with the option that adds
  anthropogenic heat to the OHM calculation.
- The soil-moisture method must be consistent with the soil
  observation inputs it needs.
- SPARTACUS radiation cannot be combined with observed storage heat
  and, where buildings are present, needs a facet-resolved storage-heat
  method (EHC or STEBBS).
- STEBBS anthropogenic heat (emissions method 7) needs STEBBS storage
  heat, an enabled STEBBS model and SPARTACUS radiation.

:Category: ``MODEL_OPTIONS``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``field.missing``, ``field.needed_by_scheme``, ``scheme.incompatible``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: always
:Readiness level: ``config_runnable``
:Reads: ``model.physics``, ``sites.*.properties.land_cover``, ``sites.*.properties.soil_observation``
:Runs after: :ref:`physics_params <validation-rule-physics-params>`
:Implementation: ``supy.data_model.validation.catalogue.physics_rules.validate_model_option_dependencies``

.. _validation-rule-physics-scheme-fields-present:

``physics_scheme_fields_present``
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Refuse null or non-finite scheme-gated physics fields.

``ohm_inc_qf`` (read by OHM storage heat), ``ehc_surface_coupling`` and
the implicit EHC controls and indoor resistances (read by EHC storage
heat) cannot be null while their scheme reads them; when their scheme
does not read them they must still not be NaN or infinite.

- An omitted field takes its schema default and is not checked.
- A null ``ohm_inc_qf`` is reported by ``physics_params``, which owns the
  required physics switches, so this rule does not repeat it.

:Category: ``PHYSICS``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``field.missing``, ``field.needed_by_scheme``, ``field.unknown``, ``scheme.unknown_name``, ``value.invalid``, ``value.not_allowed``, ``value.not_finite``, ``value.out_of_range``, ``value.wrong_type``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: an OHM or EHC field is read or non-finite
:Readiness level: ``config_runnable``
:Reads: ``model.physics.storage_heat``, ``model.physics.ohm_inc_qf``, ``model.physics.ehc_surface_coupling``, ``model.physics.control_ehc_stability``, ``model.physics.control_ehc_initial_profile``, ``model.physics.resistance_ehc_indoor_roof``, ``model.physics.resistance_ehc_indoor_wall``
:Runs after: :ref:`physics_params <validation-rule-physics-params>`
:Implementation: ``supy.data_model.validation.catalogue.physics_rules.validate_physics_scheme_fields_present``

.. _validation-rule-experimental-features:

``experimental_features``
~~~~~~~~~~~~~~~~~~~~~~~~~

Checks whether ``model.physics`` enables an experimental scheme (STEBBS, or
snow with ``snow_use`` not 0). Each one is a blocking error in the ``public``
profile and a non-blocking warning in the ``dev`` profile.

:Category: ``POLICY``
:Kind: ``check``
:Blocking class: ``experimental_feature``
:Problem codes: ``scheme.experimental``
:Errors block: yes in ``public``; no in ``dev``
:Fix: ``none``
:Verdict on an error: ``needs_input`` in ``public``; ``notice`` in ``dev``
:Applies when: always
:Readiness level: ``config_runnable``
:Reads: ``model.physics.stebbs``, ``model.physics.snow_use``
:Runs after: none

.. _validation-rule-backend-readiness:

``backend_readiness``
~~~~~~~~~~~~~~~~~~~~~

Checks that the compiled simulation backend can be imported and that its output
layout is compatible. When validating a YAML file, a missing backend marks the
check as ``blocked`` (``backend_unavailable``); when assessing a loaded
simulation, it is a blocking error.

:Category: ``RUNTIME``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``runtime.backend_unavailable``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: run-ready evaluation enabled
:Readiness level: ``run_ready``
:Reads: ``model.physics``
:Runs after: none

.. _validation-rule-critical-physics-nulls:

``critical_physics_nulls``
~~~~~~~~~~~~~~~~~~~~~~~~~~

Checks the required physics options in ``model.physics`` and, when STEBBS is
active, the STEBBS switches under ``model.physics.stebbs`` (``ohm_inc_qf`` is
skipped when OHM is not used). An option set explicitly to null is a blocking
error. Options missing altogether are reported here only when
``schema_completeness`` did not run, as it reports them otherwise.

:Category: ``CONFIG_CONSISTENCY``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``field.missing``, ``field.needed_by_scheme``, ``value.wrong_type``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: always
:Readiness level: ``config_runnable``
:Reads: ``model.physics``
:Runs after: none

.. _validation-rule-disabled-scheme-nullification:

``disabled_scheme_nullification``
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

When STEBBS is switched off, proposes nulling each site's ``stebbs`` and
``building_archetype`` blocks, keeping the fields other active schemes still
read. When CO2 emissions are disabled, proposes nulling
``anthropogenic_emissions.co2`` (keeping fields the anthropogenic-heat
calculation reads) and the biogenic CO2 parameters of the vegetated surfaces.

:Category: ``MODEL_OPTIONS``
:Kind: ``check``
:Blocking class: ``advisory``
:Problem codes: ``field.unused_value``, ``validator.fix_oscillation``
:Errors block: no (all profiles)
:Fix: ``unique``
:Verdict on a finding: ``suggest`` (all profiles)
:Changes physics: no
:Removes values: yes
:Needs consent: yes
:Applies when: disabled STEBBS or CO2 options with populated unused blocks
:Readiness level: ``config_runnable``
:Reads: ``model.physics``, ``sites.*.properties``
:Writes: ``sites.*.properties.stebbs``, ``sites.*.properties.building_archetype``, ``sites.*.properties.anthropogenic_emissions.co2``, ``sites.*.properties.land_cover``
:Runs after: :ref:`option_dependencies <validation-rule-option-dependencies>`

``sites[*].properties``
-----------------------

.. _validation-rule-anthropogenic-emission-inputs-present:

``anthropogenic_emission_inputs_present``
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Check population, fossil fuel fractions and emissions profile finiteness.

:Category: ``EMISSIONS``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``field.missing``, ``field.needed_by_scheme``, ``value.not_finite``, ``value.out_of_range``, ``value.wrong_type``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: Anthropogenic emissions are active or a supplied input is non-finite.
:Readiness level: ``config_runnable``
:Reads: ``sites.*.name``, ``sites.*.gridiv``, ``model.physics.emissions``, ``sites.*.properties.anthropogenic_emissions``
:Runs after: none
:Implementation: ``supy.data_model.validation.catalogue.emissions_rules.validate_anthropogenic_emission_inputs``

.. _validation-rule-co2-parameters-present:

``co2_parameters_present``
~~~~~~~~~~~~~~~~~~~~~~~~~~

Warn about missing CO2 fuel factors and fossil fuel fractions.

:Category: ``EMISSIONS``
:Kind: ``check``
:Blocking class: ``advisory``
:Problem codes: ``field.missing``, ``field.needed_by_scheme``
:Errors block: no (all profiles)
:Fix: ``none``
:Verdict on an error: ``notice`` (all profiles)
:Applies when: Anthropogenic emissions are active.
:Readiness level: ``config_runnable``
:Reads: ``sites.*.name``, ``sites.*.gridiv``, ``model.physics.emissions``, ``sites.*.properties.anthropogenic_emissions``
:Runs after: none
:Implementation: ``supy.data_model.validation.catalogue.emissions_rules.validate_co2_parameters``

.. _validation-rule-geographic:

``geographic``
~~~~~~~~~~~~~~

Validate site coordinates and related location parameters.

For each site, latitude ``lat``, longitude ``lng`` and fixed UTC offset
``timezone`` must be present, numeric and within range; missing or null
``timezone`` is a blocking error, while ``dls_timezone_fix`` proposes the
coordinate-derived UTC offset when an explicit ``timezone`` differs from
the site's location. The daylight-saving days
``startdls`` and ``enddls`` under ``anthropogenic_emissions`` are
checked as a pair when given; a half-specified pair, or a location
whose daylight-saving schedule has more than one period in the year,
is reported.

- ``lat`` must lie between -90 and 90 degrees.
- ``lng`` must lie between -180 and 180 degrees.
- A pass result is added for a site with no geographic errors.

:Category: ``GEOGRAPHY``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``field.missing``, ``field.needed_by_scheme``, ``geography.dls_incomplete``, ``geography.dls_lookup_unavailable``, ``geography.dls_unsupported_schedule``, ``value.not_finite``, ``value.out_of_range``, ``value.wrong_type``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: always
:Readiness level: ``config_runnable``
:Reads: ``model.control.start_time``, ``sites.*.properties.lat``, ``sites.*.properties.lng``, ``sites.*.properties.timezone``, ``sites.*.properties.anthropogenic_emissions``
:Runs after: none
:Implementation: ``supy.data_model.validation.catalogue.other_rules.validate_geographic_parameters``

.. _validation-rule-snow-parameter-order:

``snow_parameter_order``
~~~~~~~~~~~~~~~~~~~~~~~~

Check snow water retention, albedo, emissivity and reset thresholds.

:Category: ``MODEL_OPTIONS``
:Kind: ``check``
:Blocking class: ``experimental_feature``
:Problem codes: ``field.missing``, ``field.needed_by_scheme``, ``value.not_finite``, ``value.out_of_range``, ``value.wrong_order``, ``value.wrong_type``
:Errors block: yes in ``public``; no in ``dev``
:Fix: ``none``
:Verdict on an error: ``needs_input`` in ``public``; ``notice`` in ``dev``
:Applies when: snow_use is enabled
:Readiness level: ``config_runnable``
:Reads: ``model.physics.snow_use``, ``sites.*.name``, ``sites.*.gridiv``, ``sites.*.properties.snow``
:Runs after: none
:Implementation: ``supy.data_model.validation.catalogue.snow_rules.validate_snow_parameters``

.. _validation-rule-site-required-scheme-fields:

``site_required_scheme_fields``
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Refuse site fields and blocks that are null where the model needs them.

Every site needs ``alt``, ``surfacearea``, ``z``, ``lumps``,
``conductance``, ``irrigation``, ``anthropogenic_emissions`` and
``land_cover``. ``z0m_in`` and ``zdm_in`` are needed where they are read
(fixed momentum roughness, or a roughness sublayer method other than HF08),
``pipecapacity`` when a non-water surface
is present and ``runofftowater`` when such surfaces drain to open water.

- Omitted site blocks (``lumps``, ``conductance``, ``irrigation``,
  ``anthropogenic_emissions``, ``land_cover``) take their model defaults
  and are not reported; ``{}`` is a block built from its defaults.
- Site scalars without defaults (``alt``, ``surfacearea``, ``z``, and
  when active ``z0m_in``, ``zdm_in``, ``pipecapacity``, ``runofftowater``)
  are reported when omitted or null.
- ``lat``, ``lng`` and ``timezone`` are reported by ``geographic``.

:Category: ``SITE``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``field.missing``, ``field.needed_by_scheme``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: always; scheme blocks only where their scheme reads them
:Readiness level: ``config_runnable``
:Reads: ``model.physics.roughness_length_momentum``, ``model.physics.roughness_sublayer``, ``sites.*.properties``, ``sites.*.name``, ``sites.*.gridiv``
:Runs after: none
:Implementation: ``supy.data_model.validation.catalogue.site_rules.validate_site_required_scheme_fields``

.. _validation-rule-roughness-length-order:

``roughness_length_order``
~~~~~~~~~~~~~~~~~~~~~~~~~~

Refuse a roughness length ``z0m_in`` not below the displacement ``zdm_in``.

Missing or null ``z0m_in`` / ``zdm_in`` values are reported by
``site_required_scheme_fields``; values that are not finite numbers are
left to their fields.

:Category: ``SITE``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``value.wrong_order``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: z0m_in and zdm_in are read (fixed momentum roughness or RSL other than HF08)
:Readiness level: ``config_runnable``
:Reads: ``model.physics.roughness_length_momentum``, ``model.physics.roughness_sublayer``, ``sites.*.properties.z0m_in``, ``sites.*.properties.zdm_in``, ``sites.*.name``, ``sites.*.gridiv``
:Runs after: none
:Implementation: ``supy.data_model.validation.catalogue.site_rules.validate_roughness_length_order``

.. _validation-rule-dls-schedule-mismatch:

``dls_schedule_mismatch``
~~~~~~~~~~~~~~~~~~~~~~~~~

Note when configured DST days differ from the site's computed schedule.

The schedule is computed from the site coordinates for the year of
``model.control.start_time``. Sites whose pair is invalid or half set, or
whose schedule has several periods or a shift other than one hour, are
reported by ``geographic`` and not compared here.

:Category: ``GEOGRAPHY``
:Kind: ``check``
:Blocking class: ``advisory``
:Problem codes: ``field.missing``, ``field.needed_by_scheme``, ``geography.dls_schedule_mismatch``, ``value.not_finite``, ``value.out_of_range``, ``value.wrong_type``
:Errors block: no (all profiles)
:Fix: ``none``
:Verdict on an error: ``notice`` (all profiles)
:Applies when: start date set and a site gives both startdls and enddls
:Readiness level: ``config_runnable``
:Reads: ``model.control.start_time``, ``sites.*.properties.lat``, ``sites.*.properties.lng``, ``sites.*.properties.anthropogenic_emissions.startdls``, ``sites.*.properties.anthropogenic_emissions.enddls``, ``sites.*.name``, ``sites.*.gridiv``
:Runs after: :ref:`geographic <validation-rule-geographic>`
:Implementation: ``supy.data_model.validation.catalogue.site_rules.validate_dls_schedule_mismatch``

.. _validation-rule-conductance-parameters-present:

``conductance_parameters_present``
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Warn when surface conductance parameters evapotranspiration reads are null.

``g_max``, ``g_k``, ``g_sm``, ``s1`` and ``s2`` have no default, so an
omitted or null value leaves the surface conductance undefined.

A null ``conductance`` block is reported by
``site_required_scheme_fields`` instead.

:Category: ``CONDUCTANCE``
:Kind: ``check``
:Blocking class: ``advisory``
:Problem codes: ``field.missing``, ``field.needed_by_scheme``
:Errors block: no (all profiles)
:Fix: ``none``
:Verdict on an error: ``notice`` (all profiles)
:Applies when: always
:Readiness level: ``config_runnable``
:Reads: ``sites.*.properties.conductance``, ``sites.*.name``, ``sites.*.gridiv``
:Runs after: none
:Implementation: ``supy.data_model.validation.catalogue.site_rules.validate_conductance_parameters_present``

.. _validation-rule-forcing-height:

``forcing_height``
~~~~~~~~~~~~~~~~~~

Validate the forcing height against building and effective RSL canopy height.

For each site with buildings, the forcing height ``z`` must be a finite
number strictly above the mean building height ``bldgh`` (``z <= 0`` or
``z <= bldgh`` is an error). When the roughness sublayer (RSL) branch is
active (``roughness_sublayer`` is 1 or auto-selected under 2), ``z`` must
also strictly exceed the porosity-weighted effective canopy height
``zH_RSL`` combining buildings and trees (matching kernel error 119).
Recommended bounds lie between a lower and an upper multiple of ``bldgh``:
the lower multiple is 2 when the building fraction ``sfr`` is below 0.35
and 1.5 otherwise, and the upper multiple is 5. Values above the canopy
floor but outside this envelope, as well as the same bounds applied to the
maximum building height (the largest of ``bldgh``, the STEBBS
``archetype_height`` and the SPARTACUS top-layer height, where those
schemes are active), give warnings.

- Sites without buildings (``bldgs.sfr <= 0``) get no building-height
  checks, because there is no building height to scale ``z`` against.
  When the RSL branch is active they must still satisfy ``z > zH_RSL``;
  under forced RSL (``roughness_sublayer`` is 1) ``zH_RSL`` is at least
  2 m even with no buildings or trees.
- Sites with no ``z`` are skipped; a missing ``bldgh`` or building
  ``sfr`` is reported as a warning.

:Category: ``FORCING``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``field.missing``, ``field.needed_by_scheme``, ``forcing.height_below_canopy``, ``forcing.height_unchecked``, ``forcing.height_unusual``, ``value.not_finite``, ``value.out_of_range``, ``value.wrong_type``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: sites with buildings (bldgs.sfr > 0) or with the RSL branch active
:Readiness level: ``config_runnable``
:Reads: ``model.physics``, ``sites.*.properties.z``, ``sites.*.properties.land_cover``, ``sites.*.properties.building_archetype``, ``sites.*.properties.vertical_layers``, ``sites.*.initial_states``
:Runs after: :ref:`land_cover <validation-rule-land-cover>`
:Implementation: ``supy.data_model.validation.catalogue.physics_rules.validate_forcing_height_vs_buildings``

.. _validation-rule-dls-timezone-fix:

``dls_timezone_fix``
~~~~~~~~~~~~~~~~~~~~

From the site's ``lat`` and ``lng`` and the model year, computes the UTC offset
and daylight-saving schedule. Proposes setting ``timezone`` when it differs
from the computed offset. When exactly one of ``startdls`` and ``enddls`` is
set under ``anthropogenic_emissions``, proposes the missing day; a complete
pair is never overwritten. Needs a start date.

:Category: ``GEOGRAPHY``
:Kind: ``check``
:Blocking class: ``advisory``
:Problem codes: ``field.omitted``, ``geography.timezone_mismatch``, ``validator.fix_oscillation``
:Errors block: no (all profiles)
:Fix: ``unique``
:Verdict on a finding: ``suggest`` (all profiles)
:Changes physics: yes
:Removes values: no
:Needs consent: yes
:Applies when: start date set; timezone differs from the computed offset or DST pair half-specified (never overwrites a full DST pair)
:Readiness level: ``config_runnable``
:Reads: ``sites.*.properties.lat``, ``sites.*.properties.lng``, ``sites.*.properties.timezone``, ``sites.*.properties.anthropogenic_emissions``
:Writes: ``sites.*.properties.timezone``, ``sites.*.properties.anthropogenic_emissions``
:Runs after: :ref:`geographic <validation-rule-geographic>`

``sites[*].properties.land_cover``
----------------------------------

.. _validation-rule-rsl-building-frontal-area:

``rsl_building_frontal_area``
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Require the building frontal area index under the variable RSL method.

The variable roughness-sublayer method (``roughness_sublayer`` 2) reads
the building frontal area index of every site with buildings, so each
site whose ``land_cover.bldgs.sfr`` is above 0 must set ``faibldg``.

:Category: ``MODEL_OPTIONS``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``field.missing``, ``field.needed_by_scheme``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: roughness_sublayer set to the variable RSL method (2)
:Readiness level: ``config_runnable``
:Reads: ``model.physics.roughness_sublayer``, ``sites.*.name``, ``sites.*.gridiv``, ``sites.*.properties.land_cover.bldgs``
:Runs after: :ref:`physics_params <validation-rule-physics-params>`
:Implementation: ``supy.data_model.validation.catalogue.physics_rules.validate_rsl_building_frontal_area``

.. _validation-rule-dyohm-storage-inputs:

``dyohm_storage_inputs``
~~~~~~~~~~~~~~~~~~~~~~~~

Require the building inputs of building DyOHM storage heat.

Building DyOHM (``storage_heat`` 6 or 8) computes its coefficients from
the building thermal layers and the building surface-to-plan-area ratio,
so every site needs a ``land_cover.bldgs`` block whose
``thermal_layers`` ``dz``, ``k`` and ``rho_cp`` are non-empty lists of
finite numbers, and a ``properties.lambda_c`` above 0.

- The STEBBS storage-heat method (7) reads none of these inputs; its
  SPARTACUS-Surface requirement is checked by ``option_dependencies``.
- An omitted ``lambda_c`` takes the schema default of 0, which building
  DyOHM refuses.

:Category: ``MODEL_OPTIONS``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``field.missing``, ``field.needed_by_scheme``, ``value.not_finite``, ``value.out_of_range``, ``value.wrong_type``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: storage_heat set to building DyOHM (dyohm or dyohm_building)
:Readiness level: ``config_runnable``
:Reads: ``model.physics.storage_heat``, ``sites.*.name``, ``sites.*.gridiv``, ``sites.*.properties.land_cover.bldgs``, ``sites.*.properties.lambda_c``
:Runs after: :ref:`physics_params <validation-rule-physics-params>`
:Implementation: ``supy.data_model.validation.catalogue.physics_rules.validate_dyohm_storage_inputs``

.. _validation-rule-spartacus-inputs-present:

``spartacus_inputs_present``
~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Require finite SPARTACUS inputs and valid stream and vegetation counts.

:Category: ``PHYSICS``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``field.missing``, ``field.needed_by_scheme``, ``field.unknown``, ``scheme.unknown_name``, ``value.invalid``, ``value.not_allowed``, ``value.not_finite``, ``value.out_of_range``, ``value.wrong_type``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: SPARTACUS active or non-finite SPARTACUS input
:Readiness level: ``config_runnable``
:Reads: ``sites.*.name``, ``sites.*.gridiv``, ``model.physics.net_radiation``, ``sites.*.properties.spartacus``, ``sites.*.properties.land_cover``
:Runs after: none
:Implementation: ``supy.data_model.validation.catalogue.spartacus_ehc_rules.validate_spartacus_inputs``

.. _validation-rule-ehc-facet-inputs-present:

``ehc_facet_inputs_present``
~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Check material layers, exposed facet soil stores and initial temperatures.

:Category: ``PHYSICS``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``field.missing``, ``field.needed_by_scheme``, ``value.not_finite``, ``value.out_of_range``, ``value.wrong_type``, ``vertical_layers.dimension_mismatch``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: EHC active or invalid thermal inputs read by another scheme
:Readiness level: ``config_runnable``
:Reads: ``sites.*.name``, ``sites.*.gridiv``, ``model.physics.storage_heat``, ``model.physics.net_radiation``, ``sites.*.properties.land_cover``, ``sites.*.properties.vertical_layers``, ``sites.*.initial_states``
:Runs after: none
:Implementation: ``supy.data_model.validation.catalogue.spartacus_ehc_rules.validate_thermal_inputs``

.. _validation-rule-land-cover:

``land_cover``
~~~~~~~~~~~~~~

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

:Category: ``LAND_COVER``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``field.missing``, ``field.needed_by_scheme``, ``initial_state.soil_dry_start``, ``land_cover.all_fractions_zero``, ``land_cover.fraction_drift``, ``land_cover.fraction_sum``, ``land_cover.surface_inactive``, ``spartacus.lowest_layer_mismatch``, ``value.not_finite``, ``value.out_of_range``, ``value.wrong_type``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: always (per-site surface scanning runs when land_cover is valid and model.physics is resolved)
:Readiness level: ``config_runnable``
:Reads: ``model.physics``, ``sites.*.properties.land_cover``, ``sites.*.properties.vertical_layers``, ``sites.*.initial_states``
:Runs after: :ref:`physics_params <validation-rule-physics-params>`
:Implementation: ``supy.data_model.validation.catalogue.other_rules.validate_land_cover_consistency``

.. _validation-rule-deciduous-porosity-range:

``deciduous_porosity_range``
~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Check the deciduous-tree porosity range.

``porosity_min_deciduous`` and ``porosity_max_deciduous`` must lie in
[0.1, 0.9], and the minimum must be strictly below the maximum.

:Category: ``LAND_COVER``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``field.missing``, ``field.needed_by_scheme``, ``value.not_finite``, ``value.out_of_range``, ``value.wrong_order``, ``value.wrong_type``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: always
:Readiness level: ``config_runnable``
:Reads: ``sites.*.name``, ``sites.*.gridiv``, ``sites.*.properties.land_cover.dectr``
:Runs after: none
:Implementation: ``supy.data_model.validation.catalogue.land_cover_rules.validate_deciduous_porosity_range``

.. _validation-rule-water-distribution-routing:

``water_distribution_routing``
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Check each surface's within-grid water routing (``waterdist``).

A supplied block may route only to the destinations its surface owns;
each supplied fraction is finite in [0, 1]. On an active surface
(``sfr > 0``) every owning destination is present and they sum to 1.0;
on an inactive one the sum may not exceed 1.0. The water surface takes
no block. An explicit zero on a destination the surface does not own is
accepted, as on load, and an omitted block takes the model's defaults.

:Category: ``LAND_COVER``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``land_cover.water_routing``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: always
:Readiness level: ``config_runnable``
:Reads: ``sites.*.name``, ``sites.*.gridiv``, ``sites.*.properties.land_cover``
:Runs after: none
:Implementation: ``supy.data_model.validation.catalogue.land_cover_rules.validate_water_distribution_routing``

.. _validation-rule-soil-depth-capacity:

``soil_depth_capacity``
~~~~~~~~~~~~~~~~~~~~~~~

Reject ``soil_depth = 0`` under a positive soil-store capacity.

On an active (``sfr > 0``) non-water surface whose
``soil_store_capacity`` is positive, a zero ``soil_depth`` leaves the
capacity with no soil to hold it.

:Category: ``LAND_COVER``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``land_cover.soil_depth_zero``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: active non-water surfaces (sfr > 0)
:Readiness level: ``config_runnable``
:Reads: ``sites.*.name``, ``sites.*.gridiv``, ``sites.*.properties.land_cover``
:Runs after: none
:Implementation: ``supy.data_model.validation.catalogue.land_cover_rules.validate_soil_depth_capacity``

.. _validation-rule-vegetation-lai-max-positive:

``vegetation_lai_max_positive``
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Require a positive finite ``lai_max`` on active vegetated surfaces.

An explicit ``lai_max`` on an active (``sfr > 0``) evergreen-tree,
deciduous-tree or grass surface must be a finite number above zero. A
missing value is left to the missing-parameter checks.

:Category: ``LAND_COVER``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``field.missing``, ``field.needed_by_scheme``, ``value.not_finite``, ``value.out_of_range``, ``value.wrong_type``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: active vegetated surfaces (sfr > 0)
:Readiness level: ``config_runnable``
:Reads: ``sites.*.name``, ``sites.*.gridiv``, ``sites.*.properties.land_cover``
:Runs after: none
:Implementation: ``supy.data_model.validation.catalogue.land_cover_rules.validate_vegetation_lai_max_positive``

.. _validation-rule-drainage-coefficients:

``drainage_coefficients``
~~~~~~~~~~~~~~~~~~~~~~~~~

Check the drainage block of active non-water surfaces.

On an active (``sfr > 0``) non-water surface with a
``storage_drain_params`` block, ``drain_eq`` must be an exact 32-bit
integer, and with ``drain_eq`` 1, 2 or 3 both ``drain_coef_1`` and
``drain_coef_2`` must be finite (zero allowed).

A missing block on an active surface is accepted here, as on load; the
engine handoff check refuses it before a run.

:Category: ``LAND_COVER``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``field.missing``, ``field.needed_by_scheme``, ``value.not_finite``, ``value.out_of_range``, ``value.wrong_type``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: active non-water surfaces (sfr > 0)
:Readiness level: ``config_runnable``
:Reads: ``sites.*.name``, ``sites.*.gridiv``, ``sites.*.properties.land_cover``
:Runs after: none
:Implementation: ``supy.data_model.validation.catalogue.land_cover_rules.validate_drainage_coefficients``

.. _validation-rule-drainage-blocks-present:

``drainage_blocks_present``
~~~~~~~~~~~~~~~~~~~~~~~~~~~

Check that each active non-water surface has a drainage block.

The engine reads ``storage_drain_params`` on every active (``sfr > 0``)
non-water surface and infers no default, so a missing or empty block is
refused before a run. The values inside a supplied block are checked by
``drainage_coefficients``.

:Category: ``LAND_COVER``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``field.missing``, ``field.needed_by_scheme``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: active non-water surfaces (sfr > 0)
:Readiness level: ``run_ready``
:Reads: ``sites.*.name``, ``sites.*.gridiv``, ``sites.*.properties.land_cover.paved.sfr``, ``sites.*.properties.land_cover.paved.storage_drain_params``, ``sites.*.properties.land_cover.paved.storedrainprm``, ``sites.*.properties.land_cover.bldgs.sfr``, ``sites.*.properties.land_cover.bldgs.storage_drain_params``, ``sites.*.properties.land_cover.bldgs.storedrainprm``, ``sites.*.properties.land_cover.evetr.sfr``, ``sites.*.properties.land_cover.evetr.storage_drain_params``, ``sites.*.properties.land_cover.evetr.storedrainprm``, ``sites.*.properties.land_cover.dectr.sfr``, ``sites.*.properties.land_cover.dectr.storage_drain_params``, ``sites.*.properties.land_cover.dectr.storedrainprm``, ``sites.*.properties.land_cover.grass.sfr``, ``sites.*.properties.land_cover.grass.storage_drain_params``, ``sites.*.properties.land_cover.grass.storedrainprm``, ``sites.*.properties.land_cover.bsoil.sfr``, ``sites.*.properties.land_cover.bsoil.storage_drain_params``, ``sites.*.properties.land_cover.bsoil.storedrainprm``
:Runs after: none
:Implementation: ``supy.data_model.validation.catalogue.engine_contract_rules.validate_drainage_blocks_present``

.. _validation-rule-land-cover-parameters-present:

``land_cover_parameters_present``
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Warn about inconsistent LAI parameters on vegetated surfaces.

For each evergreen-tree, deciduous-tree or grass surface not switched
off (``sfr`` not zero), warns when ``lai_min`` exceeds ``lai_max`` or
``base_temperature`` exceeds ``gdd_full``.

Missing land-cover parameters on active surfaces are errors of the
``land_cover`` rule and are not repeated here.

:Category: ``LAND_COVER``
:Kind: ``check``
:Blocking class: ``advisory``
:Problem codes: ``value.wrong_order``
:Errors block: no (all profiles)
:Fix: ``none``
:Verdict on an error: ``notice`` (all profiles)
:Applies when: active vegetated surfaces (sfr > 0)
:Readiness level: ``config_runnable``
:Reads: ``sites.*.name``, ``sites.*.gridiv``, ``sites.*.properties.land_cover``
:Runs after: :ref:`land_cover <validation-rule-land-cover>`
:Implementation: ``supy.data_model.validation.catalogue.land_cover_rules.check_land_cover_lai_ranges``

.. _validation-rule-soil-observation-consistency:

``soil_observation_consistency``
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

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

:Category: ``SOIL_OBSERVATION``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``soil_observation.inconsistent``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: soil_moisture == observed (1)
:Readiness level: ``config_runnable``
:Reads: ``sites.*.name``, ``sites.*.gridiv``, ``model.physics.soil_moisture``, ``sites.*.properties.soil_observation``, ``sites.*.properties.land_cover``
:Runs after: :ref:`option_dependencies <validation-rule-option-dependencies>`
:Implementation: ``supy.data_model.validation.catalogue.land_cover_rules.validate_soil_observation_consistency``

.. _validation-rule-biogenic-co2-inputs-present:

``biogenic_co2_inputs_present``
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Check photosynthesis, respiration and LAI powers above their area thresholds.

:Category: ``EMISSIONS``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``field.missing``, ``field.needed_by_scheme``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: Vegetation is present and biogenic CO2 or modelled LAI reads its parameters.
:Readiness level: ``config_runnable``
:Reads: ``sites.*.name``, ``sites.*.gridiv``, ``model.physics.emissions``, ``model.physics.laimethod``, ``sites.*.properties.land_cover``
:Runs after: none
:Implementation: ``supy.data_model.validation.catalogue.emissions_rules.validate_biogenic_co2_inputs``

.. _validation-rule-snow-block-present:

``snow_block_present``
~~~~~~~~~~~~~~~~~~~~~~

Require snow parameters and a profile where non-water surfaces are active.

:Category: ``MODEL_OPTIONS``
:Kind: ``check``
:Blocking class: ``experimental_feature``
:Problem codes: ``field.missing``, ``field.needed_by_scheme``
:Errors block: yes in ``public``; no in ``dev``
:Fix: ``none``
:Verdict on an error: ``needs_input`` in ``public``; ``notice`` in ``dev``
:Applies when: snow_use is enabled
:Readiness level: ``config_runnable``
:Reads: ``model.physics.snow_use``, ``sites.*.name``, ``sites.*.gridiv``, ``sites.*.properties.snow``, ``sites.*.properties.land_cover``
:Runs after: none
:Implementation: ``supy.data_model.validation.catalogue.snow_rules.validate_snow_block``

.. _validation-rule-snow-engine-inputs-present:

``snow_engine_inputs_present``
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Require active snow scalars, surface limits and winter wet OHM inputs.

:Category: ``MODEL_OPTIONS``
:Kind: ``check``
:Blocking class: ``experimental_feature``
:Problem codes: ``field.missing``, ``field.needed_by_scheme``
:Errors block: yes in ``public``; no in ``dev``
:Fix: ``none``
:Verdict on an error: ``needs_input`` in ``public``; ``notice`` in ``dev``
:Applies when: snow_use is enabled
:Readiness level: ``config_runnable``
:Reads: ``model.physics.snow_use``, ``sites.*.name``, ``sites.*.gridiv``, ``model.physics.storage_heat``, ``sites.*.properties.snow``, ``sites.*.properties.land_cover``
:Runs after: none
:Implementation: ``supy.data_model.validation.catalogue.snow_rules.validate_snow_inputs``

.. _validation-rule-site-scheme-scalars-present:

``site_scheme_scalars_present``
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Refuse scheme-gated site scalars the engine cannot use.

``z0m_in`` and ``zdm_in`` (read with fixed momentum roughness or a
roughness sublayer method other than HF08), ``lambda_c`` (DyOHM storage
heat), ``pipecapacity`` and ``runofftowater`` (non-water surfaces and their
drainage to open water) and ``n_buildings`` and ``h_std`` (where the
roughness sublayer can run) must be finite numbers within range where they
are read, and must not be NaN or infinite anywhere.

- ``lambda_c``, ``n_buildings`` and ``h_std`` take their model defaults
  when omitted.
- For storage heat methods 6 and 8, ``dyohm_storage_inputs`` checks
  ``lambda_c`` and requires a strictly positive value.
- Missing or null ``z0m_in``, ``zdm_in``, ``pipecapacity`` or
  ``runofftowater`` values are reported by ``site_required_scheme_fields``.

:Category: ``SITE``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``field.missing``, ``field.needed_by_scheme``, ``value.not_finite``, ``value.out_of_range``, ``value.wrong_type``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: always; range checks only where the scheme reads the scalar
:Readiness level: ``config_runnable``
:Reads: ``model.physics.storage_heat``, ``model.physics.roughness_length_momentum``, ``model.physics.roughness_sublayer``, ``sites.*.properties.land_cover``, ``sites.*.properties.z0m_in``, ``sites.*.properties.zdm_in``, ``sites.*.properties.lambda_c``, ``sites.*.properties.pipecapacity``, ``sites.*.properties.runofftowater``, ``sites.*.properties.n_buildings``, ``sites.*.properties.h_std``, ``sites.*.name``, ``sites.*.gridiv``
:Runs after: none
:Implementation: ``supy.data_model.validation.catalogue.site_rules.validate_site_scheme_scalars_present``

.. _validation-rule-morphology:

``morphology``
~~~~~~~~~~~~~~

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

:Category: ``LAND_COVER``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``land_cover.frontal_area``, ``value.out_of_range``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: sites with buildings or trees (sfr > 0)
:Readiness level: ``config_runnable``
:Reads: ``model.physics.frontal_area_index``, ``sites.*.properties.land_cover``, ``sites.*.properties.surfacearea``, ``sites.*.properties.n_buildings``
:Runs after: :ref:`land_cover <validation-rule-land-cover>`
:Implementation: ``supy.data_model.validation.catalogue.physics_rules.validate_roughness_element_morphology``

.. _validation-rule-land-cover-sum-kernel:

``land_cover_sum_kernel``
~~~~~~~~~~~~~~~~~~~~~~~~~

For each site, sums the surface fractions (``sfr``) under
``properties.land_cover``. A total within 1e-6 of 1.0 passes, a total within
1e-4 is a non-blocking warning, and a larger difference is a blocking error.
All-zero, non-finite or out-of-range fractions are also blocking errors.

:Category: ``LAND_COVER``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``field.missing``, ``field.needed_by_scheme``, ``land_cover.all_fractions_zero``, ``land_cover.fraction_drift``, ``land_cover.fraction_sum``, ``value.not_finite``, ``value.out_of_range``, ``value.wrong_type``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: always
:Readiness level: ``config_runnable``
:Reads: ``sites.*.properties.land_cover``
:Runs after: none

.. _validation-rule-land-cover-fraction-fix:

``land_cover_fraction_fix``
~~~~~~~~~~~~~~~~~~~~~~~~~~~

When a site's surface fractions sum to within 1e-4 of 1.0 but not within 1e-6,
proposes adding the remainder to the ``sfr`` of the largest surface whose
adjustment does not cross a building- or canopy-fraction threshold, so that the
fractions sum to exactly 1.0.

:Category: ``LAND_COVER``
:Kind: ``check``
:Blocking class: ``advisory``
:Problem codes: ``land_cover.fraction_drift``, ``validator.fix_oscillation``
:Errors block: no (all profiles)
:Fix: ``unique``
:Verdict on a finding: ``auto_fix`` (all profiles)
:Changes physics: no
:Removes values: no
:Needs consent: no
:Applies when: land-cover sum drift within 1e-4
:Readiness level: ``config_runnable``
:Reads: ``sites.*.properties.land_cover``
:Writes: ``sites.*.properties.land_cover``
:Runs after: :ref:`land_cover <validation-rule-land-cover>`

``sites[*].properties.irrigation``
----------------------------------

.. _validation-rule-active-scheme-nulls:

``active_scheme_nulls``
~~~~~~~~~~~~~~~~~~~~~~~

Check for explicit nulls that an active scheme reads.

A null on a defaulted land-cover parameter, or on a day of an
anthropogenic emissions or irrigation profile, is dropped from the engine
input instead of keeping the default, so the run is refused (gh#2087,
gh#2309). The kernels are shared with ``SUEWSConfig.validate_for_engine``.

:Category: ``LAND_COVER``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``field.missing``, ``field.needed_by_scheme``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: always
:Readiness level: ``run_ready``
:Reads: ``sites.*.name``, ``sites.*.gridiv``, ``model.physics.emissions``, ``model.physics.storage_heat``, ``model.physics.water_use``, ``sites.*.properties.land_cover.*.sfr``, ``sites.*.properties.land_cover.*.soil_store_capacity``, ``sites.*.properties.land_cover.*.min_res_bioco2``, ``sites.*.properties.land_cover.*.alpha_enh_bioco2``, ``sites.*.properties.land_cover.*.beta_enh_bioco2``, ``sites.*.properties.land_cover.*.ohm_threshold_summer_winter``, ``sites.*.properties.land_cover.*.ohm_threshold_wet_dry``, ``sites.*.properties.anthropogenic_emissions.heat.baset_cooling``, ``sites.*.properties.anthropogenic_emissions.heat.baset_heating``, ``sites.*.properties.anthropogenic_emissions.heat.qf0_beu``, ``sites.*.properties.anthropogenic_emissions.heat.popdensdaytime``, ``sites.*.properties.anthropogenic_emissions.heat.qf_a``, ``sites.*.properties.anthropogenic_emissions.heat.qf_b``, ``sites.*.properties.anthropogenic_emissions.heat.qf_c``, ``sites.*.properties.anthropogenic_emissions.heat.ah_min``, ``sites.*.properties.anthropogenic_emissions.heat.ah_slope_heating``, ``sites.*.properties.anthropogenic_emissions.heat.ah_slope_cooling``, ``sites.*.properties.anthropogenic_emissions.co2.emission_factor_co2_vehicle``, ``sites.*.properties.anthropogenic_emissions.co2.traffic_rate``, ``sites.*.properties.irrigation.daywat``, ``sites.*.properties.irrigation.daywatper``
:Runs after: none
:Implementation: ``supy.data_model.validation.catalogue.engine_contract_rules.validate_active_scheme_nulls``

.. _validation-rule-hourly-profile-complete:

``hourly_profile_complete``
~~~~~~~~~~~~~~~~~~~~~~~~~~~

Check hourly coverage, slot values and day/night bounds for the four owners.

Omitted profile blocks and empty mappings (``{}``) default to complete
profiles. For anthropogenic emissions and irrigation, an active 24-hour
profile block set explicitly to null reports its read-condition absent-field
code (``field.needed_by_scheme``) rather than ``profile.incomplete``; a
non-mapping profile value, missing day mapping, or incomplete or malformed
profile stays ``profile.incomplete`` (or ``profile.bad_keys``). For
``snow.snow_profile_24hr``, ``snow_block_present`` owns absent or
non-mapping profile diagnostics and this rule validates only supplied
mapping profiles.

:Category: ``EMISSIONS``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``field.needed_by_scheme``, ``profile.bad_keys``, ``profile.incomplete``, ``value.not_finite``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: An hourly profile is active or a supplied inactive profile is malformed.
:Readiness level: ``config_runnable``
:Reads: ``sites.*.name``, ``sites.*.gridiv``, ``model.physics.emissions``, ``model.physics.snow_use``, ``model.physics.water_use``, ``sites.*.properties.land_cover``, ``sites.*.properties.anthropogenic_emissions``, ``sites.*.properties.irrigation``, ``sites.*.properties.snow``
:Runs after: none
:Implementation: ``supy.data_model.validation.catalogue.emissions_rules.validate_hourly_profile_complete``

.. _validation-rule-irrigation-weekday-flags:

``irrigation_weekday_flags``
~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Check every supplied weekday flag when water use is modelled.

The engine reads each flag as an on/off switch. Each must be 0 or 1,
even when no other weekday enables irrigation.

:Category: ``IRRIGATION``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``value.not_allowed``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: modelled water use (water_use == 0)
:Readiness level: ``config_runnable``
:Reads: ``model.physics.water_use``, ``sites.*.properties.irrigation.daywat``, ``sites.*.gridiv``, ``sites.*.name``
:Runs after: none
:Implementation: ``supy.data_model.validation.catalogue.other_rules.validate_irrigation_weekday_flags``

.. _validation-rule-irrigation:

``irrigation``
~~~~~~~~~~~~~~

Validate the irrigation window for sites with modelled irrigation.

Applies only where irrigation is modelled (``water_use`` is 0 and
irrigation is enabled on at least one day of the week through
``daywat``). The start and end days of the irrigation season,
``ie_start`` and ``ie_end``, are either both null (no irrigation
window) or both integer days of the year: 1 to 365 in a non-leap
model year, otherwise 1 to 366. Setting only one of them is an error.
Outside the tropics, an advisory is added when a window falls outside
the local warm season.

:Category: ``IRRIGATION``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``field.missing``, ``field.needed_by_scheme``, ``irrigation.season_unusual``, ``irrigation.window_incomplete``, ``value.not_finite``, ``value.out_of_range``, ``value.wrong_type``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: active modelled irrigation (water_use == 0 and any daywat == 1)
:Readiness level: ``config_runnable``
:Reads: ``model.physics.water_use``, ``model.control.start_time``, ``sites.*.gridiv``, ``sites.*.properties.irrigation``, ``sites.*.properties.lat``, ``sites.*.name``
:Runs after: :ref:`geographic <validation-rule-geographic>`
:Implementation: ``supy.data_model.validation.catalogue.other_rules.validate_irrigation_parameters``

.. _validation-rule-irrigation-engine-inputs-present:

``irrigation_engine_inputs_present``
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Refuse irrigation inputs the engine reads that are null or unusable.

Under modelled irrigation (``water_use`` modelled and a ``daywat`` flag
of 1) ``h_maintain`` is needed and ``faut`` must be a finite number in
[0, 1]; under modelled irrigation or observed water use
``internalwateruse_h`` is needed; whenever water use is modelled no
land-cover ``irrigation_fraction`` may be set to null. Wherever it is not
read, ``faut`` must still not be NaN or infinite.

An omitted field takes its model default (``h_maintain`` and
``internalwateruse_h`` have none); an inactive placeholder such as
``"TBD"`` is not reported.

:Category: ``IRRIGATION``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``field.missing``, ``field.needed_by_scheme``, ``value.not_finite``, ``value.out_of_range``, ``value.wrong_type``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: always; each input only where water use reads it
:Readiness level: ``config_runnable``
:Reads: ``model.physics.water_use``, ``sites.*.properties.irrigation``, ``sites.*.properties.land_cover``, ``sites.*.name``, ``sites.*.gridiv``
:Runs after: :ref:`irrigation <validation-rule-irrigation>`
:Implementation: ``supy.data_model.validation.catalogue.site_rules.validate_irrigation_engine_inputs_present``

``sites[*].properties.vertical_layers``
---------------------------------------

.. _validation-rule-vertical-layer-dimensions:

``vertical_layer_dimensions``
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Applies when vertical layers are in use (EHC storage heat or SPARTACUS
radiation). Each site's ``vertical_layers.nlayer`` must be an integer from 1 to
15; ``building_frac`` and ``building_scale`` must have ``nlayer`` entries and
``height`` ``nlayer`` + 1. With SPARTACUS, ``veg_frac``, ``veg_scale``,
``veg_ext``, ``roofs``, ``walls`` and the initial-state ``roofs`` and ``walls``
are checked too. Every length mismatch is a blocking error; arrays that are too
short are padded with nulls for the user to fill in.

:Category: ``STRUCTURE``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``field.missing``, ``field.needed_by_scheme``, ``value.not_allowed``, ``value.not_finite``, ``value.out_of_range``, ``value.wrong_order``, ``value.wrong_type``, ``vertical_layers.dimension_mismatch``, ``vertical_layers.too_many``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: vertical_layers active (EHC or SPARTACUS)
:Readiness level: ``config_runnable``
:Reads: ``model.physics``, ``sites.*.name``, ``sites.*.gridiv``, ``sites.*.properties.vertical_layers``, ``sites.*.initial_states``
:Runs after: none
:Implementation: ``supy.data_model.validation.catalogue.spartacus_ehc_rules.validate_dimensions``

``sites[*].properties.building_archetype`` and ``stebbs``
---------------------------------------------------------

.. _validation-rule-spartacus-geometry:

``spartacus_geometry``
~~~~~~~~~~~~~~~~~~~~~~

Check the radiation domain, combined occupancy and vegetation canopy.

:Category: ``PHYSICS``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``spartacus.fraction_sum``, ``spartacus.ground_veg_missing``, ``spartacus.height_exceeds_domain``, ``spartacus.veg_above_canopy``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: SPARTACUS active
:Readiness level: ``config_runnable``
:Reads: ``sites.*.name``, ``sites.*.gridiv``, ``model.physics.net_radiation``, ``sites.*.properties.vertical_layers``, ``sites.*.properties.land_cover``, ``model.physics.stebbs``, ``sites.*.properties.building_archetype``
:Runs after: none
:Implementation: ``supy.data_model.validation.catalogue.spartacus_ehc_rules.validate_geometry``

.. _validation-rule-archetype-properties:

``archetype_properties``
~~~~~~~~~~~~~~~~~~~~~~~~

Validate the radiation properties of the building archetype.

Applies when STEBBS is active. For the wall and the
roof of each site's ``building_archetype``, the external reflectivity,
absorptivity and transmissivity must sum to 1.

:Category: ``Archetype``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``building.facet_radiation_sum``, ``field.missing``, ``field.needed_by_scheme``, ``value.not_finite``, ``value.out_of_range``, ``value.wrong_type``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: STEBBS active
:Readiness level: ``config_runnable``
:Reads: ``model.physics.stebbs``, ``sites.*.properties.building_archetype``
:Runs after: :ref:`option_dependencies <validation-rule-option-dependencies>`
:Implementation: ``supy.data_model.validation.catalogue.stebbs_rules.check_archetype_properties``

.. _validation-rule-occupants-metabolism:

``occupants_metabolism``
~~~~~~~~~~~~~~~~~~~~~~~~

Check that occupancy and the metabolism profile agree.

Applies when STEBBS is active. When a site's
``building_archetype.occupants`` is 0, every entry of
``profile_metabolism`` in the ``working_day`` and ``holiday`` profiles
must be 0 or null; nonzero entries are errors.

:Category: ``MODEL_OPTIONS``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``stebbs.metabolism_without_occupants``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: STEBBS active
:Readiness level: ``config_runnable``
:Reads: ``model.physics.stebbs``, ``sites.*.properties.building_archetype``
:Runs after: :ref:`option_dependencies <validation-rule-option-dependencies>`
:Implementation: ``supy.data_model.validation.catalogue.stebbs_rules.check_occupants_metabolism``

.. _validation-rule-daylight-control:

``daylight_control``
~~~~~~~~~~~~~~~~~~~~

Validate the STEBBS daylight-control switch.

Applies when STEBBS is active. When set,
``daylight_control`` must be 0 (off) or 1 (on); when it is 1,
``threshold_lighting_illuminance`` must be provided. An unset switch is
not reported by this rule.

:Category: ``MODEL_OPTIONS``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``field.missing``, ``field.needed_by_scheme``, ``value.not_allowed``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: STEBBS active
:Readiness level: ``config_runnable``
:Reads: ``model.physics.stebbs``, ``sites.*.properties.stebbs``
:Runs after: :ref:`option_dependencies <validation-rule-option-dependencies>`
:Implementation: ``supy.data_model.validation.catalogue.stebbs_rules.check_daylight_control``

.. _validation-rule-internal-shading:

``internal_shading``
~~~~~~~~~~~~~~~~~~~~

Validate the STEBBS internal window-shading controls.

Applies when STEBBS is active. When set,
``internal_shading`` must be 0, 1 or 2, and the shading inputs the
selected mode needs (``reduction_factor_shading``,
``temperature_threshold_shading`` and ``radiation_threshold_shading``)
must be set and within bounds, checked with the same invariant the data
model applies.
An unset mode is not reported by this rule.

:Category: ``MODEL_OPTIONS``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``field.missing``, ``field.needed_by_scheme``, ``value.not_allowed``, ``value.not_finite``, ``value.out_of_range``, ``value.wrong_type``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: STEBBS active
:Readiness level: ``config_runnable``
:Reads: ``model.physics.stebbs``, ``sites.*.properties.stebbs``
:Runs after: :ref:`option_dependencies <validation-rule-option-dependencies>`
:Implementation: ``supy.data_model.validation.catalogue.stebbs_rules.check_internal_shading``

.. _validation-rule-stebbs-props:

``stebbs_props``
~~~~~~~~~~~~~~~~

Validate the STEBBS hot-water flow profile.

Applies when STEBBS is active. Every entry of
``profile_flow_hot_water`` in the ``working_day`` and ``holiday`` profiles
must be 0 or 1.

:Category: ``MODEL_OPTIONS``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``value.not_allowed``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: STEBBS active
:Readiness level: ``config_runnable``
:Reads: ``model.physics.stebbs``, ``sites.*.properties.stebbs``
:Runs after: :ref:`option_dependencies <validation-rule-option-dependencies>`
:Implementation: ``supy.data_model.validation.catalogue.stebbs_rules.check_stebbs_properties``

.. _validation-rule-ten-minute-profile-keys:

``ten_minute_profile_keys``
~~~~~~~~~~~~~~~~~~~~~~~~~~~

Require unambiguous 10-minute step keys even in inactive profiles.

:Category: ``MODEL_OPTIONS``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``profile.bad_keys``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: always
:Readiness level: ``config_runnable``
:Reads: ``model.physics.stebbs``, ``sites.*.name``, ``sites.*.gridiv``, ``sites.*.properties.stebbs``, ``sites.*.properties.building_archetype``
:Runs after: none
:Implementation: ``supy.data_model.validation.catalogue.stebbs_rules.check_profile_keys``

.. _validation-rule-stebbs-blocks-present:

``stebbs_blocks_present``
~~~~~~~~~~~~~~~~~~~~~~~~~

Require both active STEBBS blocks or the temperatures consumed by storage heat.

:Category: ``MODEL_OPTIONS``
:Kind: ``check``
:Blocking class: ``experimental_feature``
:Problem codes: ``field.missing``, ``field.needed_by_scheme``, ``value.not_finite``, ``value.out_of_range``, ``value.wrong_type``
:Errors block: yes in ``public``; no in ``dev``
:Fix: ``none``
:Verdict on an error: ``needs_input`` in ``public``; ``notice`` in ``dev``
:Applies when: STEBBS active or storage heat consumes shared temperatures
:Readiness level: ``config_runnable``
:Reads: ``model.physics.stebbs``, ``sites.*.name``, ``sites.*.gridiv``, ``sites.*.properties.stebbs``, ``sites.*.properties.building_archetype``, ``model.physics.storage_heat``, ``model.physics.ehc_surface_coupling``
:Runs after: none
:Implementation: ``supy.data_model.validation.catalogue.stebbs_rules.check_blocks``

.. _validation-rule-stebbs-ten-minute-profiles-complete:

``stebbs_ten_minute_profiles_complete``
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Require 144 finite values on both days of each consumed profile.

A supplied non-null profile that is not a mapping (such as ``[]``) is
reported here once. An explicit ``null`` profile is left to
``stebbs_required_parameters``, and any non-mapping scheduled setpoint
profile to ``setpoint``, so each malformed container gives one finding.

:Category: ``MODEL_OPTIONS``
:Kind: ``check``
:Blocking class: ``experimental_feature``
:Problem codes: ``field.missing``, ``field.needed_by_scheme``, ``field.unknown``, ``profile.bad_keys``, ``profile.incomplete``, ``scheme.unknown_name``, ``value.invalid``, ``value.not_allowed``, ``value.not_finite``, ``value.out_of_range``, ``value.wrong_type``
:Errors block: yes in ``public``; no in ``dev``
:Fix: ``none``
:Verdict on an error: ``needs_input`` in ``public``; ``notice`` in ``dev``
:Applies when: STEBBS active
:Readiness level: ``config_runnable``
:Reads: ``model.physics.stebbs``, ``sites.*.name``, ``sites.*.gridiv``, ``sites.*.properties.stebbs``, ``sites.*.properties.building_archetype``
:Runs after: none
:Implementation: ``supy.data_model.validation.catalogue.stebbs_rules.check_profiles``

.. _validation-rule-stebbs-required-parameters:

``stebbs_required_parameters``
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Require consumed STEBBS inputs whose presence no other rule checks.

Missing inputs such as ``depth_ground`` are reported even if the setpoint
or capacitance option is invalid. Only checks that need the invalid
option are skipped.

:Category: ``MODEL_OPTIONS``
:Kind: ``check``
:Blocking class: ``experimental_feature``
:Problem codes: ``field.missing``, ``field.needed_by_scheme``
:Errors block: yes in ``public``; no in ``dev``
:Fix: ``none``
:Verdict on an error: ``needs_input`` in ``public``; ``notice`` in ``dev``
:Applies when: STEBBS active
:Readiness level: ``config_runnable``
:Reads: ``model.physics.stebbs``, ``sites.*.name``, ``sites.*.gridiv``, ``sites.*.properties.stebbs``, ``sites.*.properties.building_archetype``
:Runs after: none
:Implementation: ``supy.data_model.validation.catalogue.stebbs_rules.check_required_parameters``

.. _validation-rule-same-surface-property-uniform:

``same_surface_property_uniform``
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Require uniform wall or roof layer values equal to the archetype.

:Category: ``MODEL_OPTIONS``
:Kind: ``check``
:Blocking class: ``experimental_feature``
:Problem codes: ``building.same_value_archetype_differs``, ``building.same_value_layers_differ``, ``building.same_value_no_layers``, ``field.missing``, ``field.needed_by_scheme``, ``value.not_finite``, ``value.out_of_range``, ``value.wrong_type``
:Errors block: yes in ``public``; no in ``dev``
:Fix: ``none``
:Verdict on an error: ``needs_input`` in ``public``; ``notice`` in ``dev``
:Applies when: STEBBS active and a same-surface switch enabled
:Readiness level: ``config_runnable``
:Reads: ``model.physics.stebbs``, ``sites.*.name``, ``sites.*.gridiv``, ``sites.*.properties.stebbs``, ``sites.*.properties.building_archetype``, ``sites.*.properties.vertical_layers``
:Runs after: none
:Implementation: ``supy.data_model.validation.catalogue.stebbs_rules.check_uniform_surfaces``

.. _validation-rule-setpoint:

``setpoint``
~~~~~~~~~~~~

Validate the heating and cooling setpoint configuration.

Applies when STEBBS is active. The inputs checked
depend on the STEBBS ``setpoint`` option.

- With ``setpoint`` 0 or 1, ``setpoint_temperature_heating_air`` and
  ``setpoint_temperature_cooling_air`` must be set in each site's
  ``building_archetype``.
- With ``setpoint`` 2, require heating and cooling profile mappings.
  The profile completeness rule checks their days and slots. Warn
  for finite heating values >= 30.0 degC and cooling values <= 15.0 degC.

:Category: ``MODEL_OPTIONS``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``field.missing``, ``field.needed_by_scheme``, ``stebbs.setpoint_unusual``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: STEBBS active
:Readiness level: ``config_runnable``
:Reads: ``model.physics.stebbs``, ``sites.*.properties.building_archetype``
:Runs after: :ref:`option_dependencies <validation-rule-option-dependencies>`
:Implementation: ``supy.data_model.validation.catalogue.stebbs_rules.validate_model_option_setpoint``

.. _validation-rule-rcmethod:

``rcmethod``
~~~~~~~~~~~~

Validate building-material inputs for the STEBBS capacitance option.

Applies when STEBBS is enabled. With ``capacitance`` set to 1, the outer
heat-capacity fraction of the roof and of the wall must be provided and
lie strictly between 0 and 1. With ``capacitance`` set to 2, the outer
layer thickness, conductivity, density and specific heat capacity of the
roof and wall must be provided and non-null, and the values that will be
used are listed for review.

:Category: ``MODEL_OPTIONS``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``field.missing``, ``field.needed_by_scheme``, ``stebbs.facet_parameters_used``, ``value.not_finite``, ``value.out_of_range``, ``value.wrong_type``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: STEBBS enabled
:Readiness level: ``config_runnable``
:Reads: ``model.physics.stebbs``, ``sites.*.properties.building_archetype``
:Runs after: :ref:`option_dependencies <validation-rule-option-dependencies>`
:Implementation: ``supy.data_model.validation.catalogue.physics_rules.validate_model_option_rcmethod``

.. _validation-rule-same-albedo:

``same_albedo``
~~~~~~~~~~~~~~~

Advise when facet albedos are not checked against the archetype.

Applies when STEBBS is enabled. When ``same_albedo_wall`` (or
``same_albedo_roof``) is 0, each site receives an advisory listing the
vertical-layer wall (or roof) albedos and the archetype's external
reflectivity, because their consistency is then not checked.

:Category: ``MODEL_OPTIONS``
:Kind: ``check``
:Blocking class: ``advisory``
:Problem codes: ``building.same_value_unchecked``
:Errors block: no (all profiles)
:Fix: ``none``
:Verdict on an error: ``notice`` (all profiles)
:Applies when: STEBBS enabled
:Readiness level: ``config_runnable``
:Reads: ``model.physics.stebbs``, ``sites.*.properties.vertical_layers``, ``sites.*.properties.building_archetype``
:Runs after: :ref:`option_dependencies <validation-rule-option-dependencies>`
:Implementation: ``supy.data_model.validation.catalogue.physics_rules.validate_model_option_same_albedo``

.. _validation-rule-same-emissivity:

``same_emissivity``
~~~~~~~~~~~~~~~~~~~

Advise when facet emissivities are not checked against the archetype.

Applies when STEBBS is enabled. When ``same_emissivity_wall`` (or
``same_emissivity_roof``) is 0, each site receives an advisory listing
the vertical-layer wall (or roof) emissivities and the archetype's
external emissivity, because their consistency is then not checked.

:Category: ``MODEL_OPTIONS``
:Kind: ``check``
:Blocking class: ``advisory``
:Problem codes: ``building.same_value_unchecked``
:Errors block: no (all profiles)
:Fix: ``none``
:Verdict on an error: ``notice`` (all profiles)
:Applies when: STEBBS enabled
:Readiness level: ``config_runnable``
:Reads: ``model.physics.stebbs``, ``sites.*.properties.vertical_layers``, ``sites.*.properties.building_archetype``
:Runs after: :ref:`option_dependencies <validation-rule-option-dependencies>`
:Implementation: ``supy.data_model.validation.catalogue.physics_rules.validate_model_option_same_emissivity``

.. _validation-rule-rcmethod-capacity-fix:

``rcmethod_capacity_fix``
~~~~~~~~~~~~~~~~~~~~~~~~~

When STEBBS is active and ``model.physics.stebbs.capacitance`` is 0, proposes
setting the archetype's external heat-capacity fractions of roof and wall,
``fraction_heat_capacity_roof_external`` and
``fraction_heat_capacity_wall_external``, to 0.5.

:Category: ``MODEL_OPTIONS``
:Kind: ``check``
:Blocking class: ``advisory``
:Problem codes: ``field.omitted``, ``field.unused_value``, ``validator.fix_oscillation``
:Errors block: no (all profiles)
:Fix: ``unique``
:Verdict on a finding: ``suggest`` (all profiles)
:Changes physics: yes
:Removes values: no
:Needs consent: yes
:Applies when: STEBBS active and capacitance == 0
:Readiness level: ``config_runnable``
:Reads: ``model.physics.stebbs``, ``sites.*.properties.building_archetype``
:Writes: ``sites.*.properties.building_archetype``
:Runs after: :ref:`rcmethod <validation-rule-rcmethod>`

.. _validation-rule-setpoint-cleanup:

``setpoint_cleanup``
~~~~~~~~~~~~~~~~~~~~

When STEBBS is active, removes the setpoint inputs the selected
``model.physics.stebbs.setpoint`` option does not use: with ``setpoint`` 2 it
proposes nulling the scalar ``setpoint_temperature_heating_air`` and
``setpoint_temperature_cooling_air``; with 0 or 1 it proposes nulling the
corresponding ``profile_setpoint_temperature_*`` profiles.

:Category: ``MODEL_OPTIONS``
:Kind: ``check``
:Blocking class: ``advisory``
:Problem codes: ``field.unused_value``, ``validator.fix_oscillation``
:Errors block: no (all profiles)
:Fix: ``unique``
:Verdict on a finding: ``suggest`` (all profiles)
:Changes physics: no
:Removes values: yes
:Needs consent: yes
:Applies when: STEBBS active with unused setpoint scalars or profiles
:Readiness level: ``config_runnable``
:Reads: ``model.physics.stebbs``, ``sites.*.properties.building_archetype``
:Writes: ``sites.*.properties.building_archetype``
:Runs after: :ref:`setpoint <validation-rule-setpoint>`

.. _validation-rule-wwr-wall-window-cleanup:

``wwr_wall_window_cleanup``
~~~~~~~~~~~~~~~~~~~~~~~~~~~

When STEBBS is active, reads each site's
``building_archetype.ratio_window_to_wall``. At 0 it proposes nulling the
window properties; at 1 it proposes nulling the external-wall properties,
except the wall thickness, density and specific heat capacity when
``capacitance`` is ``parameterise``, which still reads them. A ratio of 1
together with ``same_albedo_wall`` or ``same_emissivity_wall`` set to 1 is a
blocking contradiction, and no fixes are applied.

:Category: ``MODEL_OPTIONS``
:Kind: ``check``
:Blocking class: ``advisory``
:Problem codes: ``field.unused_value``, ``validator.fix_oscillation``
:Errors block: no (all profiles)
:Fix: ``unique``
:Verdict on a finding: ``suggest`` (all profiles)
:Changes physics: no
:Removes values: yes
:Needs consent: yes
:Applies when: STEBBS active with WWR == 0 or WWR == 1
:Readiness level: ``config_runnable``
:Reads: ``model.physics.stebbs``, ``sites.*.properties.building_archetype``, ``sites.*.properties.stebbs``
:Writes: ``sites.*.properties.building_archetype``, ``sites.*.properties.stebbs``
:Runs after: :ref:`archetype_properties <validation-rule-archetype-properties>`, :ref:`same_albedo <validation-rule-same-albedo>`, :ref:`same_emissivity <validation-rule-same-emissivity>`

``sites[*].initial_states``
---------------------------

.. _validation-rule-vegetation-albedo-range:

``vegetation_albedo_range``
~~~~~~~~~~~~~~~~~~~~~~~~~~~

Check the albedo range of evergreen trees, deciduous trees and grass.

``alb_min`` and ``alb_max`` must lie in [0, 1] with ``alb_min <=
alb_max``, and a supplied initial albedo ``alb_id`` must lie between
them. With ``strict_initial_state_bounds: false`` (legacy table sets),
an ``alb_id`` outside the range is a warning instead of an error.

:Category: ``LAND_COVER``
:Kind: ``check``
:Blocking class: ``invariant``
:Problem codes: ``field.missing``, ``field.needed_by_scheme``, ``initial_state.albedo_relaxed_bound``, ``value.not_finite``, ``value.out_of_range``, ``value.wrong_order``, ``value.wrong_type``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: always
:Readiness level: ``config_runnable``
:Reads: ``sites.*.name``, ``sites.*.gridiv``, ``sites.*.properties.land_cover``, ``sites.*.initial_states``, ``strict_initial_state_bounds``
:Runs after: none
:Implementation: ``supy.data_model.validation.catalogue.land_cover_rules.validate_vegetation_albedo_range``

.. _validation-rule-snow-initial-states-range:

``snow_initial_states_range``
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Check initial snow albedo, fractions, stores and density.

:Category: ``MODEL_OPTIONS``
:Kind: ``check``
:Blocking class: ``experimental_feature``
:Problem codes: ``field.missing``, ``field.needed_by_scheme``, ``value.not_finite``, ``value.out_of_range``, ``value.wrong_type``
:Errors block: yes in ``public``; no in ``dev``
:Fix: ``none``
:Verdict on an error: ``needs_input`` in ``public``; ``notice`` in ``dev``
:Applies when: snow_use is enabled
:Readiness level: ``config_runnable``
:Reads: ``model.physics.snow_use``, ``sites.*.name``, ``sites.*.gridiv``, ``sites.*.initial_states``
:Runs after: none
:Implementation: ``supy.data_model.validation.catalogue.snow_rules.validate_snow_states``

.. _validation-rule-veg-albedo:

``veg_albedo``
~~~~~~~~~~~~~~

Report vegetated surfaces whose initial albedo is unset.

For each active evergreen-tree, deciduous-tree or grass surface
(``sfr > 0``) whose initial-state ``alb_id`` is null, an informational
notice states that the albedo will be derived from the leaf area index
state when the configuration is loaded.

:Category: ``SEASONAL``
:Kind: ``check``
:Blocking class: ``advisory``
:Problem codes: ``initial_state.computed_at_run``
:Errors block: no (all profiles)
:Fix: ``none``
:Verdict on an error: ``notice`` (all profiles)
:Applies when: active vegetated surfaces (sfr > 0)
:Readiness level: ``config_runnable``
:Reads: ``sites.*.properties.land_cover``, ``sites.*.initial_states``
:Runs after: :ref:`land_cover <validation-rule-land-cover>`
:Implementation: ``supy.data_model.validation.catalogue.other_rules.check_missing_vegetation_albedo``

.. _validation-rule-initial-state-temperatures:

``initial_state_temperatures``
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Using the CRU monthly mean air temperature for the site's ``lat`` and ``lng``
in the month of the start date, proposes initial surface ``temperature`` (all
layers), ``tsfc`` and ``tin``, including those of the initial-state ``roofs``
and ``walls``. With STEBBS enabled, also proposes the initial indoor and
outdoor air temperatures and the monthly and annual air-temperature metrics.
Only fields that are present and differ from the target are changed.

:Category: ``SEASONAL``
:Kind: ``check``
:Blocking class: ``advisory``
:Problem codes: ``initial_state.seasonal_value``, ``validator.fix_oscillation``
:Errors block: no (all profiles)
:Fix: ``unique``
:Verdict on a finding: ``suggest`` (all profiles)
:Changes physics: yes
:Removes values: no
:Needs consent: yes
:Applies when: start_date and site coordinates available
:Readiness level: ``config_runnable``
:Reads: ``model.control.start_time``, ``model.physics.stebbs``, ``sites.*.properties.lat``, ``sites.*.properties.lng``, ``sites.*.properties.stebbs``, ``sites.*.initial_states``
:Writes: ``sites.*.initial_states``, ``sites.*.properties.stebbs``
:Runs after: :ref:`geographic <validation-rule-geographic>`

.. _validation-rule-seasonal-lai-albedo:

``seasonal_lai_albedo``
~~~~~~~~~~~~~~~~~~~~~~~

Works out the season at the start date from the site latitude. For active
deciduous trees, proposes an initial leaf area index ``lai_id`` (``lai_min`` in
winter, ``lai_max`` in summer, their mean in spring and autumn). For active
grass and tree surfaces, proposes an initial albedo ``alb_id`` from ``alb_min``
and ``alb_max``: the summer value (``alb_min`` for grass, ``alb_max`` for
trees) in summer and in the tropics, the opposite in winter, and their midpoint
in spring and autumn, where only an ``alb_id`` that is already set is changed.
In summer and in the tropics, proposes removing the initial snow albedo
``snowalb``.

:Category: ``SEASONAL``
:Kind: ``check``
:Blocking class: ``advisory``
:Problem codes: ``initial_state.seasonal_value``, ``validator.fix_oscillation``
:Errors block: no (all profiles)
:Fix: ``unique``
:Verdict on a finding: ``suggest`` (all profiles)
:Changes physics: yes
:Removes values: yes
:Needs consent: yes
:Applies when: start_date and site latitude available
:Readiness level: ``config_runnable``
:Reads: ``model.control.start_time``, ``sites.*.properties.lat``, ``sites.*.properties.land_cover``, ``sites.*.initial_states``
:Writes: ``sites.*.initial_states``
:Runs after: :ref:`geographic <validation-rule-geographic>`, :ref:`land_cover <validation-rule-land-cover>`

.. _validation-rule-soilstore-initialisation:

``soilstore_initialisation``
~~~~~~~~~~~~~~~~~~~~~~~~~~~~

For each active non-water surface with a soil-store capacity of at least 10 mm,
inspects the initial ``soilstore``. A null value gets a proposed value of half
the capacity (at least 10 mm); a value above capacity is reduced to the
capacity. An omitted value is reduced to the capacity only when the 150 mm
default would exceed it. A supplied value from zero to the capacity is kept,
including one below 10 mm, which the ``land_cover`` rule reports as a dry
start.

:Category: ``INITIAL_STATES``
:Kind: ``check``
:Blocking class: ``advisory``
:Problem codes: ``field.omitted``, ``validator.fix_oscillation``, ``value.out_of_range``
:Errors block: no (all profiles)
:Fix: ``unique``
:Verdict on a finding: ``suggest`` (all profiles)
:Changes physics: yes
:Removes values: no
:Needs consent: yes
:Applies when: active non-water surfaces with a null or over-capacity soilstore
:Readiness level: ``config_runnable``
:Reads: ``sites.*.properties.land_cover``, ``sites.*.initial_states``
:Writes: ``sites.*.initial_states``
:Runs after: :ref:`land_cover <validation-rule-land-cover>`

Entry and validator diagnostics
-------------------------------

.. _validation-rule-file-not-found:

``file_not_found``
~~~~~~~~~~~~~~~~~~

Reports when the requested configuration file path does not exist before YAML
loading begins.

:Category: ``PIPELINE``
:Kind: ``diagnostic``
:Blocking class: ``invariant``
:Problem codes: ``document.not_found``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: configuration path does not exist
:Readiness level: ``config_runnable``
:Reads: none
:Runs after: none

.. _validation-rule-read-error:

``read_error``
~~~~~~~~~~~~~~

Reports when an existing configuration file cannot be read from disk or decoded
as UTF-8 text.

:Category: ``PIPELINE``
:Kind: ``diagnostic``
:Blocking class: ``invariant``
:Problem codes: ``document.unreadable``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: configuration file cannot be read or decoded
:Readiness level: ``config_runnable``
:Reads: none
:Runs after: none

.. _validation-rule-yaml-parse-error:

``yaml_parse_error``
~~~~~~~~~~~~~~~~~~~~

Reports when the configuration text cannot be parsed as valid YAML, including
syntax errors and duplicate mapping keys detected during loading.

:Category: ``PIPELINE``
:Kind: ``diagnostic``
:Blocking class: ``invariant``
:Problem codes: ``document.yaml_syntax``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: YAML parsing fails
:Readiness level: ``config_runnable``
:Reads: none
:Runs after: none

.. _validation-rule-yaml-not-mapping:

``yaml_not_mapping``
~~~~~~~~~~~~~~~~~~~~

Reports when the top-level YAML document is not a key-value mapping (for
example a list, scalar, or empty file).

:Category: ``STRUCTURE``
:Kind: ``diagnostic``
:Blocking class: ``invariant``
:Problem codes: ``document.not_mapping``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: top-level YAML document is not a mapping
:Readiness level: ``config_runnable``
:Reads: none
:Runs after: none

.. _validation-rule-invalid-document:

``invalid_document``
~~~~~~~~~~~~~~~~~~~~

Reports when a YAML document or in-memory configuration violates document-graph
constraints, such as disallowed aliases or aliased shared containers.

:Category: ``PIPELINE``
:Kind: ``diagnostic``
:Blocking class: ``invariant``
:Problem codes: ``document.invalid``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: document graph contains disallowed aliases or cycles
:Readiness level: ``config_runnable``
:Reads: none
:Runs after: none

.. _validation-rule-spelling-clash:

``spelling_clash``
~~~~~~~~~~~~~~~~~~

Reports when a configuration supplies two conflicting spellings or aliases for
the same field within the same mapping (for example both a canonical field name
and a retired legacy alias).

:Category: ``PIPELINE``
:Kind: ``diagnostic``
:Blocking class: ``invariant``
:Problem codes: ``field.spelling_clash``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: conflicting field spellings or aliases appear together
:Readiness level: ``config_runnable``
:Reads: none
:Runs after: none

.. _validation-rule-normalisation-error:

``normalisation_error``
~~~~~~~~~~~~~~~~~~~~~~~

Reports when the loaded configuration cannot be normalised into the canonical
representation expected by the validator (for example a malformed physics
selector block).

:Category: ``STRUCTURE``
:Kind: ``diagnostic``
:Blocking class: ``invariant``
:Problem codes: ``document.normalisation_failed``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: configuration normalisation raises an error
:Readiness level: ``config_runnable``
:Reads: none
:Runs after: none

.. _validation-rule-schema-version:

``schema_version``
~~~~~~~~~~~~~~~~~~

Reports when the configuration declares a ``schema_version`` (or legacy version
metadata) that the validator cannot read or convert.

:Category: ``PIPELINE``
:Kind: ``diagnostic``
:Blocking class: ``invariant``
:Problem codes: ``document.schema_unsupported``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: declared schema version is unsupported or invalid
:Readiness level: ``config_runnable``
:Reads: none
:Runs after: none

.. _validation-rule-schema-converted:

``schema_converted``
~~~~~~~~~~~~~~~~~~~~

Emits a non-blocking warning when an older supported schema version is
converted in memory to the current schema before running checks.

:Category: ``PIPELINE``
:Kind: ``diagnostic``
:Blocking class: ``advisory``
:Problem codes: ``document.schema_older``
:Errors block: no (all profiles)
:Fix: ``none``
:Verdict on an error: ``notice`` (all profiles)
:Applies when: input uses an older supported schema version
:Readiness level: ``config_runnable``
:Reads: none
:Runs after: none

.. _validation-rule-older-schema-validation:

``older_schema_validation``
~~~~~~~~~~~~~~~~~~~~~~~~~~~

Reports structural JSON Schema errors (or an unexpected validation error) when
checking a file explicitly against a saved older schema version via the CLI.

:Category: ``PIPELINE``
:Kind: ``diagnostic``
:Blocking class: ``invariant``
:Problem codes: ``field.missing``, ``field.needed_by_scheme``, ``field.unknown``, ``scheme.unknown_name``, ``validator.internal_error``, ``value.invalid``, ``value.not_allowed``, ``value.out_of_range``, ``value.wrong_type``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: validating against a saved older JSON Schema
:Readiness level: ``config_runnable``
:Reads: none
:Runs after: none

.. _validation-rule-invalid-field-value:

``invalid_field_value``
~~~~~~~~~~~~~~~~~~~~~~~

Reports when a field's own value cannot be read or resolved (for example an
unknown physics scheme name, wrong type, non-finite number, or disallowed
null). Reported once per field while rules that depend on that field are marked
as ``blocked`` and listed in ``blocked_rules`` on this finding.

:Category: ``VALIDATOR``
:Kind: ``diagnostic``
:Blocking class: ``invariant``
:Problem codes: ``field.missing``, ``field.needed_by_scheme``, ``field.unknown``, ``scheme.unknown_name``, ``value.invalid``, ``value.not_allowed``, ``value.not_finite``, ``value.out_of_range``, ``value.wrong_type``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: a read or gating field has an invalid value
:Readiness level: ``config_runnable``
:Reads: none
:Runs after: none

.. _validation-rule-invalid-model-state:

``invalid_model_state``
~~~~~~~~~~~~~~~~~~~~~~~

Reports when a live ``SUEWSConfig`` instance fails pre-serialisation shape
checks or cannot be safely snapshotted or serialised for validation.

:Category: ``CONFIG_CONSISTENCY``
:Kind: ``diagnostic``
:Blocking class: ``invariant``
:Problem codes: ``config.invalid_state``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: a live SUEWSConfig cannot be snapshotted or serialised
:Readiness level: ``config_runnable``
:Reads: none
:Runs after: none

.. _validation-rule-site-structure:

``site_structure``
~~~~~~~~~~~~~~~~~~

Reports when a present ``sites`` section is null or not a list or mapping, or
when an entry in ``sites`` is not a mapping of site properties.

:Category: ``STRUCTURE``
:Kind: ``diagnostic``
:Blocking class: ``invariant``
:Problem codes: ``field.missing``, ``field.needed_by_scheme``, ``value.wrong_type``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: sites container or a site entry has the wrong shape
:Readiness level: ``config_runnable``
:Reads: none
:Runs after: none

.. _validation-rule-default-applied:

``default_applied``
~~~~~~~~~~~~~~~~~~~

Emits an informational notice for each omitted or null scalar field in a valid
configuration that ``SUEWSConfig`` interprets using its model default value.

:Category: ``DEFAULTS``
:Kind: ``diagnostic``
:Blocking class: ``advisory``
:Problem codes: ``field.omitted``
:Errors block: no (all profiles)
:Fix: ``none``
:Verdict on an error: ``notice`` (all profiles)
:Applies when: an omitted or null scalar field receives a model default
:Readiness level: ``config_runnable``
:Reads: none
:Runs after: none

.. _validation-rule-profile-key-error:

``profile_key_error``
~~~~~~~~~~~~~~~~~~~~~

Reports when pre-serialisation validation of a live ``SUEWSConfig`` detects
invalid or colliding diurnal or sub-hourly profile keys without a more specific
structured rule finding.

:Category: ``CONFIG_CONSISTENCY``
:Kind: ``diagnostic``
:Blocking class: ``invariant``
:Problem codes: ``field.missing``, ``field.needed_by_scheme``, ``profile.bad_keys``, ``value.wrong_type``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: live model profile-key check raises an error
:Readiness level: ``config_runnable``
:Reads: none
:Runs after: none

.. _validation-rule-senescence-state-error:

``senescence_state_error``
~~~~~~~~~~~~~~~~~~~~~~~~~~

Reports when pre-serialisation validation of a live ``SUEWSConfig`` detects an
invalid vegetation senescence degree-day (``sdd_id``) value.

:Category: ``CONFIG_CONSISTENCY``
:Kind: ``diagnostic``
:Blocking class: ``invariant``
:Problem codes: ``value.invalid``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: live model senescence-state check raises an error
:Readiness level: ``config_runnable``
:Reads: none
:Runs after: none

.. _validation-rule-non-null-value-error:

``non_null_value_error``
~~~~~~~~~~~~~~~~~~~~~~~~

Reports when pre-serialisation validation of a live ``SUEWSConfig`` detects a
null value on a non-optional field without a more specific structured rule
finding.

:Category: ``CONFIG_CONSISTENCY``
:Kind: ``diagnostic``
:Blocking class: ``invariant``
:Problem codes: ``field.missing``, ``field.needed_by_scheme``, ``value.wrong_type``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: live model non-null reference check raises an error
:Readiness level: ``config_runnable``
:Reads: none
:Runs after: none

.. _validation-rule-simulation-bounds:

``simulation_bounds``
~~~~~~~~~~~~~~~~~~~~~

Reports when ``model.control.start_time`` or ``model.control.end_time`` is
malformed or unordered, preventing the scientific checks from reading the
simulation period.

:Category: ``INITIALIZATION``
:Kind: ``diagnostic``
:Blocking class: ``invariant``
:Problem codes: ``run.bounds_invalid``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: simulation start or end time is malformed or unordered
:Readiness level: ``config_runnable``
:Reads: none
:Runs after: none

.. _validation-rule-seasonal-bounds-unavailable:

``seasonal_bounds_unavailable``
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Emits a non-blocking warning when ``model.control.start_time`` is not set and
the forcing bounds cannot be read, so season-dependent checks and suggestions
cannot run.

:Category: ``SEASONAL``
:Kind: ``diagnostic``
:Blocking class: ``advisory``
:Problem codes: ``run.season_unknown``
:Errors block: no (all profiles)
:Fix: ``none``
:Verdict on an error: ``notice`` (all profiles)
:Applies when: start_time is unset and forcing bounds are unavailable
:Readiness level: ``config_runnable``
:Reads: none
:Runs after: none

.. _validation-rule-patch-conflict:

``patch_conflict``
~~~~~~~~~~~~~~~~~~

Reports when two proposed scientific fixes target the same or overlapping YAML
paths with conflicting values; fix application is aborted without mutating the
configuration.

:Category: ``PATCH_CONFLICT``
:Kind: ``diagnostic``
:Blocking class: ``invariant``
:Problem codes: ``validator.patch_conflict``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: proposed scientific fix patches conflict
:Readiness level: ``config_runnable``
:Reads: none
:Runs after: none

.. _validation-rule-fix-oscillation:

``fix_oscillation``
~~~~~~~~~~~~~~~~~~~

Reports when the iterative scientific fix-recheck loop returns to a previously
visited configuration state; fix application is aborted.

:Category: ``OSCILLATION``
:Kind: ``diagnostic``
:Blocking class: ``invariant``
:Problem codes: ``validator.fix_oscillation``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: fix-recheck loop repeats a prior state
:Readiness level: ``config_runnable``
:Reads: none
:Runs after: none

.. _validation-rule-fix-round-cap:

``fix_round_cap``
~~~~~~~~~~~~~~~~~

Reports when the iterative scientific fix-recheck loop reaches its maximum
round limit without converging; fix application is aborted.

:Category: ``OSCILLATION``
:Kind: ``diagnostic``
:Blocking class: ``invariant``
:Problem codes: ``validator.fix_oscillation``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: fix-recheck loop exhausts max_rounds without converging
:Readiness level: ``config_runnable``
:Reads: none
:Runs after: none

.. _validation-rule-apply-patches:

``apply_patches``
~~~~~~~~~~~~~~~~~

Reports an unexpected failure while applying a planned batch of scientific fix
patches. Emits only the shared execution code ``validator.rule_failed``.

:Category: ``VALIDATOR``
:Kind: ``diagnostic``
:Blocking class: ``invariant``
:Problem codes: none (shared execution codes only)
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``incomplete`` (all profiles)
:Applies when: applying scientific fix patches raises an exception
:Readiness level: ``config_runnable``
:Reads: none
:Runs after: none

.. _validation-rule-apply-science-suggestions:

``apply_science_suggestions``
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Reports an unexpected failure while applying caller-selected scientific
suggestions. Emits only the shared execution code ``validator.rule_failed``.

:Category: ``VALIDATOR``
:Kind: ``diagnostic``
:Blocking class: ``invariant``
:Problem codes: none (shared execution codes only)
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``incomplete`` (all profiles)
:Applies when: applying selected science suggestions raises an exception
:Readiness level: ``config_runnable``
:Reads: none
:Runs after: none

.. _validation-rule-fix-loop-fingerprint:

``fix_loop_fingerprint``
~~~~~~~~~~~~~~~~~~~~~~~~

Reports an unexpected failure while computing a canonical state fingerprint
inside the fix-recheck loop. Emits only the shared execution code
``validator.rule_failed``.

:Category: ``VALIDATOR``
:Kind: ``diagnostic``
:Blocking class: ``invariant``
:Problem codes: none (shared execution codes only)
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``incomplete`` (all profiles)
:Applies when: computing the fix-loop state fingerprint raises an exception
:Readiness level: ``config_runnable``
:Reads: none
:Runs after: none

.. _validation-rule-validation-initialization:

``validation_initialization``
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Reports when the scientific checks cannot initialise from the supplied
configuration input.

:Category: ``INITIALIZATION``
:Kind: ``diagnostic``
:Blocking class: ``invariant``
:Problem codes: ``validator.init_failed``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: scientific-check initialisation raises an error
:Readiness level: ``config_runnable``
:Reads: none
:Runs after: none

.. _validation-rule-validation-summary:

``validation_summary``
~~~~~~~~~~~~~~~~~~~~~~

Emits informational summary messages attached to a validated ``SUEWSConfig``
once consistency checks finish with no errors.

:Category: ``CONFIG_CONSISTENCY``
:Kind: ``diagnostic``
:Blocking class: ``advisory``
:Problem codes: ``validator.summary``
:Errors block: no (all profiles)
:Fix: ``none``
:Verdict on an error: ``notice`` (all profiles)
:Applies when: validated model attaches summary info messages
:Readiness level: ``config_runnable``
:Reads: none
:Runs after: none

.. _validation-rule-cleanup-warning:

``cleanup_warning``
~~~~~~~~~~~~~~~~~~~

Emits a non-blocking warning when the staged validation engine cannot remove
its temporary working directory after publishing outputs.

:Category: ``PIPELINE``
:Kind: ``diagnostic``
:Blocking class: ``advisory``
:Problem codes: ``validator.cleanup_warning``
:Errors block: no (all profiles)
:Fix: ``none``
:Verdict on an error: ``notice`` (all profiles)
:Applies when: staged engine cannot remove temporary working files
:Readiness level: ``config_runnable``
:Reads: none
:Runs after: none

.. _validation-rule-temporary-cleanup-failed:

``temporary_cleanup_failed``
~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Emits a non-blocking warning in the CLI JSON envelope when outputs were
published but removing the temporary working directory failed.

:Category: ``PIPELINE``
:Kind: ``diagnostic``
:Blocking class: ``advisory``
:Problem codes: ``validator.cleanup_warning``
:Errors block: no (all profiles)
:Fix: ``none``
:Verdict on an error: ``notice`` (all profiles)
:Applies when: CLI fails to remove temporary working files
:Readiness level: ``config_runnable``
:Reads: none
:Runs after: none

.. _validation-rule-pipeline-exception:

``pipeline_exception``
~~~~~~~~~~~~~~~~~~~~~~

Reports an unexpected internal exception raised inside a staged pipeline
runner.

:Category: ``PIPELINE``
:Kind: ``diagnostic``
:Blocking class: ``invariant``
:Problem codes: ``validator.internal_error``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: a staged pipeline runner raises an unhandled exception
:Readiness level: ``config_runnable``
:Reads: none
:Runs after: none

.. _validation-rule-missing-yaml:

``missing_yaml``
~~~~~~~~~~~~~~~~

Reports when a staged pipeline runner finishes without errors yet fails to
write its expected updated YAML output file.

:Category: ``PIPELINE``
:Kind: ``diagnostic``
:Blocking class: ``invariant``
:Problem codes: ``validator.internal_error``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: staged pipeline runner omits expected YAML output
:Readiness level: ``config_runnable``
:Reads: none
:Runs after: none

.. _validation-rule-malformed-yaml-header:

``malformed_yaml_header``
~~~~~~~~~~~~~~~~~~~~~~~~~

Reports when the updated YAML file produced by the staged structure runner is
missing its expected header marker.

:Category: ``PIPELINE``
:Kind: ``diagnostic``
:Blocking class: ``invariant``
:Problem codes: ``validator.internal_error``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: staged updated YAML output lacks expected header
:Readiness level: ``config_runnable``
:Reads: none
:Runs after: none

.. _validation-rule-missing-report:

``missing_report``
~~~~~~~~~~~~~~~~~~

Reports when a staged pipeline runner finishes without errors yet fails to
write its expected text report file.

:Category: ``PIPELINE``
:Kind: ``diagnostic``
:Blocking class: ``invariant``
:Problem codes: ``validator.internal_error``
:Errors block: yes (all profiles)
:Fix: ``none``
:Verdict on an error: ``needs_input`` (all profiles)
:Applies when: staged pipeline runner omits expected text report
:Readiness level: ``config_runnable``
:Reads: none
:Runs after: none

.. _validation-problem-codes:

Problem codes
-------------

Every finding emitted by the validator carries a lowercase
``domain.problem`` code from the frozen ``PROBLEM_CODES`` table.
The shared execution code (``validator.rule_failed``) may be emitted
for any rule and is omitted from individual rule entries above.

.. list-table:: Problem codes
   :header-rows: 1
   :widths: 28 44 28
   :class: rulebook-table

   * - Code
     - Meaning
     - Reported by
   * - ``building.facet_radiation_sum``
     - Building facet reflectivity, absorptivity, and transmissivity do not sum to 1.0.
     - :ref:`archetype_properties <validation-rule-archetype-properties>`
   * - ``building.same_value_archetype_differs``
     - Building archetype facet property differs from the uniform vertical layer value while same-value mode is enabled.
     - :ref:`same_surface_property_uniform <validation-rule-same-surface-property-uniform>`
   * - ``building.same_value_layers_differ``
     - Vertical layer wall or roof properties are not uniform across layers while same-value mode is enabled.
     - :ref:`same_surface_property_uniform <validation-rule-same-surface-property-uniform>`
   * - ``building.same_value_no_layers``
     - Same-value facade uniformity check cannot run because no vertical layers with valid property values are configured.
     - :ref:`same_surface_property_uniform <validation-rule-same-surface-property-uniform>`
   * - ``building.same_value_unchecked``
     - Same-value facade uniformity check was not run because the active scheme or input state leaves it unchecked.
     - :ref:`same_albedo <validation-rule-same-albedo>`, :ref:`same_emissivity <validation-rule-same-emissivity>`
   * - ``config.invalid_state``
     - Configuration fails a cross-field or model-level consistency invariant.
     - :ref:`invalid_model_state <validation-rule-invalid-model-state>`
   * - ``config.unavailable``
     - Validated configuration model could not be constructed for readiness or runtime checks.
     - :ref:`pydantic_model <validation-rule-pydantic-model>`, :ref:`restart_readiness <validation-rule-restart-readiness>`, :ref:`schema_completeness <validation-rule-schema-completeness>`
   * - ``document.invalid``
     - Configuration document fails structural document-level constraints (such as duplicate YAML keys or disallowed graph aliases).
     - :ref:`invalid_document <validation-rule-invalid-document>`
   * - ``document.normalisation_failed``
     - Configuration document could not be normalised to the current schema representation.
     - :ref:`normalisation_error <validation-rule-normalisation-error>`
   * - ``document.not_found``
     - Configuration file path does not exist or cannot be located.
     - :ref:`file_not_found <validation-rule-file-not-found>`
   * - ``document.not_mapping``
     - Top-level YAML configuration document is not a key-value mapping.
     - :ref:`yaml_not_mapping <validation-rule-yaml-not-mapping>`
   * - ``document.schema_older``
     - Configuration declares an older schema version that requires migration or compatibility handling.
     - :ref:`schema_converted <validation-rule-schema-converted>`
   * - ``document.schema_unsupported``
     - Configuration declares a schema version unsupported by this validator.
     - :ref:`schema_version <validation-rule-schema-version>`
   * - ``document.unreadable``
     - Configuration file could not be read or decoded as UTF-8 text.
     - :ref:`read_error <validation-rule-read-error>`
   * - ``document.yaml_syntax``
     - Configuration file contains invalid YAML syntax.
     - :ref:`yaml_parse_error <validation-rule-yaml-parse-error>`
   * - ``field.legacy_name``
     - Configuration uses a retired or legacy parameter name instead of the current canonical name.
     - :ref:`schema_completeness <validation-rule-schema-completeness>`
   * - ``field.missing``
     - Required configuration field read in every run is absent or null.
     - :ref:`active_scheme_nulls <validation-rule-active-scheme-nulls>`, :ref:`anthropogenic_emission_inputs_present <validation-rule-anthropogenic-emission-inputs-present>`, :ref:`archetype_properties <validation-rule-archetype-properties>`, :ref:`biogenic_co2_inputs_present <validation-rule-biogenic-co2-inputs-present>`, :ref:`co2_parameters_present <validation-rule-co2-parameters-present>`, :ref:`conductance_parameters_present <validation-rule-conductance-parameters-present>`, :ref:`critical_physics_nulls <validation-rule-critical-physics-nulls>`, :ref:`daylight_control <validation-rule-daylight-control>`, :ref:`deciduous_porosity_range <validation-rule-deciduous-porosity-range>`, :ref:`dls_schedule_mismatch <validation-rule-dls-schedule-mismatch>`, :ref:`drainage_blocks_present <validation-rule-drainage-blocks-present>`, :ref:`drainage_coefficients <validation-rule-drainage-coefficients>`, :ref:`dyohm_storage_inputs <validation-rule-dyohm-storage-inputs>`, :ref:`ehc_facet_inputs_present <validation-rule-ehc-facet-inputs-present>`, :ref:`forcing_height <validation-rule-forcing-height>`, :ref:`geographic <validation-rule-geographic>`, :ref:`internal_shading <validation-rule-internal-shading>`, :ref:`invalid_field_value <validation-rule-invalid-field-value>`, :ref:`irrigation <validation-rule-irrigation>`, :ref:`irrigation_engine_inputs_present <validation-rule-irrigation-engine-inputs-present>`, :ref:`land_cover <validation-rule-land-cover>`, :ref:`land_cover_sum_kernel <validation-rule-land-cover-sum-kernel>`, :ref:`non_null_value_error <validation-rule-non-null-value-error>`, :ref:`older_schema_validation <validation-rule-older-schema-validation>`, :ref:`option_dependencies <validation-rule-option-dependencies>`, :ref:`physics_params <validation-rule-physics-params>`, :ref:`physics_scheme_fields_present <validation-rule-physics-scheme-fields-present>`, :ref:`profile_key_error <validation-rule-profile-key-error>`, :ref:`pydantic_model <validation-rule-pydantic-model>`, :ref:`rcmethod <validation-rule-rcmethod>`, :ref:`rsl_building_frontal_area <validation-rule-rsl-building-frontal-area>`, :ref:`same_surface_property_uniform <validation-rule-same-surface-property-uniform>`, :ref:`schema_completeness <validation-rule-schema-completeness>`, :ref:`setpoint <validation-rule-setpoint>`, :ref:`site_required_scheme_fields <validation-rule-site-required-scheme-fields>`, :ref:`site_scheme_scalars_present <validation-rule-site-scheme-scalars-present>`, :ref:`site_structure <validation-rule-site-structure>`, :ref:`snow_block_present <validation-rule-snow-block-present>`, :ref:`snow_engine_inputs_present <validation-rule-snow-engine-inputs-present>`, :ref:`snow_initial_states_range <validation-rule-snow-initial-states-range>`, :ref:`snow_parameter_order <validation-rule-snow-parameter-order>`, :ref:`spartacus_inputs_present <validation-rule-spartacus-inputs-present>`, :ref:`stebbs_blocks_present <validation-rule-stebbs-blocks-present>`, :ref:`stebbs_required_parameters <validation-rule-stebbs-required-parameters>`, :ref:`stebbs_ten_minute_profiles_complete <validation-rule-stebbs-ten-minute-profiles-complete>`, :ref:`vegetation_albedo_range <validation-rule-vegetation-albedo-range>`, :ref:`vegetation_lai_max_positive <validation-rule-vegetation-lai-max-positive>`, :ref:`vertical_layer_dimensions <validation-rule-vertical-layer-dimensions>`
   * - ``field.needed_by_scheme``
     - Configuration field required by an active physics or model option is absent or null.
     - :ref:`active_scheme_nulls <validation-rule-active-scheme-nulls>`, :ref:`anthropogenic_emission_inputs_present <validation-rule-anthropogenic-emission-inputs-present>`, :ref:`archetype_properties <validation-rule-archetype-properties>`, :ref:`biogenic_co2_inputs_present <validation-rule-biogenic-co2-inputs-present>`, :ref:`co2_parameters_present <validation-rule-co2-parameters-present>`, :ref:`conductance_parameters_present <validation-rule-conductance-parameters-present>`, :ref:`critical_physics_nulls <validation-rule-critical-physics-nulls>`, :ref:`daylight_control <validation-rule-daylight-control>`, :ref:`deciduous_porosity_range <validation-rule-deciduous-porosity-range>`, :ref:`dls_schedule_mismatch <validation-rule-dls-schedule-mismatch>`, :ref:`drainage_blocks_present <validation-rule-drainage-blocks-present>`, :ref:`drainage_coefficients <validation-rule-drainage-coefficients>`, :ref:`dyohm_storage_inputs <validation-rule-dyohm-storage-inputs>`, :ref:`ehc_facet_inputs_present <validation-rule-ehc-facet-inputs-present>`, :ref:`forcing_height <validation-rule-forcing-height>`, :ref:`geographic <validation-rule-geographic>`, :ref:`hourly_profile_complete <validation-rule-hourly-profile-complete>`, :ref:`internal_shading <validation-rule-internal-shading>`, :ref:`invalid_field_value <validation-rule-invalid-field-value>`, :ref:`irrigation <validation-rule-irrigation>`, :ref:`irrigation_engine_inputs_present <validation-rule-irrigation-engine-inputs-present>`, :ref:`land_cover <validation-rule-land-cover>`, :ref:`land_cover_sum_kernel <validation-rule-land-cover-sum-kernel>`, :ref:`non_null_value_error <validation-rule-non-null-value-error>`, :ref:`older_schema_validation <validation-rule-older-schema-validation>`, :ref:`option_dependencies <validation-rule-option-dependencies>`, :ref:`physics_params <validation-rule-physics-params>`, :ref:`physics_scheme_fields_present <validation-rule-physics-scheme-fields-present>`, :ref:`profile_key_error <validation-rule-profile-key-error>`, :ref:`pydantic_model <validation-rule-pydantic-model>`, :ref:`rcmethod <validation-rule-rcmethod>`, :ref:`rsl_building_frontal_area <validation-rule-rsl-building-frontal-area>`, :ref:`same_surface_property_uniform <validation-rule-same-surface-property-uniform>`, :ref:`schema_completeness <validation-rule-schema-completeness>`, :ref:`setpoint <validation-rule-setpoint>`, :ref:`site_required_scheme_fields <validation-rule-site-required-scheme-fields>`, :ref:`site_scheme_scalars_present <validation-rule-site-scheme-scalars-present>`, :ref:`site_structure <validation-rule-site-structure>`, :ref:`snow_block_present <validation-rule-snow-block-present>`, :ref:`snow_engine_inputs_present <validation-rule-snow-engine-inputs-present>`, :ref:`snow_initial_states_range <validation-rule-snow-initial-states-range>`, :ref:`snow_parameter_order <validation-rule-snow-parameter-order>`, :ref:`spartacus_inputs_present <validation-rule-spartacus-inputs-present>`, :ref:`stebbs_blocks_present <validation-rule-stebbs-blocks-present>`, :ref:`stebbs_required_parameters <validation-rule-stebbs-required-parameters>`, :ref:`stebbs_ten_minute_profiles_complete <validation-rule-stebbs-ten-minute-profiles-complete>`, :ref:`vegetation_albedo_range <validation-rule-vegetation-albedo-range>`, :ref:`vegetation_lai_max_positive <validation-rule-vegetation-lai-max-positive>`, :ref:`vertical_layer_dimensions <validation-rule-vertical-layer-dimensions>`
   * - ``field.omitted``
     - Optional or defaulted field was omitted and supplied with its model default or derived value.
     - :ref:`default_applied <validation-rule-default-applied>`, :ref:`dls_timezone_fix <validation-rule-dls-timezone-fix>`, :ref:`rcmethod_capacity_fix <validation-rule-rcmethod-capacity-fix>`, :ref:`soilstore_initialisation <validation-rule-soilstore-initialisation>`
   * - ``field.spelling_clash``
     - Configuration specifies two conflicting spellings or aliases for the same parameter.
     - :ref:`spelling_clash <validation-rule-spelling-clash>`
   * - ``field.unknown``
     - Configuration contains an unrecognised field not permitted by the schema.
     - :ref:`invalid_field_value <validation-rule-invalid-field-value>`, :ref:`older_schema_validation <validation-rule-older-schema-validation>`, :ref:`physics_scheme_fields_present <validation-rule-physics-scheme-fields-present>`, :ref:`pydantic_model <validation-rule-pydantic-model>`, :ref:`schema_completeness <validation-rule-schema-completeness>`, :ref:`spartacus_inputs_present <validation-rule-spartacus-inputs-present>`, :ref:`stebbs_ten_minute_profiles_complete <validation-rule-stebbs-ten-minute-profiles-complete>`
   * - ``field.unused_value``
     - Field carries a value that is unused under the selected model options and can be cleared.
     - :ref:`disabled_scheme_nullification <validation-rule-disabled-scheme-nullification>`, :ref:`rcmethod_capacity_fix <validation-rule-rcmethod-capacity-fix>`, :ref:`setpoint_cleanup <validation-rule-setpoint-cleanup>`, :ref:`wwr_wall_window_cleanup <validation-rule-wwr-wall-window-cleanup>`
   * - ``forcing.height_below_canopy``
     - Forcing measurement height lies at or below the urban canopy or displacement height.
     - :ref:`forcing_height <validation-rule-forcing-height>`
   * - ``forcing.height_unchecked``
     - Forcing measurement height could not be checked against canopy height from the supplied inputs.
     - :ref:`forcing_height <validation-rule-forcing-height>`
   * - ``forcing.height_unusual``
     - Forcing measurement height is outside the typical range for the configured canopy.
     - :ref:`forcing_height <validation-rule-forcing-height>`
   * - ``forcing.invalid``
     - Forcing file reference or forcing data fails structural or content validation.
     - :ref:`forcing_data <validation-rule-forcing-data>`
   * - ``forcing.run_period``
     - Forcing preparation, run-period coverage, or physics validation failed for the configured simulation period.
     - :ref:`run_period <validation-rule-run-period>`
   * - ``forcing.runtime_warning``
     - Forcing check deferred or issued a non-blocking runtime warning.
     - :ref:`forcing_data <validation-rule-forcing-data>`
   * - ``forcing.sample_lacks_ldown``
     - Observed incoming longwave radiation is selected with the bundled sample forcing file, which lacks Ldown.
     - :ref:`net_radiation_observed_ldown_sample_forcing <validation-rule-net-radiation-observed-ldown-sample-forcing>`
   * - ``forcing.timestep_mismatch``
     - Forcing data cadence does not match the configured model timestep.
     - :ref:`forcing_data <validation-rule-forcing-data>`
   * - ``geography.dls_incomplete``
     - Daylight saving configuration specifies only one of startdls and enddls.
     - :ref:`geographic <validation-rule-geographic>`
   * - ``geography.dls_lookup_unavailable``
     - Daylight saving schedule lookup could not run for the site coordinates.
     - :ref:`geographic <validation-rule-geographic>`
   * - ``geography.dls_schedule_mismatch``
     - Configured daylight saving dates do not match the expected schedule for the site location and year.
     - :ref:`dls_schedule_mismatch <validation-rule-dls-schedule-mismatch>`
   * - ``geography.dls_unsupported_schedule``
     - Site timezone observes a daylight saving schedule not representable by a single startdls/enddls pair.
     - :ref:`geographic <validation-rule-geographic>`
   * - ``geography.timezone_mismatch``
     - Site UTC timezone offset is inconsistent with the location's standard UTC offset for the simulation year.
     - :ref:`dls_timezone_fix <validation-rule-dls-timezone-fix>`
   * - ``initial_state.albedo_relaxed_bound``
     - Initial surface albedo lies outside [alb_min, alb_max] while strict initial-state bounds are disabled.
     - :ref:`vegetation_albedo_range <validation-rule-vegetation-albedo-range>`
   * - ``initial_state.computed_at_run``
     - Initial state value is computed at run time and need not be supplied manually.
     - :ref:`veg_albedo <validation-rule-veg-albedo>`
   * - ``initial_state.seasonal_value``
     - Initial state (LAI, albedo, or temperature) does not match the expected seasonal value for the start date.
     - :ref:`initial_state_temperatures <validation-rule-initial-state-temperatures>`, :ref:`seasonal_lai_albedo <validation-rule-seasonal-lai-albedo>`
   * - ``initial_state.soil_dry_start``
     - Initial soil water store starts unusually dry relative to soil store capacity.
     - :ref:`land_cover <validation-rule-land-cover>`
   * - ``irrigation.season_unusual``
     - Irrigation start or end day of year is unusual for the site hemisphere.
     - :ref:`irrigation <validation-rule-irrigation>`
   * - ``irrigation.window_incomplete``
     - Irrigation window specifies only one of ie_start and ie_end.
     - :ref:`irrigation <validation-rule-irrigation>`
   * - ``land_cover.all_fractions_zero``
     - All seven land-cover surface fractions are zero or missing.
     - :ref:`land_cover <validation-rule-land-cover>`, :ref:`land_cover_sum_kernel <validation-rule-land-cover-sum-kernel>`
   * - ``land_cover.fraction_drift``
     - Land-cover surface fractions deviate slightly from 1.0 within the normalisable drift tolerance.
     - :ref:`land_cover <validation-rule-land-cover>`, :ref:`land_cover_fraction_fix <validation-rule-land-cover-fraction-fix>`, :ref:`land_cover_sum_kernel <validation-rule-land-cover-sum-kernel>`
   * - ``land_cover.fraction_sum``
     - Land-cover surface fractions do not sum to 1.0 within tolerance.
     - :ref:`land_cover <validation-rule-land-cover>`, :ref:`land_cover_sum_kernel <validation-rule-land-cover-sum-kernel>`
   * - ``land_cover.frontal_area``
     - Frontal area index is inconsistent with building or tree plan geometry.
     - :ref:`morphology <validation-rule-morphology>`
   * - ``land_cover.soil_depth_zero``
     - Soil depth is zero on an active surface with positive soil store capacity.
     - :ref:`soil_depth_capacity <validation-rule-soil-depth-capacity>`
   * - ``land_cover.surface_inactive``
     - Surface has zero fraction while carrying parameters beyond sfr.
     - :ref:`land_cover <validation-rule-land-cover>`
   * - ``land_cover.water_routing``
     - Surface water distribution fractions fail routing or sum constraints.
     - :ref:`water_distribution_routing <validation-rule-water-distribution-routing>`
   * - ``output.frequency_timestep``
     - Output frequency is not a positive integer multiple of the model timestep.
     - :ref:`output_frequency_timestep <validation-rule-output-frequency-timestep>`
   * - ``output.provisional_groups``
     - Output configuration selects provisional variable groups without explicitly enabling include_provisional.
     - :ref:`output_provisional_groups <validation-rule-output-provisional-groups>`
   * - ``output.stream_chunk``
     - Streaming output chunk configuration is invalid or incompatible with other output settings.
     - :ref:`output_stream_chunk <validation-rule-output-stream-chunk>`
   * - ``output.timestamp_reference``
     - Output timestamp reference conflicts with the site timezone or daylight saving configuration.
     - :ref:`output_daylight_timezone <validation-rule-output-daylight-timezone>`
   * - ``profile.bad_keys``
     - Diurnal or sub-hourly profile contains invalid or unrecognised slot keys.
     - :ref:`hourly_profile_complete <validation-rule-hourly-profile-complete>`, :ref:`profile_key_error <validation-rule-profile-key-error>`, :ref:`pydantic_model <validation-rule-pydantic-model>`, :ref:`stebbs_ten_minute_profiles_complete <validation-rule-stebbs-ten-minute-profiles-complete>`, :ref:`ten_minute_profile_keys <validation-rule-ten-minute-profile-keys>`
   * - ``profile.incomplete``
     - Diurnal or sub-hourly profile is missing required slots, malformed, or contains invalid or prohibited values.
     - :ref:`hourly_profile_complete <validation-rule-hourly-profile-complete>`, :ref:`pydantic_model <validation-rule-pydantic-model>`, :ref:`stebbs_ten_minute_profiles_complete <validation-rule-stebbs-ten-minute-profiles-complete>`
   * - ``run.bounds_invalid``
     - Simulation start or end date bounds are malformed or unordered.
     - :ref:`simulation_bounds <validation-rule-simulation-bounds>`
   * - ``run.season_unknown``
     - Simulation season could not be determined from the configured start date and latitude.
     - :ref:`seasonal_bounds_unavailable <validation-rule-seasonal-bounds-unavailable>`
   * - ``runtime.backend_unavailable``
     - Compiled SUEWS execution backend is unavailable in this environment.
     - :ref:`backend_readiness <validation-rule-backend-readiness>`
   * - ``runtime.restart_grid_mismatch``
     - Checkpoint grid IDs do not match the configured site grid IDs.
     - :ref:`restart_readiness <validation-rule-restart-readiness>`
   * - ``runtime.restart_invalid``
     - Restart checkpoint, site grid IDs, or runtime preflight checks failed.
     - :ref:`restart_readiness <validation-rule-restart-readiness>`
   * - ``scheme.experimental``
     - Configuration enables an experimental physics or model scheme.
     - :ref:`experimental_features <validation-rule-experimental-features>`
   * - ``scheme.incompatible``
     - Selected physics or model options are incompatible with each other.
     - :ref:`option_dependencies <validation-rule-option-dependencies>`
   * - ``scheme.section_empty``
     - Physics configuration section is empty or missing required scheme selectors.
     - :ref:`physics_params <validation-rule-physics-params>`
   * - ``scheme.unknown_name``
     - Physics option specifies an unrecognised scheme name or code.
     - :ref:`invalid_field_value <validation-rule-invalid-field-value>`, :ref:`older_schema_validation <validation-rule-older-schema-validation>`, :ref:`physics_scheme_fields_present <validation-rule-physics-scheme-fields-present>`, :ref:`pydantic_model <validation-rule-pydantic-model>`, :ref:`spartacus_inputs_present <validation-rule-spartacus-inputs-present>`, :ref:`stebbs_ten_minute_profiles_complete <validation-rule-stebbs-ten-minute-profiles-complete>`
   * - ``site.duplicate_gridiv``
     - Two or more configured sites share the same effective gridiv identifier.
     - :ref:`site_gridiv_unique <validation-rule-site-gridiv-unique>`
   * - ``soil_observation.inconsistent``
     - Observed soil moisture configuration is internally inconsistent.
     - :ref:`soil_observation_consistency <validation-rule-soil-observation-consistency>`
   * - ``spartacus.fraction_sum``
     - SPARTACUS building and vegetation layer fractions exceed 1.0 in a vertical layer.
     - :ref:`spartacus_geometry <validation-rule-spartacus-geometry>`
   * - ``spartacus.ground_veg_missing``
     - SPARTACUS upper layers contain vegetation while the ground-level vegetation fraction is zero.
     - :ref:`spartacus_geometry <validation-rule-spartacus-geometry>`
   * - ``spartacus.height_exceeds_domain``
     - Building or tree height exceeds the top of the SPARTACUS vertical layer domain.
     - :ref:`spartacus_geometry <validation-rule-spartacus-geometry>`
   * - ``spartacus.lowest_layer_mismatch``
     - Lowest SPARTACUS vertical layer fraction does not match the surface plan fraction.
     - :ref:`land_cover <validation-rule-land-cover>`
   * - ``spartacus.veg_above_canopy``
     - SPARTACUS layer contains nonzero vegetation fraction above the tallest configured tree height.
     - :ref:`spartacus_geometry <validation-rule-spartacus-geometry>`
   * - ``stebbs.facet_parameters_used``
     - STEBBS is active alongside supplied facet material parameters that should be reviewed.
     - :ref:`rcmethod <validation-rule-rcmethod>`
   * - ``stebbs.metabolism_without_occupants``
     - STEBBS metabolism profile is nonzero while building occupant count is zero.
     - :ref:`occupants_metabolism <validation-rule-occupants-metabolism>`
   * - ``stebbs.setpoint_unusual``
     - STEBBS heating or cooling setpoint lies outside the typical comfort range.
     - :ref:`setpoint <validation-rule-setpoint>`
   * - ``validator.check_passed``
     - Validation check completed without reporting a problem.
     - any rule (passing check marker)
   * - ``validator.cleanup_warning``
     - Validator could not remove a temporary working artefact after a run.
     - :ref:`cleanup_warning <validation-rule-cleanup-warning>`, :ref:`temporary_cleanup_failed <validation-rule-temporary-cleanup-failed>`
   * - ``validator.fix_oscillation``
     - Iterative scientific fix planner detected oscillating patches and stopped.
     - :ref:`disabled_scheme_nullification <validation-rule-disabled-scheme-nullification>`, :ref:`dls_timezone_fix <validation-rule-dls-timezone-fix>`, :ref:`fix_oscillation <validation-rule-fix-oscillation>`, :ref:`fix_round_cap <validation-rule-fix-round-cap>`, :ref:`initial_state_temperatures <validation-rule-initial-state-temperatures>`, :ref:`land_cover_fraction_fix <validation-rule-land-cover-fraction-fix>`, :ref:`rcmethod_capacity_fix <validation-rule-rcmethod-capacity-fix>`, :ref:`seasonal_lai_albedo <validation-rule-seasonal-lai-albedo>`, :ref:`setpoint_cleanup <validation-rule-setpoint-cleanup>`, :ref:`soilstore_initialisation <validation-rule-soilstore-initialisation>`, :ref:`wwr_wall_window_cleanup <validation-rule-wwr-wall-window-cleanup>`
   * - ``validator.init_failed``
     - Validation pipeline could not initialise from the supplied input.
     - :ref:`validation_initialization <validation-rule-validation-initialization>`
   * - ``validator.internal_error``
     - Unexpected internal validator error prevented normal check execution.
     - :ref:`malformed_yaml_header <validation-rule-malformed-yaml-header>`, :ref:`missing_report <validation-rule-missing-report>`, :ref:`missing_yaml <validation-rule-missing-yaml>`, :ref:`older_schema_validation <validation-rule-older-schema-validation>`, :ref:`pipeline_exception <validation-rule-pipeline-exception>`, :ref:`pydantic_model <validation-rule-pydantic-model>`
   * - ``validator.patch_conflict``
     - Two scientific fix proposals targeted the same YAML path with conflicting values.
     - :ref:`patch_conflict <validation-rule-patch-conflict>`
   * - ``validator.rule_failed``
     - A validation rule raised an unexpected exception and did not finish.
     - any rule (shared execution code)
   * - ``validator.summary``
     - Summary record emitted at the end of a validation pass.
     - :ref:`validation_summary <validation-rule-validation-summary>`
   * - ``value.invalid``
     - Parameter value fails a domain validation constraint.
     - :ref:`invalid_field_value <validation-rule-invalid-field-value>`, :ref:`older_schema_validation <validation-rule-older-schema-validation>`, :ref:`physics_scheme_fields_present <validation-rule-physics-scheme-fields-present>`, :ref:`pydantic_model <validation-rule-pydantic-model>`, :ref:`senescence_state_error <validation-rule-senescence-state-error>`, :ref:`spartacus_inputs_present <validation-rule-spartacus-inputs-present>`, :ref:`stebbs_ten_minute_profiles_complete <validation-rule-stebbs-ten-minute-profiles-complete>`
   * - ``value.not_allowed``
     - Parameter value is not among the allowed discrete values.
     - :ref:`daylight_control <validation-rule-daylight-control>`, :ref:`internal_shading <validation-rule-internal-shading>`, :ref:`invalid_field_value <validation-rule-invalid-field-value>`, :ref:`irrigation_weekday_flags <validation-rule-irrigation-weekday-flags>`, :ref:`older_schema_validation <validation-rule-older-schema-validation>`, :ref:`physics_scheme_fields_present <validation-rule-physics-scheme-fields-present>`, :ref:`pydantic_model <validation-rule-pydantic-model>`, :ref:`spartacus_inputs_present <validation-rule-spartacus-inputs-present>`, :ref:`stebbs_props <validation-rule-stebbs-props>`, :ref:`stebbs_ten_minute_profiles_complete <validation-rule-stebbs-ten-minute-profiles-complete>`, :ref:`vertical_layer_dimensions <validation-rule-vertical-layer-dimensions>`
   * - ``value.not_finite``
     - Numeric parameter value is NaN, infinite, or overflows float range.
     - :ref:`anthropogenic_emission_inputs_present <validation-rule-anthropogenic-emission-inputs-present>`, :ref:`archetype_properties <validation-rule-archetype-properties>`, :ref:`deciduous_porosity_range <validation-rule-deciduous-porosity-range>`, :ref:`dls_schedule_mismatch <validation-rule-dls-schedule-mismatch>`, :ref:`drainage_coefficients <validation-rule-drainage-coefficients>`, :ref:`dyohm_storage_inputs <validation-rule-dyohm-storage-inputs>`, :ref:`ehc_facet_inputs_present <validation-rule-ehc-facet-inputs-present>`, :ref:`forcing_height <validation-rule-forcing-height>`, :ref:`geographic <validation-rule-geographic>`, :ref:`hourly_profile_complete <validation-rule-hourly-profile-complete>`, :ref:`internal_shading <validation-rule-internal-shading>`, :ref:`invalid_field_value <validation-rule-invalid-field-value>`, :ref:`irrigation <validation-rule-irrigation>`, :ref:`irrigation_engine_inputs_present <validation-rule-irrigation-engine-inputs-present>`, :ref:`land_cover <validation-rule-land-cover>`, :ref:`land_cover_sum_kernel <validation-rule-land-cover-sum-kernel>`, :ref:`physics_scheme_fields_present <validation-rule-physics-scheme-fields-present>`, :ref:`pydantic_model <validation-rule-pydantic-model>`, :ref:`rcmethod <validation-rule-rcmethod>`, :ref:`same_surface_property_uniform <validation-rule-same-surface-property-uniform>`, :ref:`site_scheme_scalars_present <validation-rule-site-scheme-scalars-present>`, :ref:`snow_initial_states_range <validation-rule-snow-initial-states-range>`, :ref:`snow_parameter_order <validation-rule-snow-parameter-order>`, :ref:`spartacus_inputs_present <validation-rule-spartacus-inputs-present>`, :ref:`stebbs_blocks_present <validation-rule-stebbs-blocks-present>`, :ref:`stebbs_ten_minute_profiles_complete <validation-rule-stebbs-ten-minute-profiles-complete>`, :ref:`vegetation_albedo_range <validation-rule-vegetation-albedo-range>`, :ref:`vegetation_lai_max_positive <validation-rule-vegetation-lai-max-positive>`, :ref:`vertical_layer_dimensions <validation-rule-vertical-layer-dimensions>`
   * - ``value.out_of_range``
     - Numeric or sequence parameter value lies outside its permitted bounds.
     - :ref:`anthropogenic_emission_inputs_present <validation-rule-anthropogenic-emission-inputs-present>`, :ref:`archetype_properties <validation-rule-archetype-properties>`, :ref:`deciduous_porosity_range <validation-rule-deciduous-porosity-range>`, :ref:`dls_schedule_mismatch <validation-rule-dls-schedule-mismatch>`, :ref:`drainage_coefficients <validation-rule-drainage-coefficients>`, :ref:`dyohm_storage_inputs <validation-rule-dyohm-storage-inputs>`, :ref:`ehc_facet_inputs_present <validation-rule-ehc-facet-inputs-present>`, :ref:`forcing_height <validation-rule-forcing-height>`, :ref:`geographic <validation-rule-geographic>`, :ref:`internal_shading <validation-rule-internal-shading>`, :ref:`invalid_field_value <validation-rule-invalid-field-value>`, :ref:`irrigation <validation-rule-irrigation>`, :ref:`irrigation_engine_inputs_present <validation-rule-irrigation-engine-inputs-present>`, :ref:`land_cover <validation-rule-land-cover>`, :ref:`land_cover_sum_kernel <validation-rule-land-cover-sum-kernel>`, :ref:`morphology <validation-rule-morphology>`, :ref:`older_schema_validation <validation-rule-older-schema-validation>`, :ref:`physics_scheme_fields_present <validation-rule-physics-scheme-fields-present>`, :ref:`pydantic_model <validation-rule-pydantic-model>`, :ref:`rcmethod <validation-rule-rcmethod>`, :ref:`same_surface_property_uniform <validation-rule-same-surface-property-uniform>`, :ref:`site_scheme_scalars_present <validation-rule-site-scheme-scalars-present>`, :ref:`snow_initial_states_range <validation-rule-snow-initial-states-range>`, :ref:`snow_parameter_order <validation-rule-snow-parameter-order>`, :ref:`soilstore_initialisation <validation-rule-soilstore-initialisation>`, :ref:`spartacus_inputs_present <validation-rule-spartacus-inputs-present>`, :ref:`stebbs_blocks_present <validation-rule-stebbs-blocks-present>`, :ref:`stebbs_ten_minute_profiles_complete <validation-rule-stebbs-ten-minute-profiles-complete>`, :ref:`vegetation_albedo_range <validation-rule-vegetation-albedo-range>`, :ref:`vegetation_lai_max_positive <validation-rule-vegetation-lai-max-positive>`, :ref:`vertical_layer_dimensions <validation-rule-vertical-layer-dimensions>`
   * - ``value.wrong_order``
     - Paired parameter values violate a required ordering constraint.
     - :ref:`deciduous_porosity_range <validation-rule-deciduous-porosity-range>`, :ref:`land_cover_parameters_present <validation-rule-land-cover-parameters-present>`, :ref:`roughness_length_order <validation-rule-roughness-length-order>`, :ref:`snow_parameter_order <validation-rule-snow-parameter-order>`, :ref:`vegetation_albedo_range <validation-rule-vegetation-albedo-range>`, :ref:`vertical_layer_dimensions <validation-rule-vertical-layer-dimensions>`
   * - ``value.wrong_type``
     - Parameter value has the wrong data type for its schema field.
     - :ref:`anthropogenic_emission_inputs_present <validation-rule-anthropogenic-emission-inputs-present>`, :ref:`archetype_properties <validation-rule-archetype-properties>`, :ref:`critical_physics_nulls <validation-rule-critical-physics-nulls>`, :ref:`deciduous_porosity_range <validation-rule-deciduous-porosity-range>`, :ref:`dls_schedule_mismatch <validation-rule-dls-schedule-mismatch>`, :ref:`drainage_coefficients <validation-rule-drainage-coefficients>`, :ref:`dyohm_storage_inputs <validation-rule-dyohm-storage-inputs>`, :ref:`ehc_facet_inputs_present <validation-rule-ehc-facet-inputs-present>`, :ref:`forcing_height <validation-rule-forcing-height>`, :ref:`geographic <validation-rule-geographic>`, :ref:`internal_shading <validation-rule-internal-shading>`, :ref:`invalid_field_value <validation-rule-invalid-field-value>`, :ref:`irrigation <validation-rule-irrigation>`, :ref:`irrigation_engine_inputs_present <validation-rule-irrigation-engine-inputs-present>`, :ref:`land_cover <validation-rule-land-cover>`, :ref:`land_cover_sum_kernel <validation-rule-land-cover-sum-kernel>`, :ref:`non_null_value_error <validation-rule-non-null-value-error>`, :ref:`older_schema_validation <validation-rule-older-schema-validation>`, :ref:`physics_params <validation-rule-physics-params>`, :ref:`physics_scheme_fields_present <validation-rule-physics-scheme-fields-present>`, :ref:`profile_key_error <validation-rule-profile-key-error>`, :ref:`pydantic_model <validation-rule-pydantic-model>`, :ref:`rcmethod <validation-rule-rcmethod>`, :ref:`same_surface_property_uniform <validation-rule-same-surface-property-uniform>`, :ref:`site_scheme_scalars_present <validation-rule-site-scheme-scalars-present>`, :ref:`site_structure <validation-rule-site-structure>`, :ref:`snow_initial_states_range <validation-rule-snow-initial-states-range>`, :ref:`snow_parameter_order <validation-rule-snow-parameter-order>`, :ref:`spartacus_inputs_present <validation-rule-spartacus-inputs-present>`, :ref:`stebbs_blocks_present <validation-rule-stebbs-blocks-present>`, :ref:`stebbs_ten_minute_profiles_complete <validation-rule-stebbs-ten-minute-profiles-complete>`, :ref:`vegetation_albedo_range <validation-rule-vegetation-albedo-range>`, :ref:`vegetation_lai_max_positive <validation-rule-vegetation-lai-max-positive>`, :ref:`vertical_layer_dimensions <validation-rule-vertical-layer-dimensions>`
   * - ``vertical_layers.dimension_mismatch``
     - Vertical or thermal layer array length does not match the required layer count.
     - :ref:`ehc_facet_inputs_present <validation-rule-ehc-facet-inputs-present>`, :ref:`vertical_layer_dimensions <validation-rule-vertical-layer-dimensions>`
   * - ``vertical_layers.too_many``
     - Number of vertical layers exceeds the model maximum.
     - :ref:`pydantic_model <validation-rule-pydantic-model>`, :ref:`vertical_layer_dimensions <validation-rule-vertical-layer-dimensions>`
