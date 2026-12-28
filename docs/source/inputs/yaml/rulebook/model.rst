:doc-source: generated
:doc-generator: docs/generate_rulebook_rst.py

.. _validation-rulebook-model:

Configuration and model checks
==============================

Scheduled checks covering the overall YAML structure together with ``model.control`` and ``model.physics``.

Whole configuration
-------------------

All rules in this section are :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`.

.. list-table:: Whole configuration (4 rules)
   :header-rows: 1
   :widths: 30 70
   :class: rulebook-table

   * - Rule
     - What it checks
   * - :ref:`Configuration completeness <validation-rule-schema-completeness>`
     - Compares the configuration with the ``SUEWSConfig`` schema, skipping parameters of inactive schemes.
   * - :ref:`Field types and value limits <validation-rule-pydantic-model>`
     - Builds a ``SUEWSConfig`` from the configuration and reports each data-model validation error as a blocking error.
   * - :ref:`Simulation engine available <validation-rule-backend-readiness>` :bdg-secondary-line:`run-ready; Also checks forcing data, run period, or backend availability.`
     - Checks that the compiled simulation backend can be imported and that its output layout is compatible.
   * - :ref:`Unique site identifiers <validation-rule-site-gridiv-unique>`
     - In a configuration with two or more sites, every site must have a distinct effective ``gridiv`` (where an omitted ``gridiv`` takes the model default of ``1``).

.. _validation-rule-schema-completeness:

Configuration completeness
~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``schema_completeness``

Compares the configuration with the ``SUEWSConfig`` schema, skipping parameters
of inactive schemes. Missing physics options are blocking errors; other missing
fields without a default, and keys that are not in the schema, are warnings. A
value that the model needs is an error when the file leaves it out, also when
another field in the same file is refused for an unknown name, an outdated name
or a wrong value. It stays a warning where the refused field may decide whether
the value is needed: a physics option, a surface fraction, a whole block, or an
unknown name that holds a block. When ``storage_heat`` is left out, only
``storage_heat`` is reported as missing: whether ``ohm_inc_qf`` has to be
written is asked once the storage heat scheme is chosen. When an unknown key is
a unique, high-confidence typo of a strictly absent sibling key (excluding
explicit nulls, known legacy renames, moved paths, and unknown keys strictly
closer to an already-present valid sibling), it is consolidated with that
missing finding into a single ``field.unknown`` finding with a rename
suggestion, promoting severity to a blocking error when the absorbed missing
finding is an error. Outdated parameter names are not renamed: they are keys
not in the schema, and the model check refuses them as the loader does.
Observed soil moisture set the legacy way is a blocking error until the
configuration is converted.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`config.unavailable`, :term:`field.legacy_name`, :term:`field.missing`, :term:`field.needed_by_scheme`, :term:`field.unknown`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`model <suewsconfig.model>`, :input:option:`sites <suewsconfig.sites>`

   :bdg-secondary-line:`May update; YAML paths this rule can change when a fix is applied.` :input:option:`model <suewsconfig.model>`, :input:option:`sites <suewsconfig.sites>`

.. _validation-rule-pydantic-model:

Field types and value limits
~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``pydantic_model``

*Applies when:* always. At every site, check each supplied ``storage_drain_params.drain_eq``, including on water and surfaces with zero area. Check each supplied ``bldgh``, ``faibldg``, ``height_evergreen_tree``, ``fai_evergreen_tree``, ``height_deciduous_tree`` or ``fai_deciduous_tree``, including for a surface with zero area or an inactive method.

Builds a ``SUEWSConfig`` from the configuration and reports each data-model
validation error as a blocking error. The drainage equation number
(``drain_eq``) must be a whole number. Neither ``true`` nor ``false`` selects
an equation. Building and tree heights and frontal area indices must be
numbers. A boolean cannot specify a height or an area index. An unknown key
that is a renamed legacy field is reported with its new name; an unknown key
that uniquely matches a strictly absent sibling typo (excluding explicit nulls,
legacy renames, moved paths, and unknown keys strictly closer to an already-
present valid sibling) is merged with the missing-field finding into one
``field.unknown`` error carrying a rename suggestion, omitting the schema-
version drift note (which stays attached to unmatched unknown keys).
``vertical_layers.nlayer`` values above 15 are reported as
``vertical_layers.too_many``. Input rejected while preparing the model, and
failures of the final engine-contract check, are blocking errors too.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`config.unavailable`, :term:`field.missing`, :term:`field.needed_by_scheme`, :term:`field.unknown`, :term:`profile.bad_keys`, :term:`profile.incomplete`, :term:`scheme.unknown_name`, :term:`validator.internal_error`, :term:`value.invalid`, :term:`value.not_allowed`, :term:`value.not_finite`, :term:`value.out_of_range`, :term:`value.wrong_type`, :term:`vertical_layers.too_many`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`model <suewsconfig.model>`, :input:option:`sites <suewsconfig.sites>`

.. _validation-rule-backend-readiness:

Simulation engine available
~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.` :bdg-secondary-line:`run-ready; Also checks forcing data, run period, or backend availability.`  Rule ID: ``backend_readiness``

*Applies when:* run-ready evaluation enabled.

Checks that the compiled simulation backend can be imported and that its output
layout is compatible. When validating a YAML file, a missing backend marks the
check as ``blocked`` (``backend_unavailable``); when assessing a loaded
simulation, it is a blocking error.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`runtime.backend_unavailable`

.. _validation-rule-site-gridiv-unique:

Unique site identifiers
~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``site_gridiv_unique``

*Applies when:* two or more sites are configured.

In a configuration with two or more sites, every site must have a distinct
effective ``gridiv`` (where an omitted ``gridiv`` takes the model default of
``1``). Duplicate effective ``gridiv`` values are rejected at configuration
level before forcing checks run, naming each conflicting ID and all site
indices that share it once. Explicit ``null`` or non-integer ``gridiv`` values
are left to schema/model field validation.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`site.duplicate_gridiv`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].gridiv <site.gridiv>`

``model.control``
-----------------

.. list-table:: model.control (8 rules)
   :header-rows: 1
   :widths: 28 58 14
   :class: rulebook-table

   * - Rule
     - What it checks
     - Level
   * - :ref:`Forcing covers the run period <validation-rule-run-period>` :bdg-secondary-line:`run-ready; Also checks forcing data, run period, or backend availability.`
     - Loads the forcing as a run would (resampled to ``model.control.tstep``, with several files merged), cuts it to the run period between ``model.control.start_time`` and ``model.control.end_time``, and repeats the forcing checks on that period.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Forcing files readable and valid <validation-rule-forcing-data>` :bdg-secondary-line:`run-ready; Also checks forcing data, run period, or backend availability.`
     - When forcing checks are enabled, each forcing file named in ``model.control.forcing`` must exist, load, and pass the forcing checks for the selected physics, and the forcing must cover the run from ``model.control.start_time`` to ``model.control.end_time``.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Output frequency and timestep <validation-rule-output-frequency-timestep>`
     - Check output frequency against the model timestep.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Output interval and clocks <validation-rule-output-stream-chunk>`
     - Check the output interval and both clocks in model validation order.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Output time zone and daylight saving <validation-rule-output-daylight-timezone>`
     - Report zero offsets and missing daylight-saving dates together.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Restart and streaming output settings <validation-rule-restart-readiness>` :bdg-secondary-line:`run-ready; Also checks forcing data, run period, or backend availability.`
     - Checks that site ``gridiv`` values are unique and that the streaming-output settings under ``model.control.output`` are valid.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Observed longwave radiation forcing <validation-rule-net-radiation-observed-ldown-sample-forcing>`
     - Check the forcing filename for observed longwave radiation.
     - :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`
   * - :ref:`Provisional output groups <validation-rule-output-provisional-groups>`
     - Warn when provisional output groups are requested without opt-in.
     - :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`

.. _validation-rule-run-period:

Forcing covers the run period
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.` :bdg-secondary-line:`run-ready; Also checks forcing data, run period, or backend availability.`  Rule ID: ``run_period``

*Applies when:* forcing validation enabled.

Loads the forcing as a run would (resampled to ``model.control.tstep``, with
several files merged), cuts it to the run period between
``model.control.start_time`` and ``model.control.end_time``, and repeats the
forcing checks on that period. Any failure is a blocking error. Runs only when
forcing checks are enabled and ``forcing_data`` passed.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`forcing.run_period`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`model.physics <model.physics>` (7 settings), :input:option:`model.control.forcing.file <forcingcontrol.file>`, :input:option:`model.control.end_time <modelcontrol.end_time>`, :input:option:`model.control.start_time <modelcontrol.start_time>`, :input:option:`model.control.tstep <modelcontrol.tstep>`

.. _validation-rule-forcing-data:

Forcing files readable and valid
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.` :bdg-secondary-line:`run-ready; Also checks forcing data, run period, or backend availability.`  Rule ID: ``forcing_data``

*Applies when:* forcing validation enabled.

When forcing checks are enabled, each forcing file named in
``model.control.forcing`` must exist, load, and pass the forcing checks for the
selected physics, and the forcing must cover the run from
``model.control.start_time`` to ``model.control.end_time``. Failures are
blocking errors. A null file entry means forcing is supplied at run time; it is
reported as a warning and the check is deferred (recorded as ``blocked`` with
reason ``deferred_input``).

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`forcing.invalid`, :term:`forcing.runtime_warning`, :term:`forcing.timestep_mismatch`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`model.physics <model.physics>` (7 settings), :input:option:`model.control.forcing.file <forcingcontrol.file>`, :input:option:`model.control.end_time <modelcontrol.end_time>`, :input:option:`model.control.start_time <modelcontrol.start_time>`, :input:option:`model.control.tstep <modelcontrol.tstep>`

.. _validation-rule-output-frequency-timestep:

Output frequency and timestep
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``output_frequency_timestep``

Check output frequency against the model timestep.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`output.frequency_timestep`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`model.control.output.freq <outputcontrol.freq>`, :input:option:`model.control.tstep <modelcontrol.tstep>`

.. _validation-rule-output-stream-chunk:

Output interval and clocks
~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``output_stream_chunk``

*Applies when:* output.stream_chunk is set.

Check the output interval and both clocks in model validation order.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`output.stream_chunk`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`model.control.output.stream_chunk <outputcontrol.stream_chunk>`, :input:option:`model.control.output.freq <outputcontrol.freq>`, :input:option:`model.control.output.timestamp_reference <outputcontrol.timestamp_reference>`, :input:option:`model.control.forcing.timestamp_reference <forcingcontrol.timestamp_reference>`

.. _validation-rule-output-daylight-timezone:

Output time zone and daylight saving
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``output_daylight_timezone``

*Applies when:* output.timestamp_reference is local_standard_time or daylight.

Report zero offsets and missing daylight-saving dates together.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`output.timestamp_reference`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`model.control.output.timestamp_reference <outputcontrol.timestamp_reference>`, :input:option:`sites[*].properties.timezone <siteproperties.timezone>`, :input:option:`sites[*].properties.anthropogenic_emissions.startdls <anthropogenicemissions.startdls>`, :input:option:`sites[*].properties.anthropogenic_emissions.enddls <anthropogenicemissions.enddls>`

.. _validation-rule-restart-readiness:

Restart and streaming output settings
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.` :bdg-secondary-line:`run-ready; Also checks forcing data, run period, or backend availability.`  Rule ID: ``restart_readiness``

*Applies when:* run-ready evaluation enabled.

Checks that site ``gridiv`` values are unique and that the streaming-output
settings under ``model.control.output`` are valid. When a checkpoint is
supplied, it must match the sites' grids, use the timestep
``model.control.tstep``, continue from the start of the forcing, and pass the
simulation backend's preflight check. A run can continue from a saved state
only if the state has the same number of vertical layers as the configuration,
for every storage heat method. Each failure is a blocking error.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`config.unavailable`, :term:`runtime.restart_grid_mismatch`, :term:`runtime.restart_invalid`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.control <model.control>` (7 settings)

.. _validation-rule-net-radiation-observed-ldown-sample-forcing:

Observed longwave radiation forcing
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`  Rule ID: ``net_radiation_observed_ldown_sample_forcing``

*Applies when:* net_radiation is {narp: {ldown: observed}}.

Check the forcing filename for observed longwave radiation.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`forcing.sample_lacks_ldown`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`model.physics.net_radiation <modelphysics.net_radiation>`, :input:option:`model.control.forcing.file <forcingcontrol.file>`

.. _validation-rule-output-provisional-groups:

Provisional output groups
~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`  Rule ID: ``output_provisional_groups``

Warn when provisional output groups are requested without opt-in.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`output.provisional_groups`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`model.control.output.groups <outputcontrol.groups>`, :input:option:`model.control.output.include_provisional <outputcontrol.include_provisional>`

``model.physics``
-----------------

.. list-table:: model.physics (9 rules)
   :header-rows: 1
   :widths: 28 58 14
   :class: rulebook-table

   * - Rule
     - What it checks
     - Level
   * - :ref:`Canopy for the forced RSL profile <validation-rule-forced-rsl-canopy>`
     - Refuse the forced RSL profile on a site with no buildings or trees.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Compatible physics options <validation-rule-option-dependencies>`
     - Validate the consistency of interdependent physics options.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Physics options not left empty <validation-rule-critical-physics-nulls>`
     - Checks the required physics options in ``model.physics`` and, when STEBBS is active, the STEBBS switches under ``model.physics.stebbs`` (``ohm_inc_qf`` is skipped unless storage heat is ``ohm`` or ``dyohm_building``, which read it).
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Physics scheme fields set <validation-rule-physics-scheme-fields-present>`
     - Refuse null or non-finite scheme-gated physics fields.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Required physics options <validation-rule-physics-params>`
     - Validate that the required physics options are present and set.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Roughness length of the MacDonald method <validation-rule-macdonald-roughness-length>`
     - Refuse the MacDonald method where it gives a roughness length of zero.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Experimental schemes in use <validation-rule-experimental-features>`
     - Checks whether ``model.physics`` enables an experimental scheme (STEBBS, or snow with ``snow_use: enabled``).
     - :bdg-warning:`Experimental; Errors block public mode and warn in dev mode.`
   * - :ref:`Heat roughness option without buildings <validation-rule-heat-roughness-without-buildings>`
     - Warn where ``VG00`` heat roughness is used on a site without buildings.
     - :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`
   * - :ref:`Unused STEBBS and CO2 inputs <validation-rule-disabled-scheme-nullification>` :bdg-primary-line:`suggest; Can propose a fix. Applied only with --accept or --science-fixes apply.`
     - When STEBBS is switched off, proposes nulling each site's ``stebbs`` and ``building_archetype`` blocks, keeping the fields other active schemes still read.
     - :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`

.. _validation-rule-forced-rsl-canopy:

Canopy for the forced RSL profile
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``forced_rsl_canopy``

*Applies when:* roughness_sublayer is HF08 (the forced RSL profile).

Refuse the forced RSL profile on a site with no buildings or trees.

The canopy drag length of the RSL profile divides by the plan area index of
buildings and trees, so it has no value where that index is zero.

- The plan area index adds ``bldgs.sfr`` and the tree fractions weighted by
  one minus their porosity.
- A fraction that is null or not a number is left to the land-cover checks.

*Continued runs:* when a run continues from a saved state, the starting
values judged are :ref:`those of the saved state
<validation-rulebook-saved-states>`.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`scheme.incompatible`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.roughness_sublayer <modelphysics.roughness_sublayer>`, :input:option:`sites[*].initial_states.dectr.porosity_id <initialstatedectr.porosity_id>`, :input:option:`sites[*].properties.land_cover.bldgs.sfr <bldgsproperties.sfr>`, :input:option:`sites[*].properties.land_cover.evetr.sfr <evetrproperties.sfr>`, :input:option:`sites[*].properties.land_cover.dectr.sfr <dectrproperties.sfr>`

.. _validation-rule-option-dependencies:

Compatible physics options
~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``option_dependencies``

Validate the consistency of interdependent physics options.

Checks combinations of physics options that cannot be used together, or
that need supporting inputs.

- ``stability: hoegstrom`` cannot be combined with a roughness-sublayer
  profile (``roughness_sublayer`` ``HF08`` or ``variable``); use ``CN98`` or
  ``BH71``, or ``MOST``.
- When ``storage_heat`` is ``ohm`` or ``dyohm_building`` and
  ``ohm_inc_qf`` is ``include``, the OHM coefficients must have been
  fitted to Q*+QF. This is a warning, because the validator cannot tell
  how they were fitted. Under ``dyohm_building``, QF is used for every
  surface except buildings, once the DyOHM coefficients of the buildings
  have been calculated for the first time (after the first day).
- Where ``ohm_inc_qf`` is left out or null, it is reported as missing, not
  as a clash.
- The soil-moisture method must be consistent with the soil
  observation inputs it needs.
- SPARTACUS radiation cannot be combined with observed storage heat
  and, where buildings are present, needs a facet-resolved storage-heat
  method (EHC or STEBBS).
- STEBBS anthropogenic heat (``emissions: stebbs``) needs STEBBS storage
  heat, an enabled STEBBS model and SPARTACUS radiation.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`, :term:`scheme.coefficients_mismatch`, :term:`scheme.incompatible`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].properties.land_cover.bldgs.sfr <bldgsproperties.sfr>`, :input:option:`model.physics <model.physics>` (8 settings)

.. _validation-rule-critical-physics-nulls:

Physics options not left empty
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``critical_physics_nulls``

Checks the required physics options in ``model.physics`` and, when STEBBS is
active, the STEBBS switches under ``model.physics.stebbs`` (``ohm_inc_qf`` is
skipped unless storage heat is ``ohm`` or ``dyohm_building``, which read it).
An option set explicitly to null is a blocking error. An option that is left
out altogether is reported by ``physics_params``.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`, :term:`value.wrong_type`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`model.physics <model.physics>` (17 settings)

.. _validation-rule-physics-scheme-fields-present:

Physics scheme fields set
~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``physics_scheme_fields_present``

*Applies when:* an OHM or EHC field is read or non-finite.

Refuse null or non-finite scheme-gated physics fields.

``ohm_inc_qf`` (read by ``ohm`` and ``dyohm_building`` storage heat), ``ehc_surface_coupling`` and
the implicit EHC controls and indoor resistances (read by EHC storage
heat) cannot be null while their scheme reads them; when their scheme
does not read them they must still not be NaN or infinite.

- An omitted field takes its schema default and is not checked.
- A null ``ohm_inc_qf`` is reported by ``physics_params``, which owns the
  required physics switches, so this rule does not repeat it.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`, :term:`field.unknown`, :term:`scheme.unknown_name`, :term:`value.invalid`, :term:`value.not_allowed`, :term:`value.not_finite`, :term:`value.out_of_range`, :term:`value.wrong_type`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`model.physics <model.physics>` (7 settings)

.. _validation-rule-physics-params:

Required physics options
~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``physics_params``

Validate that the required physics options are present and set.

Checks the ``model.physics`` section for every required physics option
and reports each one that is missing or null.

- A missing or empty ``model.physics`` section is reported as a warning
  and the remaining checks are skipped.
- Each required option that is missing or null is an error.
- When ``storage_heat`` is left out, only ``storage_heat`` is reported as
  missing. Whether ``ohm_inc_qf`` has to be written is asked once the
  storage heat scheme is chosen.
- A pass result is returned when every required option is set.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`, :term:`scheme.section_empty`, :term:`value.wrong_type`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`model.physics <model.physics>` (17 settings)

.. _validation-rule-macdonald-roughness-length:

Roughness length of the MacDonald method
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``macdonald_roughness_length``

*Applies when:* roughness_length_momentum is macdonald.

Refuse the MacDonald method where it gives a roughness length of zero.

The method lowers the roughness length towards zero as the plan area of
buildings and trees, less the porosity of the trees, nears the whole site,
or as the frontal area index nears zero. Paved, grass, bare
soil and water surfaces add their own roughness; without them nothing is
left, and the wind profile has no value.

- The porosity of deciduous trees changes with their leaves. The roughness
  length is judged at the porosity they start with and at both limits they
  can reach.
- A missing, null or non-numeric input is left to its own checks.

*Continued runs:* when a run continues from a saved state, the starting
values judged are :ref:`those of the saved state
<validation-rulebook-saved-states>`.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`scheme.incompatible`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.frontal_area_index <modelphysics.frontal_area_index>`, :input:option:`model.physics.roughness_length_momentum <modelphysics.roughness_length_momentum>`, :input:option:`sites[*].initial_states.dectr.porosity_id <initialstatedectr.porosity_id>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>` (17 settings), :input:option:`sites[*].properties.surfacearea <siteproperties.surfacearea>`

.. _validation-rule-experimental-features:

Experimental schemes in use
~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-warning:`Experimental; Errors block public mode and warn in dev mode.`  Rule ID: ``experimental_features``

Checks whether ``model.physics`` enables an experimental scheme (STEBBS, or
snow with ``snow_use: enabled``). Each one is a blocking error in the
``public`` profile and a non-blocking warning in the ``dev`` profile.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`scheme.experimental`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`model.physics.snow_use <modelphysics.snow_use>`, :input:option:`model.physics.stebbs.enabled <stebbsphysics.enabled>`

.. _validation-rule-heat-roughness-without-buildings:

Heat roughness option without buildings
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`  Rule ID: ``heat_roughness_without_buildings``

*Applies when:* roughness_length_heat is VG00.

Warn where ``VG00`` heat roughness is used on a site without buildings.

``roughness_length_heat: VG00`` was derived over a built-up area (Voogt and
Grimmond, 2000), so a site without buildings that uses it gets a warning.
On smooth open ground it gives so small a heat roughness length that the
surface can hardly lose heat to the air and becomes far too hot.

- Any building fraction above zero is accepted: the paper gives no lower
  limit. Trees do not count as buildings.
- An omitted ``bldgs`` or ``bldgs.sfr`` takes the model default, which is
  above zero. A null, negative or non-numeric fraction is left to its own
  checks.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`scheme.unsuited_site`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`sites[*].properties.land_cover.bldgs.sfr <bldgsproperties.sfr>`, :input:option:`model.physics.roughness_length_heat <modelphysics.roughness_length_heat>`

.. _validation-rule-disabled-scheme-nullification:

Unused STEBBS and CO2 inputs
~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-info:`Advisory; Guidance only. Errors do not block either mode.` :bdg-primary-line:`suggest; Can propose a fix. Applied only with --accept or --science-fixes apply.`  Rule ID: ``disabled_scheme_nullification``

*Applies when:* disabled STEBBS or CO2 options with populated unused blocks.

When STEBBS is switched off, proposes nulling each site's ``stebbs`` and
``building_archetype`` blocks, keeping the fields other active schemes still
read. When CO2 emissions are disabled, proposes nulling
``anthropogenic_emissions.co2`` (keeping fields the anthropogenic-heat
calculation reads) and the biogenic CO2 parameters of the vegetated surfaces.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.unused_value`, :term:`validator.fix_oscillation`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.stebbs.enabled <stebbsphysics.enabled>`, :input:option:`model.physics.ehc_surface_coupling <modelphysics.ehc_surface_coupling>`, :input:option:`model.physics.emissions <modelphysics.emissions>`, :input:option:`model.physics.storage_heat <modelphysics.storage_heat>`, :input:option:`sites[*].properties.building_archetype <siteproperties.building_archetype>` (65 settings), :input:option:`sites[*].properties.anthropogenic_emissions <siteproperties.anthropogenic_emissions>` (18 settings), :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>` (24 settings), :input:option:`sites[*].properties.stebbs <siteproperties.stebbs>` (54 settings)

   :bdg-secondary-line:`May update; YAML paths this rule can change when a fix is applied.` :input:option:`sites[*].properties.stebbs <siteproperties.stebbs>`, :input:option:`sites[*].properties.building_archetype <siteproperties.building_archetype>`, :input:option:`sites[*].properties.anthropogenic_emissions.co2 <anthropogenicemissions.co2>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>`
