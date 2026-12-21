:doc-source: generated
:doc-generator: docs/generate_rulebook_rst.py

.. _validation-rulebook-diagnostics:

Entry and validator diagnostics
===============================

Event-driven diagnostic entries emitted when a file, schema, intake,
or planner condition occurs. Groups below reflect where a diagnostic
originates, not an execution order.

Reading the configuration file
------------------------------

All diagnostics in this section are :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`.

.. list-table:: Reading the configuration file (7 diagnostics)
   :header-rows: 1
   :widths: 30 70
   :class: rulebook-table

   * - Rule
     - What it reports
   * - :ref:`Configuration file not found <validation-rule-file-not-found>`
     - Reports when the requested configuration file path does not exist before YAML loading begins.
   * - :ref:`Configuration file unreadable <validation-rule-read-error>`
     - The configuration must be a readable UTF-8 file whose name ends in ``.yml`` or ``.yaml``.
   * - :ref:`Configuration form not recognised <validation-rule-normalisation-error>`
     - Reports when the loaded configuration cannot be normalised into the canonical representation expected by the validator (for example a malformed physics selector block).
   * - :ref:`Conflicting field spellings <validation-rule-spelling-clash>`
     - Reports when a configuration supplies two conflicting spellings or aliases for the same field within the same mapping (for example both a canonical field name and a retired legacy alias).
   * - :ref:`Disallowed YAML document features <validation-rule-invalid-document>`
     - Reports when a YAML document or in-memory configuration violates document-graph constraints, such as disallowed aliases or aliased shared containers.
   * - :ref:`Invalid YAML syntax <validation-rule-yaml-parse-error>`
     - Reports when the configuration text cannot be parsed as valid YAML, including syntax errors and duplicate mapping keys detected during loading.
   * - :ref:`YAML top level not a mapping <validation-rule-yaml-not-mapping>`
     - Reports when the top-level YAML document is not a key-value mapping (for example a list, scalar, or empty file).

.. _validation-rule-file-not-found:

Configuration file not found
~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``file_not_found``

*Applies when:* configuration path does not exist.

Reports when the requested configuration file path does not exist before YAML
loading begins.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`document.not_found`

.. _validation-rule-read-error:

Configuration file unreadable
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``read_error``

*Applies when:* the configuration is given as a path and something exists there.

The configuration must be a readable UTF-8 file whose name ends in ``.yml`` or
``.yaml``.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`document.unreadable`

.. _validation-rule-normalisation-error:

Configuration form not recognised
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``normalisation_error``

*Applies when:* configuration normalisation raises an error.

Reports when the loaded configuration cannot be normalised into the canonical
representation expected by the validator (for example a malformed physics
selector block).

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`document.normalisation_failed`

.. _validation-rule-spelling-clash:

Conflicting field spellings
~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``spelling_clash``

*Applies when:* conflicting field spellings or aliases appear together.

Reports when a configuration supplies two conflicting spellings or aliases for
the same field within the same mapping (for example both a canonical field name
and a retired legacy alias).

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.spelling_clash`

.. _validation-rule-invalid-document:

Disallowed YAML document features
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``invalid_document``

*Applies when:* document graph contains disallowed aliases or cycles.

Reports when a YAML document or in-memory configuration violates document-graph
constraints, such as disallowed aliases or aliased shared containers.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`document.invalid`

.. _validation-rule-yaml-parse-error:

Invalid YAML syntax
~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``yaml_parse_error``

*Applies when:* YAML parsing fails.

Reports when the configuration text cannot be parsed as valid YAML, including
syntax errors and duplicate mapping keys detected during loading.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`document.yaml_syntax`

.. _validation-rule-yaml-not-mapping:

YAML top level not a mapping
~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``yaml_not_mapping``

*Applies when:* top-level YAML document is not a mapping.

Reports when the top-level YAML document is not a key-value mapping (for
example a list, scalar, or empty file).

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`document.not_mapping`

Schema version
--------------

.. list-table:: Schema version (3 diagnostics)
   :header-rows: 1
   :widths: 28 58 14
   :class: rulebook-table

   * - Rule
     - What it reports
     - Level
   * - :ref:`Errors against an older schema <validation-rule-older-schema-validation>`
     - Reports structural JSON Schema errors (or an unexpected validation error) when checking a file explicitly against a saved older schema version via the CLI.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Unsupported schema version <validation-rule-schema-version>`
     - Reports when the configuration declares a ``schema_version`` (or legacy version metadata) that the validator cannot read or convert.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Older schema converted <validation-rule-schema-converted>`
     - Emits a non-blocking warning when an older supported schema version is converted in memory to the current schema before running checks.
     - :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`

.. _validation-rule-older-schema-validation:

Errors against an older schema
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``older_schema_validation``

*Applies when:* validating against a saved older JSON Schema.

Reports structural JSON Schema errors (or an unexpected validation error) when
checking a file explicitly against a saved older schema version via the CLI.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`, :term:`field.unknown`, :term:`scheme.unknown_name`, :term:`validator.internal_error`, :term:`value.invalid`, :term:`value.not_allowed`, :term:`value.out_of_range`, :term:`value.wrong_type`

.. _validation-rule-schema-version:

Unsupported schema version
~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``schema_version``

*Applies when:* declared schema version is unsupported or invalid.

Reports when the configuration declares a ``schema_version`` (or legacy version
metadata) that the validator cannot read or convert.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`document.schema_unsupported`

.. _validation-rule-schema-converted:

Older schema converted
~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`  Rule ID: ``schema_converted``

*Applies when:* input uses an older supported schema version.

Emits a non-blocking warning when an older supported schema version is
converted in memory to the current schema before running checks.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`document.schema_older`

Building the model configuration
--------------------------------

.. list-table:: Building the model configuration (7 diagnostics)
   :header-rows: 1
   :widths: 28 58 14
   :class: rulebook-table

   * - Rule
     - What it reports
     - Level
   * - :ref:`Inconsistent in-memory configuration <validation-rule-invalid-model-state>`
     - Reports when a live ``SUEWSConfig`` instance fails pre-serialisation shape checks or cannot be safely snapshotted or serialised for validation.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Invalid field value <validation-rule-invalid-field-value>`
     - Reports when a field's own value cannot be read or resolved (for example an unknown physics scheme name, wrong type, non-finite number, or disallowed null).
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Invalid leaf senescence state <validation-rule-senescence-state-error>`
     - Reports when pre-serialisation validation of a live ``SUEWSConfig`` detects an invalid vegetation senescence degree-day (``sdd_id``) value.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Invalid profile time keys <validation-rule-profile-key-error>`
     - Reports when pre-serialisation validation of a live ``SUEWSConfig`` detects invalid or colliding diurnal or sub-hourly profile keys without a more specific structured rule finding.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Malformed sites section <validation-rule-site-structure>`
     - Reports when a present ``sites`` section is null or not a list or mapping, or when an entry in ``sites`` is not a mapping of site properties.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Required value left empty <validation-rule-non-null-value-error>`
     - Reports when pre-serialisation validation of a live ``SUEWSConfig`` detects a null value on a non-optional field without a more specific structured rule finding.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Default value applied <validation-rule-default-applied>`
     - Emits an informational notice for each omitted or null scalar field in a valid configuration that ``SUEWSConfig`` interprets using its model default value.
     - :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`

.. _validation-rule-invalid-model-state:

Inconsistent in-memory configuration
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``invalid_model_state``

*Applies when:* a live SUEWSConfig cannot be snapshotted or serialised.

Reports when a live ``SUEWSConfig`` instance fails pre-serialisation shape
checks or cannot be safely snapshotted or serialised for validation.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`config.invalid_state`

.. _validation-rule-invalid-field-value:

Invalid field value
~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``invalid_field_value``

*Applies when:* a read or gating field has an invalid value.

Reports when a field's own value cannot be read or resolved (for example an
unknown physics scheme name, wrong type, non-finite number, or disallowed
null). Reported once per field while rules that depend on that field are marked
as ``blocked`` and listed in ``blocked_rules`` on this finding.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`, :term:`field.unknown`, :term:`scheme.unknown_name`, :term:`value.invalid`, :term:`value.not_allowed`, :term:`value.not_finite`, :term:`value.out_of_range`, :term:`value.wrong_type`

.. _validation-rule-senescence-state-error:

Invalid leaf senescence state
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``senescence_state_error``

*Applies when:* live model senescence-state check raises an error.

Reports when pre-serialisation validation of a live ``SUEWSConfig`` detects an
invalid vegetation senescence degree-day (``sdd_id``) value.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`value.invalid`

.. _validation-rule-profile-key-error:

Invalid profile time keys
~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``profile_key_error``

*Applies when:* live model profile-key check raises an error.

Reports when pre-serialisation validation of a live ``SUEWSConfig`` detects
invalid or colliding diurnal or sub-hourly profile keys without a more specific
structured rule finding.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`, :term:`profile.bad_keys`, :term:`value.wrong_type`

.. _validation-rule-site-structure:

Malformed sites section
~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``site_structure``

*Applies when:* sites container or a site entry has the wrong shape.

Reports when a present ``sites`` section is null or not a list or mapping, or
when an entry in ``sites`` is not a mapping of site properties.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`, :term:`value.wrong_type`

.. _validation-rule-non-null-value-error:

Required value left empty
~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``non_null_value_error``

*Applies when:* live model non-null reference check raises an error.

Reports when pre-serialisation validation of a live ``SUEWSConfig`` detects a
null value on a non-optional field without a more specific structured rule
finding.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`, :term:`value.wrong_type`

.. _validation-rule-default-applied:

Default value applied
~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`  Rule ID: ``default_applied``

*Applies when:* an omitted or null scalar field receives a model default.

Emits an informational notice for each omitted or null scalar field in a valid
configuration that ``SUEWSConfig`` interprets using its model default value.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.omitted`

Run period and initialisation
-----------------------------

.. list-table:: Run period and initialisation (3 diagnostics)
   :header-rows: 1
   :widths: 28 58 14
   :class: rulebook-table

   * - Rule
     - What it reports
     - Level
   * - :ref:`Checks could not start <validation-rule-validation-initialization>`
     - Reports when the scientific checks cannot initialise from the supplied configuration input.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Invalid start or end time <validation-rule-simulation-bounds>`
     - Reports when ``model.control.start_time`` or ``model.control.end_time`` is malformed or unordered, preventing the scientific checks from reading the simulation period.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Start season unknown <validation-rule-seasonal-bounds-unavailable>`
     - Emits a non-blocking warning when ``model.control.start_time`` is not set and the forcing bounds cannot be read, so season-dependent checks and suggestions cannot run.
     - :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`

.. _validation-rule-validation-initialization:

Checks could not start
~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``validation_initialization``

*Applies when:* scientific-check initialisation raises an error.

Reports when the scientific checks cannot initialise from the supplied
configuration input.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`validator.init_failed`

.. _validation-rule-simulation-bounds:

Invalid start or end time
~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``simulation_bounds``

*Applies when:* simulation start or end time is malformed or unordered.

Reports when ``model.control.start_time`` or ``model.control.end_time`` is
malformed or unordered, preventing the scientific checks from reading the
simulation period.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`run.bounds_invalid`

.. _validation-rule-seasonal-bounds-unavailable:

Start season unknown
~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`  Rule ID: ``seasonal_bounds_unavailable``

*Applies when:* start_time is unset and forcing bounds are unavailable.

Emits a non-blocking warning when ``model.control.start_time`` is not set and
the forcing bounds cannot be read, so season-dependent checks and suggestions
cannot run.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`run.season_unknown`

Automatic fixes
---------------

All diagnostics in this section are :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`.

.. list-table:: Automatic fixes (6 diagnostics)
   :header-rows: 1
   :widths: 30 70
   :class: rulebook-table

   * - Rule
     - What it reports
   * - :ref:`Automatic fix limit reached <validation-rule-fix-round-cap>`
     - Reports when the iterative scientific fix-recheck loop reaches its maximum round limit without converging; fix application is aborted.
   * - :ref:`Automatic fixes repeating <validation-rule-fix-oscillation>`
     - Reports when the iterative scientific fix-recheck loop returns to a previously visited configuration state; fix application is aborted.
   * - :ref:`Conflicting automatic fixes <validation-rule-patch-conflict>`
     - Reports when two proposed scientific fixes target the same or overlapping YAML paths with conflicting values; fix application is aborted without mutating the configuration.
   * - :ref:`Failure applying chosen suggestions <validation-rule-apply-science-suggestions>`
     - Reports an unexpected failure while applying caller-selected scientific suggestions.
   * - :ref:`Failure applying fixes <validation-rule-apply-patches>`
     - Reports an unexpected failure while applying a planned batch of scientific fix patches.
   * - :ref:`Failure tracking fix progress <validation-rule-fix-loop-fingerprint>`
     - Reports an unexpected failure while computing a canonical state fingerprint inside the fix-recheck loop.

.. _validation-rule-fix-round-cap:

Automatic fix limit reached
~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``fix_round_cap``

*Applies when:* fix-recheck loop exhausts max_rounds without converging.

Reports when the iterative scientific fix-recheck loop reaches its maximum
round limit without converging; fix application is aborted.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`validator.fix_oscillation`

.. _validation-rule-fix-oscillation:

Automatic fixes repeating
~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``fix_oscillation``

*Applies when:* fix-recheck loop repeats a prior state.

Reports when the iterative scientific fix-recheck loop returns to a previously
visited configuration state; fix application is aborted.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`validator.fix_oscillation`

.. _validation-rule-patch-conflict:

Conflicting automatic fixes
~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``patch_conflict``

*Applies when:* proposed scientific fix patches conflict.

Reports when two proposed scientific fixes target the same or overlapping YAML
paths with conflicting values; fix application is aborted without mutating the
configuration.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`validator.patch_conflict`

.. _validation-rule-apply-science-suggestions:

Failure applying chosen suggestions
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``apply_science_suggestions``

*Applies when:* applying selected science suggestions raises an exception.

Reports an unexpected failure while applying caller-selected scientific
suggestions. Emits only the shared execution code ``validator.rule_failed``.

.. _validation-rule-apply-patches:

Failure applying fixes
~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``apply_patches``

*Applies when:* applying scientific fix patches raises an exception.

Reports an unexpected failure while applying a planned batch of scientific fix
patches. Emits only the shared execution code ``validator.rule_failed``.

.. _validation-rule-fix-loop-fingerprint:

Failure tracking fix progress
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``fix_loop_fingerprint``

*Applies when:* computing the fix-loop state fingerprint raises an exception.

Reports an unexpected failure while computing a canonical state fingerprint
inside the fix-recheck loop. Emits only the shared execution code
``validator.rule_failed``.

Validator internals
-------------------

.. list-table:: Validator internals (7 diagnostics)
   :header-rows: 1
   :widths: 28 58 14
   :class: rulebook-table

   * - Rule
     - What it reports
     - Level
   * - :ref:`Unexpected validator error <validation-rule-pipeline-exception>`
     - When a check fails unexpectedly inside the validator, the report says validation could not finish and gives the error.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Updated configuration header missing <validation-rule-malformed-yaml-header>`
     - Reports when the updated YAML file produced by the staged structure runner is missing its expected header marker.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Updated configuration not written <validation-rule-missing-yaml>`
     - Reports when a staged pipeline runner finishes without errors yet fails to write its expected updated YAML output file.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Validation report not written <validation-rule-missing-report>`
     - Reports when a staged pipeline runner finishes without errors yet fails to write its expected text report file.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Temporary files left after output <validation-rule-temporary-cleanup-failed>`
     - Emits a non-blocking warning in the CLI JSON envelope when outputs were published but removing the temporary working directory failed.
     - :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`
   * - :ref:`Temporary files not removed <validation-rule-cleanup-warning>`
     - Emits a non-blocking warning when the staged validation engine cannot remove its temporary working directory after publishing outputs.
     - :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`
   * - :ref:`Validation summary message <validation-rule-validation-summary>`
     - Emits informational summary messages attached to a validated ``SUEWSConfig`` once consistency checks finish with no errors.
     - :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`

.. _validation-rule-pipeline-exception:

Unexpected validator error
~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``pipeline_exception``

*Applies when:* an exception that no check handles escapes a validation run.

When a check fails unexpectedly inside the validator, the report says
validation could not finish and gives the error.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`validator.internal_error`

.. _validation-rule-malformed-yaml-header:

Updated configuration header missing
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``malformed_yaml_header``

*Applies when:* staged updated YAML output lacks expected header.

Reports when the updated YAML file produced by the staged structure runner is
missing its expected header marker.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`validator.internal_error`

.. _validation-rule-missing-yaml:

Updated configuration not written
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``missing_yaml``

*Applies when:* staged pipeline runner omits expected YAML output.

Reports when a staged pipeline runner finishes without errors yet fails to
write its expected updated YAML output file.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`validator.internal_error`

.. _validation-rule-missing-report:

Validation report not written
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``missing_report``

*Applies when:* staged pipeline runner omits expected text report.

Reports when a staged pipeline runner finishes without errors yet fails to
write its expected text report file.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`validator.internal_error`

.. _validation-rule-temporary-cleanup-failed:

Temporary files left after output
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`  Rule ID: ``temporary_cleanup_failed``

*Applies when:* CLI fails to remove temporary working files.

Emits a non-blocking warning in the CLI JSON envelope when outputs were
published but removing the temporary working directory failed.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`validator.cleanup_warning`

.. _validation-rule-cleanup-warning:

Temporary files not removed
~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`  Rule ID: ``cleanup_warning``

*Applies when:* staged engine cannot remove temporary working files.

Emits a non-blocking warning when the staged validation engine cannot remove
its temporary working directory after publishing outputs.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`validator.cleanup_warning`

.. _validation-rule-validation-summary:

Validation summary message
~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`  Rule ID: ``validation_summary``

*Applies when:* validated model attaches summary info messages.

Emits informational summary messages attached to a validated ``SUEWSConfig``
once consistency checks finish with no errors.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`validator.summary`
