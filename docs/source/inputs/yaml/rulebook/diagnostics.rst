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
     - A configuration given as a path must exist.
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

*Applies when:* the configuration is given as a path.

A configuration given as a path must exist.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`document.not_found`

.. _validation-rule-read-error:

Configuration file unreadable
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``read_error``

*Applies when:* the configuration is given as a path and something exists there (a directory, or a link that cannot be followed, counts).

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
     - Checked against an older saved schema named with ``--schema-version``, the file must match that schema; when the check cannot be done, the report says so.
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

*Applies when:* ``suews validate --dry-run --schema-version`` or ``validate_single_file`` names an older schema version.

Checked against an older saved schema named with ``--schema-version``, the file
must match that schema; when the check cannot be done, the report says so.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`, :term:`field.unknown`, :term:`scheme.unknown_name`, :term:`validator.internal_error`, :term:`value.invalid`, :term:`value.not_allowed`, :term:`value.out_of_range`, :term:`value.wrong_type`

.. _validation-rule-schema-version:

Unsupported schema version
~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``schema_version``

*Applies when:* the declared schema version is unsupported or invalid, or is the label of an earlier release.

Reports when the configuration declares a ``schema_version`` (or legacy version
metadata) that the validator cannot read or convert. A configuration saved by
an earlier release must fit exactly one release that wrote its label. When it
fits none, the report names each place where it departs from the closest of
those releases, and what is wrong there. When one release is clearly the
closest, the other checks then read a copy of the file converted as that
release; a check that needs one of the places named is held back. The file
itself stays refused.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`document.schema_unsupported`, :term:`field.missing`, :term:`field.spelling_clash`, :term:`field.unknown`, :term:`scheme.incompatible`, :term:`scheme.unknown_name`, :term:`value.invalid`, :term:`value.not_allowed`, :term:`value.wrong_type`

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

.. list-table:: Automatic fixes (7 diagnostics)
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
   * - :ref:`Suggestion to accept not found or not applied <validation-rule-accepted-suggestion>`
     - Reports a name given to ``--accept`` that no suggestion for this file has.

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

.. _validation-rule-accepted-suggestion:

Suggestion to accept not found or not applied
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``accepted_suggestion``

*Applies when:* a suggestion chosen with --accept is not offered or not applied.

Reports a name given to ``--accept`` that no suggestion for this file has. No
suggestion is then applied and no file is written. It also warns when errors in
the file kept the accepted suggestions from being applied.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`validator.suggestion_not_applied`, :term:`validator.suggestion_not_offered`

Validator internals
-------------------

.. list-table:: Validator internals (3 diagnostics)
   :header-rows: 1
   :widths: 28 58 14
   :class: rulebook-table

   * - Rule
     - What it reports
     - Level
   * - :ref:`Unexpected validator error <validation-rule-pipeline-exception>`
     - When a check, or publishing the outputs, fails unexpectedly, the report says validation could not finish and gives the error.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Temporary files not removed <validation-rule-cleanup-warning>`
     - Emits a non-blocking warning when the validator cannot remove its temporary working directory after publishing outputs.
     - :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`
   * - :ref:`Validation summary message <validation-rule-validation-summary>`
     - Emits informational summary messages attached to a validated ``SUEWSConfig`` once consistency checks finish with no errors.
     - :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`

.. _validation-rule-pipeline-exception:

Unexpected validator error
~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``pipeline_exception``

*Applies when:* an exception that no check handles escapes a validation run, or writing the updated configuration and reports fails on the full command.

When a check, or publishing the outputs, fails unexpectedly, the report says
validation could not finish and gives the error.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`validator.internal_error`

.. _validation-rule-cleanup-warning:

Temporary files not removed
~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`  Rule ID: ``cleanup_warning``

*Applies when:* the temporary working files cannot be removed.

Emits a non-blocking warning when the validator cannot remove its temporary
working directory after publishing outputs.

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
