:doc-source: hand-written

.. _validation:

Validation Tool Reference
=========================

The ``suews validate`` command checks SUEWS YAML configuration files and writes
an updated YAML file plus a validation report. It is a validator first: structural
updates are applied where they are mechanical, while scientific initialisation
changes are only applied when explicitly requested.

What the Validator Does
-----------------------

``suews validate`` runs the unified SUEWS validator. Every check and fix it
applies is an entry in the validator's rule catalogue, listed with its
blocking class, fix policy and the configuration paths it reads and writes in
the :ref:`validation_rulebook`, which is generated from the catalogue in SuPy.
The rules run in three stages, and the report names a stage when validation
stops there:

- **Completeness Check**: detects missing critical physics options and omitted
  parameters directly against the ``SUEWSConfig`` schema, updates deprecated
  parameter names to current snake_case names without padding omitted
  optional fields with ``null`` placeholders, and validates forcing data (see
  :doc:`/inputs/forcing-data` for forcing data validation details).
- **Scientific Validation**: checks physics options, land-cover fractions,
  geography, irrigation, STEBBS, radiation, albedo, emissivity, and
  forcing-height consistency. Scientific initialisation transformations are
  suggestions by default (see `Scientific Fix Policy`_).
- **Model Compatibility**: validates the resulting configuration against the
  SUEWS data model, including the per-surface ``waterdist`` rules set out in
  :ref:`waterdist_yaml_rules`: when a ``waterdist`` block is present, an
  active surface (``sfr > 0``) must supply all its applicable destinations
  summing to ``1.0``, and an explicit ``0.0`` in an inapplicable slot is
  normalised to absent at YAML load.

Validation ends in a readiness verdict at one of two levels:

- ``config_runnable``: the YAML parses, every applicable configuration rule
  completed (a rule that does not apply is recorded as ``skipped``), and no
  blocking issue remains.
- ``run_ready``: ``config_runnable`` plus the run-time checks on the forcing
  data, the run period, restart continuity and the backend, all completed
  without blocking errors.

Otherwise the verdict is ``cannot_run`` (a blocking issue remains),
``incomplete`` (a rule could not finish) or ``partial`` (not every stage ran
to completion). Which findings block is set by each rule's blocking class and
the validation mode (selected with ``--mode``; see :ref:`api_command_line` for
the CLI options and defaults); the :ref:`validation_rulebook` explains the
classes and the per-finding verdicts.

.. toctree::
   :maxdepth: 1

   rulebook

Basic Usage
-----------

.. code-block:: bash

    # Validate one configuration and write updated_config.yml,
    # report_config.txt and report_config.json beside it
    suews validate config.yml

    # Apply scientific initialisation updates to the output YAML
    suews validate --science-fixes apply config.yml

    # Run scientific checks without suggestions or scientific updates
    suews validate --science-fixes off config.yml

    # Read-only in-memory validation of one file; no files are written
    suews validate --dry-run config.yml

    # Read-only validation including the forcing-file checks
    suews validate --dry-run --forcing on config.yml

    # Stop once a stage (structural, scientific or model check) reports a
    # blocking error (by default every stage runs, so one report lists every issue)
    suews validate --stop-on-error config.yml

A dry run takes exactly one file and skips forcing checks unless
``--forcing on`` is passed, so its verdict is at most ``config_runnable``
(see :ref:`api_command_line` for all ``suews validate`` flags and defaults).
A file labelled with an older ``schema_version`` is checked after the same
in-memory conversion that loading applies, with a warning; a label that no
release used, or a newer one, is an error. A current or unlabelled file is
read with current names only: an outdated name (for example
``soildepth`` for ``soil_depth``, or ``diagmethod`` and a thermal-layer
``cp``, the renames in the report excerpt below) gives a dry-run error as an
unknown input, whereas ``suews validate`` without ``--dry-run`` renames them
and writes the result to the updated YAML. With ``--science-fixes apply`` a
dry run does not catch outdated names in a current or unlabelled file: the
science fixes rename them before the file is loaded, and also move three
older forms (the flat STEBBS switches of schema 2026.5, folded into the
nested ``stebbs`` block, and ``model.control.forcing_file`` and
``model.control.output_file``, moved to ``forcing.file`` and ``output``), so
the dry run passes while loading the same file refuses it. Keys the current
schema does not know at all are still reported. If a dry run of an older file
reports unknown or missing parameters, run ``suews validate`` once without
``--dry-run`` and check the updated YAML.

.. note::

   The ``-p``/``--pipeline`` option (``A``, ``B``, ``C`` and their
   combinations) is deprecated: passing it prints a ``DEPRECATED:`` notice on
   stderr. The phase selectors, ``PHASE_X_FAILED`` error codes and
   phase-shaped outputs remain only as a compatibility layer and will be
   removed in the next formal release. Omit ``-p`` to run the unified
   validator. ``-p C --dry-run`` is the only form that accepts several files
   at once; to check several files without it, call ``suews validate
   --dry-run`` once per file (see `Batch Processing`_).

For complete usage options and advanced features, use:

.. code-block:: bash

    suews validate --help
    suews schema migrate --help
    suews schema version --help

Python Equivalents
~~~~~~~~~~~~~~~~~~

:func:`~supy.validate_config` runs the same validator in memory, writes no
files by default and leaves the forcing data out (``forcing="off"``), so its
verdict is at most ``config_runnable``; pass ``forcing="on"`` with a YAML file
path to evaluate ``run_ready``. For a loaded simulation,
:meth:`~supy.SUEWSSimulation.check_readiness` adds the forcing, run-period,
restart and backend checks; note that it defaults to ``mode="dev"``, whereas
``suews validate`` (see :ref:`api_command_line`) and
:func:`~supy.validate_config` default to the public profile. Both return a
:class:`~supy.ValidationReport`. See :doc:`/api/simulation` and
:doc:`/auto_examples/index` for Python usage examples.

Site Longitude and Resolved Engine Input
----------------------------------------

Use ``sites[*].properties.lng`` for longitude. The public configuration model
accepts ``lng`` and reports ``lon`` as an unknown site property. When longitude
is omitted from a source configuration, the model supplies its documented
default of -0.13 degrees.

Resolved input for the standalone ``suews-engine run`` command must contain
finite values for ``lat``, ``lng``, ``alt``, ``timezone``, ``surfacearea`` and
``z`` at every site it reads. Use the data model to export a source
configuration with defaults resolved before invoking the native engine.

Scientific Fix Policy
---------------------

``--science-fixes`` controls whether scientific initialisation transformations
are suggested, written, or skipped (see :ref:`api_command_line` for the CLI
default, and :ref:`validation_rulebook` for every scientific rule and its fix
policy):

- ``suggest``: report scientific initialisation transformations as suggested
  updates without writing them to YAML.
- ``apply``: apply the same transformations to the output YAML and record each
  change under **APPLIED UPDATES**.
- ``off``: run scientific validation checks only, without collecting or
  applying scientific transformation suggestions.

Climatology-derived values are initialisation suggestions, not scientific truth.
They may be inappropriate for observed initial states, spin-up workflows,
historical timezone settings, or specialist case studies.

Output Files
------------

When you run ``suews validate config.yml`` (without ``--dry-run``), it writes
beside the input file:

- ``updated_config.yml`` - the updated configuration from the last successful
  validation stage
- ``report_config.txt`` - the consolidated validation report
- ``report_config.json`` - the machine-readable sidecar. It is a consolidated
  ``ValidationReport`` (``{overall_status, verdict, phases:[...]}``) carrying
  every stage's findings across all severities (``ERROR``, ``WARNING``,
  ``INFO``, ``SUGGESTION``, ``APPLIED_FIX``, ``PASS``), so non-error
  informational messages are available to tooling, not just validation
  errors. This matches the ``data.validation_report`` field of the
  ``--format json`` output of the same command.

The names follow the input: ``updated_<file name>`` and
``report_<file stem>.txt`` / ``.json``.

Understanding Reports
---------------------

Reports use stable action sections:

- **ACTION NEEDED**: blocking validation errors that must be fixed before the
  configuration can be used.
- **REVIEW ADVISED**: warnings that are not blockers but should be reviewed.
- **SUGGESTED UPDATES**: scientific initialisation changes proposed when
  ``--science-fixes suggest`` is used.
- **APPLIED UPDATES**: structural updates, such as renamed parameters, and
  any scientific transformations applied because ``--science-fixes apply``
  was selected.
- **INFO**: non-blocking notes and successful validation summaries.

The header records the validation mode and the readiness verdict
(``# Readiness:``). When validation stops on a blocking failure, the header
also names the first failed stage on a ``# Validation stopped at:`` line:
**Completeness Check**, **Scientific Validation** or **Model Compatibility**.
Public and developer reports use the same stage names. Reports that complete
successfully, including warning-only reports, omit this line. Input and
command errors that occur before a validation stage starts do not name a
stage.

Example excerpt for a configuration that stops at Scientific Validation
(text in angle brackets stands for the configuration path and the message of
the rule that raised the finding):

.. code-block:: text

    # SUEWS Validation Report
    # ==================================================
    # Mode: Public
    # Validation stopped at: Scientific Validation
    # Readiness: cannot_run
    # ==================================================

    ## ACTION NEEDED
    - Found (1) critical scientific parameter error(s):
    -- <path> at site [1]: <message>
       Suggested fix: <fix>

    ## REVIEW ADVISED
    - Review (1) scientific warning(s):
    -- <path> at site [1]: <message>

    ## APPLIED UPDATES
    - Updated (2) renamed parameter(s) to current standards:
    -- diagmethod changed to roughness_sublayer
    -- cp changed to rho_cp

    ## INFO
    - Updated (2) renamed parameter(s):
    -- diagmethod changed to roughness_sublayer
    -- cp changed to rho_cp

    # ==================================================

Exit Codes
----------

For scripting and CI/CD:

- ``0`` - configuration is valid, including configurations with warnings or
  suggestions
- ``1`` - blocking validation errors were found, or validation could not
  start on the input (for example unreadable YAML, experimental features in
  public mode with ``--stop-on-error`` or, for a run that writes files, a
  file without a ``.yml`` or
  ``.yaml`` extension; ``--dry-run`` reads the file whatever its extension)
- ``2`` - command usage errors, such as a path that does not exist, an
  unknown option, or more than one file

JSON Output
-----------

``--format json`` prints a single JSON envelope on stdout with the keys
``status`` (``success``, ``warning`` or ``error``), ``data``, ``errors``,
``warnings`` and ``meta``. Deprecation notices go to stderr, so stdout stays
parseable. The content of ``data`` depends on the run:

- Without ``--dry-run``, for a run that completes: ``validation_report``
  (the same consolidated ``ValidationReport`` as the JSON sidecar),
  ``verdict``, ``report_file``, ``updated_yaml`` and ``phases_run``. Each
  finding in ``validation_report.phases[].issues`` carries ``phase``, ``severity``,
  ``code``, ``message``, ``yaml_path``, ``site_gridid``, ``site_index``,
  ``category``, ``suggested_value``, ``applied_fix``, ``verdict`` and
  ``rule_id``.
- Without ``--dry-run``, when validation cannot start or stops before it can
  return a report (for example a file without a ``.yml`` or ``.yaml``
  extension, YAML that cannot be read under ``--mode public``, a
  restricted experimental feature with ``--stop-on-error``, or a failure to
  write the output files; without ``--stop-on-error`` a restricted feature
  is one finding in a full report;
  under ``--mode dev`` unreadable YAML instead returns a full report):
  ``status`` is ``error``, the reason and an error ``code`` are in
  ``errors``, and ``data`` holds only ``verdict`` (``cannot_run`` or
  ``incomplete``) with, where known, ``file`` and a few fields specific to
  the failure; ``validation_report``, ``report_file``, ``updated_yaml`` and
  ``phases_run`` are absent.
- With ``--dry-run``: ``schema_version``, ``files`` (one entry per file with
  ``file``, ``valid``, ``error_count`` and ``verdict``), ``is_valid`` and
  ``verdict``. Blocking findings are listed in the top-level ``errors``.

CI/CD Integration
-----------------

.. code-block:: yaml

    - name: Validate SUEWS Configuration
      run: suews validate --dry-run --format json config.yml > results.json

The step fails when ``suews validate`` exits with a non-zero status; the
verdict and findings are in ``results.json``.

Batch Processing
~~~~~~~~~~~~~~~~

.. code-block:: bash

    #!/bin/bash
    for config in configs/*.yml; do
        if suews validate --dry-run "$config" > /dev/null; then
            echo "OK $config"
        else
            echo "FAILED $config - needs attention"
        fi
    done

Troubleshooting
---------------

**"Command not found"**
   Install SuPy: ``pip install supy``

**"File not found"**
   Check the file path and ensure the file exists.

**"Validation failed after updates"**
   Some issues need manual intervention. Check the **ACTION NEEDED** section in
   ``report_config.txt``.

**"Unknown parameter"**
   You may have a typo or be using an outdated configuration format. The
   validator reports renamed parameters using current snake_case names.
