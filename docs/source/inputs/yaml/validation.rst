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

The validation system performs three groups of checks:

- **Completeness check**: detects missing critical physics parameters and
  omitted optional parameters directly against the ``SUEWSConfig`` schema,
  updates deprecated parameter names to current snake_case names without
  padding omitted optional fields with ``null`` placeholders, and validates
  forcing data (see :doc:`/inputs/forcing-data` for forcing data validation
  details).
- **Scientific validation**: checks physics options, land-cover fractions,
  geography, irrigation, STEBBS, radiation, albedo, emissivity, and forcing-height
  consistency. Scientific initialisation transformations are suggestions by
  default.
- **Model compatibility**: validates the resulting configuration against the
  SUEWS data model. For per-surface ``waterdist`` blocks, active surfaces
  (``sfr > 0``) must supply all seven applicable destinations summing to
  ``1.0`` whenever a ``waterdist`` block is present (omitting the whole block
  uses surface-specific defaults, and inactive ``sfr == 0`` surfaces may omit
  applicable destinations). Explicit ``0.0`` in inapplicable slots
  (self-routing ``to_<self>``, ``to_soilstore`` on impervious surfaces, or
  ``to_runoff`` on pervious surfaces) is normalised to absent at YAML load
  while non-zero or invalid values fail; post-load live mutations introducing
  inapplicable slots (including ``0.0``) or raising ``sfr`` from ``0`` to
  ``> 0`` without applicable destinations fail before engine execution (see
  :ref:`waterdist_yaml_rules`).

The checks and fixes in the validator's rule catalogue are listed, with their
blocking behaviour, fix policy and the configuration paths they read and write,
in the :doc:`rulebook`, which is generated from the catalogue in SuPy.

.. toctree::
   :hidden:

   rulebook

Basic Usage
-----------

.. code-block:: bash

    # Validate configuration and write updated_config.yml plus report_config.txt
    suews validate config.yml

    # Apply Phase B scientific initialisation updates to the output YAML
    suews validate --science-fixes apply config.yml

    # Run Phase B scientific checks without suggestions or scientific updates
    suews validate --science-fixes off config.yml

    # Run full read-only in-memory validation (Phases A, B, and C) without writing files
    suews validate --dry-run config.yml

    # Run read-only validation including forcing-file checks
    suews validate --dry-run --forcing on config.yml

    # Check one or more files against the schema and model only without writing files
    suews validate -p C --dry-run config1.yml config2.yml

    # Continue running downstream read-only phases after an upstream failure
    suews validate --continue-on-error config.yml

For complete usage options and advanced features, use:

.. code-block:: bash

    suews validate --help
    suews schema migrate --help
    suews schema version --help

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

Phase B Scientific Fix Policy
-----------------------------

``--science-fixes`` controls transformations that can change scientific or
user-provided values:

- ``suggest`` (default): report CRU-derived initial temperatures, annual/monthly
  temperature metrics, DLS/timezone, deciduous LAI seasonality, vegetation albedo,
  removal of the initial snow albedo for a snow-free start (its default 0.5 then
  applies), CO2/STEBBS nullification, setpoint/profile cleanup,
  WWR-dependent nullification, and small land-cover fraction normalisation as
  suggested updates. They are not written to YAML.
- ``apply``: apply the same transformations to the output YAML and record each
  change under **APPLIED UPDATES**.
- ``off``: run scientific validation checks only. No scientific transformation
  suggestions are collected or applied.

Climatology-derived values are initialisation suggestions, not scientific truth.
They may be inappropriate for observed initial states, spin-up workflows,
historical timezone settings, or specialist case studies.

Output Files
------------

When you run ``suews validate config.yml``, it creates:

- ``updated_config.yml`` - the updated configuration from the last successful
  validation phase
- ``report_config.txt`` - the consolidated validation report
- ``report_config.json`` - the machine-readable sidecar. It is a consolidated
  ``ValidationReport`` (``{overall_status, phases:[...]}``) carrying every
  phase's findings across all severities (``ERROR``, ``WARNING``, ``INFO``,
  ``SUGGESTION``, ``APPLIED_FIX``, ``PASS``), so non-error informational
  messages are available to tooling, not just validation errors. This matches
  the ``data.validation_report`` field of the ``--format json`` output.

Understanding Reports
---------------------

Reports use stable action sections:

- **ACTION NEEDED**: blocking validation errors that must be fixed before the
  configuration can be used.
- **REVIEW ADVISED**: warnings that are not blockers but should be reviewed.
- **SUGGESTED UPDATES**: scientific initialisation changes proposed by Phase B
  when ``--science-fixes suggest`` is used.
- **APPLIED UPDATES**: structural updates and any scientific transformations
  applied because ``--science-fixes apply`` was selected.
- **INFO**: non-blocking notes and successful validation summaries.

When validation stops on a blocking failure, the header names the first failed
stage recorded in the structured phase results: **Completeness Check** (A),
**Scientific Validation** (B), or **Model Compatibility** (C). Public and
developer reports use the same stage names. Reports that complete successfully,
including warning-only reports, omit this line. Input and command errors that
occur before a validation phase starts do not claim an A, B, or C stage.

Example excerpt:

.. code-block:: text

    # SUEWS Validation Report
    # ==================================================
    # Mode: Public
    # Validation stopped at: Scientific Validation
    # ==================================================

    ## ACTION NEEDED
    - Found (1) critical missing parameter(s):
    -- net_radiation has been added to updated YAML and set to null
       Location: model.physics.net_radiation

    ## REVIEW ADVISED
    - Review (1) scientific warning(s):
    -- forcing_height at site [1]: Measurement height is close to roof level.

    ## SUGGESTED UPDATES
    - Suggested (3) scientific initialisation update(s).
    - These suggestions were not written to the updated YAML. They may be inappropriate for observed initial states, spin-up workflows, historical timezone settings, or specialist case studies.
    -- initial_states.paved at site [1]: temperature, tsfc, tin -> 12.4 C (Set from CRU data for coordinates (51.51, -0.13) for month 1. Source: CRU TS climatology-derived initialisation heuristic.)
    -- anthropogenic_emissions.startdls at site [1]: 0 -> 86 (Calculated DLS start for coordinates (51.51, -0.13). Source: Timezone and daylight-saving calculation from site coordinates.)

    ## APPLIED UPDATES
    - Updated (2) renamed parameter(s) to current standards:
    -- diagmethod changed to roughness_sublayer
    -- cp changed to rho_cp

    # ==================================================

Exit Codes
----------

For scripting and CI/CD:

- ``0`` - configuration is valid, including configurations with warnings or
  suggestions
- ``1`` - blocking validation errors were found
- ``2`` - command usage or file errors

JSON Output
-----------

JSON output exposes separate issue arrays with stable fields:
``errors``, ``warnings``, ``suggestions``, ``applied_fixes``, and ``info``.
Each issue includes ``code``, ``severity``, ``path``, ``site_gridid``,
``message``, ``suggested_value``, and ``source`` where available.

CI/CD Integration
-----------------

.. code-block:: yaml

    - name: Validate SUEWS Configuration
      run: |
        suews validate -p C --dry-run --format json config.yml > results.json
        if [ $? -ne 0 ]; then
          echo "Configuration validation failed"
          exit 1
        fi

Batch Processing
~~~~~~~~~~~~~~~~

.. code-block:: bash

    #!/bin/bash
    for config in configs/*.yml; do
        if suews validate -p C --dry-run "$config" > /dev/null; then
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
