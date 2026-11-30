:doc-source: hand-written

.. _schema_cli:

Schema Management CLI
=====================

The ``suews schema`` command manages SUEWS YAML configuration schemas: it reports the schema versions this SuPy
knows about, checks and restamps the ``schema_version`` of configuration files, migrates files between schema
versions, and exports the JSON Schema. Configuration validation is handled by ``suews validate``.

This page explains how the commands fit together. The complete, generated list of arguments, options and defaults
for every subcommand is in the :ref:`api_command_line` reference, or run ``suews schema <subcommand> --help``.

Installation
------------

The ``suews schema`` command is installed with SuPy:

.. code-block:: bash

   pip install supy

Available Commands
------------------

.. code-block:: bash

   suews schema --help              # Show help and available commands
   suews schema info                # Display schema version information
   suews schema version FILES       # Check or restamp schema_version labels
   suews schema migrate FILES       # Migrate between schema versions
   suews schema export              # Export the JSON Schema
   suews schema convert-soil ...    # Coordinated soil-observation conversion (see below)

Called without a subcommand, ``suews schema`` prints a summary of the current JSON Schema;
``suews schema --format json`` wraps the full schema in the standard JSON envelope
(see :doc:`/contributing/json-output-integration`), and ``--version`` selects another schema version.

Command Reference
-----------------

info
~~~~

Display the current schema version and every schema version this SuPy knows about, each with its description.

.. code-block:: bash

   suews schema info

With the group option ``--quiet`` (``suews schema --quiet info``) it prints only the current schema version.

version
~~~~~~~

Check, or restamp, the ``schema_version`` label of configuration files.

.. code-block:: bash

   # Check the label of one or more files
   suews schema version config.yml
   suews schema version configs/*.yml

   # Restamp the label to the current schema version
   suews schema version config.yml --update

   # Restamp without keeping a backup copy (not recommended)
   suews schema version config.yml --update --no-backup

Each file is reported as compatible (a migration path to the current schema exists), incompatible, or missing a
label. ``--update`` only rewrites the ``schema_version`` value (to the current version, or to ``--target-version``);
it does not change any other field, so use ``migrate`` to upgrade an older file. By default the original is kept as
``<name>.backup-YYYYMMDD-HHMMSS.yml``. The command exits ``1`` only when a file cannot be read or written; an
incompatible or missing label does not change the exit code.

migrate
~~~~~~~

Migrate configuration files to the current schema version (or to ``--target-version``).

.. code-block:: bash

   # Migrate to the current schema version
   suews schema migrate old_config.yml

   # Migrate several files into an output directory
   suews schema migrate configs/*.yml --output-dir migrated/

   # Preview what would be done without writing files
   suews schema migrate config.yml --dry-run

Without ``--output-dir``, each migrated copy is written next to its original as ``<name>.migrated.yml`` and the input
is left unchanged. With ``--output-dir``, the copy is written into that directory under its original file name, so the
directory must differ from the one holding the inputs, or the inputs are overwritten. A file already at the target version
is skipped unless the current rules normalise its content, in which case the normalised copy is written. ``migrate`` applies every registered migration handler between the file's version and
the target in one call, so there is no need to migrate step by step.

For a worked migration with a measurable change in runoff, see :ref:`schema_dev12_water_routing`.

export
~~~~~~

Export the JSON Schema for SUEWS configurations.

.. code-block:: bash

   # Export the current schema to a file
   suews schema export -o schema.json

   # Export with the label of another known version (listed by ``suews schema info``)
   suews schema export --version <schema-version> -o schema-<schema-version>.json

   # Export as YAML
   suews schema export --format yaml -o schema.yaml

``--version`` relabels the schema generated from the current data model and restores only selected historical
details, so it is not a full reconstruction of an older schema; validate an older file by migrating it first.
Without ``-o`` the schema is shown in a formatted panel on the terminal; add the group option ``--quiet``
(``suews schema --quiet export``) to print the raw schema to stdout instead.

Group Options
-------------

``--verbose``/``-v`` and ``--quiet``/``-q`` belong to the ``suews schema`` group, so they go before the
subcommand, for example ``suews schema --quiet info``. ``--quiet`` suppresses the progress and summary output
of the subcommands.

Examples
--------

**Example 1: Check and restamp schema versions**

.. code-block:: bash

   # Check current labels
   suews schema version configs/*.yml

   # Restamp all labels to the current version
   suews schema version configs/*.yml --update

**Example 2: CI/CD validation**

.. code-block:: bash

   # Validate all configs in a CI pipeline (read-only)
   suews validate -p C --dry-run configs/*.yml

   # Output validation results as JSON for processing
   suews validate -p C --dry-run --format json configs/*.yml > validation.json

Checking several files in one call needs ``-p C --dry-run``, which prints a ``DEPRECATED:`` notice to stderr; for
one file, ``suews validate --dry-run config.yml`` is enough.

**Example 3: Migration workflow**

.. code-block:: bash

   # Check what needs migration
   suews schema version old_configs/*.yml

   # Dry run migration
   suews schema migrate old_configs/*.yml --dry-run

   # Perform migration
   suews schema migrate old_configs/*.yml --output-dir updated_configs/

   # Validate migrated files
   suews validate -p C --dry-run updated_configs/*.yml

**Example 4: Schema documentation**

.. code-block:: bash

   # Export the current schema for documentation
   suews schema export -o docs/schema.json

   # Export a YAML rendering of the same schema
   suews schema export --format yaml -o docs/schema.yaml

Integration with Other Tools
----------------------------

Using with Python
~~~~~~~~~~~~~~~~~

The schema CLI can be called from Python scripts:

.. code-block:: python

   import json
   import subprocess

   # Validate a configuration (read-only)
   result = subprocess.run(
       ["suews", "validate", "--dry-run", "--format", "json", "config.yml"],
       capture_output=True,
       text=True,
   )
   validation = json.loads(result.stdout)

   # Read the current schema version
   result = subprocess.run(
       ["suews", "schema", "--quiet", "info"],
       capture_output=True,
       text=True,
   )
   current_schema = result.stdout.strip()

Using in CI/CD
~~~~~~~~~~~~~~

**GitHub Actions example:**

.. code-block:: yaml

   - name: Validate SUEWS configs
     run: |
       suews validate -p C --dry-run configs/*.yml

   - name: Report schema versions
     run: |
       suews schema version configs/*.yml

The second step reports labels but fails only on files it cannot read.

**Pre-commit hook example:**

.. code-block:: yaml

   repos:
     - repo: local
       hooks:
         - id: validate-suews-config
           name: Validate SUEWS configs
           entry: suews validate
           language: system
           files: '\.yml$'
           pass_filenames: true
           args: ['-p', 'C', '--dry-run']

CLI Best Practices
------------------

1. **Always specify schema version**: Include ``schema_version`` in your YAML files
2. **Validate before running**: Use ``suews validate`` before running simulations
3. **Migrate rather than restamp**: ``suews schema version --update`` changes only the label; ``suews schema migrate``
   upgrades the content
4. **Use CI/CD validation**: Integrate validation into your automated workflows
5. **Document versions**: Keep track of which schema version your configs use

CLI Troubleshooting
-------------------

**Issue: Command not found**

Ensure SuPy is installed:

.. code-block:: bash

   pip install supy

**Issue: Validation fails but config works**

Check if you're validating against the correct schema version:

.. code-block:: bash

   suews schema version config.yml
   suews validate --dry-run --schema-version <correct_version> config.yml

**Issue: Migration fails**

Check that the file's ``schema_version`` is one of the versions listed by ``suews schema info``. A YAML file
with no ``schema_version`` (and no legacy ``version`` or ``config_version`` field) is treated as the current version by
``migrate``; to upgrade such a file from an
older release, use ``suews convert -i old.yml -o new.yml -f <release-tag>`` (see :doc:`/inputs/converter`).

Coordinated soil-observation conversion
---------------------------------------

Legacy volumetric (method 1) and gravimetric (method 2) forcing must be
converted together with the YAML configuration. Renaming ``xsmd`` alone
cannot establish liquid-water content. Provide ``soil_field_capacity`` on
every positive-area non-water surface in the input YAML; it is not inferred
from the retired sensor ``smcap``. The available water capacity remains
``soil_store_capacity``.

.. code-block:: bash

   suews convert -i legacy.yml -o converted/config.yml \
       --forcing legacy.txt --forcing-output converted/forcing.txt \
       --manifest converted/conversion.json \
       --layer-top 0 --layer-depth 0.2 --dry-run

Remove ``--dry-run`` to write the validated pair and its manifest.
The identical operation is available as ``suews schema convert-soil``.
Output paths must be new and distinct; input files are never overwritten.
A dry run reports proposed hashes, changes and missing information without
writing files or stamping a new schema. The manifest records the original
method, units, layer bounds, fine-earth fraction, density scaling, warnings
and SHA256 hashes of both input and output files.

Both layer bounds must be confirmed explicitly in metres. The layer must
start at zero and span every active non-water soil store. Use
``--legacy-depth-is-thickness`` only when the old ``depth`` really described
the represented layer thickness; that value is then converted from mm to m
and checked against the confirmed bounds.
Otherwise the explicit bounds replace the old installation-depth value while
preserving its reference. A saved selector labelled only ``observed`` needs
``--source-unit 'm3 m-3'`` or ``--source-unit 'kg kg-1'`` to resolve its
lost method provenance. Numeric methods and conflicting declared units are
checked before schema parsing.

The converter reads whitespace tables with named headers. For headerless
24-column tables, ``--source-contract`` names the forcing contract of the
file: ``1.0.0`` to ``1.2.0`` select legacy ``xsmd`` at position 20, and
``2.0.0`` selects canonical ``sm``. Timestamps, missing tokens,
unrelated columns and row count are preserved. Legacy conversions use the
fine-earth basis: method 1 multiplies by water density, represented thickness
and ``soil_not_rocks``; method 2 uses dry bulk density converted from
``g cm-3`` to ``kg m-3``. These factors are never applied again at runtime.

Missing observed rows, missing field capacity, mismatched layers, incompatible
shared grids, mixed old/new names and ambiguous source units are refused
before output is written. An entirely missing modelled ``xsmd`` placeholder
can be renamed unattended. Populated method-0 values need confirmed units
and bounds, or ``--drop-legacy`` to record an explicit archival drop; the
original forcing remains the archive. Already canonical pairs need no layer
confirmation and retain their content on repeated conversion.

Canonical ``sm`` is retained above field capacity and below the implied
wilting reference, with warnings giving the count, first timestamp and
maximum excess. The derived deficit is field-capacity content minus ``sm``,
clamped between zero and available water capacity. Migrated observed runs
may therefore differ from legacy sensor-capacity runs. Modelled soil-moisture
calculations are unchanged.

See Also
--------

- :ref:`yaml_config_reference` - YAML configuration documentation
- :ref:`schema_versioning` - Schema versioning details
- :ref:`validation` - Configuration validation guide
