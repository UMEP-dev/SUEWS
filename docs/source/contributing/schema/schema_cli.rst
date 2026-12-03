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

Run ``suews schema <subcommand> --help`` or see :ref:`api_command_line` for the
complete, generated synopsis, subcommand options, and defaults:

- ``suews schema info``: display the current and historical schema versions known
  to this SuPy installation (combine with group option ``--quiet`` to print only
  the current version).
- ``suews schema version FILES``: check or restamp ``schema_version`` labels
  without modifying other fields (use ``migrate`` to upgrade file content).
- ``suews schema migrate FILES``: apply all registered migration handlers in one
  call to upgrade configurations between schema versions (use an ``--output-dir``
  different from the input directory, or existing input files are overwritten;
  see :ref:`schema_dev12_water_routing` for a worked migration example and
  :doc:`/api/python-cli-equivalents/schema` for Python equivalents).
- ``suews schema export``: export the JSON or YAML Schema (``--version``
  relabels the current model schema rather than reconstructing an older schema;
  validate older files by migrating them first).
- ``suews schema convert-soil``: alias for coordinated observed-soil conversion
  (see :ref:`units_migration_observed_soil`).

Called without a subcommand, ``suews schema`` prints a summary of the current
JSON Schema; ``suews schema --format json`` wraps the full schema in the
standard JSON envelope (see :doc:`/contributing/json-output-integration`).
Group-level options such as ``--verbose``/``-v`` and ``--quiet``/``-q`` go
before the subcommand name (for example ``suews schema --quiet info``).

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

Coordinated Soil-Observation Conversion
---------------------------------------

Legacy observed soil-moisture forcing (``xsmd``) must be converted
together with its YAML configuration rather than by schema migration alone.
``suews schema convert-soil`` exposes the same coordinated conversion workflow
as ``suews convert --forcing``; see :ref:`units_migration_observed_soil` for
the full procedure and :ref:`api_command_line` for the generated option list.

See Also
--------

- :ref:`yaml_config_reference` - YAML configuration documentation
- :ref:`schema_versioning` - Schema versioning details
- :ref:`validation` - Configuration validation guide
