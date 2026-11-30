:doc-source: hand-written

Configuration Schema Management
-------------------------------

Managing SUEWS configuration schemas programmatically.

CLI Commands
~~~~~~~~~~~~

.. code-block:: bash

    suews schema export -o schema.json
    suews validate config.yml
    suews schema migrate old_config.yml

``suews schema migrate`` writes the migrated copy as ``old_config.migrated.yml``
beside the input, or as ``old_config.yml`` inside ``--output-dir`` (use a
directory other than the input's, or the input is overwritten). A file already
at the current schema version with nothing to change is skipped. For the
full option lists, run ``suews schema --help`` or see the generated
:ref:`api_command_line` reference; the schema commands are described in
:doc:`/contributing/schema/schema_cli`.

Python Equivalent (Schema Export)
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. code-block:: python

    import json
    from pathlib import Path

    from supy.data_model.configuration.publisher import generate_json_schema, save_schema

    # Generate the current schema as a dict
    schema = generate_json_schema()

    # Save as JSON
    with open("schema.json", "w", encoding="utf-8") as f:
        json.dump(schema, f, indent=2)

    # Or let save_schema generate and write it in one step
    save_schema(Path("suews_schema.json"))

    print("Schema exported successfully!")

Python Equivalent (Schema Validation)
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Validate a configuration through the data model with
:func:`supy.validate_config`, the validator behind ``suews validate`` (see
:doc:`/api/python-cli-equivalents/validation`). Loading it with
``SUEWSConfig.from_yaml`` alone checks only the data model:

.. code-block:: python

    import supy
    from supy.data_model import SUEWSConfig

    # Data-model check only: raises an exception if the file does not load
    config = SUEWSConfig.from_yaml("config.yml")

    # Full validation report, in memory
    report = supy.validate_config("config.yml")
    if report.is_valid:
        print("Configuration is valid!")
    else:
        for error in report.errors:
            print(f"[{error.code}] {error.yaml_path}: {error.message}")

Python Equivalent (Schema Migration)
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. code-block:: python

    import yaml
    from supy.data_model.configuration.migration import SchemaMigrator
    from supy.data_model.configuration.version import CURRENT_SCHEMA_VERSION

    # Load old configuration
    with open("old_config.yml", "r", encoding="utf-8") as f:
        old_config = yaml.safe_load(f)

    migrator = SchemaMigrator()

    # Detect the schema version recorded in the file
    current_version = migrator.auto_detect_version(old_config)
    print(f"Detected version: {current_version}")

    # Migrate to the current schema version
    migrated_config = migrator.migrate(
        old_config,
        from_version=current_version,
        to_version=CURRENT_SCHEMA_VERSION
    )

    # Save migrated configuration
    with open("migrated_config.yml", "w", encoding="utf-8") as f:
        yaml.dump(migrated_config, f, default_flow_style=False, sort_keys=False)

    print(f"Migration completed: {current_version} -> {CURRENT_SCHEMA_VERSION}")

Batch Operations
~~~~~~~~~~~~~~~~

.. code-block:: python

    from pathlib import Path

    import supy

    # Process multiple configuration files
    config_dir = Path("configurations")

    results = []
    for config_file in sorted(config_dir.glob("*.yml")):
        report = supy.validate_config(config_file)
        results.append({
            "file": config_file.name,
            "valid": report.is_valid,
            "error_count": len(report.errors)
        })

    # Summary report
    valid_count = sum(1 for r in results if r["valid"])
    total_count = len(results)

    print(f"Validation Summary: {valid_count}/{total_count} files valid")

    for result in results:
        status = "[OK]" if result["valid"] else "[X]"
        print(f"  {status} {result['file']}")
