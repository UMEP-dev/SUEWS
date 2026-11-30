:doc-source: hand-written

Configuration Validation
------------------------

Validating YAML configuration files programmatically.

CLI Command
~~~~~~~~~~~

.. code-block:: bash

    # Full validation, including the forcing data; writes updated_config.yml,
    # report_config.txt and report_config.json beside config.yml
    suews validate config.yml

    # Read-only check: no files written, result on stdout; forcing checks are
    # off in a dry run unless you add --forcing on
    suews validate --dry-run config.yml
    suews validate --dry-run --forcing on config.yml

``suews validate`` exits with status 1 when the configuration cannot run. The
``-p``/``--pipeline`` phase selector is deprecated and prints a
``DEPRECATED:`` notice to stderr; omit it to run the unified validator. For
the full option list, run ``suews validate --help`` or see the generated
:ref:`api_command_line` reference. The validation workflow, report sections
and fix policy are described in :doc:`/inputs/yaml/validation`, and every
rule the validator applies is listed in the :ref:`validation_rulebook`.

Python Equivalent (In-Memory Validation)
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

:func:`supy.validate_config` runs the same unified validator as
``suews validate`` and returns a :class:`~supy.ValidationReport`. By default it
runs in memory, writes no files, and leaves the forcing data out
(``forcing="off"``), so its verdict is at most ``config_runnable``:

.. code-block:: python

    import supy

    # Validate a YAML file, a configuration dict, or a SUEWSConfig in memory
    report = supy.validate_config("config.yml")

    print(report.verdict)  # for example "config_runnable"
    if not report.is_valid:
        for error in report.errors:
            print(f"[{error.code}] {error.yaml_path}: {error.message}")
    else:
        print("Configuration is valid!")

    # Render the canonical text report
    print(report.to_text())

    # Also check the forcing data, run period and backend ("run_ready")
    report = supy.validate_config("config.yml", forcing="on")

    # Pass write_outputs=True (with a file path) to also write updated_config.yml,
    # report_config.txt and report_config.json beside config.yml
    report = supy.validate_config("config.yml", write_outputs=True)

Python Equivalent (Readiness of a Loaded Simulation)
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

For a configuration already loaded into a simulation,
:meth:`~supy.SUEWSSimulation.check_readiness` runs the same validator together
with the checks on the attached forcing, run period and restart state, without
running the model:

.. code-block:: python

    from supy import SUEWSSimulation

    sim = SUEWSSimulation("config.yml")
    report = sim.check_readiness()
    print(report.verdict)  # "run_ready" when the simulation can run
