:doc-source: hand-written

Running SUEWS Simulations
-------------------------

Executing SUEWS simulations from the command line or Python.

.. note::
   SUEWS now uses YAML configuration files. The legacy namelist format (RunControl.nml)
   is deprecated.

   To convert existing namelist files to YAML, see
   :doc:`/api/python-cli-equivalents/conversion`.

CLI Command
~~~~~~~~~~~

.. code-block:: bash

    # Run with config.yml in the current directory (falls back to RunControl.nml)
    suews run

    # Run with a YAML configuration at a specific path
    suews run path/to/config.yml

    # Run with a legacy namelist (deprecated)
    suews run path/to/RunControl.nml

.. note::
   With no argument, ``suews run`` looks for ``config.yml`` in the current
   directory first and only then for ``RunControl.nml``. The ``-p`` option is
   deprecated; pass the configuration file as a positional argument instead.
   For the full option list, run ``suews run --help`` or see the generated
   :ref:`api_command_line` reference.

Python API
~~~~~~~~~~

Run SUEWS simulations using YAML configuration files with the
:class:`~supy.SUEWSSimulation` class. The examples below use ``config.yml``;
``suews init`` writes a runnable starter configuration and its forcing file
(see :doc:`/workflow`).

Basic Simulation
~~~~~~~~~~~~~~~~

.. code-block:: python

    from supy import SUEWSSimulation

    # Create simulation from YAML configuration
    sim = SUEWSSimulation("config.yml")

    # Run simulation
    sim.run()

    # Save results (output files, checkpoint and provenance sidecar)
    sim.save("./output")

    print("Simulation completed successfully!")

Accessing Results
~~~~~~~~~~~~~~~~~

:meth:`~supy.SUEWSSimulation.run` returns a ``SUEWSOutput`` object. Its
DataFrames have MultiIndex columns (``group``, ``var``), so select an output
group before a variable:

.. code-block:: python

    from supy import SUEWSSimulation

    # Run simulation
    sim = SUEWSSimulation("config.yml")
    output = sim.run()

    # Main output group as a DataFrame (rows indexed by grid and datetime)
    df_suews = output.SUEWS

    # Full output: MultiIndex columns (group, var)
    df_output = output.df

    # Access configuration and forcing data
    config = sim.config
    df_forcing = sim.forcing.df

    # Perform custom analysis
    print(f"Mean QH: {df_suews['QH'].mean():.2f} W m-2")
    print(f"Max QE: {df_suews['QE'].max():.2f} W m-2")

See :doc:`/outputs/variables/index` for the output variables in each group.

Updating Configuration
~~~~~~~~~~~~~~~~~~~~~~

.. code-block:: python

    from supy import SUEWSSimulation

    # Load base configuration
    sim = SUEWSSimulation("config.yml")

    # Update specific parameters (nested like the YAML file)
    sim.update_config({
        "model": {
            "control": {
                "tstep": 300  # model time step in seconds
            }
        }
    })

    # Reset and run with new configuration
    sim.reset()
    sim.run()
    sim.save("./output_modified")

Custom Forcing Data
~~~~~~~~~~~~~~~~~~~

:meth:`~supy.SUEWSSimulation.update_forcing` accepts a forcing file path, a
list of paths or a DataFrame laid out as in :doc:`/data-structures/df_forcing`.
Here the forcing loaded from the configuration is written to a CSV file and
read back as a DataFrame:

.. code-block:: python

    from supy import SUEWSSimulation
    import pandas as pd

    # Create simulation
    sim = SUEWSSimulation("config.yml")

    # Write the configured forcing as a CSV file (stands in for your own data)
    sim.forcing.df.to_csv("custom_forcing.csv")

    # Load custom forcing data: a DatetimeIndex and the forcing columns
    df_forcing = pd.read_csv("custom_forcing.csv", index_col=0, parse_dates=True)

    # Update forcing
    sim.update_forcing(df_forcing)

    # Run with custom forcing
    sim.run()
    sim.save("./output_custom_forcing")
