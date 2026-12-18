:doc-source: hand-written

.. _getting_started:

Getting Started
===============

SUEWS (Surface Urban Energy and Water Balance Scheme) is a local-scale urban land surface model delivered through **SuPy**, its Python interface and command-line toolchain. This page gets you through a first simulation in five minutes and points you to the executable tutorials and reference guides for each stage of a study.

Quick Start: Run the Sample Site
--------------------------------

Install SuPy (see :doc:`/installation`), then run the packaged sample simulation in Python:

.. code-block:: python

   from supy import SUEWSSimulation

   # Load the packaged sample configuration and forcing data
   sim = SUEWSSimulation.from_sample_data()

   # Run the simulation and capture the typed SUEWSOutput object
   output = sim.run()

   print(f"Time steps: {len(output.df)}")
   print(f"Output groups: {output.groups}")

   # Inspect key energy-balance fluxes (MultiIndex columns: group, var)
   qn = sim.get_variable("QN", group="SUEWS")
   qh = sim.get_variable("QH", group="SUEWS")
   print(f"Mean QN: {qn.mean().iloc[0]:.1f} W m-2")
   print(f"Mean QH: {qh.mean().iloc[0]:.1f} W m-2")

You can also run SUEWS directly from the command line without writing Python:

.. code-block:: bash

   # Copy the packaged sample configuration and forcing file into my_site/
   suews init my_site

   # Validate the configuration and inspect report_sample_config.txt
   suews validate my_site/sample_config.yml

   # Run the validated configuration
   suews run my_site/updated_sample_config.yml

Guided Tutorials
----------------

Every workflow below is maintained as an executable Python script and downloadable Jupyter notebook under :doc:`/auto_examples/index`:

- **First run and basic plotting**: :doc:`/auto_examples/tutorial_01_quick_start`
- **Setting up your own site**: :doc:`/auto_examples/tutorial_02_setup_own_site`
- **Initial conditions and spin-up**: :doc:`/auto_examples/tutorial_03_initial_conditions`
- **Climate and urban-design impact studies**: :doc:`/auto_examples/tutorial_04_impact_studies`
- **Post-processing and results analysis**: :doc:`/auto_examples/tutorial_05_results_analysis`
- **External model coupling (checkpoints)**: :doc:`/auto_examples/tutorial_06_external_coupling`
- **Shapley attribution analysis**: :doc:`/auto_examples/tutorial_07_attribution`
- **Parallel multi-grid runs**: :doc:`/auto_examples/tutorial_08_parallel_multi_grid`
- **Working with units**: :doc:`/auto_examples/tutorial_09_working_with_units`

Configuring Your Own Site
-------------------------

When moving from the sample site to your own study area:

1. **Prepare surface parameters**: see :doc:`/inputs/surface-data-preparation` and the `SUEWS input database <https://github.com/UMEP-dev/SUEWS-database>`_.
2. **Prepare meteorological forcing**: see :doc:`/inputs/forcing-data`, :doc:`/inputs/timestamp-convention`, and :doc:`/data-structures/df_forcing`.
3. **Edit and validate YAML**: see :doc:`/inputs/yaml/index`, :doc:`/inputs/yaml/validation`, and the generated :doc:`/inputs/yaml/config-reference/index`.
4. **Configure outputs and restarts**: see :doc:`/outputs/index` and :ref:`suews_checkpoint` in :doc:`/api/io-data-structures`.

Migrating from Legacy Table Inputs
----------------------------------

If you have legacy ``RunControl.nml`` and table inputs, convert them to YAML with ``suews convert``:

.. code-block:: bash

   suews convert -i legacy_input_dir/RunControl.nml -o migrated_config.yml

See :doc:`/inputs/transition_guide` for full conversion options and YAML schema migration notes, and :ref:`procedural_api_migration` if you are updating scripts from the retired procedural SuPy functions.

Support and Essential Reading
-----------------------------

- **Community discussions and workshops**: `SUEWS Community <https://community.suews.io>`_
- **Bug reports and source code**: `UMEP-dev/SUEWS on GitHub <https://github.com/UMEP-dev/SUEWS>`_
- **Core model papers**:

.. bibliography:: assets/refs/refs-SUEWS.bib
   :filter: False
   :list: bullet

   J11
   J14
   W16

For further literature, see :ref:`Recent_publications` and :ref:`community_publications`.
