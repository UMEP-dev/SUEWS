:doc-source: hand-written

.. _api_simulation:

`SUEWSSimulation` Class
=======================

.. currentmodule:: supy

The :class:`SUEWSSimulation` class provides a simplified object-oriented interface for running SUEWS simulations.

Key Features
------------

- **YAML Configuration**: Load configurations from YAML files
- **Configuration Updates**: Update configuration with dictionaries or YAML files
- **Forcing Management**: Load single files, lists of files, or DataFrames
- **Checkpoint Restarts**: Continue YAML-based runs from typed checkpoint JSON
- **Simple API**: Clean interface focused on essential functionality
- **Format Support**: Save results in txt or parquet formats via OutputControl (``model.control.output``)

For usage examples and tutorials, see :doc:`/auto_examples/index`.

Class Reference
---------------

.. currentmodule:: supy


.. _sim_core_properties:

Core Properties
~~~~~~~~~~~~~~~

Access simulation configuration, forcing data, results, and status checks.
``results`` is deprecated: use the ``SUEWSOutput`` returned by ``run()`` (also
available as ``output``) and its ``df`` attribute instead.

.. autosummary::
    :nosignatures:

    ~SUEWSSimulation.config
    ~SUEWSSimulation.forcing
    ~SUEWSSimulation.output
    ~SUEWSSimulation.results
    ~SUEWSSimulation.is_ready
    ~SUEWSSimulation.is_complete

.. _sim_advanced_properties:

Advanced Properties
~~~~~~~~~~~~~~~~~~~

For spin-up runs, state continuation, and deep model inspection.

.. autosummary::
    :nosignatures:

    ~SUEWSSimulation.state_init
    ~SUEWSSimulation.state_final
    ~SUEWSSimulation.checkpoint
    ~SUEWSSimulation.state_checkpoint
    ~SUEWSSimulation.kernel_warnings

.. _sim_setup_methods:

Setup Methods
~~~~~~~~~~~~~

Configure simulations, load forcing data, and initialise from various sources.

.. autosummary::
    :nosignatures:

    ~SUEWSSimulation.update_config
    ~SUEWSSimulation.update_forcing
    ~SUEWSSimulation.from_sample_data
    ~SUEWSSimulation.from_checkpoint
    ~SUEWSSimulation.from_output
    ~SUEWSSimulation.continue_from
    ~SUEWSSimulation.from_state

.. _sim_execution_methods:

Execution Methods
~~~~~~~~~~~~~~~~~

Check readiness, run simulations, and reset state for re-execution with
different parameters.

.. autosummary::
    :nosignatures:

    ~SUEWSSimulation.check_readiness
    ~SUEWSSimulation.run
    ~SUEWSSimulation.reset

.. _sim_output_methods:

Output Methods
~~~~~~~~~~~~~~

Save results to files and extract specific variables from output groups.

.. autosummary::
    :nosignatures:

    ~SUEWSSimulation.save
    ~SUEWSSimulation.get_variable

Run Output
~~~~~~~~~~

``run()`` returns a :class:`SUEWSOutput` object. Use its ``checkpoint`` property
as the restart artefact for continuation runs; ``state_final`` is retained as a
legacy/developer DataFrame view.

.. autosummary::
    :nosignatures:

    ~SUEWSOutput.checkpoint
    ~SUEWSOutput.state_checkpoint
    ~SUEWSOutput.state_final
    ~SUEWSOutput.kernel_warnings


Full Class Reference
~~~~~~~~~~~~~~~~~~~~

.. autoclass:: SUEWSSimulation
    :members:
    :member-order: groupwise
    :show-inheritance:
    :exclude-members: __weakref__, __dict__


Quick Example
-------------

Replace ``config.yml``, ``forcing_data.txt`` and ``forcing_next_period.txt``
with your configuration and forcing files; ``suews init`` writes a runnable
starter configuration and forcing file (see :doc:`/workflow`).

.. code-block:: python

    from supy import SUEWSSimulation

    # Create and run simulation (forcing comes from the configuration's
    # model.control.forcing.file unless you attach another file)
    sim = SUEWSSimulation('config.yml')
    sim.update_forcing('forcing_data.txt')

    # Optional: check the configuration, forcing and run period first
    print(sim.check_readiness().verdict)  # "run_ready" when it can run

    output = sim.run()

    # Access results - use get_variable() for safe extraction
    qh = sim.get_variable('QH')              # Sensible heat flux
    qe = sim.get_variable('QE')              # Latent heat flux

    # For variables in multiple groups, specify which one
    albedo = sim.get_variable('AlbSnow', group='SUEWS')

    # Save results; this also writes <site>_SUEWS_checkpoint.json
    sim.save('output_dir/')

    # Continue from the typed checkpoint and the next forcing period
    output.checkpoint.to_file('output_dir/checkpoint.json')
    sim_next = SUEWSSimulation.from_checkpoint(
        'config.yml',
        'output_dir/checkpoint.json',
    )
    # Pass the next period's dates: the configuration still holds the first period's
    sim_next.update_forcing('forcing_next_period.txt')
    output_next = sim_next.run(start_date='2013-01-01', end_date='2013-12-31')

    # Update configuration and re-run
    sim.update_config({'model': {'control': {'tstep': 600}}})
    sim.update_forcing('forcing_data.txt')  # Reload the original forcing data
    sim.reset()
    sim.run()

When you reuse a simulation, :meth:`~supy.SUEWSSimulation.check_readiness`
checks the forcing already loaded in memory. If
:meth:`~supy.SUEWSSimulation.update_config` warns that it could not load
the forcing from the new YAML file, the simulation can still run with
the previous forcing. Setting ``forcing.file`` to ``null`` also leaves it in
place. Check :attr:`~supy.SUEWSSimulation.forcing` and call
:meth:`~supy.SUEWSSimulation.update_forcing` to replace the data before
running. With a partial dictionary update, changing the filename alone
does not reload the data. If you supply ``units`` and leave automatic
loading enabled, the simulation tries to load the file even for a
partial update and raises an exception if the load fails.

A timestep update retains the prepared forcing. Reload the original file or
in-memory data with :meth:`~supy.SUEWSSimulation.update_forcing` before running
again. :meth:`~supy.SUEWSSimulation.reset` resets model state, but does not
resample forcing. :meth:`~supy.SUEWSSimulation.check_readiness` reports a known
conflict between the prepared forcing interval and ``model.control.tstep``
as ``A.FORCING.TIMESTEP`` before checking period coverage.
:meth:`~supy.SUEWSSimulation.run` rejects it before stepping, including short
and resumed runs and when optional forcing validation is disabled.

Coarser original forcing is resampled during loading; finer forcing is not
downsampled. If the original input is finer than the target timestep,
reloading alone cannot resolve the conflict. Choose a matching model timestep
or explicitly aggregate the original data using appropriate rules for each
variable before loading it. For example, accumulated rain needs a sum over
the target interval. No automatic aggregation is performed when loading or
running.

.. note::

   Some variables appear in multiple output groups (e.g., ``AlbSnow`` in both ``SUEWS`` and ``DailyState``).
   Use the ``get_variable()`` method with the ``group`` parameter to disambiguate. See the tutorial for details.

Related Documentation
---------------------

- :doc:`/auto_examples/index` - Executable Python tutorials and examples
- :doc:`/inputs/yaml/index` - YAML configuration guide
- :ref:`suews_checkpoint` - Typed checkpoint restart artefact
- :doc:`/data-structures/df_forcing` - Forcing data format
- :doc:`/outputs/variables/index` - Output variable reference

Site identifiers
----------------

``sites[].gridiv`` identifies a site in source configuration, output dataframe
indexes, diagnostics and checkpoint keys.
Omitting it in source configuration still means ``1``.
Identifiers must be distinct after source validation: for example, ``37`` and
``"37"`` describe the same public key, so they cannot identify two sites.

The Python simulation interface preserves integer labels outside the signed
32-bit range.
Only its private execution copies use compact native identifiers: existing
signed 32-bit labels (including zero and negative values) retain their values,
and exceptional labels receive unused positive integers in sorted public-ID
order.
If the positive range is exhausted, allocation continues through zero and
negative integers.
The same site set reconstructs the same allocation in any order, including
when resuming a saved checkpoint with a reordered configuration.
Independent simulations may reuse native identifiers.
No mapping needs to be added to a checkpoint, and source YAML is not rewritten.

The developer-facing native string and ``suews-engine run`` interfaces read
resolved input directly and do not perform this Python allocation.
Their single-site reader consumes the first site; a native batch is a list of
independent single-site payloads.
Use the Python simulation interface for public labels outside the native
signed 32-bit range.

.. _procedural_api_migration:

Migrating from the Procedural API
---------------------------------

The procedural simulation interface has been retired. Use
:class:`~supy.SUEWSSimulation` for configuration, forcing, execution, and
saving, and :class:`~supy.SUEWSOutput` for output manipulation.

======================= =====================================================
Removed name            Replacement
======================= =====================================================
``init_supy``           ``SUEWSSimulation(config).state_init``
``load_sample_data``    ``SUEWSSimulation.from_sample_data()``
``load_SampleData``     ``SUEWSSimulation.from_sample_data()``
``load_config_from_df`` ``SUEWSConfig.from_df_state(df_state)``
``init_config``         ``SUEWSConfig()`` or ``SUEWSConfig.from_df_state(df_state)``
``run_supy``            ``SUEWSSimulation.run()``
``run_supy_sample``     ``SUEWSSimulation.from_sample_data().run()``
``save_supy``           ``SUEWSSimulation.save()`` or ``SUEWSOutput.save()``
``resample_output``     ``SUEWSOutput.resample()``
======================= =====================================================

``load_forcing_grid`` is retained only for the UMEP processor's YAML,
single-grid integration. New code should construct a
:class:`~supy.SUEWSSimulation` and access its
:attr:`~supy.SUEWSSimulation.forcing` property.

