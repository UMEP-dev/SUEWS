:doc-source: hand-written

.. _io_data_structures:

Key IO Data Structures
======================

Introduction
------------

The Python API uses pandas DataFrame structures for analysis data and a typed
checkpoint object for restart workflows:

.. code-block:: python

   from supy import SUEWSSimulation

   # Load sample data and run simulation
   sim = SUEWSSimulation.from_sample_data()
   output = sim.run()

   # Access the data structures
   df_state_init = sim.state_init        # Input: initial states
   df_forcing = sim.forcing.df           # Input: forcing data
   df_output = output.df                 # Output: simulation results
   df_state_final = output.state_final   # Legacy compatibility state view
   checkpoint = output.checkpoint        # Preferred restart artefact

**Input DataFrames:**

- ``df_state_init`` (:attr:`~supy.SUEWSSimulation.state_init`): Model initial states and configuration parameters
- ``df_forcing`` (``sim.forcing.df``): Meteorological forcing data time series

**Output and restart objects:**

- ``df_output`` (``output.df``): Model output results for scientific analysis
- ``df_state_final`` (``output.state_final``, also :attr:`~supy.SUEWSSimulation.state_final`): Legacy compatibility view (repeats the initial states; see below)
- ``SUEWSCheckpoint`` (``output.checkpoint``): Typed runtime state for continuation runs

The deprecated ``sim.results`` property returns the same data as
``output.df``, handed out the same way: each access gives a new frame object
that equals ``output.df`` but is not the same object (``sim.results is
output.df`` is ``False``, as is ``output.df is output.df``), and writing to it
never changes the stored output. With pandas 2 and copy-on-write off (the
pandas 2 default), the frame is a read-only view, so a partial in-place write
such as ``results.iloc[0, 0] = x`` raises ``ValueError``; call ``.copy()`` on
it first for a frame you can write to. ``sim.results`` will be removed in a
future release; use ``output.df`` instead.


Input
-----

.. _df_state_init:

``df_state_init``: model initial states
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``df_state_init`` is organised with **grids** in rows and **state variables** in columns.

.. code-block:: python

   >>> df_state_init.head()
   var     ah_min       ah_slope_cooling       ...     z z0m_in zdm_in
   ind_dim   (0,)  (1,)             (0,) (1,)  ...     0      0      0
   grid                                        ...
   1         15.0  15.0              2.7  2.7  ...  40.0    1.9   14.2

For YAML parameter definitions, see :doc:`/inputs/yaml/config-reference/index`; for the internal ``(var, ind_dim)`` DataFrame structure and runtime introspection helpers, see `df_state reference <https://github.com/UMEP-dev/SUEWS/blob/master/dev-ref/df_state.rst>`_ in ``dev-ref/``.

**Dimensionality encoding:**

Properties are stored as *flattened values* to fit into the tabular DataFrame format, though they may
actually be of higher dimension. The ``ind_dim`` level in columns uses string keys indicating variable dimensionality:

- ``'0'`` for scalars
- ``'(0,)'``, ``'(0, 0, 0)'``, etc. for 1D or higher-dimensional array indices

The sample values shown here come from
:meth:`~supy.SUEWSSimulation.from_sample_data` and change with the sample
configuration.

For example, ``ohm_coef`` has dimension ``(8, 4, 3)`` in ``df_state_init``
(8 surface/snow types, 4 season/wetness states, and 3 OHM coefficients; see
:input:option:`ohm_coef` for the YAML parameter definition). The flattened
representation:

.. code-block:: python

   >>> df_state_init.loc[:, "ohm_coef"]
   ind_dim  (0, 0, 0)  (0, 0, 1)  (0, 0, 2)  ...  (7, 3, 1)  (7, 3, 2)
   grid                                      ...
   1            0.722        0.3     -36.14  ...        0.6      -30.0

   [1 rows x 96 columns]

Users should follow the dimensionality requirements when preparing or modifying ``df_state_init``.


.. _df_forcing:

``df_forcing``: forcing data
~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``df_forcing`` is organised with **temporal records** in rows and **forcing variables** in columns.

.. code-block:: python

   >>> df_forcing.head()
                          iy  id  it  imin  ...  kdiff   kdir   wdir  isec
   2012-01-01 00:05:00  2012   1   0     5  ... -999.0 -999.0 -999.0     0
   2012-01-01 00:10:00  2012   1   0    10  ... -999.0 -999.0 -999.0     0
   ...

The details of all forcing variables can be found in :doc:`/data-structures/df_forcing`.

Use ``-999`` for missing values only in columns that are optional or that the
selected physics methods do not read. Fill gaps in every other column before the
run. When SUEWS resamples a coarser forcing file, it fills remaining gaps from
neighbouring values without an error; a run stops with ``ValueError`` only when
``-999`` is still present in a column it needs.

.. note::

   The index of ``df_forcing`` **must be** a ``DatetimeIndex``. The model
   time step is set by ``model.control.tstep`` in the configuration (in
   seconds); coarser forcing data loaded through
   :meth:`~supy.SUEWSSimulation.update_forcing` or from the configuration are
   resampled to that time step. Finer forcing is not averaged to it, and
   :meth:`~supy.SUEWSSimulation.run` then raises ``ForcingCadenceError``. The
   hourly sample forcing is therefore held at the sample configuration's 300 s
   time step:

   .. code-block:: python

      >>> df_forcing.index.freq
      <300 * Seconds>


Output
------

.. _df_output:

``df_output``: model output results
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``df_output`` is organised with **temporal records of grids** in rows (MultiIndex: grid, datetime)
and **output variables by group** in columns (MultiIndex levels: ``group`` and ``var``).

.. code-block:: python

   >>> df_output.head()
   group                    SUEWS                                    ...
   var                      Kdown       Kup       Ldown         Lup  ...
   grid datetime                                                     ...
   1    2012-01-01 00:05:00  0.16  0.017664  344.268283  371.776659  ...
        2012-01-01 00:10:00  0.16  0.017664  344.268283  371.776659  ...
   ...

The details of all output variables can be found in :doc:`/outputs/variables/index`.

``df_output`` holds one row per model time step. The ``datetime`` index level
carries no ``freq`` attribute, so infer the step from the timestamps:

.. code-block:: python

   >>> import pandas as pd
   >>> pd.infer_freq(df_output.xs(1, level="grid").index)
   '5min'

Files written by :meth:`~supy.SUEWSSimulation.save` are resampled to the
output frequency set in ``model.control.output``.


.. _df_state_final:

``df_state_final``: legacy state view
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``df_state_final`` has the same structure as ``df_state_init``: one row per
grid, indexed by ``grid``, plus one extra column, ``version``, recording the
SuPy version that wrote it. It is kept only as a compatibility view: it
repeats the initial states passed to the run and does not contain the model
state reached at the end of the run. That end-of-run state is carried by the
``SUEWSCheckpoint`` (``output.checkpoint``) described below.

.. code-block:: python

   >>> df_state_final.head()
   var     ah_min       ah_slope_cooling       ...     z z0m_in zdm_in           version
   ind_dim   (0,)  (1,)             (0,) (1,)  ...     0      0      0                 0
   grid                                        ...
   1         15.0  15.0              2.7  2.7  ...  40.0    1.9   14.2  2026.11.29.dev14

This structure is retained for compatibility with code written for the
DataFrame interface.

The structure and variable names in ``df_state_final`` match ``df_state_init`` (see :doc:`/inputs/yaml/config-reference/index` for parameter definitions and `df_state notes <https://github.com/UMEP-dev/SUEWS/blob/master/dev-ref/df_state.rst>`_ in ``dev-ref/`` for internal DataFrame structure details).

For new object-oriented continuation workflows, use ``SUEWSCheckpoint`` rather
than ``df_state_final`` as the restart artefact.


.. _suews_checkpoint:

``SUEWSCheckpoint``: typed restart state
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``SUEWSCheckpoint`` carries typed backend runtime state, elapsed model-time
metadata, and schema versions keyed by grid ID. It is the preferred restart
artefact for new object-oriented workflows.

The checkpoint does not contain the full YAML configuration or forcing data. To
continue a run, load the same YAML configuration, attach the next forcing
period, and run from ``SUEWSSimulation.from_checkpoint(...)``. This does not load
the forcing file named in the configuration, so a run needs
``update_forcing(...)`` first.

With ``model.physics.storage_heat: ehc`` and
``model.physics.ehc_surface_coupling: explicit``, keep the boundary temperatures
(``tin``) under ``initial_states`` unchanged when resuming the same simulation.
For paving at the first site, SUEWS starts the next time step with the surface
and layer temperatures from the checkpoint in place of the configured
``sites[0].initial_states.paved.tsfc`` and
``sites[0].initial_states.paved.temperature``. It still uses
``sites[0].initial_states.paved.tin`` from the configuration as the lower
boundary temperature beneath the paving.

State-only checkpoint schema version 1 lacks the elapsed timer metadata required for
correct continuation, schema version 2 used the legacy ``[D 00:00, D 23:55]``
``DailyState`` accumulation window, schema version 3 carried timer fields that
DyOHM no longer uses, and schema version 4 carried state of the retired AnOHM
storage-heat scheme. SUEWS refuses all four: rerun the preceding segment to save
a checkpoint with the current schema version 5. Chunked and restarted outputs
are expected to match uninterrupted outputs within relative and absolute
tolerances of ``1e-12``. This needs the same forcing at every model time step.
A forcing file coarser than the model time step is interpolated, so a file that
starts at the segment boundary gives slightly different values within its first
interval. To avoid that, attach one file that covers both periods and select the
second with ``start_date`` and ``end_date``.

.. code-block:: python

   from supy import SUEWSCheckpoint, SUEWSSimulation

   # Written earlier with output.checkpoint.to_file("checkpoint.json")
   # (sim.save() also writes <site>_SUEWS_checkpoint.json to the output directory)
   checkpoint = SUEWSCheckpoint.from_file("checkpoint.json")

   sim_next = SUEWSSimulation.from_checkpoint(
       "config.yml",
       checkpoint,
   )
   # Template: your forcing for the period that follows the checkpoint, with
   # matching date bounds (the configuration still holds the first period's dates)
   sim_next.update_forcing("forcing_next_period.txt")
   output_next = sim_next.run(start_date="2013-01-01", end_date="2013-12-31")

Use ``checkpoint.to_file(path)`` to write the checkpoint explicitly, or
``sim.save(path)`` to save it alongside the configured output files. Checkpoints
are keyed by grid ID, so checkpoint/configuration grid mismatches are rejected
by the runtime.

.. autoclass:: supy.SUEWSCheckpoint
   :members: from_file, to_file
   :undoc-members:


Related Documentation
---------------------

- :doc:`/inputs/yaml/config-reference/index` - Generated YAML parameter reference
- `df_state internal layout <https://github.com/UMEP-dev/SUEWS/blob/master/dev-ref/df_state.rst>`_ - Internal ``df_state`` layout and introspection notes in ``dev-ref/``
- :doc:`/data-structures/df_forcing` - Forcing variable reference
- :doc:`/outputs/variables/index` - Output variable reference
- :ref:`suews_checkpoint` - Typed checkpoint restart artefact
- :doc:`/auto_examples/tutorial_01_quick_start` - Interactive tutorial with DataFrame examples
