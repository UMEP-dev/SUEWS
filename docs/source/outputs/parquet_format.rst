:doc-source: hand-written

.. _parquet_output_format:

Parquet Format Output
=====================

.. versionadded:: 2025.10.15
   See the `2025.10.15 release notes <https://suews.io/releases/#2025.10.15>`_ for details.

Parquet is a columnar storage format that keeps the full double (float64)
precision of the output and is read quickly by data analysis tools, which
makes it the better choice for long SUEWS (Surface Urban Energy and Water
Balance Scheme) runs whose output will be analysed.

.. note::

   Parquet output is only available when using YAML configuration files,
   not with the legacy namelist format.


Configuration
-------------

Write Parquet by streaming the output to disk during the run
(:ref:`output_stream_chunk`): set ``format: parquet`` together with
``stream_chunk`` (a number of days) in the output block before running the
simulation:

.. code-block:: yaml

   model:
     control:
       output:
         format: parquet
         freq: 3600
         stream_chunk: 30

``freq`` is in seconds and must divide one day when streaming. The allowed
values and defaults of every output field are listed in the generated
:ref:`OutputControl reference <outputcontrol>`.

.. warning::

   Non-streaming Parquet output is deprecated and emits a ``FutureWarning``
   stating that it will be removed in the next release. This covers
   ``format: parquet`` without ``stream_chunk`` and saving an in-memory run
   with ``save(format="parquet")``. Use streaming Parquet output instead.


.. _parquet_output_files:

Output Files
------------

A run with the configuration above writes, in the output directory:

- **{site}_SUEWS_output[_REFERENCE].parquet/** - A folder holding one Parquet
  file per chunk, named by calendar year and chunk within it
  (``part-2012-001.parquet``, ``part-2012-002.parquet``, ...). Only the groups
  listed in ``groups`` are kept (``SUEWS`` and ``DailyState`` by default;
  provisional groups also need ``include_provisional: true``). See
  :doc:`variables/index` for variable details.

- **{site}_SUEWS_metadata[_REFERENCE].parquet** - A one-row table recording
  the site, output frequency, the requested ``timestamp_reference``, the
  creation time and the SuPy version.

- **{site}_SUEWS_checkpoint.json** - Typed runtime state for restart runs.
  See :ref:`State Persistence <state-persistence>` for details.

- **provenance.json** - What the run was produced from; see
  :ref:`output_files`.

``{site}`` is the name of the first site in the configuration
(``sites[0].name``), made safe for use in a file name; all grids of a run share
these files. With the sample configuration (whose default ``model.control.output.dir``
is ``Output``), the output folder is ``Output/KCL_SUEWS_output.parquet/``.

The deprecated non-streaming path writes ``{site}_SUEWS_output.parquet`` as a
single file instead of a folder, holding every output group the model writes
regardless of ``groups``.

An explicit output timestamp reference adds ``_UTC``, ``_STANDARD``, or
``_DAYLIGHT`` to the output and metadata Parquet names (see
:ref:`output_saved_timestamp_reference`). The default ``follow`` policy
retains the unsuffixed names.


Reading Parquet Files
---------------------

.. code-block:: python

   import pandas as pd

   # Read the streamed output folder written by the sample configuration
   # (adjust the directory prefix to match model.control.output.dir)
   df_output = pd.read_parquet("Output/KCL_SUEWS_output.parquet").sort_index()

   # Columns are (group, var); the index is (grid, datetime)
   df_suews = df_output["SUEWS"]
   qh = df_output[("SUEWS", "QH")]

   # Select one grid, then filter by time
   df_grid = df_output.xs(1, level="grid")
   summer = df_grid.loc["2012-06":"2012-08"]

Rows of a streamed folder come chunk by chunk, so ``.sort_index()`` puts them
in grid and time order. For other languages (R, MATLAB, Julia), see the
`Apache Parquet documentation <https://parquet.apache.org/>`_.


Comparison with Text Format
---------------------------

+------------------+----------------------------+----------------------------+
| Feature          | Text Format                | Parquet Format             |
+==================+============================+============================+
| Precision        | Four decimal places        | Full float64               |
|                  | (water rates in exponent   |                            |
|                  | notation)                  |                            |
+------------------+----------------------------+----------------------------+
| Layout           | One file per grid, group   | One folder per run, one    |
|                  | and year                   | part file per chunk        |
+------------------+----------------------------+----------------------------+
| Human readable   | Yes                        | No                         |
+------------------+----------------------------+----------------------------+
| Spreadsheet      | Yes                        | Requires library           |
+------------------+----------------------------+----------------------------+
