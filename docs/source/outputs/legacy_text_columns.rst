:doc-source: hand-written

.. _legacy_text_columns:

Legacy Text Column Reference
============================

.. deprecated:: 2025.10.15

   This page is deprecated and retained for reference only.

   **Please use the new documentation:**

   - :doc:`index` - Main output documentation
   - :doc:`variables/index` - Auto-generated variable reference (1,100+ variables)
   - :doc:`text_format` - Text format details
   - :doc:`parquet_format` - Parquet format details

   The CSV tables below show the legacy text file column mappings and may be useful
   for users working with older output files or migrating existing workflows.

----

Runtime diagnostic information
------------------------------

Legacy versions wrote ``problems.txt``, ``warnings.txt``, and
``SS_FileChoices.txt``; current versions emit diagnostics to stdout/stderr
and through the SuPy Python logger. See :doc:`legacy_diagnostics` for the
legacy file formats and :ref:`troubleshooting` for current logging guidance.

Model output files
------------------

df_state_SSss.csv
^^^^^^^^^^^^^^^^^

Legacy runs write ``df_state_SSss.csv`` containing model configuration and
initial/final states alongside metadata. Parameters in this file reflect the
legacy layout; for current OOP runs, prefer typed checkpoints and see
:doc:`/api/io-data-structures` (``df_state_final`` and ``SUEWSCheckpoint``).

Output formats and timestamps are documented in :doc:`index`, :doc:`text_format`,
:doc:`parquet_format`, and :ref:`output_temporal_information`.


Text Format Output Files
~~~~~~~~~~~~~~~~~~~~~~~~

The CSV tables below preserve the historical column layouts produced by legacy
text output.

SSss_YYYY_SUEWS_TT.txt
^^^^^^^^^^^^^^^^^^^^^^

Main legacy output file at resolution ``TT`` min (``ResolutionFilesOut``),
with columns selected by ``WriteOutOption`` in ``RunControl.nml``. See
:doc:`variables/index` for current ``SUEWS`` output variables and
:ref:`output-suews` in :doc:`text_format` for notes on ``Ts``, ``Tsurf``, and
``Ts_[Surface]``.

.. csv-table::
  :file: legacy_csv/SSss_YYYY_SUEWS_TT.csv
  :header-rows: 1
  :widths: auto


SSss_DailyState.txt
^^^^^^^^^^^^^^^^^^^

Contains information about the state of the surface and soil and
vegetation parameters at a time resolution of one day. One file is
written for each grid so it may contain multiple years.

.. csv-table::
  :file: legacy_csv/SSss_DailyState.csv
  :header-rows: 1
  :widths: auto



InitialConditionsSSss_YYYY.nml
^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

At the end of the model run (or the end of each year in the model run) a new InitialConditions file is written out (to the input folder) for each grid, see `Initial_Conditions`

SSss_YYYY_snow_TT.txt
^^^^^^^^^^^^^^^^^^^^^

SUEWS produces a separate output file for snow (when :option:`SnowUse` = 1 in `RunControl.nml`) with details for each surface type.

File format of SSss_YYYY_snow_TT.txt

.. csv-table::
  :file: legacy_csv/SSss_YYYY_snow_TT.csv
  :header-rows: 1
  :widths: auto

SSss_YYYY_RSL_TT.txt
^^^^^^^^^^^^^^^^^^^^

SUEWS produces a separate output file for wind, temperature and humidity profiles in the roughness sublayer at 30 levels (see :ref:`rsl_mod` level details).

File format of SSss_YYYY_RSL_TT.txt:

.. csv-table::
  :file: legacy_csv/SSss_YYYY_RSL_TT.csv
  :header-rows: 1
  :widths: auto

SSss_YYYY_BL_TT.txt
^^^^^^^^^^^^^^^^^^^

Meteorological variables modelled by CBL portion of the model are output in to this file created for each day with time step (see :ref:`CBL input files`).

.. csv-table::
  :file: legacy_csv/SSss_YYYY_BL_TT.csv
  :header-rows: 1
  :widths: auto


.. TODO: #63 add BEERS output description based on SOLWEIG output
.. SOLWEIG is fully removed since 2019a

.. SOLWEIGpoiOut.txt
.. ~~~~~~~~~~~~~~~~~

.. Calculated variables from POI, point of interest (row, col) stated in
.. `SOLWEIGinput.nml`.

.. SOLWEIG model output file format: SOLWEIGpoiOUT.txt


.. .. csv-table::
..   :file: SOLWEIGpoiOut.csv
..   :header-rows: 1
..   :widths: auto



SSss_YYYY_ESTM_TT.txt
^^^^^^^^^^^^^^^^^^^^^

The ESTM scheme is currently disabled in SUEWS; selecting it is rejected at
validation. The table below is kept for readers of historical output only; see
:doc:`variables/estm` and :ref:`output-estm` in :doc:`text_format` for variable
definitions.

.. csv-table::
  :file: legacy_csv/SSss_YYYY_ESTM_TT.csv
  :header-rows: 1
  :widths: auto


SSss_YYYY_SPARTACUS_TT.txt
^^^^^^^^^^^^^^^^^^^^^^^^^^

If the SPARTACUS model option is run, the following output file is created.


SPARTACUS output file format

.. csv-table::
  :file: legacy_csv/SSss_YYYY_SPARTACUS_TT.csv
  :header-rows: 1
  :widths: auto
