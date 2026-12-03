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

.. note::

   ``problems.txt`` and ``warnings.txt`` are legacy outputs retained for reference.
   Current versions emit diagnostic messages to stdout/stderr (and SuPy captures these
   via the Python logger when running through Python).

.. _problems.txt:

Error messages: problems.txt
~~~~~~~~~~~~~~~~~~~~~~~~~~~~

In older versions, if there were problems running the program, serious error messages were written to problems.txt.

-  Serious problems will usually cause the program to stop after writing the error message. If this is the case, the last line of `problems.txt` will contain a non-zero number (the error code).
-  If the program runs successfully, problems.txt file ends with::

    Run completed.
    0

SUEWS has a large number of error messages included to try to capture
common errors to help the user determine what the problem is. If you
encounter an error that does not provide an error message please capture
the details so we can hopefully provide better error messages in future.

See `Troubleshooting` section for help solving
problems. If the file paths are not correct the program will return an
error when run (see :ref:`getting_started`).

.. _warnings.txt:

Warning messages: warnings.txt
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

-  If the program encounters a more minor issue it will not stop but a
   warning may be written to warnings.txt. It is advisable to check the
   warnings to ensure there is not a more serious problem.
-  The warnings.txt file can be large (over several GBs) given warning
   messages are written out during a large scale simulation, you can use
   :code:`tail`/:code:`head` to view the ending/starting part without opening
   the whole file on Unix-like systems (Linux/mac OS), which may slow
   down your system.
-  In legacy versions, to prevent warnings.txt from being written,
   :option:`SuppressWarnings` could be set to 1 in ``RunControl.nml``.
   In current versions, this option suppresses warning messages from being
   emitted to stdout/stderr.
-  Warning messages are usually written with a grid number, timestamp
   and error count. If the problem occurs in the initial stages (i.e.
   before grid numbers and timestamps are assigned, these are printed as
   00000).

.. _file_choices:

Summary of model parameters: SS_FileChoices.txt
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

For each run, the model parameters specified in the input files are written out to the file SS_FileChoices.txt.

Model output files
------------------

df_state_SSss.csv
^^^^^^^^^^^^^^^^^

SUEWS will automatically output a df_state_SSss.csv file. This file contains information on the model configuration,
initial and final states as well as some meta data related to the simulation such as the SUEWS version used
to run the model.

Note that the parameters and states included in this file may not match the current schema as are based on the legacy
configuration.

Output Format Options
~~~~~~~~~~~~~~~~~~~~~

SUEWS supports two output formats:

1. **Text format** (default): Traditional tab-delimited text files

   - One file per year and output group
   - Human-readable format
   - Compatible with spreadsheet software
   - Larger file sizes

2. **Parquet format**: Modern columnar storage format

   - All data in two files (output and state)
   - Typically 70-80% smaller file sizes (2-5x compression)
   - Much faster to read in Python/R/MATLAB
   - Requires specific libraries to read

The output format is configured in the YAML file. See :doc:`../inputs/yaml/index` for configuration details.

.. note::

   Temporal information in output files (i.e., ``iy``, ``id``, ``it`` and
   ``imin`` if existing) follows the configured forcing timestamp reference
   (see :ref:`met_forcing`): local standard time by default, or UTC when
   ``timestamp_reference: utc``. It indicates the ending timestamp of
   corresponding periods: e.g. for hourly data, ``2021-09-12 13:00`` indicates
   a record for the period between ``2021-09-12 12:00`` (inclusive) and
   ``2021-09-12 13:00`` (exclusive). DailyState boundaries follow the same
   forcing/main clock.


Text Format Output Files
~~~~~~~~~~~~~~~~~~~~~~~~

When using text format (default), SUEWS produces the following output files:

SSss_YYYY_SUEWS_TT.txt
^^^^^^^^^^^^^^^^^^^^^^

SUEWS produces the main output file (SSss_YYYY_SUEWS_tt.txt) with time resolution (TT min) set by :option:`ResolutionFilesOut` in `RunControl.nml`.

Before these main data files are written out, SUEWS provides a summary of the column names, units and variables included in the file Ss_YYYY_TT_OutputFormat.txt (one file per run).

The variables included in the main output file are determined according to :option:`WriteOutOption` set in :ref:`RunControl.nml`.

**Surface Temperature Variables:**

- **Ts**: Grid-scale surface temperature (degC). Without EHC it is the aerodynamic surface temperature diagnosed from the sensible heat flux, ``Tair + QH*RA_h/(rho*cp)``; with EHC it is the area-weighted solved surface temperature. It is not a radiometric (satellite-type) surface temperature.
- **Tsurf**: Deprecated internal surface temperature of the net radiation scheme, to be removed in a future release; use ``Ts`` instead. With the default NARP methods it is an empirical radiometric temperature computed from air temperature and incoming shortwave radiation for the outgoing longwave term, and does not respond to the turbulent or storage heat fluxes. From output contract ``3.0.0``, ``Tsurf`` is assigned to the extended output level and omitted from legacy ``output_level=2`` text files (it remains in levels ``0`` and ``1`` and in OOP DataFrame output; older historical files listed in the table below wrote it under ``WriteOutOption`` ``0,1,2``).
- **Ts_[Surface]**: Surface temperatures (°C) for specific surface types (e.g., Ts_Paved, Ts_Bldgs, Ts_Grass) available in both EHC and debug output groups

.. note::
   **Consistent Naming**: All surface temperature variables now use the ``Ts`` prefix consistently across all output groups. The same ``Ts_[Surface]`` variables appear in both EHC and debug output.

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

The ESTM scheme is temporarily disabled in SUEWS, pending a per-grid redesign; selecting it is rejected. This section describes the file the option produced, for readers of old output only.

.. note:: First time steps of storage output could give NaN values during the initial converging phase.

**ESTM Surface Temperature Variables**

The ESTM model calculates detailed surface temperatures for different urban facets:

**Temperature Layers (5 layers each):**
   - **Twall1-5**: Wall temperatures from outer-most (1) to inner-most (5) layer
   - **Troof1-5**: Roof temperatures from outer-most (1) to inner-most (5) layer  
   - **Tground1-5**: Ground temperatures from the uppermost (1) to the deepest (5) layer
   - **Tibld1-5**: Internal building element temperatures (layers 1 and 5 face indoor air, layer 3 is the centre)

**Key Temperature Variables:**
   - **Tabld**: Indoor air temperature within buildings

.. note::
   **Surface Temperature Convention**: ESTM uses detailed layer-specific temperatures (Twall1-5, Troof1-5, etc.) rather than the grid-scale ``Ts`` variable found in main SUEWS output. The layer temperatures provide much more detailed thermal analysis of urban facets.

**Storage Heat Fluxes:**
   - **QSnet**: Storage heat flux, the sum of QSwall, QSroof, QSground and QSibld (QSair is excluded)
   - **QSwall/QSroof/QSground**: Component-specific storage fluxes
   - **QSair**: Heat storage rate in outdoor air below twice the mean building height
   - **QSibld**: Storage heat flux into internal building elements

.. note::
   These detailed temperature profiles enable analysis of heat transfer through urban facets and are particularly valuable for:
   
   - Building energy assessment
   - Urban heat island analysis  
   - Validation against thermal imaging data
   - Surface temperature pattern studies

ESTM output file format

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
