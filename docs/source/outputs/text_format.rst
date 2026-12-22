:doc-source: hand-written

.. _text_output_format:

Text Format Output
==================

Since version ``2025.10.15`` (see the `2025.10.15 release notes <https://suews.io/releases/#2025.10.15>`_), text
format output is organised as tab-delimited simulation files by output group and
simulation year. Current object-oriented workflows also save a typed checkpoint
JSON file for continuation runs:

- **Simulation output files** - Tab-delimited files organised by output group and
  simulation year. See :ref:`Output Groups <output-groups>` for details.

- **Restart checkpoint** - A JSON file (``{site}_SUEWS_checkpoint.json``)
  containing typed runtime state for continuation runs. See
  :ref:`State Persistence <state-persistence>`.

.. note::

   Previous SUEWS versions (prior to ``2025.10.15``) also produced legacy file formats.
   Some features are retained in the modern format (e.g., output level control via
   ``groups``), while others have been adapted:

   - **State persistence**: Legacy ``InitialConditionsSSss_YYYY.nml`` files are
     replaced by typed checkpoint JSON in new object-oriented workflows.
     ``df_state_SSss.csv`` remains available for legacy and developer workflows.
   - **Error/warning messages**: Legacy ``problems.txt`` and ``warnings.txt`` files
     are no longer written; diagnostics are emitted to stdout/stderr and handled by
     the Python runtime logger (SuPy).

   See :ref:`Legacy Features <legacy-output-control>` for migration details.


File Naming Convention
----------------------

Output files follow the naming pattern::

    {site}{grid}_YYYY_GROUP_TT[_REFERENCE].txt

Where:

- **{site}** - Name of the first site in the configuration
  (``sites[0].name``), made safe for use in a file name; all grids share it
- **{grid}** - Grid ID (``sites[].gridiv``), without zero padding
- **YYYY** - Simulation year; every group, ``DailyState`` included, is split
  into one file per year
- **GROUP** - Output group name (e.g., ``SUEWS``, ``snow``, ``RSL``)
- **TT** - Output frequency in minutes; ``DailyState`` files carry none
- **REFERENCE** - Optional timestamp-reference suffix for an explicit output
  selection: ``UTC``, ``STANDARD``, or ``DAYLIGHT`` (see
  :ref:`output_saved_timestamp_reference`). The default ``follow`` policy has
  no suffix.

Each text file is accompanied by a ``<file name>.units.json`` sidecar that
records the unit of every column as written.

**Examples** (the sample configuration's site is ``KCL`` with grid ID 1):

.. list-table::
   :header-rows: 1
   :widths: 40 60

   * - Filename
     - Meaning
   * - ``KCL1_2012_SUEWS_60.txt``
     - Site "KCL", grid 1, year 2012, main SUEWS output, 60-min resolution
   * - ``KCL1_2012_SUEWS_60_UTC.txt``
     - The same output explicitly relabelled to UTC
   * - ``KCL1_2012_RSL_60.txt``
     - Roughness sublayer output for the same grid and year
   * - ``KCL1_2012_DailyState.txt``
     - Daily state for the same grid and year (no resolution in the name)


.. _output-groups:

Output Groups
-------------

SUEWS organises output variables into logical groups. The groups saved are
controlled by ``groups`` in the output block of your YAML configuration:

.. code-block:: yaml

   model:
     control:
       output:
         format: txt
         freq: 3600
         groups:
           - SUEWS
           - DailyState
           - snow  # if snow module enabled

``freq`` is in seconds. For text output and streamed Parquet output, ``SUEWS``
and ``DailyState`` are saved by default; ``snow``, ``RSL``, ``BL``, ``ESTM``,
and ``debug`` can be added to ``groups``. The deprecated non-streaming Parquet
output ignores ``groups`` and holds every group the model writes. Allowed
values, default groups, and provisional-group rules are defined in the
generated :ref:`OutputControl reference <outputcontrol>`, and every group and
variable is documented in :doc:`variables/index`.

``BEERS``, ``EHC``, ``NHood``, ``SPARTACUS``, and ``STEBBS`` are classified as
provisional in :ref:`OutputControl <outputcontrol>`: their variable definitions
may change between releases. For text and streamed Parquet output, naming one in
``groups`` stops the save with an error unless ``include_provisional: true`` is
also set in the output block, in which case the save proceeds with a warning.

In text output, a group whose rows hold no data at all over the saved period is
not written: for example, ``snow`` with the snow module disabled, or ``BL`` and
``ESTM``, which the current version does not calculate, write no file even when
listed in ``groups``.


Group Details
~~~~~~~~~~~~~

The notes below highlight group-specific behaviour and file-level conventions;
the generated pages under :doc:`variables/index` hold the complete variable
lists, units, and descriptions.

.. _output-suews:

**SUEWS** - ``{site}{grid}_YYYY_SUEWS_TT.txt``
   The primary output file (:ref:`suews_output`) containing:

   - Energy balance components (QH, QE, QS, etc.)
   - Water balance components (rain, irrigation, runoff)
   - Meteorological variables (temperature, humidity, wind)
   - Surface state variables
   - **Ts**: Grid-scale surface temperature: the aerodynamic surface temperature diagnosed from QH (with EHC, the area-weighted solved surface temperature); not a radiometric temperature. Replaces the retired ``Tsurf`` column removed in output contract ``4.0.0``
   - **Ts_[Surface]**: Surface-specific temperatures (e.g., Ts_Paved, Ts_Bldgs)

   .. note::

      With ordinary OHM (storage heat method 1), the ``SUEWS`` group retains all
      seven ``Ts_*_dyohm`` columns, but their values are missing because OHM skips
      the DyOHM temperature calculation. The kernel and text files use ``-999``,
      SuPy DataFrames use ``NaN``, and Parquet files use null. Surface
      temperatures remain available in the columns without the ``_dyohm`` suffix,
      such as ``Ts_Paved`` and ``Ts_Bldgs``.

.. _output-dailystate:

**DailyState** - ``{site}{grid}_YYYY_DailyState.txt``
   Daily-resolution state information (:ref:`dailystate_output`):

   - Surface and soil state
   - Vegetation parameters
   - One file per grid and year, like the other groups

   Water outputs ``Rain_daily`` and the daily water use ``WU_<veg>_total``, ``WU_<veg>_auto`` and ``WU_<veg>_manual`` (``<veg>`` is ``EveTr``, ``DecTr`` or ``Grass``) are daily totals in ``mm`` with ``time: sum``.
   The model sums are written unchanged, including a partial first day; a run that ends part-way through a day writes no row for that day.
   Coverage is recorded as information in ``daily_coverage_s`` in text sidecars and ``supy_output_daily_coverage_s`` in Parquet attrs; it never divides the totals.
   Requests for ``m`` or ``kg m-2`` convert the amounts; rate units are rejected.
   Resampling across days sums these totals.
   ``HDD_daily`` and ``CDD_daily`` are daily heating and cooling degree days in ``K d`` and follow the same rules for partial days and resampling.
   A term that is not calculated is written as ``-999``; see :ref:`output_daily_degree_days`.
   Per-step water fluxes such as ``Rain``, ``Evap`` and ``RO`` remain ``kg m-2 s-1``.

   .. note::

      **Timestamp Convention for DailyState**

      ``DailyState`` follows the same end-of-period convention
      (``closed="right", label="right"``) as every other output group: the
      Fortran kernel accumulates daily values over ``(D 00:00, D+1 00:00]``
      (``00:05`` to ``D+1 00:00`` at a 5-minute timestep) and labels day ``D``
      as ``D+1 00:00``, so the row labelled ``2012-01-16 00:00`` holds the
      model state at the end of 15 January, matching daily ``SUEWS`` output.
      See :ref:`timestamp_convention`.

.. _output-snow:

**snow** - ``{site}{grid}_YYYY_snow_TT.txt``
   Written when the snow module is enabled (:ref:`snow_output`):

   - Snow depth per surface type
   - Snow water equivalent
   - Snow melt rates
   - Snow cover fraction

.. _output-rsl:

**RSL** - ``{site}{grid}_YYYY_RSL_TT.txt``
   Roughness sublayer vertical profiles at 30 levels (:ref:`rsl_output`):

   - Wind speed profiles
   - Temperature profiles
   - Humidity profiles

   See :ref:`rsl_mod` for level details.

.. _output-bl:

**BL** - ``{site}{grid}_YYYY_BL_TT.txt``
   Convective boundary layer model outputs (:ref:`bl_output`):

   - Boundary layer height
   - Mixed layer properties
   - Conditions just above the boundary-layer top

.. _output-estm:

**ESTM** - ``{site}{grid}_YYYY_ESTM_TT.txt``
   Element Surface Temperature Method outputs (:ref:`estm_output`).

   .. note::

      ESTM is not available in the current version: ``storage_heat: estm``
      (method 4) is rejected at validation. The group remains in the output
      contract, but its values are all missing, so no ESTM file is written even
      when ``ESTM`` is listed in ``groups``.

   The group defines, for reference:

   *Temperature Layers (5 layers each):*
      - **TWALL1-5**: Wall temperatures (outer to inner layer)
      - **TROOF1-5**: Roof temperatures (outer to inner layer)
      - **TGROUND1-5**: Ground temperatures (uppermost to deepest layer)
      - **TiBLD1-5**: Internal building element temperatures

   *Key Variables:*
      - **TaBLD**: Indoor air temperature
      - **QS**: Storage heat flux, the sum of the wall, roof, ground and
        internal-element fluxes (excludes the outdoor-air term **QSAir**)
      - **QSWall/QSRoof/QSGround/QSIBld**: Component-specific storage fluxes

.. _output-spartacus:

**SPARTACUS** - ``{site}{grid}_YYYY_SPARTACUS_TT.txt``
   SPARTACUS-Surface radiation outputs (provisional; see
   :ref:`spartacus_output`):

   - Multi-layer radiation fluxes
   - Urban canopy radiation interactions
   - Sky view factors


.. _state-persistence:

State Persistence
-----------------

Object-oriented runs expose ``output.checkpoint`` and write
``{site}_SUEWS_checkpoint.json`` via :meth:`~supy.SUEWSSimulation.save` for
exact continuation through :meth:`~supy.SUEWSSimulation.from_checkpoint`. See
:ref:`suews_checkpoint` in :doc:`/api/io-data-structures` for checkpoint
contents, schema version compatibility, and legacy ``df_state_SSss.csv`` notes.


.. _legacy-output-control:

Legacy Features (Deprecated)
----------------------------

.. deprecated:: 2025.10.15

   The features in this section are deprecated and retained for backwards
   compatibility only. Use the YAML-based :ref:`OutputControl <outputcontrol>` instead.

Legacy Supplementary Files
~~~~~~~~~~~~~~~~~~~~~~~~~~

**Ss_YYYY_TT_OutputFormat.txt**
   In the legacy text format (using ``RunControl.nml``), SUEWS generates this file
   containing column names, units, and variable descriptions. This file is **not
   generated** when using the modern YAML configuration - use :doc:`variables/index`
   instead for variable reference.

Legacy Output Level Control
~~~~~~~~~~~~~~~~~~~~~~~~~~~

**WriteOutOption** (from ``RunControl.nml``)
   The old ``WriteOutOption`` values (0, 1, 2) controlled output verbosity.
   In the modern approach, use the ``groups`` parameter to explicitly select
   which output groups to include:

   .. code-block:: yaml

      # Equivalent to old WriteOutOption=1 (standard output)
      model:
        control:
          output:
            format: txt
            groups:
              - SUEWS
              - DailyState

Legacy Initial Conditions Output
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

**InitialConditionsSSss_YYYY.nml**
   The legacy namelist-based initial conditions files are deprecated.
   Use checkpoint JSON for new object-oriented restart workflows (see
   :ref:`State Persistence <state-persistence>`). ``df_state_SSss.csv`` remains
   a legacy/developer compatibility file.

See :doc:`variables/index` for the complete list of output variables.
