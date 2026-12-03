:doc-source: hand-written

.. _text_output_format:

Text Format Output
==================

Since version ``2025.10.15`` (see :ref:`release notes <new_2025.10.15>`), text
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

``freq`` is in seconds. When ``groups`` is omitted, ``SUEWS`` and
``DailyState`` are saved. The allowed values and defaults are listed in the
generated :ref:`OutputControl reference <outputcontrol>`, and every variable of
every group in :doc:`variables/index`.

**Default Groups**

- :ref:`SUEWS <output-suews>` - Main energy and water balance outputs
- :ref:`DailyState <output-dailystate>` - Daily state variables

**Optional Groups**

- :ref:`snow <output-snow>` - Snow module outputs
- :ref:`RSL <output-rsl>` - Roughness sublayer profiles
- :ref:`BL <output-bl>` - Convective boundary layer outputs
- :ref:`ESTM <output-estm>` - Element Surface Temperature Method (not
  available in the current version)
- ``debug`` - Debugging diagnostics (not for production use); see
  :ref:`debug_output`

**Provisional Groups**

The variables of these groups may change between releases. Naming one in
``groups`` stops the save with an error unless ``include_provisional: true``
is also set in the output block; with it, the save goes ahead with a warning.

- :ref:`SPARTACUS <output-spartacus>` - SPARTACUS-Surface radiation outputs
- ``EHC`` - Explicit heat conduction diagnostics; see :ref:`ehc_output` and
  :doc:`ehc`
- ``BEERS`` - BEERS radiation outputs; see :ref:`beers_output` and
  :ref:`beers_scheme`
- ``STEBBS`` - Building energy outputs; see :ref:`stebbs_output`
- ``NHood`` - Neighbourhood outputs; see :ref:`nhood_output`

A group whose rows hold no data at all over the saved period is not written:
for example, ``snow`` with the snow module disabled, or ``ESTM``, writes no
file even when it is listed in ``groups``.


Group Details
~~~~~~~~~~~~~

The lists below summarise each group; the generated pages linked above hold
the names, units and descriptions of the individual variables.

.. _output-suews:

**SUEWS** - ``{site}{grid}_YYYY_SUEWS_TT.txt``
   The primary output file (:ref:`suews_output`) containing:

   - Energy balance components (QH, QE, QS, etc.)
   - Water balance components (rain, irrigation, runoff)
   - Meteorological variables (temperature, humidity, wind)
   - Surface state variables
   - **Ts**: Grid-scale surface temperature: the aerodynamic surface temperature diagnosed from QH (with EHC, the area-weighted solved surface temperature); not a radiometric temperature
   - **Tsurf** (deprecated): Internal surface temperature of the net radiation scheme, to be removed in a future release; use ``Ts`` instead. From output contract ``3.0.0`` it is assigned to the extended output level and omitted from legacy ``output_level=2`` text output (levels ``0`` and ``1`` still include it)
   - **Ts_[Surface]**: Surface-specific temperatures (e.g., Ts_Paved, Ts_Bldgs)

.. _output-dailystate:

**DailyState** - ``{site}{grid}_YYYY_DailyState.txt``
   Daily-resolution state information (:ref:`dailystate_output`):

   - Surface and soil state
   - Vegetation parameters
   - One file per grid and year, like the other groups

   Water outputs ``P_day`` and ``WU_EveTr1-3``, ``WU_DecTr1-3`` and ``WU_Grass1-3`` are daily totals in ``mm`` with ``time: sum``.
   The model sums are written unchanged, including a partial first day; a run that ends part-way through a day writes no row for that day.
   Coverage is recorded as information in ``daily_coverage_s`` in text sidecars and ``supy_output_daily_coverage_s`` in Parquet attrs; it never divides the totals.
   Requests for ``m`` or ``kg m-2`` convert the amounts; rate units are rejected.
   Resampling across days sums these totals.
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
      - **Twall1-5**: Wall temperatures (outer to inner layer)
      - **Troof1-5**: Roof temperatures (outer to inner layer)
      - **Tground1-5**: Ground temperatures (uppermost to deepest layer)
      - **Tibld1-5**: Internal building element temperatures

   *Key Variables:*
      - **Tabld**: Indoor air temperature
      - **QSnet**: Storage heat flux, the sum of the wall, roof, ground and
        internal-element fluxes (excludes the outdoor-air term QSair)
      - **QSwall/QSroof/QSground**: Component-specific storage fluxes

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

SUEWS saves typed runtime state for continuation runs using checkpoint JSON.

At the end of each object-oriented simulation, the output returned by
:meth:`~supy.SUEWSSimulation.run` exposes ``output.checkpoint``, and
:meth:`~supy.SUEWSSimulation.save` writes ``{site}_SUEWS_checkpoint.json``. The checkpoint contains:

- Backend runtime state keyed by grid ID
- Elapsed model-time metadata needed for exact continuation
- Checkpoint and backend-state schema versions
- SUEWS/SuPy version metadata
- The last forcing timestamp represented by the checkpoint

This file can be used to:

1. **Restart simulations** - Continue from a saved state
2. **Chain simulations** - Use end state as input for subsequent runs
3. **Preserve typed backend state** - Avoid lossy DataFrame restart conversion

The checkpoint contains typed runtime state and elapsed timer metadata, but not
the YAML configuration or forcing data. To continue a run, load the same YAML
configuration, attach the next forcing period, and run from
:meth:`~supy.SUEWSSimulation.from_checkpoint`. The current checkpoint schema
version is 4; checkpoints written with schema version 1 (state only), 2
(legacy ``DailyState`` window) or 3 (older timer layout) cannot preserve
continuity and must be regenerated.
Chunked and restarted outputs are expected to match uninterrupted outputs within
relative and absolute tolerances of ``1e-12``; JSON and bridge round-trips may
otherwise differ in the final floating-point bits.

``df_state_SSss.csv`` and ``df_state_final`` remain legacy/developer-facing
DataFrame structures for backwards compatibility and state inspection. They are
not the preferred restart artefact for new object-oriented workflows. See
:doc:`/api/io-data-structures` for the typed ``SUEWSCheckpoint`` and the
DataFrame structures.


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

.. note::

   For detailed column-by-column mappings showing legacy column numbers and
   WriteOutOption mappings, see the :doc:`legacy text column reference <legacy_text_columns>`.
