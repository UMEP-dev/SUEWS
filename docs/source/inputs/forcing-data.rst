:doc-source: hand-written

.. _met_forcing:

Meteorological Forcing Data
===========================

SUEWS requires continuous meteorological data representative of the neighbourhood scale, within the inertial sublayer (i.e. a blended response above the roughness elements of buildings and trees), to drive the urban energy and water balance calculations. This page describes the format and requirements for forcing data files.

.. important:: **Forcing Height**

   Forcing data must represent the urban neighbourhood as a whole, not individual buildings or trees. This requires measurements from within the inertial sublayer, where turbulent mixing produces spatially blended values. The forcing height (``z``) tells SUEWS where your data originate, enabling correct profile calculations between this reference level and the surface. In urban environments, the atmospheric boundary layer is divided into:

   - **Urban Canopy Layer (UCL)**: Within the urban canopy, among buildings and trees
   - **Roughness Sublayer (RSL)**: Extends from the surface to approximately 2-5 times the mean building/tree height; flow is spatially heterogeneous
   - **Inertial Sublayer (ISL)**: Above the RSL, where Monin-Obukhov Similarity Theory applies and fluxes are approximately constant with height

   **Guidance for choosing z:**

   - For in-situ measurements: use the actual measurement height (typically flux tower height)
   - For reanalysis data (e.g., ERA5): check the reference height of the dataset
   - For nested model output: use the height of the lowest model level above the surface

   Set the forcing height in your YAML configuration:

   .. code-block:: yaml

      sites:
        - name: "MySite"
          properties:
            z: 50.0  # Forcing height in metres

   See :input:option:`z` for full documentation, and :ref:`rsl_mod` in :doc:`/parameterisations-and-sub-models` for details on profile calculations.

Data Requirements
-----------------

**Essential Variables**

Every row must carry valid values for six weather columns: wind speed
(``U``), relative humidity (``RH``), air temperature (``Tair``), atmospheric
pressure (``pres``), rainfall (``rain``) and incoming shortwave radiation
(``kdown``). The generated :ref:`df_forcing_var` is authoritative for their
units, valid ranges, requiredness, interval semantics and missing-value
policies, and for every other forcing column.

.. note::

   Pressure is the one column whose unit changes on loading. A forcing file
   holds ``pres`` in kPa; :func:`~supy.util.read_forcing`,
   :meth:`~supy.SUEWSForcing.from_file` and :class:`~supy.SUEWSSimulation`
   convert it to hPa, the unit of the loaded forcing, of
   :attr:`~supy.SUEWSSimulation.forcing` and of the model itself. A DataFrame
   passed to :meth:`~supy.SUEWSSimulation.update_forcing` must therefore
   already hold pressure in hPa; one whose pressure looks like kPa is rejected
   with an error.

Declaring file units in Python
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Files normally hold the units listed in :ref:`df_forcing_var`. If a file
holds other units, pass a ``units=`` mapping from column names to unit
strings when loading it. For example, for air temperature in kelvin,
pressure in hPa and rainfall as an hourly rate in mm:

.. code-block:: python

   from supy import SUEWSSimulation

   sim = SUEWSSimulation(
       "site.yml",
       units={"Tair": "K", "pres": "hPa", "rain": "mm h-1"},
   )

The mapping describes the file named by the existing YAML forcing block; it
is a Python argument, not a YAML field. It is also accepted by
:meth:`~supy.SUEWSSimulation.update_config`,
:meth:`~supy.SUEWSSimulation.update_forcing` for file inputs,
:meth:`~supy.SUEWSForcing.from_file`, and :func:`~supy.util.read_forcing`
(the deprecated :func:`~supy.load_forcing_grid` also accepts ``units=`` for
UMEP compatibility, but emits a ``FutureWarning`` -- prefer
:class:`~supy.SUEWSSimulation` or :func:`~supy.util.read_forcing` for new
code). One mapping applies to every file in a list
or directory and only to that load. Use separate loads when files use
different units.

Declared columns are converted through :func:`~supy.units.convert` to their
registry file units before validation and resampling. Temperature is on-scale:
273.15 K becomes 0 degrees Celsius. Pressure then follows the existing
kPa-to-hPa runtime conversion exactly once. Rain and water-use columns must be
declared as rates, such as ``kg m-2 s-1``, ``mm h-1`` or ``mm d-1``; SuPy
converts them to the amount per forcing interval, from the interval of the
file's timestamps. A bare amount (``mm``, ``m``, ``kg m-2``) is refused. Leave
these columns undeclared to read per-interval amounts in mm as before.

Undeclared columns keep their existing interpretation; omitting ``units``
leaves loading unchanged. Missing-value sentinels are preserved. Column names
and file aliases are case-insensitive. Unit strings must be accepted by
:func:`~supy.units.parse_unit`. In-memory forcing already uses runtime units
and does not accept a file-unit declaration.

Every declaration error names the column it concerns:

- ``unknown column in units declaration``: key is not a forcing column or file alias (see :ref:`df_forcing_var`).
- ``declared column is absent from file``: file has no such column.
- ``duplicate units declaration``: the same column is declared twice (for example under a name and its alias).
- ``unit must be a string`` or ``is not in the SUEWS unit vocabulary``: write a CF string accepted by :func:`~supy.units.parse_unit`, such as ``"degC"``, ``"hPa"`` or ``"mm h-1"``.
- ``cannot convert ... the dimensions differ``: declared unit measures a different quantity from the column.
- ``time coordinates (iy, id, it, imin) take no units declaration``: timestamp columns are integers, not physical quantities.
- ``water flux requires a time unit``: declare ``rain``, ``Wuh`` or ``wuh_*`` as a rate (``kg m-2 s-1``, ``mm h-1`` or ``mm d-1``), or leave the column undeclared for per-interval amounts in mm.

For full upgrade notes across forcing and output contracts, see :ref:`units_migration_guide`.

**Time Information**

Each row must include these timestamp columns. Their position is unrestricted
in a named-column file:

1. ``iy`` - Year (YYYY)
2. ``id`` - Day of year (1-365/366)
3. ``it`` - Hour (0-23)
4. ``imin`` - Minute (0-59)

File Format
-----------

**Structure**

- **Format**: Space or tab-delimited text file
- **Extension**: ``.txt``
- **Header**: Required; canonical names are matched case-insensitively
- **Missing values**: Use ``-999`` only for optional fields and inactive
  conditional fields; do not use blanks or ``NaN``

**Canonical columns**

The historical compatibility order is shown below. Modern named-column files
may use any column order:

.. code-block:: text

   iy  id  it  imin  qn  qh  qe  qs  qf  U  RH  Tair  pres  rain  kdown  snow  ldown  fcld  Wuh  sm  lai  kdiff  kdir  wdir

Where:

- Columns 1-4: Time stamps (required)
- Columns 5-9: Energy fluxes (requiredness depends on the selected physics)
- Columns 10-15: Essential meteorological variables (required)
- Columns 16-24: Additional conditional or optional variables

**Example**

.. code-block:: text

   iy  id  it  imin  qn  qh  qe  qs  qf  U  RH  Tair  pres  rain  kdown  snow  ldown  fcld  Wuh  sm  lai  kdiff  kdir  wdir
   2020  1  1   0  -999  -999  -999  -999  -999  2.1  85  5.2  101.3  0.0  0  -999  315  -999  -999  -999  -999  -999  -999  -999
   2020  1  2   0  -999  -999  -999  -999  -999  2.3  84  5.3  101.3  0.2  0  -999  318  -999  -999  -999  -999  -999  -999  -999
   2020  1  3   0  -999  -999  -999  -999  -999  2.0  86  5.1  101.2  0.0  0  -999  312  -999  -999  -999  -999  -999  -999  -999

.. _named_column_forcing:

Named-column forcing files
--------------------------

Since schema 2026.5, SUEWS reads forcing files by **column name**,
not by column position. The header line is required and its content is
matched, case-insensitively, against the canonical column list above.

* **Required (baseline)**: All timestamp and essential-variable columns listed
  above must be present and contain valid values at every timestamp.
* **Required (physics-conditional)**: Additional columns become mandatory for
  particular physics paths. Use the complete generated
  :ref:`df_forcing_requirements` table for compound and alternative
  requirements. Validation errors identify the offending column and physics
  method.
* **Optional canonical columns**: missing canonical columns outside the
  required set are filled with the ``-999.0`` missing marker. Column
  order is irrelevant.
* **External water use**: bulk ``Wuh`` is a
  non-negative, site-mean depth in **mm accumulated over the forcing time
  step**. It has no finite upper validation cap and is resampled as a sum,
  like ``rain``. Use ``-999`` only when the ``water_use`` requirement is
  inactive. Legacy bulk values in |m^3| must be converted explicitly; see
  :ref:`migrate_bulk_wuh`.
* **Land-cover-specific variants**: the loader also accepts whitelisted
  ``<var>_<surface>`` columns:

  - ``lai_<surface>`` is accepted **only for vegetated surfaces** --
    ``evetr``, ``dectr``, ``grass``. ``lai_paved`` / ``lai_bldgs`` /
    ``lai_bsoil`` / ``lai_water`` are not meaningful and are treated
    as unknown (warn-and-drop).
  - ``wuh_<surface>`` (external water use -- irrigation,
    impervious-surface washing, fountains, ornamental water features)
    is accepted on every surface, including the open-water surface
    via ``wuh_water`` (a fountain or pond top-up adds water to the
    ``water`` surface itself).

    **Units and convention**: each ``wuh_<surface>`` value is a depth
    in **mm per forcing time step**, the same unit as ``rain``. The
    depth is interpreted as falling on **that surface only** -- not
    spread over the whole grid. The grid-total contribution is
    therefore ``wuh_<surface> * sfr_<surface>``. Worked example: with
    grass occupying 20% of the grid and ``wuh_grass = 5`` (mm in this
    time step), the grass surface receives 5 mm of irrigation depth
    and the site-mean external water-use input is
    ``5 * 0.20 = 1`` mm. The rainfall-aligned unit also lets users
    drop ERA5-style hourly water-flux columns straight in without
    extra rescaling.

  Whitelisted columns are preserved on ``SUEWSForcing.extras`` for
  downstream physics work. Land-cover-specific ``lai_<surface>`` and
  ``wuh_<surface>`` columns are passed through to the kernel, which
  continues to use the bulk ``lai`` and ``Wuh`` columns as default
  values for legacy or bulk calculations. These bulk values are applied
  to all applicable surfaces unless a corresponding land-cover-specific
  column is provided, in which case its value overrides the bulk value.
  Fallback is based on column absence: an explicitly supplied ``-999`` does
  not request the bulk value and is invalid while that physics path is active.
  Liquid soil-water content (``sm``, ``kg m-2``) is a bulk non-water-area quantity and is
  intentionally not land-cover-specific.
* **Unknown columns**: any column not in the canonical or whitelisted
  sets emits a ``UserWarning`` and is dropped.

Important Requirements
----------------------

**Temporal Aspects**

- **Continuous data**: No gaps allowed - missing periods must be gap-filled
- **Timestamps**: Label the **end** of each forcing interval. For hourly
  data at 13:00, the interval
  covers 12:00--13:00. See :ref:`timestamp_convention` for the full rule,
  how it sets the run period, and how to convert forcing stamped at the
  start of each interval

- **Radiation and energy fluxes**: Values are means over the interval ending
  at the timestamp
- **Weather (wind speed, relative humidity, air temperature, pressure)**:
  Values are read as instantaneous values at the timestamp; when forcing is
  coarser than the model timestep they are interpolated linearly between
  timestamps
- **Rainfall and external water use**: Values are totals accumulated over that
  interval
- **State inputs**: LAI, snow cover, and soil moisture apply at the interval
  end

- **Timestamp reference**: The default is **local standard time** (a fixed UTC
  offset). UTC is accepted when declared in YAML. Civil time with
  daylight-saving transitions is not supported.
- **Complete days**: Files must contain whole days of data

.. important:: **Declare UTC; never supply daylight-saving civil time**

   By default, SUEWS interprets forcing timestamps as **local standard time** --
   the fixed UTC offset for the site's time zone, applied uniformly throughout
   the year. UTC forcing may instead be declared explicitly:

   .. code-block:: yaml

      model:
        control:
          forcing:
            file: forcing_utc.txt
            timestamp_reference: utc

   With declared UTC forcing, the main model clock, output timestamps, daily
   state boundaries and ``start_time``/``end_time`` bounds remain in UTC.
   SUEWS derives the site's fixed-offset local standard time only for solar
   calculations and local diurnal activity profiles. Interval-end alignment is
   unchanged. Do **not** supply civil time that includes daylight-saving
   (summer-time) transitions.

   For example, a UK site uses GMT (UTC+0) year-round. Converting to ``Europe/London`` would introduce DST shifts that create one missing row in spring and one duplicate row in autumn, causing SUEWS to reject the forcing file. For a site in France, use CET (UTC+1) year-round, not CEST in summer.

   The :input:option:`timezone` parameter in the YAML configuration is this
   same fixed offset (``0`` for the UK, ``1`` for France). SUEWS accounts for
   daylight saving internally through the :input:option:`startdls` and
   :input:option:`enddls` parameters, which adjust diurnal activity profiles for
   anthropogenic heat and water use; this does not change the forcing or output
   clock.

   When comparing SUEWS output against observational data, verify that both
   datasets use the same time convention. Observations recorded in civil time
   (with DST) must be converted to the declared fixed reference before
   comparison.

**File Naming**

Files should follow this naming convention:

- Single site: ``SS_YYYY_data_tt.txt``
- Multiple grids: ``SSss_YYYY_data_tt.txt``

Where:
- ``SS`` = Two-letter site code
- ``ss`` = Grid number (if using multiple grids)
- ``YYYY`` = Year
- ``tt`` = Time resolution in minutes (e.g., 60 for hourly)

Examples:
- ``Kc_2020_data_60.txt`` - Hourly data for site "Kc" in 2020
- ``Kc01_2020_data_60.txt`` - Hourly data for grid 01 of site "Kc"

**Annual Files**

- Before splitting a series by year, see :ref:`forcing_overlapping_files`
- Files can span partial years but must contain complete days
- For a complete year of hourly data: 8760 rows (8784 for leap years)

YAML Configuration
------------------

In your YAML configuration, specify the forcing file(s) under the
``forcing`` sub-object (schema 2026.5 onwards; see
:ref:`transition_guide` for the rename of the legacy
``model.control.forcing_file`` key):

.. code-block:: yaml

   model:
     control:
       forcing:
         file: "forcing/Kc_2020_data_60.txt"

For a continuous multi-year run, you can supply a list under the same
``forcing.file`` key. If your observations are less frequent than the
model timestep, see :ref:`forcing_overlapping_files` before splitting
the data into files.

.. code-block:: yaml

   model:
     control:
       forcing:
         file:
           - "forcing/Kc_2020_data_60.txt"
           - "forcing/Kc_2021_data_60.txt"
           - "forcing/Kc_2022_data_60.txt"

.. _forcing_runtime:

Forcing supplied at runtime
~~~~~~~~~~~~~~~~~~~~~~~~~~~

When the forcing is built in Python and passed to the model with
the :meth:`~supy.SUEWSSimulation.update_forcing` method, for example when
SUEWS is coupled to another model or the forcing is assembled in memory, say so in the YAML by
setting ``forcing.file`` explicitly to ``null``:

.. code-block:: yaml

   model:
     control:
       forcing:
         file: null

With an explicit ``null``:

* ``suews validate`` skips the forcing-file checks and reports a warning,
  not an error, that forcing must be supplied before ``run()``;
* ``SUEWSSimulation`` does not try to load forcing from the configuration;
* ``run()`` raises ``RuntimeError`` if no forcing has been supplied by then;
* ``suews run`` stops with a message pointing to the Python API, since the
  command line has no way to supply the forcing.

Then supply the forcing before running:

.. code-block:: python

   from supy import SUEWSSimulation

   # Load a sample forcing DataFrame (or read your own with sp.util.read_forcing)
   df_forcing = SUEWSSimulation.from_sample_data().forcing

   sim = SUEWSSimulation("my_site/sample_config.yml")
   sim.update_forcing(df_forcing)  # DataFrame, SUEWSForcing or file path(s)
   output = sim.run()

Only an explicit ``null`` has this meaning. Omitting the ``file`` key, or
giving a path that does not exist, is still reported as an error, so a
forgotten forcing file is not mistaken for runtime forcing. To skip
forcing validation for a configuration that does name a file, use
``suews validate --forcing off`` instead.

.. _forcing_overlapping_files:
.. _overlapping-files:

Joining forcing files
~~~~~~~~~~~~~~~~~~~~~

With a list of files, the simulation prepares each file at the requested
timestep **before** merging the results by timestamp. This applies to
lists in YAML and to both Python examples below. It matters even when
the files cover consecutive days with no gaps or overlaps.

For example, suppose the observations are hourly and the model runs every
five minutes. A file starting with the observation at 01:00 cannot use
the preceding file's midnight temperature to interpolate the value at
00:05. When a file ends at midnight, the current reader uses the 23:00
temperature through midnight even when the midnight observation is
present. Splitting the series can therefore change the temperature
supplied to the model. Even if the files share just one identical
midnight record, their interpolated values can disagree.

For a continuous series at one observation interval, check the units,
resolve gaps and overlaps in the observations and, where possible, read
the series as one file. Inspect the forcing around each join when using
a list. A successful validation does not guarantee that interpolation
across a file boundary matches interpolation within a single file.

The merge applies three rules to each variable at each timestamp in
the prepared data:

* Values that **agree** are deduplicated silently.
* If a value is **still missing** after preparation, the merge takes
  the value from another file where it is available. This also covers
  optional and per-land-cover columns that appear in only one file.
* Records that **disagree** on a non-missing value are rejected with a
  ``ForcingConflictError`` that lists the files, timestamps and
  variables involved. The default never resolves a conflict by file
  order.

For example, if a file gives ``-999`` for the noon temperature, interpolation
can fill that gap from the temperatures at 11:00 and 13:00. The result
can then conflict with a noon observation in another file.

With forcing checks enabled, ``suews validate`` examines each file separately.
It can report a required value missing even if a second file supplies it.
The check of the run period also needs the merged data, so it can report
a conflict even when the files have each passed their own checks.

Passing a directory to :meth:`~supy.SUEWSSimulation.update_forcing` works
like a list but is deprecated. Passing a wildcard pattern to the
:ref:`file reader in the validation example <forcing_validation_example>`
merges matching files before resampling and can give a different result.

To resolve genuine conflicts by precedence, opt in explicitly from
Python. ``on_conflict="first"`` keeps the earlier file in the list and
``on_conflict="last"`` the later one. Both choices log a warning with a
count of overridden values. Neither distinguishes an observation from
an interpolated value.

.. code-block:: python

   from supy import SUEWSForcing

   forcing = SUEWSForcing.from_file(
       ["gapfilled_2020.txt", "raw_2020.txt"], on_conflict="first"
   )
   sim.update_forcing(["a.txt", "b.txt"], on_conflict="last")

Forcing loaded through the YAML ``forcing.file`` list always uses the
strict default. Resolve any conflicts before listing the files there.

Choosing Conditional and Additional Variables
---------------------------------------------

Use :ref:`df_forcing_requirements` to determine which extra columns an active
physics path requires. The per-variable :ref:`df_forcing_var` gives
the authoritative units, ranges, requiredness, interval basis, and
missing-value policies. The following sections provide task-specific
preparation guidance where more context than a field catalogue is useful.

.. _prescribed-lai:

Prescribing Observed LAI
------------------------

By default SUEWS computes leaf area index (LAI) internally using growing-degree-day (GDD) and
senescence-degree-day (SDD) thresholds on daily mean air temperature. For sites where the
observed LAI cycle is driven by rainfall (monsoon grasslands, semi-arid sites) or where a
remote-sensing product is available, users can bypass the internal scheme by:

1. Setting ``model.physics.leaf_area_index: observed`` in the YAML configuration
   (the default is ``modelled``). See :ref:`modelphysics` for the selector.
2. Populating the ``lai`` column of the meteorological forcing file with a **non-negative**
   observation at every timestep, in |m^2| |m^-2|. A genuine zero observation (e.g.
   complete winter dieback) is valid. Choosing the observed path commits the user to
   providing an observation for every timestep; the ``-999`` missing marker is
   **not** a permitted fallback here and the pre-flight validator rejects any strictly
   negative value (including ``-999``). If observations are
   unavailable for part of the run, either switch to ``leaf_area_index: modelled``
   (internally calculated) or gap-fill the ``lai`` column with non-negative values
   before feeding it to SUEWS.

.. note::
   When ``leaf_area_index: observed`` is set, bulk ``lai`` supplies any vegetation
   class without its own ``lai_evetr``, ``lai_dectr``, or ``lai_grass`` column. A
   land-cover-specific column overrides the bulk value for that class.

.. important::
   Observed LAI is not clipped to a vegetation class's ``[lai_min, lai_max]``
   envelope: once it passes the non-negative check it reaches the model
   unchanged, because those bounds describe the internal GDD/SDD phenology.
   ``lai_min`` and ``lai_max``
   (``sites[i].properties.land_cover.<veg>.lai``, where ``<veg>`` is
   ``evetr``, ``dectr`` or ``grass``) are still read under observed LAI. A
   class whose ``lai_min`` exceeds its ``lai_max`` only produces a logged
   warning when the configuration loads; ``suews validate`` does not report
   it. Observed LAI takes effect from the first daily update, so output LAI
   keeps its initial-state value for the first day of a run.

Generating Forcing Data from ERA5
---------------------------------

SUEWS provides built-in support for downloading and processing ERA5 reanalysis data into forcing files using the :func:`~supy.util.gen_forcing_era5` function.

**Quick Start**

The function downloads the ERA5 surface timeseries dataset for a single point
through the CDS API:

.. code-block:: python

   import supy as sp

   # Download 30 years of ERA5 data for Copenhagen
   list_fn = sp.util.gen_forcing_era5(
       55.68, 12.57,              # Latitude, longitude
       "1991-01-01", "2020-12-31",  # Date range
       dir_save="./forcing_data"
   )

   # Files are ready to use in your YAML config
   print(f"Generated {len(list_fn)} forcing files")

**Features:**

- Point locations only; spatial grids and model-level data are not supported
- Surface-level variables only
- Automatically extrapolates to measurement height using ``hgt_agl_diag`` parameter (default 100 m)

**Requirements:**

- CDS API credentials configured (see `CDS API setup <https://cds.climate.copernicus.eu/api-how-to>`_)

See :func:`~supy.util.gen_forcing_era5` API documentation for all options.

Direct and diffuse shortwave components
---------------------------------------

When SPARTACUS-Surface is selected, ``model.physics.kdown_split_method``
controls how global horizontal irradiance is partitioned. Use ``forcing``
for measured direct-normal ``kdir`` and diffuse-horizontal ``kdiff``,
``constant`` for a specified direct-horizontal fraction, ``perez`` for the
default DISC/static-DIRINT estimate, or ``reindl`` for the Reindl et al.
(1990) estimate. The ``reindl`` option needs no additional forcing columns:
it uses ``kdown``, temperature, humidity and the model's solar position.
See :ref:`shortwave_partition` for configuration, conventions and limitations.

Using EPW Weather Files
-----------------------

EPW (EnergyPlus Weather) files are a common format for building energy simulation, often derived from Typical Meteorological Year (TMY) data. SUEWS can read EPW data via the :func:`~supy.util.read_epw` utility function.

**Important: Measurement Height Assumptions**

EPW files follow standard meteorological station conventions with fixed measurement heights:

.. list-table::
   :header-rows: 1
   :widths: 30 30 40

   * - Variable
     - EPW Height
     - SUEWS Forcing Variable
   * - Wind speed
     - 10 m agl
     - U
   * - Air temperature
     - 2 m agl
     - Tair
   * - Relative humidity
     - 2 m agl
     - RH

**Correct Configuration for EPW Data**

When using EPW data, set the forcing height to match the wind speed measurement:

.. code-block:: yaml

   sites:
     - name: "MySite"
       properties:
         z: 10.0  # Must be 10 m to match EPW wind speed height

.. warning::

   Using EPW data with a different forcing height (e.g., ``z: 50``) will cause incorrect wind profile calculations, as SUEWS assumes all forcing data originate from the specified height.

**Basic Workflow**

.. code-block:: python

   import supy as sp
   import pandas as pd
   from pathlib import Path

   # 1. Read EPW file (wind speed at 10 m by default)
   df_epw = sp.util.read_epw(Path("weather.epw"))

   # 2. Prepare file-unit forcing (kPa) for export to a text file.
   #    For an in-memory DataFrame, divide EPW pressure by 100 for hPa.
   df_forcing = pd.DataFrame({
       'U': df_epw['Wind Speed'],
       'Tair': df_epw['Dry Bulb Temperature'],
       'RH': df_epw['Relative Humidity'],
       'pres': df_epw['Atmospheric Station Pressure'] / 1000,  # Pa to kPa
       'kdown': df_epw['Global Horizontal Radiation'],
       'ldown': df_epw['Horizontal Infrared Radiation Intensity'],
       'rain': df_epw['Liquid Precipitation Depth'],
   }, index=df_epw.index)

   # 3. Fill required time columns
   df_forcing['iy'] = df_forcing.index.year
   df_forcing['id'] = df_forcing.index.dayofyear
   df_forcing['it'] = df_forcing.index.hour
   df_forcing['imin'] = df_forcing.index.minute

**Wind Speed Height Correction**

If you need EPW wind speed at a different height (e.g., to match flux tower measurements at 50 m), use the ``target_height`` parameter:

.. code-block:: python

   # Read EPW and extrapolate wind speed from 10 m to 50 m
   df_epw = sp.util.read_epw(
       Path("weather.epw"),
       target_height=50.0,  # Target height [m]
       z0m=0.5              # Urban roughness length [m]
   )

This applies a logarithmic wind profile correction assuming neutral atmospheric conditions.

.. note::

   The log-law correction assumes neutral atmospheric stability. Under strongly stable or unstable conditions, actual wind profiles may differ significantly. For most applications using EPW data, setting ``z=10`` in your site configuration is the simpler and recommended approach.

**Comparison with ERA5**

Unlike EPW files with fixed heights, ERA5 forcing data from :func:`~supy.util.gen_forcing_era5` are extrapolated to a user-specified height (default 100 m) using Monin-Obukhov Similarity Theory.

.. list-table::
   :header-rows: 1
   :widths: 25 35 40

   * - Data Source
     - Wind Speed Height
     - Recommended ``z`` Setting
   * - EPW files
     - Fixed at 10 m
     - ``z: 10``
   * - ERA5 (timeseries)
     - Extrapolated to ``hgt_agl_diag`` (default 100 m)
     - Match ``hgt_agl_diag`` value
   * - Flux tower
     - Tower-specific
     - Actual measurement height

Data Preparation Tips
---------------------

**Gap Filling**

If your data has gaps, you must fill them before use. SuPy provides :func:`~supy.util.fill_gap_all` for automatic gap filling using neighbouring time periods. Common approaches:

- Use :func:`~supy.util.fill_gap_all` for automated filling from similar days
- Linear interpolation for short gaps (< 2 hours)
- Use data from nearby stations
- Use reanalysis data (ERA5 - see section above)

**Quality Control**

Check your data for:

- Unrealistic values (e.g., negative radiation during daytime)
- Sudden jumps or spikes
- Extended constant values
- Values outside physical limits

**Common Issues**

- **"Division by zero"**: Wind speed below the minimum valid value in
  :ref:`df_forcing_var`
- **"Negative radiation"**: Check ``kdown`` is always :math:`\geq 0`
- **"Time mismatch"**: Ensure timestamps match the declared reference and
  the :ref:`interval-end convention <timestamp_convention>`
- **"Missing data"**: Gap-fill baseline and active conditional inputs. Use
  ``-999`` only for optional or inactive conditional fields, never blanks or
  ``NaN``

.. _forcing_validation_example:

Validating Forcing Data
-----------------------

SuPy provides ``supy.check_forcing()`` to validate loaded forcing data before running simulations. The validation performs four main checks:

1. **Column completeness**: Verifies all expected columns are present
2. **Timestamp validity**: Checks for proper DatetimeIndex, no duplicates, monotonic increasing
3. **Physical ranges**: Validates values are within physically plausible ranges
4. **Physics-specific requirements**: Applies the generated
   :ref:`df_forcing_requirements` rules for the selected model physics options
   (only when the physics options are passed as ``physics=``)

**Variable contract and enforced ranges**

The registry-derived :ref:`df_forcing_var` is authoritative for
canonical names, input units, enforced ranges, requiredness, interval basis,
and missing-value policy.

**Usage**

Basic validation from Python:

.. code-block:: python

   import supy as sp

   # Load forcing data at the file's own resolution (tstep_mod=None skips
   # resampling); pressure is returned in hPa, the in-memory unit.
   # Replace the path below with your forcing file (for example,
   # my_site/Kc_2012_data_60.txt created by `suews init my_site`).
   df_forcing = sp.util.read_forcing(
       "my_site/Kc_2012_data_60.txt", tstep_mod=None
   )

   # Validate: returns a list of issues, or None when every check passes
   issues = sp.check_forcing(df_forcing, fix=False)

   if issues:
       print(f"Found {len(issues)} validation issues:")
       for issue in issues:
           print(f"  - {issue}")
   else:
       print("Validation passed!")

**Automatic Validation**

When using ``suews validate``, forcing data validation runs automatically:

.. code-block:: bash

   # Validates configuration AND forcing data
   suews validate my_site/sample_config.yml

   # Skip forcing validation if needed
   suews validate --forcing off my_site/sample_config.yml

A configuration whose ``forcing.file`` is set explicitly to ``null`` is
validated without a forcing file and reports a warning instead (see
:ref:`forcing_runtime`).

An abridged validation report showing forcing issues:

.. code-block:: text

   ## ACTION NEEDED
   - Found (2) forcing data validation error(s):
   -- In 'Kc_2020_data_60.txt': Wind speed (`U`) must be >= 0.01 m/s
      to avoid division by zero errors in atmospheric calculations.
      3 values below 0.01 m/s found at line(s): [45, 127, 890]
   -- In 'Kc_2020_data_60.txt': `kdown` should be between [0, 1400]
      but 12 outliers are found at line(s): [156, 234, 567, ...]

For comprehensive quality control, combine ``supy.check_forcing()`` with visual inspection of time series plots.

Observed liquid soil water
--------------------------

Since forcing contract ``2.0.0``, ``sm`` (column 20 in the historical order)
holds the instantaneous liquid-water content in ``kg m-2`` over the
non-water footprint. The CF
quantity ``mass_content_of_water_in_soil_layer`` includes all phases; this
input deliberately includes liquid water only. A point probe must first be
assigned a representative whole-store layer by the data provider.

Set ``model.physics.soil_moisture: observed`` and provide
``soil_observation.layer_top: 0`` and ``layer_depth`` in metres. Every
positive-area non-water surface must have the same soil depth as this layer,
and a finite ``soil_field_capacity`` in ``m3 m-3``. Water and zero-area
surfaces do not contribute. Modelled mode needs none of this metadata.

For non-water fractions :math:`f_i`, let :math:`F=\sum_i f_i`,
:math:`FC=\sum_i f_i 1000\theta_{fc,i}d_i/F` and
:math:`C=\sum_i f_i C_i/F`, with depths :math:`d_i` in metres and
available water capacities :math:`C_i` in ``kg m-2``. The kernel deficit is
:math:`D=\min(C,\max(0,FC-sm))` in mm, using the fixed liquid-water
convention ``1 kg m-2 = 1 mm``. Field-capacity content must be at least AWC,
so the implied wilting reference is non-negative.

SuPy interpolates content linearly between adjacent valid observations before
clamping the deficit. It neither bridges missing observations nor extrapolates
beyond their coverage. Observed runs require every model timestamp, including
when general input checking is disabled. Negative content and infinities fail;
NaN and ``-999`` represent missing observations. Modelled mode permits missing
content. Values above field capacity or below the wilting reference are retained
with warnings stating the count, first timestamp and maximum excess. Only the
derived deficit is clamped. Shared observed forcing requires matching layer
bounds, effective AWC and field capacity across grids.

Use :func:`supy.util.soil_moisture_to_content` for explicit preprocessing:

.. code-block:: python

   from supy.util import soil_moisture_to_content

   # Both routes give 50 kg m-2 over a 0.2 m layer.
   sm = soil_moisture_to_content([0.25], source_unit="m3 m-3", layer_depth=0.2)
   sm = soil_moisture_to_content(
       [0.20], source_unit="kg kg-1", layer_depth=0.2, bulk_density=1250,
   )
   # Fine-earth volume basis gives 40 kg m-2; the correction is applied once.
   sm = soil_moisture_to_content(
       [0.25], source_unit="m3 m-3", layer_depth=0.2,
       volume_basis="fine_earth", soil_not_rocks=0.8,
   )

The helper also accepts liquid water-equivalent ``mm``. Density is dry bulk
density in ``kg m-3``, never particle or wet density. Keep the returned Series
attributes (units, phase and layer bounds) with the configuration provenance;
a text column alone does not record layer geometry. No per-field YAML unit
overrides are accepted. ``soil_moisture`` is an accessor alias for ``sm``.

Legacy ``xsmd`` and ``smd`` columns that carry values are refused; simply
renaming populated old columns is not a conversion. An ``xsmd`` column that is
entirely missing (``-999``), the placeholder most existing forcing files carry,
is still read as missing ``sm`` for modelled soil moisture, with a deprecation
warning; observed runs refuse it. This allowance will be withdrawn from forcing
contract 3.0.0, so rename the header to ``sm`` or run the converter. Sensor saturation capacity is retired; deficit now
uses the configured model soil-store capacity and field-capacity reference.
Positional imports require ``source_contract="2.0.0"``. The direct Rust file
runner refuses populated ``sm`` until it can prepare deficits with site
metadata; use :class:`~supy.SUEWSSimulation` for observed runs.

.. _units_migration_observed_soil:

Converting legacy observed soil moisture
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

A configuration with observed soil moisture (legacy method 1, volumetric, or
2, gravimetric) cannot be upgraded on its own: the YAML and its ``xsmd``
forcing are converted together in one step that writes a new YAML, a new
forcing file and a JSON manifest, without modifying the inputs.

1. **Add ``soil_field_capacity`` to the YAML.** Every non-water land-cover
   surface with a positive fraction needs
   ``land_cover.<surface>.soil_field_capacity`` in |m^3| |m^-3|, such that
   :math:`1000\,\theta_{fc}\,d \ge C`, with :math:`d` the surface's
   ``soil_depth`` (in mm) converted to metres and :math:`C` its
   ``soil_store_capacity`` in kg |m^-2|. When missing or too small, the
   converter reports each surface and the smallest valid value.

2. **Fill gaps in the observed series.** The converter checks every row of the
   forcing file regardless of ``start_time`` and ``end_time``: any missing
   value (``-999`` or ``NaN``) in ``xsmd`` is refused. Fill gaps before
   conversion (recording how they were filled) or trim the forcing file to a
   period with complete observations and set the run bounds inside it.

3. **Convert, first with ``--dry-run``:**

   .. code-block:: bash

      suews convert -i config.yml -o new/config.yml \
          --forcing forcing.txt --forcing-output new/forcing.txt \
          --manifest new/conversion.json \
          --layer-top 0 --layer-depth 0.35 --dry-run

   ``--layer-depth`` is the represented soil layer in metres and must equal
   the ``soil_depth`` of every contributing surface converted from mm to
   metres (for example ``0.35`` for 350 mm); ``--layer-top`` is ``0``. The
   legacy ``depth`` is treated as the sensor installation depth and replaced
   by ``--layer-depth`` unless ``--legacy-depth-is-thickness`` confirms it was
   the layer thickness. With the ambiguous ``observed`` selector add
   ``--source-unit 'm3 m-3'`` or ``--source-unit 'kg kg-1'``; for a headerless
   forcing file add ``--source-contract`` (``1.0.0``, ``1.1.0`` or ``1.2.0``).
   Repeat without ``--dry-run`` to write the files.

4. **Run inside the observed period.** Observed ``sm`` is interpolated only
   between valid observations and never extrapolated; start the run at or
   after the first observation.

See Also
--------

- :ref:`df_forcing_var` - Canonical variables, units, ranges, and conditions
- `Data interface versioning <https://github.com/UMEP-dev/SUEWS/blob/master/dev-ref/schema/data_interface_versioning.rst>`_ - Versioned forcing and output data contracts in ``dev-ref/``
- Machine-readable forcing contract export via ``suews contracts export forcing`` and published artefacts at `https://suews.io/contracts/forcing/ <https://suews.io/contracts/forcing/>`_
- :doc:`/inputs/yaml/index` - YAML configuration including forcing file specification
- :doc:`/inputs/yaml/validation` - Complete validation system documentation
- :doc:`/troubleshooting` - Common forcing data issues and solutions
