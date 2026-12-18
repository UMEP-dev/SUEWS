:doc-source: hand-written

.. _output_files:

Output Files
============

SUEWS (Surface Urban Energy and Water Balance Scheme) produces output data
documenting the simulation results, including energy balance, water balance,
meteorological variables, and model diagnostics.

Output is configured in the ``model.control.output`` block of the YAML
configuration: format, frequency, groups, directory, timestamp reference and
streaming. The generated :ref:`OutputControl reference <outputcontrol>` lists
every field with its allowed values and default; this page explains how the
settings behave.

Output variables are organised in groups. For text output and streamed
Parquet output, ``SUEWS`` and ``DailyState`` are saved by default; ``snow``,
``RSL``, ``BL``, ``ESTM`` and ``debug`` can be added to ``groups``. ``BEERS``,
``EHC``, ``NHood``, ``SPARTACUS`` and ``STEBBS`` are provisional: their
variables may change between releases, and naming one in ``groups`` stops the
save with an error unless ``include_provisional: true`` is also set. The
deprecated non-streaming Parquet output ignores ``groups`` and holds every
group. Every variable in every group is listed in the generated
:doc:`variables/index`.

With ordinary OHM (storage heat method 1), the ``SUEWS`` group retains all
seven ``Ts_*_dyohm`` columns, but their values are missing because OHM skips
the DyOHM temperature calculation. The kernel and text files use ``-999``,
SuPy DataFrames use ``NaN`` and Parquet files use null. Surface temperatures
remain available in the columns without the ``_dyohm`` suffix, such as
``Ts_Paved`` and ``Ts_Bldgs``.

For automated tooling, machine-readable output contract artefacts can be
inspected or exported locally with ``suews contracts info output`` and
``suews contracts export output``, or retrieved from the published static
artefacts at `https://suews.io/contracts/output/ <https://suews.io/contracts/output/>`_
(build packaged releases locally with ``make contracts-site``; see
`data interface versioning <https://github.com/UMEP-dev/SUEWS/blob/master/dev-ref/schema/data_interface_versioning.rst>`_).

.. toctree::
   :maxdepth: 1
   :caption: Output Formats

   text_format
   parquet_format

.. toctree::
   :maxdepth: 1
   :caption: Variable Reference

   variables/index


Requested output units
----------------------

Use :meth:`~supy.SUEWSOutput.to_units` after a run to obtain output in other
units without changing the model state or the original output:

.. code-block:: python

   from supy import SUEWSSimulation

   sim = SUEWSSimulation.from_sample_data()
   output = sim.run()
   converted = output.to_units(units={"QE": "kW m-2", "T2": "K"})
   converted.save("output")

The same ``units=`` mapping can be supplied to
:meth:`~supy.SUEWSOutput.save` or :meth:`~supy.SUEWSSimulation.save` to convert
only the saved output. All these paths use the shared output boundary and
:func:`~supy.units.convert`, once per column. Temperature values use affine
conversion; quantities marked ``temperature: difference`` use scale only.
Unit strings must parse with :func:`~supy.units.parse_unit`. Incompatible units,
unknown or unitless variables, and ambiguous names raise an error; use a
``(group, variable)`` key to disambiguate a name.

The units accessor, text JSON sidecars and Parquet field metadata report the
unit actually written, including when converted output is saved again or
resampled. Omitting ``units`` preserves the original values. Files already
streamed to disk cannot be converted by a later ``save`` call; retain the
output in memory when requesting units through these public methods.
Saving Parquet output after an in-memory run is deprecated (see
:ref:`parquet_output_format`). Upgrade notes across forcing and output
contracts are summarised in :ref:`units_migration_guide`.

.. _output_water_flux_units:

Water fluxes, resampling and units metadata
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

From output contract ``2.0.0`` onwards, saved text and Parquet output writes
every water flux (71 variables across ``SUEWS``, ``snow`` and ``debug``:
``Rain``, ``Irr``, ``Evap``, ``RO``, ``TotCh``, ``SurfCh``, ``Drainage``,
``FlowCh``, ``AddWater``, ``ROSoil``, ``ROPipe``, ``ROImp``, ``ROVeg``,
``ROWater``, ``WUInt``, ``WUEveTr``, ``WUDecTr``, ``WUGrass``, ``MeltWater``,
``SnowCh``, ``SnowRPaved``, ``SnowRBldgs``, per-surface ``Mw_*``, ``RainSn_*``,
``frMelt_*``, ``wu_*``, ``ev0_*``, ``ev_*`` and ``drain_*``) as the
interval-mean rate in kg |m^-2| |s^-1| rather than mm per output interval.
Text output writes these columns in scientific notation so light rain does not
round to zero. Water stores, deficits and snow water equivalent (such as
``SMD`` and ``State``) keep their numeric values with CF unit ``kg m-2``
(1 kg |m^-2| = 1 mm).

To recover the amount in mm per saved interval from a saved file, multiply by
the interval length in seconds, or request a depth rate when saving:

.. code-block:: python

   import pandas as pd

   df = pd.read_csv("KCL1_2012_SUEWS_60.txt", sep=r"\s+")
   rain_mm = df["Rain"] * 3600  # kg m-2 s-1 times 3600 s gives mm per hour

   # Or save directly as a depth rate (amount units such as "mm" are refused):
   output = sim.run()
   output.save("output", units={"Rain": "mm h-1"})

**In-memory output and resampling.** The DataFrame returned by
:meth:`~supy.SUEWSSimulation.run` (``output.df``) keeps native per-timestep
amounts in ``mm``, and ``output.units`` reports the unit actually held.
Resampling sums accumulated water (including ``MeltWater``, ``frMelt_*`` and
debug water fluxes) and :meth:`~supy.SUEWSOutput.to_units` converts water
fluxes to rate units (``mm h-1``, ``mm d-1``, ``kg m-2 s-1``):

.. code-block:: python

   output = sim.run()
   output.units[("SUEWS", "Rain")]             # "mm" (per model timestep)
   hourly = output.resample("h")               # mm per hour, summed
   rates = hourly.to_units({"Rain": "mm h-1"}) # mm h-1, interval mean

**DailyState water totals.** ``P_day`` and daily water-use totals
(``WU_<veg>_total``, ``WU_<veg>_auto`` and ``WU_<veg>_manual`` for ``EveTr``,
``DecTr`` and ``Grass``, and the deprecated ``WU_EveTr1-3``, ``WU_DecTr1-3``
and ``WU_Grass1-3``, where 1, 2 and 3 are total, automatic and manual) remain
daily totals in mm
(accepting amount units such as ``mm`` or ``kg m-2`` and refusing rate units),
carrying ``time: sum`` metadata with ``daily_coverage_s`` in text sidecars.
When resampled across multiple days (for example ``output.resample("ME")``),
these totals sum rather than taking the last day's value.

**Calendar periods and partial intervals.** Output can be resampled to fixed
or calendar frequencies (``"W"``, ``"MS"``, ``"ME"``, ``"YE"``) using the same
``closed="right", label="right"`` rule across all groups (see
:ref:`timestamp_convention`). Trailing partial bins are retained and rates are
divided by actual covered seconds. Fixed-frequency resampled output can be
saved directly (except ``DailyState`` resampled beyond one day); calendar-resampled
output cannot be saved to fixed-interval SUEWS files; write ``monthly.df`` with
pandas instead.

**Self-describing units metadata.** Each text output file ``<file>`` has a
``<file>.units.json`` sidecar. Read ``output_contract_version`` from that
sidecar to identify the contract used for the file. When SuPy re-saves
DailyState data containing ``HDD1_h`` or ``HDD2_c``, it omits this key from
both the text sidecar and the Parquet file's Arrow schema metadata.
These historical names alone cannot identify the original contract version.

Each entry in ``columns`` for a recognised variable gives its ``units``,
``description`` and CF ``cell_methods``, plus ``interval`` when known.
The optional ``units_metadata`` key distinguishes temperatures on a scale
from temperature differences. Its value for ``T2`` is ``temperature: on_scale``.
``Rain`` has no ``units_metadata`` key.
Parquet stores file and column metadata in the Arrow schema and fields.
In memory, ``output.units.metadata`` describes the columns in their current units.

The example below uses hourly output saved with the default units for ``Rain``.

.. code-block:: python

   import json

   with open("KCL1_2012_SUEWS_60.txt.units.json", encoding="utf-8") as f:
       meta = json.load(f)
   print(meta.get("output_contract_version"))  # None if the key is absent
   rain = meta["columns"]["Rain"]
   print(rain["units"])               # kg m-2 s-1
   print(rain["cell_methods"])        # time: mean (interval: 1 hour)
   print("units_metadata" in rain)    # False


.. _output_daily_degree_days:

Daily heating and cooling degree days
-------------------------------------

Output contract ``8.0.0-dev.1`` (heading for ``8.0.0``) replaces
``DailyState.HDD1_h`` and ``DailyState.HDD2_c`` in place with ``HDD_daily``
and ``CDD_daily``. Historical ``HDD1_h`` and ``HDD2_c`` held daily mean
positive temperature departures expressed as ``degC`` differences (numerically
equivalent to ``K``) with ``LAST`` aggregation. The new columns hold daily
degree-day amounts in ``K d`` with ``SUM`` aggregation. At every step
:math:`i`, departures are clipped at zero against that day's heating or cooling
base before multiplying by the step duration in days and summing:

.. math::

   \mathrm{HDD}_{d} &= \sum_{i\in d} \max(T_{h,i}-T_i,0)\,\Delta t_i / 86400 \\
   \mathrm{CDD}_{d} &= \sum_{i\in d} \max(T_i-T_{c,i},0)\,\Delta t_i / 86400

Here :math:`\Delta t_i` is in seconds, and :math:`T_{h,i}` and :math:`T_{c,i}`
are the configured heating and cooling bases. At a cold start, :math:`T_i`
is the forcing air temperature. With the roughness sublayer disabled,
every step uses the forcing. Otherwise DailyState runs before the new
temperature profile is calculated, so subsequent steps use the preceding
step's ``T2`` (basic) or ``T_10`` (detailed). This includes the first step
after a checkpoint restart.

A day split equally between 14 and 22 degC at an 18 degC base
therefore gives 2 K d heating and 2 K d cooling, although its mean
temperature equals the base.

A constant 4 K departure over a full day gives 4 K d. Over a half-day
(144 five-minute steps, 12:05 through the closing midnight) it gives
2 K d. A single five-minute closing step gives 1/72 K d. Full-day values
for active terms are numerically unchanged. The conversion uses the same step
count as the model, including offset grids whose day closes at 23:57. Column count,
positions, closing timestamps and missing rows between closes are unchanged.
A run ending before its daily close emits no amount for that unfinished day.

Heating is active for configured emissions heat sub-methods 1--6. Cooling
is active for 2, 3, 5 and 6. The same sub-methods apply to CO2-enabled
emissions configurations. Observed heat and STEBBS heat have neither term
active. An inactive term is missing, whereas an active term with no positive
departure is zero. Missing values appear as NaN in memory, ``-999`` in
text and null in Parquet.

The new columns carry ``temperature: difference`` and ``time: sum`` metadata.
Resampling sums valid daily amounts. An entirely missing bin stays missing.
The interval is described as ``covered day``, with represented seconds in
``daily_coverage_s`` (text sidecars) or ``supy_output_daily_coverage_s``
(DataFrame and Parquet attrs), including partial days with zero or non-zero
amounts. After a checkpoint restart, the coverage includes the steps
already accumulated that day. Multi-day DailyState aggregates retain the
existing save restriction.

The twelve internal ``hdd_id`` slots and J11 heat calculation remain
unchanged. Working slots ``HDD_id(1:2)`` accumulate departures and become
means at day close; saved slots ``HDD_id(7:8)`` hold the latest saved daily
mean departures in K (including steps that contributed zero) read by J11
with ``qf_c`` for heating and ``qf_b`` for cooling. Each coefficient is a heat
flux per kelvin per unit population density. Only the two output values in
``DailyStateLine(1:2)`` are multiplied by the fraction of a day covered.

Migration from historical output
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Released contract bundles through ``7.0.0`` stay unchanged. Update explicit
lookups to ``output.get_variable("HDD_daily", group="DailyState")`` and
``output.get_variable("CDD_daily", group="DailyState")`` for new output.
Requesting ``HDD1_h`` or ``HDD2_c`` on output that no longer carries them
raises an error naming the replacement and noting the change in quantity,
units and aggregation (``supy.data_model.output.former_names``).

Historical output that still carries ``HDD1_h`` or ``HDD2_c`` remains readable
under its original names without deprecation warnings or implicit conversion.
Those columns retain their original names, mean units (``degC`` difference)
and last-record resampling behaviour. When writing historical mean columns
again, SuPy omits ``output_contract_version`` from that table's metadata,
because the names alone cannot identify the version that produced the data.

Converting a historical mean requires both independently verified represented
seconds and the original emissions configuration. Earlier output recorded
inactive degree-day terms as ``0``, so a historical zero alone cannot establish
genuine active zero demand; restore inactive terms to missing before
converting active days by multiplying the mean in K by covered seconds divided
by 86400. A daily timestamp, file cadence or non-zero value alone does not
establish coverage. SuPy does not infer coverage or term activation for
old-name records, or convert K to K d through ``to_units``. Keep unknown
coverage unknown and retain the source version. The archived
``legacy_csv/SSss_DailyState.csv`` reference describes historical output.


Restart Checkpoint
------------------

{site}_SUEWS_checkpoint.json
~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Object-oriented SUEWS runs save ``{site}_SUEWS_checkpoint.json`` as the
preferred typed restart artefact for continuation runs via
:meth:`~supy.SUEWSSimulation.from_checkpoint`. For the checkpoint structure,
schema version compatibility (v4), continuity tolerance (``1e-12``), and legacy
``df_state`` compatibility notes, see :ref:`suews_checkpoint` in
:doc:`/api/io-data-structures`.


.. _output_stream_chunk:

Streaming Long Runs to Disk
---------------------------

A run keeps its whole output in memory until it is saved, so memory grows with
the length of the run and the number of grids. For long runs, set
``stream_chunk`` in the output block to a number of days (1 to 366); 30 (about
a month) or 366 (a calendar year) are good choices:

.. code-block:: yaml

   model:
     control:
       output:
         format: txt
         freq: 3600
         stream_chunk: 30

``suews run`` and :meth:`~supy.SUEWSSimulation.run` then go through each
calendar year in consecutive chunks of up to that many days, each starting at
00:00 plus one model timestep. After each chunk its rows are written by the
same code as :meth:`~supy.SUEWSSimulation.save`, into the usual files (one per
grid, group and year, which later chunks extend), and the chunk is dropped
before the next one runs. Only the groups listed in ``groups`` (default
``SUEWS`` and ``DailyState``) are kept from each chunk; provisional groups
also need ``include_provisional: true``. The files are
byte-identical to those of a run saved whole, for any chunk length. Streaming
needs an output frequency that divides one day and output timestamps on the
forcing clock (``timestamp_reference`` of ``follow`` or the forcing's own
reference); ``chunk_day`` is ignored. The log names the output folder at the
start and reports each chunk as it is written.

With ``format: parquet`` the output is a folder, at the path where a run saved
whole writes its one Parquet file (for example ``KCL_SUEWS_output.parquet/``),
holding one file per chunk named by calendar year and chunk within it
(``part-2012-001.parquet``, ``part-2012-002.parquet``, ...). Each file is
written under a hidden temporary name and then renamed, so it is either whole
or absent. The metadata file is written beside the folder when the run ends.
Read the folder back as one frame with ``pandas.read_parquet(folder)``; its rows
come chunk by chunk, so sort them by grid and time with ``.sort_index()``.
Completed Parquet folders preserve partial-bin coverage from all parts in the first part's schema, which folder readers use.
Completion atomically rewrites the first chunk once to attach this combined metadata, keeping memory bounded by one chunk.
Each part also retains its own coverage metadata.
Only SuPy-owned output attributes are persisted; arbitrary user DataFrame attributes are excluded.

Compared with ``run()`` followed by ``save(format="parquet")``:

- It holds only the groups listed in ``groups``. Parquet saved after a run that
  was not streamed ignores ``groups`` and holds every group the model writes.
- Every group, ``DailyState`` included, is resampled using the same
  ``closed="right", label="right"`` rule and holds the exact same rows and
  values as a run saved whole (for the chosen groups), with day ``D``'s
  ``DailyState`` labelled ``D+1 00:00`` at hourly and daily frequencies and
  aligned on the same row as ``SUEWS``. At the native model timestep
  (``freq == tstep``), neither streamed nor unstreamed Parquet resamples
  ``DailyState``; on midnight-aligned grids the kernel emits day ``D``'s row
  directly on ``D+1 00:00`` (matching the daily ``86400 s`` text file).
- The values keep full double (float64) precision, where text files carry four
  decimal places (water-rate columns are written in exponent notation with ten
  decimal places). Prefer Parquet for streamed runs whose output will be read
  back for analysis.

The output returned to Python holds no rows: read the written files back, for
example with ``pandas.read_csv(path, sep=r"\s+")`` for text or
``pandas.read_parquet(folder)`` for Parquet. The checkpoint file is
replaced at the end of every calendar year. A run that stops part-way can
continue from it: load the checkpoint with
:meth:`~supy.SUEWSSimulation.from_checkpoint` and run from one model timestep
after its ``last_timestamp``. The resumed run starts again from the beginning
of the year it stopped in and rewrites that year's files: in each file it
writes, it keeps the rows up to the checkpoint and replaces everything after
(a file whose header is missing or cut short is written anew), so it ends with
the files of an uninterrupted run, and resuming again from the same checkpoint
gives the same files. With Parquet, the part files of the completed years are
kept as they are, the part files of the years after the checkpoint (chosen by
the year in their names) are deleted and written again, and the temporary file
of a write the interruption cut short is removed. A checkpoint inside a year,
such as the one a completed run writes at its end, is refused when part files
of that year exist, since their names do not show which rows precede it: write
a run continued from such a checkpoint to another folder. A streamed
run that starts afresh, not from a checkpoint, first removes the checkpoint and
``provenance.json`` a previous run left in the output folder (and, for Parquet,
its part files, or its output file saved whole, and its metadata file), so a
failure before its first year end leaves no checkpoint of another run to resume
from.

Limitations:

- Peak memory is about one chunk of the model's full output, every output
  group included, because the model computes all groups for the chunk before
  the unsaved ones are dropped. A run no longer than one chunk therefore gains
  nothing and can peak slightly higher than a run saved whole; the gain grows
  with run length and grid count. As an indication only (peaks depend on the
  machine and the SuPy version), a ten-year run of eight grids at a 5-minute
  timestep saving ``SUEWS`` and ``DailyState`` hourly peaked at about 2.3 GB
  with ``stream_chunk: 30`` and 11 GB with ``stream_chunk: 366``, against
  92 GB for a run saved whole. A one-year single-grid run peaked at 1.5 GB with
  ``stream_chunk: 366``, as when saved whole, and at 0.4 GB with 30. Written
  as Parquet, the ten-year eight-grid run peaked at 2.2 GB with
  ``stream_chunk: 30`` and 11 GB with 366, against 115 GB for a run saved
  whole as Parquet (224 s and 191 s against 587 s); with one grid, at 1.0 GB
  and 2.1 GB against 15 GB.
- The output exists only on disk. Values read back from the text files carry
  the saved text precision, not the full double precision a run kept in memory
  holds; Parquet keeps it.
- Groups not listed in ``groups`` are not kept at all; to analyse another group,
  list it in ``groups`` before the run.


Run Provenance
--------------

provenance.json
~~~~~~~~~~~~~~~

A save through ``suews run <config.yml>`` or
:meth:`~supy.SUEWSSimulation.save` writes a small ``provenance.json`` next to
the output files (``SUEWSOutput.save`` on its own does not). It records what a saved
run directory was produced from, so the run can be audited or compared later
without the original session:

- ``config`` and ``forcing``: the configuration and forcing files by file
  name, size and SHA-256 content hash, plus the configuration schema
  version, site names and grid IDs. Directories and absolute paths are never
  written, so the file can be shared as it is. In-memory inputs are recorded
  as ``"source": "in-memory"``. Each block also carries ``effective_sha256``,
  a hash of the configuration and of the model-ready forcing frame exactly as
  the kernel received them; it differs from the source-file hash whenever the
  loader resampled or converted the file, or the inputs were edited in
  memory. All identities are captured at ``run()`` time, so replacing inputs
  afterwards without rerunning does not relabel the saved output.
- ``supy_version`` and ``git_commit``: the SuPy build that ran.
- ``period``: the requested start and end (explicit ``run()`` arguments or the
  configuration's ``start_time`` / ``end_time``), the period actually
  simulated with its number of timesteps, and the model timestep in seconds.
  Comparing ``requested`` with ``actual`` shows whether a request was clipped
  to the available forcing; ``clipped`` and ``policy`` carry the verdict of
  the period-coverage check when it ran, and are ``null`` otherwise.
- ``timestamps``: the labelling convention (``interval_end``; timestamps mark
  the end of each interval, see :ref:`timestamp_convention`) and the forcing
  and output ``timestamp_reference`` settings.
- ``run``: interface (``cli`` or ``python``), the ``suews run`` command line
  when applicable, wall-clock start and end, ``n_jobs``, ``chunk_day``,
  whether the run continued from a checkpoint and, for a streamed run,
  ``stream_chunk``.
- ``output``: format, output frequency, the files written and the checkpoint
  file name.

``suews diagnose`` checks for this file (``provenance_present``), and the MCP
resource ``suews://runs/{run_id}/provenance`` returns its content. A
top-level ``format_version`` (currently ``1``) identifies the layout.


.. _output_temporal_information:

Temporal Information
--------------------

.. note::

   Temporal information in output files (``iy``, ``id``, ``it``, ``imin``)
   follows the configured forcing timestamp reference (see :ref:`met_forcing`):
   local standard time by default, or UTC when ``timestamp_reference: utc``.
   It indicates the **ending timestamp** of each period.
   ``model.control.output.timestamp_reference`` can relabel saved output on
   another clock (see :ref:`output_saved_timestamp_reference`).

   For example, for hourly data, ``2021-09-12 13:00`` indicates a record for
   the left-open, right-closed period ``(2021-09-12 12:00, 2021-09-12 13:00]``,
   covering model steps ending after 12:00 and up to and including 13:00.

   ``DailyState`` follows the same end-of-period rule (day ``D`` accumulates
   over ``(D 00:00, D+1 00:00]`` and is labelled ``D+1 00:00`` at native
   midnight-aligned, hourly, and daily frequencies, matching ``SUEWS``). See
   :ref:`timestamp_convention` and :ref:`output-dailystate` for details.

.. _output_saved_timestamp_reference:

Saved Timestamp Reference
-------------------------

Saved output follows the configured forcing clock by default (see
:ref:`Temporal Information <output_temporal_information>` above). To relabel the
saved timestamps without changing simulated values, set
``model.control.output.timestamp_reference``:

.. code-block:: yaml

   model:
     control:
       forcing:
         timestamp_reference: utc
       output:
         timestamp_reference: local_standard_time

The supported output values are:

- ``follow``: keep the forcing clock (default);
- ``utc``: label saved output in UTC;
- ``local_standard_time``: label saved output in the site's fixed-offset local
  standard time;
- ``daylight``: label saved output in local daylight time, adding one hour to
  local standard time inside the configured ``startdls`` / ``enddls`` window.

``daylight`` requires both DLS boundaries. Relabelling is presentation-only: it
does not change forcing interpretation, daily boundaries, model timesteps,
fluxes, or state values. Explicit ``utc``, ``local_standard_time``, and
``daylight`` selections add ``_UTC``, ``_STANDARD``, or ``_DAYLIGHT`` to saved
output filenames. ``follow`` retains the existing filenames.

.. _outputs_ehc:

EHC coupling and heat diagnostics
---------------------------------

SUEWS uses implicit surface coupling by default when ``model.physics.storage_heat`` selects EHC (``ehc``, method 5).
Surface temperatures and material-layer temperatures are solved together with backward Euler time stepping, except for water on the SPARTACUS facet route, which retains Crank--Nicolson conduction and a relaxed surface-temperature update.
Other storage heat methods ignore the EHC coupling selectors.

To retain the legacy explicit EHC coupling and boundary treatment, set ``model.physics.ehc_surface_coupling: explicit``.
Four additional optional ``model.physics`` fields apply only to implicit EHC (defaults in brackets; see :ref:`schema_dev18_ehc_implicit` and the generated :ref:`ModelPhysics reference <modelphysics>`):

- ``control_ehc_stability`` (``off``): retains the ordinary stability iteration; ``relax`` and ``secant`` opt into late-pass acceleration followed by an undamped verification pass.
- ``control_ehc_initial_profile`` (``true``): prepares fresh roof/wall profiles in thermal-resistance coordinates, replacing configured roof/wall ``initial_states`` temperatures (set ``false`` to keep configured temperatures; :meth:`~supy.SUEWSSimulation.from_state` preserves supplied layer temperatures).
- ``resistance_ehc_indoor_roof`` (``0.10`` |m^2| K |W^-1|) and ``resistance_ehc_indoor_wall`` (``0.13`` |m^2| K |W^-1|): indoor surface resistances including radiative and convective exchange; ``0`` recovers the bare indoor boundary.

Deep-soil temperatures follow the annual thermal wave from ``properties.stebbs.temperature_air_annual_mean`` and ``properties.stebbs.temperature_air_month_mean_diffmax`` (defaulting to 10 degrees C and 10 K when omitted), and the indoor boundary uses STEBBS indoor temperature or ``properties.stebbs.temperature_air_indoor_initial`` (20 degrees C when zero), even when STEBBS is disabled.

Output contract 2.1.0 appends seven plan-area heat diagnostics to the provisional ``EHC`` output group (see :doc:`variables/ehc`; save with ``groups: [SUEWS, EHC]`` and ``include_provisional: true``): ``dUdt_EHC``, ``QBot_EHC``, ``QIndoor_EHC``, ``QF_Bldg``, ``QF_Air``, ``T_Indoor_EHC``, and ``T_Deep_EHC``.
``QBot_EHC`` is positive towards deep soil or indoors, ``QIndoor_EHC`` is heat conducted from indoors into the building envelope or shared-slab building branch, and ``QF_Air`` is ``QF - QIndoor_EHC`` (so :math:`Q^* + Q_F = Q_H + Q_E + Q_S` stays closed; ``QF_Air`` can be negative when ``QIndoor_EHC > QF``).
