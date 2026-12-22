:doc-source: hand-written

Requested output units
======================

Use :meth:`~supy.SUEWSOutput.to_units` after a run to obtain output in other
units without changing the model state or the original output:

.. code-block:: python

   from supy import SUEWSSimulation

   sim = SUEWSSimulation.from_sample_data()
   output = sim.run()
   converted = output.to_units(units={"QE": "kW m-2", "T2": "K"})
   converted.save("output")

The same ``units=`` mapping can be supplied to
:meth:`supy.SUEWSOutput.save` or :meth:`supy.SUEWSSimulation.save` to convert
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

Water fluxes and resampling
---------------------------

From output contract ``2.0.0`` onwards, saved text and Parquet output writes
every water flux (71 variables across ``SUEWS``, ``snow`` and ``debug``:
``Rain``, ``Irr``, ``Evap``, ``RO``, ``TotCh``, ``SurfCh``, ``Drainage``,
``FlowCh``, ``AddWater``, ``ROSoil``, ``ROPipe``, ``ROImp``, ``ROVeg``,
``ROWater``, ``WUInt``, ``WUEveTr``, ``WUDecTr``, ``WUGrass``, ``MeltWater``,
``SnowCh``, ``SnowRPaved``, ``SnowRBldgs``, per-surface ``Mw_*``, ``RainSn_*``,
``frMelt_*``, ``wu_*``, ``ev0_*``, ``ev_*`` and ``drain_*``) as the
interval-mean rate in kg |m^-2| |s^-1| rather than mm per output interval. Text
files hold only the groups that are selected and have data (see
:ref:`output-groups`); ``snow``, for example, needs the snow module. Text
output writes these columns in scientific notation so light rain does not round
to zero. Water stores, deficits and snow water equivalent (such as ``SMD`` and
``State``) keep their numeric values with CF unit ``kg m-2`` (1 kg |m^-2| = 1
mm).

To recover the amount in mm per saved interval from a saved file, multiply by
the interval length in seconds, or request a depth rate when saving. This
example continues from the run and the ``output`` folder above:

.. code-block:: python

   import pandas as pd

   df = pd.read_csv("output/KCL1_2012_SUEWS_60.txt", sep=r"\s+")
   rain_mm = df["Rain"] * 3600  # kg m-2 s-1 times 3600 s gives mm per hour

   # Or save directly as a depth rate (amount units such as "mm" are refused):
   output.save("output_depth_rate", units={"Rain": "mm h-1"})

**In-memory output and resampling.** The DataFrame returned by
:meth:`~supy.SUEWSSimulation.run` (``output.df``) keeps native per-timestep
amounts in ``mm``, and ``output.units`` reports the unit actually held.
Resampling sums accumulated water (including ``MeltWater``, ``frMelt_*`` and
debug water fluxes) and :meth:`~supy.SUEWSOutput.to_units` converts water
fluxes to rate units (``mm h-1``, ``mm d-1``, ``kg m-2 s-1``):

.. code-block:: python

   output.units[("SUEWS", "Rain")]             # "mm" (per model timestep)
   hourly = output.resample("h")               # mm per hour, summed
   rates = hourly.to_units({"Rain": "mm h-1"}) # mm h-1, interval mean

**DailyState water totals.** ``Rain_daily`` and daily water-use totals
(``WU_<veg>_total``, ``WU_<veg>_auto`` and ``WU_<veg>_manual`` for ``EveTr``,
``DecTr`` and ``Grass``) remain daily totals in ``mm`` with ``time: sum``.
They keep the model's raw sums, including a partial first day, and sum when
resampled; a run ending part-way through a day writes no row for that day.
Coverage is informational: ``daily_coverage_s`` in text sidecars and
``supy_output_daily_coverage_s`` in Parquet attrs never divide the totals.
Amount requests (``mm``, ``m``, ``kg m-2``) are accepted; rate units are
rejected.

**Calendar periods and partial intervals.** Output can be resampled to fixed or
calendar frequencies (``"W"``, ``"MS"``, ``"ME"``, ``"YE"``), with the same
rows for every group. A period includes the 00:00 row that closes it, so
``2012-02-01 00:00`` counts in January (see :ref:`timestamp_convention`); a
plain pandas ``resample("ME")`` counts that row in February, even with
``closed="right"``. Calendar periods carry the right-hand pandas label
(``label="right"``): January is ``2012-01-31`` for ``"ME"`` and ``2012-02-01``
for ``"MS"``. Trailing partial bins are retained and rates are divided by
actual covered seconds. Fixed-frequency resampled output can be saved directly,
unless ``DailyState`` resampled beyond one day is among the groups to save:
:meth:`~supy.SUEWSOutput.save` then stops with an error and writes no output.
For text output, leave it out with ``groups=["SUEWS"]``. Calendar-resampled
output cannot be saved to fixed-interval SUEWS files; write its DataFrame with
pandas instead:

.. code-block:: python

   monthly = output.resample("ME")    # calendar months; Rain_daily is summed
   monthly.df.to_csv("monthly.csv")

.. _output_daily_degree_days:

Daily heating and cooling degree days
-------------------------------------

``HDD_daily`` and ``CDD_daily`` in ``DailyState`` hold the heating and cooling
degree days of each day in ``K d``. At every model step, SUEWS takes how far the
air temperature :math:`T_i` is below the heating base :math:`T_h`, or above the
cooling base :math:`T_c`, counts only positive differences, and adds them up
over the day:

.. math::

   \mathrm{HDD} &= \sum_i \max(T_h - T_i, 0)\,\Delta t_i / 86400 \\
   \mathrm{CDD} &= \sum_i \max(T_i - T_c, 0)\,\Delta t_i / 86400

Here :math:`\Delta t_i` is the step length in seconds. The bases are
:input:option:`baset_heating <anthropogenicheat.baset_heating>` and
:input:option:`baset_cooling <anthropogenicheat.baset_cooling>`, each with a
working-day value (Monday to Friday) and a holiday value (Saturday and Sunday).

:input:option:`roughness_sublayer_level <modelphysics.roughness_sublayer_level>`
selects the air temperature. At ``none`` it is the forcing air temperature. At
``basic`` it is the modelled ``T2`` and at ``detailed`` the profile temperature
``T_10``, both from the previous step, so the result differs from degree days
worked out from the forcing file. The first step of a new run has no previous
step and uses the forcing air temperature.

Because the sum is taken step by step, a day can have both heating and cooling
degree days. With both bases at 18 degC, 12 hours at 14 degC followed by 12
hours at 22 degC give 2 K d of each, although the daily mean equals the base.

Degree days add up when resampled, for example to monthly totals:

.. code-block:: python

   monthly = output.resample("ME")
   print(monthly.df["DailyState"][["HDD_daily", "CDD_daily"]])

**Partial days.** A day counts only the steps that were run. A 4 K difference
gives 4 K d over a full day and 2 K d over half a day. The time covered is
recorded in ``daily_coverage_s``, as for the water totals above. A run that ends
part-way through a day writes no row for that day.

**Missing values and zeros.** Heating degree days are calculated when
:input:option:`emissions <modelphysics.emissions>` uses the ``l11``, ``j11`` or
``l11_updated`` heat method (codes whose last digit is 1 to 6), and cooling
degree days when it uses ``j11`` or ``l11_updated`` (last digit 2, 3, 5 or 6). A
term that is not calculated is missing: ``NaN`` in memory, ``-999`` in text
files and null in Parquet. Zero means that the term was calculated and no step
was below the heating base (or above the cooling base).

**Older output.** Releases up to 2026.6.5, and development versions up to output
contract ``7.0.0``, wrote ``HDD1_h`` and ``HDD2_c`` instead. These hold the mean
difference over the day in K, and resampling them keeps the last daily value.
How they were calculated and dated changed between development versions, so run
the model again rather than convert output from one of those. For output from a
release:

- For a complete day, the mean in K equals the degree days in K d, so daily
  values can be added up after one correction. The releases divided by one step
  too few: multiply their values by 287/288 for a 5-minute model timestep
  (``tstep``, not the output frequency), or by 23/24 for an hourly one.
- Corrected values still differ from a new run. The releases counted the step
  labelled 00:00 in the day that begins then, not in the day that ends. At
  ``basic`` and ``detailed`` the modelled air temperature may also have changed
  between versions.
- For a partial day, or the first day of a run, run the model again. That value
  cannot be converted.
- The releases calculated both terms whatever the ``emissions`` setting, so the
  same configuration may now give missing values.
- Each row is dated by the day itself. New output dates it 00:00 of the next day
  (see :ref:`timestamp_convention`).

Old files keep their old column names. On new output,
:meth:`~supy.SUEWSOutput.get_variable` answers an old name with an error that
names the replacement.

Units in saved output
---------------------

The output registry owns units, time operations and temperature kinds. The
serialisation annotations below sit outside the output contract catalogue and
need no independent contract release. The catalogue version is recorded as
``output_contract_version`` and the SuPy release that wrote the file as
``supy_version``.

**Text sidecars.** Every saved text output table gets a companion
``<filename>.units.json`` file. Sidecars are auxiliary files; save methods
retain their primary-file return lists. The file records
``output_contract_version``, ``supy_version``, and a ``columns`` object using
the table's column names (with surrounding whitespace padding stripped),
including date coordinates. Each known column contains
``units``, ``cell_methods`` (CF Conventions, e.g.
``time: mean (interval: 1 hour)``), ``description`` (the long registry
description), ``interval`` and, where set, ``units_metadata``. Unregistered
columns contain ``{"status": "unknown"}``; units are never guessed.

**Parquet metadata.** Parquet output carries the same strings in each data
field's Arrow metadata, and ``output_contract_version`` and ``supy_version`` in
the file schema metadata. This applies to whole files and every part of a
streamed output folder. Pandas index metadata is retained. Final-state and
run-summary Parquet files have different schemas and are not output-registry
tables.

**Intervals.** The interval comes from the writer's output frequency, after
resampling. For example, hourly ``Rain`` has ``units: kg m-2 s-1``,
``interval: 1 hour`` and ``cell_methods: time: mean (interval: 1 hour)``.
Native five-minute output uses ``5 minutes``. ``DailyState`` water totals
and degree days describe the ``covered day``; other ``DailyState`` statistics
retain ``1 day`` and point values retain ``time: point``. An interval qualifies a
time operation, not the physical unit string. When saving native-step Parquet
without model state or a stored interval attribute, the writer infers the
interval from the regular cadence of the timestamps and raises ``ValueError``
if no regular interval can be determined.

**In-memory metadata.** ``output.units[("SUEWS", "Rain")]`` returns the unit
string. The ``output.units.metadata`` mapping exposes the same CF fields,
including ``units_metadata`` for temperature kind, and is read-only at both
levels. Its interval describes the held rows (or, for streamed output without a
stored ``supy_output_interval_s`` attribute, the configured
``model.control.output.freq``, hourly when unset); a resampled output object reports its new
interval for fixed frequencies, while calendar frequencies such as ``"ME"``
and outputs without run context (or a stored interval attribute) omit
``interval`` for columns outside ``DailyState``.

To read the sidecar of the text output saved at the top of this page:

.. code-block:: python

   import json

   with open("output/KCL1_2012_SUEWS_60.txt.units.json", encoding="utf-8") as f:
       meta = json.load(f)
   meta["output_contract_version"]           # current output contract version
   meta["columns"]["Rain"]["units"]          # "kg m-2 s-1"
   meta["columns"]["Rain"]["cell_methods"]   # "time: mean (interval: 1 hour)"

Parquet output needs a run of its own, saved with ``format: parquet``: the text
run above writes none. The path below is one part of a run streamed with
``stream_chunk`` set to a number of days, 1 to 366 (see
:ref:`output_stream_chunk`). If ``stream_chunk`` is not set, the run writes one
file, ``Output/KCL_SUEWS_output.parquet``, which is read in the same way.
Writing Parquet without ``stream_chunk`` is deprecated. Data fields are named by
output group and variable:

.. code-block:: python

   import pyarrow.parquet as pq

   # "Output" is the folder set by model.control.output.dir
   schema = pq.read_schema("Output/KCL_SUEWS_output.parquet/part-2012-001.parquet")
   schema.metadata[b"output_contract_version"]
   schema.field("('SUEWS', 'Rain')").metadata  # units, cell_methods, interval, ...
