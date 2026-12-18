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

Water fluxes, resampling and units metadata
-------------------------------------------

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

**Self-describing units metadata.** Every saved text file ``<file>`` gets a
companion ``<file>.units.json`` sidecar containing ``output_contract_version``
and per-column ``units``, ``cell_methods`` (CF Conventions, e.g.
``time: mean (interval: 1 hour)``), ``description``, ``interval`` and
``units_metadata``. Parquet output stores the same fields in Arrow schema and
field metadata, and ``output.units.metadata`` exposes them in memory:

.. code-block:: python

   import json

   with open("KCL1_2012_SUEWS_60.txt.units.json", encoding="utf-8") as f:
       meta = json.load(f)
   meta["output_contract_version"]           # "3.1.0"
   meta["columns"]["Rain"]["units"]          # "kg m-2 s-1"
   meta["columns"]["Rain"]["cell_methods"]   # "time: mean (interval: 1 hour)"
