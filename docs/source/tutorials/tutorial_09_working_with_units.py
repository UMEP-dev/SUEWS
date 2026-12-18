"""
Working with units in SUEWS
===========================

Declare forcing file units, convert simulation outputs, inspect unit metadata
sidecars, and validate unit strings with ``supy.units``.

SUEWS keeps plain numbers internally and acts on units only at its Python
boundaries. This tutorial walks through those boundaries end to end using the
bundled sample dataset, with no external downloads required:

1. Write a short forcing file with alternative units (``K``, ``hPa``, and
   ``mm h-1``), reload it with ``units=``, and verify it matches the default
   in-memory forcing.
2. Run a seven-day simulation with :meth:`~supy.SUEWSSimulation.run`.
3. Inspect ``output.units`` and ``output.units.metadata``.
4. Convert outputs with ``SUEWSOutput.to_units``, plot a visual
   comparison, and inspect the generated ``.units.json`` sidecar.
5. Parse, convert, and check rejected unit spellings directly with
   ``supy.units``.

**API approach**: This tutorial uses the :class:`~supy.SUEWSSimulation` OOP
interface for loading, running, inspecting, converting, and saving. It uses
``pandas`` and ``tempfile`` only to rewrite a temporary native forcing text
file with non-default column units so the file-loading boundary can be
demonstrated without external files.

**Prerequisites**: Complete :doc:`tutorial_01_quick_start` first.
"""

import json
from pathlib import Path
import tempfile

import matplotlib.pyplot as plt
import numpy as np
import pandas as pd

from supy import SUEWSSimulation
from supy.units import UnitError, convert, parse_unit

# %%
# Load forcing data with non-default units
# ----------------------------------------
#
# When a meteorological forcing file uses units other than the defaults listed
# in :ref:`met_forcing`, pass a ``units=`` mapping when loading the file via
# :class:`~supy.SUEWSSimulation`, :meth:`~supy.SUEWSSimulation.update_config`,
# :meth:`~supy.SUEWSSimulation.update_forcing` (for file inputs),
# ``SUEWSForcing.from_file``, or ``supy.util.read_forcing``.
# The mapping applies only to that load and is never stored in YAML.
#
# To build a self-contained example, slice seven complete days from the bundled
# sample forcing, export it in the native SUEWS text format, rewrite three
# columns into alternative units (air temperature in ``K``, pressure in
# ``hPa``, and rainfall as an hourly rate in ``mm h-1``), and reload it into a
# fresh simulation with ``units=``.
#
# .. note::
#
#    Native SUEWS forcing files store pressure (``pres``) in ``kPa`` by
#    default, whereas SuPy holds pressure in ``hPa`` in memory. Rainfall and
#    water-use columns must be declared as **rates** (such as ``mm h-1``,
#    ``mm d-1``, or ``kg m-2 s-1``) whenever listed in ``units=``; leave them
#    undeclared to read per-interval amounts in ``mm``.

sim_ref = SUEWSSimulation.from_sample_data()

# Slice seven complete days using interval-end timestamps (drop the leading
# midnight row whose accumulation belongs to the preceding day).
forcing_ref = sim_ref.forcing["2012-04-20":"2012-04-27 00:00"]
if forcing_ref.index[0] == pd.Timestamp("2012-04-20 00:00:00"):
    forcing_ref = forcing_ref.iloc[1:]

interval_s = forcing_ref.timestep_seconds
print(f"Reference window: {forcing_ref.time_range[0]} to {forcing_ref.time_range[1]}")
print(f"Rows: {len(forcing_ref)}, forcing interval: {interval_s} s")

sim = SUEWSSimulation.from_sample_data()
declared_units = {"Tair": "K", "pres": "hPa", "rain": "mm h-1"}

with tempfile.TemporaryDirectory() as tmp_dir:
    tmp_path = Path(tmp_dir)
    path_default = tmp_path / "forcing_default.txt"
    path_custom = tmp_path / "forcing_custom.txt"

    # Save native SUEWS text forcing (Tair in degC, pres in kPa, rain in mm per step).
    forcing_ref.save(path_default, format="suews")

    # Rewrite Tair, pres, and rain into non-default units, preserving -999 sentinels.
    df_raw = pd.read_csv(path_default, sep="\t")
    for col, transform in (
        ("Tair", lambda s: convert(s, "degC", "K")),
        ("pres", lambda s: convert(s, "kPa", "hPa")),
        ("rain", lambda s: s * (3600.0 / interval_s)),
    ):
        values = df_raw[col].astype(float)
        valid = values.notna() & (values != -999)
        values.loc[valid] = transform(values.loc[valid])
        df_raw[col] = values
    df_raw.to_csv(path_custom, sep="\t", index=False)

    # Reload the custom-unit file through the OOP file-loading boundary.
    sim.update_forcing(path_custom, units=declared_units)

# Confirm the reloaded in-memory forcing matches the default runtime values.
print("\nMaximum absolute difference after reload (runtime units):")
for col, runtime_unit in (("Tair", "degC"), ("pres", "hPa"), ("rain", "mm")):
    ref_vals = getattr(forcing_ref, col).to_numpy()
    got_vals = getattr(sim.forcing, col).to_numpy()
    max_diff = float(np.max(np.abs(got_vals - ref_vals)))
    print(f"  {col:4s} ({runtime_unit}): {max_diff:.3e}")
    assert np.allclose(got_vals, ref_vals, rtol=1e-9, atol=1e-9), (
        f"Mismatch in {col}: max_diff={max_diff}"
    )

# %%
# Run a short simulation with converted forcing
# ---------------------------------------------
#
# Because the forcing loader already converted the declared columns into
# SUEWS runtime units, the reloaded forcing agrees numerically with the
# default-unit forcing across the checked columns, and the simulation runs as
# usual. Pass ``clip_to_forcing=True`` because the sample configuration covers the
# full year 2012 while we loaded only seven days.

output = sim.run(clip_to_forcing=True)

print(f"Simulation complete: {len(output.times)} timesteps")
print(f"Output groups: {output.groups}")

# %%
# Inspect output units and CF metadata
# ------------------------------------
#
# ``output.units`` is a read-only mapping from ``(group, variable)`` column
# keys to the unit string actually held in ``output``. In memory, interval
# water fluxes such as ``Rain`` remain per-timestep amounts in ``mm``; when
# saved to text or Parquet without an override, they are written as
# interval-mean rates in ``kg m-2 s-1`` (see :doc:`/outputs/units`).
#
# ``output.units.metadata`` holds the per-column CF metadata (``units``,
# ``cell_methods``, ``description``, and when applicable ``interval`` and
# ``units_metadata``). This is separate from ``output.metadata``, which holds
# simulation run metadata such as timing and provenance fields.

print("In-memory output units:")
for key in (("SUEWS", "QH"), ("SUEWS", "T2"), ("SUEWS", "Rain")):
    print(f"  {key}: {output.units[key]}")

print("\nPer-column CF metadata for ('SUEWS', 'Rain'):")
for field, value in output.units.metadata["SUEWS", "Rain"].items():
    print(f"  {field}: {value}")

print(f"\nTop-level output.metadata keys: {sorted(output.metadata.keys())}")

# %%
# Convert output units and compare visually
# -----------------------------------------
#
# ``SUEWSOutput.to_units`` returns a new ``SUEWSOutput`` with the requested
# columns converted, leaving the original output and model state unchanged. Here we resample the 5-minute run to hourly intervals
# (averaging ``T2`` and summing ``Rain``), then compare default and converted
# units side by side.

grid = output.grids[0]
hourly = output.resample("1h")
hourly_conv = hourly.to_units({"T2": "K", "Rain": "mm h-1"})
hourly_si_rain = hourly.to_units({"Rain": "kg m-2 s-1"})

print(f"Original hourly T2 unit:  {hourly.units['SUEWS', 'T2']}")
print(f"Converted hourly T2 unit: {hourly_conv.units['SUEWS', 'T2']}")
print(f"Converted hourly Rain unit: {hourly_conv.units['SUEWS', 'Rain']}")

t2_c = hourly.SUEWS.xs(grid, level="grid")["T2"]
t2_k = hourly_conv.SUEWS.xs(grid, level="grid")["T2"]
rain_si = hourly_si_rain.SUEWS.xs(grid, level="grid")["Rain"]
rain_mmh = hourly_conv.SUEWS.xs(grid, level="grid")["Rain"]

fig, axes = plt.subplots(2, 2, figsize=(11, 6), sharex=True)

axes[0, 0].plot(t2_c.index, t2_c.values, color="#1f77b4", linewidth=1.3)
axes[0, 0].set_ylabel(r"T2 ($^\circ$C)")
axes[0, 0].set_title("2 m air temperature (default: degC)")
axes[0, 0].grid(True, alpha=0.3)

axes[0, 1].plot(t2_k.index, t2_k.values, color="#d62728", linewidth=1.3)
axes[0, 1].set_ylabel("T2 (K)")
axes[0, 1].set_title("2 m air temperature (converted: K)")
axes[0, 1].grid(True, alpha=0.3)

axes[1, 0].bar(rain_si.index, rain_si.values, width=0.04, color="#2ca02c")
axes[1, 0].set_ylabel(r"Rain ($\mathrm{kg\ m^{-2}\ s^{-1}}$)")
axes[1, 0].set_title("Rainfall rate (SI saved default: kg m-2 s-1)")
axes[1, 0].grid(True, alpha=0.3)

axes[1, 1].bar(rain_mmh.index, rain_mmh.values, width=0.04, color="#17becf")
axes[1, 1].set_ylabel(r"Rain ($\mathrm{mm\ h^{-1}}$)")
axes[1, 1].set_title("Rainfall rate (converted: mm h-1)")
axes[1, 1].grid(True, alpha=0.3)

fig.autofmt_xdate(rotation=30)
fig.tight_layout()

# sphinx_gallery_thumbnail_number = 1

# %%
# Save outputs and inspect the units sidecar
# ------------------------------------------
#
# Passing ``units=`` to ``SUEWSOutput.save`` (or
# :meth:`~supy.SUEWSSimulation.save`) converts only the files written to disk
# while keeping the in-memory output untouched. Each saved text file receives
# a companion ``<filename>.units.json`` sidecar recording the contract version
# and the unit actually written for every column.

with tempfile.TemporaryDirectory() as tmp_dir:
    out_dir = Path(tmp_dir)
    saved_paths = output.save(
        out_dir,
        format="txt",
        freq_s=3600,
        groups=["SUEWS"],
        units={"T2": "K", "Rain": "mm h-1"},
    )
    sidecars = sorted(out_dir.glob("*.units.json"))
    print(f"Saved {len(saved_paths)} file(s); sidecar: {sidecars[0].name}")

    sidecar = json.loads(sidecars[0].read_text(encoding="utf-8"))
    snippet = {
        "output_contract_version": sidecar["output_contract_version"],
        "columns": {
            name: sidecar["columns"][name] for name in ("QH", "T2", "Rain", "Evap")
        },
    }
    print(json.dumps(snippet, indent=2))

# Notice that Evap (not listed in units=) is written in the default SI rate
# kg m-2 s-1, whereas Rain uses the requested mm h-1 and T2 uses K.

# %%
# Validate and convert unit strings directly
# ------------------------------------------
#
# ``supy.units`` exposes :func:`~supy.units.parse_unit` and
# :func:`~supy.units.convert` for checking unit strings and converting
# scalars, NumPy arrays, or pandas objects using the same strict ASCII subset
# of CF (UDUNITS-2) syntax used at the model boundaries.

w_m2 = parse_unit("W m-2")
j_m2_s = parse_unit("J m-2 s-1")
print(f"parse_unit('W m-2').dimension = {w_m2.dimension}")
print(f"Convertible to 'J m-2 s-1'? {w_m2.is_convertible(j_m2_s)}")

print("\nDirect conversions:")
print(f"  101.325 kPa -> {float(convert(101.325, 'kPa', 'hPa')):.3f} hPa")
print(f"  20.0 degC   -> {float(convert(20.0, 'degC', 'K')):.2f} K (on scale)")
print(
    "  2.0 degC    -> "
    f"{float(convert(2.0, 'degC', 'K', units_metadata='temperature: difference')):.2f} K"
    " (temperature difference)"
)

# Spellings outside the strict subset (or incompatible dimensions) raise
# UnitError with guidance on the accepted form.
print("\nRejected spellings and hints:")
for bad_unit in ("degK", "hours", "W m^-2"):
    try:
        parse_unit(bad_unit)
    except UnitError as exc:
        print(f"  {bad_unit!r} -> {exc}")

# General convert() also refuses converting length (mm) to mass per area
# (kg m-2) because their dimensions differ; liquid-water conversions
# (1 mm = 1 kg m-2) are applied only at the forcing and output boundaries.
try:
    convert(1.0, "mm", "kg m-2")
except UnitError as exc:
    print(f"  'mm' -> 'kg m-2': {exc}")

# %%
# Summary and further reading on units
# ------------------------------------
#
# This tutorial covered the main unit boundaries in SuPy:
#
# - Declare non-default forcing column units with ``units=`` when loading a
#   file (temperature in ``K``, pressure in ``hPa``, and rainfall as a rate
#   such as ``mm h-1``).
# - Inspect in-memory units via ``output.units`` and per-column CF fields via
#   ``output.units.metadata`` (distinct from run-level ``output.metadata``).
# - Convert results without mutating the original output using
#   ``SUEWSOutput.to_units``, or convert on export with ``SUEWSOutput.save``
#   and check the ``<filename>.units.json`` sidecar.
# - Validate unit strings and run elementwise conversions with
#   :func:`~supy.units.parse_unit`, :func:`~supy.units.convert`, and
#   :exc:`~supy.units.UnitError`.
#
# **Next steps:**
#
# - :doc:`/api/units` -- complete 27-symbol :data:`~supy.units.VOCABULARY`,
#   the 16 rejected-spelling hints, syntax rules, and the full ``supy.units``
#   API reference.
# - :ref:`met_forcing` -- forcing file conventions and rules for declaring
#   file units in Python.
# - :doc:`/outputs/units` -- requested output units, water-flux rates,
#   resampling, and output metadata sidecars.
