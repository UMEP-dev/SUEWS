"""Run the complete published Python quick start against an installed package.

The full sample period is part of this journey's promise. The existing short
``completed_sample_sim`` fixture cannot establish it, and an in-process shared
reference run cannot test the installed package from a clean user directory.
Only one subprocess simulation is used for all checks below. Its result stays
in memory: the documented Python block does not call ``save()``.
"""

from __future__ import annotations

import json

import pytest

pytestmark = [
    pytest.mark.physics,
    pytest.mark.core,
    pytest.mark.e2e,
    pytest.mark.contract("C-BALANCE"),
]

# Reviewed literal block from docs/source/workflow.rst, not generated API code.
# The tooling test binds this string and its surrounding prose to that guide.
QUICK_START_PYTHON = """from supy import SUEWSSimulation

# Load the packaged sample configuration and forcing data
sim = SUEWSSimulation.from_sample_data()

# Run the simulation and capture the typed SUEWSOutput object
output = sim.run()

print(f"Time steps: {len(output.df)}")
print(f"Output groups: {output.groups}")

# Inspect key energy-balance fluxes (MultiIndex columns: group, var)
qn = sim.get_variable("QN", group="SUEWS")
qh = sim.get_variable("QH", group="SUEWS")
print(f"Mean QN: {qn.mean().iloc[0]:.1f} W m-2")
print(f"Mean QH: {qh.mean().iloc[0]:.1f} W m-2")
"""

_BEFORE_QUICK_START = r"""
from importlib import metadata, resources
import hashlib
import json
import time
import warnings

import numpy as np
import pandas as pd
from supy import SUEWSOutput

started = time.perf_counter()
cpu_started = time.process_time()
sample_data = resources.files("supy") / "sample_data"
sample_hashes = {
    name: hashlib.sha256((sample_data / name).read_bytes()).hexdigest()
    for name in ("sample_config.yml", "Kc_2012_data_60.txt")
}
print("JOURNEY_STEP workflow.rst: quick start", flush=True)
"""

_AFTER_QUICK_START = r"""
print("JOURNEY_STEP full-period output and public accessors", flush=True)
assert isinstance(output, SUEWSOutput), type(output)
assert sim.is_complete(), "The documented run did not complete"
frame = output.df
assert isinstance(frame, pd.DataFrame)
assert frame.index.names == ["grid", "datetime"]
assert frame.columns.names == ["group", "var"]
assert frame.index.is_unique and frame.columns.is_unique
assert output.grids == [1], output.grids
assert "SUEWS" in output.groups

# The pinned sample covers the whole leap year, with right-closed intervals.
# Do not derive this expectation by copying the returned output's own limits.
assert sim.config.model.control.tstep == 300
assert str(sim.config.model.control.start_time) == "2012-01-01"
assert str(sim.config.model.control.end_time) == "2012-12-31"
expected_times = pd.date_range(
    "2012-01-01 00:05", "2013-01-01 00:00", freq="5min", name="datetime"
)
assert len(frame) == len(expected_times) == 105408
assert sim.forcing is not None
pd.testing.assert_index_equal(
    sim.forcing.df.index.as_unit("ns"), expected_times.as_unit("ns"), check_names=False
)
grid = frame.xs(1, level="grid")
pd.testing.assert_index_equal(grid.index.as_unit("ns"), expected_times.as_unit("ns"))

for name, selected in (("QN", qn), ("QH", qh)):
    expected = frame.loc[:, [("SUEWS", name)]]
    pd.testing.assert_frame_equal(selected, expected)
    assert selected.shape == (105408, 1)
    values = selected.to_numpy()
    assert np.isfinite(values).all(), f"{name}: non-finite model values"
    assert not np.isin(values, [-999.0, -9999.0]).any(), f"{name}: missing sentinel"
    assert np.ptp(values) > 1.0, f"{name}: constant/empty flux disguised as output"
    assert output.units[("SUEWS", name)] == "W m-2"

# Preserve the earlier guide's results consumer as an explicit compatibility
# check. This accessor is deprecated; its warning must be observed, not hidden.
with warnings.catch_warnings(record=True) as caught:
    warnings.simplefilter("always", DeprecationWarning)
    legacy_results = sim.results
assert any(
    issubclass(item.category, DeprecationWarning)
    and "sim.results" in str(item.message)
    for item in caught
), "The compatibility accessor did not emit its documented warning"
pd.testing.assert_frame_equal(legacy_results, frame)

print("JOURNEY_STEP independent wet-day water budget", flush=True)
# This oracle covers the first wet day of the complete run, not the whole
# year's water budget. The existing water-distribution regression uses the
# same 1e-4 mm per-step tolerance for this snow-free control window.
# See test/physics/test_water_distribution_conservation.py.
water_tolerance_mm = 1e-4
assert int(sim.config.model.physics.snow_use.value) == 0, "snow storage not in oracle"
assert int(sim.config.model.physics.soil_moisture.value) == 0, "observed soil reset not in oracle"
site = sim.config.sites[0]
assert float(site.properties.runofftowater.value) == 0.0, "runoff recirculation not in oracle"
assert float(site.properties.land_cover.water.flowchange.value) == 0.0

wet_times = pd.date_range(
    "2012-01-01 00:05", "2012-01-02 00:00", freq="5min", name="datetime"
)
wet = grid.loc[wet_times]
suews = wet["SUEWS"]
flux_names = ["Rain", "Irr", "Evap", "RO", "FlowCh", "AddWater", "ROSoil"]
assert len(wet) == 288
assert np.isfinite(suews[flux_names].to_numpy()).all()
for name in flux_names:
    # Native outputs are amounts per step. Saved outputs use rates; never
    # subtract those directly from storage or assume a nominal 1-hour step.
    assert output.units[("SUEWS", name)] == "mm", (name, output.units[("SUEWS", name)])
assert (suews[["FlowCh", "AddWater", "ROSoil"]] == 0.0).all().all(), (
    "The simplified closed-grid oracle does not cover lateral water transfers"
)
assert suews["Rain"].sum() > 10.0, "The conservation window must be genuinely wet"
assert suews["RO"].sum() > 1.0, "The control window must exercise runoff"
# Evaporation may be signed (dew); never clip it at zero in a budget.
assert (suews[["Rain", "Irr", "RO"]] >= 0.0).all().all()

# The explicit mapping prevents an accidental dependence on column/YAML order.
surface_tags = {
    "paved": "Paved", "bldgs": "Bldgs", "evetr": "EveTr",
    "dectr": "DecTr", "grass": "Grass", "bsoil": "BSoil", "water": "Water",
}
weights = {
    name: float(getattr(site.properties.land_cover, name).sfr.value)
    for name in surface_tags
}
assert all(0.0 <= value <= 1.0 for value in weights.values())
assert abs(sum(weights.values()) - 1.0) < 1e-12
stores = {}
for boundary in ("prev", "next"):
    components = []
    for name, tag in surface_tags.items():
        if weights[name] == 0.0:
            continue  # Inactive surfaces do not contribute to the grid budget.
        for prefix in ("st", "ss"):
            column = ("debug", f"{prefix}_{tag}_{boundary}")
            assert output.units[column] == "kg m-2", (column, output.units[column])
            values = wet[column]
            assert np.isfinite(values).all(), column
            assert (values >= 0.0).all(), (column, float(values.min()))
            components.append(values * weights[name])
    # 1 kg m-2 water is numerically 1 mm; no timestep multiplication here.
    stores[boundary] = sum(components)

# The native debug snapshots are captured at the start/end of each timestep,
# so this checks the first interval too instead of losing it through diff().
# Do not use TotCh: it is itself a reported budget diagnostic.
net_input_mm = suews["Rain"] + suews["Irr"] - suews["Evap"] - suews["RO"]
residual_mm = stores["next"] - stores["prev"] - net_input_mm
assert np.isfinite(residual_mm).all()
max_residual_mm = float(residual_mm.abs().max())
assert max_residual_mm < water_tolerance_mm, (
    f"Wet-day water budget failed at {residual_mm.abs().idxmax()}: "
    f"max |residual|={max_residual_mm:.8g} mm, "
    f"signed daily sum={residual_mm.sum():.8g} mm"
)
np.testing.assert_array_equal(
    stores["prev"].iloc[1:].to_numpy(), stores["next"].iloc[:-1].to_numpy(),
    err_msg="Storage did not carry from one model timestep to the next",
)
assert sample_hashes == {
    name: hashlib.sha256((sample_data / name).read_bytes()).hexdigest()
    for name in sample_hashes
}, "The tutorial modified packaged inputs"

print("JOURNEY_RESULT_JSON " + json.dumps({
    "supy_version": metadata.version("supy"),
    "sample_sha256": sample_hashes,
    "rows": len(frame),
    "first_timestamp": str(expected_times[0]),
    "last_timestamp": str(expected_times[-1]),
    "groups": output.groups,
    "qn_mean_w_m2": float(qn.mean().iloc[0]),
    "qh_mean_w_m2": float(qh.mean().iloc[0]),
    "water_budget_first_timestamp": str(wet_times[0]),
    "water_budget_last_timestamp": str(wet_times[-1]),
    "water_budget_rows": len(residual_mm),
    "rain_mm": float(suews["Rain"].sum()),
    "runoff_mm": float(suews["RO"].sum()),
    "water_residual_first_mm": float(residual_mm.iloc[0]),
    "water_residual_max_abs_mm": max_residual_mm,
    "water_residual_signed_sum_mm": float(residual_mm.sum()),
    "water_tolerance_mm_per_step": water_tolerance_mm,
    "elapsed_seconds": time.perf_counter() - started,
    "process_cpu_seconds": time.process_time() - cpu_started,
}), flush=True)
"""


class TestGettingStartedJourney:
    """A user executes the full published Python quick start in a clean cwd."""

    @staticmethod
    @pytest.mark.slow(
        reason="One complete packaged tutorial per selected wheel, isolated from cached reference runs"
    )
    @pytest.mark.timeout(900)
    def test_complete_python_quick_start(journey, tmp_path):
        # ARRANGE: this directory contains no old outputs and is outside the checkout.
        cwd = tmp_path / "getting-started"
        cwd.mkdir()
        # Padding preserves the RST source line in a failing command's traceback.
        documented_code = "\n" * 16 + QUICK_START_PYTHON
        script = (
            _BEFORE_QUICK_START
            + f"\nexec(compile({documented_code!r}, 'docs/source/workflow.rst', 'exec'))\n"
            + _AFTER_QUICK_START
        )

        # ACT: the subprocess uses the selected installation from a fresh directory.
        completed = journey.run_python(script, cwd, timeout=840)

        # ASSERT: all numerical assertions run in the child before this receipt.
        assert completed.returncode == 0, completed.stdout + completed.stderr
        receipts = [
            line.removeprefix("JOURNEY_RESULT_JSON ")
            for line in completed.stdout.splitlines()
            if line.startswith("JOURNEY_RESULT_JSON ")
        ]
        assert len(receipts) == 1, completed.stdout
        result = json.loads(receipts[0])
        assert result["rows"] == 105408
        assert result["water_budget_rows"] == 288
