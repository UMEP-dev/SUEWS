"""Runoff above the pipe capacity, as routed by ``updateFlood``.

Each step starts with empty overflow totals (#3130), and ``pipecapacity`` is a
rate in mm h-1 of which a step can take only its own share (#3131).
"""

from conftest import load_sample_frames, run_simulation
import numpy as np
import pandas as pd
import pytest

pytestmark = [
    pytest.mark.physics,
    pytest.mark.core,
    pytest.mark.contract("C-BALANCE", "C-RESPONSE"),
]

STEPS_PER_HOUR = 12
# Far below the runoff of the wettest steps, so that the pipes overflow.
PIPE_CAPACITY = 0.6  # [mm h-1]
GRASS, WATER = 4, 6


@pytest.fixture(scope="module")
def runoff() -> pd.DataFrame:
    """Return the runoff of two wet days in which every overflow term is used."""
    state, forcing = load_sample_frames()
    state = state.iloc[[0]].copy()
    state.loc[:, ("pipecapacity", "0")] = PIPE_CAPACITY
    # Keep the overflow out of the water surface, so that ROImp and ROVeg hold it all.
    state.loc[:, ("runofftowater", "0")] = 0.0
    # A full, shallow soil makes the grass run off, and a low limit the water body.
    state.loc[:, ("soilstorecap_surf", f"({GRASS},)")] = 1.0
    state.loc[:, ("soilstore_surf", f"({GRASS},)")] = 1.0
    state.loc[:, ("statelimit_surf", f"({WATER},)")] = 1.0
    state.loc[:, ("state_surf", f"({WATER},)")] = 1.0
    forcing = forcing.iloc[: 24 * STEPS_PER_HOUR * 2].copy()
    output, _ = run_simulation(forcing, state, serial_mode=True)
    return output["SUEWS"].astype(float)


def test_parts_of_the_runoff_add_up_to_the_total(runoff):
    """Pipes, above-ground runoff and water-body overflow hold all of the runoff."""
    parts = runoff[["ROPipe", "ROImp", "ROVeg", "ROWater"]]

    assert (parts.sum() > 0.0).all()
    np.testing.assert_allclose(parts.sum(axis=1), runoff["RO"], rtol=0, atol=1e-9)


def test_pipes_take_no_more_than_their_share_of_the_hourly_capacity(runoff):
    """A five-minute step moves at most one twelfth of the hourly capacity."""
    capacity = PIPE_CAPACITY / STEPS_PER_HOUR
    full = runoff["ROImp"] + runoff["ROVeg"] > 0.0

    assert runoff["ROPipe"].max() <= capacity * (1.0 + 1e-12)
    np.testing.assert_allclose(runoff.loc[full, "ROPipe"], capacity, rtol=1e-12)
