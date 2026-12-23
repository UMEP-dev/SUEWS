"""SPARTACUS layers whose clear air exchanges no radiation with vegetation (#3127).

With a contact fraction of 1 every building wall next to vegetation takes up
crown perimeter. Where the walls take all of it, the clear air is cut off from
the crowns. The result must continue the one for a contact fraction just below 1.
"""

from conftest import load_sample_frames, run_simulation
import numpy as np
import pandas as pd
import pytest

pytestmark = [
    pytest.mark.physics,
    pytest.mark.core,
    pytest.mark.contract("C-RESPONSE"),
]

FLUXES = ["QN", "Kup", "Lup"]


def _run(contact: float, vegetation_regions: int) -> pd.DataFrame:
    """Return the fluxes of six daytime steps of the sample site."""
    state, forcing = load_sample_frames()
    state = state.iloc[[0]].copy()
    state.loc[:, ("netradiationmethod", "0")] = 1003
    state.loc[:, ("storageheatmethod", "0")] = 5
    state.loc[:, ("veg_contact_fraction_const", "0")] = contact
    state.loc[:, ("n_vegetation_region_urban", "0")] = vegetation_regions
    forcing = forcing.loc["2012-06-13 10:00":].iloc[:6].copy()
    output, _ = run_simulation(forcing, state, serial_mode=True)
    return output["SUEWS"][FLUXES].astype(float)


@pytest.mark.parametrize("vegetation_regions", [1, 2])
def test_full_wall_contact_continues_partial_contact(vegetation_regions):
    """Contact fractions of 1 and just below 1 give nearly the same radiation."""
    # ACT
    full = _run(1.0, vegetation_regions)
    partial = _run(0.999, vegetation_regions)

    # ASSERT
    assert (full["Kup"] > 1.0).all()
    np.testing.assert_allclose(full, partial, rtol=0, atol=0.2)
