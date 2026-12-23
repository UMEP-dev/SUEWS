"""Shortwave that arrives while the sun is below the horizon (#3126).

Around sunrise and sunset the forcing can hold shortwave in steps whose solar
position is already below the horizon. That light is diffuse, so the canopy has
to treat it like any other diffuse light.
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

PAVED, BUILDINGS, TREES, GRASS = 0, 1, 3, 4
SPLIT_CONSTANT, SPLIT_PEREZ = 2, 3
# The Perez split has no direct beam from this zenith angle on.
ZENITH_ALL_DIFFUSE = 87.0

SURFACES = {
    "vegetated_urban": {PAVED: 0.3, BUILDINGS: 0.4, TREES: 0.3},
    "urban": {PAVED: 0.6, BUILDINGS: 0.4},
    "forest": {TREES: 0.6, GRASS: 0.4},
    "flat": {PAVED: 0.5, GRASS: 0.5},
}


def _run(surface: str, split: int, direct_fraction: float = 0.0) -> pd.DataFrame:
    """Return the sunlit steps around a summer sunrise with SPARTACUS radiation."""
    state, forcing = load_sample_frames()
    state = state.iloc[[0]].copy()
    state.loc[:, ("netradiationmethod", "0")] = 1003
    state.loc[:, ("storageheatmethod", "0")] = 5
    state.loc[:, ("kdown_split_method", "0")] = split
    state.loc[:, ("sw_dn_direct_frac", "0")] = direct_fraction
    cover = SURFACES[surface]
    for index in range(7):
        state.loc[:, ("sfr_surf", f"({index},)")] = cover.get(index, 0.0)
    state.loc[:, ("building_frac", "(0,)")] = cover.get(BUILDINGS, 0.0)
    absent = []
    if BUILDINGS not in cover:
        absent += ["building_frac", "building_scale", "bldgh", "faibldg"]
    if TREES not in cover:
        absent += ["veg_frac", "veg_scale"]
    for name in absent:
        state.loc[:, name] = 0.0
    forcing = forcing.loc["2012-06-13 02:00":"2012-06-13 05:00"].copy()
    output, _ = run_simulation(forcing, state, serial_mode=True)
    out = output["SUEWS"].assign(KTopNet=output["SPARTACUS"]["KTopNet"])
    return out.loc[out["Kdown"] > 0.1].astype(float)


@pytest.fixture(scope="module", params=SURFACES)
def surface_runs(request):
    """Run one surface with the Perez split and with a fully direct constant split."""
    return {
        "perez": _run(request.param, SPLIT_PEREZ),
        "constant": _run(request.param, SPLIT_CONSTANT, direct_fraction=1.0),
    }


@pytest.mark.parametrize("split", ["perez", "constant"])
def test_shortwave_below_horizon_is_diffuse(surface_runs, split):
    """Light from below the horizon is reflected like diffuse light, the rest absorbed."""
    # ARRANGE
    diffuse = surface_runs["perez"]
    grazing = diffuse[diffuse["Zenith"].between(ZENITH_ALL_DIFFUSE, 90.0)]

    # ACT
    out = surface_runs[split]
    below = out[out["Zenith"] > 90.0]

    # ASSERT
    assert len(grazing) >= 2
    assert len(below) >= 2
    albedo = (grazing["Kup"] / grazing["Kdown"]).to_numpy()
    assert albedo.min() > 0.0
    np.testing.assert_allclose(below["Kup"] / below["Kdown"], albedo.mean(), rtol=1e-6)
    # KTopNet comes from the fluxes, Kup from the albedo: the two have to agree.
    np.testing.assert_allclose(
        below["KTopNet"], below["Kdown"] - below["Kup"], rtol=1e-6
    )
