"""Layers of equal building fraction and different vegetation run (gh#3068).

SPARTACUS finds the exposed roof between two layers as the difference of two
sums over the open regions. With equal building fractions the sums can differ
in the last digit, which stopped the run as if buildings widened with height.
``test_standalone_spartacus_errors.py`` covers buildings that do widen.

Also covers a layer without buildings, whose building scale has no meaning
(gh#3205).
"""

from itertools import product

from conftest import load_sample_frames, run_simulation
import numpy as np
import pandas as pd
import pytest

pytestmark = [
    pytest.mark.physics,
    pytest.mark.core,
    pytest.mark.contract("C-RESPONSE"),
]

BUILDING_FRACTION = 0.35
VEGETATION = (0.01, 0.03, 0.07, 0.13)
REGIONS = (1, 2)


def _grid(df_state, vegetation, regions, second_layer):
    """Return the sample site with the canopy of gh#3068 in three layers."""
    df_grid = df_state.copy()
    df_grid.loc[:, ("netradiationmethod", "0")] = 1003
    df_grid.loc[:, ("storageheatmethod", "0")] = 5
    df_grid.loc[:, ("ohmincqf", "0")] = 0
    df_grid.loc[:, ("n_vegetation_region_urban", "0")] = regions
    df_grid.loc[:, ("dectreeh", "0")] = 20.0
    df_grid.loc[:, ("veg_scale", "(1,)")] = 10.0  # as in the lowest layer
    layers = zip((BUILDING_FRACTION, second_layer, 0.04), (0.01, vegetation, 0.0))
    for layer, (built, vegetated) in enumerate(layers):
        df_grid.loc[:, ("building_frac", f"({layer},)")] = built
        df_grid.loc[:, ("veg_frac", f"({layer},)")] = vegetated
    return df_grid


def _net_radiation(second_layer):
    """Run every canopy as a grid of its own and return QN, one column per grid."""
    df_state, df_forcing = load_sample_frames()
    grids = [
        _grid(df_state.iloc[[0]], vegetation, regions, second_layer)
        for vegetation, regions in product(VEGETATION, REGIONS)
    ]
    df_grids = pd.concat(grids)
    df_grids.index = pd.Index(range(1, len(grids) + 1), name=df_state.index.name)
    df_output, _ = run_simulation(df_forcing.iloc[:288], df_grids)
    return df_output["SUEWS"]["QN"].unstack("grid")


def test_equal_building_fractions_run():
    """Each run completes, and matches one with a hair less building above."""
    df_equal = _net_radiation(BUILDING_FRACTION)
    df_nearly = _net_radiation(BUILDING_FRACTION - 1e-9)

    assert df_equal.shape == (288, len(VEGETATION) * len(REGIONS))
    assert np.isfinite(df_equal.to_numpy()).all()
    assert df_equal.to_numpy() == pytest.approx(df_nearly.to_numpy(), abs=1e-4)


@pytest.mark.parametrize("built", [(0.35, 0.3, 0.0), (0.0, 0.0, 0.0)])
def test_scale_of_a_layer_without_buildings_has_no_effect(built):
    """A building scale of 0 there gives the results of any other scale."""
    df_state, df_forcing = load_sample_frames()
    df_grids = pd.concat([_grid(df_state.iloc[[0]], 0.03, 1, built[1])] * 2)
    df_grids.index = pd.Index([1, 2], name=df_state.index.name)
    if not any(built):
        df_grids.loc[:, ("sfr_surf", "(0,)")] += df_grids["sfr_surf", "(1,)"]
        df_grids.loc[:, ("sfr_surf", "(1,)")] = 0.0
    for layer, fraction in enumerate(built):
        df_grids.loc[:, ("building_frac", f"({layer},)")] = fraction
        scales = [45.0, 45.0 if fraction else 0.0]
        df_grids.loc[:, ("building_scale", f"({layer},)")] = scales
    df_output, _ = run_simulation(df_forcing.iloc[:288], df_grids)

    assert np.isfinite(df_output["SUEWS"][["QN", "QS", "QH", "QE"]].to_numpy()).all()
    columns = ["dUdt_EHC", "QBot_EHC", "QIndoor_EHC"]
    assert np.isfinite(df_output["EHC"][columns].to_numpy()).all()
    df_results = df_output[["SUEWS", "EHC", "SPARTACUS"]]
    pd.testing.assert_frame_equal(df_results.xs(1), df_results.xs(2), check_exact=True)
