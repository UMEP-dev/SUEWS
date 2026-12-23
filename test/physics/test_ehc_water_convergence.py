"""The water surface temperature converges in very still air (gh#3070).

With EHC and SPARTACUS the driver finds the temperature of the water surface
by iteration. On a snow-covered winter night the aerodynamic resistance passed
500 s m-1, every iterate was further from the solution than the one before, and
the run stopped with code 116.

The temperature is updated on sites without water too. Where it diverged there,
it changed the fluxes of the whole site or stopped the run.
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

MAX_ITERATIONS = 60
# Thickness [m] and conductivity [W m-1 K-1] of the five water layers: the
# sample's, a thin layer on top of them, and thin and conductive throughout.
WATER_COLUMNS = (
    ((0.2, 0.05, 0.1, 0.1, 2.2), (1.2, 1.1, 1.1, 1.5, 1.6)),
    ((0.001, 0.05, 0.1, 0.1, 2.2), (1.2, 1.1, 1.1, 1.5, 1.6)),
    ((0.001,) * 5, (6.0,) * 5),
)
# Layers that answer a change of the surface temperature so strongly that the
# iteration diverged in ordinary wind.
RESPONSIVE_COLUMN = ((0.01,) * 5, (2.0,) * 5)


def _grid(df_state, thickness, conductivity, *, snow=1):
    """Return the sample site of gh#3070 with the given layers of the water."""
    df_grid = df_state.copy()
    df_grid.loc[:, ("snowuse", "0")] = snow
    df_grid.loc[:, ("netradiationmethod", "0")] = 1003
    df_grid.loc[:, ("storageheatmethod", "0")] = 5
    df_grid.loc[:, ("ohmincqf", "0")] = 0
    for layer, (dz, k) in enumerate(zip(thickness, conductivity)):
        df_grid.loc[:, ("dz_surf", f"(6, {layer})")] = dz
        df_grid.loc[:, ("k_surf", f"(6, {layer})")] = k
    return df_grid


def test_water_surface_converges_at_high_resistance():
    """The runs complete, and the surface temperature closes its own balance."""
    df_state, df_forcing = load_sample_frames()
    df_grids = pd.concat([
        _grid(df_state.iloc[[0]], *column) for column in WATER_COLUMNS
    ])
    df_grids.index = pd.Index(range(1, len(df_grids) + 1), name=df_state.index.name)
    df_period = df_forcing.loc["2012-02-01":"2012-02-07 03:00"]

    df_output, _ = run_simulation(df_period, df_grids)

    df_debug = df_output["debug"]
    for grid in df_grids.index:
        df = df_debug.xs(grid, level="grid")
        assert df["RA"].max() > 500, "the period must hold the still air of gh#3070"
        assert df["iter"].max() < MAX_ITERATIONS

        # the temperature that carries away what is left of the water balance
        available = df["QN_Water"] - df["QS_Water"] - df["QE_Water"]
        exchange = df["avdens"] * df["avcp"] / df["RA"]
        closing = df_period["Tair"] + available / exchange
        gap = (closing - df["Ts_Water"]).abs()
        assert np.isfinite(gap).all()
        assert gap.max() < 0.2


def test_absent_water_does_not_change_the_fluxes():
    """Without water on the site, the layers of the water make no difference."""
    df_state, df_forcing = load_sample_frames()
    df_grids = pd.concat([
        _grid(df_state.iloc[[0]], *column, snow=0)
        for column in (WATER_COLUMNS[0], RESPONSIVE_COLUMN)
    ])
    df_grids.index = pd.Index([1, 2], name=df_state.index.name)
    sfr_paved, sfr_water = ("sfr_surf", "(0,)"), ("sfr_surf", "(6,)")
    df_grids[sfr_paved] += df_grids[sfr_water]
    df_grids[sfr_water] = 0.0

    df_output, _ = run_simulation(df_forcing.loc["2012-07-01":"2012-07-02"], df_grids)

    df_suews = df_output["SUEWS"][["QN", "QS", "QE", "QH", "T2"]]
    pd.testing.assert_frame_equal(
        df_suews.xs(2, level="grid"), df_suews.xs(1, level="grid"), check_exact=True
    )
