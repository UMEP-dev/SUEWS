"""Open water evaporates with the energy its own balance holds (gh#3204).

In the implicit EHC coupling the anthropogenic heat enters the canyon air. The
evaporation of open water was still computed as if the water had received it, so
the water paid for the difference and its surface became too cold.
"""

from conftest import load_sample_frames, run_simulation
import pytest

pytestmark = [
    pytest.mark.physics,
    pytest.mark.core,
    pytest.mark.contract("C-RESPONSE"),
]


@pytest.mark.parametrize("net_radiation", [3, 1003], ids=["shared-slab", "facets"])
def test_water_evaporation_matches_its_surface_temperature(net_radiation):
    """The vapour leaving the water gives the temperature of its energy balance."""
    df_state, df_forcing = load_sample_frames()
    df_state.loc[:, ("snowuse", "0")] = 0
    df_state.loc[:, ("netradiationmethod", "0")] = net_radiation
    df_state.loc[:, ("storageheatmethod", "0")] = 5
    df_state.loc[:, ("ohmincqf", "0")] = 0
    df_period = df_forcing.loc["2012-07-01":"2012-07-02"]

    df_output, _ = run_simulation(df_period, df_state)

    df = df_output["debug"].droplevel("grid")
    qf = df_output["SUEWS"]["QF"].droplevel("grid")
    assert qf.mean() > 50, "the anthropogenic heat must be large enough to show"
    # The latent heat needs this excess of vapour pressure at the water over the
    # air [hPa]; the slope of the saturation curve turns it into a temperature.
    excess = df["QE_Water"] * df["psyc_hPa"] * df["RA"] / (df["avdens"] * df["avcp"])
    evaporating = df_period["Tair"] + (excess - df["vpd_hPa"]) / df["s_hPa"]
    assert (evaporating - df["Ts_Water"]).abs().max() < 0.2
