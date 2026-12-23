"""Explicit EHC coupling converges in still air (gh#3107).

Explicit coupling finds the surface temperatures by iteration. With little
wind the aerodynamic resistance is so large that the default relaxation factor
overshot: the iterates jumped between two states, the passes ran out, and the
storage heat flux of consecutive timesteps differed by tens of W m-2.
"""

import pytest

from supy import SUEWSSimulation

pytestmark = [
    pytest.mark.physics,
    pytest.mark.core,
    pytest.mark.contract("C-RESPONSE"),
]

MAX_ITERATIONS = 60


def _assert_converges_in_still_air(net_radiation):
    """Run 4.5 July hours with the wind held at 0.2 m s-1 and check each step."""
    # ARRANGE
    sim = SUEWSSimulation.from_sample_data()
    config = sim.config.model_copy(deep=True)
    config.model.physics.storage_heat = "ehc"
    config.model.physics.ehc_surface_coupling = "explicit"
    config.model.physics.net_radiation = net_radiation
    sim.update_config(config)
    forcing = sim.forcing.df.loc["2012-07-01 00:05":"2012-07-01 04:30"].copy()
    forcing["U"] = 0.2
    sim.update_forcing(forcing)

    # ACT
    output = sim.run(start_date=forcing.index[0], end_date=forcing.index[-1]).df

    # ASSERT
    assert output["SUEWS", "RA"].max() > 500, "the air must be still"
    assert sim.kernel_warnings.empty
    assert output["debug", "iter"].max() < MAX_ITERATIONS
    # after the first hour, in which the ground adjusts to the held wind
    step_change = output["SUEWS", "QS"].diff().abs().iloc[12:]
    assert step_change.max() < 10, "storage heat jumps between timesteps [W m-2]"


def test_shared_slab_converges_in_still_air():
    """Without building facets all surfaces share one slab."""
    _assert_converges_in_still_air(net_radiation=3)


def test_building_facets_converge_in_still_air():
    """With SPARTACUS each roof and wall has its own column."""
    _assert_converges_in_still_air(net_radiation=1003)
