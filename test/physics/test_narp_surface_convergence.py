"""The NARP surface variant converges at large aerodynamic resistance (gh#3066).

This variant emits longwave at the surface temperature, which is found by
iteration. On a smooth site with ``VG00`` the resistance is so large that the
default relaxation factor overshot: the iterates moved apart, and net radiation
ran away until the kernel stopped with code 21.
"""

import pytest

from supy import SUEWSSimulation

pytestmark = [
    pytest.mark.physics,
    pytest.mark.core,
    pytest.mark.contract("C-RESPONSE"),
]

MAX_ITERATIONS = 60


def _run_smooth_site(cover, wind, start, end):
    """Run the sample weather over smooth ground with the wind held."""
    sim = SUEWSSimulation.from_sample_data()
    config = sim.config.model_copy(deep=True)
    physics = config.model.physics
    physics.net_radiation = 13  # NARP surface variant, longwave from air
    physics.roughness_length_momentum = "variable"
    physics.roughness_length_heat = "VG00"
    physics.emissions = "observed"
    land_cover = config.sites[0].properties.land_cover
    for name in ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water"):
        getattr(land_cover, name).sfr = cover.get(name, 0.0)
    sim.update_config(config)
    forcing = sim.forcing.df.loc[start:end].copy()
    forcing["U"] = wind
    forcing["qf"] = 0.0  # open ground: no anthropogenic heat
    sim.update_forcing(forcing)
    output = sim.run(start_date=forcing.index[0], end_date=forcing.index[-1]).df
    return sim, output


def test_mixed_smooth_ground_converges():
    """Paved ground and grass no longer swap temperatures at each pass."""
    # ARRANGE / ACT
    sim, output = _run_smooth_site(
        {"paved": 0.7, "grass": 0.3}, 1.0, "2012-04-10 00:05", "2012-04-10 23:55"
    )

    # ASSERT
    assert output["SUEWS", "RA"].max() > 1000, "the resistance must be large"
    assert sim.kernel_warnings.empty
    assert output["debug", "iter"].max() < MAX_ITERATIONS


def test_absent_surfaces_do_not_spoil_the_grid():
    """On fully paved ground the absent surfaces ran to NaN and stopped the run."""
    # ARRANGE / ACT
    _, output = _run_smooth_site(
        {"paved": 1.0}, 0.5, "2012-07-01 00:05", "2012-07-01 09:00"
    )

    # ASSERT
    # Ts still ends at the pass limit where it would have to be more than 50 K
    # above the air, so only the run-away is checked here.
    fluxes = output["SUEWS"][["QN", "QS", "QE", "QH"]]
    assert fluxes.notna().all(axis=None)
    assert fluxes["QN"].min() > -200
