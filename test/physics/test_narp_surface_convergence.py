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


def _run_smooth_site(cover, wind, start, end, storage_heat="ohm"):
    """Run the sample weather over smooth ground with the wind held."""
    sim = SUEWSSimulation.from_sample_data()
    config = sim.config.model_copy(deep=True)
    physics = config.model.physics
    physics.net_radiation = 13  # NARP surface variant, longwave from air
    physics.roughness_length_momentum = "variable"
    physics.roughness_length_heat = "VG00"
    physics.emissions = "observed"
    physics.storage_heat = storage_heat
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


def _assert_mixed_smooth_ground_converges(storage_heat):
    """Run 70 % paved ground and 30 % grass and check that each step converges."""
    # ARRANGE / ACT
    sim, output = _run_smooth_site(
        {"paved": 0.7, "grass": 0.3},
        1.0,
        "2012-04-10 00:05",
        "2012-04-10 23:55",
        storage_heat=storage_heat,
    )

    # ASSERT
    assert output["SUEWS", "RA"].max() > 1000, "the resistance must be large"
    assert sim.kernel_warnings.empty
    assert output["debug", "iter"].max() < MAX_ITERATIONS


def test_mixed_smooth_ground_converges_with_ohm():
    """Paved ground and grass no longer swap temperatures at each pass."""
    _assert_mixed_smooth_ground_converges("ohm")


def test_mixed_smooth_ground_converges_with_building_dyohm():
    """DyOHM for buildings only radiates at the iterated temperature too."""
    _assert_mixed_smooth_ground_converges("dyohm_building")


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


def test_dyohm_keeps_the_default_step():
    """DyOHM radiates at its own surface temperature, so no pass can overshoot.

    A smaller step would only slow the iteration: on this day it ran into the
    pass limit, while the default needs at most 19 passes.
    """
    # ARRANGE / ACT
    sim, output = _run_smooth_site(
        {"water": 1.0},
        0.8,
        "2012-01-10 00:05",
        "2012-01-10 23:55",
        storage_heat="dyohm",
    )

    # ASSERT
    assert output["SUEWS", "RA"].max() > 2000, "the resistance must be large"
    assert sim.kernel_warnings.empty
    assert output["debug", "iter"].max() < MAX_ITERATIONS / 2
