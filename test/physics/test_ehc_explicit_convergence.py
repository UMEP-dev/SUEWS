"""Explicit EHC coupling converges in still air (gh#3107).

Explicit coupling finds the surface temperatures by iteration. With little
wind the aerodynamic resistance is so large that the default relaxation factor
overshot: the iterates jumped between two states, the passes ran out, and the
storage heat flux of consecutive timesteps differed by tens of W m-2.
"""

import numpy as np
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


def _run_with_building_surface_at_its_limit(snow_use, buildings_only=False):
    """Three January hours in which the building as a whole sits at its limit.

    Walls that start cold and are much larger than the ground they stand on
    push the temperature inferred from the summed fluxes of roofs and walls to
    its limit of 50 K from the air, where its own heat balance cannot close.

    Returns
    -------
    n_steps, n_reported : int
        Timesteps past the first quarter of an hour, in which the roofs and
        walls themselves may not settle, and how many of them are reported.
    """
    sim = SUEWSSimulation.from_sample_data()
    config = sim.config.model_copy(deep=True)
    config.model.physics.net_radiation = 1003
    config.model.physics.storage_heat = "ehc"
    config.model.physics.ehc_surface_coupling = "explicit"
    config.model.physics.snow_use = snow_use
    site = config.sites[0]
    site.properties.vertical_layers.building_scale.value = [10.0, 10.0, 10.0]
    for facet in site.initial_states.roofs + site.initial_states.walls:
        facet.tin.value = 20.0  # the layers themselves start at 5 degC
    if buildings_only:
        land_cover = site.properties.land_cover
        for name in ("paved", "evetr", "dectr", "grass", "bsoil", "water"):
            getattr(land_cover, name).sfr.value = 0.0
        land_cover.bldgs.sfr.value = 1.0
        # SPARTACUS still sees ground between the buildings
        site.properties.vertical_layers.building_frac.value = [0.6, 0.6, 0.6]
        site.properties.vertical_layers.veg_frac.value = [0.0, 0.0, 0.0]
    sim.update_config(config)
    forcing = sim.forcing.df.loc["2012-01-10 00:05":"2012-01-10 03:00"].copy()
    sim.update_forcing(forcing)

    output = sim.run(start_date=forcing.index[0], end_date=forcing.index[-1]).df

    steps = output.loc[1].iloc[3:]
    departure = steps["SUEWS", "Ts_Bldgs"] - forcing["Tair"].reindex(steps.index)
    assert np.isclose(departure.abs(), 50.0).all(), "building must be at its limit"
    warnings = sim.kernel_warnings
    unconverged = warnings[warnings["message"].str.contains("did not converge")]
    return len(steps), int(unconverged["datetime"].isin(steps.index).sum())


def test_building_surface_at_its_limit_is_not_reported():
    """Without snow no flux depends on the building as a whole (gh#3345).

    With SPARTACUS its roofs and walls stand for it, and they have settled.
    """
    _, n_reported = _run_with_building_surface_at_its_limit("disabled")
    assert n_reported == 0


def test_building_surface_at_its_limit_is_reported_with_snow():
    """With snow NARP reads its temperature, so melt and evaporation depend on it."""
    n_steps, n_reported = _run_with_building_surface_at_its_limit("enabled")
    assert n_reported == n_steps


def test_building_surface_at_its_limit_is_reported_without_other_surfaces():
    """Buildings on the whole site: SPARTACUS takes them for the ground."""
    n_steps, n_reported = _run_with_building_surface_at_its_limit(
        "disabled", buildings_only=True
    )
    assert n_reported == n_steps
