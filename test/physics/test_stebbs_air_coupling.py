"""Outdoor air temperature solved together with the STEBBS storage heat flux.

STEBBS exchanges heat with the air at building height, whose temperature
depends on the sensible heat flux QH, which in turn depends on the storage heat
flux of STEBBS. Taking that air temperature from the QH of the previous timestep
made QS and QH swing with growing size on dense sites in light wind until the
run stopped (gh#3230).
"""

import numpy as np
import pytest

import supy as sp

pytestmark = [
    pytest.mark.physics,
    pytest.mark.core,
    pytest.mark.contract("C-BALANCE"),
]

LAND_COVERS = ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water")


def _run(n_steps, building_fraction=None, wind=None, storage="stebbs"):
    """Run the sample year from an autumn midnight with STEBBS switched on."""
    sample = sp.SUEWSSimulation.from_sample_data()
    config = sample.config.model_copy(deep=True)
    properties = config.sites[0].properties
    physics = config.model.physics
    # SPARTACUS accepts no bulk storage heat method where there are buildings.
    physics.net_radiation = 1003 if storage == "stebbs" else 3
    physics.stebbs.enabled = True
    physics.storage_heat = storage
    if building_fraction is not None:
        # Buildings and paved ground only, with the roughness method that makes
        # dense sites smooth: the reproducer of gh#3230.
        physics.roughness_length_momentum = "macdonald"
        for name in LAND_COVERS:
            getattr(properties.land_cover, name).sfr.value = 0.0
        properties.land_cover.bldgs.sfr.value = building_fraction
        properties.land_cover.paved.sfr.value = 1.0 - building_fraction
        layers = properties.vertical_layers
        scale = building_fraction / layers.building_frac.value[0]
        layers.building_frac.value = [f * scale for f in layers.building_frac.value]
        layers.veg_frac.value = [0.0] * len(layers.veg_frac.value)

    forcing = sample.forcing.df.loc["2012-09-13 00:05":].iloc[:n_steps].copy()
    if wind is not None:
        forcing["U"] = wind
    config.model.control.start_time = str(forcing.index[0])
    config.model.control.end_time = str(forcing.index[-1])
    simulation = sp.SUEWSSimulation()
    simulation.update_config(config, auto_load_forcing=False)
    simulation.update_forcing(forcing)
    height = properties.building_archetype.archetype_height.value
    fraction = properties.land_cover.bldgs.sfr.value
    return simulation.run().df, forcing["Tair"].to_numpy(), height, fraction


def _profile_temperature(output, height):
    """Air temperature at a height in the profile written for each timestep."""
    levels = output.RSL[[f"z_{i}" for i in range(1, 31)]].to_numpy()
    values = output.RSL[[f"T_{i}" for i in range(1, 31)]].to_numpy()
    return np.array([np.interp(height, z, t) for z, t in zip(levels, values)])


@pytest.fixture(scope="module")
def dense_calm_runs():
    """Half a day of constant light wind over dense, smooth sites, by building fraction."""
    return {
        0.8: _run(144, building_fraction=0.8, wind=1.0),
        0.9: _run(144, building_fraction=0.9, wind=0.2),
    }


@pytest.mark.parametrize(
    ("column", "share_of_height"), [("Tair_bh", 1.0), ("Tair_hbh", 0.5)]
)
def test_air_at_building_height_agrees_with_the_storage_of_the_same_step(
    dense_calm_runs, column, share_of_height
):
    """T = Tair + R * QH, where QH already contains this step's change of storage."""
    output, air, height, fraction = dense_calm_runs[0.8]
    qh = output.SUEWS["QH"].to_numpy()
    storage = output.STEBBS["QS_bldg_FA"].to_numpy()
    profile = _profile_temperature(output, share_of_height * height)
    resistance = (profile - air) / qh

    expected = air[1:] + resistance[:-1] * (qh[:-1] - fraction * np.diff(storage))
    actual = output.STEBBS[column].to_numpy()[1:]
    np.testing.assert_allclose(actual, expected, rtol=0, atol=1e-9)
    # The case tells this from the profile of the previous step.
    assert np.abs(actual - profile[:-1]).max() > 0.5


@pytest.mark.parametrize("building_fraction", [0.8, 0.9])
def test_dense_site_in_light_wind_does_not_swing(dense_calm_runs, building_fraction):
    """Constant light wind over a dense, smooth site: smooth fluxes all morning.

    This guards against the growing swing only. At 0.9 the surface temperature
    iteration of the driver does not converge, so its values are not a reference.
    """
    flux = dense_calm_runs[building_fraction][0].SUEWS
    assert len(flux) == 144
    np.testing.assert_allclose(
        flux["QN"] + flux["QF"], flux["QS"] + flux["QE"] + flux["QH"], atol=1e-9
    )
    # After the first hour, which still carries the jump of the start.
    settled = flux.iloc[12:]
    assert settled["QH"].diff().abs().max() < 15.0
    assert settled["QS"].diff().abs().max() < 15.0


def test_air_temperature_is_prescribed_where_stebbs_does_not_set_the_storage():
    """With OHM storage nothing in STEBBS feeds back on QH: the profile is used as it is."""
    output, _, height, _ = _run(24, storage="ohm")
    profile = _profile_temperature(output, height)
    np.testing.assert_allclose(
        output.STEBBS["Tair_bh"].to_numpy()[1:], profile[:-1], rtol=0, atol=1e-9
    )
