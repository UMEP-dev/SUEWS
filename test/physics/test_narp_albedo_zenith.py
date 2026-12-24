"""The zenith variants of NARP reflect more as the sun gets lower.

Aida (1982), Boundary-Layer Meteorology 23, 405-413, Figure 5a: the albedo of a
flat surface is lowest with the sun high and rises without a peak in between,
most steeply when the sun is low.
"""

from conftest import TIMESTEPS_PER_DAY
import numpy as np
import pytest

from supy import SUEWSSimulation

pytestmark = [pytest.mark.physics, pytest.mark.contract("C-RESPONSE")]

NARP = 3
NARP_ZENITH = 300
SURFACES = ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil")


def _run(config, weather, method):
    """Return the output of one run with the given radiation method."""
    config = config.model_copy(deep=True)
    config.model.physics.net_radiation = method
    simulation = SUEWSSimulation()
    simulation.update_config(config, auto_load_forcing=False)
    simulation.update_forcing(weather)
    output = simulation.run(start_date=weather.index[0], end_date=weather.index[-1]).df
    return output.loc[config.sites[0].gridiv]


def _increase(zenith):
    """Return the increase in albedo, none with the sun below the horizon."""
    return (0.5e-16 * zenith**8).where(zenith < 90, 0.0)


def test_albedo_rises_smoothly_as_the_sun_gets_lower(
    sample_config_loaded, sample_forcing_parsed
):
    """Around midsummer the sun passes every angle from 28 degrees to the horizon."""
    _, weather = sample_forcing_parsed()
    weather = weather.loc["2012-06-21 00:05":"2012-06-22 00:00"]
    plain = _run(sample_config_loaded, weather, NARP)["SUEWS"]
    varying = _run(sample_config_loaded, weather, NARP_ZENITH)["SUEWS"]

    day = (varying["Kdown"] > 5) & (varying["Zenith"] < 90)
    zenith = varying["Zenith"][day]
    assert zenith.min() < 30 and zenith.max() > 80
    increase = (varying["Kup"] - plain["Kup"])[day] / varying["Kdown"][day]
    np.testing.assert_allclose(increase, _increase(zenith), rtol=0, atol=1e-5)


def test_snow_albedo_stays_below_one(sample_config_loaded, sample_forcing_parsed):
    """Bright snow under a low sun reflects no more than it receives.

    Some light arrives before sunrise and after sunset, without the increase.
    """
    _, weather = sample_forcing_parsed(TIMESTEPS_PER_DAY)
    weather = weather.assign(Tair=-10.0, rain=0.0)
    config = sample_config_loaded.model_copy(deep=True)
    config.model.physics.snow_use = 1
    config.sites[0].properties.snow.snow_albedo_max = 0.9
    states = config.sites[0].initial_states
    states.snowalb = 0.9
    for name in SURFACES:
        surface = getattr(states, name)
        surface.snowfrac, surface.snowpack, surface.snowdens = 1.0, 50.0, 150.0
        surface.icefrac = 0.0
    plain = _run(config, weather, NARP)
    varying = _run(config, weather, NARP_ZENITH)

    kdown, zenith = varying["SUEWS"]["Kdown"], varying["SUEWS"]["Zenith"]
    day = kdown > 0
    assert (zenith[day] >= 90).any()
    albedo = plain["snow"]["kup_PavedSnow"][day] / kdown[day]
    expected = albedo + _increase(zenith[day])
    assert expected.max() > 1 > expected.min()
    np.testing.assert_allclose(
        varying["snow"]["kup_PavedSnow"][day],
        np.minimum(expected, 1) * kdown[day],
        rtol=0,
        atol=1e-3,
    )
