"""Soil moisture term of the surface conductance when ``g_sm`` is 0 (gh#3291).

``g_sm`` sets how strongly the conductance responds to the soil moisture
deficit, so 0 means no response. The kernel divided ``S1`` by ``g_sm`` and
multiplied the result back, which gave NaN at 0; ``MAX(gsc_min, NaN)`` then held
the conductance at its minimum without a warning. The expected values below are
the limits of the two functions for ``g_sm`` going to 0, with ``S1`` above 0:

* J11, Jarvi et al. (2011), p. 223: ``1 - exp(-S1)``;
* W16, Ward et al. (2016), Eq. A5, with the threshold ``S1/g_sm + S2`` that SUEWS
  uses for the wilting point deficit: ``1``, because that threshold goes to infinity.
"""

import numpy as np
import pytest

pytestmark = [pytest.mark.physics, pytest.mark.contract("C-RESPONSE")]

J11, W16 = 1, 2
S1 = 0.45  # [-]
S2 = 15.0  # [mm]
# A value this small stands for the limit; g_sm times the deficit is below 1e-6.
G_SM_LIMIT = 1e-9


@pytest.fixture(scope="module")
def conductance_run(short_sample_sim):
    """One January day over grass for each soil moisture setting, as (SUEWS, debug)."""
    settings = {
        (method, g_sm, S1, S2) for method in (J11, W16) for g_sm in (0.0, G_SM_LIMIT)
    }
    settings |= {(W16, 0.0, 0.0, 0.0), (W16, 0.05, 0.0, 0.0)}
    outputs = {}
    for method, g_sm, s1, s2 in settings:
        sim = short_sample_sim()
        config = sim.config.model_copy(deep=True)
        config.model.physics.surface_conductance = method
        site = config.sites[0].properties
        for name in ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water"):
            getattr(site.land_cover, name).sfr = float(name == "grass")
        site.conductance.g_sm = g_sm
        site.conductance.s1 = s1
        site.conductance.s2 = s2
        sim.update_config(config)
        day = sim.forcing.df.index[-1].normalize()
        frame = sim.run(
            start_date=day - np.timedelta64(1, "D") + np.timedelta64(5, "m"),
            end_date=day,
        ).df.droplevel("grid")
        outputs[method, g_sm, s1, s2] = frame["SUEWS"], frame["debug"]
    return outputs


@pytest.mark.core
def test_zero_response_gives_the_limit_of_the_function(conductance_run):
    """The soil moisture term equals the limit worked out by hand for g_sm = 0."""
    _, debug_j11 = conductance_run[J11, 0.0, S1, S2]
    _, debug_w16 = conductance_run[W16, 0.0, S1, S2]

    np.testing.assert_allclose(debug_j11["g_smd"], 1 - np.exp(-S1), rtol=1e-12)
    np.testing.assert_allclose(debug_w16["g_smd"], 1.0, rtol=1e-12)
    # There is no deficit threshold without a response; the exponent is -S1.
    assert debug_w16["dsp"].isna().all()
    np.testing.assert_allclose(debug_w16["x_exp"], -S1, rtol=1e-12)


@pytest.mark.core
def test_zero_response_is_the_limit_of_a_small_one(conductance_run):
    """Fluxes at g_sm = 0 equal those at a vanishing g_sm, and gas exchange is open."""
    for method in (J11, W16):
        zero, _ = conductance_run[method, 0.0, S1, S2]
        limit, _ = conductance_run[method, G_SM_LIMIT, S1, S2]

        for flux in ("QE", "QH"):
            np.testing.assert_allclose(zero[flux], limit[flux], rtol=0, atol=1e-3)
        # At the minimum conductance of 0.1 mm s-1 RS stays at 10,000 s m-1.
        assert zero["RS"].min() < 5000.0


def test_w16_without_a_threshold(conductance_run):
    """With S1 = S2 = 0 the W16 denominator is 0 and the term has a stated value.

    A response without a threshold closes the stomata at any deficit, which the
    kernel reports and replaces by 0.0001, as it does for every negative term.
    """
    _, no_response = conductance_run[W16, 0.0, 0.0, 0.0]
    _, closed = conductance_run[W16, 0.05, 0.0, 0.0]

    np.testing.assert_array_equal(no_response["g_smd"], 1.0)
    np.testing.assert_allclose(closed["g_smd"], 1e-4, rtol=1e-6)
