"""``Fcld`` repeats the cloud fraction that came with the forcing.

No other test says what this column should hold: the shared checks in
``layer5_checks.py`` leave it out, and the reference output only shows that it
did not change. If the column gets another meaning, this file and the reference
output are all there is to update.
"""

import numpy as np
import pytest

from supy import SUEWSSimulation

pytestmark = [
    pytest.mark.physics,
    pytest.mark.core,
    pytest.mark.contract("C-FORCING", "C-OUTPUT"),
]


def test_cloud_fraction_repeats_the_forcing(
    sample_config_loaded, sample_forcing_parsed
):
    """Each value comes back at its own step, and a missing one stays missing."""
    config = sample_config_loaded.model_copy(deep=True)
    # This scheme works out the incoming longwave without the supplied fraction.
    config.model.physics.net_radiation = 3
    _, forcing = sample_forcing_parsed(24)
    forcing["fcld"] = [0.0, 1.0, 0.25, np.nan] * 3 + [-999.0] * 12
    simulation = SUEWSSimulation()
    simulation.update_config(config, auto_load_forcing=False)
    simulation.update_forcing(forcing)

    output = simulation.run(start_date=forcing.index[0], end_date=forcing.index[-1])

    cloud = output.df.loc[1, ("SUEWS", "Fcld")]
    np.testing.assert_array_equal(cloud, [0.0, 1.0, 0.25, np.nan] * 3 + [np.nan] * 12)
    hourly = output.resample("h").df.loc[1, ("SUEWS", "Fcld")]
    np.testing.assert_allclose(hourly, [1.25 / 3, np.nan])
