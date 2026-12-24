"""The sun stands where it is in the middle of the step, on the right day.

The reference angles come from the NREL solar position algorithm in pvlib 0.16.2,
with the pressure (1010 hPa) and air temperature (10 degC) that SUEWS assumes for
refraction.
"""

from importlib import import_module

import numpy as np
import pandas as pd
import pytest

from supy import SUEWSSimulation
from supy._load import resample_kdn

pytestmark = [
    pytest.mark.physics,
    pytest.mark.core,
    pytest.mark.contract("C-BIND"),
]

TOLERANCE_DEG = 0.01


@pytest.mark.parametrize(
    ("time_local", "utc_offset", "lat", "lon", "alt", "zenith", "azimuth"),
    [
        ("2003-10-17 12:30:30", -7, 39.742476, -105.1786, 1830.14, 50.108, 194.340),
        ("2012-01-01 13:00", 10, -33.87, 151.21, 20.0, 17.306, 304.655),
        ("2016-02-29 13:00", 8, 31.23, 121.47, 4.0, 41.059, 200.377),
        ("2015-12-31 12:00", 0, 51.51, -0.12, 10.7, 74.553, 179.209),
    ],
)
def test_solar_position_counts_the_day_of_the_year_from_one(
    time_local, utc_offset, lat, lon, alt, zenith, azimuth
):
    """The time argument is the day of the year from 1 plus the fraction of the day."""
    # Imported here: the module is also collected without the compiled extension.
    bridge = import_module("supy.suews_bridge")
    time = pd.Timestamp(time_local)
    day = time.day_of_year + (time - time.normalize()) / pd.Timedelta(days=1)
    result = bridge.sunposition_calc(float(time.year), day, utc_offset, lat, lon, alt)
    assert result == pytest.approx((azimuth, zenith), abs=TOLERANCE_DEG)


@pytest.fixture(scope="module")
def angles_by_step():
    """Zenith and azimuth of one day near the equinox, by the step in seconds.

    The sun's height changes most from day to day then, so the angle of the day
    before is 0.4 degrees off.
    """
    sample = SUEWSSimulation.from_sample_data()
    angles = {}
    for tstep in (300, 3600):
        config = sample.config.model_copy(deep=True)
        config.model.control.tstep = tstep
        forcing = sample.forcing
        if tstep != 300:
            forcing = forcing.resample(f"{tstep}s")
        simulation = SUEWSSimulation()
        simulation.update_config(config, auto_load_forcing=False)
        simulation.update_forcing(forcing)
        output = simulation.run(
            start_date="2012-03-20 01:00", end_date="2012-03-20 20:00"
        ).df
        angles[tstep] = output.loc[config.sites[0].gridiv, "SUEWS"][
            ["Zenith", "Azimuth"]
        ]
    return angles


@pytest.mark.parametrize(
    ("tstep", "clock", "zenith", "azimuth"),
    [
        (300, "09:00", 65.093, 125.531),
        (300, "16:00", 70.236, 243.543),
        (3600, "09:00", 68.707, 119.176),
        (3600, "16:00", 66.529, 237.319),
    ],
)
def test_model_takes_the_middle_of_the_step(
    angles_by_step, tstep, clock, zenith, azimuth
):
    """A step labelled 09:00 has the sun of 08:57:30 or, if hourly, of 08:30."""
    result = angles_by_step[tstep].loc[pd.Timestamp(f"2012-03-20 {clock}")]
    assert tuple(result) == pytest.approx((zenith, azimuth), abs=TOLERANCE_DEG)


def test_daylight_correction_of_forcing_uses_the_same_day():
    """With ``kdownzen`` sunlight falls only where the middle of the step has sun.

    At 65 N on this day the sun rises 3 minutes earlier than the day before.
    """
    index = pd.date_range("2012-03-20 00:01", "2012-03-21 00:00", freq="60s")
    kdown = resample_kdn(pd.Series(100.0, index=index), 60, 0, 65.0, 0.0, 0.0)
    # The last stamp belongs to the next day, whose mean is of one dark step: NaN.
    lit = kdown.index[np.nan_to_num(kdown) > 0]
    assert lit[0] == pd.Timestamp("2012-03-20 06:03")
    assert lit[-1] == pd.Timestamp("2012-03-20 18:15")
