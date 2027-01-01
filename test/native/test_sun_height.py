"""The sun of the validation rules stands where the model has it (gh#3604)."""

from importlib import import_module

import numpy as np
import pandas as pd
import pytest

from supy.data_model.validation.rules.forcing_kernels import highest_sun

pytestmark = [pytest.mark.native, pytest.mark.contract("C-VALID", "C-BIND")]

TOLERANCE_DEG = 0.1


def _refraction(height: np.ndarray) -> np.ndarray:
    """Return how much the air lifts the sun, as ``suews_phys_narp.f95`` has it."""
    return 1.02 / (60 * np.tan(np.radians(height + 10.3 / (height + 5.11))))


@pytest.mark.parametrize(
    ("lat", "lng", "hours_ahead"),
    [
        (51.51, -0.12, 0),
        (-33.87, 151.21, 10),
        (28.61, 77.21, 5.5),
        (40.71, -74.01, -5),
        (78.22, 15.65, 1),
        (-0.18, -78.47, -5),
    ],
)
@pytest.mark.parametrize(
    "day", ["2000-02-29", "2012-03-20", "2012-06-21", "2019-09-23", "2024-12-31"]
)
def test_the_height_of_the_sun_is_that_of_the_model(day, lat, lng, hours_ahead):
    """The model adds refraction. Its formula means nothing just below the horizon."""
    bridge = import_module("supy.suews_bridge")
    times = pd.date_range(day, periods=48, freq="30min")
    zenith = np.array([
        bridge.sunposition_calc(
            float(time.year),
            time.day_of_year + (time.hour + time.minute / 60) / 24,
            float(hours_ahead),
            lat,
            lng,
            0.0,
        )[1]
        for time in times
    ])
    utc = (times - pd.Timedelta(hours=hours_ahead)).to_numpy("datetime64[s]")
    height = highest_sun(utc, utc, lat, lng)
    compared = (height > -1) | (height < -8)
    assert compared.sum() > 30
    assert (height + _refraction(height))[compared] == pytest.approx(
        90 - zenith[compared], abs=TOLERANCE_DEG
    )
