"""Carbon uptake of mixed vegetation in the general biogenic CO2 model (#3293)."""

from copy import deepcopy

import numpy as np
import pytest

from supy import SUEWSSimulation
from supy.data_model.core.physics_written import respell_options
from supy.util import SUEWS_MISSING

pytestmark = [pytest.mark.physics, pytest.mark.contract("C-RESPONSE")]

VEGETATION = ("evetr", "dectr", "grass")
COEFFICIENTS = {
    "alpha_bio_co2": {"evetr": 0.004, "dectr": 0.005, "grass": 0.007},
    "beta_bio_co2": {"evetr": 8.0, "dectr": 9.0, "grass": 12.0},
    "theta_bio_co2": {"evetr": 0.96, "dectr": 0.9, "grass": 0.8},
}
AREAS = {
    "all_types": {"paved": 0.4, "evetr": 0.1, "dectr": 0.2, "grass": 0.3},
    "no_evergreen": {"paved": 0.5, "dectr": 0.2, "grass": 0.3},
}


@pytest.fixture(scope="module")
def uptake(sample_config_loaded, sample_data_loaded):
    """Carbon uptake on one summer day, by land cover and choice of coefficients.

    ``mixed`` gives each vegetation type its own coefficients, and ``average``
    gives all of them the average weighted by area. ``mixed_missing`` is ``mixed``
    with the missing-value code for the evergreen type, which has no area there:
    the kernel then takes the average over the types that are present.
    """
    base = sample_config_loaded.model_dump(mode="json")
    respell_options(base)
    base["model"]["physics"]["emissions"] = {
        "heat": "J11",
        "co2": {"anthropogenic": "qf_linked", "biogenic": "bellucco_general"},
    }
    base["model"]["control"].update(start_time="2012-06-15", end_time="2012-06-15")
    forcing = sample_data_loaded[1].loc["2012-06-15 00:05:00":"2012-06-16 00:00:00"]

    def run(areas, coefficients):
        config = deepcopy(base)
        land = config["sites"][0]["properties"]["land_cover"]
        for surface in ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water"):
            land[surface]["sfr"] = {"value": areas.get(surface, 0.0)}
        for name, values in coefficients.items():
            for surface in VEGETATION:
                land[surface][name] = {"value": values[surface]}
        simulation = SUEWSSimulation()
        simulation.update_config(config, auto_load_forcing=False)
        simulation.update_forcing(forcing.copy())
        return simulation.run(n_jobs=1).df["SUEWS"]["FcPhoto"].to_numpy(dtype=float)

    def averaged(areas, values):
        weights = [areas.get(surface, 0.0) for surface in VEGETATION]
        average = np.average([values[s] for s in VEGETATION], weights=weights)
        return dict.fromkeys(VEGETATION, float(average))

    results = {}
    for cover, areas in AREAS.items():
        average = {name: averaged(areas, v) for name, v in COEFFICIENTS.items()}
        results[cover, "mixed"] = run(areas, COEFFICIENTS)
        results[cover, "average"] = run(areas, average)
    without_evergreen = {
        name: values | {"evetr": SUEWS_MISSING} for name, values in COEFFICIENTS.items()
    }
    results["no_evergreen", "mixed_missing"] = run(
        AREAS["no_evergreen"], without_evergreen
    )
    return results


@pytest.mark.parametrize(
    "cover,coefficients",
    [
        ("all_types", "mixed"),
        ("no_evergreen", "mixed"),
        ("no_evergreen", "mixed_missing"),
    ],
)
def test_mixed_vegetation_takes_up_carbon_as_its_average(cover, coefficients, uptake):
    """Different coefficients act through their average weighted by area.

    The model has one light response curve for the site (Bellucco et al. 2017,
    Eq. 6), so types with different coefficients and types that all have the
    average give the same uptake. The kernel divided the average once more by
    the sum of the coefficients, which more than doubled the uptake.
    """
    expected = uptake[cover, "average"]

    assert expected.min() < -0.5
    np.testing.assert_allclose(uptake[cover, coefficients], expected, rtol=1e-9)
