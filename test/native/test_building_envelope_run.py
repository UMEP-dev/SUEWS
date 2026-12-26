"""A run is the same with and without ``building_archetype.envelope`` (#3318)."""

from edited_sample import sample_with
import pandas as pd
import pytest

from supy import SUEWSSimulation

pytestmark = [
    pytest.mark.native,
    pytest.mark.core,
    pytest.mark.rust,
    pytest.mark.contract("C-STRICT"),
]

LAYER = {
    "thickness": 0.105,
    "conductivity": 0.77,
    "density": 1750,
    "specific_heat_capacity": 1000,
}
ENVELOPE = {
    **{element: [LAYER] for element in ("wall", "roof", "window", "ground_floor")},
    "internal_mass": {"density": 1750, "specific_heat_capacity": 1000},
    "wall_by_height": [[LAYER]] * 3,
    "roof_by_height": [[LAYER]] * 3,
}


def test_run_does_not_use_the_envelope(sample_forcing_parsed) -> None:
    """No scheme reads the block yet, not even STEBBS, which reads what is beside it."""
    _state, forcing = sample_forcing_parsed(288)
    one_day = {
        "model.control.start_time": "2012-01-01",
        "model.control.end_time": "2012-01-01",
        "model.physics.stebbs.enabled": True,
    }
    outputs = []
    for envelope in ({}, {"sites[0].properties.building_archetype.envelope": ENVELOPE}):
        sim = SUEWSSimulation(sample_with({**one_day, **envelope}))
        sim.update_forcing(forcing)
        sim.run()
        outputs.append(sim.results)

    pd.testing.assert_frame_equal(*outputs, check_exact=True)
