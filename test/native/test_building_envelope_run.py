"""Which runs use ``building_archetype.envelope``, and how (#3318 to #3320)."""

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


ONE_DAY = {
    "model.control.start_time": "2012-01-01",
    "model.control.end_time": "2012-01-01",
}
PLACE = "sites[0].properties.building_archetype.envelope"
#: Outer brick, mineral wool, inner brick: the two bricks are cut in two, the inner
#: part 1.5 times as thick as the outer one.
WALL = [
    LAYER,
    {
        "thickness": 0.05,
        "conductivity": 0.042,
        "density": 12,
        "specific_heat_capacity": 1030,
    },
    LAYER,
]
WALL_LAYERS = {
    "dz": [0.042, 0.063, 0.05, 0.042, 0.063],
    "k": [0.77, 0.77, 0.042, 0.77, 0.77],
    "rho_cp": [1.75e6, 1.75e6, 12360.0, 1.75e6, 1.75e6],
}


@pytest.fixture(scope="module")
def run_day():
    """Run the sample with some changes for a day."""
    forcing = SUEWSSimulation.from_sample_data().forcing

    def _run(changes: dict) -> pd.DataFrame:
        sim = SUEWSSimulation(sample_with({**ONE_DAY, **changes}))
        sim.update_forcing(forcing)
        return sim.run().df

    return _run


def test_stebbs_does_not_use_the_envelope(run_day) -> None:
    """STEBBS reads what is beside the block, not the block."""
    stebbs = {"model.physics.stebbs.enabled": True}

    pd.testing.assert_frame_equal(
        run_day(stebbs), run_day({**stebbs, PLACE: ENVELOPE}), check_exact=True
    )


def test_ehc_solves_the_layers_that_the_envelope_gives(run_day) -> None:
    """The run is that with the same layers written in ``vertical_layers``."""
    ehc = {
        "model.physics.storage_heat": "ehc",
        "model.physics.net_radiation": {"spartacus": {"ldown": "air"}},
    }
    walls = [
        f"sites[0].properties.vertical_layers.walls[{i}].thermal_layers"
        for i in range(3)
    ]
    written = run_day({**ehc, **dict.fromkeys(walls, WALL_LAYERS)})
    derived = run_day({**ehc, PLACE: {"wall": WALL}, **dict.fromkeys(walls, ...)})

    # The layers agree to rounding, not to the last bit.
    pd.testing.assert_frame_equal(written, derived, rtol=1e-6)
    assert not written["SUEWS"]["QS"].equals(run_day(ehc)["SUEWS"]["QS"])


def test_ehc_solves_the_slab_that_the_envelope_gives(run_day) -> None:
    """Without SPARTACUS the run is that with the same slab written in ``bldgs``.

    A wall and a roof of one layer, two square metres of wall for each of roof.
    """
    ehc = {"model.physics.storage_heat": "ehc"}
    slab = "sites[0].properties.land_cover.bldgs.thermal_layers"
    archetype = "sites[0].properties.building_archetype"
    areas = {
        f"{archetype}.area_wall_external": 200.0,
        f"{archetype}.area_footprint": 100,
    }
    shares = [1.5**i / 13.1875 for i in range(5)]
    by_hand = {
        "dz": [0.105 * share for share in shares],
        "k": [3 * 0.77] * 5,
        "rho_cp": [3 * 1.75e6] * 5,
    }
    written = run_day({**ehc, slab: by_hand})
    derived = run_day({**ehc, **areas, PLACE: {"wall": [LAYER], "roof": [LAYER]}})

    pd.testing.assert_frame_equal(written, derived, rtol=1e-6)
    assert not written["SUEWS"]["QS"].equals(run_day(ehc)["SUEWS"]["QS"])
