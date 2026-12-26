"""The check of the heat capacity share and the model draw one line (#2999)."""

from __future__ import annotations

from edited_sample import sample_with
import pytest

from supy import SUEWSKernelError, SUEWSSimulation
from supy.data_model.validation.catalogue import stebbs_rules
from supy.data_model.validation.rules.hard_invariants import (
    stebbs_outer_capacity_share,
)

pytestmark = [
    pytest.mark.native,
    pytest.mark.core,
    pytest.mark.contract("C-VALID"),
]

ARCHETYPE = "sites[0].properties.building_archetype"
QUANTITIES = ("thickness", "conductivity", "density", "specific_heat_capacity")
ALUMINIUM = {"conductivity": 160.0, "density": 2700.0, "specific_heat_capacity": 880.0}
PARAMETERISE = {
    "model.physics.storage_heat": "stebbs",
    "model.physics.ohm_inc_qf": "exclude",
    "model.physics.net_radiation": "ldown_ss_air",
    "model.physics.stebbs.enabled": True,
    "model.physics.stebbs.capacitance": "parameterise",
}


def _limit(whole, outer, low: float, high: float) -> tuple[float, float]:
    """Return outer thicknesses just inside and just outside the limit between two.

    They are 1 part in 10^9 from it, which leaves room for other libraries to round
    a logarithm in another way, but not for other constants in the formula.
    """

    def inside(thickness: float) -> bool:
        share = stebbs_outer_capacity_share(whole, {**outer, "thickness": thickness})
        return 0 < share < 1

    low_is_inside = inside(low)
    assert inside(high) != low_is_inside
    for _ in range(60):
        middle = (low + high) / 2
        if inside(middle) == low_is_inside:
            low = middle
        else:
            high = middle
    thicknesses = (low * (1 - 1e-9), high * (1 + 1e-9))
    return thicknesses if low_is_inside else thicknesses[::-1]


def test_limits_are_those_of_the_model(sample_forcing_parsed, monkeypatch) -> None:
    """The model takes a share just inside a limit and stops just outside."""
    # The check refuses half of the values here, so turn it off.
    monkeypatch.setattr(stebbs_rules, "_capacity_share", lambda *_: None)
    _state, forcing = sample_forcing_parsed(288)
    archetype = sample_with({})["sites"][0]["properties"]["building_archetype"]

    def stopped(facet: str, outer: dict[str, float], thickness: float) -> bool:
        """Return whether the model stops because of the share.

        So close to a limit, half of the element holds next to no heat, and the
        run can stop later on, with code 110. That is not about the formula.
        """
        layer = {
            f"{ARCHETYPE}.{name}_{facet}_outer": {"value": value}
            for name, value in {**outer, "thickness": thickness}.items()
        }
        sim = SUEWSSimulation(sample_with({**PARAMETERISE, **layer}))
        sim.update_forcing(forcing)
        try:
            sim.run(start_date=forcing.index[0], end_date=forcing.index[1])
        except SUEWSKernelError as stop:
            return stop.code == 102
        return False

    for facet, material, low, high in (
        ("roof", {}, 0.1, 0.2),  # to a share of 1
        ("wall", ALUMINIUM, 0.003, 0.02),  # to a share of 0
    ):
        whole, outer = (
            {name: archetype[f"{name}_{facet}{layer}"]["value"] for name in QUANTITIES}
            for layer in ("", "_outer")
        )
        outer |= material
        taken, refused = _limit(whole, outer, low, high)
        assert not stopped(facet, outer, taken)
        assert stopped(facet, outer, refused)
