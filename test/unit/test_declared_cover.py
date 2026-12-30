"""The values declared on the land cover (gh#3547)."""

from __future__ import annotations

from edited_sample import sample_with
import pytest

from supy.data_model.core.type import POROSITY_EVETR
from supy.data_model.validation.normalise import normalise_config
from supy.data_model.validation.rules.canopy_kernels import canopy_plan_area
from supy.data_model.validation.value_uses import Outcome, RunValues

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

COVER = "sites[0].properties.land_cover"
START = "sites[0].initial_states.dectr.porosity_id"
SURFACES = ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water")


def _outcome(name: str, edits: dict[str, object] | None = None) -> Outcome:
    run = RunValues(normalise_config(sample_with(edits or {})).data)
    return run.outcome(f"{COVER}@{name}")


def test_the_total_is_that_of_all_seven_surfaces():
    fractions = {f"{COVER}.{name}.sfr": 2.0**-n for n, name in enumerate(SURFACES)}
    assert _outcome("area_total", fractions).value == pytest.approx(2 - 2.0**-6)


@pytest.mark.parametrize("name", SURFACES)
def test_the_total_waits_for_every_fraction(name):
    path = f"{COVER}.{name}.sfr"
    assert _outcome("area_total", {path: None}).blocked_by == (path,)


def test_open_crowns_cover_less_ground():
    fractions = {"bldgs": 0.3, "evetr": 0.1, "dectr": 0.2}
    edits = {f"{COVER}.{name}.sfr": share for name, share in fractions.items()}
    expected = 0.3 + 0.1 * (1 - POROSITY_EVETR) + 0.2 * (1 - 0.25)
    found = _outcome("canopy_plan_area", {**edits, START: 0.25})
    assert found.value == pytest.approx(expected)
    assert canopy_plan_area(fractions, {"start": 0.25}) == found.value


def test_without_deciduous_trees_their_porosity_is_not_asked_for():
    edits = {f"{COVER}.dectr.sfr": 0.0, START: None}
    assert _outcome("canopy_plan_area", edits).state == "value"
    edits[f"{COVER}.dectr.sfr"] = 0.02
    assert _outcome("canopy_plan_area", edits).blocked_by == (START,)
