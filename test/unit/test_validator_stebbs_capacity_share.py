"""The check of the calculated heat capacity share: the examples of #2999, as stated."""

from __future__ import annotations

from typing import Any

from edited_sample import sample_with
import pytest

import supy
from supy.data_model.core import SUEWSConfig

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-VALID")]

RULE = "stebbs_outer_capacity_share"
CODE = "stebbs.capacity_share_out_of_range"
PARAMETERISE = {
    "model.physics.storage_heat": "stebbs",
    "model.physics.ohm_inc_qf": "exclude",
    "model.physics.net_radiation": "ldown_ss_air",
    "model.physics.stebbs.enabled": True,
    "model.physics.stebbs.capacitance": "parameterise",
}


def _archetype(site: int = 0, **values: Any) -> dict[str, Any]:
    block = f"sites[{site}].properties.building_archetype"
    return {f"{block}.{name}": {"value": value} for name, value in values.items()}


THICK_ROOF = {"thickness_roof_outer": 1.0}
ALUMINIUM_WALL = {
    "thickness_wall_outer": 0.003,
    "conductivity_wall_outer": 160,
    "density_wall_outer": 2700,
    "specific_heat_capacity_wall_outer": 880,
}


def _found(config: dict[str, Any]) -> list[tuple[int, str]]:
    """Return the site and the field of each finding of the rule."""
    report = supy.validate_config(
        config, mode="dev", forcing="off", science_fixes="suggest"
    )
    found = [issue for issue in report.issues if issue.rule_id == RULE]
    assert all((issue.severity, issue.code) == ("ERROR", CODE) for issue in found)
    assert not (found and report.is_valid)
    return [(issue.site_index, issue.yaml_path.rpartition(".")[2]) for issue in found]


ROOF, WALL = (0, "thickness_roof_outer"), (0, "thickness_wall_outer")


@pytest.mark.parametrize(
    ("changes", "expected"),
    [
        # The examples of the issue.
        ({}, []),
        (THICK_ROOF, [ROOF]),
        (ALUMINIUM_WALL, [WALL]),
        # Those of a reader who had only the text of the issue.
        ({"thickness_wall_outer": 0.3}, []),
        ({**THICK_ROOF, **ALUMINIUM_WALL}, [WALL, ROOF]),
        ({**THICK_ROOF, "thickness_wall_outer": 0.3}, [ROOF]),
        ({**ALUMINIUM_WALL, "density_roof_outer": None}, [WALL]),
        ({**THICK_ROOF, "conductivity_wall_outer": 0}, [ROOF]),
        # Each of these is left to the check of the value itself.
        ({"thickness_roof_outer": 0}, []),
        ({"thickness_wall_outer": -0.1}, []),
        ({**THICK_ROOF, "specific_heat_capacity_roof_outer": None}, []),
        ({"density_wall_outer": -2700, "specific_heat_capacity_wall_outer": -880}, []),
        ({**THICK_ROOF, "conductivity_roof_outer": 0}, []),
        ({**THICK_ROOF, "thickness_roof": 0}, []),
        # A whole wall of 6 cm of concrete, without insulation.
        (
            {
                f"{quantity}_wall{layer}": value
                for quantity, value in {
                    "thickness": 0.06,
                    "conductivity": 1.7,
                    "density": 2300,
                    "specific_heat_capacity": 900,
                }.items()
                for layer in ("", "_outer")
            },
            [WALL],
        ),
    ],
)
def test_share_of_wall_and_roof(changes, expected) -> None:
    """A share outside 0 to 1 is refused, for the wall and the roof on their own."""
    found = _found(sample_with({**PARAMETERISE, **_archetype(**changes)}))
    assert sorted(found) == sorted(expected)


@pytest.mark.parametrize(
    "option",
    [
        {"model.physics.stebbs.capacitance": "default"},
        {"model.physics.stebbs.capacitance": "provided"},
        {"model.physics.stebbs.enabled": False, "model.physics.storage_heat": "ohm"},
    ],
)
def test_share_that_the_run_does_not_calculate(option) -> None:
    """Without ``parameterise``, or without STEBBS, there is no share to refuse."""
    changes = _archetype(**THICK_ROOF, **ALUMINIUM_WALL)
    assert not _found(sample_with({**PARAMETERISE, **changes, **option}))


def test_an_outer_layer_that_is_left_out_is_named_and_not_judged() -> None:
    """No share can be calculated without it, so only the missing values are errors."""
    config = sample_with(PARAMETERISE)
    archetype = config["sites"][0]["properties"]["building_archetype"]
    left_out = [name for name in archetype if name.endswith("_wall_outer")]
    assert len(left_out) == 4
    for name in left_out:
        del archetype[name]
    report = supy.validate_config(config, mode="dev", forcing="off")
    assert RULE not in {issue.rule_id for issue in report.issues}
    for name in left_out:
        assert len([i for i in report.errors if name in i.message]) == 1, name


def test_each_site_on_its_own() -> None:
    """The finding names the site with the bad roof."""
    config = sample_with(PARAMETERISE)
    config["sites"].append({**sample_with(PARAMETERISE)["sites"][0], "gridiv": 2})
    archetype = config["sites"][1]["properties"]["building_archetype"]
    archetype["thickness_roof_outer"] = {"value": 1.0}
    assert _found(config) == [(1, ROOF[1])]


@pytest.mark.parametrize(
    ("changes", "facet", "share"),
    [(THICK_ROOF, "roof", "1.05"), (ALUMINIUM_WALL, "wall", "-0.02")],
)
def test_message_and_loading(changes, facet, share) -> None:
    """The message says what to look at, and the model check refuses the file too."""
    config = sample_with({**PARAMETERISE, **_archetype(**changes)})
    with pytest.raises(ValueError, match="calculated share") as refused:
        SUEWSConfig.model_validate(config)
    text = str(refused.value)
    assert f"heat capacity of the {facet} outside the insulation is {share}" in text
    for quantity in ("thickness", "conductivity", "density", "specific_heat_capacity"):
        assert f"{quantity}_{facet}_outer" in text

    report = supy.validate_config(config, mode="dev", forcing="off")
    (issue,) = (issue for issue in report.issues if issue.rule_id == RULE)
    assert "stebbs.capacitance to provided" in issue.suggested_value
