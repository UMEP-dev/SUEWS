"""What the cleanup of wall and window parameters clears, and what it keeps.

At ``ratio_window_to_wall == 1`` the cleanup proposes clearing the external wall.
Under ``capacitance: parameterise`` the kernel reads the wall's thickness, density
and heat capacity at any ratio, and the typed check demands them, so clearing them
once turned a configuration that runs into one that does not (gh#2661). The rule's
row in ``test_validator_rule_catalogue.py`` covers a ratio of 0.
"""

from __future__ import annotations

from copy import deepcopy

import pytest

import supy
from supy._env import trv_supy_module  # ruff: ignore[import-private-name]
from supy.data_model.core._yaml_io import (  # ruff: ignore[import-private-name]
    safe_load_yaml,
)
from supy.data_model.validation.pipeline.patches import plan_stebbsmethod_wwr_patches

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID", "C-ERROR"),
]

# Named here, not taken from the source constants, so that a name dropped there
# fails a test instead of moving what the test expects.
WALL = {
    "building_archetype.thickness_wall",
    "building_archetype.conductivity_wall",
    "building_archetype.density_wall",
    "building_archetype.specific_heat_capacity_wall",
    "building_archetype.emissivity_wall_external",
    "building_archetype.emissivity_wall_internal",
    "building_archetype.transmissivity_wall_external",
    "building_archetype.absorptivity_wall_external",
    "building_archetype.reflectivity_wall_external",
    "stebbs.convection_coefficient_wall_external",
    "stebbs.convection_coefficient_wall_internal",
}
WINDOW = {
    "building_archetype.thickness_window",
    "building_archetype.conductivity_window",
    "building_archetype.density_window",
    "building_archetype.specific_heat_capacity_window",
    "building_archetype.emissivity_window_external",
    "building_archetype.emissivity_window_internal",
    "building_archetype.transmissivity_window_external",
    "building_archetype.absorptivity_window_external",
    "building_archetype.reflectivity_window_external",
    "stebbs.convection_coefficient_window_external",
    "stebbs.convection_coefficient_window_internal",
}


def _all_glass_config(**switches: object) -> dict:
    """Return the bundled sample with STEBBS on and a window-to-wall ratio of 1."""
    sample = trv_supy_module / "sample_data" / "sample_config.yml"
    config = safe_load_yaml(sample.read_text(encoding="utf-8"))
    config["model"]["physics"]["stebbs"].update({"enabled": True, **switches})
    archetype = config["sites"][0]["properties"]["building_archetype"]
    archetype["ratio_window_to_wall"] = {"value": 1.0}
    return config


@pytest.mark.parametrize(
    ("switches", "kept"),
    [
        ({"capacitance": "default"}, set()),
        (
            {"capacitance": "parameterise"},
            {"thickness_wall", "density_wall", "specific_heat_capacity_wall"},
        ),
        ({"same_albedo_wall": "enabled"}, {"reflectivity_wall_external"}),
        ({"same_emissivity_wall": "enabled"}, {"emissivity_wall_external"}),
        # An unknown value may be a mistyped option: what it would need is kept.
        ({"same_albedo_wall": "unknown"}, {"reflectivity_wall_external"}),
    ],
)
def test_which_wall_parameters_an_all_glass_building_keeps(switches, kept):
    plan = plan_stebbsmethod_wwr_patches(_all_glass_config(**switches))
    cleared = {
        patch.path.removeprefix("sites[0].properties.") for patch in plan.patches
    }
    assert cleared == WALL - {f"building_archetype.{name}" for name in kept}
    # Each one is told by its name, and that it is cleared.
    assert {step.parameter for step in plan.adjustments} == cleared
    assert {(step.rule_id, step.code, step.new_value) for step in plan.adjustments} == {
        ("wwr_wall_window_cleanup", "field.unused_value", "null")
    }


def test_each_site_is_judged_by_its_own_ratio():
    config = _all_glass_config(capacitance="default")
    first = config["sites"][0]
    for gridiv, ratio in ((2, 0.4), (3, 0.0)):
        site = deepcopy(first) | {"gridiv": gridiv}
        archetype = site["properties"]["building_archetype"]
        archetype["ratio_window_to_wall"] = {"value": ratio}
        config["sites"].append(site)
    cleared = {"sites[0]": set(), "sites[1]": set(), "sites[2]": set()}
    for patch in plan_stebbsmethod_wwr_patches(config).patches:
        site, _, path = patch.path.partition(".properties.")
        cleared[site].add(path)
    assert cleared == {"sites[0]": WALL, "sites[1]": set(), "sites[2]": WINDOW}


@pytest.mark.parametrize("switches", [{"capacitance": "unknown"}, {"enabled": False}])
def test_nothing_is_cleared_while_nobody_knows_what_is_read(switches):
    config = _all_glass_config(**switches)
    assert not plan_stebbsmethod_wwr_patches(config).patches


def test_an_all_glass_building_runs_without_what_the_cleanup_clears():
    config = _all_glass_config(capacitance="parameterise")
    config = plan_stebbsmethod_wwr_patches(config).apply_to_dict(config)
    archetype = config["sites"][0]["properties"]["building_archetype"]
    assert archetype["conductivity_wall"]["value"] is None
    report = supy.validate_config(config, mode="dev", science_fixes="suggest")
    assert report.verdict == "config_runnable", [e.message for e in report.errors]
