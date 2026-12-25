"""Inputs that a land cover without area need not give (gh#3274).

The cases are the examples of the issue and, from "all values of an absent soil"
on, counter-examples written by a reviewer who only had the text of the issue.
"""

from __future__ import annotations

from typing import Any

from edited_sample import sample_with
import pytest

from supy.data_model.validation import validate_config

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

LAND = "sites[0].properties.land_cover"
NO_GRASS = {"grass.sfr": 0.0, "paved.sfr": 0.46}
LITTLE_GRASS = {"grass.sfr": 0.01, "paved.sfr": 0.45}
SWAPPED = {"grass.alb_min": 0.5, "grass.alb_max": 0.2}
NO_COEFFICIENTS = {"grass.ohm_coef": ...}

# What is changed on the land covers, and the fields that a run is refused for.
EXAMPLES: dict[str, tuple[dict[str, Any], list[str]]] = {
    "nothing left out": (NO_GRASS, []),
    "coefficients": ({**NO_GRASS, **NO_COEFFICIENTS}, []),
    "a threshold": ({**NO_GRASS, "grass.ohm_threshold_summer_winter": None}, []),
    "albedo limits in the wrong order": ({**NO_GRASS, **SWAPPED}, []),
    "a limit that is no albedo": (
        {**NO_GRASS, "grass.alb_max": 1.5},
        ["grass.alb_max"],
    ),
    "coefficients of a little grass": (
        {**LITTLE_GRASS, **NO_COEFFICIENTS},
        ["grass.ohm_coef"],
    ),
    "albedo limits of a little grass": (
        {**LITTLE_GRASS, **SWAPPED},
        ["grass.alb_min"],
    ),
    "all values of an absent soil": (
        {
            **NO_GRASS,
            "bsoil.ohm_coef": ...,
            "bsoil.ohm_threshold_summer_winter": None,
            "bsoil.ohm_threshold_wet_dry": None,
        },
        [],
    ),
    "a threshold that needs a soil store": (
        {**NO_GRASS, "water.ohm_threshold_wet_dry": None},
        [],
    ),
    "a start that is no albedo": (
        {**NO_GRASS, "sites[0].initial_states.grass.alb_id": 1.2},
        ["sites[0].initial_states.grass.alb_id"],
    ),
    "a fraction that is left out": (
        {"grass.sfr": ..., "paved.sfr": 0.317143, **NO_COEFFICIENTS},
        ["grass.ohm_coef"],
    ),
}


def _refused_for(changes: dict[str, Any]) -> list[str]:
    """Return every field that the sample is refused for after *changes*."""
    config = sample_with({_full(path): value for path, value in changes.items()})
    report = validate_config(config, mode="public", forcing="off")
    return sorted({finding.yaml_path for finding in report.errors})


def _full(path: str) -> str:
    return path if path.startswith("sites") else f"{LAND}.{path}"


@pytest.mark.parametrize("example", EXAMPLES)
def test_a_land_cover_is_asked_for_what_its_area_needs(example):
    changes, refused = EXAMPLES[example]
    assert _refused_for(changes) == [_full(path) for path in refused]


def test_a_wrong_fraction_is_reported_first():
    """Whether the order matters is known once the fraction is right."""
    changes = {"grass.sfr": -0.1, "paved.sfr": 0.56, **SWAPPED}
    assert _refused_for(changes) == [_full("grass.sfr")]
