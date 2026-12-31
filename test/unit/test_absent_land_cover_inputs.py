"""Inputs that absent land covers need not give (gh#3274, gh#3276).

The cases are the examples of the two issues and, from "all values of an absent
soil" and "evergreen trees alone" on, counter-examples written by a reviewer who
only had the text of the issues.
"""

from __future__ import annotations

from typing import Any

from edited_sample import sample_with
import pytest

from supy.data_model import SUEWSConfig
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
        {**NO_GRASS, "bsoil.ohm_threshold_wet_dry": None},
        [],
    ),
    "a start that is no albedo": (
        {**NO_GRASS, "sites[0].initial_states.grass.alb_id": 1.2},
        ["sites[0].initial_states.grass.alb_id"],
    ),
    # What the area needs is asked for once the area is known.
    "a fraction that is left out": (
        {"grass.sfr": ..., **NO_COEFFICIENTS},
        ["grass.sfr"],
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


NO_PLANTS = {"dectr.sfr": 0.0, "grass.sfr": 0.0, "paved.sfr": 0.48}
CONDUCTANCE = "sites[0].properties.conductance"
NO_BLOCK = {CONDUCTANCE: ...}

CONDUCTANCE_EXAMPLES: dict[str, tuple[dict[str, Any], list[str]]] = {
    "no block": ({**NO_PLANTS, **NO_BLOCK}, []),
    "one value left out": ({**NO_PLANTS, f"{CONDUCTANCE}.g_sm": ...}, []),
    "one null value": ({**NO_PLANTS, f"{CONDUCTANCE}.g_sm": None}, []),
    "plants without the block": (NO_BLOCK, [CONDUCTANCE]),
    "a little grass": (
        {
            **NO_PLANTS,
            "grass.sfr": 0.01,
            "paved.sfr": 0.47,
            f"{CONDUCTANCE}.g_sm": ...,
        },
        [f"{CONDUCTANCE}.g_sm"],
    ),
    "evergreen trees alone": (
        {**NO_PLANTS, "evetr.sfr": 0.02, "paved.sfr": 0.46, **NO_BLOCK},
        [CONDUCTANCE],
    ),
    "a fraction that is left out": (
        {**NO_PLANTS, "evetr.sfr": ..., **NO_BLOCK},
        ["evetr.sfr"],
    ),
    "a wrong fraction and no other plants": (
        {**NO_PLANTS, "dectr.sfr": -0.1, "paved.sfr": 0.58, **NO_BLOCK},
        ["dectr.sfr"],
    ),
    # Values that are left out are asked for once the fraction is right.
    "a wrong fraction beside grass, no block": (
        {"dectr.sfr": -0.1, "paved.sfr": 0.55, **NO_BLOCK},
        ["dectr.sfr"],
    ),
    "a wrong fraction beside grass, a null value": (
        {"dectr.sfr": -0.1, "paved.sfr": 0.55, f"{CONDUCTANCE}.g_sm": None},
        [f"{CONDUCTANCE}.g_sm", "dectr.sfr"],
    ),
    "a null value with plants": (
        {f"{CONDUCTANCE}.th": None},
        [f"{CONDUCTANCE}.th"],
    ),
}


@pytest.mark.parametrize("example", CONDUCTANCE_EXAMPLES)
def test_only_a_site_with_plants_is_asked_for_conductance(example):
    changes, refused = CONDUCTANCE_EXAMPLES[example]
    assert _refused_for(changes) == [_full(path) for path in refused]


def test_missing_conductance_stays_missing_in_the_state_table():
    """As zeros the values would pass once the site is given plants."""
    changes = {**NO_PLANTS, **NO_BLOCK}
    config = sample_with({_full(path): value for path, value in changes.items()})
    state = SUEWSConfig.from_dict(config).to_df_state()
    assert state[["g_max", "g_sm", "kmax", "th"]].isna().all(axis=None)
    SUEWSConfig.from_df_state(state).validate_for_engine()

    state["sfr_surf", "(4,)"] = 0.1
    state["sfr_surf", "(0,)"] -= 0.1
    with pytest.raises(ValueError, match="conductance needs numbers for g_max"):
        SUEWSConfig.from_df_state(state).validate_for_engine()


def test_only_a_value_without_a_default_can_be_missing_in_the_state_table():
    """An empty cell of any other field is read as before."""
    state = SUEWSConfig.from_dict(sample_with({})).to_df_state()
    for column in ("sfr_surf", "wetthresh_surf", "statelimit_surf"):
        state[column, "(0,)"] = float("nan")
    paved = SUEWSConfig.from_df_state(state).sites[0].properties.land_cover.paved
    assert paved.sfr is None
    assert paved.wet_threshold is not None
    assert paved.state_limit is not None
