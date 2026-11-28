"""Physical consistency of the shipped sample configuration (gh#2323).

The shipped ``sample_config.yml`` is the configuration users copy first, but
many of its values are inert under the default physics (NARP + OHM), so no
simulation test reads them. These tests check the cross-field relations that
must hold for the sample to describe one physically coherent site, whatever
physics option a user later switches on.

Each check states the relation it enforces. A failure means the sample
disagrees with itself, not that a value is out of range.
"""

from __future__ import annotations

from itertools import pairwise
import math

import pytest
import yaml

from supy._env import trv_supy_module  # ruff: ignore[import-private-name]

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-VALID")]

# Fractions in the sample are written to two decimal places.
FRACTION_TOL = 0.005
# Derived geometric quantities are rounded when written to the sample.
DERIVED_REL_TOL = 0.05
SURFACES = ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water")


def _value(node):
    """Return the bare value of a ``{value: ...}`` wrapper or a plain value."""
    if isinstance(node, dict) and "value" in node:
        return node["value"]
    return node


@pytest.fixture(scope="module")
def site_properties() -> dict:
    """Load the first site's ``properties`` block from the shipped sample."""
    text = (trv_supy_module / "sample_data" / "sample_config.yml").read_text(
        encoding="utf-8"
    )
    return yaml.safe_load(text)["sites"][0]["properties"]


@pytest.fixture(scope="module")
def morphology(site_properties: dict) -> dict:
    """Collect the land-cover and vertical-layer values the checks relate."""
    land_cover = site_properties["land_cover"]
    layers = site_properties["vertical_layers"]
    bldgs = land_cover["bldgs"]
    return {
        "sfr": {
            name: _value(lc["sfr"])
            for name, lc in land_cover.items()
            if name in SURFACES
        },
        "bldgh": _value(bldgs["bldgh"]),
        "h_std": _value(site_properties["h_std"]),
        "n_buildings": _value(site_properties["n_buildings"]),
        "surfacearea": _value(site_properties["surfacearea"]),
        "lambda_c": _value(site_properties["lambda_c"]),
        "height_tree": max(
            _value(land_cover["dectr"]["height_deciduous_tree"]),
            _value(land_cover["evetr"]["height_evergreen_tree"]),
        ),
        "nlayer": _value(layers["nlayer"]),
        "height": _value(layers["height"]),
        "building_frac": _value(layers["building_frac"]),
        "building_scale": _value(layers["building_scale"]),
        "veg_frac": _value(layers["veg_frac"]),
        "veg_scale": _value(layers["veg_scale"]),
    }


def test_land_cover_fractions_sum_to_one(morphology):
    """The seven land-cover fractions partition the plan area."""
    assert math.isclose(sum(morphology["sfr"].values()), 1.0, abs_tol=1e-9)


def test_layer_arrays_match_nlayer(morphology):
    """Each per-layer array has nlayer entries; height has nlayer + 1 bounds."""
    nlayer = morphology["nlayer"]
    assert len(morphology["height"]) == nlayer + 1
    for key in ("building_frac", "building_scale", "veg_frac", "veg_scale"):
        assert len(morphology[key]) == nlayer, key


def test_height_grid_starts_at_ground_and_increases(morphology):
    """Layer bounds start at the ground and increase strictly."""
    height = morphology["height"]
    assert math.isclose(height[0], 0.0, abs_tol=1e-12)
    assert all(upper > lower for lower, upper in pairwise(height))


def test_lowest_building_layer_equals_building_land_cover(morphology):
    """At the ground, the building plan fraction is the building footprint."""
    assert math.isclose(
        morphology["building_frac"][0],
        morphology["sfr"]["bldgs"],
        abs_tol=FRACTION_TOL,
    )


def test_building_fraction_does_not_increase_with_height(morphology):
    """Buildings cannot cover more plan area higher up than lower down."""
    frac = morphology["building_frac"]
    assert all(upper <= lower for lower, upper in pairwise(frac))


def test_domain_top_contains_the_building_height_distribution(morphology):
    """The top bound lies above nearly all buildings (mean + 2 h_std)."""
    top = morphology["height"][-1]
    assert top >= morphology["bldgh"] + 2.0 * morphology["h_std"]


def test_building_profile_preserves_mean_building_height(morphology):
    """Building volume over footprint is the mean building height."""
    height = morphology["height"]
    volume = sum(
        frac * (upper - lower)
        for frac, lower, upper in zip(morphology["building_frac"], height, height[1:])
    )
    mean_height = volume / morphology["building_frac"][0]
    assert math.isclose(mean_height, morphology["bldgh"], rel_tol=DERIVED_REL_TOL)


def test_building_scale_matches_footprint_size(morphology):
    """building_scale is the side of the mean footprint, sqrt(lambda_p A / N)."""
    footprint_side = math.sqrt(
        morphology["sfr"]["bldgs"]
        * morphology["surfacearea"]
        / morphology["n_buildings"]
    )
    for scale in morphology["building_scale"]:
        assert math.isclose(scale, footprint_side, rel_tol=DERIVED_REL_TOL)


def test_lowest_vegetation_layer_equals_tree_land_cover(morphology):
    """At the ground, the vegetation plan fraction is the tree cover."""
    tree_cover = morphology["sfr"]["dectr"] + morphology["sfr"]["evetr"]
    assert math.isclose(morphology["veg_frac"][0], tree_cover, abs_tol=FRACTION_TOL)


def test_no_vegetation_above_tree_height(morphology):
    """Layers whose base is at or above the tallest tree hold no vegetation."""
    height = morphology["height"]
    for idx, base in enumerate(height[:-1]):
        if base >= morphology["height_tree"]:
            assert math.isclose(morphology["veg_frac"][idx], 0.0, abs_tol=1e-12), idx
            assert math.isclose(morphology["veg_scale"][idx], 0.0, abs_tol=1e-12), idx


def test_lambda_c_matches_vertical_geometry(morphology):
    """lambda_c is roof plus wall area over plan area.

    Roof area is the footprint, building_frac[0]. Wall area per layer is the
    perimeter per unit plan area, 4 * building_frac / building_scale, times
    the layer depth: the same relation the kernel uses for sfr_wall.
    """
    height = morphology["height"]
    wall_area = sum(
        4.0 * frac / scale * (upper - lower)
        for frac, scale, lower, upper in zip(
            morphology["building_frac"],
            morphology["building_scale"],
            height,
            height[1:],
        )
    )
    expected = morphology["building_frac"][0] + wall_area
    assert math.isclose(morphology["lambda_c"], expected, rel_tol=DERIVED_REL_TOL)
