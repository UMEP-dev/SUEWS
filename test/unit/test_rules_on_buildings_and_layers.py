"""Rules kept as data on buildings and vertical layers, beside the functions (gh#3567)."""

from __future__ import annotations

from collections import Counter
from importlib.resources import files
from typing import Any

from edited_sample import sample_for
import pytest

from supy.data_model.core.rule import Rule
from supy.data_model.core.rule_file import rules_in
from supy.data_model.validation import engine
from supy.data_model.validation.catalogue.rules_core import (
    RulesRegistry,
    ValidationContext,
)
from supy.data_model.validation.deciding_rules import (
    SETTING,
    STANDS_BESIDE,
    DecidingRules,
)
from supy.data_model.validation.rule_binding import compile_rules
from supy.data_model.validation.rule_check import check_config
import supy.data_model.validation.rules.layer_kernels as kernels

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

FILES = ("buildings", "layer_geometry", "spartacus")
STOP, DOUBT = "cannot run", "doubt"

HEIGHT = [0, 10, 20, 30]
BRICK = {
    "thickness": 0.105,
    "conductivity": 0.77,
    "density": 1750,
    "specific_heat_capacity": 1000,
}
TILE = {
    "thickness": 0.15,
    "conductivity": 1.3,
    "density": 2200,
    "specific_heat_capacity": 850,
}
#: Too large to calculate with.
ABSURD = {**BRICK, "density": 1e300, "specific_heat_capacity": 1e300}
AREAS = {"area_wall_external": 186.7, "area_footprint": 69.5}
OTHER_LAYERS = {
    "dz": [0.2, 0.1, 0.1, 0.5, 1.6],
    "k": [1.2, 1.1, 1.1, 1.5, 1.6],
    "rho_cp": [1.2e6] * 5,
}

ON_LAYERS = {
    "net_radiation": {"spartacus": {"ldown": "air"}},
    "storage_heat": "ehc",
}
ONE_SLAB = {
    "storage_heat": "ehc",
    **{f"building_archetype.{name}": area for name, area in AREAS.items()},
}
ENVELOPE = "building_archetype.envelope"
LAYERS = "vertical_layers"

_BLDGS, _BLDGS_SFR = "land_cover.bldgs", "land_cover.bldgs.sfr"
_EVETR, _DECTR = "land_cover.evetr", "land_cover.dectr"
_SHARE = "building_archetype@outer_capacity_share"
#: For each rule: what it gives, on how many values it is judged, and what the last of
#: these reads, first in the condition and then in ``when``.
NAMED = {
    # --- buildings
    "building_height_above_zero": (STOP, 1, f"{_BLDGS}.bldgh", _BLDGS_SFR),
    "building_frontal_area_above_zero": (
        STOP,
        1,
        f"{_BLDGS}.faibldg",
        "frontal_area_index",
        _BLDGS_SFR,
    ),
    "wall_radiation_adds_up": (STOP, 1, "building_archetype@radiation_total.wall"),
    "roof_radiation_adds_up": (STOP, 1, "building_archetype@radiation_total.roof"),
    "wall_outer_capacity_share_above_zero": (STOP, 1, f"{_SHARE}.wall"),
    "wall_outer_capacity_share_below_one": (STOP, 1, f"{_SHARE}.wall"),
    "roof_outer_capacity_share_above_zero": (STOP, 1, f"{_SHARE}.roof"),
    "roof_outer_capacity_share_below_one": (STOP, 1, f"{_SHARE}.roof"),
    "archetype_height_as_mean_building": (
        DOUBT,
        1,
        "building_archetype.archetype_height",
        f"{_BLDGS}.bldgh",
        _BLDGS_SFR,
    ),
    "building_number_not_negative": (STOP, 1, "n_buildings"),
    "height_deviation_not_negative": (STOP, 1, "h_std"),
    "envelope_with_wall_and_roof": (
        DOUBT,
        1,
        "storage_heat",
        "net_radiation",
        _BLDGS_SFR,
        f"{ENVELOPE}.wall",
        f"{ENVELOPE}.roof",
    ),
    "envelope_gives_building_slab": (STOP, 1, "building_archetype@slab_layers"),
    "building_layers_as_in_envelope": (
        DOUBT,
        1,
        "land_cover@bldgs.layers_off_envelope",
    ),
    "wall_layers_as_in_envelope": (DOUBT, 1, f"{LAYERS}@wall_layers_off_envelope"),
    "roof_layers_as_in_envelope": (DOUBT, 1, f"{LAYERS}@roof_layers_off_envelope"),
    # --- SPARTACUS
    "spartacus_has_streams": (STOP, 4, "spartacus.n_stream_lw_forest"),
    "vegetation_regions_one_or_two": (
        STOP,
        2,
        "spartacus.n_vegetation_region_forest",
        "land_cover@tree_cover",
    ),
    "roof_direct_albedo_at_most_one": (
        STOP,
        1,
        f"{LAYERS}@highest_direct_roof_albedo",
    ),
    "light_lost_in_air_not_negative": (STOP, 2, "spartacus.air_ext_sw"),
    "mirror_part_of_walls_not_negative": (
        STOP,
        1,
        f"{LAYERS}@lowest_wall_specular_frac",
    ),
    "roof_and_wall_water_store_not_negative": (
        STOP,
        2,
        f"{LAYERS}.roofs.*.soil_store_capacity",
        "storage_heat",
    ),
    "lowest_layer_as_building_cover": (
        DOUBT,
        1,
        f"{LAYERS}@lowest_building_fraction",
        _BLDGS_SFR,
    ),
    "lowest_layer_as_tree_cover": (
        DOUBT,
        1,
        f"{LAYERS}@lowest_tree_fraction",
        "land_cover@tree_cover",
    ),
    "building_state_limit_as_in_layers": (
        DOUBT,
        1,
        "land_cover@bldgs.state_limit_given",
        f"{LAYERS}@mean_state_limit",
    ),
    "building_wet_threshold_as_in_layers": (
        DOUBT,
        1,
        "land_cover@bldgs.wet_threshold_given",
        f"{LAYERS}@mean_wet_threshold",
    ),
    # --- layers
    "layers_start_at_ground": (STOP, 1, f"{LAYERS}@distance_from_ground"),
    **dict.fromkeys(
        (
            "building_fraction_not_negative",
            "building_fraction_at_most_one",
            "building_fraction_falls_with_height",
        ),
        (STOP, 1, f"{LAYERS}.building_frac", "net_radiation"),
    ),
    "vegetation_fraction_not_negative": (STOP, 1, f"{LAYERS}.veg_frac"),
    "vegetation_starts_at_ground": (STOP, 1, f"{LAYERS}@lowest_vegetation"),
    "building_scale_above_zero": (STOP, 1, f"{LAYERS}@smallest_building_scale"),
    "vegetation_scale_above_zero": (STOP, 1, f"{LAYERS}@smallest_veg_scale"),
    "mean_building_within_layers": (
        STOP,
        1,
        f"{_BLDGS}.bldgh",
        f"{LAYERS}@top",
        _BLDGS_SFR,
    ),
    "archetype_building_within_layers": (
        STOP,
        1,
        "building_archetype.archetype_height",
        f"{LAYERS}@top",
    ),
    "tallest_tree_within_layers": (
        STOP,
        1,
        "land_cover@tallest_tree_present",
        f"{LAYERS}@top",
    ),
    "vegetation_ends_with_trees": (STOP, 1, f"{LAYERS}@veg_frac_above_trees"),
    "vegetation_scale_ends_with_trees": (STOP, 1, f"{LAYERS}@veg_scale_above_trees"),
    "mean_building_as_in_layers": (
        DOUBT,
        1,
        f"{_BLDGS}.bldgh",
        f"{LAYERS}@mean_building_height",
        _BLDGS_SFR,
    ),
    "evergreen_trees_below_vegetation_top": (
        DOUBT,
        1,
        f"{_EVETR}.height_evergreen_tree",
        f"{LAYERS}@vegetation_top",
        f"{_EVETR}.sfr",
        f"{LAYERS}@highest",
    ),
    "deciduous_trees_below_vegetation_top": (
        DOUBT,
        1,
        f"{_DECTR}.height_deciduous_tree",
        f"{LAYERS}@vegetation_top",
        f"{_DECTR}.sfr",
        f"{LAYERS}@highest",
    ),
}


def _own_rules() -> dict[str, Rule]:
    folder = files("supy") / "data_model" / "rules"
    return {
        rule.name: rule
        for file in FILES
        for rule in rules_in((folder / f"{file}.yml").read_text(encoding="utf-8"), file)
    }


def _short(address: str) -> str:
    for start in ("sites.*.properties.", "sites.*.", "model.physics."):
        address = address.removeprefix(start)
    return address


def test_what_the_rules_name():
    own, bound = _own_rules(), {}
    for one in compile_rules():
        if one.rule.name in own:
            bound.setdefault(one.rule.name, []).append(one)
    assert {
        name: (
            last.rule.gives,
            len(all_),
            *dict.fromkeys(
                _short(address)
                for part in (last.reads, last.applies, last.asked)
                for address in part.values()
            ),
        )
        for name, all_ in bound.items()
        for last in all_[-1:]
    } == NAMED


# --- the shape of the layers -------------------------------------------------------


@pytest.mark.parametrize(
    ("height", "top"),
    [(HEIGHT, 30), ([1, 10, 20], None), ([0, 10, 10], None), ([0, 20, 10], None)],
)
def test_layers_out_of_order_have_no_top(height, top):
    assert kernels.top(height) == top


def test_the_highest_top_is_there_whatever_the_order():
    assert kernels.highest([0, 20, 10]) == 20
    assert kernels.highest([0, 20, -999]) is None


def test_the_smallest_scale_is_one_of_a_layer_that_holds_something():
    assert kernels.smallest_scale([0.4, 0.2, 0], [50, 40, 0]) == 40
    assert kernels.smallest_scale([0, 0, 0], [50, 40, 0]) is None


def test_the_mean_height_counts_each_layer_by_its_buildings():
    assert kernels.mean_building_height(HEIGHT, [0.4, 0.2, 0]) == 15
    assert kernels.mean_building_height(HEIGHT, [0, 0, 0]) is None
    assert kernels.mean_building_height([0, 10, 20, -999], [0.4, 0.2, 0]) is None


def test_the_lowest_vegetation_counts_only_below_other_vegetation():
    assert kernels.lowest_vegetation([0, 0.1, 0]) == 0
    assert kernels.lowest_vegetation([0.1, 0, 0]) is None


@pytest.mark.parametrize(
    ("tree", "largest"), [(9, 0.3), (10, 0.3), (10.1, 0.2), (20, 0.2), (21, None)]
)
def test_a_layer_is_above_the_trees_where_it_starts_at_their_top(tree, largest):
    assert kernels.vegetation_above_trees(HEIGHT, [0.5, 0.3, 0.2], tree) == largest


def test_the_vegetation_ends_with_a_tree_that_is_there_or_within_the_layers():
    trees = {"evetr.height_evergreen_tree": 500, "dectr.height_deciduous_tree": 13}
    here, gone = {"evetr.sfr": 0, "dectr.sfr": 0.1}, {"evetr.sfr": 0, "dectr.sfr": 0}
    assert kernels.end_of_trees(HEIGHT, 500, trees, here) == 13
    assert kernels.end_of_trees(HEIGHT, 500, trees, gone) is None
    assert kernels.end_of_trees(HEIGHT, 30, trees, here) == 30


def test_a_negative_scale_counts_where_there_is_no_vegetation():
    scales = [10, -5, -4]
    assert kernels.scale_above_trees(HEIGHT, [0.1, 0, 0], scales, 10) == 5
    assert kernels.scale_above_trees(HEIGHT, [0.1, 0.1, 0.1], scales, 10) == -4


def test_vegetation_ends_with_the_highest_layer_that_has_some():
    assert kernels.vegetation_top(HEIGHT, [0.1, 0.1, 0]) == pytest.approx(20)
    assert kernels.vegetation_top(HEIGHT, [0, 0, 0]) is None


@pytest.mark.parametrize(
    ("fraction", "found"), [(0.40009, 0.4), (0.4002, 0.4002), (0, 0), (-0.1, None)]
)
def test_the_lowest_layer_is_the_land_cover_where_they_are_as_good_as_equal(
    fraction, found
):
    assert kernels.lowest_fraction([fraction, 0.2], 0.4) == found


# --- walls and roofs ---------------------------------------------------------------


def _columns(*layers: dict[str, float]) -> dict[str, tuple[float, ...]]:
    """Return the layers of a wall or roof as a list for each of their numbers."""
    return {name: tuple(layer[name] for layer in layers) for name in BRICK}


def _of_height(*walls: dict[str, tuple]) -> dict[str, tuple]:
    return {name: tuple(wall[name] for wall in walls) for name in BRICK}


def test_the_share_of_the_heat_capacity_is_not_worked_out_where_it_is_given():
    whole = {"thickness": 0.2, "density": 1700, "specific_heat_capacity": 1000}
    assert kernels.outer_capacity_share(whole, {}) is None
    outer = {**whole, "thickness": 0.1, "conductivity": 0.8}
    assert 0 < kernels.outer_capacity_share(whole, outer) < 1


def test_the_slab_has_no_layers_where_a_number_is_absurd():
    wall, roof = _columns(BRICK, BRICK), _columns(TILE)
    assert kernels.slab_layers(wall, roof, AREAS) == 5
    assert kernels.slab_layers(_columns(ABSURD), roof, AREAS) == 0
    # These are told of themselves.
    assert kernels.slab_layers(wall, {}, AREAS) is None
    assert kernels.slab_layers(wall, _columns({**TILE, "thickness": 0}), AREAS) is None
    assert kernels.slab_layers(wall, roof, {**AREAS, "area_footprint": 0}) is None
    assert kernels.slab_layers(wall, roof, {"area_wall_external": 186.7}) is None


def test_only_a_complete_list_of_numbers_is_held_against_the_envelope():
    wall, roof = _columns(BRICK), _columns(TILE)

    def off(given):
        return kernels.slab_off_envelope(given, wall, roof, AREAS)

    assert off(OTHER_LAYERS) > 0.1
    assert off({"dz": OTHER_LAYERS["dz"]}) > 0.1
    assert off({"dz": OTHER_LAYERS["dz"][:4]}) is None
    assert off({"dz": [0.2, None, 0.1, 0.5, 1.6]}) is None
    assert off({}) is None


def test_each_wall_is_held_against_the_layers_of_its_height():
    given = {"k": ([0.77] * 5, [1.3] * 5)}
    off = kernels.facets_off_envelope
    assert off(given, _columns(BRICK), {}) == pytest.approx(1 - 0.77 / 1.3)
    by_height = _of_height(_columns(BRICK), _columns(TILE))
    assert off(given, {}, by_height) == pytest.approx(0)
    # The list by height goes before the wall for all heights, also where it ends early.
    assert off(given, _columns(BRICK), _of_height(_columns(BRICK))) == pytest.approx(0)
    assert off({}, _columns(BRICK), {}) is off(given, {}, {}) is None


def test_a_roof_counts_for_direct_light_where_the_sky_is_above_it():
    def highest(fraction, switch=1.0, albedo=(0.2, 0.4, 0.3)):
        return kernels.highest_direct_roof_albedo(fraction, albedo, (2, 2, 1), switch)

    assert highest([0.4, 0.2, 0.1]) == 0.8
    # The layer above covers the whole of the second roof.
    assert highest([0.4, 0.2, 0.2]) == 0.4
    assert highest([0.4, 0.2, 0.1], albedo=(0.2, None, 0.3)) == 0.4
    assert highest([0.4, 0.2, 0.1], switch=0.49) is None
    assert highest([0, 0, 0]) is None


def test_the_mean_water_depth_needs_a_number_for_each_roof_and_wall():
    def mean(roofs, walls, scale=(20, 20)):
        given = {"roofs": roofs, "walls": walls}
        return kernels.mean_water_depth(given, [0, 10, 20], [0.4, 0.2], scale)

    # Roofs of 0.2 and 0.2, walls of 0.8 and 0.4.
    assert mean([1, 1], [2, 4]) == pytest.approx((0.4 + 1.6 + 1.6) / 1.6)
    assert mean([5, 5], [5, 5]) == 5
    assert mean([1, None], [2, 4]) is None
    assert mean([1], [2, 4]) is None
    assert mean([1, -1], [2, 4]) is None
    assert mean([1, 1], [2, 4], scale=(20, 0)) is None


# --- limits ------------------------------------------------------------------------


def _found(example: dict[str, Any]) -> set[str]:
    return {f.rule for f in check_config(sample_for(example)).findings if f.rule}


@pytest.mark.parametrize(
    ("example", "rule"),
    [
        (
            {**ON_LAYERS, f"{LAYERS}.height": [1e-7, 13.1, 24, 35]},
            "layers_start_at_ground",
        ),
        (
            {**ON_LAYERS, f"{LAYERS}.height": [-1, 13.1, 24, 35]},
            "layers_start_at_ground",
        ),
        (
            {**ON_LAYERS, f"{LAYERS}.building_frac": [0.3802, 0.269, 0]},
            "lowest_layer_as_building_cover",
        ),
        (
            {**ON_LAYERS, f"{LAYERS}.veg_frac": [0.0202, 0, 0]},
            "lowest_layer_as_tree_cover",
        ),
        (
            {**ON_LAYERS, "spartacus.n_vegetation_region_forest": 0},
            "vegetation_regions_one_or_two",
        ),
        (
            {
                **ON_LAYERS,
                ENVELOPE: {"wall_by_height": [[BRICK], [BRICK], [TILE]]},
                f"{LAYERS}.walls[i].thermal_layers": [OTHER_LAYERS] * 3,
            },
            "wall_layers_as_in_envelope",
        ),
    ],
)
def test_what_a_rule_still_reports(example, rule):
    assert rule in _found(example)


@pytest.mark.parametrize(
    ("example", "rule"),
    [
        (
            {**ON_LAYERS, f"{LAYERS}.building_frac": [0.38009, 0.269, 0]},
            "lowest_layer_as_building_cover",
        ),
        # A fraction that cannot be right says nothing about the layers beside it.
        (
            {**ON_LAYERS, f"{LAYERS}.building_frac": [0.38, -0.1, 0]},
            "building_fraction_falls_with_height",
        ),
        (
            {**ON_LAYERS, f"{LAYERS}.building_frac": [0.38, 1.2, 0]},
            "building_fraction_falls_with_height",
        ),
        # Without trees the number of regions does not count.
        (
            {
                **ON_LAYERS,
                "land_cover.paved.sfr": 0.45,
                "land_cover.dectr.sfr": 0,
                "spartacus.n_vegetation_region_urban": 3,
            },
            "vegetation_regions_one_or_two",
        ),
        # Only one of the two is given, so the run uses the layers of the buildings.
        (
            {
                **ONE_SLAB,
                ENVELOPE: {"wall": [BRICK]},
                f"{_BLDGS}.thermal_layers": OTHER_LAYERS,
            },
            "building_layers_as_in_envelope",
        ),
        # One wall takes the value of the buildings.
        (
            {
                **ON_LAYERS,
                "snow": "disabled",
                f"{LAYERS}.roofs[i].state_limit": [5, 5, 5],
                f"{_BLDGS}.state_limit": 0.6,
            },
            "building_state_limit_as_in_layers",
        ),
        (
            {
                **ON_LAYERS,
                "snow": "enabled",
                f"{LAYERS}.roofs[i].state_limit": [5, 5, 5],
                f"{LAYERS}.walls[i].state_limit": [5, 5, 5],
                f"{_BLDGS}.state_limit": 0.6,
            },
            "building_state_limit_as_in_layers",
        ),
    ],
)
def test_what_a_rule_does_not_report(example, rule):
    assert rule not in _found(example)


# --- beside the functions ----------------------------------------------------------


def _said(document: dict[str, Any]) -> set[tuple[str, str, str]]:
    findings = engine.ValidationEngine().validate(document).findings
    return {
        (f["rule_id"], f["severity"], f["code"])
        for f in findings
        if f["severity"] in {"ERROR", "WARNING"}
    }


@pytest.mark.parametrize(
    ("example", "code"),
    [
        ({f"{_BLDGS}.bldgh": 0}, "value.out_of_range"),
        # Of the usual size only the function speaks.
        (
            {"n_buildings": 1, "surfacearea": 10000, f"{_BLDGS}.faibldg": 0.05},
            "land_cover.frontal_area",
        ),
        ({"n_buildings": -1}, "value.out_of_range"),
        ({**ONE_SLAB, ENVELOPE: {"roof": [TILE]}}, "building.envelope_incomplete"),
        (
            {**ONE_SLAB, ENVELOPE: {"wall": [ABSURD], "roof": [TILE]}},
            "value.out_of_range",
        ),
        (
            {
                **ONE_SLAB,
                ENVELOPE: {"wall": [BRICK], "roof": [TILE]},
                f"{_BLDGS}.thermal_layers": OTHER_LAYERS,
            },
            "building.slab_layers_mismatch",
        ),
        # An area that the slab needs has no rule: the function goes on to ask for it.
        (
            {
                **ONE_SLAB,
                "building_archetype.area_footprint": None,
                ENVELOPE: {"wall": [BRICK], "roof": [TILE]},
            },
            "field.needed_by_scheme",
        ),
        (
            {
                **ON_LAYERS,
                ENVELOPE: {"wall": [BRICK]},
                f"{LAYERS}.walls[i].thermal_layers": [OTHER_LAYERS] * 3,
            },
            "building.facet_layers_mismatch",
        ),
        (
            {**ON_LAYERS, f"{LAYERS}.height": [1e-7, 13.1, 24, 35]},
            "value.out_of_range",
        ),
        (
            {**ON_LAYERS, f"{LAYERS}.building_frac": [0.38, -0.1, 0]},
            "value.out_of_range",
        ),
        # The store of a roof counts with EHC only.
        (
            {
                "net_radiation": {"spartacus": {"ldown": "air"}},
                "storage_heat": "dyohm",
                f"{LAYERS}.roofs[i].soil_store_capacity": [-1, 20, 20],
            },
            None,
        ),
        (
            {
                **ON_LAYERS,
                "snow": "disabled",
                f"{LAYERS}.roofs[i].wet_threshold": [1, 2, 3],
                f"{LAYERS}.walls[i].wet_threshold": [1, 2, 3],
                f"{_BLDGS}.wet_threshold": 0.6,
            },
            "building.facet_water_mismatch",
        ),
    ],
)
def test_nothing_is_lost_and_nothing_added_with_the_setting(example, code, monkeypatch):
    document = sample_for(example)
    monkeypatch.delenv(SETTING, raising=False)
    present = _said(document)
    monkeypatch.setenv(SETTING, "graph")
    assert _said(document) == present
    assert code is None or code in {found for _, _, found in present}


@pytest.mark.parametrize(
    ("name", "example"),
    [
        pytest.param(name, example, id=f"{name}-{n}")
        for name, rule in _own_rules().items()
        for n, example in enumerate(rule.fails)
    ],
)
def test_a_rule_says_as_much_as_the_function_beside_it(name, example):
    context = ValidationContext(yaml_data=sample_for(example))
    function = STANDS_BESIDE[name].rule
    present = [r for r in RulesRegistry.rules[function](context) if r.status != "PASS"]
    new = DecidingRules(context).decide(function, present)
    said = Counter((r.status, r.code) for r in present)
    assert STANDS_BESIDE[name].code in {code for _, code in said}
    assert Counter((r.status, r.code) for r in new) == said


@pytest.mark.parametrize("setting", ["functions", "graph"])
@pytest.mark.parametrize("envelope", [True, False], ids=["envelope", "no-envelope"])
@pytest.mark.parametrize("methods", [ON_LAYERS, ONE_SLAB], ids=["facets", "slab"])
def test_layers_can_be_left_out_where_the_envelope_gives_them(
    methods, envelope, setting, monkeypatch
):
    monkeypatch.setenv(SETTING, setting)
    given = {ENVELOPE: {"wall": [BRICK], "roof": [TILE]}} if envelope else {}
    document = sample_for({**methods, **given})
    site = document["sites"][0]["properties"]
    layers = site["vertical_layers"]
    on_facets = methods is ON_LAYERS
    for block in (
        [*layers["walls"], *layers["roofs"]]
        if on_facets
        else [site["land_cover"]["bldgs"]]
    ):
        del block["thermal_layers"]
    report = engine.ValidationEngine().validate(document)
    assert (report.verdict == "config_runnable") is envelope


@pytest.mark.parametrize("setting", ["functions", "graph"])
@pytest.mark.parametrize(
    ("share", "stops"), [(0, False), (0.38, True)], ids=["no-buildings", "buildings"]
)
def test_a_wall_counts_where_there_are_buildings(share, stops, setting, monkeypatch):
    monkeypatch.setenv(SETTING, setting)
    document = sample_for({
        **ON_LAYERS,
        "storage_heat": "dyohm",
        f"{_BLDGS}.sfr": share,
        "land_cover.paved.sfr": 0.81 - share,
        f"{LAYERS}.building_frac": [share, share / 2, 0],
        f"{LAYERS}.walls[i].wall_specular_frac": [0, -0.1, 0],
    })
    found = engine.ValidationEngine().validate(document).findings
    assert any("wall_specular_frac" in f["message"] for f in found) is stops
