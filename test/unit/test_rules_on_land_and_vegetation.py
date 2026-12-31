"""Rules kept as data on soil, water, albedo and plants, beside the functions (gh#3566)."""

from __future__ import annotations

from collections import Counter
from importlib.resources import files
from typing import Any

from edited_sample import sample_for, sample_with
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
from supy.data_model.validation.rules.land_surface_kernels import (
    highest_albedo,
    highest_direct_albedo,
    if_new,
    if_number,
    in_metres,
    number_above_none,
    soil_water_that_stays,
    total,
    water_in_soil,
)

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

SITE = "sites[0].properties"
COVER = f"{SITE}.land_cover"
FILES = ("soil", "surface_albedo", "surface_water", "vegetation")
STOP, DOUBT = "cannot run", "doubt"

MEASURED = {
    "soil_moisture": "observed",
    "land_cover.surface.soil_field_capacity": 0.45,
    "soil_observation.layer_depth": 0.35,
}
#: Roofs and walls hold the water of the buildings.
ON_LAYERS = {
    "net_radiation": {"spartacus": {"ldown": "air"}},
    "storage_heat": "ehc",
}

#: For each rule: what it gives, on how many values or surfaces it is judged, and what
#: the last of these reads, first in the condition and then in ``when``.
_PLANTS = tuple(f"land_cover.{s}.sfr" for s in ("evetr", "dectr", "grass"))
_LAND = tuple(
    f"land_cover.{s}.sfr"
    for s in ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil")
)
_STRICT = "strict_initial_state_bounds"
_GRASS, _BSOIL, _WATER = "land_cover.grass", "land_cover.bsoil", "land_cover.water"
_AT_GRASS, _AT_BSOIL = (
    "land_cover@grass",
    "land_cover@bsoil",
)
NAMED = {
    "soil_store_has_depth": (
        STOP,
        7,
        f"{_WATER}.soil_depth",
        f"{_WATER}.sfr",
        f"{_WATER}.soil_store_capacity",
    ),
    "soil_store_capacity_not_negative": (STOP, 6, f"{_AT_BSOIL}.soil_capacity_given"),
    "soil_water_within_small_store": (
        STOP,
        6,
        f"{_AT_BSOIL}.new_soil_water",
        f"{_AT_BSOIL}.soil_capacity_given",
    ),
    "soil_water_that_stays_within_store": (
        STOP,
        6,
        f"{_AT_BSOIL}.soil_water_that_stays",
        f"{_BSOIL}.soil_store_capacity",
    ),
    "soil_does_not_start_dry": (
        DOUBT,
        6,
        f"{_AT_BSOIL}.new_soil_water",
        f"{_AT_BSOIL}.soil_capacity_given",
    ),
    "measured_soil_layer_starts_at_top": (STOP, 1, "soil_observation.layer_top"),
    "measured_soil_is_there": (STOP, 1, *_LAND, "soil_moisture"),
    "measured_soil_has_depth": (
        STOP,
        7,
        f"{_WATER}.soil_depth",
        "soil_moisture",
        f"{_WATER}.sfr",
    ),
    "measured_soil_has_store": (
        STOP,
        7,
        f"{_WATER}.soil_store_capacity",
        "soil_moisture",
        f"{_WATER}.sfr",
    ),
    "measured_soil_layer_as_deep_as_soil": (
        STOP,
        6,
        "soil_observation.layer_depth",
        f"{_AT_BSOIL}.measured_soil_depth",
    ),
    "measured_soil_holds_its_store": (
        STOP,
        6,
        f"{_AT_BSOIL}.water_at_field_capacity",
        f"{_BSOIL}.soil_store_capacity",
    ),
    "albedo_limits_in_order": (
        STOP,
        3,
        f"{_GRASS}.alb_min",
        f"{_GRASS}.alb_max",
        f"{_GRASS}.sfr",
    ),
    "start_albedo_not_below_lowest": (
        STOP,
        3,
        f"{_AT_GRASS}.start_albedo",
        f"{_GRASS}.alb_min",
        _STRICT,
        f"{_GRASS}.alb_max",
    ),
    "start_albedo_not_above_highest": (
        STOP,
        3,
        f"{_AT_GRASS}.start_albedo",
        f"{_GRASS}.alb_max",
        _STRICT,
        f"{_GRASS}.alb_min",
    ),
    "old_start_albedo_not_below_lowest": (
        DOUBT,
        3,
        f"{_AT_GRASS}.new_albedo",
        f"{_GRASS}.alb_min",
        _STRICT,
        f"{_GRASS}.alb_max",
    ),
    "old_start_albedo_not_above_highest": (
        DOUBT,
        3,
        f"{_AT_GRASS}.new_albedo",
        f"{_GRASS}.alb_max",
        _STRICT,
        f"{_GRASS}.alb_min",
    ),
    "ground_reflects_no_more_than_it_gets": (
        STOP,
        1,
        "land_cover@highest_direct_albedo",
    ),
    "drainage_equation_chosen": (
        DOUBT,
        6,
        f"{_BSOIL}.storage_drain_params.drain_eq",
        f"{_BSOIL}.sfr",
        f"{_BSOIL}.storage_drain_params",
    ),
    "drainage_is_given": (
        STOP,
        6,
        f"{_BSOIL}.sfr",
        f"{_BSOIL}.storage_drain_params",
        f"{_BSOIL}.storage_drain_params.drain_eq",
    ),
    "water_has_no_shares": (STOP, 1, "land_cover.water.waterdist"),
    "water_shares_add_up": (STOP, 6, f"{_AT_BSOIL}.water_shares_total"),
    "water_shares_of_absent_surface": (
        STOP,
        6,
        f"{_AT_BSOIL}.water_shares_given",
        f"{_BSOIL}.sfr",
    ),
    "water_goes_where_it_can": (STOP, 6, f"{_AT_BSOIL}.water_shares_out_of_place"),
    "wet_threshold_not_negative": (STOP, 6, f"{_AT_BSOIL}.wet_above"),
    "soil_numbers_not_negative": (
        STOP,
        14,
        f"{_WATER}.saturated_hydraulic_conductivity",
        f"{_WATER}.sfr",
    ),
    "drainage_numbers_not_negative": (
        STOP,
        12,
        f"{_BSOIL}.storage_drain_params.drain_coef_2",
        f"{_BSOIL}.sfr",
        f"{_BSOIL}.storage_drain_params.drain_eq",
    ),
    "water_state_limit_not_negative": (
        STOP,
        1,
        f"{_WATER}.state_limit",
        f"{_WATER}.sfr",
    ),
    "porosity_limits_in_order": (
        STOP,
        1,
        "land_cover.dectr.porosity_min_deciduous",
        "land_cover.dectr.porosity_max_deciduous",
    ),
    "evergreen_tree_height_above_zero": (
        STOP,
        1,
        "land_cover.evetr.height_evergreen_tree",
        "land_cover.evetr.sfr",
    ),
    "deciduous_tree_height_above_zero": (
        STOP,
        1,
        "land_cover.dectr.height_deciduous_tree",
        "land_cover.dectr.sfr",
    ),
    "evergreen_tree_frontal_area_above_zero": (
        STOP,
        1,
        "land_cover.evetr.fai_evergreen_tree",
        "frontal_area_index",
        "land_cover.evetr.sfr",
    ),
    "deciduous_tree_frontal_area_above_zero": (
        STOP,
        1,
        "land_cover.dectr.fai_deciduous_tree",
        "frontal_area_index",
        "land_cover.dectr.sfr",
    ),
    "evergreen_tree_frontal_area_usual": (
        DOUBT,
        1,
        "land_cover.evetr.fai_evergreen_tree",
        "land_cover@evetr.largest_usual_frontal_area",
        "roughness_length_momentum",
        "frontal_area_index",
        "land_cover.evetr.sfr",
    ),
    "deciduous_tree_frontal_area_usual": (
        DOUBT,
        1,
        "land_cover.dectr.fai_deciduous_tree",
        "land_cover@dectr.largest_usual_frontal_area",
        "roughness_length_momentum",
        "frontal_area_index",
        "land_cover.dectr.sfr",
    ),
    "leaf_area_above_zero": (STOP, 3, f"{_GRASS}.lai.lai_max", f"{_GRASS}.sfr"),
    "leaf_area_limits_in_order": (
        DOUBT,
        3,
        f"{_GRASS}.lai.lai_min",
        f"{_GRASS}.lai.lai_max",
        f"{_GRASS}.sfr",
    ),
    "lowest_leaf_area_for_growth": (
        STOP,
        3,
        f"{_GRASS}.lai.lai_min",
        "laimethod",
        f"{_GRASS}.sfr",
        f"{_GRASS}.lai.lai_power.growth_lai",
    ),
    "lowest_leaf_area_for_fall": (
        STOP,
        3,
        f"{_GRASS}.lai.lai_min",
        "laimethod",
        f"{_GRASS}.sfr",
        f"{_GRASS}.lai.lai_power.senescence_lai",
        f"{_GRASS}.lai.lai_power.growth_lai",
    ),
    "start_leaf_area_for_growth": (
        STOP,
        3,
        f"{_AT_GRASS}.start_leaf_area",
        "laimethod",
        f"{_GRASS}.lai.lai_power.growth_lai",
    ),
    "start_leaf_area_for_fall": (
        STOP,
        3,
        f"{_AT_GRASS}.start_leaf_area",
        "laimethod",
        f"{_GRASS}.lai.lai_power.senescence_lai",
        f"{_GRASS}.lai.lai_power.growth_lai",
    ),
    "conductance_not_negative": (STOP, 6, "conductance.kmax", *_PLANTS),
    "plant_numbers_not_negative": (
        STOP,
        3,
        f"{_GRASS}.max_conductance",
        f"{_GRASS}.sfr",
    ),
    "plant_co2_numbers_not_negative": (STOP, 12, f"{_GRASS}.resp_a"),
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


# --- what the calculations give --------------------------------------------------


def test_the_soil_water_that_the_model_leaves_above_the_capacity():
    assert soil_water_that_stays(160.0, {}, 150.0, {}) == 160
    assert soil_water_that_stays(160.0, {}, 150.0, {"snowfrac": 1.0}) == 160
    assert soil_water_that_stays(160.0, {}, 150.0, {"snowfrac": 0.99}) is None
    # A new run with a small store is held to its capacity in any case.
    assert soil_water_that_stays(12.0, {}, 9.99, {}) is None
    assert soil_water_that_stays(12.0, {"paved": 11.0}, 9.99, {}) == 11


def test_a_run_that_goes_on_has_no_new_value():
    assert if_new(12.0, {}) == 12
    assert if_new(12.0, {"paved": 11.0}) is None


def test_soil_that_is_not_there_has_no_depth_and_holds_nothing():
    assert (in_metres(350.0), water_in_soil(0.4, 350.0)) == (0.35, 140.0)
    for depth in (0.0, -1.0):
        assert in_metres(depth) is water_in_soil(0.4, depth) is None


def test_shares_are_added_up_where_each_is_one():
    assert total({"to_grass": 0.25, "to_water": 0.5, "to_bsoil": None}) == 0.75
    assert total({}) is None
    for wrong in ("much", 1.1, -0.1, float("nan")):
        assert total({"to_grass": 0.25, "to_water": wrong}) is None
    assert [if_number(value) for value in (5, "5", None, float("nan"))] == [
        5,
        None,
        None,
        None,
    ]


def test_a_share_of_zero_goes_nowhere():
    assert number_above_none({"to_paved": 0, "to_runoff": 0.0}) == 0
    assert number_above_none({"to_paved": 0.1, "to_runoff": "much"}) == 1


@pytest.mark.parametrize(
    ("surface", "start", "leaves", "highest"),
    [
        # With leaves that change, the albedo can reach its upper limit.
        ("dectr", {}, 1.0, 0.2),
        ("dectr", {"dectr": 0.3}, 1.0, 0.3),
    ],
)
def test_the_highest_albedo_with_leaves_that_change(surface, start, leaves, highest):
    limits = {"lai_min": 1.0, "lai_max": 5.0, "alb_min": 0.1, "alb_max": 0.2}
    assert highest_albedo(start, {surface: leaves}, **limits) == highest


@pytest.mark.parametrize(("surface", "highest"), [("dectr", 0.1), ("grass", 0.2)])
def test_leaves_that_do_not_change_leave_the_albedo_of_the_start(surface, highest):
    limits = {"lai_min": 5.0, "lai_max": 5.0, "alb_min": 0.1, "alb_max": 0.2}
    assert highest_albedo({}, {surface: 5.0}, **limits) == highest
    assert highest_albedo({surface: 0.15}, {surface: 5.0}, **limits) == 0.15


def test_the_ground_counts_for_direct_light_and_without_it_the_mean():
    fixed = {"paved": 0.1, "bldgs": 0.5, "water": 0.2}
    leafy = {"dectr": 0.3}

    def highest(fractions, switch=1.0):
        return highest_direct_albedo(fractions, fixed, leafy, 2.0, switch)

    assert highest({"paved": 0.5, "bldgs": 0.5, "water": 0.0}) == 0.2
    assert highest({"paved": 0.5, "bldgs": 0.4, "water": 0.1}) == 0.4
    assert highest({"bldgs": 0.25, "dectr": 0.75}) == pytest.approx(0.7)
    assert highest({"paved": 1.0}, switch=0.5) == 0.2
    assert highest({"paved": 1.0}, switch=0.49) is None
    assert highest({}) is None
    # An albedo that is not known, such as that of evergreen trees here.
    assert highest({"paved": 0.9, "evetr": 0.1}) is None


# --- limits ------------------------------------------------------------------------


def _found(example: dict[str, Any]) -> set[str]:
    return {f.rule for f in check_config(sample_for(example)).findings if f.rule}


@pytest.mark.parametrize(
    ("example", "rule"),
    [
        (
            {
                "land_cover.paved.soil_store_capacity": 9.99,
                "initial_states.paved.soilstore": 10,
            },
            "soil_water_within_small_store",
        ),
        (
            {
                "land_cover.paved.soil_store_capacity": 10,
                "initial_states.paved.soilstore": 10.01,
            },
            "soil_water_that_stays_within_store",
        ),
        (
            {**MEASURED, "soil_observation.layer_depth": 0.350002},
            "measured_soil_layer_as_deep_as_soil",
        ),
        (
            {**MEASURED, "land_cover.grass.soil_field_capacity": 0.428},
            "measured_soil_holds_its_store",
        ),
        ({"land_cover.grass.waterdist.to_soilstore": 0.99998}, "water_shares_add_up"),
        ({"land_cover.grass.waterdist.to_soilstore": 0.99999}, None),
        ({"land_cover.grass.waterdist.to_paved": 0.00002}, "water_shares_add_up"),
        ({"land_cover.grass.waterdist.to_paved": 0.000009}, None),
        # Open water has no shares at all.
        ({"land_cover.water.waterdist.to_grass": 0.1}, "water_has_no_shares"),
        ({"land_cover.evetr.waterdist.to_evetr": 0.1}, "water_goes_where_it_can"),
        ({"land_cover.dectr.lai.lai_min": 0.000999}, "lowest_leaf_area_for_growth"),
        ({"initial_states.dectr.lai_id": 0.000999}, "start_leaf_area_for_growth"),
        ({"initial_states.grass.soilstore": 9.99}, "soil_does_not_start_dry"),
        # Snow keeps the water only where it covers all of the surface.
        (
            {
                "snow": "enabled",
                "initial_states.grass.soilstore": 160,
                "initial_states.grass.snowfrac": 0.99,
            },
            None,
        ),
        # The buildings then use neither their store nor what it can hold.
        ({**ON_LAYERS, "initial_states.bldgs.soilstore": 160}, None),
    ],
)
def test_where_a_rule_begins_to_speak(example, rule):
    found = _found(example)
    assert (rule in found) if rule else not found & set(NAMED), found


# --- beside the functions ----------------------------------------------------------


def _said(document: dict[str, Any], **options: Any) -> Counter[tuple[str, str, str]]:
    findings = engine.ValidationEngine().validate(document, **options).findings
    return Counter(
        (f["rule_id"], f["severity"], f["code"])
        for f in findings
        if f["severity"] in {"ERROR", "WARNING"}
    )


def _with_each_setting(monkeypatch, document, **options):
    monkeypatch.delenv(SETTING, raising=False)
    present = _said(document, **options)
    monkeypatch.setenv(SETTING, "graph")
    return present, _said(document, **options)


@pytest.mark.parametrize(
    "example",
    [
        # Shares of a surface that is not there, beside those of one that is.
        {"land_cover.evetr.waterdist.to_grass": 0.1},
        # A store of the buildings that the run does not use.
        {
            **ON_LAYERS,
            "land_cover.bldgs.soil_store_capacity": 5,
            "initial_states.bldgs.soilstore": 120,
        },
        {**ON_LAYERS, "land_cover.bldgs.soil_store_capacity": -1},
        {**ON_LAYERS, "initial_states.bldgs.soilstore": 5},
        # Numbers of a surface that is not there, and of open water.
        {"land_cover.evetr.max_conductance": -1},
        {"land_cover.water.wet_threshold": -1},
        {"land_cover.bsoil.soil_depth": 0},
        {
            "initial_states.dectr.alb_id": 0.5,
            "strict_initial_state_bounds": False,
        },
        {"initial_states.evetr.alb_id": 0.5},
        # Shares of two surfaces that are wrong, and of open water beside another fault.
        {
            "land_cover.paved.waterdist.to_water": 0.5,
            "land_cover.dectr.waterdist.to_bsoil": 0.5,
        },
        {"land_cover.water.waterdist.to_grass": 0.0, "land_cover.grass.alb_min": 1.1},
        # Coefficients that no drainage equation reads.
        {
            "land_cover.paved.storage_drain_params.drain_eq": 0,
            "land_cover.paved.storage_drain_params.drain_coef_1": -999,
            "land_cover.paved.storage_drain_params.drain_coef_2": -999,
        },
        # A share that is none, which is told of alone.
        {"land_cover.grass.waterdist.to_grass": "much"},
    ],
)
def test_nothing_is_lost_and_nothing_added_with_the_setting(example, monkeypatch):
    present, new = _with_each_setting(monkeypatch, sample_for(example))
    assert new == present


@pytest.mark.parametrize("given", [..., {}, {"store_cap": 0.5}])
@pytest.mark.parametrize("surface", ["paved", "water"])
def test_drainage_is_needed_where_it_was(surface, given, monkeypatch):
    # Open water does not drain. A drain_eq that is left out has a default.
    document = sample_for({f"land_cover.{surface}.storage_drain_params": given})
    present, new = _with_each_setting(monkeypatch, document)
    severity = [s for _, s, _ in new.elements()]
    assert severity.count("ERROR") == (surface == "paved" and given in (..., {}))
    assert [s for _, s, _ in present.elements()].count("ERROR") == severity.count("ERROR")


def test_a_share_above_one_is_told_of_once(monkeypatch):
    # The function told of it beside the check of the value.
    document = sample_for({"land_cover.evetr.waterdist.to_grass": 1.1})
    present, new = _with_each_setting(monkeypatch, document)
    (left_out,) = (present - new).elements()
    assert left_out[0] == "water_distribution_routing"
    assert ("pydantic_model", "ERROR", "value.out_of_range") in new
    assert not new - present


def test_each_defect_of_the_measured_soil_is_named(monkeypatch):
    # The function names the first.
    example = {
        "land_cover.paved.soil_depth": 500,
        "land_cover.grass.soil_field_capacity": 0.1,
    }
    document = sample_for({**MEASURED, **example})
    present, new = _with_each_setting(monkeypatch, document)
    assert set(new) == set(present)
    ((said, _),) = (new - present).most_common()
    assert (present[said], new[said]) == (1, 2)


_FAILING = [
    *(
        pytest.param(name, example, id=f"{name}-{n}")
        for name, rule in _own_rules().items()
        # Another function tells of a missing block, once the document has loaded.
        if name != "drainage_is_given"
        for n, example in enumerate(rule.fails)
    ),
    # Two surfaces with the same fault.
    (
        "old_start_albedo_not_above_highest",
        {
            "initial_states.dectr.alb_id": 0.5,
            "initial_states.grass.alb_id": 0.5,
            "strict_initial_state_bounds": False,
        },
    ),
    # Low leaf areas that both powers make too large.
    (
        "lowest_leaf_area_for_growth",
        {"land_cover.dectr.lai.lai_min": 0, "initial_states.dectr.lai_id": 0},
    ),
    # Next to a limit.
    (
        "soil_water_that_stays_within_store",
        {
            "land_cover.paved.soil_store_capacity": 10,
            "initial_states.paved.soilstore": 11,
        },
    ),
    (
        "measured_soil_layer_starts_at_top",
        {**MEASURED, "soil_observation.layer_top": 0.00001},
    ),
]


@pytest.mark.parametrize(("name", "example"), _FAILING)
def test_a_rule_says_as_much_as_the_function_beside_it(name, example):
    context = ValidationContext(yaml_data=sample_for(example))
    function = STANDS_BESIDE[name].rule
    present = [r for r in RulesRegistry.rules[function](context) if r.status != "PASS"]
    new = DecidingRules(context).decide(function, present)
    said = Counter((r.status, r.code) for r in present)
    assert STANDS_BESIDE[name].code in {code for _, code in said}
    assert Counter((r.status, r.code) for r in new) == said


def test_each_fault_of_the_water_shares_is_told_at_its_surface(monkeypatch):
    # The function names one fault for each surface, so not the sum for paved ones.
    shares = {"paved": {"to_paved": 0.1, "to_water": 0.5}, "grass": {"to_water": 0.5}}
    document = sample_for({
        f"land_cover.{surface}.waterdist.{name}": share
        for surface, block in shares.items()
        for name, share in block.items()
    })
    monkeypatch.setenv(SETTING, "graph")
    told = Counter(
        f["yaml_path"].removeprefix(f"{COVER}.")
        for f in engine.ValidationEngine().validate(document).findings
        if f["rule_id"] == "water_distribution_routing"
    )
    assert told == {"paved.waterdist": 2, "grass.waterdist": 1}


@pytest.mark.parametrize(
    "example",
    [
        {"initial_states.paved.soilstore": 160},
        {"initial_states.dectr.lai_id": 0},
    ],
)
def test_what_is_about_to_be_corrected_does_not_stop_the_run(example, monkeypatch):
    document = sample_for(example)
    present, new = _with_each_setting(monkeypatch, document)
    assert new == present
    assert any(severity == "ERROR" for _, severity, _ in new)
    present, new = _with_each_setting(monkeypatch, document, science_fixes="apply")
    assert new == present
    assert not any(severity == "ERROR" for _, severity, _ in new)


def _saved_with(surface: str, water: float | None) -> dict[int, dict[str, Any]]:
    """Return a saved state as it is read, with *water* in the soil of one surface."""
    fields = {"soilstore": 0.0, "snowfrac": 0.0}
    plants = {
        "evetr": {"lai_id": 4.0, "alb_id": 0.11},
        "dectr": {"lai_id": 1.0, "alb_id": 0.12, "porosity_id": 0.2},
        "grass": {"lai_id": 2.0, "alb_id": 0.18},
    }
    names = ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water")
    states: dict[str, Any] = {
        name: {**fields, **plants.get(name, {})} for name in names
    }
    states[surface]["soilstore"] = water
    return {1: states}


@pytest.mark.parametrize(
    ("surface", "water", "rule"),
    [
        # A small store that a run left behind above the capacity runs off, but on paved
        # surfaces the model leaves it.
        ("grass", 6.0, None),
        ("paved", 6.0, "land_cover"),
        # A number that the saved state does not hold.
        ("paved", None, "saved_state_values"),
    ],
)
def test_a_saved_soil_store_is_judged_as_the_function_does(
    surface, water, rule, monkeypatch
):
    document = sample_with({f"{COVER}.{surface}.soil_store_capacity": 5})
    said = []
    for value in ("functions", "graph"):
        monkeypatch.setenv(SETTING, value)
        report = engine.ValidationEngine().validate(
            document, _saved_states=_saved_with(surface, water)
        )
        said.append({f["rule_id"] for f in report.findings if f["severity"] == "ERROR"})
    assert said[0] == said[1] == ({rule} if rule else set())


@pytest.mark.parametrize(
    ("surface", "field", "value", "errors"),
    [
        # What the state does not hold, or a surface without area has, is no fault.
        ("water", "soilstore", None, 0),
        ("evetr", "soilstore", -1.0, 0),
        ("dectr", "lai_id", -1.0, 1),
        ("dectr", "lai_id", 0.0, 1),
        (None, None, None, 0),
    ],
)
def test_a_saved_value_is_told_once_at_its_place(
    surface, field, value, errors, monkeypatch
):
    saved = _saved_with("paved", 0.0)
    if surface is None:  # A state that cannot be used.
        saved = {}
    else:
        saved[1][surface][field] = value
    said = []
    for setting in ("functions", "graph"):
        monkeypatch.setenv(SETTING, setting)
        report = engine.ValidationEngine().validate(
            sample_with({}), _saved_states=saved
        )
        found = [f for f in report.findings if f["severity"] == "ERROR"]
        said.append([(f["rule_id"], f["code"], f["yaml_path"]) for f in found])
    assert said[0] == said[1]
    assert len(said[1]) == errors


@pytest.mark.parametrize("value", ["functions", "graph"])
def test_a_saved_value_gives_no_doubt(value, monkeypatch):
    # The file cannot change what an earlier run reached.
    monkeypatch.setenv(SETTING, value)
    document = sample_with({"strict_initial_state_bounds": False})
    saved = _saved_with("paved", 5.0)
    saved[1]["dectr"]["alb_id"] = 0.05
    report = engine.ValidationEngine().validate(document, _saved_states=saved)
    assert not [
        f
        for f in report.findings
        if f["severity"] == "WARNING" and f["code"].startswith("initial_state.")
    ]
