"""The rules of ``rule_check`` beside the present checks, on the same files (gh#3536)."""

from __future__ import annotations

from collections.abc import Mapping
from copy import deepcopy
from dataclasses import replace
from itertools import product
import json
import math
from pathlib import Path
import subprocess
import sys
from typing import Any

from click.testing import CliRunner, Result
from edited_sample import edit, sample_for, sample_with
import pytest
import yaml

from supy.cmd import json_envelope, validate_config
from supy.cmd.validate_config import cli
from supy.data_model.validation import engine
from supy.data_model.validation.catalogue.rules_core import (
    STATIC_RULE_CATALOGUE,
    RulesRegistry,
)
from supy.data_model.validation.check_differences import (
    Difference,
    compare,
    list_differences,
)
from supy.data_model.validation.deciding_rules import STANDS_BESIDE
from supy.data_model.validation.rule_binding import compile_rules
from supy.data_model.validation.rule_check import check_config

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

ROOT = Path(__file__).parents[2]
OPTION = "--list-rule-check-differences"
SITE = "sites[0].properties"
BUILDINGS = f"{SITE}.land_cover.bldgs"
ARCHETYPE = f"{SITE}.building_archetype"
LAYERS = {"model.physics.net_radiation": {"spartacus": {"ldown": "air"}}}
IN_LAYERS = {**LAYERS, "model.physics.storage_heat": "ehc", "sites[0].properties.z": 60}
SUBLAYER = "model.physics.roughness_sublayer"
STABILITY = "model.physics.stability"
STORAGE = "model.physics.storage_heat"
STEBBS = {"model.physics.stebbs.enabled": True}
RATIO = "sites[0].properties.lambda_c"
ROUGHNESS = "model.physics.roughness_length_momentum"
ROUGH = "sites[0] forcing_height_above_given_roughness"
LOW = "sites[0] forcing_height_low_for_mean_building"
SWAPPED = "sites[0] roughness_length_below_displacement"
#: Below the buildings of the sample (22 m), high enough for its roughness (21.42 m).
LOW_FORCING = {f"{SITE}.z": 21.5, SUBLAYER: "most"}

SURFACES = ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water")

#: A roughness length above the displacement height.
SWAP = {f"{SITE}.z0m_in": 5.0, f"{SITE}.zdm_in": 4.0}

#: A roughness length of zero, by the method and the land cover together.
ALL_BUILT = {
    ROUGHNESS: "macdonald",
    f"{SITE}.z": 60.0,
    f"{BUILDINGS}.sfr": 1.0,
    **{
        f"{SITE}.land_cover.{surface}.sfr": 0.0
        for surface in SURFACES
        if surface != "bldgs"
    },
}


#: Neither buildings nor trees, with methods that are for them.
BARE = {
    SUBLAYER: "HF08",
    "model.physics.roughness_length_heat": "VG00",
    f"{SITE}.land_cover.paved.sfr": 0.83,
    f"{BUILDINGS}.sfr": 0.0,
    f"{SITE}.land_cover.dectr.sfr": 0.0,
}


SNOW = f"{SITE}.snow"
SNOW_ON = {"model.physics.snow": "enabled"}
IRRIGATION = f"{SITE}.irrigation"


def _season(lat: float, first: Any, last: Any) -> dict[str, Any]:
    """Return edits for an irrigation season on Mondays, from day to day."""
    return {
        f"{SITE}.lat": lat,
        f"{IRRIGATION}.daywat.monday": 1,
        f"{IRRIGATION}.ie_start": first,
        f"{IRRIGATION}.ie_end": last,
    }


def _compare(edits: Mapping[str, Any]) -> tuple[list[Difference], int]:
    return _compare_document(sample_with(edits))


def _compare_document(document: dict[str, Any]) -> tuple[list[Difference], int]:
    report = engine.validate(document)
    return compare(document, report.findings, _judged(report))


def _judged(report: Any) -> set[str]:
    done = (e for e in report.rule_evaluations if e["status"] == "completed")
    return {evaluation["rule_id"] for evaluation in done}


def _said(differences: list[Difference]) -> set[tuple[str, str, str]]:
    return {(d.about, d.present, d.new) for d in differences}


def test_what_the_table_names_exists():
    """A rule that is not in the table replaces nothing, and is reported all the same."""
    assert set(STANDS_BESIDE) <= {bound.rule.name for bound in compile_rules()}
    known = set(RulesRegistry().rules) | set(STATIC_RULE_CATALOGUE)
    assert {beside.rule for beside in STANDS_BESIDE.values()} <= known


# --- what is listed -------------------------------------------------------------


@pytest.mark.parametrize(
    ("edits", "expected"),
    [
        pytest.param({}, set(), id="sample"),
        pytest.param({f"{SITE}.z": 30.0}, set(), id="both-doubt"),
        pytest.param({f"{SITE}.z": 200.0}, set(), id="both-doubt-high"),
        pytest.param({f"{SITE}.z": None}, set(), id="both-miss-a-value"),
        pytest.param(
            SWAP,
            {(SWAPPED, "cannot run", "doubt")},
            id="roughness-lengths-swapped",
        ),
        # The run finishes, with a mean friction velocity of more than 100 m/s.
        pytest.param(
            {f"{SITE}.z": 24.0, f"{SITE}.z0m_in": 9.7},
            {(ROUGH, "nothing", "cannot run")},
            id="just-above-the-roughness",
        ),
        pytest.param(
            LOW_FORCING,
            {(LOW, "nothing", "doubt")},
            id="below-the-buildings-without-their-profile",
        ),
        # Trees with open crowns bring the canopy to 21.96 m; the buildings have 22 m.
        pytest.param(
            {f"{SITE}.z": 21.98, SUBLAYER: "HF08"},
            {(LOW, "nothing", "doubt")},
            id="above-the-canopy-and-below-the-buildings",
        ),
        pytest.param(
            {f"{SITE}.z": 21.5, SUBLAYER: "HF08"},
            {(LOW, "nothing", "doubt")},
            id="below-the-canopy-of-the-profile",
        ),
        pytest.param({f"{SITE}.z": -3.0}, set(), id="both-stop-at-the-value"),
        pytest.param(
            {f"{SITE}.z": -3.0, SUBLAYER: "most"},
            set(),
            id="both-stop-at-the-value-without-the-profile",
        ),
        pytest.param({SUBLAYER: ...}, set(), id="both-miss-an-option"),
        # The present check gives its place as model.physics.snow_use.
        pytest.param(
            {"model.physics.snow": ...}, set(), id="both-miss-an-option-by-two-names"
        ),
        pytest.param(
            {**LOW_FORCING, SUBLAYER: ...},
            {(LOW, "nothing", "doubt")},
            id="both-miss-an-option-that-a-rule-waits-for",
        ),
        pytest.param(
            {
                f"{SITE}.z": 24.0,
                f"{SITE}.land_cover.evetr.height_evergreen_tree": 90.0,
                f"{SITE}.land_cover.dectr.height_deciduous_tree": 90.0,
                f"{SITE}.land_cover.evetr.sfr": 0.3,
                f"{SITE}.land_cover.dectr.sfr": 0.3,
                f"{SITE}.land_cover.paved.sfr": 0.0,
                f"{BUILDINGS}.sfr": 0.2,
                f"{SITE}.land_cover.grass.sfr": 0.2,
                f"{SITE}.land_cover.bsoil.sfr": 0.0,
                f"{SITE}.land_cover.water.sfr": 0.0,
                SUBLAYER: ...,
            },
            {(LOW, "nothing", "doubt")},
            id="below-tall-trees-without-the-option",
        ),
        pytest.param(
            {f"{SITE}.z": 12.0, SUBLAYER: "HF08", ROUGHNESS: "lambdap_dependent"},
            {(LOW, "nothing", "doubt")},
            id="one-present-finding-for-two-rules",
        ),
        pytest.param(
            {f"{BUILDINGS}.bldgh": 0.0}, set(), id="both-doubt-a-limit-of-0-m"
        ),
        pytest.param(ALL_BUILT, set(), id="both-stop-at-an-option-and-the-land-cover"),
        pytest.param(
            {f"{SITE}.z0m_in": {"value": "x"}}, set(), id="both-stop-inside-the-value"
        ),
        pytest.param(
            {**LAYERS, f"{SITE}.vertical_layers.height": [0, "x", 20, 30]},
            set(),
            id="both-stop-inside-the-list",
        ),
        pytest.param(
            {**IN_LAYERS, f"{SITE}.vertical_layers.height": [0, 24, 13.1, 35]},
            set(),
            id="both-stop-at-a-layer-without-thickness",
        ),
        pytest.param(
            {**IN_LAYERS, f"{SITE}.vertical_layers.veg_frac": [0.7, 0, 0]},
            set(),
            id="both-stop-at-a-layer-too-full",
        ),
        pytest.param(
            {**IN_LAYERS, f"{SITE}.vertical_layers.height": [0, 13.1, 24]},
            set(),
            id="both-stop-at-a-list-too-short",
        ),
        pytest.param(
            {**IN_LAYERS, f"{SITE}.vertical_layers.height": [0, 24, 13.1, 35, 50]},
            set(),
            id="both-stop-at-a-list-too-long",
        ),
        pytest.param(
            {**IN_LAYERS, f"{SITE}.vertical_layers.nlayer": 0},
            set(),
            id="both-stop-at-the-number-of-layers",
        ),
        pytest.param({f"{BUILDINGS}.sfr": 0.48}, set(), id="both-stop-at-the-sum"),
        pytest.param({f"{BUILDINGS}.sfr": 0.3800005}, set(), id="both-allow-rounding"),
        pytest.param(BARE, set(), id="both-stop-or-doubt-without-buildings-or-trees"),
        pytest.param(
            {f"{SITE}.land_cover.{surface}.sfr": 0.0 for surface in SURFACES},
            set(),
            id="both-stop-at-no-land-cover",
        ),
        pytest.param(LAYERS, set(), id="both-stop-at-a-method-for-all-sites"),
        # The present check asks here for STEBBS to be switched on.
        pytest.param(
            {**LAYERS, "model.physics.storage_heat": "stebbs"},
            set(),
            id="another-present-finding-on-the-same-method",
        ),
        pytest.param(
            {**LAYERS, "model.physics.storage_heat": "observed"},
            set(),
            id="both-stop-at-observed-storage-heat",
        ),
        # The present check stops here too, with buildings or without.
        pytest.param(
            {**LAYERS, **BARE, "model.physics.storage_heat": "observed"},
            set(),
            id="observed-storage-heat-without-buildings",
        ),
        pytest.param(
            {**LAYERS, **BARE},
            set(),
            id="both-allow-ohm-with-spartacus-without-buildings",
        ),
        *(
            pytest.param(
                {STABILITY: stability, SUBLAYER: sublayer},
                set(),
                id=f"both-judge-{stability}-with-{sublayer}",
            )
            for stability in ("hoegstrom", "CN98", "BH71")
            for sublayer in ("most", "HF08", "variable")
        ),
        *(
            pytest.param(
                {STORAGE: storage, "model.physics.ohm_inc_qf": choice, RATIO: 2.5},
                set(),
                id=f"both-judge-{storage}-with-ohm-inc-qf-{choice}",
            )
            for storage in ("ohm", "ehc", "dyohm", "dyohm_building", "observed")
            for choice in ("include", "exclude")
        ),
        *(
            pytest.param(
                {STORAGE: storage, RATIO: ratio},
                set(),
                id=f"both-judge-{storage}-with-a-surface-ratio-{ratio}",
            )
            for storage in ("ohm", "dyohm", "dyohm_building")
            for ratio in (0, 1e-9, None, ..., -1)
        ),
        *(
            pytest.param(
                {
                    **STEBBS,
                    "model.physics.emissions": emissions,
                    STORAGE: storage,
                    "model.physics.net_radiation": radiation,
                },
                set(),
                id=f"both-judge-stebbs-{number}",
            )
            for number, (emissions, storage, radiation) in enumerate(
                product(
                    ("stebbs", {"heat": "J11"}),
                    ("stebbs", "ehc", "ohm"),
                    ({"spartacus": {"ldown": "air"}}, {"narp": {"ldown": "air"}}),
                )
            )
        ),
        pytest.param(
            {f"{SITE}.z": 10.0, "model.physics.net_radiation": "foo"},
            set(),
            id="the-present-rule-waits-for-an-option",
        ),
        pytest.param(
            {
                **SNOW_ON,
                f"{SNOW}.snow_albedo_min": 0.8,
                f"{SNOW}.snow_albedo_max": 0.8,
            },
            set(),
            id="both-stop-at-equal-limits-of-snow-albedo",
        ),
        pytest.param(
            {
                **SNOW_ON,
                f"{SNOW}.water_holding_capacity_min": 0.2,
                f"{SNOW}.snow_albedo_min": 0.9,
            },
            set(),
            id="both-stop-at-two-pairs-of-snow-limits",
        ),
        pytest.param(
            {
                **SNOW_ON,
                f"{SNOW}.snow_albedo_min": ...,
                f"{SNOW}.snow_albedo_max": 0.4,
            },
            set(),
            id="both-take-the-default-of-a-snow-limit",
        ),
        pytest.param({**SNOW_ON, SNOW: {}}, set(), id="both-take-the-defaults-of-snow"),
        pytest.param(
            {**SNOW_ON, f"{SNOW}.snow_albedo_min": None},
            set(),
            id="both-stop-at-an-empty-snow-limit",
        ),
        pytest.param(
            {f"{SNOW}.snow_albedo_min": 0.9, f"{SNOW}.snow_albedo_max": 0.8},
            set(),
            id="both-leave-snow-that-is-off",
        ),
        pytest.param(
            _season(51.5, 201, 200), set(), id="both-doubt-a-season-in-winter"
        ),
        pytest.param(_season(23.49, 300, 90), set(), id="both-allow-it-in-the-tropics"),
        pytest.param(_season(23.5, 300, 90), set(), id="both-doubt-it-at-the-tropic"),
        pytest.param(_season(-23.49, 100, 300), set(), id="the-same-south-of-the-line"),
        pytest.param(
            _season(-23.5, 100, 300), set(), id="both-doubt-a-southern-winter"
        ),
        pytest.param(_season(-34.0, 1, 90), set(), id="both-allow-january-to-march"),
        pytest.param(_season(-34.0, 1, 91), set(), id="both-doubt-one-day-more"),
        pytest.param(_season(-34.0, 305, 366), set(), id="both-allow-from-november"),
        pytest.param(_season(-34.0, 304, 365), set(), id="both-doubt-one-day-earlier"),
        # Two empty days mean that irrigation has no season.
        pytest.param(_season(51.5, None, None), set(), id="both-allow-no-season"),
        pytest.param(
            {**_season(51.5, 300, 90), f"{IRRIGATION}.daywat.monday": 0},
            set(),
            id="both-leave-a-season-without-days",
        ),
        pytest.param(
            {
                "model.physics.stebbs.enabled": True,
                f"{ARCHETYPE}.archetype_height": True,
                f"{ARCHETYPE}.archetype_name": None,
            },
            {(f"{ARCHETYPE}.archetype_height", "nothing", "cannot run")},
            id="a-finding-around-the-value-about-another",
        ),
        pytest.param(
            {f"{SITE}.z": math.inf, f"{SITE}.z0m_in": True},
            {(f"{SITE}.z0m_in", "nothing", "cannot run")},
            id="a-finding-on-a-name-that-begins-the-same",
        ),
        pytest.param(
            {"sites[0].name": "must exceed", f"{SITE}.z": 30.0},
            set(),
            id="a-site-with-the-words-of-a-message",
        ),
    ],
)
def test_only_what_the_checks_say_differently_is_listed(edits, expected):
    differences, _ = _compare(edits)
    assert _said(differences) == expected


OBSERVED_SOIL = {
    "soil_moisture": "observed",
    "land_cover.surface.soil_field_capacity": 0.45,
    "all_sites[i].soil_observation.layer_depth": [0.35, 0.35],
}
GROUPS = "model.control.output.groups"
FORCING = "model.control.forcing.file"
CLOCK = "model.control.output.timestamp_reference"
MEASURED = {"net_radiation": {"narp": {"ldown": "observed"}}}
SAMPLE_FILE = "measured_longwave_not_from_the_sample"
ENVELOPE = "building_archetype.envelope"
BRICK = {
    "thickness": 0.1,
    "conductivity": 1,
    "density": 1000,
    "specific_heat_capacity": 1000,
}
ABSURD = {**BRICK, "density": 1e300, "specific_heat_capacity": 1e300}
NO_LAYERS = "envelope_that_ehc_can_use"
MARKED = {**BRICK, "insulation": True}
STORAGE, COUPLING = "storage_heat", "ehc_surface_coupling"
IN_LAYERS_WITH_EHC = {STORAGE: "ehc", "net_radiation": {"spartacus": {"ldown": "air"}}}
PAVED, BUILT, WATER = (
    f"land_cover.{surface}.thermal_layers" for surface in ("paved", "bldgs", "water")
)
ROOFS = "vertical_layers.roofs[i].thermal_layers"
OUTER_ZERO, INNER_ZERO = [0, 1, 1, 1, 1], [1, 1, 0, 1, 1]
SURFACE_LAYERS = "layers_of_a_surface_above_zero"
GRASS_STORE = "all_sites[i].land_cover.grass.soil_store_capacity"


@pytest.mark.parametrize(
    ("edits", "rule"),
    [
        ({"all_sites[i].gridiv": [4, 4]}, "each_site_has_its_own_number"),
        ({"all_sites[i].gridiv": [1, 2, 1, 2]}, "each_site_has_its_own_number"),
        ({"all_sites[i].gridiv": [1, 2]}, None),
        ({"all_sites[i].gridiv": [None, None]}, None),
        ({**OBSERVED_SOIL, GRASS_STORE: [150, 140]}, "sites_share_one_measured_soil"),
        # Within a millionth, two soils are the same.
        ({**OBSERVED_SOIL, GRASS_STORE: [150, 150.00001]}, None),
        ({GRASS_STORE: [150, 140]}, None),
        ({STORAGE: "dyohm", f"{PAVED}.dz": OUTER_ZERO}, SURFACE_LAYERS),
        ({STORAGE: "dyohm", f"{PAVED}.dz": INNER_ZERO}, None),
        ({STORAGE: "ehc", f"{PAVED}.dz": INNER_ZERO}, SURFACE_LAYERS),
        ({STORAGE: "ehc", f"{PAVED}.dz": [-999] * 5}, None),
        ({STORAGE: "ehc", f"{PAVED}.rho_cp": [0] * 5}, None),
        (
            {STORAGE: "ehc", COUPLING: "explicit", f"{PAVED}.dz": [-999, 1, 1, 1, 1]},
            None,
        ),
        (
            {STORAGE: "ehc", COUPLING: "implicit", f"{PAVED}.dz": [-999, 1, 1, 1, 1]},
            SURFACE_LAYERS,
        ),
        (
            {STORAGE: "ehc", f"{BUILT}.k": INNER_ZERO},
            "layers_of_buildings_above_zero",
        ),
        ({**IN_LAYERS_WITH_EHC, f"{BUILT}.k": INNER_ZERO}, None),
        (
            {STORAGE: "dyohm_building", f"{BUILT}.k": OUTER_ZERO},
            "outermost_layer_of_buildings_above_zero",
        ),
        ({STORAGE: "dyohm_building", f"{PAVED}.k": OUTER_ZERO}, None),
        (
            {**IN_LAYERS_WITH_EHC, f"{ROOFS}.k": [[1] * 5, INNER_ZERO, [1] * 5]},
            "layers_of_roofs_and_walls_above_zero",
        ),
        ({**IN_LAYERS_WITH_EHC, f"{ROOFS}.dz": [[1] * 5, [-999] * 5, [1] * 5]}, None),
        ({**IN_LAYERS_WITH_EHC, ENVELOPE: {"wall": [BRICK, ABSURD]}}, NO_LAYERS),
        (
            {
                **IN_LAYERS_WITH_EHC,
                ENVELOPE: {"roof_by_height": [[BRICK]] * 2 + [[ABSURD]]},
            },
            NO_LAYERS,
        ),
        # The run goes by the walls by height, and not by the wall.
        (
            {
                **IN_LAYERS_WITH_EHC,
                ENVELOPE: {"wall": [ABSURD], "wall_by_height": [[BRICK]] * 3},
            },
            None,
        ),
        (
            {**IN_LAYERS_WITH_EHC, "vertical_layers.roofs[i].alb": [0.1, 0.1]},
            "roofs_and_walls_for_each_layer",
        ),
        (
            {**IN_LAYERS_WITH_EHC, "initial_states.walls[i].tin": [20] * 4},
            "roofs_and_walls_for_each_layer",
        ),
        ({STORAGE: "ehc", "vertical_layers.roofs[i].alb": [0.1, 0.1]}, None),
        (
            {**IN_LAYERS_WITH_EHC, COUPLING: "explicit", f"{WATER}.rho_cp": [0] * 5},
            "water_can_store_heat",
        ),
        (
            {**IN_LAYERS_WITH_EHC, COUPLING: "implicit", f"{WATER}.rho_cp": [0] * 5},
            None,
        ),
    ],
)
def test_both_checks_stop_where_a_rule_begins_to_hold(edits, rule):
    document = sample_for(edits)
    differences, _ = _compare_document(document)
    assert differences == []
    stopped = {
        f.rule
        for f in check_config(document).findings
        if f.rule in STANDS_BESIDE and f.gives == "cannot run"
    }
    assert stopped == ({rule} if rule else set())


@pytest.mark.parametrize(
    ("edits", "rule"),
    [
        ({GROUPS: ["SUEWS", "EHC"]}, "output_groups_that_stay_the_same"),
        ({GROUPS: ["SUEWS", "DailyState"]}, None),
        ({GROUPS: []}, None),
        ({GROUPS: ["EHC"], "model.control.output.include_provisional": True}, None),
        ({**MEASURED, FORCING: "data/Forcing.TXT"}, SAMPLE_FILE),
        ({**MEASURED, FORCING: ["2011.txt", "my_forcing.txt"]}, SAMPLE_FILE),
        ({**MEASURED, FORCING: "Kc_2012_data_60.txt"}, None),
        ({FORCING: "forcing.txt"}, None),
        ({CLOCK: "daylight", "timezone": 0}, "local_clock_differs_from_utc"),
        ({CLOCK: "local_standard_time", "timezone": -3.5}, None),
        ({CLOCK: "utc", "timezone": 0}, None),
        ({STORAGE: "ehc", ENVELOPE: {}}, "envelope_is_used"),
        ({STORAGE: "ehc", ENVELOPE: {"window": [BRICK]}}, "envelope_is_used"),
        ({STORAGE: "dyohm", ENVELOPE: {"wall": [BRICK]}}, "envelope_is_used"),
        ({STORAGE: "ehc", ENVELOPE: {"wall": [BRICK]}}, None),
        ({STORAGE: "dyohm", ENVELOPE: None}, None),
        (
            {**IN_LAYERS_WITH_EHC, ENVELOPE: {"wall_by_height": [[BRICK]] * 2}},
            "envelope_given_for_each_height",
        ),
        ({**IN_LAYERS_WITH_EHC, ENVELOPE: {"wall_by_height": [[BRICK]] * 3}}, None),
        (
            {STORAGE: "ehc", ENVELOPE: {"wall": [MARKED, BRICK, MARKED]}},
            "envelope_with_one_insulation_layer",
        ),
        (
            {
                **IN_LAYERS_WITH_EHC,
                ENVELOPE: {"roof_by_height": [[BRICK], [MARKED] * 2, [MARKED]]},
            },
            "envelope_with_one_insulation_layer",
        ),
        ({STORAGE: "ehc", ENVELOPE: {"wall": [MARKED], "roof": [MARKED]}}, None),
    ],
)
def test_both_checks_say_the_same_of_names_texts_and_what_is_there(edits, rule):
    document = sample_for(edits)
    differences, _ = _compare_document(document)
    assert differences == []
    found = {f.rule for f in check_config(document).findings if f.rule in STANDS_BESIDE}
    allowed = {
        "forcing_height_low_for_tallest_building",  # of SPARTACUS
        # The sample gives the buildings other layers than these envelopes.
        "building_layers_as_in_envelope",
        "envelope_with_wall_and_roof",
        "roof_layers_as_in_envelope",
        "wall_layers_as_in_envelope",
    }
    assert found - allowed == ({rule} if rule else set())


@pytest.mark.parametrize("sublayer", ["HF08", "most"])
def test_a_rule_that_fell_silent_is_listed_in_a_finding_of_several(
    sublayer, monkeypatch
):
    # The present report has one finding on z here, for three of its rules.
    silent = "forcing_height_above_computed_roughness"
    document = sample_with({
        f"{SITE}.z": 12.0,
        SUBLAYER: sublayer,
        ROUGHNESS: "lambdap_dependent",
    })
    report = check_config(document)
    kept = tuple(found for found in report.findings if found.rule != silent)
    assert len(kept) < len(report.findings)
    lost = replace(report, findings=kept)
    monkeypatch.setattr(f"{compare.__module__}.check_config", lambda _: lost)
    differences, _ = _compare_document(document)
    assert (f"sites[0] {silent}", "cannot run", "nothing") in _said(differences)


def test_a_present_finding_without_a_rule_beside_it_is_counted_only():
    # Too high for the mean building, and for the tallest, which no rule is about.
    _, known = _compare(LAYERS)
    differences, counted = _compare({**LAYERS, f"{SITE}.z": 400.0})
    assert not differences
    assert counted == known + 1


@pytest.mark.parametrize(
    ("place", "severity", "present"),
    [
        ("z", "ERROR", "cannot run"),
        ("z", "WARNING", "doubt"),
        ("z", "INFO", "nothing"),
        ("z0m_in", "ERROR", "nothing"),
    ],
)
def test_a_missing_value_is_compared_by_its_place(place, severity, present):
    document, path = sample_with({f"{SITE}.z": None}), f"{SITE}.z"
    report = engine.validate(document)
    findings = [f for f in report.findings if f["yaml_path"] != path]
    _, known = compare(document, findings, _judged(report))
    told = {"rule_id": "made_up", "message": "", "site_index": 0}
    findings.append({**told, "yaml_path": f"{SITE}.{place}", "severity": severity})
    differences, counted = compare(document, findings, _judged(report))
    listed = set() if present == "cannot run" else {(path, present, "cannot run")}
    assert _said(differences) == listed
    assert counted == known + (present == "nothing")


@pytest.mark.parametrize(
    ("message", "listed"), [("the time zone is wrong", True), ("z is wrong", False)]
)
def test_a_finding_on_a_block_counts_where_it_names_the_value(message, listed):
    document, path = sample_with({f"{SITE}.z": None}), f"{SITE}.z"
    told = {"rule_id": "made_up", "severity": "ERROR", "site_index": 0}
    finding = {**told, "yaml_path": SITE, "message": message}
    differences, _ = compare(document, [finding], set())
    assert ((path, "nothing", "cannot run") in _said(differences)) is listed


def test_a_present_finding_counts_also_where_its_rule_was_held_back_elsewhere():
    document = sample_with(SWAP)
    differences, _ = compare(document, engine.validate(document).findings, set())
    assert _said(differences) == {(SWAPPED, "cannot run", "doubt")}


@pytest.mark.parametrize("first", [1.9, None], ids=["in-order", "missing-a-value"])
def test_each_site_is_compared_by_itself(first):
    document = sample_with({f"{SITE}.z0m_in": first})
    second = sample_with(SWAP)["sites"][0]
    document["sites"].append({**second, "gridiv": 2, "name": "second"})
    differences, _ = _compare_document(document)
    assert [d.about for d in differences] == [SWAPPED.replace("[0]", "[1]")]


def test_a_present_finding_for_all_sites_is_compared_at_each(monkeypatch):
    document = sample_with(LAYERS)
    second = deepcopy(document["sites"][0])
    document["sites"].append({**second, "gridiv": 2, "name": "second"})
    rule = "spartacus_needs_facet_storage_heat"
    both = check_config(document)
    found = [f.paths[-1][:8] for f in both.findings if f.rule == rule]
    assert found == ["sites[0]", "sites[1]"]
    assert _compare_document(document)[0] == []
    # Where the new check has nothing, no site can be named.
    silent = replace(both, findings=tuple(f for f in both.findings if f.rule != rule))
    monkeypatch.setattr(f"{compare.__module__}.check_config", lambda _: silent)
    (difference,) = _compare_document(document)[0]
    assert difference[:3] == (rule, "cannot run", "nothing")


def test_a_present_finding_for_all_sites_waits_with_the_rule():
    edits = {**LAYERS, f"{BUILDINGS}.sfr": None}
    document = sample_with(edits)
    told = {
        "rule_id": "option_dependencies",
        "message": "not supported with SPARTACUS when buildings are present",
        "severity": "ERROR",
        "yaml_path": "model.physics.storage_heat",
        "site_index": None,
    }
    differences, _ = compare(document, [told], set())
    assert "spartacus" not in " ".join(d.about for d in differences)


# --- the configurations in the repository ---------------------------------------

EXAMPLES = "docs/source/inputs/yaml/examples"
CONFIGS = "test/fixtures"


@pytest.mark.parametrize(
    ("path", "expected"),
    [
        ("benchmark/inputs/config_2026.6.5.yml", 0),
        ("benchmark/inputs/UK-LO-KCL_Ward.yaml", 24),
        (f"{CONFIGS}/release_configs/2026.4.3.yml", 24),
        (f"{CONFIGS}/release_configs/saved/2025.11.20.yml", 0),
        (f"{EXAMPLES}/forcing_single_file.yml", 16),
        (f"{EXAMPLES}/output_config_txt.yml", 16),
        (f"{CONFIGS}/nested_physics/nested.yml", 1),
        (f"{CONFIGS}/issue_1097/yaml_setup.yml", 6),
        (f"{CONFIGS}/precheck_testcase/precheck_testcase2.yml", 6),
        (f"{CONFIGS}/sparse_site.yml", 29),
    ],
)
def test_the_configurations_in_the_repository(path, expected):
    # They differ only where a value is missing that the present check has a doubt on.
    report = engine.validate(ROOT / path)
    *listed, count = list_differences(
        ROOT / path, report.findings, report.rule_evaluations
    )
    assert len(listed) == expected
    for line in listed:
        if "drainage_is_given: present nothing" in line:
            continue  # The present check asks for the block once the file has loaded.
        assert ": present doubt, new cannot run (" in line
        assert "is missing" in line or "There is no site" in line
    assert count.startswith(f"differences: {expected}; ")
    # The present check stops each of these files too, for other values.
    stopped = any(finding["severity"] == "ERROR" for finding in report.findings)
    assert stopped or not expected


def test_nothing_is_compared_where_the_present_check_refused_the_file():
    path = ROOT / CONFIGS / "mcp" / "known_bad_config.yml"
    report = engine.validate(path)
    (line,) = list_differences(path, report.findings, report.rule_evaluations)
    assert line.startswith("nothing compared")


def test_nothing_is_compared_where_an_older_file_cannot_be_converted(tmp_path):
    older = ROOT / CONFIGS / "release_configs" / "saved" / "2025.11.20.yml"
    document = yaml.safe_load(older.read_text(encoding="utf-8"))
    path = tmp_path / "config.yml"
    changed = edit(document, {f"{SITE}.z0m_in": None})
    path.write_text(yaml.safe_dump(changed), encoding="utf-8")
    report = engine.validate(path)
    (line,) = list_differences(path, report.findings, report.rule_evaluations)
    assert line.startswith("nothing compared: ")
    assert "z0m_in" in line


# --- the option of ``suews validate`` ---------------------------------------------


@pytest.fixture
def low_forcing(tmp_path, monkeypatch) -> Path:
    """Write a file on which the checks differ, and stop the clock of the envelope."""
    path = tmp_path / "config.yml"
    path.write_text(yaml.safe_dump(sample_with(LOW_FORCING)), encoding="utf-8")
    for module in (json_envelope, validate_config):
        monkeypatch.setattr(module, "_now_iso", lambda: "2026-01-01T00:00:00Z")
    monkeypatch.setattr(sys, "argv", ["suews-validate"])
    return path


def _run(*arguments: str) -> Result:
    result = CliRunner().invoke(cli, arguments)
    assert result.exception is None or isinstance(result.exception, SystemExit)
    return result


ROUTES = [
    pytest.param(("--dry-run",), id="dry-run"),
    pytest.param(("--dry-run", "--format", "json"), id="dry-run-json"),
]


@pytest.mark.parametrize("route", ROUTES)
def test_the_option_only_adds_a_list(route, low_forcing):
    plain = _run(*route, str(low_forcing))
    asked = _run(*route, OPTION, str(low_forcing))
    assert plain.exit_code == asked.exit_code == 1
    assert "Differences of the rule check" not in plain.output
    if "json" in route:
        assert asked.stdout == plain.stdout
        json.loads(asked.stdout)
        added = asked.stderr.removeprefix(plain.stderr)
    else:
        assert asked.stdout.startswith(plain.stdout)
        added = asked.stdout.removeprefix(plain.stdout)
    title, *lines = added.splitlines()
    assert title.startswith("Differences of the rule check on ")
    assert [line.split(" (")[0] for line in lines[:-1]] == [
        f"{LOW}: present nothing, new doubt",
    ]
    assert lines[-1].startswith("differences: 1; ")


@pytest.mark.parametrize("route", ROUTES)
def test_an_error_in_the_new_check_is_one_line(route, low_forcing, monkeypatch):
    def fail(document):
        raise ValueError("first line\nsecond line")

    plain = _run(*route, str(low_forcing))
    monkeypatch.setattr(f"{compare.__module__}.check_config", fail)
    asked = _run(*route, OPTION, str(low_forcing))
    assert asked.exit_code == plain.exit_code
    assert asked.output.endswith(
        "\nthe rule check failed: ValueError: first line second line\n"
    )
    assert asked.stdout.startswith(plain.stdout)


def test_a_file_that_passes_still_passes(tmp_path):
    path = tmp_path / "config.yml"
    path.write_text(yaml.safe_dump(sample_with({})), encoding="utf-8")
    result = _run("--dry-run", OPTION, str(path))
    assert result.exit_code == 0
    assert "\ndifferences: 0; " in result.output


def test_each_of_several_files_gets_its_list(low_forcing, tmp_path):
    other = tmp_path / "other.yml"
    other.write_text(yaml.safe_dump(sample_with({})), encoding="utf-8")
    result = _run("--dry-run", "--format", "json", OPTION, str(low_forcing), str(other))
    lines = [x for x in result.stderr.splitlines() if x.startswith("differences: ")]
    assert [line.split(";")[0] for line in lines] == [
        "differences: 1",
        "differences: 0",
    ]


@pytest.mark.parametrize(
    "others",
    [(), ("--dry-run", "--science-fixes", "apply"), ("--dry-run", "--accept", "x")],
    ids=["full", "fixes-applied", "suggestion-accepted"],
)
def test_the_option_is_only_for_a_dry_run_of_the_file_as_it_is(others, low_forcing):
    before = set(low_forcing.parent.iterdir())
    result = _run(*others, OPTION, str(low_forcing))
    assert result.exit_code == 2
    assert f"{OPTION} needs --dry-run" in result.output
    assert set(low_forcing.parent.iterdir()) == before


def test_the_new_check_is_not_imported_without_the_option(low_forcing):
    code = (
        "import sys\n"
        "from supy.cmd.validate_config import cli\n"
        "cli(sys.argv[1:], standalone_mode=False)\n"
        "names = ('check_differences', 'rule_check', 'rule_binding', 'rule_file')\n"
        "print([m for m in sys.modules if m.rpartition('.')[2] in names])\n"
    )
    for option, loaded in (((), False), ((OPTION,), True)):
        command = [sys.executable, "-c", code, "--dry-run", *option, str(low_forcing)]
        done = subprocess.run(command, capture_output=True, text=True, check=True)
        assert (done.stdout.splitlines()[-1] != "[]") is loaded


def test_the_option_is_not_in_the_help():
    assert OPTION not in _run("--help").output
    assert OPTION in {o for p in validate_config.cli.params for o in p.opts}


@pytest.mark.parametrize(
    "example",
    [
        pytest.param(
            {"stebbs.enabled": True, "stebbs.daylight_control": -1},
            id="daylight-control-off-or-on-0",
        ),
        pytest.param(
            {"stebbs.enabled": True, "stebbs.daylight_control": 0.5},
            id="daylight-control-off-or-on-1",
        ),
        pytest.param(
            {"stebbs.enabled": True, "stebbs.daylight_control": None},
            id="daylight-control-off-or-on-2",
        ),
        pytest.param(
            {"stebbs.enabled": True, "building_archetype.occupants": 0},
            id="metabolism-needs-occupants-3",
        ),
        pytest.param(
            {
                "stebbs.enabled": True,
                "building_archetype.occupants": 1e-07,
                "building_archetype.profile_metabolism": 100,
            },
            id="metabolism-needs-occupants-4",
        ),
        pytest.param(
            {
                "stebbs.enabled": True,
                "building_archetype.occupants": None,
                "building_archetype.profile_metabolism": 100,
            },
            id="metabolism-needs-occupants-5",
        ),
        pytest.param(
            {"stebbs.enabled": True, "stebbs.profile_flow_hot_water": 1.0000001},
            id="hot-water-share-within-limits-6",
        ),
        pytest.param(
            {"stebbs.enabled": True, "stebbs.profile_flow_hot_water.holiday.144": None},
            id="hot-water-share-within-limits-7",
        ),
        pytest.param(
            {
                "stebbs.enabled": True,
                "stebbs.setpoint": "scheduled",
                "building_archetype.profile_setpoint_temperature_heating_air": 30,
            },
            id="heating-setpoint-scheduled-30",
        ),
        pytest.param(
            {
                "stebbs.enabled": True,
                "stebbs.setpoint": "scheduled",
                "building_archetype.profile_setpoint_temperature_heating_air": 29.999999,
            },
            id="heating-setpoint-scheduled-29.999999",
        ),
        pytest.param(
            {
                "stebbs.enabled": True,
                "stebbs.setpoint": "scheduled",
                "building_archetype.profile_setpoint_temperature_cooling_air": 15,
            },
            id="cooling-setpoint-scheduled-15",
        ),
        pytest.param(
            {
                "stebbs.enabled": True,
                "stebbs.setpoint": "scheduled",
                "building_archetype.profile_setpoint_temperature_cooling_air": 15.000001,
            },
            id="cooling-setpoint-scheduled-15.000001",
        ),
        pytest.param(
            {
                "stebbs.enabled": True,
                "stebbs.setpoint": "constant",
                "building_archetype.profile_setpoint_temperature_heating_air": 30,
            },
            id="heating-setpoint-constant-30",
        ),
        pytest.param(
            {
                "stebbs.enabled": True,
                "stebbs.setpoint": "constant",
                "building_archetype.profile_setpoint_temperature_heating_air": 29.999999,
            },
            id="heating-setpoint-constant-29.999999",
        ),
        pytest.param(
            {
                "stebbs.enabled": True,
                "stebbs.setpoint": "constant",
                "building_archetype.profile_setpoint_temperature_cooling_air": 15,
            },
            id="cooling-setpoint-constant-15",
        ),
        pytest.param(
            {
                "stebbs.enabled": True,
                "stebbs.setpoint": "constant",
                "building_archetype.profile_setpoint_temperature_cooling_air": 15.000001,
            },
            id="cooling-setpoint-constant-15.000001",
        ),
        pytest.param(
            {"stebbs.enabled": True, "stebbs.capacitance": "provided"},
            id="capacitance-provided",
        ),
        pytest.param(
            {
                "stebbs.enabled": True,
                "stebbs.setpoint": "dependent",
                "building_archetype.profile_setpoint_temperature_heating_air": 35,
            },
            id="heating-setpoint-dependent",
        ),
        pytest.param(
            {
                "stebbs.enabled": True,
                "stebbs.capacitance": "parameterise",
                "building_archetype.thickness_roof_outer": None,
            },
            id="capacitance-parameterise-with-a-gap",
        ),
        pytest.param(
            {
                "lat": 51.5,
                "irrigation.daywat.monday": 1,
                "irrigation.ie_start": 300,
                "irrigation.ie_end": 90,
            },
            id="irrigation-in-the-northern-warm-season-8",
        ),
        pytest.param(
            {
                "lat": 51.5,
                "irrigation.daywat.monday": 1,
                "irrigation.ie_start": None,
                "irrigation.ie_end": None,
            },
            id="irrigation-in-the-northern-warm-season-9",
        ),
        pytest.param(
            {
                "lat": 51.5,
                "irrigation.daywat.monday": 1,
                "irrigation.ie_start": 366,
                "irrigation.ie_end": 366,
            },
            id="irrigation-in-the-northern-warm-season-10",
        ),
        pytest.param(
            {
                "lat": 51.5,
                "irrigation.daywat.monday": 1,
                "irrigation.ie_start": 1,
                "irrigation.ie_end": 1,
            },
            id="irrigation-in-the-northern-warm-season-11",
        ),
        pytest.param(
            {
                "lat": -34,
                "irrigation.daywat.monday": 1,
                "irrigation.ie_start": 1,
                "irrigation.ie_end": 365,
            },
            id="irrigation-in-the-southern-warm-season-12",
        ),
        pytest.param(
            {
                "lat": -34,
                "irrigation.daywat.monday": 1,
                "irrigation.ie_start": 120,
                "irrigation.ie_end": 200,
            },
            id="irrigation-in-the-southern-warm-season-13",
        ),
        pytest.param(
            {
                "lat": -34,
                "irrigation.daywat.monday": 1,
                "irrigation.ie_start": 1,
                "irrigation.ie_end": 91,
            },
            id="irrigation-in-the-southern-warm-season-14",
        ),
        pytest.param(
            {
                "lat": -34,
                "irrigation.daywat.monday": 1,
                "irrigation.ie_start": 304,
                "irrigation.ie_end": 366,
            },
            id="irrigation-in-the-southern-warm-season-15",
        ),
        pytest.param(
            {
                "lat": -34,
                "irrigation.daywat.monday": 1,
                "irrigation.ie_start": 305,
                "irrigation.ie_end": 366,
            },
            id="irrigation-in-the-southern-warm-season-16",
        ),
        pytest.param(
            {
                "snow": "enabled",
                "snow.snow_albedo_min": 1.0000001,
                "snow.snow_albedo_max": 1.1,
            },
            id="snow-albedo-limits-are-fractions-17",
        ),
        pytest.param(
            {
                "model.control.output.timestamp_reference": "daylight",
                "anthropogenic_emissions.startdls": None,
                "anthropogenic_emissions.enddls": 303,
            },
            id="output-clock-has-first-day-of-daylight-saving-18",
        ),
        pytest.param(
            {
                "model.control.output.timestamp_reference": "daylight",
                "anthropogenic_emissions.startdls": 86,
                "anthropogenic_emissions.enddls": None,
            },
            id="output-clock-has-first-day-of-daylight-saving-19",
        ),
        pytest.param(
            {
                "model.control.output.timestamp_reference": "daylight",
                "anthropogenic_emissions.startdls": 86,
                "anthropogenic_emissions.enddls": None,
            },
            id="output-clock-has-last-day-of-daylight-saving-20",
        ),
        pytest.param(
            {
                "lat": -10,
                "lng": 0,
                "anthropogenic_emissions.startdls": 86,
                "anthropogenic_emissions.enddls": None,
            },
            id="daylight-saving-has-both-days-21",
        ),
        pytest.param(
            {
                "emissions": {"heat": "L11", "co2": {"anthropogenic": "detailed"}},
                "anthropogenic_emissions.co2.type_traffic_rate": None,
            },
            id="traffic-rate-basis-known-22",
        ),
        *(
            pytest.param(
                {
                    f"model.control.output.{name}": value
                    for name, value in edits.items()
                },
                id=f"output-{n}",
            )
            for n, edits in enumerate((
                {"freq": 0},
                {"freq": -300},
                {"freq": None},
                {"freq": 3601, "stream_chunk": 30},
                {"freq": None, "stream_chunk": 30},
                {"freq": 0, "stream_chunk": 30},
                {"freq": 25200},
                {"freq": 25200, "stream_chunk": 30, "timestamp_reference": "daylight"},
                {"timestamp_reference": "utc"},
            ))
        ),
        *(
            pytest.param(
                {
                    "model.control.start_time": start,
                    "irrigation.daywat.monday": monday,
                    "irrigation.ie_start": 121,
                    "irrigation.ie_end": last,
                },
                id=f"the-last-day-{last}-of-irrigation-{start}-{monday}",
            )
            for start, monday, last in (
                (None, 1, 366),
                ("2011-01-01", 0, 366),
                ("2011-01-01", 1, 367),
                ("2011-01-01", 1, 366),
            )
        ),
        pytest.param(
            {
                "model.control.start_time": None,
                "anthropogenic_emissions.startdls": 86,
                "anthropogenic_emissions.enddls": 366,
            },
            id="daylight-saving-without-a-start-of-the-run",
        ),
    ],
)
def test_at_the_edges_of_a_rule_both_checks_agree(example):
    found, _ = _compare_document(sample_for(example))
    # What is said of a value alone is left to the check of each value.
    assert [d for d in found if d.about.startswith("sites[0] ")] == []
