"""The checks of ``building_archetype.envelope``: the examples of #3318, run as stated."""

from __future__ import annotations

import copy
import json
from typing import Any

from edited_sample import sample_with
import pytest

import supy
from supy.data_model.core import SUEWSConfig
from supy.data_model.validation.pipeline.document import apply_patches_in_place
from supy.data_model.validation.pipeline.patches import (
    plan_model_dependent_nullification_patches,
)

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-VALID")]

ENVELOPE = "sites[0].properties.building_archetype.envelope"
LAYERS, UNUSED = "building_envelope_layers", "building_envelope_unused"
BRICK = {
    "thickness": 0.105,
    "conductivity": 0.77,
    "density": 1750,
    "specific_heat_capacity": 1000,
}
MINERAL_WOOL = {
    "thickness": 0.05,
    "conductivity": 0.042,
    "density": 12,
    "specific_heat_capacity": 1030,
    "insulation": True,
}
WALL = [BRICK, MINERAL_WOOL, BRICK]
MASS = {"density": 1750, "specific_heat_capacity": 1000}


def _sample(**envelope: Any) -> dict[str, Any]:
    return sample_with({ENVELOPE: envelope})


def _sample_that_reads_heights(**envelope: Any) -> dict[str, Any]:
    """Return the sample with EHC and SPARTACUS, which read the lists by height."""
    config = _sample(**envelope)
    config["model"]["physics"] |= {
        "storage_heat": "ehc",
        "net_radiation": {"spartacus": {"ldown": "air"}},
    }
    archetype = config["sites"][0]["properties"]["building_archetype"]
    archetype |= {"area_wall_external": 200.0, "area_footprint": 100.0}
    return config


def _wall_with(layer: int, **changes: Any) -> list[dict[str, Any]]:
    """Return the passing wall with fields of one *layer* set, or removed by ``...``."""
    wall = copy.deepcopy(WALL)
    wall[layer] = {
        name: value
        for name, value in {**wall[layer], **changes}.items()
        if value is not ...
    }
    return wall


def _validate(config: dict[str, Any]):
    return supy.validate_config(
        config, mode="public", forcing="off", science_fixes="suggest"
    )


def _on_envelope(report) -> list[Any]:
    """Return what is said about the block, apart from notes on omitted defaults."""
    return [
        i
        for i in report.issues
        if "envelope" in (i.yaml_path or "") and i.rule_id != "default_applied"
    ]


def _outcome(report, rule_id: str) -> str:
    (record,) = [r for r in report.rule_evaluations if r["rule_id"] == rule_id]
    return record["status"]


@pytest.mark.parametrize(
    "envelope",
    [
        {"wall": WALL},
        # An element without a marked insulation layer is valid.
        {"roof": [BRICK], "window": [BRICK], "ground_floor": [BRICK, BRICK]},
        {"internal_mass": MASS},
        {"wall_by_height": [WALL] * 3, "roof_by_height": [[BRICK]] * 3},
        {"wall": [{name: {"value": value} for name, value in BRICK.items()}]},
        {},
    ],
    ids=["issue", "no-insulation", "internal-mass", "by-height", "wrapped", "empty"],
)
def test_valid_envelope_only_gets_the_warning_that_nothing_reads_it(envelope) -> None:
    report = _validate(_sample(**envelope))

    assert not report.errors
    (issue,) = _on_envelope(report)
    assert (issue.rule_id, issue.severity) == (UNUSED, "WARNING")
    assert issue.yaml_path == ENVELOPE
    assert "no scheme chosen for this run reads it" in issue.message
    assert _outcome(report, LAYERS) == "completed"


@pytest.mark.parametrize(
    "name", ["thickness", "conductivity", "density", "specific_heat_capacity"]
)
@pytest.mark.parametrize(
    "value", [..., None, 0, -1.0, float("inf"), float("nan"), True, "thick"]
)
def test_incomplete_or_unphysical_layer_stops_the_run(name: str, value: Any) -> None:
    config = _sample(wall=_wall_with(1, **{name: value}))

    report = _validate(config)

    assert not report.is_valid
    assert f"{ENVELOPE}.wall[1].{name}" in {i.yaml_path for i in report.errors}
    with pytest.raises(ValueError, match=name):
        SUEWSConfig.from_dict(config)


@pytest.mark.parametrize("name", list(MASS))
@pytest.mark.parametrize("value", [..., 0])
def test_incomplete_internal_mass_stops_the_run(name: str, value: Any) -> None:
    mass = {k: v for k, v in {**MASS, name: value}.items() if v is not ...}

    report = _validate(_sample(internal_mass=mass))

    assert f"{ENVELOPE}.internal_mass.{name}" in {i.yaml_path for i in report.errors}


@pytest.mark.parametrize(
    ("envelope", "place"),
    [
        ({"wall": []}, "wall"),
        ({"roof_by_height": [WALL, [], WALL]}, "roof_by_height[1]"),
    ],
)
def test_element_without_layers_stops_the_run(envelope, place: str) -> None:
    report = _validate(_sample(**envelope))

    assert f"{ENVELOPE}.{place}" in {i.yaml_path for i in report.errors}


@pytest.mark.parametrize(
    ("envelope", "place"),
    [
        ({"wall": _wall_with(0, insulation=True)}, "wall"),
        ({"ground_floor": _wall_with(0, insulation=True)}, "ground_floor"),
        (
            {"wall_by_height": [WALL, WALL, _wall_with(0, insulation=True)]},
            "wall_by_height[2]",
        ),
    ],
)
def test_two_insulation_layers_are_a_warning(envelope, place: str) -> None:
    # No method reads the mark (gh#3584).
    config = _sample(**envelope)
    report = _validate(config)

    assert not report.errors
    (issue,) = [i for i in _on_envelope(report) if i.rule_id == LAYERS]

    assert issue.yaml_path == f"{ENVELOPE}.{place}"
    assert f"envelope.{place} marks layers 1, 2" in issue.message
    SUEWSConfig.from_dict(config)


@pytest.mark.parametrize("name", ["wall_by_height", "roof_by_height"])
@pytest.mark.parametrize("entries", [0, 2, 4])
def test_list_by_height_of_another_length_stops_the_run(
    name: str, entries: int
) -> None:
    config = _sample_that_reads_heights(**{name: [WALL] * entries})

    (issue,) = [i for i in _validate(config).errors if i.rule_id == LAYERS]

    assert issue.yaml_path == f"{ENVELOPE}.{name}"
    assert f"{entries} entries" in issue.message and "nlayer is 3" in issue.message
    with pytest.raises(ValueError, match="nlayer is 3"):
        SUEWSConfig.from_dict(config)


def test_clearing_the_unused_stebbs_inputs_keeps_the_block() -> None:
    """The proposal to clear them would otherwise leave layers without values."""
    envelope = {"wall": WALL, "wall_by_height": [WALL] * 3, "internal_mass": MASS}
    config = _sample(**json.loads(json.dumps(envelope)))
    config["model"]["physics"]["stebbs"] = {"enabled": False}

    (patch,) = [
        patch
        for patch in plan_model_dependent_nullification_patches(config).patches
        if patch.path == "sites[0].properties.building_archetype"
    ]
    apply_patches_in_place(config, [patch])

    archetype = config["sites"][0]["properties"]["building_archetype"]
    assert archetype["ratio_window_to_wall"]["value"] is None
    assert archetype["envelope"] == envelope


@pytest.mark.parametrize("stebbs", [False, True])
def test_sample_without_the_block_is_not_judged(stebbs: bool) -> None:
    config = sample_with({"model.physics.stebbs.enabled": stebbs})
    report = supy.validate_config(config, mode="dev", forcing="off")

    assert not _on_envelope(report)
    assert {_outcome(report, LAYERS), _outcome(report, UNUSED)} == {"not_applicable"}


def test_each_site_is_judged_on_its_own() -> None:
    config = _sample(wall=WALL)
    second = copy.deepcopy(config["sites"][0])
    second["gridiv"] = 2
    second["properties"]["building_archetype"]["envelope"] = {
        "wall": _wall_with(0, insulation=True)
    }
    config["sites"].append(second)

    issues = _on_envelope(_validate(config))

    assert sorted((i.site_index, i.rule_id) for i in issues) == [
        (0, UNUSED),
        (1, LAYERS),
        (1, UNUSED),
    ]


@pytest.mark.parametrize("stebbs", [False, True])
def test_block_survives_a_round_trip(stebbs: bool, tmp_path) -> None:
    config = _sample(wall=WALL, internal_mass=MASS)
    config["model"]["physics"]["stebbs"] = {"enabled": stebbs}

    path = tmp_path / "config.yml"
    SUEWSConfig.from_dict(config).to_yaml(path)
    envelope = (
        SUEWSConfig.from_yaml(path).sites[0].properties.building_archetype.envelope
    )

    assert [layer.insulation for layer in envelope.wall] == [False, True, False]
    assert envelope.internal_mass.model_dump(exclude_none=True) == MASS
    assert envelope.roof is None


def _layer(thickness, conductivity, density, heat_capacity, **mark) -> dict[str, Any]:
    names = ("thickness", "conductivity", "density", "specific_heat_capacity")
    values = (thickness, conductivity, density, heat_capacity)
    return dict(zip(names, values, strict=True)) | mark


MASONRY = _layer(0.2, 0.77, 1750, 1000)
CONCRETE = _layer(0.2, 1.4, 2100, 840)
FOAM = _layer(0.05, 0.04, 30, 1400, insulation=True)
GLASS = _layer(0.004, 1.0, 2500, 750, insulation=True)
AIR = _layer(0.012, 0.025, 1.2, 1005)


# Written by a fresh reviewer from the text of #3318 alone.
@pytest.mark.parametrize(
    "envelope",
    [
        pytest.param({"roof": [_layer(0.2, 1.2, 2000, 900)]}, id="roof-only"),
        pytest.param(
            {
                "wall": [BRICK | {"insulation": False}, MINERAL_WOOL, BRICK],
                "roof": [FOAM, CONCRETE | {"insulation": False}],
                "ground_floor": [CONCRETE, FOAM],
            },
            id="one-mark-in-each-element",
        ),
        pytest.param(
            {
                "wall": [MASONRY],
                "wall_by_height": [WALL, [MINERAL_WOOL, MASONRY], [MASONRY]],
            },
            id="heights-differ",
        ),
        pytest.param(
            {"wall": [_layer(25.0, 400, 0.5, 1), _layer(1e-6, 0.77, 1750, 1000)]},
            id="implausible-but-positive",
        ),
    ],
)
def test_reviewer_examples_that_pass(envelope) -> None:
    report = _validate(_sample(**envelope))

    assert not report.errors
    assert [i.rule_id for i in _on_envelope(report)] == [UNUSED]


# Written by the same reviewer.
@pytest.mark.parametrize(
    ("envelope", "place", "words"),
    [
        pytest.param(
            {
                "wall": [MASONRY],
                "ground_floor": [CONCRETE, _layer(0.08, -0.035, 30, 1400)],
            },
            "ground_floor[1].conductivity",
            "",
            id="negative-in-one-element",
        ),
        pytest.param(
            {"wall": [MASONRY], "internal_mass": MASS | {"density": 0}},
            "internal_mass.density",
            "",
            id="massless-internal-mass",
        ),
        pytest.param(
            {
                "wall_by_height": [
                    [MASONRY],
                    [MASONRY],
                    [BRICK, {"thickness": 0.05, "conductivity": 0.042, "density": 12}],
                ]
            },
            "wall_by_height[2][1].specific_heat_capacity",
            "",
            id="missing-at-the-top",
        ),
        pytest.param(
            {"roof_by_height": [[CONCRETE], [], [CONCRETE]]},
            "roof_by_height[1]",
            "",
            id="empty-height",
        ),
        pytest.param(
            {"wall": [MASONRY], "window": []}, "window", "", id="empty-element"
        ),
    ],
)
def test_reviewer_examples_that_fail(envelope, place: str, words: str) -> None:
    config = _sample(**envelope)
    report = _validate(config)

    (error,) = report.errors
    assert error.yaml_path == f"{ENVELOPE}.{place}"
    assert words in error.message
    with pytest.raises(ValueError):
        SUEWSConfig.from_dict(config)


@pytest.mark.parametrize(
    ("envelope", "place", "words"),
    [
        pytest.param(
            {"window": [GLASS, AIR, GLASS]}, "window", "layers 1, 3", id="marks-apart"
        ),
        pytest.param(
            {"roof_by_height": [[CONCRETE], [FOAM, CONCRETE, FOAM], [CONCRETE]]},
            "roof_by_height[1]",
            "layers 1, 3",
            id="marks-at-one-height",
        ),
    ],
)
def test_reviewer_examples_that_warn(envelope, place: str, words: str) -> None:
    report = _validate(_sample(**envelope))

    assert not report.errors
    (warning,) = [i for i in _on_envelope(report) if i.rule_id == LAYERS]
    assert warning.yaml_path == f"{ENVELOPE}.{place}"
    assert words in warning.message


def test_one_height_of_three_layers_fails_where_it_is_read() -> None:
    """Also one of the reviewer's examples."""
    assert not _validate(_sample(wall_by_height=[WALL])).errors

    (error,) = _validate(_sample_that_reads_heights(wall_by_height=[WALL])).errors
    assert error.yaml_path == f"{ENVELOPE}.wall_by_height"
    assert "has 1 entry, but vertical_layers.nlayer is 3" in error.message
