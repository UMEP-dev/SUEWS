"""A missing value is the same error whether or not another field is refused (gh#3158).

The model asks which values a site needs once every field reads, so a refused field
ends that early. Where the refused field may decide what is needed, the missing value
stays a warning. The rule table holds one problem at a time and cannot show either.
"""

from __future__ import annotations

from collections import Counter
from pathlib import Path
from shutil import copyfile
from typing import Any

from edited_sample import edit, sample_with
import pytest
import yaml

from supy.data_model.validation import validate_config

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

SITE = "sites[0].properties"
COVER = f"{SITE}.land_cover"
HEIGHT = f"{COVER}.bldgs.bldgh"
OHM_SLOPE = f"{COVER}.paved.ohm_coef.summer_dry.a1"
G_MAX = f"{SITE}.conductance.g_max"
G_K = f"{SITE}.conductance.g_k"
UNKNOWN_NAME = {"model.control.zzz_note": 1}
OUTDATED_NAME = {
    f"{COVER}.paved.soildepth": 350.0,
    f"{COVER}.paved.soil_depth": ...,
}

Edits = dict[str, Any]


def _reported(edits: Edits, path: str) -> list[tuple[str, str, str, str]]:
    """Return what a run on the edited sample says is missing at *path* or below."""
    report = validate_config(
        sample_with(edits), mode="public", forcing="off", science_fixes="suggest"
    )
    return [
        (issue.severity, issue.code, issue.rule_id, issue.yaml_path)
        for issue in report.issues
        if issue.code in {"field.missing", "field.needed_by_scheme"}
        and issue.yaml_path.startswith(path)
    ]


@pytest.mark.parametrize(
    "refused",
    [
        pytest.param(UNKNOWN_NAME, id="unknown name"),
        pytest.param(OUTDATED_NAME, id="outdated name"),
        pytest.param({f"{COVER}.paved.alb": 7.0}, id="value out of range"),
        pytest.param({f"{SITE}.lng": {"value": "east"}}, id="value of a wrong type"),
        pytest.param(
            {f"{COVER}.paved.thermal_layers.dz": [0.1, "thick", 0.1, 0.1, 0.1]},
            id="list entry",
        ),
    ],
)
def test_a_missing_height_is_an_error_beside_a_refused_field(refused: Edits) -> None:
    alone = _reported({HEIGHT: ...}, HEIGHT)

    assert alone == [("ERROR", "field.missing", "surface_inputs_present", HEIGHT)]
    assert _reported({HEIGHT: ..., **refused}, HEIGHT) == alone


SURFACE = "surface_inputs_present"
CONDUCTANCE = "conductance_parameters_present"
MODEL = "pydantic_model"
MISSING_HEIGHT = (SURFACE, "field.missing", HEIGHT)
MISSING_MAX = (CONDUCTANCE, "field.needed_by_scheme", G_MAX)
MISSING_SLOPE = ("ohm_coefficients_present", "field.needed_by_scheme", OHM_SLOPE)


@pytest.mark.parametrize(
    ("edits", "errors"),
    [
        pytest.param({HEIGHT: ...}, [MISSING_HEIGHT], id="omitted"),
        pytest.param({HEIGHT: None}, [MISSING_HEIGHT], id="null"),
        pytest.param(
            {G_MAX: ..., G_K: None},
            [MISSING_MAX, (CONDUCTANCE, "field.needed_by_scheme", G_K)],
            id="one-owner",
        ),
        pytest.param(
            {HEIGHT: ..., **UNKNOWN_NAME},
            [MISSING_HEIGHT, (MODEL, "field.unknown", "model.control.zzz_note")],
            id="model-error",
        ),
        pytest.param(
            {HEIGHT: ..., G_MAX: ...}, [MISSING_HEIGHT, MISSING_MAX], id="two-owners"
        ),
        pytest.param(
            {HEIGHT: ..., OHM_SLOPE: ...},
            [MISSING_HEIGHT, MISSING_SLOPE],
            id="load-and-run",
        ),
    ],
)
def test_each_rule_counts_its_missing_inputs(
    tmp_path: Path,
    sample_yaml_path: Path,
    edits: Edits,
    errors: list[tuple[str, str, str]],
) -> None:
    """A failed load still blocks even when all its errors belong to other rules."""
    config = sample_with(edits)
    weather = config["model"]["control"]["forcing"]["file"]["value"]
    copyfile(sample_yaml_path.parent / weather, tmp_path / weather)
    path = tmp_path / "config.yml"
    path.write_text(yaml.safe_dump(config, sort_keys=False), encoding="utf-8")

    report = validate_config(path, mode="public", forcing="on", science_fixes="suggest")
    result = report.to_dict()

    assert result["verdict"] == "cannot_run"
    assert sorted(
        (f["rule_id"], f["code"], f["yaml_path"])
        for f in result["findings"]
        if f["severity"] == "ERROR"
    ) == sorted(errors)
    counts = Counter(rule for rule, _, _ in errors)
    counts.setdefault(MODEL, 0)
    for rule, count in counts.items():
        (record,) = [r for r in result["rule_evaluations"] if r["rule_id"] == rule]
        assert record["status"] == "completed"
        assert record["issue_count"] == count
        assert record["blocks"] is True
        assert record["verdict"] == "needs_input"
    assert report.rule_evaluations == result["rule_evaluations"]


def test_a_value_asked_for_only_before_a_run_is_an_error_too() -> None:
    season = f"{COVER}.dectr.ohm_coef.winter_wet"
    alone = _reported({season: ...}, season)

    assert [found[0] for found in alone] == ["ERROR"] * 3
    assert _reported({season: ..., **UNKNOWN_NAME}, season) == alone


@pytest.mark.parametrize("value", [350.0, "deep"])
def test_a_value_under_its_outdated_name_is_not_a_missing_one(value: object) -> None:
    current = f"{COVER}.paved.soil_depth"
    edits = {**OUTDATED_NAME, f"{COVER}.paved.soildepth": value}

    assert [found[0] for found in _reported(edits, current)] == ["WARNING"]


def test_a_height_without_buildings_is_not_missing() -> None:
    no_buildings = {f"{COVER}.bldgs.sfr": 0.0, f"{COVER}.paved.sfr": 0.81}

    assert not _reported({**no_buildings, HEIGHT: ..., **UNKNOWN_NAME}, HEIGHT)


TREE_HEIGHT = f"{COVER}.dectr.height_deciduous_tree"
#: Examples written from the issue alone, by an agent that had not seen the code:
#: the edits, then the severity expected at each path that is missing. Those with a
#: refused fraction or option follow the rule as narrowed since.
INDEPENDENT_EXAMPLES = {
    "two refused names in the block of the missing value": (
        {
            f"{COVER}.bldgs.zzz_note": 1,
            f"{COVER}.bldgs.soildepth": 350.0,
            f"{COVER}.bldgs.soil_depth": ...,
            HEIGHT: ...,
        },
        {HEIGHT: "ERROR", f"{COVER}.bldgs.soil_depth": "WARNING"},
    ),
    "the refused fraction of another surface": (
        {f"{COVER}.dectr.sfr": 1.7, TREE_HEIGHT: ..., HEIGHT: ...},
        {HEIGHT: "WARNING", TREE_HEIGHT: "WARNING"},
    ),
    "a wrong longitude": (
        {f"{SITE}.lng": "west", HEIGHT: ..., OHM_SLOPE: ...},
        {HEIGHT: "ERROR", OHM_SLOPE: "ERROR"},
    ),
    "an unknown physics option and no longitude": (
        {"model.physics.snow": "maybe", f"{SITE}.lng": ..., HEIGHT: ...},
        {HEIGHT: "WARNING", f"{SITE}.lng": "ERROR"},
    ),
}


@pytest.mark.parametrize(
    ("edits", "expected"),
    INDEPENDENT_EXAMPLES.values(),
    ids=INDEPENDENT_EXAMPLES.keys(),
)
def test_examples_written_from_the_issue(
    edits: Edits, expected: dict[str, str]
) -> None:
    for path, severity in expected.items():
        assert [found[0] for found in _reported(edits, path)] == [severity], path


@pytest.mark.parametrize(
    ("edits", "expected"),
    [
        pytest.param(
            {
                "sites[1].properties.land_cover.grass.alb_max": "high",
                "sites[0].properties.land_cover.bldgs.bldgh": ...,
            },
            ["ERROR", None],
            id="refused in the other site",
        ),
        pytest.param(
            {
                "sites[0].properties.land_cover.bldgs.sfr": "lots",
                "sites[0].properties.land_cover.bldgs.bldgh": ...,
                "sites[1].properties.land_cover.bldgs.bldgh": ...,
            },
            ["WARNING", "WARNING"],
            id="fraction refused in one site",
        ),
    ],
)
def test_each_site_is_judged_by_its_own_values(
    edits: Edits, expected: list[str | None]
) -> None:
    config = sample_with({})
    second = {**sample_with({})["sites"][0], "name": "KCL2", "gridiv": 2}
    config["sites"].append(second)
    report = validate_config(
        edit(config, edits), mode="public", forcing="off", science_fixes="suggest"
    )

    severity = {issue.yaml_path: issue.severity for issue in report.issues}
    heights = [f"sites[{n}].properties.land_cover.bldgs.bldgh" for n in range(2)]
    assert [severity.get(height) for height in heights] == expected


def test_nothing_is_missing_where_only_a_name_is_unknown() -> None:
    assert _reported(UNKNOWN_NAME, "") == []


def _renamed(block: str, name: str, new_name: str) -> Edits:
    """Return the edits that write the block *name* below *block* as *new_name*."""
    node: Any = sample_with({})["sites"][0]
    for part in f"{block}.{name}".split(".")[1:]:
        node = node[part]
    return {f"{block}.{new_name}": node, f"{block}.{name}": ...}


def test_a_misspelt_height_does_not_count_as_missing() -> None:
    edits = _renamed(f"{COVER}.bldgs", "bldgh", "bldhg")
    report = validate_config(
        sample_with(edits), mode="public", forcing="off", science_fixes="suggest"
    )

    (error,) = report.errors
    assert error.code == "field.unknown"
    assert error.suggested_value == "Rename 'bldhg' to 'bldgh'"
    (surface,) = [r for r in report.rule_evaluations if r["rule_id"] == SURFACE]
    assert surface["issue_count"] == 0


@pytest.mark.parametrize(
    "refused",
    [
        pytest.param({"zzz_note": 1}, id="unknown name at the top of the file"),
        pytest.param({f"{SITE}.timezone": 99}, id="time zone that does not exist"),
        pytest.param(
            {
                f"{COVER}.paved.soildepth": "deep",
                f"{COVER}.paved.soil_depth": ...,
            },
            id="outdated name with a wrong value",
        ),
        pytest.param({"model.control.soildepth": 1}, id="outdated name out of place"),
        pytest.param(
            {
                f"{SITE}.anthropogenic_emissions.co2.profile_traffic_24hr.working_day": "x"
            },
            id="half of a profile",
        ),
        pytest.param(
            {
                f"{SITE}.timezone": 99,
                "zzz_note": 1,
                f"{SITE}.building_archetype.profile_metabolism.working_day": 5,
                f"{COVER}.paved.alb": "x",
            },
            id="several at once",
        ),
    ],
)
def test_the_kind_of_ordinary_field_does_not_matter(refused: Edits) -> None:
    assert [found[0] for found in _reported({HEIGHT: ..., **refused}, HEIGHT)] == [
        "ERROR"
    ]


@pytest.mark.parametrize("name", ["albedo.old", "note [m]", "", "value", True, 7])
def test_an_odd_unknown_name_does_not_matter(name: Any) -> None:
    config = sample_with({HEIGHT: ...})
    config["model"]["control"][name] = 1
    report = validate_config(
        config, mode="public", forcing="off", science_fixes="suggest"
    )

    assert "ERROR" in [i.severity for i in report.issues if i.yaml_path == HEIGHT]


PHYSICS = "model.physics"
STEBBS_ON = {f"{PHYSICS}.stebbs.enabled": True}


@pytest.mark.parametrize(
    "refused",
    [
        pytest.param({f"{PHYSICS}.storage_heat": "none_such"}, id="scheme"),
        pytest.param(
            {f"{PHYSICS}.storage_heat": ..., f"{PHYSICS}.strage_heat": "ohm"},
            id="misspelt option",
        ),
        pytest.param(
            {**STEBBS_ON, f"{PHYSICS}.stebbs.setpoint": "schedulled"},
            id="nested option",
        ),
        pytest.param({f"{COVER}.bldgs.sfr": {"value": "some"}}, id="own fraction"),
        pytest.param({f"{COVER}.dectr.sfr": "x"}, id="fraction of another surface"),
        pytest.param(
            {f"{COVER}.dectr.srf": 0.02, f"{COVER}.dectr.sfr": ...},
            id="misspelt fraction",
        ),
        pytest.param({f"{SITE}.irrigation.daywat.monday": "no"}, id="irrigation day"),
        pytest.param({f"{COVER}.dectr.soil_store_capacity": "x"}, id="soil store"),
        pytest.param({f"{COVER}.grass.alpha_bio_co2": "x"}, id="biogenic coefficient"),
        pytest.param({f"{SITE}.vertical_layers.nlayer": "two"}, id="number of layers"),
        pytest.param(
            {**STEBBS_ON, f"{SITE}.stebbs.internal_shading": "x"}, id="shading mode"
        ),
        pytest.param({f"{COVER}.paved": 5}, id="block of a surface"),
        pytest.param({"model.control": 5}, id="block"),
        pytest.param({f"{SITE}.vertical_layers.roofs": [5]}, id="block in a list"),
        pytest.param({"model.control.zzz": {"a": 1}}, id="unknown block"),
        pytest.param({"zzz": {"a": 1}}, id="unknown block at the top"),
        pytest.param({"model.control.zzz": [1, 2]}, id="unknown list"),
        pytest.param({**UNKNOWN_NAME, f"{COVER}.dectr.sfr": 1.7}, id="one of two"),
    ],
)
def test_beside_a_field_that_may_decide_the_height_stays_a_warning(
    refused: Edits,
) -> None:
    assert [found[0] for found in _reported({HEIGHT: ..., **refused}, HEIGHT)] == [
        "WARNING"
    ]


@pytest.mark.parametrize("entry", [5, None])
@pytest.mark.parametrize("position", [0, 1])
def test_beside_a_stray_entry_among_the_sites_it_stays_a_warning(
    entry: object, position: int
) -> None:
    config = sample_with({HEIGHT: ...})
    config["sites"].insert(position, entry)
    report = validate_config(
        config, mode="public", forcing="off", science_fixes="suggest"
    )

    height = HEIGHT.replace("[0]", f"[{1 - position}]")
    severity = {issue.yaml_path: issue.severity for issue in report.issues}
    assert severity.get(height) != "ERROR"


@pytest.mark.parametrize(
    ("block", "name", "new_name", "asked"),
    [
        (COVER, "bldgs", "bldg", "bldgh"),
        (COVER, "evetr", "evergreen", "height_evergreen_tree"),
        (COVER, "bsoil", "bare_soil", "soil_store_capacity"),
        (SITE, "conductance", "conductnce", "g_max"),
    ],
)
def test_the_values_under_a_misspelt_block_name_are_not_called_missing(
    block: str, name: str, new_name: str, asked: str
) -> None:
    """The unknown name is the error; its values are in the file."""
    found = _reported(_renamed(block, name, new_name), f"{block}.{name}.{asked}")

    assert [entry[0] for entry in found] == ["WARNING"]


def test_two_values_asked_for_in_different_steps() -> None:
    """Loading asks for the first and the run for the second: one report names both."""
    both = {HEIGHT: ..., OHM_SLOPE: ...}
    for edits in (both, {**both, **UNKNOWN_NAME}):
        assert [found[0] for found in _reported(edits, HEIGHT)] == ["ERROR"]
        assert [found[0] for found in _reported(edits, OHM_SLOPE)] == ["ERROR"]


def test_a_refused_coefficient_does_not_ask_for_those_of_another_surface() -> None:
    """A missing one would: the model then reads the coefficients of ``dectr``."""
    missing = f"{COVER}.dectr.alpha_enh_bioco2"
    edits = {
        "model.physics.emissions": {
            "heat": "J11",
            "co2": {"anthropogenic": "qf_linked", "biogenic": "bellucco_general"},
        },
        missing: None,
        f"{COVER}.evetr.alpha_bio_co2": "no",
    }
    report = validate_config(
        sample_with(edits), mode="public", forcing="off", science_fixes="suggest"
    )

    rules = [
        rule
        for issue in report.issues
        if issue.yaml_path == missing
        for rule in (issue.rule_id, *issue.also_reported_by)
    ]
    assert "active_scheme_nulls" not in rules
