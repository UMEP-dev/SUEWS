"""A missing value is the same error whether or not another field is refused (gh#3158).

The model asks which values a site needs once every field reads, so a refused field
ends that early. The rule table holds one problem at a time and cannot show it.
"""

from __future__ import annotations

from typing import Any

from edited_sample import edit, sample_with
import pytest

from supy.data_model.validation import validate_config

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

SITE = "sites[0].properties"
COVER = f"{SITE}.land_cover"
HEIGHT = f"{COVER}.bldgs.bldgh"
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
        pytest.param({"model.physics.storage_heat": "none_such"}, id="unknown scheme"),
        pytest.param(
            {f"{COVER}.paved.thermal_layers.dz": [0.1, "thick", 0.1, 0.1, 0.1]},
            id="list entry",
        ),
    ],
)
def test_a_missing_height_is_an_error_beside_a_refused_field(refused: Edits) -> None:
    alone = _reported({HEIGHT: ...}, HEIGHT)

    assert alone == [("ERROR", "field.missing", "land_cover", HEIGHT)]
    assert _reported({HEIGHT: ..., **refused}, HEIGHT) == alone


def test_a_value_asked_for_only_before_a_run_is_an_error_too() -> None:
    season = f"{COVER}.dectr.ohm_coef.winter_wet"
    alone = _reported({season: ...}, season)

    assert [found[0] for found in alone] == ["ERROR"] * 3
    assert _reported({season: ..., **UNKNOWN_NAME}, season) == alone


def test_a_value_under_its_outdated_name_is_not_a_missing_one() -> None:
    current = f"{COVER}.paved.soil_depth"

    assert [found[0] for found in _reported(OUTDATED_NAME, current)] == ["WARNING"]


@pytest.mark.parametrize(
    "edits",
    [
        pytest.param(
            {
                f"{COVER}.bldgs.sfr": 0.0,
                f"{COVER}.paved.sfr": 0.81,
                HEIGHT: ...,
                **UNKNOWN_NAME,
            },
            id="no buildings",
        ),
        pytest.param(
            {f"{COVER}.bldgs.sfr": {"value": "some"}, HEIGHT: ...},
            id="fraction refused",
        ),
    ],
)
def test_a_height_not_known_to_be_needed_stays_a_warning(edits: Edits) -> None:
    assert [found[0] for found in _reported(edits, HEIGHT)] == ["WARNING"]


TREE_HEIGHT = f"{COVER}.dectr.height_deciduous_tree"
OHM_SLOPE = f"{COVER}.paved.ohm_coef.summer_dry.a1"
#: The examples written from the issue alone, by an agent that had not seen the
#: code: the edits, then the severity expected at each path that is missing.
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
        {HEIGHT: "ERROR", TREE_HEIGHT: "WARNING"},
    ),
    "a wrong longitude": (
        {f"{SITE}.lng": "west", HEIGHT: ..., OHM_SLOPE: ...},
        {HEIGHT: "ERROR", OHM_SLOPE: "WARNING"},
    ),
    "an unknown physics option and no longitude": (
        {"model.physics.snow": "maybe", f"{SITE}.lng": ..., HEIGHT: ...},
        {HEIGHT: "ERROR", f"{SITE}.lng": "ERROR"},
    ),
}


@pytest.mark.parametrize(
    ("edits", "expected"),
    INDEPENDENT_EXAMPLES.values(),
    ids=INDEPENDENT_EXAMPLES.keys(),
)
def test_examples_written_from_the_issue(edits: Edits, expected: dict[str, str]) -> None:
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
            ["WARNING", "ERROR"],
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


@pytest.mark.parametrize(
    "refused",
    [
        pytest.param({f"{COVER}.bldgs": 5}, id="block of a surface"),
        pytest.param(
            {f"{COVER}.bldgs.srf": 0.38, f"{COVER}.bldgs.sfr": ...},
            id="misspelt fraction",
        ),
    ],
)
def test_other_surfaces_are_judged_without_the_refused_one(refused: Edits) -> None:
    edits = {TREE_HEIGHT: ..., HEIGHT: ..., **refused}

    assert [found[0] for found in _reported(edits, TREE_HEIGHT)] == ["ERROR"]
    assert "ERROR" not in [found[0] for found in _reported(edits, HEIGHT)]
