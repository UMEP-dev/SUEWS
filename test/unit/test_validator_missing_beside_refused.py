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


def _renamed(block: str, name: str, new_name: str) -> Edits:
    """Return the edits that write the block *name* below *block* as *new_name*."""
    node: Any = sample_with({})["sites"][0]
    for part in f"{block}.{name}".split(".")[1:]:
        node = node[part]
    return {f"{block}.{new_name}": node, f"{block}.{name}": ...}


@pytest.mark.parametrize(
    "refused",
    [
        pytest.param({"zzz_note": 1}, id="unknown name at the top of the file"),
        pytest.param({f"{SITE}.timezone": 99}, id="time zone that does not exist"),
        pytest.param({f"{COVER}.ref": 5}, id="reference of a block"),
        pytest.param({"model.control": 5}, id="whole block"),
        pytest.param(
            {
                f"{COVER}.paved.soildepth": "deep",
                f"{COVER}.paved.soil_depth": ...,
            },
            id="outdated name with a wrong value",
        ),
        pytest.param({"model.control.soildepth": 1}, id="outdated name out of place"),
        pytest.param({f"{SITE}.vertical_layers.roofs": [5]}, id="entry of a list"),
        pytest.param(
            {
                f"{SITE}.timezone": 99,
                "zzz_note": 1,
                "model.physics.snow": "maybe",
                f"{COVER}.paved.alb": "x",
            },
            id="several at once",
        ),
    ],
)
def test_the_kind_of_refused_field_does_not_matter(refused: Edits) -> None:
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


@pytest.mark.parametrize("entry", [5, None])
@pytest.mark.parametrize("position", [0, 1])
def test_a_stray_entry_among_the_sites_does_not_hide_the_others(
    entry: object, position: int
) -> None:
    config = sample_with({HEIGHT: ...})
    config["sites"].insert(position, entry)
    report = validate_config(
        config, mode="public", forcing="off", science_fixes="suggest"
    )

    height = HEIGHT.replace("[0]", f"[{1 - position}]")
    severity = {issue.yaml_path: issue.severity for issue in report.issues}
    assert severity.get(height) == "ERROR"


GROWTH = f"{COVER}.dectr.lai.gdd_full"
CROWN = f"{COVER}.dectr.fai_deciduous_tree"


@pytest.mark.parametrize(
    ("option", "missing"),
    [("leaf_area_index", GROWTH), ("frontal_area_index", CROWN)],
)
@pytest.mark.parametrize("misspelt", ["option", "choice"])
def test_a_value_that_only_one_choice_needs_stays_a_warning(
    option: str, missing: str, misspelt: str
) -> None:
    path = f"model.physics.{option}"
    wrong = (
        {path: "observd"}
        if misspelt == "choice"
        else {path: ..., f"{path}x": "observed"}
    )

    assert [found[0] for found in _reported({missing: ...}, missing)] == ["ERROR"]
    assert [found[0] for found in _reported({missing: ..., **wrong}, missing)] == [
        "WARNING"
    ]
    assert [found[0] for found in _reported({HEIGHT: ..., **wrong}, HEIGHT)] == [
        "ERROR"
    ]


def test_a_misspelt_scheme_does_not_ask_for_the_values_of_the_default() -> None:
    slopes = f"{COVER}.paved.ohm_coef"
    edits = {
        "model.physics.storage_heat": ...,
        "model.physics.strage_heat": "ohm",
        slopes: ...,
    }

    assert "ERROR" not in [found[0] for found in _reported(edits, slopes)]


@pytest.mark.parametrize(
    ("block", "name", "new_name", "asked"),
    [
        (COVER, "bldgs", "bldg", "bldgh"),
        (COVER, "evetr", "evergreen", "height_evergreen_tree"),
        (COVER, "bsoil", "bare_soil", "soil_depth"),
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
    """The second one waits for the first, as in a file with no refused field (gh#3177)."""
    both = {HEIGHT: ..., OHM_SLOPE: ...}
    for edits in (both, {**both, **UNKNOWN_NAME}):
        assert [found[0] for found in _reported(edits, HEIGHT)] == ["ERROR"]
        assert [found[0] for found in _reported(edits, OHM_SLOPE)] == ["WARNING"]


def test_a_refused_fraction_does_not_hide_the_coefficients_of_another_surface() -> None:
    edits = {f"{COVER}.dectr.sfr": 1.7, OHM_SLOPE: ...}

    assert [found[0] for found in _reported(edits, OHM_SLOPE)] == ["ERROR"]


@pytest.mark.parametrize(
    "option", ["snow", "net_radiation", "emissions", "water_use", "roughness_sublayer"]
)
@pytest.mark.parametrize("misspelt", ["option", "choice"])
def test_a_coefficient_that_every_choice_needs_is_an_error(
    option: str, misspelt: str
) -> None:
    path = f"model.physics.{option}"
    chosen = sample_with({})["model"]["physics"][option]
    wrong = {path: "zz"} if misspelt == "choice" else {path: ..., f"{path}x": chosen}

    assert [found[0] for found in _reported({OHM_SLOPE: ..., **wrong}, OHM_SLOPE)] == [
        "ERROR"
    ]


def test_a_value_needed_under_one_split_of_two_refused_fractions() -> None:
    """The conductances are read only where there is vegetation."""
    conductance = f"{SITE}.conductance.g_t"
    edits = {
        f"{COVER}.dectr.sfr": "x",
        f"{COVER}.water.sfr": "x",
        f"{COVER}.grass.sfr": 0.0,
        f"{COVER}.evetr.sfr": 0.0,
        conductance: ...,
        HEIGHT: ...,
    }

    assert "ERROR" not in [found[0] for found in _reported(edits, conductance)]
    assert [found[0] for found in _reported(edits, HEIGHT)] == ["ERROR"]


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
