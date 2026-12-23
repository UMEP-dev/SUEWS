"""Thermal layers that the storage heat scheme reads must be there (gh#3093).

Each case changes the packaged sample. The first group is the issue's own; the
second was written from the issue alone, by an agent that had not seen the code.
"""

from __future__ import annotations

import copy
from typing import Any

from edited_sample import edit, sample_with
import pytest

from supy.data_model import SUEWSConfig
from supy.data_model.validation import validate_config

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

COVER = "sites[0].properties.land_cover"
LISTS = ("dz", "k", "rho_cp")
RULES = {"ehc_facet_inputs_present", "dyohm_storage_inputs"}


def _scheme(name: str) -> dict[str, Any]:
    return {"model.physics.storage_heat": name, "model.physics.ohm_inc_qf": "exclude"}


DYOHM = _scheme("dyohm")
DYOHM_BUILDING = _scheme("dyohm_building")
EHC = {"model.physics.storage_heat": "ehc"}
STEBBS = {
    "model.physics.net_radiation": {"spartacus": {"ldown": "air"}},
    **_scheme("stebbs"),
    "model.physics.stebbs.enabled": True,
}


def _layers(surface: str, name: str = "") -> str:
    return f"{COVER}.{surface}.thermal_layers" + (f".{name}" if name else "")


def _all(*surfaces: str) -> set[str]:
    return {_layers(surface, name) for surface in surfaces for name in LISTS}


def _reported(config: dict[str, Any], mode: str) -> tuple[list[str], set[str]]:
    """Return the missing lists that the two rules report, and every error's path."""
    report = validate_config(config, mode=mode, forcing="off", science_fixes="suggest")
    errors = [issue for issue in report.issues if issue.severity == "ERROR"]
    missing = sorted(
        issue.yaml_path
        for issue in errors
        if RULES & {issue.rule_id, *issue.also_reported_by}
        and ".thermal_layers." in issue.yaml_path
    )
    return missing, {issue.yaml_path for issue in errors}


CASES = [
    # The examples and the edge cases of the issue.
    pytest.param(DYOHM, set(), "public", id="dyohm, all there"),
    pytest.param(
        {**DYOHM_BUILDING, _layers("paved"): ...},
        set(),
        "public",
        id="dyohm_building does not read paved",
    ),
    pytest.param(
        {**DYOHM, _layers("paved"): ..., _layers("water"): ...},
        _all("paved", "water"),
        "public",
        id="dyohm, two blocks",
    ),
    pytest.param(
        {**DYOHM, _layers("grass", "k"): ...},
        {_layers("grass", "k")},
        "public",
        id="dyohm, one list",
    ),
    pytest.param(
        {**STEBBS, _layers("paved"): ...}, _all("paved"), "dev", id="stebbs, one block"
    ),
    pytest.param({_layers("paved"): ...}, set(), "public", id="ohm"),
    pytest.param(
        {
            **DYOHM,
            _layers("paved"): ...,
            f"{COVER}.paved.sfr": 0.0,
            f"{COVER}.bldgs.sfr": 0.81,
        },
        _all("paved"),
        "public",
        id="dyohm, an absent surface",
    ),
    pytest.param(
        {**DYOHM, _layers("water"): None},
        _all("water"),
        "public",
        id="dyohm, null block",
    ),
    pytest.param(
        {**DYOHM, _layers("bldgs"): None, _layers("grass", "k"): ...},
        _all("bldgs") | {_layers("grass", "k")},
        "public",
        id="dyohm, null block of the buildings",
    ),
    pytest.param(
        {**EHC, _layers("paved"): None}, _all("paved"), "public", id="ehc, null block"
    ),
    # Independent examples.
    pytest.param(
        {**EHC, _layers("bldgs", "rho_cp"): ..., _layers("water", "dz"): ...},
        {_layers("bldgs", "rho_cp"), _layers("water", "dz")},
        "public",
        id="ehc, two lists",
    ),
    pytest.param(
        {**DYOHM, _layers("evetr"): ..., _layers("bsoil", "k"): None},
        _all("evetr") | {_layers("bsoil", "k")},
        "public",
        id="dyohm, a block and a null",
    ),
    pytest.param(
        {
            **DYOHM_BUILDING,
            _layers("bldgs"): {},
            _layers("grass"): None,
            _layers("water", "k"): ...,
        },
        _all("bldgs"),
        "public",
        id="dyohm_building, only the buildings count",
    ),
    pytest.param(
        {
            **DYOHM_BUILDING,
            f"{COVER}.bldgs.sfr": 0.0,
            f"{COVER}.paved.sfr": 0.81,
            _layers("bldgs", "dz"): None,
        },
        {_layers("bldgs", "dz")},
        "public",
        id="dyohm_building, no buildings",
    ),
    pytest.param(
        {**STEBBS, _layers("bldgs"): ...}, set(), "dev", id="stebbs, bldgs not read"
    ),
    pytest.param(
        {
            **STEBBS,
            _layers("water"): None,
            _layers("bldgs", "k"): None,
            _layers("evetr", "rho_cp"): ...,
        },
        _all("water") | {_layers("evetr", "rho_cp")},
        "dev",
        id="stebbs, bldgs against the others",
    ),
    pytest.param(
        {
            "model.physics.net_radiation": {"spartacus": {"ldown": "air"}},
            "model.physics.stebbs.enabled": True,
            _layers("grass"): ...,
            _layers("water", "k"): None,
        },
        set(),
        "dev",
        id="ohm beside stebbs",
    ),
]


@pytest.mark.parametrize(("edits", "missing", "mode"), CASES)
def test_a_missing_list_is_an_error_where_the_scheme_reads_it(
    edits: dict[str, Any], missing: set[str], mode: str
) -> None:
    lists, errors = _reported(sample_with(edits), mode)

    assert lists == sorted(missing)
    # A block set to null is itself refused too, whatever the scheme.
    nulls = {path for path, value in edits.items() if value is None}
    assert {path for path in nulls if path.endswith(".thermal_layers")} <= errors


def test_each_site_is_checked() -> None:
    config = sample_with(DYOHM)
    second = copy.deepcopy(config["sites"][0])
    second.update(name="KCL2", gridiv=2)
    config["sites"].append(second)
    dectr = _layers("dectr", "k").replace("sites[0]", "sites[1]")
    edit(config, {_layers("bsoil", "dz"): ..., dectr: ...})

    assert _reported(config, "public")[0] == [_layers("bsoil", "dz"), dectr]


@pytest.mark.parametrize(
    ("scheme", "status"),
    [
        (DYOHM, "completed"),
        (DYOHM_BUILDING, "completed"),
        (STEBBS, "completed"),
        (EHC, "completed"),
        ({}, "not_applicable"),
    ],
    ids=["dyohm", "dyohm_building", "stebbs", "ehc", "ohm"],
)
def test_the_rule_is_recorded_as_checked_where_the_scheme_reads_layers(
    scheme: dict[str, Any], status: str
) -> None:
    report = validate_config(sample_with(scheme), mode="dev", forcing="off")

    (record,) = [
        row
        for row in report.rule_evaluations
        if row["rule_id"] == "ehc_facet_inputs_present"
    ]
    assert record["status"] == status


@pytest.mark.parametrize("scheme", [DYOHM, STEBBS], ids=["dyohm", "stebbs"])
def test_loading_refuses_the_file_too(scheme: dict[str, Any]) -> None:
    config = sample_with({**scheme, _layers("paved", "k"): ...})

    with pytest.raises(ValueError, match=r"paved\.thermal_layers\.k is missing"):
        SUEWSConfig.from_dict(config)


def test_loading_names_a_missing_building_list_once() -> None:
    """The building rule of DyOHM reports it, so the general one stays silent."""
    with pytest.raises(ValueError, match=r"bldgs\.thermal_layers\.k") as refused:
        SUEWSConfig.from_dict(sample_with({**DYOHM, _layers("bldgs", "k"): ...}))

    assert "bldgs.thermal_layers.k is missing" not in str(refused.value)
