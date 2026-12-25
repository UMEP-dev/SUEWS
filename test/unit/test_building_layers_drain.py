"""Roofs and walls that carry the building's water need a drainage equation (gh#3280).

The cases are the examples of the issue and, from "a small building fraction"
and "an equation for the buildings only" on, further examples written by a
reader who only had the text of the issue.
"""

from __future__ import annotations

from copy import deepcopy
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

RULE = "building_layers_drain"
LAND = "sites[0].properties.land_cover"
DRAIN = f"{LAND}.bldgs.storage_drain_params"
EQUATION = f"{DRAIN}.drain_eq"
EHC = {"model.physics.storage_heat": "ehc"}
SPARTACUS = {"model.physics.net_radiation": {"spartacus": {"ldown": "air"}}}
SWITCHED_ON = {**EHC, **SPARTACUS}
SNOW = {"model.physics.snow": "enabled"}
NO_BUILDINGS = {
    f"{LAND}.bldgs.sfr": {"value": 0.0},
    f"{LAND}.paved.sfr": {"value": 0.81},
}
SMALL_BUILDINGS = {
    f"{LAND}.bldgs.sfr": {"value": 0.01},
    f"{LAND}.paved.sfr": {"value": 0.80},
}
REST_OF_THE_BLOCK = ("store_min", "store_max", "drain_coef_1", "drain_coef_2")


def _is(number: Any) -> dict[str, Any]:
    return {EQUATION: {"value": number}}


LEFT_OUT = {EQUATION: ...}


def _findings(config: dict[str, Any] | SUEWSConfig) -> list[tuple[str, str]]:
    """Return the path and message of each finding of the rule on *config*."""
    report = validate_config(config, mode="public", forcing="off")
    found = [issue for issue in report.issues if issue.rule_id == RULE]
    assert all(issue.severity == "WARNING" for issue in found)
    assert not report.errors or not found
    return [(issue.yaml_path, issue.message) for issue in found]


@pytest.mark.parametrize(
    ("changes", "says"),
    [
        pytest.param(_is(0), "drain_eq is 0", id="zero"),
        pytest.param(_is(4), "drain_eq is 4", id="four"),
        pytest.param(LEFT_OUT, "drain_eq is left out, which means 0", id="left out"),
        pytest.param(_is(-999), "drain_eq is -999", id="sentinel"),
        pytest.param(
            {**SMALL_BUILDINGS, **_is(0)},
            "drain_eq is 0",
            id="a small building fraction",
        ),
        pytest.param(_is(-1), "drain_eq is -1", id="a negative number"),
        pytest.param(
            {**LEFT_OUT, **{f"{DRAIN}.{name}": ... for name in REST_OF_THE_BLOCK}},
            "drain_eq is left out, which means 0",
            id="left out of a nearly empty block",
        ),
        pytest.param(
            {
                **_is(5),
                f"{LAND}.paved.storage_drain_params.drain_eq": {"value": 1},
            },
            "drain_eq is 5",
            id="beside another surface with an equation",
        ),
    ],
)
def test_roofs_and_walls_that_do_not_drain(changes, says):
    ((path, message),) = _findings(sample_with({**SWITCHED_ON, **changes}))
    assert path == EQUATION
    assert message.startswith(
        f"Site 'KCL': land_cover.bldgs.storage_drain_params.{says}, and only 1, 2 and 3"
    )


@pytest.mark.parametrize(
    "changes",
    [
        pytest.param(SWITCHED_ON, id="three"),
        pytest.param({**SWITCHED_ON, **_is(1)}, id="one"),
        pytest.param({**SWITCHED_ON, **_is(2)}, id="two"),
        pytest.param(_is(0), id="the options of the sample"),
        pytest.param({**SWITCHED_ON, **SNOW, **_is(0)}, id="with snow"),
        pytest.param({**SWITCHED_ON, **NO_BUILDINGS, **_is(0)}, id="no buildings"),
        pytest.param({**EHC, **_is(0)}, id="EHC alone"),
        pytest.param(
            {
                **SWITCHED_ON,
                f"{LAND}.paved.storage_drain_params.drain_eq": {"value": 0},
                f"{LAND}.dectr.storage_drain_params.drain_eq": {"value": 4},
            },
            id="an equation for the buildings only",
        ),
        pytest.param(
            {
                **SWITCHED_ON,
                f"{DRAIN}.drain_coef_1": {"value": 0.0},
                f"{DRAIN}.drain_coef_2": {"value": 0.0},
            },
            id="coefficients of zero",
        ),
        pytest.param({**SPARTACUS, **_is(0)}, id="SPARTACUS alone"),
        pytest.param(LEFT_OUT, id="left out under the options of the sample"),
        pytest.param({**SWITCHED_ON, **SNOW, **LEFT_OUT}, id="left out with snow"),
        pytest.param(
            {**SWITCHED_ON, **NO_BUILDINGS, **_is(-999)},
            id="the sentinel without buildings",
        ),
    ],
)
def test_nothing_to_report(changes):
    assert _findings(sample_with(changes)) == []


@pytest.mark.parametrize(
    "changes",
    [
        pytest.param(_is(None), id="null"),
        pytest.param(_is(2.5), id="not a whole number"),
        pytest.param({EQUATION: {"ref": {"desc": "none"}}}, id="only a reference"),
        pytest.param({DRAIN: ...}, id="no block"),
        pytest.param({DRAIN: {}}, id="an empty block"),
        pytest.param({DRAIN: None}, id="a null block"),
    ],
)
def test_other_checks_refuse_what_is_no_number(changes):
    report = validate_config(sample_with({**SWITCHED_ON, **changes}))
    assert any(finding.yaml_path.startswith(DRAIN) for finding in report.errors)
    assert RULE not in {issue.rule_id for issue in report.issues}


def _second(changes: dict[str, Any]) -> dict[str, Any]:
    return {
        path.replace("sites[0]", "sites[1]"): value for path, value in changes.items()
    }


@pytest.mark.parametrize(
    ("changes", "expected"),
    [
        pytest.param(_second(_is(4)), {1: "KCL2': %s is 4"}, id="second"),
        pytest.param(
            {**NO_BUILDINGS, **_is(0), **_second(_is(0))},
            {1: "KCL2': %s is 0"},
            id="no buildings at the first",
        ),
        pytest.param(
            {**_is(0), **_second(LEFT_OUT)},
            {0: "KCL': %s is 0", 1: "KCL2': %s is left out"},
            id="both",
        ),
        pytest.param({**_is(1), **_second(_is(2))}, {}, id="neither"),
    ],
)
def test_each_site_is_judged_alone(changes, expected):
    config = sample_with(SWITCHED_ON)
    config["sites"].append({**deepcopy(config["sites"][0]), "name": "KCL2"})
    config["sites"][1]["gridiv"] = 2
    found = dict(_findings(edit(config, changes)))
    name = "land_cover.bldgs.storage_drain_params.drain_eq"
    assert set(found) == {EQUATION.replace("[0]", f"[{i}]") for i in expected}
    for site, words in expected.items():
        assert words % name in found[EQUATION.replace("[0]", f"[{site}]")]


def test_another_wrong_value_of_the_block_does_not_hide_it():
    changes = {**SWITCHED_ON, **_is(0), f"{DRAIN}.store_min": {"value": "wet"}}
    report = validate_config(sample_with(changes))
    found = {issue.rule_id for issue in report.issues}
    assert RULE in found
    assert any(issue.yaml_path == f"{DRAIN}.store_min" for issue in report.errors)


def test_a_model_built_in_python_is_judged_too():
    model = SUEWSConfig.from_dict(sample_with(SWITCHED_ON))
    assert _findings(model) == []
    drain = model.sites[0].properties.land_cover.bldgs.storage_drain_params
    drain.drain_eq = 4
    ((path, message),) = _findings(model)
    assert path == EQUATION
    assert "drain_eq is 4" in message
