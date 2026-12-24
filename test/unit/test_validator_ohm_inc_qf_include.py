"""OHM may be driven by Q*+QF, with a warning about its coefficients (gh#3238).

The rule table has one row for each rule, and the row of ``option_dependencies``
covers another finding. These are the examples of the issue.
"""

from __future__ import annotations

import copy
from typing import Any

from edited_sample import sample_with
import pytest

from supy.data_model.validation import validate_config

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

STORAGE = "model.physics.storage_heat"
INC_QF = "model.physics.ohm_inc_qf"
NESTED_QF = "model.physics.storage_heat.ohm.include_qf"
CODES = {"scheme.coefficients_mismatch", "scheme.incompatible"}


def _report(
    edits: dict[str, Any], mode: str = "public"
) -> tuple[list[tuple[str, str]], Any]:
    """Return the severity and code of this rule's findings, and the report."""
    report = validate_config(
        sample_with(edits), mode=mode, forcing="off", science_fixes="suggest"
    )
    found = [
        (i.severity, i.code)
        for i in report.issues
        if i.yaml_path in {INC_QF, NESTED_QF} and i.code in CODES
    ]
    return found, report


@pytest.mark.parametrize(
    "edits",
    [
        pytest.param({STORAGE: {"ohm": {"include_qf": True}}}, id="nested"),
        pytest.param({STORAGE: "ohm", INC_QF: "include"}, id="flat"),
        pytest.param(
            {STORAGE: "dyohm_building", INC_QF: "include"}, id="dyohm_building"
        ),
    ],
)
def test_qf_in_ohm_is_a_warning_and_can_run(edits: dict[str, Any]) -> None:
    found, report = _report(edits)

    assert found == [("WARNING", "scheme.coefficients_mismatch")]
    assert not [i for i in report.issues if i.severity == "ERROR"]
    [issue] = [i for i in report.issues if i.code == "scheme.coefficients_mismatch"]
    assert "coefficients must have been fitted to Q*+QF" in issue.message
    assert issue.message.endswith("unless yours were fitted to Q*+QF.")
    if edits[STORAGE] == "dyohm_building":
        assert "except buildings" in issue.message
        assert "ohm_inc_qf: exclude" in issue.message
    else:
        assert "include_qf: false" in issue.message


@pytest.mark.parametrize(
    "edits",
    [
        pytest.param({STORAGE: {"ohm": {"include_qf": False}}}, id="ohm, exclude"),
        pytest.param(
            {STORAGE: "dyohm_building", INC_QF: "exclude"}, id="dyohm, exclude"
        ),
        pytest.param({STORAGE: "ehc", INC_QF: "include"}, id="ehc, not read"),
        pytest.param({STORAGE: "dyohm", INC_QF: "include"}, id="dyohm, not read"),
        pytest.param({STORAGE: "ohm", INC_QF: None}, id="ohm, null"),
        pytest.param({STORAGE: "ohm"}, id="ohm, left out"),
        # Written from the issue alone, by an agent that had not seen the code.
        pytest.param({STORAGE: "ohm", INC_QF: "exclude"}, id="flat ohm, exclude"),
        pytest.param({STORAGE: "dyohm_building"}, id="dyohm_building, left out"),
        pytest.param({STORAGE: "observed", INC_QF: "include"}, id="observed, not read"),
        pytest.param({STORAGE: "ehc", INC_QF: None}, id="ehc, null"),
    ],
)
def test_nothing_is_reported_otherwise(edits: dict[str, Any]) -> None:
    assert _report(edits)[0] == []


# The tests below come from the same agent.
def test_a_misspelt_value_is_not_read_as_include() -> None:
    _, report = _report({STORAGE: "dyohm_building", INC_QF: "includ"})

    codes = [i.code for i in report.issues if i.yaml_path == INC_QF]
    assert codes == ["scheme.unknown_name"]


def test_two_sites_give_one_warning() -> None:
    config = sample_with({STORAGE: {"ohm": {"include_qf": True}}})
    second = copy.deepcopy(config["sites"][0])
    second.update(name="second", gridiv=2)
    config["sites"].append(second)

    report = validate_config(
        config, mode="public", forcing="off", science_fixes="suggest"
    )

    assert [i.code for i in report.issues].count("scheme.coefficients_mismatch") == 1


def test_the_severity_is_the_same_in_dev_mode() -> None:
    found, _ = _report({STORAGE: "dyohm_building", INC_QF: "include"}, mode="dev")

    assert found == [("WARNING", "scheme.coefficients_mismatch")]


def test_only_dyohm_building_mentions_buildings() -> None:
    _, report = _report({STORAGE: "ohm", INC_QF: "include"})

    [issue] = [i for i in report.issues if i.code == "scheme.coefficients_mismatch"]
    assert "building" not in issue.message


def test_site_emissions_do_not_change_the_warning() -> None:
    config = sample_with({STORAGE: {"ohm": {"include_qf": True}}})
    del config["sites"][0]["properties"]["anthropogenic_emissions"]

    report = validate_config(
        config, mode="public", forcing="off", science_fixes="suggest"
    )

    found = [i for i in report.issues if i.code == "scheme.coefficients_mismatch"]
    assert [i.severity for i in found] == ["WARNING"]
