"""OHM may be driven by Q*+QF, with a warning about its coefficients."""

from __future__ import annotations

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


def _report(edits: dict[str, Any]) -> tuple[list[tuple[str, str]], Any]:
    """Return the severity and code of this rule's findings, and the report."""
    report = validate_config(
        sample_with(edits), mode="public", forcing="off", science_fixes="suggest"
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
    ],
)
def test_ohm_with_qf_is_a_warning_and_can_run(edits: dict[str, Any]) -> None:
    found, report = _report(edits)

    assert found == [("WARNING", "scheme.coefficients_mismatch")]
    assert not [i for i in report.issues if i.severity == "ERROR"]
    [issue] = [i for i in report.issues if i.code == "scheme.coefficients_mismatch"]
    assert "Q*+QF" in issue.message
    assert "include_qf: false" in f"{issue.message} {issue.suggested_value}"


def test_dyohm_building_with_qf_is_still_refused() -> None:
    found, report = _report({STORAGE: "dyohm_building", INC_QF: "include"})

    assert found == [("ERROR", "scheme.incompatible")]
    [issue] = [i for i in report.issues if i.yaml_path == INC_QF]
    assert "DyOHM for buildings does not use QF" in issue.message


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
    ],
)
def test_nothing_is_reported_otherwise(edits: dict[str, Any]) -> None:
    assert _report(edits)[0] == []
