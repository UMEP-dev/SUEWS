"""A finding's ``code`` names its problem, separately from its ``rule_id`` (gh#2870).

Each test edits the shipped sample configuration in memory and checks the
codes the validator's public entry points report: one rule that finds two
kinds of problem gives two codes, and one problem found through two routes
(a catalogue rule and a model validator) gives one code.
"""

from __future__ import annotations

import copy
from importlib import resources

from pydantic import ValidationError
import pytest
import yaml

from supy.data_model.core import SUEWSConfig
from supy.data_model.core.field_errors import StructuredRuleError
from supy.data_model.validation import validate_config
from supy.data_model.validation.problem_codes import PROBLEM_CODE_RE

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

_LAND_COVER = ("sites", 0, "properties", "land_cover")
_OHM_THRESHOLD = "sites[0].properties.land_cover.paved.ohm_threshold_summer_winter"


def _sample() -> dict:
    sample = resources.files("supy") / "sample_data" / "sample_config.yml"
    return yaml.safe_load(sample.read_text(encoding="utf-8"))


def _land_cover(doc: dict) -> dict:
    node = doc
    for key in _LAND_COVER:
        node = node[key]
    return node


def _model_validator_findings(doc: dict) -> list:
    """Findings the model validators raise when the loader builds *doc*."""
    with pytest.raises(ValueError) as raised:
        SUEWSConfig.from_dict(copy.deepcopy(doc))
    findings = []
    exc: BaseException | None = raised.value
    while exc is not None:
        if isinstance(exc, ValidationError):
            for err in exc.errors():
                cause = (err.get("ctx") or {}).get("error")
                if isinstance(cause, StructuredRuleError):
                    findings.extend(cause.findings)
        exc = exc.__cause__ or exc.__context__
    return findings


def test_land_cover_rule_gives_each_kind_of_problem_its_own_code() -> None:
    """A fraction-sum error and an inactive surface from one rule differ in code."""
    doc = _sample()
    paved = _land_cover(doc)["paved"]["sfr"]
    paved["value"] = round(paved["value"] - 0.03, 2)  # fractions now sum to 0.97

    report = validate_config(doc, forcing="off")
    codes = {
        issue.code: issue for issue in report.issues if issue.rule_id == "land_cover"
    }

    assert "land_cover.fraction_sum" in codes, sorted(codes)
    assert codes["land_cover.fraction_sum"].severity == "ERROR"
    assert "land_cover.surface_inactive" in codes, sorted(codes)
    assert codes["land_cover.surface_inactive"].severity == "WARNING"


def test_same_problem_has_one_code_on_catalogue_and_model_validator_routes() -> None:
    """A null field the active storage scheme reads has one code on both routes."""
    doc = _sample()
    _land_cover(doc)["paved"]["ohm_threshold_summer_winter"] = None

    model_codes = {
        finding.code
        for finding in _model_validator_findings(doc)
        if finding.path == _OHM_THRESHOLD
    }
    report = validate_config(copy.deepcopy(doc), forcing="off")
    catalogue = [
        issue
        for issue in report.issues
        if issue.phase == "B" and issue.yaml_path == _OHM_THRESHOLD
    ]
    model_check = [
        issue
        for issue in report.issues
        if issue.phase == "C" and issue.yaml_path == _OHM_THRESHOLD
    ]

    assert model_codes == {"field.needed_by_scheme"}
    assert catalogue, report.issues
    assert model_check, report.issues
    assert {issue.code for issue in catalogue} == {"field.needed_by_scheme"}
    assert {issue.code for issue in model_check} == {"field.needed_by_scheme"}
    # Different rules found it; the route and the rule do not change the code.
    assert {issue.rule_id for issue in catalogue} != {
        issue.rule_id for issue in model_check
    }


def test_code_is_a_lowercase_problem_name_distinct_from_rule_id() -> None:
    """Every finding on an invalid sample has a ``domain.problem`` code, not its rule."""
    doc = _sample()
    paved = _land_cover(doc)["paved"]["sfr"]
    paved["value"] = round(paved["value"] - 0.03, 2)

    report = validate_config(doc, forcing="off")
    issues = [issue for issue in report.issues if issue.rule_id]

    assert issues
    malformed = [
        issue.code for issue in issues if not PROBLEM_CODE_RE.fullmatch(issue.code)
    ]
    assert not malformed, malformed
    fraction_sum = next(
        issue for issue in issues if issue.code == "land_cover.fraction_sum"
    )
    assert fraction_sum.code != fraction_sum.rule_id
    assert fraction_sum.to_finding_dict()["code"] == "land_cover.fraction_sum"
    assert fraction_sum.to_finding_dict()["rule_id"] == "land_cover"
