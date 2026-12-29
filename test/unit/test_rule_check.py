"""The first group checked by the rules of the data model: roughness and height.

The expected outcomes were written down before the check was built.
"""

from copy import deepcopy
from pathlib import Path

import pytest
import yaml

from supy.data_model.core.rule import Comparison, Rule
from supy.data_model.core.site import SiteProperties
from supy.data_model.validation import rule_check
from supy.data_model.validation.rule_check import check_config, compile_rules, main

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

_SAMPLE = (
    Path(__file__).parents[2] / "src/supy/sample_data/sample_config.yml"
).read_text(encoding="utf-8")
_SITE = "sites[0].properties"
_ORDER = "z0m_in < zdm_in"
_ABOVE = "z > forcing_height_limit"


def _config(*left_out, physics=None, **given):
    """Return the sample with values of the site and options changed."""
    document = yaml.safe_load(_SAMPLE)
    properties = document["sites"][0]["properties"]
    for name in left_out:
        del properties[name]
    properties |= {name: {"value": value} for name, value in given.items()}
    document["model"]["physics"] |= physics or {}
    return document


def _found(report):
    """Return the rules, or else the places, of the findings by what they give."""
    found = {}
    for finding in report.findings:
        found.setdefault(finding.gives, set()).add(finding.rule or finding.paths[0])
    return found


def test_sample_has_no_finding():
    document = _config()
    before = deepcopy(document)
    report = check_config(document)
    assert (report.outcome, report.findings, report.not_checked) == (
        "no problem found",
        (),
        (),
    )
    assert document == before


def test_unusual_but_computable_value_is_a_doubt():
    report = check_config(_config(z0m_in=9, zdm_in=8))
    assert report.outcome == "runs with doubts"
    assert _found(report) == {"doubt": {_ORDER}}
    assert "z0m_in (9 m)" in str(report)
    assert "zdm_in (8 m)" in str(report)


def test_a_failed_rule_holds_back_no_other():
    report = check_config(_config(z=24, z0m_in=15))
    assert report.outcome == "cannot run"
    assert _found(report) == {
        "cannot run": {_ABOVE},
        "doubt": {_ORDER, "z >= usual_height.above_mean.lowest"},
    }
    assert not report.not_checked
    assert "above 29.22 m" in str(report)


def test_value_left_out_is_named_with_the_reason():
    report = check_config(_config("z0m_in"))
    assert report.outcome == "cannot run"
    assert _found(report) == {"cannot run": {f"{_SITE}.z0m_in"}}
    assert "because roughness_length_momentum is fixed" in report.findings[0].message
    assert {n.rule: n.needs for n in report.not_checked} == {
        _ORDER: (f"{_SITE}.z0m_in",),
        _ABOVE: (f"{_SITE}.z0m_in",),
    }


def test_unusable_value_gives_one_finding():
    report = check_config(_config(zdm_in="abc"))
    assert _found(report) == {"cannot run": {f"{_SITE}.zdm_in"}}
    assert {n.rule for n in report.not_checked} == {_ORDER, _ABOVE}


def test_unusable_value_does_not_hide_other_faults():
    report = check_config(_config(zdm_in="abc", z=21))
    assert _found(report) == {
        "cannot run": {f"{_SITE}.zdm_in", "z > canopy_height"},
        "doubt": {"z >= usual_height.above_mean.lowest"},
    }


@pytest.mark.parametrize("sublayer", ["most", "HF08", "variable"])
@pytest.mark.parametrize("method", ["variable", "macdonald", "lambdap_dependent"])
def test_values_that_are_not_used_are_not_judged(method, sublayer):
    physics = {"roughness_length_momentum": method, "roughness_sublayer": sublayer}
    for document in (
        _config(z0m_in=9, zdm_in=8, physics=physics),
        _config("z0m_in", "zdm_in", physics=physics),
    ):
        report = check_config(document)
        assert report.outcome == "no problem found", str(report)


@pytest.mark.parametrize("written", ["fixd", None])
def test_choice_that_is_missing_or_unknown_lists_the_choices(written):
    document = _config()
    del document["model"]["physics"]["roughness_length_momentum"]
    if written:
        document["model"]["physics"]["roughness_length_momentum"] = written
    report = check_config(document)
    assert report.outcome == "cannot run"
    assert len(report.findings) == 1
    assert "macdonald" in report.findings[0].message
    assert {_ORDER, _ABOVE} <= {n.rule for n in report.not_checked}


@pytest.mark.parametrize("sites", [[], None])
def test_no_site_is_not_reported_as_in_order(sites):
    assert check_config(_config() | {"sites": sites}).outcome == "cannot run"


def test_what_holds_a_rule_back_is_always_a_finding():
    document = _config()
    del document["sites"][0]["properties"]["land_cover"]
    report = check_config(document)
    named = {path for finding in report.findings for path in finding.paths}
    assert report.not_checked
    assert {path for n in report.not_checked for path in n.needs} <= named


def test_every_site_is_checked():
    document = _config()
    document["sites"].append(deepcopy(document["sites"][0]))
    document["sites"][1]["properties"]["z0m_in"] = {"value": 20}
    report = check_config(document)
    assert [f.paths[0] for f in report.findings] == ["sites[1].properties.z0m_in"]


def test_file_gives_the_report_and_an_exit_status(tmp_path, capsys):
    path = tmp_path / "site.yml"
    for document, status in ((_config(z0m_in=9, zdm_in=8), 0), (_config("z"), 1)):
        path.write_text(yaml.safe_dump(document), encoding="utf-8")
        assert main([str(path)]) == status
    shown = capsys.readouterr().out
    assert shown.isascii()
    assert "z is missing" in shown


@pytest.mark.parametrize(
    "condition",
    [
        "a",
        "a == b",
        "a < b < c",
        "a <",
        "1 < 2",
        "f(a) < b",
        "a / b < 1",
        "a[0] < 1",
        "-a < b",
        "a < 'x'",
        "a < True",
    ],
)
def test_condition_is_one_comparison(condition):
    with pytest.raises(ValueError):
        Comparison.read(condition)


@pytest.mark.parametrize(
    "changed",
    [{"message": " "}, {"source": ""}, {"gives": "error"}, {"message": "{b} m"}],
)
def test_rule_has_to_say_something_and_rest_on_something(changed):
    stated = {"message": "No.", "gives": "doubt", "source": "a paper"} | changed
    with pytest.raises(ValueError):
        Rule("a < 1", **stated)


def test_sum_and_product_are_worked_out():
    condition = Comparison.read("z > zdm + 2 * z0m")
    assert condition.names == ("z", "zdm", "z0m")
    assert condition.holds({"z": 5.1, "zdm": 1, "z0m": 2})
    assert not condition.holds({"z": 5.0, "zdm": 1, "z0m": 2})


def test_rounding_keeps_the_order_of_the_numbers():
    rule = Rule("a > b", message="{a} and {b}", gives="doubt", source="none")
    assert rule.tell({"a": 29.2, "b": 29.21500750}) == "29.2 and 29.22"
    assert rule.tell({"a": 29.2141, "b": 29.21420075}) == "29.2141 and 29.2142"
    assert rule.tell({"a": 12345.5, "b": 1 / 3}) == "12345.5 and 0.3333"


@pytest.mark.parametrize("condition", ["z > nothing", "z > land_cover.bldgs"])
def test_rule_on_an_unknown_value_is_refused(monkeypatch, condition):
    rule = Rule(condition, message="No.", gives="doubt", source="none")
    monkeypatch.setattr(SiteProperties, "rules", (rule,))
    with pytest.raises(rule_check.ReadConditionError, match="there is no value"):
        compile_rules.__wrapped__()
