"""The setting that lets the rules kept as data decide (gh#3563)."""

from __future__ import annotations

from collections.abc import Mapping
import copy
import os
import subprocess
import sys
from typing import Any

from click.testing import CliRunner
from edited_sample import sample_with
import pytest
import yaml

from supy.cmd.validate_config import cli
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.validation import engine
from supy.data_model.validation.catalogue.rules_core import (
    ValidationContext,
    ValidationResult,
)
from supy.data_model.validation.deciding_rules import (
    SETTING,
    STANDS_BESIDE,
    DecidingRules,
    rules_decide,
)
from supy.data_model.validation.readiness import validate_simulation_config_catalogue
from supy.data_model.validation.rule_check import Finding, NotChecked, Report

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

SITE = "sites[0].properties"
COVER = f"{SITE}.land_cover"

#: A roughness length above the displacement height: an error, or only a doubt.
SWAP = {f"{SITE}.z0m_in": 5.0, f"{SITE}.zdm_in": 4.0}

#: No thickness left for the second layer, with methods that use the layers.
LAYERS = {
    "model.physics.net_radiation": {"spartacus": {"ldown": "air"}},
    "model.physics.storage_heat": "ehc",
    f"{SITE}.z": 60,
    f"{SITE}.vertical_layers.height": [0, 11, 5, 21],
}

OVERFULL = {f"{COVER}.paved.sfr": 0.9}


@pytest.fixture
def graph(monkeypatch):
    monkeypatch.setenv(SETTING, "graph")


def _said(edits: Mapping[str, Any], rule: str) -> list[tuple[str, str]]:
    return _said_on(sample_with(edits), rule)


def _said_on(document: dict[str, Any], rule: str) -> list[tuple[str, str]]:
    findings = engine.validate(document).findings
    return [(f["severity"], f["message"]) for f in findings if f["rule_id"] == rule]


# --- the setting -------------------------------------------------------------


@pytest.mark.parametrize(
    ("value", "decide"),
    [
        (None, False),
        ("", False),
        ("functions", False),
        ("graph", True),
        ("Graph", True),
    ],
)
def test_the_functions_decide_unless_the_setting_says_graph(value, decide, monkeypatch):
    if value is None:
        monkeypatch.delenv(SETTING, raising=False)
    else:
        monkeypatch.setenv(SETTING, value)
    assert rules_decide() is decide


def test_another_value_is_refused(monkeypatch, tmp_path):
    monkeypatch.setenv(SETTING, "grpah")
    with pytest.raises(ValueError, match="SUEWS_VALIDATOR is 'grpah'"):
        engine.validate(sample_with({}))
    path = _written(tmp_path, {})
    result = CliRunner().invoke(cli, ["--dry-run", path])
    assert result.exit_code == 2
    assert "SUEWS_VALIDATOR is 'grpah'" in result.output


def test_the_rules_are_loaded_only_with_the_setting(tmp_path):
    code = (
        "import sys\n"
        "from supy.data_model.core.config import SUEWSConfig\n"
        "SUEWSConfig.from_yaml(sys.argv[1])\n"
        "print('supy.data_model.validation.rule_check' in sys.modules)\n"
    )
    command = [sys.executable, "-c", code, _written(tmp_path, {})]
    for value, loaded in (("functions", "False"), ("graph", "True")):
        env = {**os.environ, SETTING: value}
        done = subprocess.run(
            command, capture_output=True, text=True, check=True, env=env
        )
        assert done.stdout.splitlines()[-1] == loaded


def _written(folder: Any, edits: Mapping[str, Any]) -> str:
    path = folder / "config.yml"
    path.write_text(yaml.safe_dump(sample_with(edits)), encoding="utf-8")
    return str(path)


# --- what counts -------------------------------------------------------------


@pytest.mark.usefixtures("graph")
def test_the_sample_gives_what_it_gives_without_the_setting(monkeypatch):
    with_rules = engine.validate(sample_with({})).findings
    monkeypatch.delenv(SETTING)
    assert with_rules == engine.validate(sample_with({})).findings


@pytest.mark.usefixtures("graph")
def test_a_rule_replaces_what_the_function_says():
    (found,) = _said(LAYERS, "spartacus_geometry")
    assert found[0] == "ERROR"
    assert found[1].startswith("Layer 1, counted from 0 at the ground, has no")


def test_a_rule_can_be_milder_than_the_function(monkeypatch):
    rule = "roughness_length_order"
    assert [severity for severity, _ in _said(SWAP, rule)] == ["ERROR"]
    monkeypatch.setenv(SETTING, "graph")
    assert [severity for severity, _ in _said(SWAP, rule)] == ["WARNING"]


def test_a_rule_can_be_stricter_than_the_function(monkeypatch):
    # Above the roughness, but too close to it for a possible friction velocity.
    low = {f"{SITE}.z": 20.0, "model.physics.roughness_sublayer": "most"}
    rule = "forcing_height_above_roughness"
    assert _said(low, rule) == []
    monkeypatch.setenv(SETTING, "graph")
    assert [severity for severity, _ in _said(low, rule)] == ["ERROR"]


def test_what_no_rule_stands_beside_stays(monkeypatch):
    # The same function says both; a rule stands beside the sum alone.
    before = _said(OVERFULL, "land_cover")
    monkeypatch.setenv(SETTING, "graph")
    after = _said(OVERFULL, "land_cover")
    (old,), (new,) = ([x for x in said if x[0] == "ERROR"] for said in (before, after))
    assert old[1].startswith("Surface fractions sum to")
    assert new[1].startswith("The land cover fractions add up")
    others = [x for x in before if x != old]
    assert others
    assert others == [x for x in after if x != new]


@pytest.mark.usefixtures("graph")
def test_the_message_names_the_site_where_there_are_several():
    document = sample_with(OVERFULL)
    other = copy.deepcopy(sample_with({})["sites"][0])
    document["sites"].append({**other, "name": "Second", "gridiv": 2})
    said = [
        m for severity, m in _said_on(document, "land_cover") if severity == "ERROR"
    ]
    assert len(said) == 1
    assert said[0].startswith("Site 'KCL': The land cover fractions add up")


@pytest.mark.parametrize(
    ("edits", "loads", "loads_with_rules"),
    [(SWAP, False, True), (LAYERS, False, False)],
    ids=["milder", "both-stop"],
)
def test_loading_follows_the_setting(edits, loads, loads_with_rules, monkeypatch):
    for value, expected in (("functions", loads), ("graph", loads_with_rules)):
        monkeypatch.setenv(SETTING, value)
        try:
            SUEWSConfig(**sample_with(edits))
        except ValueError:
            assert not expected
        else:
            assert expected


def test_the_check_before_a_run_follows_the_setting(monkeypatch):
    monkeypatch.setenv(SETTING, "graph")
    config = SUEWSConfig(**sample_with(SWAP))
    validate_simulation_config_catalogue(config)
    monkeypatch.setenv(SETTING, "functions")
    with pytest.raises(ValueError, match="z0m_in"):
        validate_simulation_config_catalogue(config)
    monkeypatch.setenv(SETTING, "graph")
    validate_simulation_config_catalogue(config)


# --- a rule that could not be judged -------------------------------------------

_WORDS = "Surface fractions sum to 1.4, should equal 1.0"


def _decided(report: Report, site: int | None = 0) -> list[str]:
    context = ValidationContext(sample_with({}))
    rules = DecidingRules(context)
    rules.__dict__["_report"] = report
    old = ValidationResult(
        "ERROR",
        "LAND_COVER",
        "land_cover",
        site,
        message=_WORDS,
        code="land_cover.fraction_sum",
    )
    other = ValidationResult(
        "ERROR",
        "LAND_COVER",
        "land_cover",
        site,
        message="Other",
        code="value.out_of_range",
    )
    return [result.message for result in rules.decide("land_cover", [old, other])]


HELD = NotChecked("land_cover_sum", (f"{COVER}.paved.sfr",))
HELD_BY_METHOD = NotChecked("land_cover_sum", ("model.physics.net_radiation",))
FOUND = Finding("cannot run", (f"{COVER}.paved.sfr",), "New words", "land_cover_sum")


@pytest.mark.parametrize(
    ("report", "site", "expected"),
    [
        (Report((), (), ()), 0, ["Other"]),
        (Report((FOUND,), (), ()), 0, ["New words", "Other"]),
        (Report((), (HELD,), ()), 0, [_WORDS, "Other"]),
        (Report((), (HELD,), ()), 1, ["Other"]),
        (Report((), (HELD,), ()), None, [_WORDS, "Other"]),
        (Report((), (HELD_BY_METHOD,), ()), 0, [_WORDS, "Other"]),
    ],
    ids=["met", "failed", "held", "held-elsewhere", "no-site", "held-by-a-method"],
)
def test_the_function_speaks_where_no_rule_could_decide(report, site, expected):
    assert _decided(report, site) == expected


@pytest.mark.usefixtures("graph")
def test_a_failure_of_the_rule_check_is_an_error(monkeypatch):
    def fail(document):
        raise RuntimeError("broken")

    monkeypatch.setattr("supy.data_model.validation.rule_check.check_config", fail)
    report = engine.validate(sample_with({}))
    failed = {f["rule_id"] for f in report.findings if "broken" in f["message"]}
    assert failed == {beside.rule for beside in STANDS_BESIDE.values()}


# --- the command -----------------------------------------------------------------


@pytest.mark.usefixtures("graph")
def test_the_command_says_that_the_rules_decide(tmp_path):
    path = _written(tmp_path, SWAP)
    result = CliRunner().invoke(cli, ["--dry-run", "--format", "json", path])
    assert "SUEWS_VALIDATOR=graph" in result.stderr
    assert "SUEWS_VALIDATOR=graph" not in result.stdout
    assert result.exit_code == 0


@pytest.mark.usefixtures("graph")
def test_the_comparison_is_with_the_checks_that_decide_by_default(tmp_path):
    arguments = ["--dry-run", "--list-rule-check-differences", _written(tmp_path, {})]
    result = CliRunner().invoke(cli, arguments)
    assert result.exit_code == 2
    assert "cannot be used with SUEWS_VALIDATOR=graph" in " ".join(
        result.output.split()
    )
