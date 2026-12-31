"""A configuration in Python is judged by the rules once, while it stays the same."""

from __future__ import annotations

from typing import Any

from edited_sample import sample_for, sample_with
import numpy as np
import pytest

from supy.data_model.core.config import SUEWSConfig
from supy.data_model.validation import deciding_rules, engine
from supy.data_model.validation.deciding_rules import SETTING
from supy.data_model.validation.rule_binding import compile_rules
from supy.data_model.validation.rule_check import check_config

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

SITE = "sites[0].properties"
RULE_CHECK = "supy.data_model.validation.rule_check.check_config"
KEPT = "supy.data_model.validation.deciding_rules._REPORTS"


@pytest.fixture(autouse=True)
def _graph(monkeypatch):
    monkeypatch.setenv(SETTING, "graph")
    monkeypatch.setattr(KEPT, {})


@pytest.fixture
def judged(monkeypatch) -> list[Any]:
    """Return the list of what is judged by the rules, in the order of the calls."""
    calls: list[Any] = []

    def counted(subject, *args, **options):
        calls.append(subject)
        return check_config(subject, *args, **options)

    monkeypatch.setattr(RULE_CHECK, counted)
    return calls


def _none(model: Any) -> None:
    """Say that *model* cannot be spelled, so that each step judges it anew."""


def _refusal(document: dict[str, Any]) -> str:
    try:
        SUEWSConfig(**document)
    except ValueError as refusal:
        return str(refusal)
    return "loaded"


def _verdict(config: SUEWSConfig, setting: str, monkeypatch) -> tuple[str, set[str]]:
    monkeypatch.setenv(SETTING, setting)
    report = engine.ValidationEngine().validate(config)
    stops = {f["yaml_path"] for f in report.findings if f["severity"] == "ERROR"}
    return report.verdict, stops


def test_loading_and_the_check_before_a_run_judge_a_configuration_once(judged):
    config = SUEWSConfig(**sample_with({}))
    config.validate_for_engine()
    assert judged == [config]
    # The report judges the file that the configuration would make as well.
    engine.ValidationEngine().validate(config)
    assert [isinstance(subject, SUEWSConfig) for subject in judged] == [True, False]


def test_a_configuration_changed_after_loading_is_judged_again(judged):
    config = SUEWSConfig(**sample_with({}))
    judged.clear()
    for height in (60.0, 61.0):
        config.sites[0].properties.z = height
        config.validate_for_engine()
    assert judged == [config, config]
    config.sites[0].properties.land_cover.paved.sfr = 0.9
    with pytest.raises(ValueError, match="Surface fractions"):
        config.validate_for_engine()


def test_what_cannot_be_spelled_is_judged_each_time(judged):
    config = SUEWSConfig(**sample_with({}))
    judged.clear()
    config.sites[0].properties.__dict__["z"] = np.float64(60)
    for _ in range(2):
        deciding_rules._report_on(config)
    assert judged == [config, config]


def test_what_is_changed_while_it_is_judged_is_not_kept(monkeypatch):
    config = SUEWSConfig(**sample_with({}))

    def changed_meanwhile(subject):
        subject.sites[0].properties.z = 60.0
        return check_config(subject)

    monkeypatch.setattr(RULE_CHECK, changed_meanwhile)
    monkeypatch.setattr(KEPT, {})
    deciding_rules._report_on(config)
    assert not deciding_rules._REPORTS


def test_only_the_last_few_are_kept(judged):
    config = SUEWSConfig(**sample_with({}))
    for height in range(60, 60 + 2 * deciding_rules._REPORTS_KEPT):
        config.sites[0].properties.z = float(height)
        deciding_rules._report_on(config)
    assert len(deciding_rules._REPORTS) == deciding_rules._REPORTS_KEPT


@pytest.mark.parametrize(
    "bound", compile_rules()[::8], ids=lambda bound: bound.rule.name
)
def test_loading_says_the_same_as_when_each_step_judges_anew(bound, monkeypatch):
    document = sample_for(bound.rule.fails[0])
    once = _refusal(document)
    monkeypatch.setattr("supy.data_model.validation.deciding_rules.spelling", _none)
    assert _refusal(document) == once


@pytest.mark.parametrize(
    ("holder", "name", "value"),
    [
        ("properties.anthropogenic_emissions.co2", "profile_human_activity_24hr", True),
        ("initial_states", "evetr", {}),
        ("properties.land_cover.paved", "soil_store_capacity", np.float64(-2)),
        ("properties.land_cover.paved", "sfr", 0.9),
    ],
)
def test_a_value_set_after_loading_stops_in_both_settings(
    holder, name, value, monkeypatch
):
    verdicts = []
    for setting in ("functions", "graph"):
        monkeypatch.setenv(SETTING, setting)
        config = SUEWSConfig(
            **sample_with({
                "model.physics.emissions": {
                    "heat": "J11",
                    "co2": {"anthropogenic": "detailed", "biogenic": "rectangular"},
                }
            })
        )
        block = config.sites[0]
        for step in holder.split("."):
            block = getattr(block, step)
        if name.startswith("profile"):
            getattr(block, name).working_day["2"] = value
        else:
            setattr(block, name, value)
        verdicts.append(_verdict(config, setting, monkeypatch))
    assert verdicts[0][0] == "cannot_run"
    assert verdicts[1][0] == "cannot_run"
