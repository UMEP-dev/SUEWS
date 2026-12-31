"""With SUEWS_VALIDATOR=graph, ``suews validate`` judges a document once, by the rules."""

from __future__ import annotations

from typing import Any

from edited_sample import sample_with
import pytest
from test_validator_rule_catalogue import RULE_CASES

from supy.data_model.core.config import SUEWSConfig
from supy.data_model.validation import engine
from supy.data_model.validation.catalogue.rules_core import (
    RulesRegistry,
    ValidationContext,
)
from supy.data_model.validation.deciding_rules import (
    REPLACED,
    SETTING,
    judged_once,
    judging_once,
)
from supy.data_model.validation.rule_check import check_config

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

SITE = "sites[0].properties"
COVER = f"{SITE}.land_cover"
DRIFT = {f"{COVER}.paved.sfr": 0.43005}


@pytest.fixture(autouse=True)
def _graph(monkeypatch):
    monkeypatch.setenv(SETTING, "graph")


@pytest.fixture
def judged(monkeypatch) -> list[Any]:
    """Return the list of what is judged by the rules, in the order of the calls."""
    calls: list[Any] = []

    def counted(subject, *args, **options):
        calls.append(subject)
        return check_config(subject, *args, **options)

    monkeypatch.setattr("supy.data_model.validation.rule_check.check_config", counted)
    return calls


def _errors(report: Any) -> list[str]:
    return [f["yaml_path"] for f in report.findings if f["severity"] == "ERROR"]


@pytest.mark.parametrize(
    "edits",
    [
        {},
        {f"{SITE}.z": 5.0},
        {f"{COVER}.paved.alb": None},
        {f"{COVER}.paved": None},
        DRIFT,
    ],
    ids=["sample", "wrong", "missing", "does-not-load", "suggestion"],
)
def test_a_document_is_judged_once(edits, judged):
    engine.validate(sample_with(edits))
    assert len(judged) == 1


@pytest.mark.parametrize(
    "options",
    [{"science_fixes": "apply"}, {"accept": (f"{COVER}.paved.sfr",)}],
    ids=["apply", "accept"],
)
def test_a_document_is_judged_once_more_after_corrections(options, judged):
    # What is to be accepted is first looked up in a check of its own.
    report = engine.validate_config(sample_with(DRIFT), **options)
    assert report.is_config_runnable
    assert len(judged) == (3 if "accept" in options else 2)


def test_a_model_is_judged_as_before():
    config = SUEWSConfig(**sample_with({}))
    config.sites[0].properties.land_cover.paved.__dict__["alb"] = None
    with judging_once(config):
        assert not judged_once()
    with judging_once(sample_with({})):
        assert judged_once()
    assert not judged_once()
    assert f"{COVER}.paved.alb" in _errors(engine.validate(config))


def test_only_a_document_judged_by_the_rules_is_judged_once(monkeypatch):
    monkeypatch.setenv(SETTING, "functions")
    with judging_once(sample_with({})):
        assert not judged_once()


# --- the functions that the rules replace ----------------------------------------


def _fail(monkeypatch, rule_id: str) -> None:
    def fail(_context):
        raise RuntimeError("was run")

    monkeypatch.setitem(RulesRegistry.rules, rule_id, fail)


def _was_run(document: dict[str, Any]) -> bool:
    return "was run" in str(engine.validate(document).findings)


def test_a_replaced_function_is_not_run(monkeypatch):
    _fail(monkeypatch, "roughness_length_order")
    assert "roughness_length_order" in REPLACED
    assert not _was_run(sample_with({}))


def test_another_function_is_run(monkeypatch):
    # As one that is new, and that no rule stands for yet.
    _fail(monkeypatch, "roughness_length_order")
    left = REPLACED - {"roughness_length_order"}
    monkeypatch.setattr("supy.data_model.validation.deciding_rules.REPLACED", left)
    assert _was_run(sample_with({}))


def test_a_replaced_function_is_run_where_its_rule_waits_for_a_value(monkeypatch):
    _fail(monkeypatch, "roughness_length_order")
    assert _was_run(sample_with({f"{SITE}.z0m_in": None}))


def test_a_function_asked_for_by_name_is_run(monkeypatch):
    _fail(monkeypatch, "roughness_length_order")
    document = sample_with({})
    with judging_once(document):
        registry = RulesRegistry(rule_ids={"roughness_length_order"})
        results, _ = registry.run_validation_with_records(ValidationContext(document))
    assert "was run" in str(results)


@pytest.mark.parametrize("rule_id", sorted(REPLACED))
def test_a_replaced_function_loses_no_verdict(rule_id):
    # The function has to be one that looks at the configuration alone.
    assert RulesRegistry.get_metadata(rule_id).level == "config_runnable"
    document = sample_with({})
    for change in getattr(RULE_CASES[rule_id].reports, "changes", ()):
        change(document)

    def stops() -> bool:
        context = ValidationContext(document)
        found, _ = RulesRegistry().run_validation_with_records(context)
        return any(result.status == "ERROR" for result in found)

    with_functions = stops()
    with judging_once(document):
        assert judged_once()
        assert stops() == with_functions


# --- a block that the file does not have -----------------------------------------


@pytest.mark.parametrize("written", [{}, ...])
def test_a_missing_block_is_told_once_with_what_the_run_needs_from_it(written):
    report = engine.validate(sample_with({f"{COVER}.grass.ohm_coef": written}))
    (error,) = (f for f in report.findings if f["severity"] == "ERROR")
    assert error["yaml_path"] == f"{COVER}.grass.ohm_coef"
    assert error["message"] == (
        "grass.ohm_coef is missing. The run needs winter_wet.a1, winter_wet.a2, "
        "winter_wet.a3, winter_dry.a1, winter_dry.a2 and 7 more from it."
    )


def test_a_single_missing_value_is_told_at_its_place():
    place = f"{COVER}.grass.ohm_coef.summer_dry.a2"
    assert _errors(engine.validate(sample_with({place: None}))) == [place]
