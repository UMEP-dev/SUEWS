"""With SUEWS_VALIDATOR=graph, ``suews validate`` judges a document once, by the rules."""

from __future__ import annotations

from decimal import Decimal
from typing import Any

from edited_sample import sample_with
import numpy as np
import pytest
from test_rules_on_land_and_vegetation import _saved_with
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
    judging_what_was_given,
)
from supy.data_model.validation.rule_check import check_config

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

SITE = "sites[0].properties"
COVER = f"{SITE}.land_cover"
HEAT = f"{SITE}.anthropogenic_emissions.heat"
DRIFT = {f"{COVER}.paved.sfr": 0.43005}


@pytest.fixture(autouse=True)
def _graph(monkeypatch):
    monkeypatch.setenv(SETTING, "graph")
    monkeypatch.setattr("supy.data_model.validation.deciding_rules._REPORTS", {})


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
    report = engine.validate_config(sample_with(DRIFT), **options)
    assert report.is_config_runnable
    assert len(judged) == 2


def test_a_model_is_judged_for_itself():
    config = SUEWSConfig(**sample_with({}))
    config.sites[0].properties.land_cover.paved.__dict__["alb"] = None
    with judging_once(config, continued=False):
        assert judged_once()
        with judging_what_was_given():
            assert not judged_once()
    with judging_once(sample_with({}), continued=False):
        assert judged_once()
    assert not judged_once()
    assert f"{COVER}.paved.alb" in _errors(engine.validate(config))


def test_only_a_document_judged_by_the_rules_is_judged_once(monkeypatch):
    monkeypatch.setenv(SETTING, "functions")
    with judging_once(sample_with({}), continued=False):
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
    with judging_once(document, continued=False):
        registry = RulesRegistry(rule_ids={"roughness_length_order"})
        results, _ = registry.run_validation_with_records(ValidationContext(document))
    assert "was run" in str(results)


def _asked(document: dict[str, Any], monkeypatch) -> set[str]:
    """Return the functions that are run in a check of *document*."""
    asked: set[str] = set()

    def noted(rule_id, function):
        def run(context):
            asked.add(rule_id)
            return function(context)

        return run

    with monkeypatch.context() as patched:
        rules = {name: noted(name, f) for name, f in RulesRegistry.rules.items()}
        patched.setattr(RulesRegistry, "rules", rules)
        engine.validate(document)
    return asked


def test_every_other_function_is_still_asked(monkeypatch):
    document = sample_with({"model.physics.snow": "enabled"})
    asked = _asked(document, monkeypatch)
    monkeypatch.setenv(SETTING, "functions")
    before = _asked(document, monkeypatch)
    assert "drainage_blocks_present" in before  # It is asked of the model alone.
    # One that is replaced can still be asked by another.
    assert before - asked <= REPLACED


def test_no_replaced_function_is_asked_beside_the_errors(monkeypatch):
    # Where a file has errors, those on what a run needs are asked in their own round.
    in_own_round = {"active_scheme_nulls", "drainage_blocks_present"}
    document = sample_with({f"{COVER}.paved.sfr": 0.9})
    assert not _asked(document, monkeypatch) & in_own_round
    monkeypatch.setenv(SETTING, "functions")
    assert _asked(document, monkeypatch) >= in_own_round


def test_a_flag_that_its_field_refuses_too_is_told_of_once():
    day = f"{SITE}.irrigation.daywat"
    document = sample_with({f"{day}.monday": 0.5, f"{day}.friday": 2})
    assert sorted(_errors(engine.validate(document))) == [
        f"{day}.friday",
        f"{day}.monday",
    ]
    # Here the field refuses the form, which no rule speaks of.
    document = sample_with({f"{day}.monday": {"value": 0.5}})
    codes = {f["code"] for f in engine.validate(document).findings}
    assert codes >= {"value.not_allowed", "value.wrong_type"}


@pytest.mark.parametrize("rule_id", sorted(REPLACED))
def test_a_replaced_function_loses_no_fault(rule_id, monkeypatch):
    case = RULE_CASES[rule_id]
    document = sample_with({})
    for change in case.reports.changes:
        change(document)
    report = engine.validate(document)
    for module in ("deciding_rules", "model_judge", "catalogue.rules_core"):
        name = f"supy.data_model.validation.{module}.REPLACED"
        monkeypatch.setattr(name, frozenset())
    before = engine.validate(document)
    assert report.verdict == before.verdict
    assert bool(_errors(report)) == bool(_errors(before))
    if rule_id == "roughness_length_order":
        # The rule is milder on purpose: the model runs with such lengths.
        assert not _errors(report)
    elif case.severity == "ERROR":
        assert _errors(report)
    else:
        told = {(f["rule_id"], f["severity"]) for f in report.findings}
        assert (rule_id, case.severity) in told


@pytest.mark.parametrize(
    "edits",
    [
        {f"{COVER}.paved.storage_drain_params": {}},
        {f"{COVER}.water.waterdist": {"to_grass": 0.1}},
        {f"{SITE}.irrigation.wuprofa_24hr.holiday.24": ...},
        {f"{HEAT}.popprof_24hr.working_day": {}},
        {f"{SITE}.spartacus.veg_contact_fraction_const": float("nan")},
        {f"{SITE}.spartacus.veg_contact_fraction_const": Decimal("1e400")},
        {f"{SITE}.spartacus.veg_contact_fraction_const": {"value": np.array(np.nan)}},
        {f"{SITE}.spartacus.veg_contact_fraction_const": "1_0e400"},
        {f"{SITE}.spartacus.veg_contact_fraction_const": b"nan"},
        {f"{HEAT}.qf_a": {"value": None}},
        {
            "model.physics.emissions.heat": "J11",
            f"{HEAT}.ahprof_24hr.holiday.3": float("nan"),
        },
    ],
    ids=[
        "drainage",
        "water",
        "unread-profile",
        "empty-day",
        "unread-nan",
        "unread-decimal",
        "unread-array",
        "unread-text",
        "unread-bytes",
        "null-block",
        "nan",
    ],
)
def test_what_a_function_sees_better_still_stops(edits):
    document = sample_with(edits)
    assert _errors(engine.validate(document))


def test_a_null_block_that_the_run_does_not_need_is_no_fault():
    assert not _errors(
        engine.validate(sample_with({f"{HEAT}.ah_min": {"value": None}}))
    )


@pytest.mark.parametrize("continued", [False, True])
def test_a_wrong_start_is_told_of_beside_a_saved_state_too(continued):
    # The rules then judge the saved values, and the model has to be judged as well.
    document = sample_with({"sites[0].initial_states.grass.alb_id": 0.95})
    saved = _saved_with("paved", 0.0) if continued else None
    report = engine.ValidationEngine().validate(document, _saved_states=saved)
    assert _errors(report) == ["sites[0].initial_states.grass.alb_id"]


# --- a block that the file does not have -----------------------------------------


@pytest.mark.parametrize("written", [{}, ...])
def test_a_missing_block_is_told_once_with_what_the_run_needs_from_it(written):
    report = engine.validate(sample_with({f"{SITE}.conductance": written}))
    (error,) = (f for f in report.findings if f["severity"] == "ERROR")
    assert error["yaml_path"] == f"{SITE}.conductance"
    assert error["message"] == (
        "conductance is missing. The run needs g_max, g_k, g_q_base, g_q_shape, g_t "
        "and 6 more from it."
    )


def test_a_single_missing_value_is_told_at_its_place():
    place = f"{COVER}.grass.ohm_coef.summer_dry.a2"
    assert _errors(engine.validate(sample_with({place: None}))) == [place]
