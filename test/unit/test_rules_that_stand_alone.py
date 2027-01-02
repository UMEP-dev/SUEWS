"""A rule kept as data that replaces no function is reported all the same (gh#3626)."""

from __future__ import annotations

from collections.abc import Callable, Mapping
from pathlib import Path
import re
from typing import Any
import warnings

from edited_sample import edit, sample_for, sample_with
import pandas as pd
import pytest
import yaml

from supy import suews_sim
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.core.rule import RuleError
from supy.data_model.core.rule_file import read_rules, rules_in
from supy.data_model.validation import (
    deciding_rules,
    engine,
    readiness,
    rule_binding,
)
from supy.data_model.validation.catalogue.rules_core import (
    RulesRegistry,
    ValidationContext,
)
from supy.data_model.validation.check_differences import compare
from supy.data_model.validation.deciding_rules import SETTING, STANDS_BESIDE, says
from supy.data_model.validation.rule_check import check_config

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

NAME = "made_here"
Z = "sites[0].properties.z"
#: On a site, the forcing file and the rows of the run. The sample fails each of them.
ON_A_SITE = "z < 30"
ON_A_FILE = "forcing.time.interval <= 600"
ON_THE_RUN = "run.time.rows >= 9999"
#: On the time step, and with a fact in ``when`` also on the forcing.
TSTEP = "model.control.tstep >= 600"
GIVES = pytest.mark.parametrize("gives", ["cannot run", "doubt"])
SEVERITY = {"cannot run": "ERROR", "doubt": "WARNING"}


@pytest.fixture(autouse=True)
def _with_graph(monkeypatch):
    monkeypatch.setenv(SETTING, "graph")
    monkeypatch.setattr(deciding_rules, "_REPORTS", {})
    readiness._RUN_CATALOGUE_CACHE.clear()
    yield
    readiness._RUN_CATALOGUE_CACHE.clear()
    rule_binding.compile_rules.cache_clear()


@pytest.fixture
def add(monkeypatch) -> Callable[..., None]:
    """Return a function that adds a rule to those of the files, and nothing else."""
    rules = [*read_rules()]

    def added(condition: str, **parts: Any) -> None:
        block = {
            "name": NAME,
            "condition": condition,
            "message": "This is made up.",
            "gives": "cannot run",
            "code": "value.out_of_range",
            "category": "SITE",
            "source": "A test",
            "passes": [{}],
            "fails": [{}],
        }
        text = yaml.safe_dump([block | parts])
        rules.extend(rules_in(text, "here.yml"))
        monkeypatch.setattr(rule_binding, "read_rules", lambda: tuple(rules))
        rule_binding.compile_rules.cache_clear()
        deciding_rules._REPORTS.clear()

    return added


@pytest.fixture
def file(tmp_path, short_sample_yaml_path) -> Callable[..., Path]:
    """Return a function that writes a configuration with four days of hourly forcing."""

    def write(edits: Mapping[str, Any] | None = None) -> Path:
        source = short_sample_yaml_path.with_name("Kc_2012_data_60_jan.txt")
        lines = source.read_text(encoding="utf-8").splitlines(keepends=True)
        (tmp_path / "forcing.txt").write_text("".join(lines[:97]), encoding="utf-8")
        document = yaml.safe_load(short_sample_yaml_path.read_text(encoding="utf-8"))
        control = document["model"]["control"]
        control.update(start_time="2012-01-02", end_time="2012-01-03")
        control["forcing"]["file"] = "forcing.txt"
        edit(document, edits or {})
        path = tmp_path / "config.yml"
        path.write_text(yaml.safe_dump(document), encoding="utf-8")
        return path

    return write


def _own(report: Any, rule_id: str = NAME) -> list[dict[str, Any]]:
    return [found for found in report.findings if found["rule_id"] == rule_id]


def _others(report: Any) -> list[dict[str, Any]]:
    """Return what the other checks say, without the list of those that wait for it."""
    return [
        {k: v for k, v in found.items() if k != "blocked_rules"}
        for found in report.findings
        if found["rule_id"] != NAME
    ]


def _record(report: Any, rule_id: str = NAME) -> dict[str, Any]:
    (record,) = (r for r in report.rule_evaluations if r["rule_id"] == rule_id)
    return record


def _check_report(report: Any, gives: str, path: str | None) -> None:
    """Check that the rule is told once, with what its entries say."""
    (found,) = _own(report)
    assert found["severity"] == SEVERITY[gives]
    assert (found["code"], found["category"]) == ("value.out_of_range", "SITE")
    assert found["yaml_path"] == path
    assert found["message"].endswith("This is made up.")
    record = _record(report)
    assert (record["status"], record["issue_count"]) == ("completed", 1)
    assert record["blocks"] is (gives == "cannot run")
    assert (report.verdict == "cannot_run") is (gives == "cannot run")
    others = {f["code"] for f in report.findings} & {"validator.rule_failed"}
    assert not others


# --- a rule on a site --------------------------------------------------------------


@GIVES
@pytest.mark.parametrize("forcing", ["on", "off"])
def test_a_validation_reports_it(add, file, gives, forcing):
    add(ON_A_SITE, gives=gives)
    _check_report(engine.validate_config(file(), forcing=forcing), gives, Z)


@GIVES
def test_a_validation_with_a_saved_state_reports_it(add, gives, monkeypatch):
    add(ON_A_SITE, gives=gives)
    saved = {1: {}}
    monkeypatch.setattr(engine, "fitting_saved_states", lambda *_: saved)
    with warnings.catch_warnings(record=True) as told:
        warnings.simplefilter("always")
        report = engine.ValidationEngine().validate(
            sample_with({}), checkpoint="state.json"
        )
    assert not [one for one in told if "made up" in str(one.message)]
    (found,) = _own(report)
    assert found["severity"] == SEVERITY[gives]


@GIVES
def test_loading_tells_it_once(add, gives):
    add(ON_A_SITE, gives=gives)
    if gives == "cannot run":
        with pytest.raises(
            ValueError, match=r"Critical validation failed(?s:.*)made up"
        ):
            SUEWSConfig(**sample_with({}))
        return
    with pytest.warns(UserWarning, match="This is made up") as told:
        config = SUEWSConfig(**sample_with({}))
    assert sum("made up" in str(one.message) for one in told) == 1
    with warnings.catch_warnings(record=True) as again:
        warnings.simplefilter("always")
        config.validate_for_engine()
    assert not [one for one in again if "made up" in str(one.message)]


@GIVES
def test_the_check_before_a_run_sees_a_value_set_after_loading(add, gives):
    config = SUEWSConfig(**sample_with({Z: 25}))
    add(ON_A_SITE, gives=gives)
    config.validate_for_engine()
    config.sites[0].properties.z = 40
    if gives == "cannot run":
        with pytest.raises(ValueError, match="This is made up"):
            config.validate_for_engine()
    else:
        with pytest.warns(UserWarning, match="This is made up"):
            config.validate_for_engine()


@GIVES
def test_readiness_and_a_run_tell_it(add, file, gives, monkeypatch):
    monkeypatch.setattr(suews_sim, "_check_rust_available", lambda: None)
    simulation = suews_sim.SUEWSSimulation(str(file()))
    add(ON_A_SITE, gives=gives)
    with warnings.catch_warnings(record=True) as told:
        warnings.simplefilter("always")
        (found,) = _own(simulation.check_readiness())
    assert not [one for one in told if "made up" in str(one.message)]
    assert (found["severity"], found["yaml_path"]) == (SEVERITY[gives], Z)
    if gives == "cannot run":
        with pytest.raises(ValueError, match="This is made up"):
            simulation.run(n_jobs=1)


def test_nothing_fails_where_the_value_is_left_out(add):
    """What is missing is told by itself, and the rule waits for it."""
    document = sample_with({Z: None})
    before = engine.validate(document)
    add(ON_A_SITE)
    after = engine.validate(document)
    assert not _own(after)
    assert _others(after) == _others(before)
    record = _record(after)
    assert (record["status"], record["reason"]) == ("blocked", "invalid_input")
    assert record["blocked_by"] == [Z]


def test_a_value_beyond_its_limit_is_told_once(add):
    document = sample_with({Z: -5})
    before = engine.validate(document)
    add("z > 30")
    after = engine.validate(document)
    assert not _own(after)
    assert _others(after) == _others(before)


def test_one_that_holds_or_does_not_apply_is_recorded(add):
    add("z < 50")
    assert _record(engine.validate(sample_with({})))["status"] == "completed"
    add(ON_A_SITE, when="land_cover.bldgs.sfr > 0.9", name="other")
    record = _record(engine.validate(sample_with({})), "other")
    assert record["status"] == "not_applicable"


def test_without_the_setting_it_is_not_asked(add, file, monkeypatch):
    monkeypatch.delenv(SETTING)
    path = file()
    before = engine.validate_config(path, forcing="on")
    for name, condition in (("a", ON_A_SITE), ("b", ON_A_FILE), ("c", ON_THE_RUN)):
        add(condition, name=name)
        after = engine.validate_config(path, forcing="on")
        assert after.findings == before.findings
        assert after.rule_evaluations == before.rule_evaluations
        SUEWSConfig(**sample_with({}))


# --- what its entries say ------------------------------------------------------------


def test_the_suggestion_shows_values_that_the_condition_does_not_name(add):
    add(
        ON_A_SITE,
        suggestion="Set z to {usual_height.above_mean.lowest}, as in {{z: 33}}.",
    )
    (found,) = _own(engine.validate(sample_with({})))
    assert found["suggested_value"] == "Set z to 33, as in {z: 33}."


def test_a_suggestion_without_its_value_is_left_out(add):
    """The rule does not wait for a value that only its suggestion shows."""
    add(ON_A_SITE, suggestion="See {land_cover.bldgs.bldgh}.")
    document = sample_with({"sites[0].properties.land_cover.bldgs.bldgh": None})
    (found,) = (f for f in check_config(document).findings if f.rule == NAME)
    assert found.suggestion is None


def test_the_place_and_the_id_can_be_others(add):
    condition = "z < land_cover.bldgs.bldgh"
    before = engine.validate(sample_with({}))
    add(condition, reported_as="land_cover", reported_at="bldgs.bldgh")
    report = engine.validate(sample_with({}))
    (found,) = (f for f in _own(report, "land_cover") if "made up" in f["message"])
    assert found["yaml_path"].endswith("land_cover.bldgs.bldgh")
    record = _record(report, "land_cover")
    others = _record(before, "land_cover")["issue_count"]
    assert (record["issue_count"], record["blocks"]) == (others + 1, True)


@pytest.mark.parametrize(
    ("parts", "said"),
    [
        ({"code": "value.odd"}, "there is no problem code 'value.odd'"),
        ({"category": "ODD"}, "there is no category 'ODD'"),
        ({"reported_at": "bldgs.odd"}, "no value of a file ends like this"),
        ({"suggestion": "{z_odd} m"}, "z_odd"),
        ({"suggestion": "{i} m"}, "'i', which stands for nothing here"),
        ({"suggestion": "{z:.1f} m"}, "a brace in the suggestion"),
        ({"suggestion": " "}, "suggestion is empty"),
        ({"reported_as": "Like This"}, "reported_as has to be written like_this"),
    ],
)
def test_an_entry_that_means_nothing_is_refused(add, parts, said):
    with pytest.raises(RuleError, match=re.escape(said)):
        add(ON_A_SITE, **parts)
        rule_binding.compile_rules()


def test_each_rule_of_the_table_is_reported_as_its_function():
    ids = {
        bound.rule.name: bound.rule.rule_id for bound in rule_binding.compile_rules()
    }
    assert {name: ids[name] for name in STANDS_BESIDE} == {
        name: beside.rule for name, beside in STANDS_BESIDE.items()
    }


def test_the_comparison_of_both_checks_lists_it(add):
    add(ON_A_SITE)
    differences, _ = compare(sample_with({}), [], {"forcing_height"})
    assert (f"sites[0] {NAME}", "nothing", "cannot run") in {
        (d.about, d.present, d.new) for d in differences
    }


# --- a rule on the forcing -------------------------------------------------------------


@GIVES
@pytest.mark.parametrize("condition", [ON_A_FILE, ON_THE_RUN])
def test_a_validation_reports_one_on_the_forcing(add, file, gives, condition):
    add(condition, gives=gives)
    _check_report(engine.validate_config(file(), forcing="on"), gives, None)


@GIVES
@pytest.mark.parametrize("fact", ["forcing.time.interval", "run.time.rows"])
def test_one_on_the_forcing_and_a_value_has_its_place(add, file, gives, fact):
    add(TSTEP, when=f"{fact} > 0", gives=gives)
    report = engine.validate_config(file(), forcing="on")
    _check_report(report, gives, "model.control.tstep")


@pytest.mark.parametrize(
    ("parts", "left_out"),
    [
        ({"condition": "sunshine_at_night.hours == 0"}, "sites[0].properties.lat"),
        (
            {"condition": TSTEP, "when": "forcing.time.interval > 0"},
            "model.control.tstep",
        ),
        ({"condition": TSTEP, "when": "run.time.rows > 0"}, "model.control.tstep"),
    ],
)
def test_one_on_the_forcing_waits_for_a_value_left_out(add, file, parts, left_out):
    path = file({left_out: None})
    before = engine.validate_config(path, forcing="on")
    add(**parts)
    after = engine.validate_config(path, forcing="on")
    assert not _own(after)
    assert _others(after) == _others(before)
    assert _record(after)["status"] == "blocked"


@pytest.mark.parametrize("condition", [ON_A_FILE, ON_THE_RUN])
def test_without_the_forcing_it_is_not_judged(add, file, condition):
    add(condition)
    report = engine.validate_config(file(), forcing="off")
    assert not _own(report)
    record = _record(report)
    assert (record["status"], record["reason"]) == ("not_applicable", "disabled")


def test_several_on_the_forcing_stay_several(add, file):
    add(ON_A_FILE, name="one", message="The first.")
    add(ON_A_FILE, name="two", message="The second.")
    add(ON_THE_RUN, name="three", message="The third.", gives="doubt")
    report = engine.validate_config(file(), forcing="on")
    assert [len(_own(report, name)) for name in ("one", "two")] == [1, 1]
    # The rows of the run are not looked at where something else already stops it.
    assert _record(report, "three")["reason"] == "upstream_failed"


@GIVES
@pytest.mark.parametrize("condition", [ON_A_FILE, ON_THE_RUN])
def test_one_can_be_counted_with_the_check_of_the_forcing(add, file, gives, condition):
    add(condition, gives=gives, reported_as="forcing_data")
    report = engine.validate_config(file(), forcing="on")
    (found,) = (f for f in _own(report, "forcing_data") if "made up" in f["message"])
    assert found["severity"] == SEVERITY[gives]
    record = _record(report, "forcing_data")
    assert (record["issue_count"], record["blocks"]) == (1, gives == "cannot run")


@GIVES
def test_readiness_and_a_run_judge_the_rows(add, file, gives, monkeypatch):
    """Here the forcing is in memory."""
    monkeypatch.setattr(suews_sim, "_check_rust_available", lambda: None)
    simulation = suews_sim.SUEWSSimulation(str(file()))
    add(ON_THE_RUN, gives=gives)
    report = simulation.check_readiness()
    (found,) = _own(report)
    assert found["severity"] == SEVERITY[gives]
    assert _record(report)["issue_count"] == 1
    if gives == "cannot run":
        with pytest.raises(ValueError, match="This is made up"):
            simulation.run(n_jobs=1)
        return

    def stop(*_: Any) -> None:
        raise RuntimeError("no further")

    convert = "supy.util._forcing.convert_observed_soil_moisture"
    monkeypatch.setattr(convert, stop)
    with (
        pytest.warns(UserWarning, match="This is made up"),
        pytest.raises(RuntimeError, match="no further"),
    ):
        simulation.run(n_jobs=1)


def test_a_clipped_run_is_judged_on_the_rows_that_are_left(add, file):
    simulation = suews_sim.SUEWSSimulation(str(file()))
    frame = simulation._df_forcing
    rows = frame.loc["2012-01-04":]
    add("run.time.last >= run.time.last_needed")
    report = suews_sim.judge_selected_rows(
        simulation.config,
        frame,
        rows,
        pd.Timestamp("2012-01-04"),
        pd.Timestamp("2013-01-01"),
        clip_to_forcing=True,
    )
    assert report is not None
    assert not report.findings


# --- the suggestions of the functions ---------------------------------------------------

#: Where a rule suggests something else than the function, and why.
OTHERWISE = {
    "land_cover_sum": "The function names the largest surface to change.",
    "ohm_coefficients_without_qf": "The function names the spelling of the file.",
    "capacitance_from_material_values": "The function has a finding for each facet.",
    "daylight_saving_has_both_days": "The day comes with a correction.",
    "soil_water_that_stays_within_store": "The number comes with a correction.",
    "start_leaf_area_for_growth": "The function suggests lai_min only where it helps.",
    "start_leaf_area_for_fall": "The function suggests lai_min only where it helps.",
}


def _plain(text: Any) -> Any:
    """Return *text* with its numbers as a message shows them."""
    return text and re.sub(
        r"\d+\.\d+", lambda number: f"{float(number[0]):.4g}", str(text)
    )


@pytest.mark.parametrize(
    "name",
    [
        name
        for name, beside in STANDS_BESIDE.items()
        if beside.rule in RulesRegistry.rules and name not in OTHERWISE
    ],
)
def test_a_rule_suggests_what_the_function_beside_it_suggests(name):
    (rule,) = (rule for rule in read_rules() if rule.name == name)
    function = RulesRegistry.rules[STANDS_BESIDE[name].rule]
    for example in rule.fails:
        try:
            document = sample_for(example)
        except (KeyError, ValueError):
            continue  # An example with facts about a file.
        results = function(ValidationContext(yaml_data=document)) or ()
        present = {
            _plain(result.suggested_value)
            for result in results
            if result.status != "PASS"
            and says(result.message, STANDS_BESIDE[name].words)
        }
        new = {
            _plain(found.suggestion)
            for found in check_config(document).findings
            if found.rule == name
        }
        if name == "forcing_height_above_canopy" and len(example) and present:
            # Below the buildings too, the function tells of these alone.
            present = {text for text in present if "RSL" in text} or new
        assert not present or new == present
