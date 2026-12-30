"""The setting that lets the rules kept as data decide (gh#3563)."""

from __future__ import annotations

from collections.abc import Mapping
from contextlib import nullcontext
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
    RulesRegistry,
    ValidationContext,
    ValidationResult,
)
from supy.data_model.validation.check_differences import is_on
from supy.data_model.validation.deciding_rules import (
    SETTING,
    DecidingRules,
    rules_decide,
)
from supy.data_model.validation.model_judge import judge_model
from supy.data_model.validation.readiness import validate_simulation_config_catalogue
from supy.data_model.validation.rule_check import (
    Finding,
    Judged,
    NotChecked,
    Report,
)

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

RULE_CHECK = "supy.data_model.validation.rule_check"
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

GOOD = [0, 11, 15, 23]

OVERFULL = {f"{COVER}.paved.sfr": 0.9}


@pytest.fixture(autouse=True)
def _not_set(monkeypatch):
    """Start without the setting, also where the shell has it."""
    monkeypatch.delenv(SETTING, raising=False)


@pytest.fixture
def graph(monkeypatch, _not_set):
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
    with pytest.raises(ValueError, match="SUEWS_VALIDATOR is 'grpah'"):
        SUEWSConfig(**sample_with({}))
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


SURFACES = ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water")


def _with_sites(*edits: Mapping[str, Any]) -> dict[str, Any]:
    """Return the sample with one site for each of *edits*."""
    document, *others = [sample_with(each) for each in edits]
    for number, other in enumerate(others, start=2):
        site = {**other["sites"][0], "name": f"Site {number}", "gridiv": number}
        document["sites"].append(copy.deepcopy(site))
    return document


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


@pytest.mark.usefixtures("graph")
def test_a_finding_where_the_function_is_silent_is_complete():
    close = {f"{SITE}.z": 24.0, f"{SITE}.z0m_in": 9.7, f"{SITE}.zdm_in": 14.2}
    document = _with_sites({}, close)
    context = ValidationContext(document)
    rule = "forcing_height_above_roughness"
    (found,) = DecidingRules(context).decide(rule, [])
    assert found.message.startswith("Site 'Site 2': ")
    assert (found.status, found.code, found.verdict) == (
        "ERROR",
        "value.wrong_order",
        "needs_input",
    )
    assert (found.site_index, found.site_gridid) == (1, 2)
    assert found.parameter == "sites[1].properties.z"
    assert found.category == RulesRegistry.get_metadata(rule).category


def test_a_rule_that_is_met_does_not_speak_for_one_held_back(monkeypatch):
    # Two rules on one subject: that on the canopy waits for lai_max, and the one on
    # the mean building height is met.
    tall = {
        f"{SITE}.z": 23.0,
        "model.physics.roughness_sublayer": "HF08",
        f"{COVER}.evetr.height_evergreen_tree": 60.0,
        f"{COVER}.evetr.sfr": 0.3,
        f"{COVER}.paved.sfr": 0.13,
        f"{COVER}.dectr.lai.lai_max": None,
    }
    (before,) = _said(tall, "forcing_height")
    assert "must exceed effective RSL canopy height" in before[1]
    monkeypatch.setenv(SETTING, "graph")
    assert before in _said(tall, "forcing_height")


def test_a_wrong_value_that_no_function_sees_counts(monkeypatch):
    # The start of the run reads the snow, also where no snow is simulated.
    path = "sites[0].initial_states.paved.snowfrac"
    document = sample_with({path: 2.0})
    assert _on(path, engine.validate(document)) == []
    SUEWSConfig(**document).validate_for_engine()
    monkeypatch.setenv(SETTING, "graph")
    (found,) = _on(path, engine.validate(document))
    assert found["severity"] == "ERROR"
    assert "snowfrac (2.0) cannot be used" in found["message"]
    # Loading takes a configuration that is still being filled in; a run does not.
    loaded = SUEWSConfig(**document)
    loaded.validate_for_serialisation()
    with pytest.raises(ValueError, match=r"snowfrac \(2.0\) cannot be used"):
        loaded.validate_for_engine()


def test_single_values_do_not_hide_what_the_functions_say(monkeypatch):
    # Both the first check and the loading of the model stop here, each for its own.
    document = sample_with({f"{COVER}.paved.sfr": None, f"{SITE}.timezone": "x"})
    before = _errors(document)
    assert len(before) > 1
    monkeypatch.setenv(SETTING, "graph")
    assert before <= _errors(document)


@pytest.mark.parametrize("missing", [("startdls", "enddls"), ("startdls",)])
def test_a_site_without_daylight_saving_leaves_out_both_days(missing, monkeypatch):
    days = f"{SITE}.anthropogenic_emissions"
    document = sample_with({f"{days}.{day}": None for day in missing})
    before = _errors(document)
    monkeypatch.setenv(SETTING, "graph")
    assert _errors(document) == before
    assert len(before) == 2 - len(missing)


def test_a_correction_still_fills_in_a_missing_value(monkeypatch):
    path = "sites[0].initial_states.paved.tsfc"
    document = sample_with({path: None})
    for setting in ("functions", "graph"):
        monkeypatch.setenv(SETTING, setting)
        report = engine.validate_config(document, science_fixes="apply")
        assert report.verdict == "config_runnable", setting
        assert any(f["yaml_path"].startswith(path[:-5]) for f in report.findings)


def test_suggestions_stay_beside_a_wrong_value(monkeypatch):
    document = sample_with({"sites[0].initial_states.paved.snowfrac": 2.0})
    said = []
    for setting in ("functions", "graph"):
        monkeypatch.setenv(SETTING, setting)
        found = engine.validate(document).findings
        said.append([f["yaml_path"] for f in found if f["severity"] == "SUGGESTION"])
    assert said[0]
    assert said[0] == said[1]


@pytest.mark.parametrize(("needed", "count"), [(False, 0), (True, 1)])
def test_a_gap_in_a_day_counts_where_the_run_needs_the_day(needed, count, monkeypatch):
    # The sample has the population profile read, but not needed.
    profile = "popprof_24hr" if not needed else "ahprof_24hr"
    hour = f"{SITE}.anthropogenic_emissions.heat.{profile}.holiday.5"
    document = sample_with({hour: None})
    monkeypatch.setenv(SETTING, "graph")
    assert len(_errors(document)) == count


def test_the_check_before_a_run_names_a_value_once_and_its_site(monkeypatch):
    path = f"{COVER}.paved.alb"
    config = SUEWSConfig(**sample_with({}))
    config.sites[0].properties.land_cover.paved.alb = None
    config.sites[0].initial_states.paved.snowfrac = 2.0
    monkeypatch.setenv(SETTING, "graph")
    with pytest.raises(ValueError, match="Critical validation failed") as refused:
        config.validate_for_engine()
    *_, first, second = str(refused.value).splitlines()
    assert "snowfrac (2.0) cannot be used" in first
    assert first.startswith(config.sites[0].name)
    assert path.partition("properties.")[2] in second
    assert str(refused.value).count("paved.alb") == 1


def test_a_missing_block_is_told_once(monkeypatch):
    document = sample_with({f"{COVER}.grass.ohm_coef": ...})
    before = _errors(document)
    monkeypatch.setenv(SETTING, "graph")
    assert _errors(document) == before
    assert len(before) == 1


def _errors(document: dict[str, Any]) -> set[str]:
    found = engine.validate(document).findings
    return {f["yaml_path"] for f in found if f["severity"] == "ERROR"}


@pytest.mark.parametrize(
    ("path", "written"),
    [
        (f"{SITE}.lat", 91.0),
        (f"{SITE}.lat", None),
        (f"{SITE}.runofftowater", None),
        (f"{SITE}.runofftowater", "wrong"),
        (f"{COVER}.bldgs.faibldg", ...),
        (f"{COVER}.water.ohm_coef.summer_wet.a1", ...),
        ("model.physics.snow", ...),
        ("model.physics.storage_heat", "wrong"),
    ],
)
def test_no_wrong_value_is_told_twice(path, written, monkeypatch):
    document = sample_with({path: written})
    before = _on(path, engine.validate(document))
    monkeypatch.setenv(SETTING, "graph")
    after = _on(path, engine.validate(document))
    errors = [[f for f in told if f["severity"] == "ERROR"] for told in (before, after)]
    assert [len(told) for told in errors] == [1, 1]


def _on(path: str, report: Any) -> list[dict[str, Any]]:
    return [f for f in report.findings if is_on(f["yaml_path"], f["message"], [path])]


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
    document = _with_sites(OVERFULL, {})
    said = [
        m for severity, m in _said_on(document, "land_cover") if severity == "ERROR"
    ]
    assert len(said) == 1
    assert said[0].startswith("Site 'KCL': The land cover fractions add up")


@pytest.mark.usefixtures("graph")
def test_a_site_that_cannot_be_judged_does_not_hide_another():
    document = _with_sites(OVERFULL, {f"{COVER}.paved.sfr": None})
    findings = engine.validate(document).findings
    said = {f["message"] for f in findings if f["severity"] == "ERROR"}
    assert any(m.startswith("Site 'KCL': The land cover") for m in said)
    assert any("paved" in m and "KCL" not in m for m in said)


#: SPARTACUS with a storage heat method that gives no temperatures of roofs and walls.
FACETS = {"model.physics.net_radiation": {"spartacus": {"ldown": "air"}}}
BARE = {f"{COVER}.bldgs.sfr": 0.0, f"{COVER}.paved.sfr": 0.81}


@pytest.mark.parametrize("sites", [1, 2])
def test_the_function_speaks_where_its_rule_does_not_apply(sites, monkeypatch):
    # The rule is on sites with buildings. The function also refuses observed storage
    # heat without them.
    storage = {"model.physics.storage_heat": "observed"}
    document = _with_sites(*([FACETS | storage | BARE] * sites))
    before = _said_on(document, "option_dependencies")
    assert [severity for severity, _ in before] == ["ERROR"]
    monkeypatch.setenv(SETTING, "graph")
    assert _said_on(document, "option_dependencies") == before
    with pytest.raises(ValueError, match="Observed storage heat"):
        SUEWSConfig(**document)


def test_a_finding_keeps_the_place_and_the_code_of_the_function(monkeypatch):
    storage = {
        "model.physics.storage_heat": "ohm",
        "model.physics.ohm_inc_qf": "exclude",
    }
    documents = [
        _with_sites(FACETS | storage, FACETS | storage | BARE),
        sample_with({f"{COVER}.{name}.sfr": 0.0 for name in SURFACES}),
    ]
    subjects = ("option_dependencies", "land_cover")

    def places():
        return [
            [
                (found["yaml_path"], found["code"])
                for found in engine.validate(document).findings
                if found["severity"] == "ERROR"
            ]
            for document in documents
        ]

    before = places()
    monkeypatch.setenv(SETTING, "graph")
    assert places() == before
    for document, subject in zip(documents, subjects, strict=True):
        assert _said_on(document, subject)
    assert before[0] == [("model.physics.storage_heat", "scheme.incompatible")]
    assert [code for _, code in before[1]] == ["land_cover.all_fractions_zero"]


@pytest.mark.parametrize(
    ("edits", "function_says", "rule_says"),
    [
        (SWAP, "must be less than", None),
        (LAYERS, "must be above", "has no thickness"),
    ],
    ids=["milder", "both-stop"],
)
def test_loading_follows_the_setting(edits, function_says, rule_says, monkeypatch):
    for value, words in (("functions", function_says), ("graph", rule_says)):
        monkeypatch.setenv(SETTING, value)
        stops = pytest.raises(ValueError, match=words) if words else nullcontext()
        with stops:
            SUEWSConfig(**sample_with(edits))


@pytest.mark.usefixtures("graph")
def test_a_changed_model_is_judged_by_its_live_values():
    config = SUEWSConfig(
        **sample_with(LAYERS | {f"{SITE}.vertical_layers.height": GOOD})
    )
    config.sites[0].properties.vertical_layers.height[2] = 5.0
    (found,) = judge_model(config, ["spartacus_geometry"], at_handoff=True)
    assert "has no thickness" in found.message
    # The document of the context may hold only what the functions asked for read.
    assert DecidingRules(ValidationContext({}, model=config)).speaks_beside(
        found.rule_id
    )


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
    with pytest.MonkeyPatch.context() as patch:
        patch.setattr(f"{RULE_CHECK}.check_config", lambda _: report)
        rules = DecidingRules(context)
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
HELD_AT_1 = NotChecked("land_cover_sum", (HELD.needs[0].replace("[0]", "[1]"),))
JUDGED = Judged("land_cover_sum", 0)
FOUND = Finding("cannot run", (f"{COVER}.paved.sfr",), "New words", "land_cover_sum")


@pytest.mark.parametrize(
    ("report", "site", "expected"),
    [
        (Report((), (), (), (JUDGED,)), 0, ["Other"]),
        (Report((), (), (), (JUDGED,)), None, ["Other"]),
        (Report((), (), (), ()), 0, [_WORDS, "Other"]),
        (Report((), (), (), ()), None, [_WORDS, "Other"]),
        (Report((), (), (), (JUDGED,)), 1, [_WORDS, "Other"]),
        (Report((FOUND,), (), ()), 0, ["New words", "Other"]),
        (Report((), (HELD,), ()), 0, [_WORDS, "Other"]),
        (Report((), (HELD_AT_1,), (), (JUDGED,)), 0, ["Other"]),
        (Report((FOUND,), (HELD,), ()), 0, ["New words", "Other"]),
        (Report((FOUND,), (HELD_BY_METHOD,), ()), 0, ["New words", "Other"]),
        (Report((FOUND,), (HELD_AT_1,), ()), None, ["New words", _WORDS, "Other"]),
        (Report((), (HELD,), ()), None, [_WORDS, "Other"]),
        (Report((), (HELD_BY_METHOD,), ()), 0, [_WORDS, "Other"]),
    ],
    ids=[
        "met",
        "met-no-site",
        "does-not-apply",
        "does-not-apply-no-site",
        "met-elsewhere",
        "failed",
        "held",
        "held-elsewhere",
        "held-and-failed",
        "failed-and-held-by-a-method",
        "no-site-one-held",
        "no-site",
        "held-by-a-method",
    ],
)
def test_the_function_speaks_where_no_rule_could_decide(report, site, expected):
    assert _decided(report, site) == expected


def test_a_failure_of_the_rule_check_is_one_error_and_the_functions_speak(monkeypatch):
    def fail(document):
        raise RuntimeError("broken")

    before = _said(OVERFULL, "land_cover")
    monkeypatch.setenv(SETTING, "graph")
    monkeypatch.setattr(f"{RULE_CHECK}.check_config", fail)
    report = engine.validate(sample_with({}))
    assert not report.is_config_runnable
    assert len([f for f in report.findings if "broken" in f["message"]]) == 1
    assert _said(OVERFULL, "land_cover") == before
    with pytest.raises(ValueError, match="broken"):
        SUEWSConfig(**sample_with({}))


@pytest.mark.usefixtures("graph")
def test_a_rule_speaks_where_its_function_does_not_apply(monkeypatch):
    # The sample does not use the layers, so the function on them is not asked.
    heights = f"{SITE}.vertical_layers.height"
    found = Finding("cannot run", (heights,), "New words", "layer_heights_rise")
    monkeypatch.setattr(f"{RULE_CHECK}.check_config", lambda _: Report((found,)))
    assert _said({}, "spartacus_geometry") == [("ERROR", "New words")]


def test_what_a_function_said_before_it_failed_counts():
    def results():
        yield ValidationResult(
            "INFO",
            "LAND_COVER",
            "land_cover",
            0,
            message="Said",
            code="land_cover.surface_inactive",
        )
        raise RuntimeError("broken")

    decided = DecidingRules(ValidationContext(sample_with({}))).decide(
        "land_cover", results()
    )
    assert next(decided).message == "Said"
    with pytest.raises(RuntimeError, match="broken"):
        next(decided)


# --- corrections, which a rule cannot make ---------------------------------------

DRIFT = {f"{COVER}.paved.sfr": 0.43005}


@pytest.mark.usefixtures("graph")
@pytest.mark.parametrize(
    "options",
    [{"science_fixes": "apply"}, {"accept": (f"{COVER}.paved.sfr",)}],
    ids=["apply", "accept"],
)
def test_a_correction_of_the_function_is_still_made(options, monkeypatch):
    report = engine.validate_config(sample_with(DRIFT), **options)
    monkeypatch.delenv(SETTING)
    assert (
        report.findings
        == engine.validate_config(sample_with(DRIFT), **options).findings
    )
    assert report.is_config_runnable


@pytest.mark.usefixtures("graph")
def test_a_correction_is_made_at_each_site():
    report = engine.validate_config(_with_sites(DRIFT, DRIFT), science_fixes="apply")
    assert report.is_config_runnable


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
