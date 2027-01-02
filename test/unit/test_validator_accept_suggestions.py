"""Accepting chosen validator suggestions instead of all or none (gh#3059)."""

from __future__ import annotations

from collections import Counter
from copy import deepcopy
from importlib.resources import files
import json
import re

from click.testing import CliRunner
import pytest
from quick_yaml import read_yaml
import yaml

from supy.cmd.validate_config import cli
from supy.data_model.validation.engine import (
    ValidationOptions,
    _RunContext,
    validate,
    validate_config,
)
from supy.data_model.validation.pipeline import science_checks
from supy.data_model.validation.pipeline.orchestrator import publish
from supy.data_model.validation.pipeline.report_schema import Issue

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID", "C-ERROR"),
]

STATES = "sites[0].initial_states"
PAVED = f"{STATES}.paved"
ALBEDO = f"{STATES}.grass.alb_id"
EMISSIONS = "sites[0].properties.anthropogenic_emissions"


def _config():
    """Return the packaged sample with STEBBS off."""
    text = (files("supy") / "sample_data" / "sample_config.yml").read_text(
        encoding="utf-8"
    )
    config = read_yaml(text)
    config["model"]["physics"]["stebbs"]["enabled"] = False
    return config


@pytest.fixture
def config():
    return _config()


@pytest.fixture
def config_file(config, tmp_path):
    path = tmp_path / "my.yml"
    path.write_text(yaml.safe_dump(config, sort_keys=False), encoding="utf-8")
    return path


def _names(report):
    """Return the names of the suggestions still open."""
    return [f["accept_as"] for f in report.findings if "accept_as" in f]


def _applied(report):
    return [f for f in report.findings if f["applied_fix"]]


def _errors(report):
    return [f for f in report.findings if f["severity"] == "ERROR"]


def _written(path, **options):
    """Return the report on *path* and the updated YAML it would publish."""
    report = validate(path, ValidationOptions(render_document=True, **options))
    return report, read_yaml(report._document.text)


def _leaves(node, path=""):
    """Yield each value of *node* with its path, a ``value`` wrapper left out."""
    if isinstance(node, dict):
        for key, item in node.items():
            yield from _leaves(item, path if key == "value" else f"{path}.{key}")
    elif isinstance(node, list):
        for index, item in enumerate(node):
            yield from _leaves(item, f"{path}[{index}]")
    else:
        yield path.lstrip("."), node


def _changed(before, after):
    before, after = dict(_leaves(before)), dict(_leaves(after))
    return {p for p in before.keys() | after.keys() if before.get(p) != after.get(p)}


def test_each_suggestion_has_one_name_that_is_the_same_next_time(config):
    names = _names(validate_config(config))
    assert {PAVED, ALBEDO, "sites[0].properties.stebbs"} <= set(names)
    assert max(Counter(names).values()) == 1
    assert _names(validate_config(config)) == names


def test_only_the_named_suggestions_are_applied(config_file, config):
    offered = _names(validate_config(config))
    _, untouched = _written(config_file)
    report, updated = _written(config_file, accept=(PAVED, ALBEDO))
    assert [f["yaml_path"] for f in _applied(report)] == [PAVED, ALBEDO]
    assert _names(report) == [n for n in offered if n not in {PAVED, ALBEDO}]
    changed = {re.sub(r"\[\d+\]$", "", p) for p in _changed(untouched, updated)}
    assert changed == {f"{PAVED}.{k}" for k in ("temperature", "tsfc", "tin")} | {
        ALBEDO
    }


def test_accepting_all_writes_what_apply_writes(config_file):
    _, applied = _written(config_file, science_fixes="apply")
    report, accepted = _written(config_file, accept=("sites[0].*",))
    assert _names(report) == []
    assert not _changed(applied, accepted)


def test_a_group_takes_what_is_below_it_and_a_name_only_itself(config):
    report = validate_config(config, accept=[f"{STATES}.grass"])
    assert [f["yaml_path"] for f in _applied(report)] == [f"{STATES}.grass"]
    assert ALBEDO in _names(report)
    report = validate_config(config, accept=[f"{STATES}.*"])
    assert all(f["yaml_path"].startswith(STATES) for f in _applied(report))
    assert not any(n.startswith(STATES) for n in _names(report))


@pytest.mark.parametrize(
    ("name", "hint"),
    [
        (f"{STATES}.moon", "nothing was written."),
        (f"{PAVED}.tsfc", f"part of the suggestion '{PAVED}'"),
        (f"{PAVED}.temperature[0]", f"part of the suggestion '{PAVED}'"),
        (f"{PAVED}.soilstore", "nothing was written."),
        (f"{PAVED}.*", f"'{PAVED}' is one suggestion"),
        (STATES, f"use '{STATES}.*'"),
        ("sites[1].*", "nothing was written."),
        ("", "nothing was written."),
    ],
)
def test_a_name_with_no_suggestion_stops_all(config, name, hint):
    report = validate_config(config, accept=[PAVED, name])
    (error,) = _errors(report)
    assert error["code"] == "validator.suggestion_not_offered"
    assert f"'{name}'" in error["message"]
    assert hint in error["message"]
    if hint == "nothing was written.":
        assert error["message"].endswith(hint)
    assert not _applied(report)
    assert _names(report) == _names(validate_config(config))
    assert not report.is_valid


def test_the_names_in_the_text_report_can_be_pasted(config_file):
    text = validate(config_file).to_text()
    pasted = re.findall(r"Accept as: (.+)", text)
    assert any("{" in line for line in pasted)
    names = _names(validate_config(config_file))
    accepted, unknown = science_checks.match_accepted(
        validate_config(config_file).issues, pasted
    )
    assert accepted == set(names)
    assert not unknown


def test_a_group_of_site_1_leaves_site_10_alone():
    issues = [
        Issue(
            phase="B",
            severity="SUGGESTION",
            code="initial_state.seasonal_value",
            message="",
            changes=({"yaml_path": f"sites[{i}].a.x", "suggested_value": 1},),
            accept_as=f"sites[{i}].a",
        )
        for i in (1, 10)
    ]
    accepted, unknown = science_checks.match_accepted(issues, ["sites[1].*"])
    assert accepted == {"sites[1].a"}
    assert not unknown


def test_dry_run_takes_the_same_names(config_file):
    run = lambda name: CliRunner().invoke(  # noqa: E731
        cli, [str(config_file), "--dry-run", "--accept", name, "--format", "json"]
    )
    assert run(PAVED).exit_code == 0
    result = run(f"{STATES}.moon")
    assert result.exit_code == 1
    assert "validator.suggestion_not_offered" in result.output


def test_dry_run_names_a_wrong_name_before_the_other_errors(tmp_path):
    path = tmp_path / "my.yml"
    path.write_text("a: 1\n", encoding="utf-8")
    result = CliRunner().invoke(cli, [str(path), "--dry-run", "--accept", "moon"])
    assert result.exit_code == 1
    assert "'moon'" in result.output


def test_command_line(config_file):
    folder = config_file.parent
    run = lambda *args: CliRunner().invoke(  # noqa: E731
        cli, [str(config_file), "--forcing", "off", *args]
    )
    result = run("--accept", f"{STATES}.moon")
    assert result.exit_code == 1
    assert "validator.suggestion_not_offered" in result.output
    assert [p.name for p in folder.iterdir()] == ["my.yml"]

    assert run("--accept", PAVED, "--science-fixes", "apply").exit_code == 2

    result = run("--accept", PAVED, "--accept", ALBEDO)
    assert result.exit_code == 0, result.output
    text = (folder / "report_my.txt").read_text(encoding="utf-8")
    assert "Applied (2) scientific update(s)" in text
    assert "Accept as: sites[0].properties.stebbs" in text
    findings = json.loads((folder / "report_my.json").read_text(encoding="utf-8"))
    assert PAVED not in json.dumps([
        f.get("accept_as") for p in findings.get("phases", []) for f in p["issues"]
    ])


def test_an_error_that_a_suggestion_corrects_can_be_accepted(config):
    config["sites"][0]["properties"]["anthropogenic_emissions"]["enddls"] = None
    before = validate_config(config)
    # The model check refuses the same fault, without a suggestion.
    (error,) = [e for e in _errors(before) if "accept_as" in e]
    assert error["accept_as"] == f"{EMISSIONS}.enddls"

    report = validate_config(config, accept=[error["accept_as"]])
    assert not _errors(report)
    assert [f["yaml_path"] for f in _applied(report)] == [f"{EMISSIONS}.enddls"]


def test_a_group_takes_only_what_the_report_lists(config):
    """The error holds the other suggestions back, so they appear afterwards."""
    config["sites"][0]["properties"]["anthropogenic_emissions"]["enddls"] = None
    assert _names(validate_config(config)) == [f"{EMISSIONS}.enddls"]
    report = validate_config(config, accept=["sites[0].properties.*"])
    assert [f["yaml_path"] for f in _applied(report)] == [f"{EMISSIONS}.enddls"]
    assert {"sites[0].properties.stebbs", PAVED} <= set(_names(report))


def _with_wrong_latitude(config):
    config["sites"][0]["properties"]["lat"] = 200


def _with_two_sites_on_one_grid(config):
    config["sites"].append(deepcopy(config["sites"][0]))


@pytest.mark.parametrize(
    "break_file", [_with_wrong_latitude, _with_two_sites_on_one_grid]
)
def test_an_unrelated_error_does_not_hide_the_request(config, tmp_path, break_file):
    break_file(config)
    path = tmp_path / "my.yml"
    path.write_text(yaml.safe_dump(config, sort_keys=False), encoding="utf-8")
    before = validate_config(path)

    report = publish(
        validate(path, ValidationOptions(render_document=True, accept=["moon"]))
    ).report
    codes = [e["code"] for e in _errors(report)]
    assert codes == ["validator.suggestion_not_offered"] + [
        e["code"] for e in _errors(before)
    ]
    assert _names(report) == _names(before)
    assert [p.name for p in tmp_path.iterdir()] == ["my.yml"]

    for name in _names(before)[:1]:
        report = validate_config(path, accept=[name])
        (note,) = [f for f in report.findings if f["code"].endswith("not_applied")]
        assert f"'{name}'" in note["message"]
        assert not _applied(report)
        assert _names(report) == _names(before)


def test_an_error_met_only_while_applying_is_reported(config, tmp_path):
    """Full glazing clears the outer wall values that the switch copies back."""
    config["model"]["physics"]["stebbs"].update(
        enabled=True, same_emissivity_wall="enabled"
    )
    properties = config["sites"][0]["properties"]
    archetype = properties["building_archetype"]
    archetype["ratio_window_to_wall"] = {"value": 1.0}
    for wall in properties["vertical_layers"]["walls"]:
        wall["emis"] = archetype["emissivity_wall_external"]
    path = tmp_path / "my.yml"
    path.write_text(yaml.safe_dump(config, sort_keys=False), encoding="utf-8")
    before = validate_config(path, mode="dev")
    assert before.is_valid

    report = validate_config(path, mode="dev", accept=[PAVED])
    assert [e["code"] for e in _errors(report)] == ["validator.fix_oscillation"]
    assert not _applied(report)
    assert _names(report) == _names(before)

    result = CliRunner().invoke(
        cli, [str(path), "--mode", "dev", "--forcing", "off", "--accept", PAVED]
    )
    assert result.exit_code == 1
    assert "validator.fix_oscillation" in result.output


def test_a_suggestion_that_only_appears_afterwards_is_listed(config, monkeypatch):
    """The planner is wrapped: the grass albedo is offered once paved is warm."""
    plan = science_checks.plan_seasonal_patches

    def later(data, *args, **kwargs):
        result = plan(data, *args, **kwargs)
        paved = data["sites"][0]["initial_states"]["paved"]["temperature"]
        values = paved["value"] if "value" in paved else paved
        if values[0] < 3:
            return type(result)()
        return result

    monkeypatch.setattr(science_checks, "plan_seasonal_patches", later)
    assert ALBEDO not in _names(validate_config(config))
    report = validate_config(config, accept=[PAVED])
    assert [f["yaml_path"] for f in _applied(report)] == [PAVED]
    assert ALBEDO in _names(report)


def test_a_continued_run_gets_no_starting_values(config):
    """A run from a saved state does not use the initial states."""

    def check(*accept):
        # An empty mapping: the run continues, from a state that gives no value.
        return validate(
            config,
            ValidationOptions(accept=accept),
            _context=_RunContext(saved_states={}),
        )

    names = _names(check())
    co2 = "sites[0].properties.land_cover"
    assert co2 in names
    report = check(co2)
    assert [f["yaml_path"] for f in _applied(report)] == [co2]
    assert _names(report) == [name for name in names if name != co2]
    assert not any(name.startswith(STATES) for name in names)


@pytest.mark.parametrize("science_fixes", ["apply", "off"])
def test_accept_needs_suggest(config, science_fixes):
    with pytest.raises(ValueError, match="accept cannot be combined"):
        validate_config(config, science_fixes=science_fixes, accept=[PAVED])
    with pytest.raises(TypeError, match="as strings"):
        validate_config(config, accept=[1])
    with pytest.raises(TypeError, match="as strings"):
        validate_config(config, accept=None)


def test_accept_needs_the_scientific_checks(config_file):
    options = ValidationOptions(structural_schema={}, accept=(PAVED,))
    with pytest.raises(ValueError, match="cannot be combined with accept"):
        validate(config_file, options)


def test_one_string_is_one_name(config):
    assert [
        f["yaml_path"] for f in _applied(validate_config(config, accept=PAVED))
    ] == [PAVED]
