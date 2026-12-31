"""The setting that lets the rules kept as data decide (gh#3563)."""

from __future__ import annotations

from collections.abc import Mapping
from contextlib import nullcontext
import copy
from dataclasses import replace
from functools import partial
from importlib.resources import files
import os
import re
import subprocess
import sys
from typing import Any
import warnings

from click.testing import CliRunner
from edited_sample import sample_for, sample_with
import pytest
import yaml

from supy.cmd.validate_config import cli
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.core.field_errors import RuleFinding
from supy.data_model.core.rule_file import read_rules
from supy.data_model.validation import engine
from supy.data_model.validation.catalogue.rules_core import (
    RulesRegistry,
    ValidationContext,
    ValidationResult,
)
from supy.data_model.validation.check_differences import is_on
from supy.data_model.validation.deciding_rules import (
    REPLACED,
    SETTING,
    DecidingRules,
    rules_decide,
)
from supy.data_model.validation.model_judge import judge_model
from supy.data_model.validation.readiness import validate_simulation_config_catalogue
from supy.data_model.validation.rule_binding import bind_rules
from supy.data_model.validation.rule_check import (
    Finding,
    Judged,
    NotChecked,
    Report,
    check_config,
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


def test_warnings_stay_where_the_block_around_them_is_missing(monkeypatch):
    document = sample_with({f"{SITE}.anthropogenic_emissions": ...})
    said = []
    for setting in ("functions", "graph"):
        monkeypatch.setenv(SETTING, setting)
        found = engine.validate(document).findings
        said.append({
            (f["severity"], f["yaml_path"])
            for f in found
            if f["severity"] in {"ERROR", "WARNING"}
        })
    block = f"{SITE}.anthropogenic_emissions"
    # The rules name the block that the file does not have, the function one in it.
    assert said[0] - said[1] == {("ERROR", f"{block}.heat")}
    assert said[1] - said[0] == {("ERROR", block)}
    assert len(said[0]) > 10


@pytest.mark.parametrize("written", ["maybe", 5])
def test_a_wrong_part_of_an_option_is_told_once(written, graph):
    path = "model.physics.storage_heat.ohm.include_qf"
    assert _errors(
        sample_with({"model.physics.storage_heat": {"ohm": {"include_qf": written}}})
    ) == {path}


def test_a_value_that_cannot_be_filled_in_holds_no_correction_back(monkeypatch):
    document = sample_with({"sites[0].initial_states.grass.lai_id": None})
    made = []
    for setting in ("functions", "graph"):
        monkeypatch.setenv(SETTING, setting)
        report = engine.validate_config(document, science_fixes="apply")
        assert report.verdict == "cannot_run", setting
        made.append(sum(f["severity"] == "INFO" for f in report.findings))
    assert made[0] == made[1]


@pytest.mark.parametrize("missing", ["grass.lai_id", "paved.state"])
def test_the_written_file_holds_the_corrections_that_the_report_names(
    missing, tmp_path, monkeypatch
):
    starts = "sites[0].initial_states"
    edits = {f"{starts}.{missing}": None, f"{starts}.paved.soilstore": 900}
    source = tmp_path / "a.yml"
    source.write_text(yaml.safe_dump(sample_with(edits)), encoding="utf-8")
    written = []
    for setting in ("functions", "graph"):
        monkeypatch.setenv(SETTING, setting)
        report = engine.validate_config(
            source, science_fixes="apply", forcing="off", write_outputs=True
        )
        assert any(f["severity"] == "APPLIED_FIX" for f in report.findings), setting
        written.append(
            yaml.safe_load((tmp_path / "updated_a.yml").read_text(encoding="utf-8"))
        )
    assert written[0] == written[1]
    paved = written[1]["sites"][0]["initial_states"]["paved"]
    assert paved["soilstore"] == 150


def test_a_wrong_value_at_the_second_site_names_that_site(graph):
    rules = DecidingRules(ValidationContext(yaml_data=_with_sites({}, {})))
    path = "sites[1].properties.runofftowater"
    rules._report = Report((Finding("cannot run", (path,), "It is wrong."),))
    (said,) = rules.on_values([])
    assert (said.path or said.parameter, said.site_index) == (path, 1)
    assert said.message == "Site 'Site 2': It is wrong."


def test_a_function_that_only_warns_does_not_keep_a_value_back(graph):
    document = sample_with({})
    context = ValidationContext(yaml_data=document)
    rules = DecidingRules(context)
    path = f"{SITE}.runofftowater"
    fault = Finding("cannot run", (path,), "It is wrong.")
    rules._report = Report((fault,))
    for status, count in (("WARNING", 1), ("ERROR", 0)):
        said = ValidationResult(
            status=status,
            category="SITE",
            parameter=path,
            message="Look at it.",
            code="value.invalid",
        )
        assert len(list(rules.on_values([said]))) == count, status


def test_a_site_is_named_once_before_a_run(graph):
    config = SUEWSConfig(**sample_with({}))
    name = config.sites[0].name
    finding = RuleFinding(
        rule_id="any",
        message=f"Site '{name}': something.",
        code="value.invalid",
        path=f"{SITE}.lat",
        site_index=0,
    )
    assert config._message_with_site(finding) == finding.message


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


@pytest.mark.usefixtures("graph")
@pytest.mark.parametrize(
    ("path", "loads"),
    [
        (f"{COVER}.paved.storage_drain_params.drain_coef_1", False),
        (f"{SITE}.lat", False),
        (f"{COVER}.paved.sfr", True),
        (f"{COVER}.dectr.lai.lai_max", True),
    ],
)
def test_loading_and_a_run_tell_of_a_missing_value_once(path, loads):
    name = path.rpartition(".")[2]
    if not loads:
        with pytest.raises(ValueError, match=rf"\b{name}\b") as refused:
            SUEWSConfig(**sample_with({path: None}))
        assert _lines_on(name, refused.value) == 1
    config = SUEWSConfig(**sample_with({}))
    owner = config.sites[0]
    *blocks, field = path.partition(".")[2].split(".")
    for block in blocks:
        owner = getattr(owner, block)
    owner.__dict__[field] = None  # As an assignment past the check of the field.
    with pytest.raises(ValueError, match=rf"\b{name}\b") as refused:
        config.validate_for_engine()
    assert _lines_on(name, refused.value) == 1


def _lines_on(name: str, error: Exception) -> int:
    """Return how many findings in the text of *error* name a field."""
    told = re.split(r"\n|; ", str(error))
    return sum(bool(re.search(rf"\b{name}\b", line)) for line in told)


@pytest.mark.usefixtures("graph")
@pytest.mark.parametrize("name", ["KCL", "holiday"])
@pytest.mark.parametrize("block", ["", ".heat"])
@pytest.mark.parametrize("written", [None, ...])
def test_an_empty_block_is_told_once_for_all_in_it(name, block, written):
    path = f"{SITE}.anthropogenic_emissions{block}"
    report = engine.validate(sample_with({path: written, "sites[0].name": name}))
    assert len([f for f in report.findings if f["severity"] == "ERROR"]) == 1


@pytest.mark.usefixtures("graph")
@pytest.mark.parametrize("sites", [..., None, []])
def test_no_site_at_all_is_told_once(sites):
    report = engine.validate(sample_with({"sites": sites}))
    assert len([f for f in report.findings if f["severity"] == "ERROR"]) == 1


@pytest.mark.usefixtures("graph")
def test_a_file_can_be_loaded_to_be_completed():
    assert SUEWSConfig().sites == []
    config = SUEWSConfig(**sample_with({f"{SITE}.anthropogenic_emissions.heat": None}))
    with pytest.raises(ValueError, match="heat needs numbers for popdensdaytime"):
        config.validate_for_engine()


@pytest.mark.usefixtures("graph")
@pytest.mark.parametrize("values", [[0.1, 0.1], [0.1] * 4])
@pytest.mark.parametrize("wrong", [["roofs"], ["roofs", "walls"]])
def test_a_wrong_number_of_roofs_or_walls_is_told_once(wrong, values):
    edits = {f"vertical_layers.{kind}[i].alb": values for kind in wrong}
    edits["net_radiation"] = {"spartacus": {"ldown": "air"}}
    report = engine.validate(sample_for({"storage_heat": "ehc", **edits}))
    places = [f["yaml_path"] for f in report.findings if f["severity"] == "ERROR"]
    assert places == [f"{SITE}.vertical_layers.{kind}" for kind in wrong]


LAYER = {
    "thickness": 0.1,
    "conductivity": 1,
    "density": 1000,
    "specific_heat_capacity": 1000,
}
ABSURD = {**LAYER, "density": 1e300, "specific_heat_capacity": 1e300}
LAST_DAY = {
    "model.control.start_time": "2011-01-01",
    "irrigation.daywat.monday": 1,
    "irrigation.ie_start": 121,
}
ROOFS_AND_WALLS = {
    "storage_heat": "ehc",
    "net_radiation": {"spartacus": {"ldown": "air"}},
}


@pytest.mark.usefixtures("graph")
@pytest.mark.parametrize(
    ("edits", "place"),
    [
        ({"initial_states.walls[i].tin": [20] * 4}, "sites[0].initial_states.walls"),
        (
            {"building_archetype.envelope": {"wall": [LAYER, ABSURD]}},
            f"{SITE}.building_archetype.envelope.wall",
        ),
        ({**LAST_DAY, "irrigation.ie_end": 366}, f"{SITE}.irrigation.ie_end"),
    ],
)
def test_what_loading_takes_is_told_of_the_file_alone(edits, place):
    document = sample_for({**ROOFS_AND_WALLS, **edits})
    report = engine.validate(document)
    errors = [f["yaml_path"] for f in report.findings if f["severity"] == "ERROR"]
    assert errors == [place]
    assert SUEWSConfig(**document).sites


@pytest.mark.usefixtures("graph")
def test_the_year_comes_from_the_forcing_data_where_the_file_has_none(tmp_path):
    sample = files("supy") / "sample_data" / "Kc_2012_data_60.txt"
    rows = sample.read_text(encoding="utf-8").splitlines()[:5]
    of_2011 = "\n".join(row.replace("2012", "2011", 1) for row in rows)
    (tmp_path / "of_2011.txt").write_text(of_2011, encoding="utf-8")
    edits = {
        "model.control.start_time": None,
        "model.control.forcing.file": "of_2011.txt",
        f"{SITE}.anthropogenic_emissions.enddls": 366,
    }
    report = engine.validate(_written(tmp_path, edits))
    errors = [f["yaml_path"] for f in report.findings if f["severity"] == "ERROR"]
    assert f"{SITE}.anthropogenic_emissions.enddls" in errors


@pytest.mark.usefixtures("graph")
def test_a_rule_held_back_at_one_place_leaves_what_is_said_of_it():
    report = engine.validate(
        sample_for({
            "storage_heat": "ehc",
            "land_cover.paved.thermal_layers.dz": [0, 0.1, -3, 0.1, 0.1],
            "land_cover.grass.thermal_layers.dz": [0.1, 0, 0.1, 0.1, 0.1],
            "land_cover.grass.thermal_layers.rho_cp": ...,
        })
    )
    places = [f["yaml_path"] for f in report.findings if "dz" in str(f["yaml_path"])]
    layers = f"{COVER}.{{}}.thermal_layers.dz"
    assert places == [layers.format("paved"), layers.format("grass")]
    (paved,) = (f["message"] for f in report.findings if "paved" in f["message"])
    assert "of land_cover.paved.thermal_layers.dz is -3" in paved


@pytest.mark.usefixtures("graph")
def test_walls_by_height_have_the_list_as_their_place():
    marked = {**LAYER, "insulation": True}
    walls = [[LAYER], [marked] * 2, [marked] * 3]
    edits = {"building_archetype.envelope": {"wall_by_height": walls}}
    report = engine.validate(sample_for({"storage_heat": "ehc", **edits}))
    (found,) = (f for f in report.findings if f["severity"] == "ERROR")
    assert found["yaml_path"].endswith("envelope.wall_by_height")
    assert "building_archetype.envelope.wall_by_height, 3 layers" in found["message"]


@pytest.mark.usefixtures("graph")
@pytest.mark.parametrize(
    ("columns", "place"),
    [
        ({"rho_cp": [0, 0, 0, 0, -1]}, "rho_cp"),
        ({"rho_cp": [0] * 5, "dz": [0.1, 0, 0.1, 0.1, 0.1]}, "rho_cp"),
    ],
)
def test_water_without_heat_capacity_is_told_once(columns, place):
    layers = {f"land_cover.water.thermal_layers.{k}": v for k, v in columns.items()}
    edits = {**ROOFS_AND_WALLS, "ehc_surface_coupling": "explicit", **layers}
    report = engine.validate(sample_for(edits))
    errors = [f["yaml_path"] for f in report.findings if f["severity"] == "ERROR"]
    assert errors == [f"{COVER}.water.thermal_layers.{place}"]


@pytest.mark.usefixtures("graph")
def test_water_with_a_heat_capacity_left_out_is_not_told_of_its_highest():
    layers = {"land_cover.water.thermal_layers.rho_cp": [None, 0, 0, 0, 0]}
    edits = {**ROOFS_AND_WALLS, "ehc_surface_coupling": "explicit", **layers}
    messages = [f["message"] for f in engine.validate(sample_for(edits)).findings]
    assert not [m for m in messages if "No material layer of the water" in m]


@pytest.mark.parametrize("setting", ["functions", "graph"])
def test_a_warning_is_shown_once_however_often_a_file_is_loaded(setting, monkeypatch):
    monkeypatch.setenv(SETTING, setting)
    document = sample_with({"model.control.output.groups": ["SUEWS", "EHC"]})
    with warnings.catch_warnings(record=True) as shown:
        warnings.simplefilter("default")
        for _ in range(3):
            SUEWSConfig(**copy.deepcopy(document))
    assert len([w for w in shown if "provisional" in str(w.message)]) == 1


def test_a_clock_is_told_at_the_time_zone_of_each_site(monkeypatch):
    clock = {
        f"{SITE}.timezone": 0,
        "model.control.output.timestamp_reference": "local_standard_time",
    }
    document = _with_sites(clock, clock)
    found = []
    for setting in ("functions", "graph"):
        monkeypatch.setenv(SETTING, setting)
        findings = engine.validate(document).findings
        found.append([
            f["yaml_path"]
            for f in findings
            if f["code"] == "output.timestamp_reference"
        ])
    # The function names the setting, and the rule the value that its message is on.
    assert found[0] == ["model.control.output.timestamp_reference"] * 2
    assert found[1] == [f"sites[{n}].properties.timezone" for n in range(2)]


@pytest.mark.usefixtures("graph")
def test_loading_does_not_warn_of_what_the_file_allows(recwarn):
    output = "model.control.output"
    SUEWSConfig(
        **sample_with({
            f"{output}.groups": ["SUEWS", "EHC"],
            f"{output}.include_provisional": True,
        })
    )
    assert not [w for w in recwarn if "provisional" in str(w.message)]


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


HOT_WATER = "stebbs.profile_flow_hot_water"


@pytest.mark.usefixtures("graph")
def test_all_wrong_steps_of_a_daily_profile_are_told_of():
    edits = {
        "model.physics.stebbs.enabled": True,
        f"{SITE}.{HOT_WATER}.working_day": {
            str(n): 2 * (n == 9) for n in range(1, 145)
        },
        f"{SITE}.{HOT_WATER}.holiday": {str(n): 1.5 for n in range(1, 145)},
    }
    findings = engine.validate(sample_with(edits)).findings
    ((path, message),) = (
        (f["yaml_path"], f["message"])
        for f in findings
        if f["rule_id"] == "stebbs_props"
    )
    assert path == f"{SITE}.{HOT_WATER}.working_day.9"
    assert message.startswith(f"{HOT_WATER}.working_day.9 is 2, but ")
    assert message.endswith("145 steps: 1 of working_day and 144 of holiday.")


@pytest.mark.usefixtures("graph")
def test_steps_in_the_order_of_their_text_are_told_at_the_step_of_the_message():
    steps = {str(n): {5: 1.5, 100: 2.0}.get(n, 0.0) for n in range(1, 145)}
    edits = {
        "model.physics.stebbs.enabled": True,
        f"{SITE}.{HOT_WATER}.working_day": dict(sorted(steps.items())),
        f"{SITE}.{HOT_WATER}.holiday": dict.fromkeys(steps, 0.0),
    }
    findings = engine.validate(sample_with(edits)).findings
    ((path, message),) = (
        (f["yaml_path"], f["message"])
        for f in findings
        if f["rule_id"] == "stebbs_props"
    )
    assert path == f"{SITE}.{HOT_WATER}.working_day.5"
    assert message.startswith(f"{HOT_WATER}.working_day.5 is 1.5, but ")


@pytest.mark.parametrize("day", [[0, 0], [0, 2]])
def test_a_day_that_is_a_short_list_is_left_to_the_function(day, monkeypatch):
    edits = {
        "model.physics.stebbs.enabled": True,
        f"{SITE}.{HOT_WATER}.working_day": day,
        f"{SITE}.{HOT_WATER}.holiday": {str(n): 1.5 for n in range(1, 145)},
    }
    said = []
    for setting in ("functions", "graph"):
        monkeypatch.setenv(SETTING, setting)
        said.append(_said_on(sample_with(edits), "stebbs_props"))
    assert said[0]
    assert said[0] == said[1]


@pytest.mark.usefixtures("graph")
@pytest.mark.parametrize(
    ("edits", "advice"),
    [
        (
            {"storage_heat": {"ohm": {"include_qf": True}}},
            {"storage_heat": {"ohm": {"include_qf": False}}},
        ),
        (
            {"storage_heat": "ohm", "ohm_inc_qf": "include"},
            {"ohm_inc_qf": "exclude"},
        ),
        (
            {"storage_heat": "dyohm_building", "ohm_inc_qf": "include"},
            {"ohm_inc_qf": "exclude"},
        ),
    ],
)
def test_the_advice_on_qf_can_be_followed(edits, advice):
    def told(choice):
        physics = {f"model.physics.{name}": value for name, value in choice.items()}
        document = sample_with({f"{SITE}.lambda_c": 2.5, **physics})
        assert SUEWSConfig(**copy.deepcopy(document)).sites
        return [m for _, m in _said_on(document, "option_dependencies") if "QF" in m]

    (message,) = told(edits)
    assert "include_qf to false, or ohm_inc_qf to exclude" in message
    assert told({**edits, **advice}) == []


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


def _narrow(monkeypatch, name: str) -> None:
    """Let the rule called *name* apply only to sites with buildings."""
    buildings = "land_cover.bldgs.sfr > 0"
    rules = [
        replace(rule, when=f"{rule.when} and {buildings}")
        if rule.name == name
        else rule
        for rule in read_rules()
    ]
    judge = partial(check_config, rules=bind_rules(rules))
    monkeypatch.setattr(f"{RULE_CHECK}.check_config", judge)


@pytest.mark.parametrize("sites", [1, 2])
def test_the_function_speaks_where_its_rule_does_not_apply(sites, monkeypatch):
    # Here the rule is only on sites with buildings. The function also refuses observed
    # storage heat without them.
    _narrow(monkeypatch, "spartacus_without_observed_storage_heat")
    left = REPLACED - {"option_dependencies"}
    monkeypatch.setattr("supy.data_model.validation.deciding_rules.REPLACED", left)
    storage = {"model.physics.storage_heat": "observed"}
    document = _with_sites(*([FACETS | storage | BARE] * sites))
    before = _said_on(document, "option_dependencies")
    assert [severity for severity, _ in before] == ["ERROR"]
    monkeypatch.setenv(SETTING, "graph")
    assert _said_on(document, "option_dependencies") == before
    with pytest.raises(ValueError, match="Observed storage heat"):
        SUEWSConfig(**document)


def test_a_finding_has_the_code_of_the_function_and_the_place_of_its_message(
    monkeypatch,
):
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
    now = places()
    # The message of the rule is on the choice of the radiation scheme.
    assert now[0] == [("model.physics.net_radiation", "scheme.incompatible")]
    assert now[1] == before[1]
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
        patch.setattr(f"{RULE_CHECK}.check_config", lambda *_, **__: report)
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
    def fail(document, **_):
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
    monkeypatch.setattr(f"{RULE_CHECK}.check_config", lambda *_, **__: Report((found,)))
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


@pytest.mark.parametrize("given", ["startdls", "enddls"])
@pytest.mark.parametrize("sites", [1, 2])
def test_the_other_day_of_daylight_saving_is_still_filled_in(given, sites, monkeypatch):
    days = {"startdls": None, "enddls": None, given: 86 if given == "startdls" else 302}
    edits = {f"{SITE}.anthropogenic_emissions.{n}": day for n, day in days.items()}
    said = []
    for setting in ("functions", "graph"):
        monkeypatch.setenv(SETTING, setting)
        document = _with_sites(*[edits] * sites)
        report = engine.validate_config(document, science_fixes="apply")
        assert report.is_config_runnable, setting
        said.append([(f["yaml_path"], f["message"]) for f in report.findings])
    assert said[0] == said[1]


# --- days and output -------------------------------------------------------------


def _refusals(document: dict[str, Any]) -> list[str]:
    found = engine.validate(document).findings
    return [f["message"] for f in found if f["severity"] == "ERROR"]


@pytest.mark.usefixtures("graph")
@pytest.mark.parametrize("day", ["", [], "spring"])
@pytest.mark.parametrize(
    "name",
    [
        "irrigation.ie_start",
        "irrigation.ie_end",
        "anthropogenic_emissions.startdls",
        "anthropogenic_emissions.enddls",
    ],
)
def test_a_day_that_is_no_number_is_not_told_as_left_out(name, day):
    season = {
        f"{SITE}.irrigation.daywat.monday": 1,
        f"{SITE}.irrigation.ie_start": 121,
        f"{SITE}.irrigation.ie_end": 273,
        f"{SITE}.anthropogenic_emissions.startdls": 86,
        f"{SITE}.anthropogenic_emissions.enddls": 302,
    }
    errors = _refusals(sample_with({**season, f"{SITE}.{name}": day}))
    assert len(errors) == 1
    assert "Only one of the two" not in str(errors)


@pytest.mark.usefixtures("graph")
def test_a_day_given_as_an_empty_block_is_left_out():
    place = f"{SITE}.anthropogenic_emissions"
    edits = {f"{place}.startdls": {}, f"{place}.enddls": 302}
    # At a place without such days nothing is filled in. The last fault keeps the file
    # from being loaded, where the pair is told as well.
    edits |= {f"{SITE}.{name}": n for name, n in {"lat": 1.3, "lng": 103.8}.items()}
    document = sample_with(edits | {f"{SITE}.timezone": 8, f"{SITE}.runofftowater": 2})
    found = engine.validate_config(document).findings
    assert [f["yaml_path"] for f in found if "startdls" in str(f)] == [place]


@pytest.mark.usefixtures("graph")
@pytest.mark.parametrize(
    ("block", "names"),
    [
        ("irrigation", ("ie_start", "ie_end")),
        ("anthropogenic_emissions", ("startdls", "enddls")),
    ],
)
@pytest.mark.parametrize("days", [({}, {}), ({"ref": {"desc": "none"}}, None)])
def test_a_run_does_without_two_days_that_are_empty_blocks(block, names, days):
    edits = {f"{SITE}.{block}.{n}": day for n, day in zip(names, days, strict=True)}
    document = sample_with({f"{SITE}.irrigation.daywat.monday": 1, **edits})
    assert _refusals(document) == []
    SUEWSConfig(**document).validate_for_engine()


@pytest.mark.usefixtures("graph")
def test_one_day_set_in_a_block_that_the_file_does_not_have_is_told():
    document = sample_with({})
    del document["sites"][0]["properties"]["irrigation"]
    config = SUEWSConfig(**document)
    irrigation = config.sites[0].properties.irrigation
    irrigation.h_maintain = irrigation.internalwateruse_h = 0.0
    irrigation.daywat.monday = irrigation.daywatper.monday = 1
    assert check_config(config).findings == ()
    irrigation.ie_start = 100
    (finding,) = check_config(config).findings
    assert finding.paths == (f"{SITE}.irrigation.ie_end",)


@pytest.mark.parametrize("frequency", [-300, -1, 0])
def test_a_frequency_that_is_not_above_zero_has_no_rest(frequency, monkeypatch):
    output = {"output.freq": frequency, "output.stream_chunk": 30, "tstep": 3600}
    document = sample_with({f"model.control.{n}": v for n, v in output.items()})
    assert _refusals(document)
    monkeypatch.setenv(SETTING, "graph")
    refusals = _refusals(document)
    assert "left over" not in str(refusals)
    # Once by the rule, and once for the chunks where the model is loaded.
    assert ["stream_chunk" in message for message in refusals] == [False, True]


@pytest.mark.usefixtures("graph")
@pytest.mark.parametrize(
    ("days", "missing"),
    [((None, None), "first"), ((None, 302), "first"), ((86, None), "last")],
)
def test_the_clock_of_the_output_names_the_day_that_is_missing(days, missing):
    edits = dict(zip(("startdls", "enddls"), days, strict=True))
    document = sample_with({
        "model.control.output.timestamp_reference": "daylight",
        **{f"{SITE}.anthropogenic_emissions.{n}": day for n, day in edits.items()},
    })
    said = [
        re.findall(r"does not give the (\w+) day", str(error))
        for error in _refusals(document)
    ]
    assert [word for words in said for word in words] == [missing]


@pytest.mark.usefixtures("graph")
def test_a_basis_beside_a_whole_number_is_none_of_the_choices():
    document = sample_with({
        "model.physics.emissions": {
            "heat": "J11",
            "co2": {"anthropogenic": "detailed"},
        },
        f"{SITE}.anthropogenic_emissions.co2.type_traffic_rate": 2.0000001,
    })
    assert "2.0000001" in str(_refusals(document))


@pytest.mark.usefixtures("graph")
@pytest.mark.parametrize(
    ("clock", "count"), [("local_standard_time", 0), ("follow", 0), ("utc", 1)]
)
def test_output_in_chunks_is_on_the_clock_of_the_forcing(clock, count):
    output = {"stream_chunk": 24, "timestamp_reference": clock}
    edits = {f"model.control.output.{n}": v for n, v in output.items()}
    # The forcing is on local standard time, also where the file does not name its clock.
    for forcing in ({}, {"model.control.forcing.timestamp_reference": ...}):
        told = _refusals(sample_with(edits | forcing))
        assert len([m for m in told if "clock of the forcing" in m]) == count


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
