"""What the validator may be given, however odd it is.

The rule table hands over a mapping with one wrong value. Here it is the input
itself that is odd: a file that holds no configuration, a loaded model that was
changed past its own checks, or a file that is reached through a link.
"""

from __future__ import annotations

from copy import deepcopy
import re
import shutil

from edited_sample import sample_with
import pytest

import supy
from supy.data_model import SUEWSConfig, validation
from supy.data_model.core._yaml_io import safe_dump_yaml, safe_load_yaml  # ruff: ignore[import-private-name]
from supy.data_model.validation import validate_config

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID", "C-ERROR", "C-API"),
]

# Files that hold no configuration, and the rule that says so.
FILES = {
    "nothing": (b"", "yaml_not_mapping"),
    "a list": (b"[]\n", "yaml_not_mapping"),
    "no text": (b"\xff\xfe\x00", "read_error"),
    "no such day": (b"start_time: 2026-02-30\n", "yaml_parse_error"),
}


@pytest.mark.parametrize("content,rule", FILES.values(), ids=FILES)
def test_a_file_without_a_configuration_is_refused(content, rule, tmp_path):
    path = tmp_path / "site.yml"
    path.write_bytes(content)

    report = validate_config(path, forcing="off")
    with_files = validate_config(path, forcing="off", write_outputs=True)

    assert {error.rule_id for error in report.errors} == {rule}
    assert with_files.errors == report.errors


START = "model.control.start_time"

# Configurations that lack whole blocks or hold numbers beyond all bounds, and a place
# that has to be named.
ODD = {
    "no blocks": ({}, "model.physics.stability"),
    "a model of defaults": (SUEWSConfig(), "model.physics.stability"),
    "null blocks": ({"model": None, "sites": None}, "model.physics.stability"),
    "no sites": (sample_with({"sites": []}), "sites"),
    "a wrong option and no sites": (
        {"model": {"physics": {"snow_use": "bogus"}}, "sites": []},
        "model.physics.snow_use",
    ),
    "no date": (sample_with({START: "soon"}), START),
    "a huge code": (
        sample_with({"model.physics.storage_heat": 10**400}),
        "model.physics.storage_heat",
    ),
    "a huge number of layers": (
        sample_with({
            "model.physics.storage_heat": "ehc",
            "sites[0].properties.vertical_layers.nlayer": 10**30,
        }),
        "sites[0].properties.vertical_layers.nlayer",
    ),
    "a roof of nothing": (
        sample_with({
            "model.physics.net_radiation": 1001,
            "sites[0].properties.vertical_layers.roofs": [None],
        }),
        "sites[0].properties.vertical_layers.roofs[0]",
    ),
}


@pytest.mark.parametrize("config,named", ODD.values(), ids=ODD)
def test_no_configuration_is_too_odd_to_be_judged(config, named):
    given = deepcopy(config)

    report = validate_config(given, forcing="off")

    assert named in {error.yaml_path for error in report.errors}
    assert report.verdict == "cannot_run"
    assert given == config


def test_a_refusal_before_the_model_is_built_is_a_judgement():
    """The loader refuses this field before it builds the model: no rule has failed."""
    config = sample_with({"sites[0].initial_states.qn_surfs": [0.0] * 7})

    report = validate_config(config, forcing="off")

    (error,) = report.errors
    assert (error.rule_id, error.verdict) == ("pydantic_model", "needs_input")
    assert error.message.startswith("initial_states.qn_surfs is internal")
    records = {record["rule_id"]: record for record in report.rule_evaluations}
    judged = records.pop("pydantic_model")
    assert (judged["status"], judged["verdict"]) == ("completed", "needs_input")
    assert judged["blocks"]
    for rule in ("critical_physics_nulls", "land_cover_sum_kernel"):
        record = records.pop(rule)
        assert (record["status"], record["reason"]) == ("blocked", "upstream_failed")
    assert not report.has_incomplete


# The options that every run needs; the report still calls "snow" by its older name.
OPTIONS = """
emissions frontal_area_index net_radiation roughness_length_heat
roughness_length_momentum roughness_sublayer roughness_sublayer_level snow_use
soil_moisture stability storage_heat surface_conductance water_use
"""


def test_every_option_is_asked_for_when_the_block_is_missing():
    report = validate_config(sample_with({"model.physics": ...}), forcing="off")

    paths = [error.yaml_path for error in report.errors]
    assert sorted(paths) == [f"model.physics.{name}" for name in OPTIONS.split()]


def test_the_text_of_a_report_names_the_mode_and_any_site():
    config = sample_with({
        "sites[0].name": "Z\u00fcrich",
        "sites[0].properties.land_cover.paved.sfr": 0.53,
    })

    report = validate_config(config, mode="dev", forcing="off")
    text = report.to_text()

    assert "# Mode: Dev" in text
    assert "# Mode: Public" in report.to_text(mode="public")
    assert text.isascii()
    assert r"Z\xfcrich" in text


def test_the_package_offers_the_validator():
    for name in ("validate_config", "ValidationEngine", "ValidationReport"):
        assert getattr(supy, name) is getattr(validation, name)


@pytest.mark.parametrize("option", ["mode", "forcing", "science_fixes"])
def test_an_unknown_word_for_an_option_is_refused(option):
    with pytest.raises(ValueError, match=f"Unknown .*{option}.* 'strict'; expected"):
        validate_config(sample_with({}), **{option: "strict"})


def _walk(block, path):
    """The block that holds the last name of a path, and this name."""
    *way, name = re.findall(r"\w+", path)
    for step in way:
        if isinstance(block, (dict, list)):
            block = block[int(step) if step.isdigit() else step]
        else:
            block = getattr(block, step)
    return block, name


def _changed(path, value):
    """A loaded model with one field set past the check that an assignment makes."""
    model = SUEWSConfig.from_dict(sample_with({}))
    block, name = _walk(model, path)
    vars(block)[name] = value
    return model


NULL = "value cannot be null"
THRESHOLD = "properties.land_cover.paved.ohm_threshold_summer_winter"
CHANGES = [
    ("model", None, NULL),
    ("model.control.tstep", None, NULL),
    ("sites", None, NULL),
    ("sites[0].initial_states.evetr", 7, "expected mapping or model instance, got int"),
    ("sites[0].initial_states.evetr.sdd_id", None, NULL),
    (f"sites[0].{THRESHOLD}", None, "needs a number"),
]


@pytest.mark.parametrize("path,value,words", CHANGES)
def test_a_loaded_model_is_judged_as_it_is_now(path, value, words):
    model = _changed(path, value)
    before = repr(model)

    report = validate_config(model, forcing="off")

    assert {error.yaml_path for error in report.errors} == {path}
    assert words in " ".join(error.message for error in report.errors)
    assert repr(model) == before


@pytest.mark.parametrize("path", ["sites", "model.physics"])
def test_a_loaded_model_may_hold_a_mapping_for_a_block(path):
    block, name = _walk(sample_with({}), path)

    report = validate_config(_changed(path, block[name]), forcing="off")

    assert report.is_valid, report.errors


@pytest.mark.parametrize("sites", ["loaded", "a mapping"])
@pytest.mark.parametrize(
    "profile",
    [
        "anthropogenic_emissions.heat.ahprof_24hr",
        "building_archetype.profile_metabolism",
    ],
)
def test_a_key_as_a_number_and_as_text_is_refused_in_a_loaded_model(profile, sites):
    """Both would become the same key of the file."""
    model = SUEWSConfig.from_dict(sample_with({}))
    if sites == "a mapping":
        model = _changed("sites", sample_with({})["sites"])
    block, name = _walk(model, f"sites[0].properties.{profile}.working_day")
    day = block[name] if isinstance(block, dict) else getattr(block, name)
    day[1] = 0.5
    before = repr(model)

    (error,) = validate_config(model, forcing="off").errors

    assert error.code == "profile.bad_keys"
    assert f"{profile}.working_day: Duplicate" in error.message
    assert repr(model) == before
    del day["1"]
    assert validate_config(model, forcing="off").is_valid
    assert 1 in day


@pytest.mark.parametrize(
    "mode,path", [("public", "stability"), ("dev", "stebbs.capacitance")]
)
def test_an_option_left_out_is_asked_for_until_it_is_set(mode, path):
    path = f"model.physics.{path}"
    model = SUEWSConfig.from_dict(
        sample_with({"model.physics.stebbs.enabled": mode == "dev", path: ...})
    )

    report = validate_config(model, mode=mode, forcing="off")

    assert {error.yaml_path for error in report.errors} == {path}
    block, name = _walk(model, path)
    setattr(block, name, 0 if mode == "dev" else 3)
    assert validate_config(model, mode=mode, forcing="off").is_valid


@pytest.mark.parametrize("way", ["file", "link", "link and files", "loaded"])
@pytest.mark.parametrize("check_forcing", ["on", "off"])
def test_the_forcing_file_is_looked_for_beside_the_real_file(
    way, check_forcing, short_sample_yaml_path, tmp_path, monkeypatch
):
    """The period is left to the forcing file, so a run has to find the right one."""
    config = safe_load_yaml(short_sample_yaml_path.read_text(encoding="utf-8"))
    config["model"]["control"].update(start_time=None, end_time=None)
    forcing = config["model"]["control"]["forcing"]["file"]["value"]
    real, here = tmp_path / "real", tmp_path / "here"
    real.mkdir()
    here.mkdir()
    shutil.copy(short_sample_yaml_path.with_name(forcing), real)
    (real / "site.yml").write_text(safe_dump_yaml(config), encoding="utf-8")
    (here / forcing).write_text("no forcing\n", encoding="utf-8")
    monkeypatch.chdir(here)
    source = real / "site.yml"
    if way.startswith("link"):
        source = here / "site.yml"
        source.symlink_to(real / "site.yml")
    elif way == "loaded":
        source = SUEWSConfig.from_yaml(str(source))

    report = validate_config(source, write_outputs="files" in way, forcing=check_forcing)

    assert report.is_valid, report.errors
    assert "seasonal_bounds_unavailable" not in {i.rule_id for i in report.issues}
    if check_forcing == "off":
        assert not report.readiness.forcing_checked
        assert report.verdict == "config_runnable"


# What a file leaves open in its control block, how it is checked, the checks that
# have to wait for the run, and what the user is told.
WAITING = [
    (
        ["forcing.file", "start_time", "end_time"],
        {"forcing": "off", "science_fixes": "apply"},
        {"initial_state_temperatures", "seasonal_lai_albedo", "dls_timezone_fix"},
        "run.season_unknown",
    ),
    (
        ["forcing.file"],
        {"forcing": "on", "science_fixes": "off"},
        {"forcing_data", "run_period", "restart_readiness", "backend_readiness"},
        "forcing.runtime_warning",
    ),
]


@pytest.mark.parametrize("empty,how,waiting,told", WAITING, ids=["period", "forcing"])
def test_what_only_the_run_will_know_is_no_fault(empty, how, waiting, told, tmp_path):
    source = tmp_path / "site.yml"
    config = sample_with({f"model.control.{name}": None for name in empty})
    source.write_text(safe_dump_yaml(config), encoding="utf-8")

    report = validate_config(source, **how)

    assert report.verdict == "config_runnable"
    assert told in {warning.code for warning in report.warnings}
    assert {
        record["rule_id"]: record["blocks"]
        for record in report.rule_evaluations
        if record.get("reason") == "deferred_input"
    } == dict.fromkeys(waiting, False)
