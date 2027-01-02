"""Limits on single fields that no real site comes near (gh#3115).

These are limits of the data model, not catalogue rules, so they have no row in
the rule table of ``test_validator_rule_catalogue.py``.
"""

import copy
from importlib.resources import files
import json
import math

from edited_sample import sample_with
import pandas as pd
from pydantic import ValidationError
import pytest
from quick_yaml import read_yaml
import yaml

from supy import validate_config
from supy.data_model.core import SUEWSConfig
from supy.data_model.core.site import DectrProperties, EvetrProperties
from supy.suews_checkpoint import (
    CURRENT_CHECKPOINT_SCHEMA_VERSION,
    SUEWSCheckpoint,
)

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

SAMPLE = read_yaml(
    files("supy").joinpath("sample_data/sample_config.yml").read_text(encoding="utf-8")
)
COVER = "land_cover."
FAIBLDG = COVER + "bldgs.faibldg"
FAI = (FAIBLDG, COVER + "evetr.fai_evergreen_tree", COVER + "dectr.fai_deciduous_tree")
EXPONENTS = tuple(
    f"{COVER}{surface}.lai.lai_power.{name}"
    for surface in ("evetr", "dectr", "grass")
    for name in ("growth_lai", "growth_gdd", "senescence_lai", "senescence_sdd")
)
Z0M = "z0m_in"
VEG_TYPE = "lumps.veg_type"
AREA = "surfacearea"
HEIGHT = COVER + "bldgs.bldgh"
TSTEP = "model.control.tstep"
FREQ = "model.control.output.freq"


def _sample(changes, *, site=0):
    """Return the sample with *changes* to the properties of one site."""
    data = copy.deepcopy(SAMPLE)
    if site:
        data["sites"].append(copy.deepcopy(data["sites"][0]))
        data["sites"][1]["gridiv"] = 2
    for path, value in changes.items():
        node = data["sites"][site]["properties"]
        *parents, last = path.split(".")
        for key in parents:
            node = node[key]
        node[last] = value
    return data


def _errors(data):
    """Return the messages of the errors in *data* by path below the site."""
    report = validate_config(data, mode="public", forcing="off")
    return {
        finding["yaml_path"].split("properties.")[-1].removesuffix(".value"): finding["message"]
        for finding in report.findings
        if finding["severity"] == "ERROR"
    }


@pytest.mark.parametrize(
    "changes",
    [
        pytest.param({}, id="packaged-sample"),
        pytest.param({FAI[1]: 0}, id="evergreen-without-frontal-area"),
        pytest.param({Z0M: 5}, id="roughness-above-limit"),
        pytest.param({FAIBLDG: 10}, id="buildings-at-limit"),
        pytest.param(dict.fromkeys(FAI, 10.0), id="all-frontal-areas-at-limit"),
        pytest.param(dict.fromkeys(EXPONENTS, 10.0), id="exponents-at-upper-limit"),
        pytest.param(dict.fromkeys(EXPONENTS, 0.0), id="exponents-zero"),
        pytest.param({EXPONENTS[8]: -10.0}, id="grass-growth-at-lower-limit"),
        pytest.param({Z0M: 0.000001}, id="roughness-at-limit"),
        pytest.param({VEG_TYPE: 1}, id="vegetated-area"),
        pytest.param({VEG_TYPE: 2}, id="irrigated-area"),
        pytest.param({AREA: 1}, id="site-area-at-limit"),
        pytest.param({AREA: 10000}, id="site-of-one-hectare"),
        pytest.param({HEIGHT: 1000, "z": 1750}, id="height-at-limit"),
    ],
)
def test_values_within_the_limits_pass(changes):
    limited = {*FAI, *EXPONENTS, Z0M, VEG_TYPE, AREA, HEIGHT}
    assert limited.isdisjoint(_errors(_sample(changes)))


@pytest.mark.parametrize("path", [FAIBLDG, EXPONENTS[8], Z0M, AREA, HEIGHT])
def test_a_missing_value_is_left_to_its_own_check(path):
    assert "Input should be" not in _errors(_sample({path: None}))[path]


@pytest.mark.parametrize(
    ("path", "value", "facts"),
    [
        (FAIBLDG, 1000000, ("1000000", "10")),
        (FAIBLDG, 10.001, ("10.001", "10")),
        (FAIBLDG, math.inf, ("faibldg",)),
        (FAI[2], 1000000, ("1000000", "10")),
        (FAI[2], -0.1, ("-0.1",)),
        (FAI[1], 11.0, ("11.0", "10")),
        (FAI[1], -0.1, ("-0.1", "equal to 0")),
        (EXPONENTS[8], 500, ("500", "10")),
        (EXPONENTS[10], -500, ("-500", "-10")),
        (EXPONENTS[8], -math.inf, ("-inf", "-10")),
        (EXPONENTS[3], 10.01, ("10.01", "10")),
        (EXPONENTS[5], -10.01, ("-10.01", "-10")),
        (Z0M, 1.0e-300, ("1e-300", "0.000001")),
        (Z0M, 9.99e-7, ("9.99e-07", "0.000001")),
        (Z0M, 1e-10, ("1e-10", "0.000001")),
        (Z0M, 0, ("got 0", "0.000001")),
        (Z0M, -0.1, ("-0.1", "0.000001")),
        (VEG_TYPE, 3, ("got 3", "2")),
        (VEG_TYPE, 0, ("got 0", "1")),
        (VEG_TYPE, -1, ("got -1", "1")),
        (VEG_TYPE, 1.5, ("integer",)),
        (AREA, 0.000001, ("1e-06", "equal to 1")),
        (AREA, 0.999, ("0.999", "equal to 1")),
        (AREA, 0, ("got 0", "equal to 1")),
        (AREA, -1, ("got -1", "equal to 1")),
        (HEIGHT, 30000, ("got 30000", "equal to 1000")),
        (HEIGHT, 1000.1, ("got 1000.1", "equal to 1000")),
    ],
)
@pytest.mark.parametrize("wrapped", [False, True], ids=["bare", "refvalue"])
def test_values_outside_the_limits_are_refused(path, value, facts, wrapped):
    errors = _errors(_sample({path: {"value": value} if wrapped else value}))
    assert path in errors
    for fact in facts:
        assert fact in errors[path]


def test_limit_holds_on_a_surface_without_cover():
    share = SAMPLE["sites"][0]["properties"]["land_cover"]
    paved = share["paved"]["sfr"]["value"] + share["bldgs"]["sfr"]["value"]
    changes = {FAIBLDG: 50, COVER + "bldgs.sfr": 0.0, COVER + "paved.sfr": paved}
    assert "got 50" in _errors(_sample(changes))[FAIBLDG]


def test_limit_holds_on_every_site():
    data = _sample({FAIBLDG: 50, EXPONENTS[0]: 11}, site=1)
    with pytest.raises(ValueError, match="got 50") as refused:
        SUEWSConfig.from_dict(data)
    assert "sites[gridiv=2].properties.land_cover.bldgs.faibldg" in str(refused.value)
    assert "got 11" in str(refused.value)


def test_smallest_site_area_holds_very_tall_buildings():
    data = _sample({AREA: 1, COVER + "bldgs.bldgh": 800, "z": 1300})
    data["model"]["physics"]["frontal_area_index"] = "modelled"
    assert _errors(data) == {}


@pytest.mark.parametrize("surface", ["evetr", "dectr", "grass"])
@pytest.mark.parametrize(
    ("lai", "facts"),
    [
        (0, ()),
        (20, ()),
        (6, ()),
        (-1, ("got -1", "equal to 0")),
        (-0.01, ("got -0.01", "equal to 0")),
        (20.1, ("got 20.1", "equal to 20")),
        (1e40, ("equal to 20",)),
    ],
)
def test_starting_leaf_area(surface, lai, facts):
    """The limits do not depend on ``lai_max`` or the exponents (#3342)."""
    data = _sample({
        f"{COVER}{surface}.lai.lai_power.{name}": 0.03
        for name in ("growth_lai", "senescence_lai")
    })
    data["sites"][0]["initial_states"][surface]["lai_id"] = {"value": lai}
    path = f"sites[0].initial_states.{surface}.lai_id"
    message = _errors(data).get(path, "")
    assert bool(message) is bool(facts)
    for fact in facts:
        assert fact in message


def test_negative_starting_leaf_area_with_the_exponents_of_the_sample():
    """The failing example of #3342 as written."""
    data = _sample({})
    data["sites"][0]["initial_states"]["grass"]["lai_id"]["value"] = -1
    assert "equal to 0" in _errors(data)["sites[0].initial_states.grass.lai_id"]


def test_site_area_is_named_on_the_site_that_is_too_small():
    errors = validate_config(
        _sample({AREA: 0.5}, site=1), mode="public", forcing="off"
    ).errors
    assert [i.yaml_path for i in errors] == ["sites[1].properties.surfacearea"]


@pytest.mark.parametrize(
    ("cover", "fai_method", "kept"),
    [(0.0, 0, False), (0.05, 1, False), (0.05, 0, True)],
    ids=["no-trees", "modelled", "observed"],
)
@pytest.mark.parametrize(("surface", "column"), [(2, "faievetree"), (3, "faidectree")])
def test_a_state_keeps_only_a_missing_frontal_area_that_is_read(
    surface, column, cover, fai_method, kept
):
    """The check refuses a -999 the model reads; others must not stop a run."""
    df_state = SUEWSConfig.from_dict(copy.deepcopy(SAMPLE)).to_df_state()
    df_state[column, "0"] = -999.0
    df_state["sfr_surf", f"({surface},)"] = cover
    df_state["faimethod", "0"] = fai_method
    trees = {2: EvetrProperties, 3: DectrProperties}[surface]
    properties = trees.from_df_state(df_state, df_state.index[0])
    field = {2: "fai_evergreen_tree", 3: "fai_deciduous_tree"}[surface]
    assert getattr(properties, field).value == pytest.approx(-999 if kept else 1)


@pytest.mark.parametrize(
    ("step", "others"),
    [
        (300, {}),
        (1, {}),
        (3600, {}),
        (..., {}),
        ("300", {}),
        ({"value": 1}, {}),
        ({"value": 300.0, "ref": {"desc": "run plan"}}, {}),
        (7200, {FREQ: 7200}),
    ],
)
def test_a_positive_time_step_that_fits_the_output_passes(step, others):
    assert not validate_config(sample_with({TSTEP: step, **others})).errors


@pytest.mark.parametrize(
    ("step", "others"),
    [
        (-300, {}),
        (0, {}),
        (-7, {}),
        ({"value": -300}, {}),
        (-1, {}),
        (0.0, {}),
        (False, {}),
        ("-300", {}),
        ({"value": -7, "ref": {"desc": "run plan"}}, {}),
        (-300, {FREQ: 1000}),
        (0, {"sites": [SAMPLE["sites"][0], {**SAMPLE["sites"][0], "gridiv": 2}]}),
    ],
)
def test_a_time_step_that_is_not_positive_is_the_one_fault(step, others):
    """The output interval, which must fit the time step, is not blamed (gh#3365)."""
    (error,) = validate_config(sample_with({TSTEP: step, **others})).errors
    assert error.yaml_path == TSTEP
    assert "greater than 0" in error.message
    assert str(step["value"] if isinstance(step, dict) else step) in error.message


def test_a_wrong_output_interval_is_reported_beside_a_wrong_time_step():
    errors = validate_config(sample_with({TSTEP: 0, FREQ: 0})).errors
    assert sorted(error.yaml_path for error in errors) == [FREQ, TSTEP]


def _with_forcing(folder, changes, minutes=(60,), **options):
    """Check the sample with *changes* and two days of forcing at each interval."""
    table = pd.read_csv(
        files("supy") / "sample_data" / "Kc_2012_data_60.txt", sep=r"\s+"
    )
    begin, names = pd.Timestamp("2012-01-01"), []
    for step in minutes:
        end = begin + pd.Timedelta(days=2)
        times = pd.date_range(begin, end, freq=f"{step}min", inclusive="right")
        rows = table.iloc[[0] * len(times)].copy()
        rows["iy"], rows["id"] = times.year, times.dayofyear
        rows["it"], rows["imin"] = times.hour, times.minute
        names.append(f"{begin:%m%d}.txt")
        rows.to_csv(folder / names[-1], sep=" ", index=False)
        begin = end
    last_day = begin - pd.Timedelta(days=1)
    edits = {
        "model.control.start_time": "2012-01-01",
        "model.control.end_time": f"{last_day:%Y-%m-%d}",
        "model.control.forcing.file": names,
        **changes,
    }
    path = folder / "site.yml"
    path.write_text(yaml.safe_dump(sample_with(edits)), encoding="utf-8")
    return validate_config(path, **{"forcing": "on", **options})


@pytest.mark.parametrize("minutes", [[60], [30, 60]])
def test_forcing_that_fits_the_time_step_passes(tmp_path, minutes):
    assert not _with_forcing(tmp_path, {}, minutes).errors


@pytest.mark.parametrize(
    ("step", "minutes"),
    [
        *((step, [60]) for step in (-300, 0, -7, {"value": -300}, "-300")),
        (-360, [6]),
        (0, [12]),
        (-60, [1]),
        (-300, [30, 60]),
    ],
)
def test_the_forcing_is_not_blamed_for_the_time_step(tmp_path, step, minutes):
    """No other time step stands in for it, which the forcing might not fit."""
    (error,) = _with_forcing(tmp_path, {TSTEP: step}, minutes).errors
    assert error.yaml_path == TSTEP


@pytest.mark.parametrize(
    ("step", "fault", "forcing", "period"),
    [
        (300, "timestep 60 s does not match", "off", "not_applicable"),
        (300, "timestep 60 s does not match", "on", "completed"),
        (-60, "greater than 0", "off", "not_applicable"),
        (-60, "greater than 0", "on", "blocked"),
    ],
)
def test_a_saved_state_is_not_blamed_for_the_time_step(
    tmp_path, step, fault, forcing, period
):
    saved = SUEWSCheckpoint(
        checkpoint_schema_version=CURRENT_CHECKPOINT_SCHEMA_VERSION,
        last_timestamp="2012-01-01T00:00:00",
        grid_states={1: json.dumps({"state": {}, "timer": {"tstep": 60}})},
    )
    options = {"forcing": forcing, "checkpoint": saved}
    report = _with_forcing(tmp_path, {TSTEP: step}, **options)
    assert report.errors
    assert all(fault in error.message for error in report.errors)
    records = {record["rule_id"]: record for record in report.rule_evaluations}
    assert records["run_period"]["status"] == period


@pytest.mark.parametrize(("step", "first"), [(1.5, "01:00:00"), (True, "00:00:01")])
def test_the_forcing_is_checked_at_the_step_that_the_model_reads(tmp_path, step, first):
    """The model reads ``true`` as 1. A fraction is no step: the rows stay hourly."""
    late = {TSTEP: step, "model.control.end_time": "2013-06-30"}
    messages = [error.message for error in _with_forcing(tmp_path, late).errors]
    assert any(f"forcing rows 2012-01-01 {first} to" in text for text in messages)


@pytest.mark.parametrize(
    ("end", "fault", "minutes"),
    [
        ("2013-06-30", "Forcing does not cover", [60]),
        ("2011-12-31", "end_time", [60]),
        ("2011-12-31", "end_time", [30, 60]),
    ],
)
def test_a_wrong_time_step_does_not_hide_other_faults(tmp_path, end, fault, minutes):
    changes = {TSTEP: 0, "model.control.end_time": end}
    changes["sites[0].properties.lat.value"] = 200
    report = _with_forcing(tmp_path, changes, minutes)
    found = [error.message for error in report.errors]
    for part in ("greater than 0", fault, "Latitude"):
        assert sum(part in message for message in found) == 1, found
    assert len(found) == 3


@pytest.mark.parametrize(
    ("step", "place"),
    [
        (None, TSTEP),
        (-0.5, TSTEP),
        ({"value": 1.5}, TSTEP),
        ("5min", TSTEP),
        (7, FREQ),
        (7200, FREQ),
    ],
)
def test_another_fault_of_the_time_step_is_told_as_such(step, place):
    errors = validate_config(sample_with({TSTEP: step})).errors
    assert {error.yaml_path.removesuffix(".value") for error in errors} == {place}
    assert not any("greater than 0" in error.message for error in errors)


@pytest.mark.parametrize("step", [-300, 0, -7])
def test_a_loaded_configuration_refuses_a_time_step_that_is_not_positive(step):
    """A number changed inside its wrapper is refused at its first use."""
    config = SUEWSConfig.model_validate(sample_with({TSTEP: {"value": 300}}))
    with pytest.raises(ValidationError, match="greater than 0"):
        config.model.control.tstep = step
    config.model.control.tstep.value = step
    with pytest.raises(ValueError, match="greater than 0") as refusal:
        config.to_df_state()
    assert "multiple of timestep" not in str(refusal.value)
