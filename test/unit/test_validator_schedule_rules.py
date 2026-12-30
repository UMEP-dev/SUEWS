"""Schedules, days of the year, outputs and observed soil: one judge everywhere.

The report, the loader and the engine handoff ask the same catalogue rules, so
each fault below is refused by all three, with the words and place of the rule.
"""

from decimal import Decimal
import warnings

from edited_sample import sample_with
import pandas as pd
import pytest

from supy import validate_config
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.core.model import OutputTimestampReference
from supy.data_model.core.type import RefValue
from supy.data_model.validation.model_judge import judge_model

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

SITE = "sites[0].properties"
IRRIGATION = f"{SITE}.irrigation"
EMISSIONS = f"{SITE}.anthropogenic_emissions"
WATERING = {
    "model.physics.water_use": "modelled",
    f"{IRRIGATION}.daywat.monday": 1,
}
CLOCK = "model.control.output.timestamp_reference"

# edits, rule, and a part of its message
REFUSED = {
    "output frequency": (
        {"model.control.output.freq": 400},
        "output_frequency_timestep",
        "must be a multiple of timestep",
    ),
    "daylight clock without its days": (
        {CLOCK: "daylight", f"{EMISSIONS}.startdls": None, f"{EMISSIONS}.enddls": None},
        "output_daylight_timezone",
        "timestamp_reference='daylight' requires",
    ),
    "half of the daylight saving": (
        {f"{EMISSIONS}.enddls": None},
        "geographic",
        "Only startdls is set while enddls is missing or null",
    ),
    "day 366 of daylight saving": (
        {
            "model.control.start_time": "2013-01-01",
            "model.control.end_time": "2013-12-31",
            f"{EMISSIONS}.enddls": 366,
        },
        "geographic",
        "between 1 and 365 for non-leap year 2013",
    ),
    "half of the irrigation season": (
        {**WATERING, f"{IRRIGATION}.ie_end": None},
        "irrigation",
        "Both ie_start and ie_end must be specified together",
    ),
    "weekday flag": (
        {**WATERING, f"{IRRIGATION}.daywat.tuesday": 2},
        "irrigation_weekday_flags",
        "got tuesday=2",
    ),
    "null weekday flag": (
        {**WATERING, f"{IRRIGATION}.daywat.tuesday": None},
        "active_scheme_nulls",
        "irrigation.daywat.tuesday is null",
    ),
    "irrigation profile": (
        {**WATERING, f"{IRRIGATION}.wuprofa_24hr.holiday": {"1": 1.0}},
        "hourly_profile_complete",
        "irrigation.wuprofa_24hr",
    ),
    "ten-minute steps": (
        {f"{SITE}.stebbs.profile_appliance.holiday": {"145": 1.0}},
        "ten_minute_profile_keys",
        "Invalid 10-minute profile key '145'",
    ),
    "observed soil without its layer": (
        {"model.physics.soil_moisture": "observed", f"{SITE}.soil_observation": None},
        "soil_observation_consistency",
        "requires soil_observation layer bounds",
    ),
}


def _change(config, edits):
    """Give the built *config* the values of *edits*, past the checks of assignment."""
    other = SUEWSConfig.model_construct(**dict(config))
    built = sample_with(edits)
    for path in edits:
        *way, name = path.replace("[", ".").replace("]", "").split(".")
        owner, raw = other, built
        for step in way:
            raw = raw[int(step)] if step.isdigit() else raw[step]
            if step.isdigit():
                owner = owner[int(step)]
            else:
                owner = owner[step] if isinstance(owner, dict) else getattr(owner, step)
        setattr(owner, name, raw[name])
    return other


@pytest.mark.parametrize("name", REFUSED)
def test_the_report_and_the_loader_refuse_with_the_words_of_one_rule(name):
    edits, rule, words = REFUSED[name]
    data = sample_with(edits)

    refused = [
        i for i in validate_config(data, mode="dev").errors if words in i.message
    ]
    assert [i.rule_id for i in refused] == [rule]

    with pytest.raises(ValueError) as error:
        SUEWSConfig.from_dict(data)
    assert words in str(error.value)


@pytest.mark.parametrize(
    "path, value, words",
    [
        ("model.control.output.freq", 400, "must be a multiple of timestep"),
        (f"{EMISSIONS}.enddls", None, "Only startdls is set while enddls is missing"),
        (f"{IRRIGATION}.ie_end", None, "must be specified together"),
        (f"{IRRIGATION}.daywat.tuesday", 2.0, "got tuesday=2"),
        (f"{IRRIGATION}.daywat.tuesday", None, "irrigation.daywat.tuesday is null"),
        (f"{IRRIGATION}.faut", 2.0, "irrigation.faut"),
        (f"{IRRIGATION}.wuprofa_24hr.holiday", {"1": 1.0}, "irrigation.wuprofa_24hr"),
    ],
)
def test_the_engine_handoff_refuses_what_was_changed_after_loading(path, value, words):
    config = SUEWSConfig.from_dict(sample_with(WATERING))
    config.validate_for_engine()

    _change(config, {**WATERING, path: value})
    with pytest.raises(ValueError, match=words):
        config.validate_for_engine()


def test_a_fault_of_the_second_site_names_that_site():
    data = sample_with({**WATERING, "sites[0].name": "north"})
    second = sample_with({
        **WATERING,
        f"{IRRIGATION}.ie_end": None,
        "sites[0].name": "south",
    })
    data["sites"].append({**second["sites"][0], "gridiv": 2})
    with pytest.raises(ValueError, match="south: Both ie_start") as error:
        SUEWSConfig.from_dict(data)
    assert "north" not in str(error.value).split("[type=")[0]


def test_two_faults_are_reported_at_once_on_loading():
    edits = {**WATERING, f"{IRRIGATION}.ie_end": None, "model.control.output.freq": 400}
    with pytest.raises(ValueError, match="must be a multiple of timestep") as error:
        SUEWSConfig.from_dict(sample_with(edits))
    assert "Both ie_start and ie_end must be specified together" in str(error.value)


def test_the_last_day_of_irrigation_waits_for_the_year_of_the_run():
    """The forcing can decide the year, so loading and the handoff leave day 366 alone."""
    year = {
        "model.control.start_time": "2013-01-01",
        "model.control.end_time": "2013-12-31",
    }
    data = sample_with({**WATERING, **year, f"{IRRIGATION}.ie_end": 366})
    SUEWSConfig.from_dict(data).validate_for_engine()

    errors = validate_config(data, mode="dev").errors
    assert [i.rule_id for i in errors] == ["irrigation"]


def test_a_zero_offset_is_a_warning_on_loading():
    with pytest.warns(UserWarning, match="uses a zero UTC offset"):
        SUEWSConfig.from_dict(sample_with({CLOCK: "local_standard_time"}))
    with warnings.catch_warnings():
        warnings.simplefilter("error")
        SUEWSConfig.from_dict(sample_with({CLOCK: "utc"}))


WATER_USE = "sites.0.properties.irrigation."
FREQ = "model.control.output.freq"


@pytest.mark.parametrize("skips_loading", [False, True])
@pytest.mark.parametrize(
    ("path", "value", "words"),
    [
        (WATER_USE + "daywat.monday", "1", "daywat.monday must be a number, got '1'"),
        (WATER_USE + "daywat.monday", [1], "daywat.monday must be a number"),
        (WATER_USE + "faut", "0.2", "faut must be a number, got '0.2'"),
        (WATER_USE + "faut", True, "faut must be a number, got True"),
        (WATER_USE + "daywat", 5, "irrigation.daywat.monday is null"),
        (FREQ, 0.5, "freq must be a whole number of seconds, got 0.5"),
        (FREQ, "x", "freq must be a whole number of seconds, got 'x'"),
        (FREQ, float("nan"), "freq must be a whole number of seconds, got nan"),
        ("model.control.output", None, "output was removed"),
        (CLOCK, None, "timestamp_reference was removed"),
    ],
)
def test_the_engine_handoff_refuses_a_value_it_cannot_read(
    path, value, words, skips_loading
):
    """The engine gets a changed value as it is; nothing converts it any more."""
    config = SUEWSConfig.from_dict(sample_with(WATERING))
    if skips_loading:
        config = SUEWSConfig.model_construct(**dict(config))
    *way, name = path.split(".")
    owner = config
    for step in way:
        owner = owner[int(step)] if step.isdigit() else getattr(owner, step)
    if value is None:
        del owner.__dict__[name]
    else:
        setattr(owner, name, value)
    with pytest.raises(ValueError) as error:
        config.validate_for_engine()
    assert words in str(error.value)


@pytest.mark.parametrize("name", ["irrigation.faut", "land_cover.grass.sfr"])
def test_a_number_in_a_mapping_is_not_a_number(name):
    """``to_df_state`` would write NaN for it."""
    config = SUEWSConfig.from_dict(sample_with(WATERING))
    owner = config.sites[0].properties
    *way, last = name.split(".")
    for step in way:
        owner = getattr(owner, step)
    setattr(owner, last, {"value": 0.2})
    with pytest.raises(ValueError, match=last):
        config.validate_for_engine()


@pytest.mark.parametrize(
    "path",
    [
        "irrigation.daywat",
        "irrigation.daywatper",
        "anthropogenic_emissions.heat.qf_a",
        "anthropogenic_emissions.heat",
    ],
)
@pytest.mark.parametrize("value", [[1.0, 0.0], {"working_day": 1.0, "monday": "x"}])
def test_only_a_block_is_a_block_also_without_loading(path, value):
    loaded = SUEWSConfig.from_dict(sample_with(WATERING))
    config = SUEWSConfig.from_df_state(loaded.to_df_state())
    owner = config.sites[0].properties
    *way, last = path.split(".")
    for step in way:
        owner = getattr(owner, step)
    setattr(owner, last, value)
    with pytest.raises(ValueError, match=f"{last}(.* is null| must be a block|.* needs a? ?number)"):
        config.validate_for_engine()


@pytest.mark.parametrize(
    "value", [pd.NaT, pd.Timestamp("2020-01-01"), RefValue(1.0), Decimal(1)]
)
def test_an_object_with_a_value_is_not_a_number_also_without_loading(value):
    loaded = SUEWSConfig.from_dict(sample_with(WATERING))
    config = SUEWSConfig.from_df_state(loaded.to_df_state())
    config.sites[0].properties.irrigation.daywat.sunday = value
    shown = "RefValue(1.0)" if isinstance(value, RefValue) else repr(value)
    with pytest.raises(ValueError) as refused:
        config.validate_for_engine()
    assert f"daywat.sunday must be a number, got {shown}" in str(refused.value)


@pytest.mark.parametrize("placeholder", ["TBD", True, [1], {"value": "TBD"}])
def test_a_placeholder_is_left_alone_at_the_site_that_does_not_irrigate(placeholder):
    data = sample_with({
        "model.physics.water_use": "modelled",
        f"{IRRIGATION}.ie_start": placeholder,
        f"{IRRIGATION}.ie_end": placeholder,
    })
    (second,) = sample_with(WATERING)["sites"]
    data["sites"].append({**second, "name": "second", "gridiv": 2})
    SUEWSConfig.from_dict(data).validate_for_engine()

    del data["sites"][0]
    data["sites"][0]["properties"]["irrigation"]["ie_start"] = placeholder
    with pytest.raises(ValueError, match="ie_start"):
        SUEWSConfig.from_dict(data)


def test_a_missing_coordinate_is_named_with_the_other_missing_fields():
    data = sample_with({f"{SITE}.lat": None, f"{SITE}.alt": None})
    with pytest.raises(ValueError, match="Required field 'lat' is missing") as error:
        SUEWSConfig.from_dict(data)
    assert "Required field 'alt' is missing" in str(error.value)


def test_a_zero_offset_is_a_warning_at_the_engine_handoff():
    config = SUEWSConfig.from_dict(sample_with({}))
    standard = OutputTimestampReference.LOCAL_STANDARD_TIME
    config.model.control.output.timestamp_reference = standard
    with pytest.warns(UserWarning, match="uses a zero UTC offset"):
        config.validate_for_engine()


def test_an_object_that_is_not_a_block_reads_as_null():
    config = SUEWSConfig.from_dict(sample_with(WATERING))
    config.sites[0].properties.irrigation.daywat = pd.NA
    messages = [f.message for f in judge_model(config, ("active_scheme_nulls",))]
    assert any("irrigation.daywat.monday is null" in message for message in messages)


def test_a_zero_offset_stays_a_warning_beside_a_refusal_of_the_same_setting():
    dls = "sites[0].properties.anthropogenic_emissions."
    edits = {CLOCK: "daylight", dls + "startdls": None, dls + "enddls": None}
    report = validate_config(sample_with(edits), mode="dev")
    said = {
        i.message: i.severity
        for i in report.issues
        if i.rule_id == "output_daylight_timezone"
    }
    assert sorted(said.values()) == ["ERROR", "WARNING"]
    (warning,) = [m for m, severity in said.items() if severity == "WARNING"]
    assert "uses a zero UTC offset" in warning
