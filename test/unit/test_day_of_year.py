"""The four fields that hold a day of the year, a whole number from 1 to 366 (gh#2101).

Irrigation (``ie_start``, ``ie_end``) and daylight saving (``startdls``, ``enddls``)
begin and end on such a day. Tested here: what counts as a day, how "no day" may be
written, and what an upgrade makes of the numbers in older files. The rules on a pair of
days are rows of ``test_validator_rule_catalogue.py``, ``test_validator_rule_limits.py``
and ``test_validator_schedule_rules.py``.
"""

import copy
import warnings

from click.testing import CliRunner
from edited_sample import place, sample_with
from jsonschema import Draft202012Validator
import numpy as np
import pytest
import yaml

from supy import validate_config
from supy.cmd.suews_cli import cli
from supy.data_model.configuration.migration import SchemaMigrator
from supy.data_model.configuration.publisher import generate_json_schema
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.core.human_activity import AnthropogenicEmissions, IrrigationParams
from supy.data_model.core.type import RefValue
from supy.data_model.validation.rules.hard_invariants import (
    check_dls_doy_pair,
    check_irrigation_doy_pair,
)
from supy.util.converter.yaml_upgrade import SoilMigrationContext, YamlUpgradeError

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID", "C-MIGRATE", "C-ROUNDTRIP", "C-SCHEMA"),
]

SITE = "sites[0].properties"
FIELDS = {
    "ie_start": (IrrigationParams, f"{SITE}.irrigation.ie_start"),
    "ie_end": (IrrigationParams, f"{SITE}.irrigation.ie_end"),
    "startdls": (AnthropogenicEmissions, f"{SITE}.anthropogenic_emissions.startdls"),
    "enddls": (AnthropogenicEmissions, f"{SITE}.anthropogenic_emissions.enddls"),
}
START = FIELDS["startdls"][1]
WATERING = {
    "model.physics.water_use": "modelled",
    f"{SITE}.irrigation.daywat.monday": 1,
}
REF = {"desc": "no day"}
# The ways to write that there is no day, and what is loaded.
NO_DAY = {
    "null": (None, None),
    "empty": ({}, None),
    "reference only": ({"ref": REF}, REF),
    "null with a reference": ({"value": None, "ref": REF}, REF),
}


def _whole(value):
    """The day in *value*, bare or wrapped, which must be an ``int``."""
    day = value.value if isinstance(value, RefValue) else value
    assert type(day) is int
    return day


# ---------------------------------------------------------------------------
# What counts as a day
# ---------------------------------------------------------------------------

DAYS = [
    (1, 1),
    (366, 366),
    (1.0, 1),
    (366.0, 366),
    (np.int64(250), 250),
    (np.float64(91.0), 91),
    ("91", 91),
]
NOT_DAYS = [
    (20.5, "fractional value 20.5"),
    (np.float64(20.5), "fractional value 20.5"),
    (True, "boolean True"),
    (False, "boolean False"),
    (np.bool_(True), "boolean True"),
    (float("nan"), "finite integer day of year"),
    (float("inf"), "finite integer day of year"),
    (float("-inf"), "finite integer day of year"),
    ("20.5", "string '20.5'"),
    ("abc", "string 'abc'"),
    ("", "string ''"),
    ("+91", "string '+91'"),
    ([91], "got list"),
]
OUTSIDE = [0, 0.0, -1, "-1", 367, 367.0, 999]


@pytest.mark.parametrize("written, day", DAYS)
def test_a_whole_number_is_a_day(written, day):
    assert _whole(AnthropogenicEmissions(startdls=written).startdls) == day


@pytest.mark.parametrize("written, words", NOT_DAYS)
def test_what_is_no_whole_number_is_refused(written, words):
    with pytest.raises(ValueError, match=r"startdls must be a.* integer") as error:
        AnthropogenicEmissions(startdls=written)
    assert words in str(error.value)
    assert "between 1 and 366" in str(error.value)

    # The rules read files that no model has read.
    for field, (violations, *_) in {
        "anthropogenic_emissions.startdls": check_dls_doy_pair(written, 303),
        "anthropogenic_emissions.enddls": check_dls_doy_pair(86, written),
        "irrigation.ie_start": check_irrigation_doy_pair(written, 250),
        "irrigation.ie_end": check_irrigation_doy_pair(120, written),
    }.items():
        (violation,) = violations
        assert (violation.path or violation.parameter) == field
        assert "integer day of year" in violation.message


def test_a_mapping_that_holds_something_else_is_refused():
    report = validate_config(sample_with({START: {"unexpected": 1}}))
    assert START in {issue.yaml_path for issue in report.errors}


@pytest.mark.parametrize("written", OUTSIDE)
def test_a_day_outside_the_year_is_refused(written):
    with pytest.raises(ValueError, match=r"than or equal to (1|366)"):
        AnthropogenicEmissions(startdls=written)


@pytest.mark.parametrize(
    ("check", "fields", "ending", "advice"),
    [
        (
            check_dls_doy_pair,
            ("anthropogenic_emissions.startdls", "anthropogenic_emissions.enddls"),
            ".",
            "Set an integer day of year between 1 and {last}, or omit both startdls "
            "and enddls to disable daylight saving",
        ),
        (
            check_irrigation_doy_pair,
            ("irrigation.ie_start", "irrigation.ie_end"),
            ", or null/None to disable irrigation",
            "Valid range: 1-{last}, or null/None to disable",
        ),
    ],
    ids=["daylight saving", "irrigation"],
)
def test_a_refused_pair_of_days_names_the_year(check, fields, ending, advice):
    for year, last, words in (
        (2012, 366, " for leap year 2012"),
        (2013, 365, " for non-leap year 2013"),
        (None, 366, ""),
    ):
        violations, *_ = check(0, last + 1, model_year=year)
        assert [
            (each.path or each.parameter, each.message, each.suggested_value)
            for each in violations
        ] == [
            (
                field,
                f"{field.partition('.')[2]}={day} is invalid. Must be an integer day "
                f"of year between 1 and {last}{words}{ending}",
                advice.format(last=last),
            )
            for field, day in zip(fields, (0, last + 1), strict=True)
        ]


@pytest.mark.parametrize("field", FIELDS)
def test_each_field_holds_a_day_in_every_spelling(field):
    model, _ = FIELDS[field]
    for spelling in (lambda x: x, lambda x: {"value": x}, RefValue):
        block = model(**{field: spelling(91.0)})
        assert _whole(getattr(block, field)) == 91
        with warnings.catch_warnings():
            warnings.simplefilter("error")  # pydantic warns about a wrong type
            written = block.model_dump(mode="json")[field]
        assert _whole(written["value"] if isinstance(written, dict) else written) == 91

        for wrong in (20.5, True, 0, 367):
            with pytest.raises(ValueError, match=field):
                model(**{field: spelling(wrong)})


def test_a_day_given_after_loading_is_checked_as_well():
    config = SUEWSConfig.from_dict(sample_with(WATERING))
    irrigation = config.sites[0].properties.irrigation
    emissions = config.sites[0].properties.anthropogenic_emissions

    irrigation.ie_start = RefValue(91.0)
    assert _whole(irrigation.ie_start) == 91
    for block, name in (
        (irrigation, "ie_start"),
        (irrigation, "ie_end"),
        (emissions, "startdls"),
        (emissions, "enddls"),
    ):
        for day in (1, 366, 86.0):
            getattr(block, name).value = day
            assert _whole(getattr(block, name)) == day
        # A copy keeps the check.
        for day in (getattr(block, name), copy.deepcopy(getattr(block, name))):
            for wrong, words in (
                (True, "boolean"),
                (np.bool_(True), "boolean"),
                (20.5, "integer day of year"),
                (0, "between 1 and 366"),
                (367, "between 1 and 366"),
            ):
                with pytest.raises(ValueError, match=f"{name}.*{words}"):
                    day.value = wrong
                with pytest.raises(ValueError, match=f"{name}.*{words}"):
                    setattr(block, name, wrong)
        assert _whole(getattr(block, name)) == 86


@pytest.mark.parametrize("field", FIELDS)
def test_the_engine_handoff_refuses_a_day_put_in_past_the_checks(field):
    config = SUEWSConfig.from_dict(sample_with(WATERING))
    section = FIELDS[field][1].split(".")[2]
    block = getattr(config.sites[0].properties, section)
    for wrong, words in (
        (0, "between 1 and 366"),
        (367, "between 1 and 366"),
        (20.5, "integer day of year"),
        (True, "boolean"),
    ):
        getattr(block, field).__dict__["value"] = wrong
        with pytest.raises(ValueError, match=rf"{section}\.{field}.*{words}"):
            config.validate_for_engine()
    block.__dict__[field] = 20.5  # The same without the wrapper.
    with pytest.raises(ValueError, match=rf"{section}\.{field}.*integer day of year"):
        config.validate_for_engine()


def test_the_state_table_holds_zero_for_no_day():
    for model, start, end in (
        (IrrigationParams, "ie_start", "ie_end"),
        (AnthropogenicEmissions, "startdls", "enddls"),
    ):
        table = model(**{start: None, end: None}).to_df_state(grid_id=1)
        assert (table.loc[1, (start, "0")], table.loc[1, (end, "0")]) == (0, 0)
        back = model.from_df_state(table, grid_id=1)
        assert (getattr(back, start), getattr(back, end)) == (None, None)

        table = model(**{start: 91, end: 250}).to_df_state(grid_id=1).astype(float)
        back = model.from_df_state(table, grid_id=1)
        assert [_whole(getattr(back, name)) for name in (start, end)] == [91, 250]

        table.loc[1, (start, "0")] = 20.5
        with pytest.raises(ValueError, match="integer day of year"):
            model.from_df_state(table, grid_id=1)


def test_the_published_schema_asks_for_a_day():
    defs = generate_json_schema()["$defs"]
    for name, (model, _) in FIELDS.items():
        entry = defs[model.__name__]["properties"][name]
        assert "integer day of year (1-366)" in entry["description"].lower()
        check = Draft202012Validator({"$defs": defs, **entry})
        for day in (1, 366, None):
            assert check.is_valid(day)
            assert check.is_valid({"value": day})
            assert check.is_valid({"value": day, "ref": REF})
        assert check.is_valid({})
        assert check.is_valid({"ref": REF})
        for wrong in (0, -1, 367, 20.5, True, False, "86"):
            assert not check.is_valid(wrong)
            assert not check.is_valid({"value": wrong})
        assert not check.is_valid({"unexpected": 1})
        assert not check.is_valid({"value": 86, "unexpected": 1})


# ---------------------------------------------------------------------------
# No day
# ---------------------------------------------------------------------------


def _assert_left_alone(source, **options):
    """The days in *source* are neither refused nor changed, nor is a change announced."""
    report = validate_config(source, science_fixes="apply", **options)
    assert not report.errors
    touched = [i.yaml_path or "" for i in (*report.applied_fixes, *report.suggestions)]
    assert not [path for path in touched if path.endswith(tuple(FIELDS))]
    assert "calculated" not in " ".join(i.message for i in report.issues)


@pytest.mark.parametrize("name", NO_DAY)
def test_no_day_stays_no_day(name, tmp_path):
    """A field without a day is neither refused nor filled in, and keeps its reference."""
    written, reference = NO_DAY[name]
    data = sample_with({path: written for _, path in FIELDS.values()})
    given, updated = tmp_path / "config.yml", tmp_path / "updated_config.yml"
    given.write_text(yaml.safe_dump(data), encoding="utf-8")
    _assert_left_alone(given, write_outputs=True)

    # The file that the validator hands back has each field as it was written.
    blocks = yaml.safe_load(updated.read_text(encoding="utf-8"))["sites"][0]
    for field, (_, path) in FIELDS.items():
        assert blocks["properties"][path.split(".")[2]][field] == written

    for water_use in ("modelled", "observed"):  # Only the first reads irrigation days.
        data["model"]["physics"]["water_use"] = water_use
        properties = SUEWSConfig.from_dict(data).sites[0].properties
        for field in FIELDS:
            block = getattr(properties, FIELDS[field][1].split(".")[2])
            for _ in range(2):
                value = getattr(block, field)
                if reference is None:
                    assert value is None
                else:
                    assert (value.value, value.ref.desc) == (None, reference["desc"])
                setattr(block, field, copy.deepcopy(written))  # The same after loading.


def test_a_day_left_out_beside_one_without_a_day_is_no_half_pair():
    written = [form for form, _ in NO_DAY.values()]
    for pair in ((..., ...), (..., {}), *((form, ...) for form in written)):
        end = FIELDS["enddls"][1]
        _assert_left_alone(sample_with(dict(zip((START, end), pair, strict=True))))


def test_the_convert_command_refuses_a_fraction_and_keeps_a_reference(tmp_path):
    """It writes no file in the first case, and one that loads in the second."""
    given, made = tmp_path / "given.yml", tmp_path / "made.yml"

    def convert(start, end):
        data = sample_with({START: start, FIELDS["enddls"][1]: end})
        given.write_text(yaml.safe_dump(data), encoding="utf-8")
        return CliRunner().invoke(cli, ["convert", "-i", str(given), "-o", str(made)])

    result = convert(20.5, 303)
    assert result.exit_code != 0
    assert "startdls must be an integer day of year" in result.output
    assert not made.exists()

    result = convert({"ref": REF}, {})
    assert result.exit_code == 0, result.output
    emissions = SUEWSConfig.from_yaml(made).sites[0].properties.anthropogenic_emissions
    assert (emissions.startdls.value, emissions.startdls.ref.desc) == (None, "no day")
    assert emissions.enddls is None


# ---------------------------------------------------------------------------
# Older files
# ---------------------------------------------------------------------------

MIGRATOR = SchemaMigrator()
SURFACES = ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil")
LAYER = {"soil_depth": 200.0, "soil_store_capacity": 80.0, "soil_field_capacity": 0.6}
# Observed soil moisture as dev8 wrote it: an upgrade from there checks the whole file.
OBSERVED_SOIL = {
    "model.physics.soil_moisture": ...,
    "model.physics.soil_moisture_deficit": 1,
    f"{SITE}.soil_observation": {
        "depth": 200.0,
        "bulk_density": 1.25,
        "soil_not_rocks": 0.8,
    },
    **{
        f"{SITE}.land_cover.{surface}.{name}": value
        for surface in SURFACES
        for name, value in LAYER.items()
    },
}
SOIL = SoilMigrationContext(
    layer_bounds={0: (0, 0.2)},
    original_method=1,
    forcing_manifest={
        "completed": True,
        "original_method": 1,
        "source_unit": "m3 m-3",
        "input_sha256": "a" * 64,
        "output_sha256": "b" * 64,
    },
)


def _of(version, edits, year=2012):
    dates = {
        "model.control.start_time": f"{year}-01-01",
        "model.control.end_time": f"{year}-12-31",
    }
    return sample_with({**dates, **edits, "schema_version": f"2026.6.{version}"})


def _at(data, path):
    owner, name = place(data, path)
    return owner[name]


def _upgraded(data, version, context=None):
    return MIGRATOR.migrate(
        data, to_version=f"2026.6.{version}", migration_context=context
    )


def test_an_upgrade_makes_whole_numbers_days():
    """Bare and wrapped days stand side by side here, and each keeps its form."""
    days = {
        "ie_start": (120.0, 120),
        "ie_end": ("250", 250),
        "startdls": (86.0, 86),
        "enddls": (303.0, 303),
    }
    for wrapped in (("ie_start", "startdls"), ("ie_end", "enddls")):
        edits = {
            FIELDS[field][1]: {"value": old, "ref": REF} if field in wrapped else old
            for field, (old, _) in days.items()
        }
        data = _of("dev16", edits)
        for version in ("dev17", None):
            new = _upgraded(data, version) if version else MIGRATOR.migrate(data)
            for field, (_, day) in days.items():
                value = _at(new, FIELDS[field][1])
                if field in wrapped:
                    assert value["ref"] == REF
                    value = value["value"]
                assert _whole(value) == day


@pytest.mark.parametrize("name", NO_DAY)
def test_an_upgrade_leaves_no_day_alone(name):
    written, _ = NO_DAY[name]
    data = _of("dev16", {path: written for _, path in FIELDS.values()})
    new = MIGRATOR.migrate(data)
    for _, path in FIELDS.values():
        assert _at(new, path) == written


@pytest.mark.parametrize(
    "field, year, written, words",
    [
        ("startdls", 2012, 86.5, "fractional"),
        ("ie_end", 2012, 367, "between 1 and 366"),
        ("ie_start", 2012, 0, "between 1 and 366"),
        ("enddls", 2012, 367, "between 1 and 366"),
        ("startdls", 2013, 366, "between 1 and 365"),
        ("enddls", 2013, 366, "between 1 and 365"),
        ("ie_start", 2012, True, "boolean"),
        ("ie_start", 2012, "20.5", "string"),
    ],
)
def test_an_upgrade_refuses_what_is_no_day(field, year, written, words):
    for value in (written, {"value": written}):
        for source in ("dev16", "dev17"):
            data = _of(source, {FIELDS[field][1]: value}, year)
            with pytest.raises(YamlUpgradeError, match=f"{field}.*{words}"):
                _upgraded(data, "dev17")


def test_the_last_day_of_a_common_year_may_irrigate():
    data = _of("dev16", {START: 85.0, FIELDS["ie_end"][1]: 366}, 2013)
    new = _upgraded(data, "dev17")
    assert (_at(new, START), _at(new, FIELDS["ie_end"][1])) == (85, 366)


# Before dev17 a day was any number: for daylight saving within the year, for irrigation
# without a limit.
KEPT = [
    (2012, {"startdls": 86.5, "enddls": "303.0", "ie_start": 0, "ie_end": 367}),
    (2012, {"startdls": "8.6e1", "enddls": {"value": "+303", "ref": REF}}),
    (2012, {"startdls": True, "ie_start": False, "ie_end": "367"}),
    (2013, {"startdls": 364.5, "ie_start": 20.5}),
]


@pytest.mark.parametrize("year, days", KEPT)
def test_an_upgrade_to_an_older_version_keeps_what_that_version_allowed(year, days):
    edits = {FIELDS[field][1]: day for field, day in days.items()}
    old = _of("dev8", {**OBSERVED_SOIL, **edits}, year)
    for version in ("dev9", "dev16"):
        new = _upgraded(old, version, SOIL)
        assert new["schema_version"] == f"2026.6.{version}"
        assert {path: _at(new, path) for path in edits} == edits
    with pytest.raises(YamlUpgradeError, match=r"must be an integer|out-of-range"):
        _upgraded(old, "dev17", SOIL)


@pytest.mark.parametrize(
    "year, written",
    [
        *((2012, day) for day in (0, -5, 367, 366.5, float("nan"), False, "0", "367")),
        *((2013, day) for day in (365.5, 366, "366", {"value": "365.5"})),
    ],
)
def test_an_upgrade_to_an_older_version_refuses_what_that_version_refused(
    year, written
):
    old = _of("dev8", {**OBSERVED_SOIL, START: written}, year)
    for version in ("dev9", "dev16"):
        with pytest.raises((ValueError, YamlUpgradeError), match="startdls"):
            _upgraded(old, version, SOIL)


def test_the_published_schema_of_dev16_asks_for_a_number():
    old, new = (
        generate_json_schema(f"2026.6.{v}")["$defs"] for v in ("dev16", "dev17")
    )
    for name, (model, _) in FIELDS.items():
        entries = [defs[model.__name__]["properties"][name] for defs in (old, new)]
        checks = [
            Draft202012Validator({"$defs": defs, **entry})
            for defs, entry in zip((old, new), entries)
        ]
        for written in (86.5, {"value": 86.5}):
            assert [check.is_valid(written) for check in checks] == [True, False]
        assert [check.is_valid("86") for check in checks] == [False, False]
        assert ["RefValue_float_" in str(entry) for entry in entries] == [True, False]
