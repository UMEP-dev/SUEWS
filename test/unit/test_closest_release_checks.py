"""The other checks still run on a file that fits no release (gh#3116)."""

from copy import deepcopy
from functools import cache
from pathlib import Path
import re

from click.testing import CliRunner
import pytest
from quick_yaml import read_yaml
import yaml

from supy.cmd.suews_cli import cli
from supy.data_model.configuration.departures import Departure, path_text
from supy.data_model.validation import engine
from supy.data_model.validation.closest_release import (
    OlderFields,
    read_as_closest_release,
)
from supy.data_model.validation.engine import validate_config
from supy.util.converter.yaml_upgrade import NoReleaseFitsError, to_current_schema

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-MIGRATE", "C-ERROR")]
FIXTURES = Path(__file__).resolve().parents[1] / "fixtures" / "release_configs"
LABELS = {
    "2025.10.15": "0.1",
    "2025.11.20": "0.1",
    "2026.1.28": "2025.12",
    "2026.4.3": "2025.12",
    "2026.6.5": "2026.5",
}
JUNE = "2026.6.5"
CONTROL = ("model", "control")
PHYSICS = ("model", "physics")
PROPERTIES = ("sites", 0, "properties")
LAND_COVER = (*PROPERTIES, "land_cover")
NOT_A_SCHEME = ((*PHYSICS, "net_radiation"), {"value": "not_a_scheme"})
FRACTIONS = ((*LAND_COVER, "paved", "sfr"), {"value": 0.9})
FRACTION_SUM = ("land_cover.fraction_sum", "sites[0].properties.land_cover.paved.sfr")


@cache
def _saved(release):
    return read_yaml((FIXTURES / f"{release}.yml").read_text(encoding="utf-8"))


def _file(*entries, release=JUNE):
    """Return the saved file of a release with some entries set, under its label."""
    document = {**deepcopy(_saved(release)), "schema_version": LABELS[release]}
    for path, value in entries:
        node = document
        for step in path[:-1]:
            node = node[step]
        node[path[-1]] = value
    return document


def _renamed(path, name, *entries, release=JUNE):
    """Return a saved file with one field misspelt as *name*."""
    document = _file(*entries, release=release)
    node = document
    for step in path[:-1]:
        node = node[step]
    node[name] = node.pop(path[-1])
    return document


def _check(document, **options):
    return validate_config(document, **{"mode": "public", "forcing": "off", **options})


def _errors(report):
    return [(issue.code, issue.yaml_path) for issue in report.errors]


def _held(report):
    """Map each rule held back by a faulty field to the fields it waits for."""
    return {
        record["rule_id"]: set(record["blocked_by"])
        for phase in report.phases
        for record in phase.rule_evaluations
        if record["status"] == "blocked" and record.get("blocked_by")
    }


def _assert_not_run(report):
    assert "The other checks were not run on this file." in report.errors[0].message
    assert {issue.rule_id for phase in report.phases for issue in phase.issues} == {
        "schema_version"
    }


@pytest.mark.parametrize("source", ["file", "mapping"])
def test_a_scheme_name_does_not_hide_the_land_cover_sum(tmp_path, source):
    """The example of the issue."""
    document = _file(NOT_A_SCHEME, FRACTIONS)
    before = deepcopy(document)
    path = tmp_path / "older.yml"
    path.write_text(yaml.safe_dump(document, sort_keys=False), encoding="utf-8")

    report = _check(path if source == "file" else document)

    assert _errors(report) == [
        ("document.schema_unsupported", "schema_version"),
        ("scheme.unknown_name", "model.physics.net_radiation"),
        FRACTION_SUM,
    ]
    assert f"converted as release {JUNE}" in report.errors[0].message
    assert not report.is_config_runnable
    assert document == before
    held = _held(report)
    assert set(map(frozenset, held.values())) == {
        frozenset({"model.physics.net_radiation"})
    }
    assert "option_dependencies" in held
    assert set(report.errors[1].blocked_rules) == set(held)


def test_a_rule_that_needs_no_faulty_field_gives_the_verdict_of_a_sound_file():
    faulty = _held(_check(_file(NOT_A_SCHEME)))
    sound = _check(_file())

    assert _held(sound) == {}
    completed = {
        record["rule_id"]
        for phase in _check(_file(NOT_A_SCHEME)).phases
        for record in phase.rule_evaluations
        if record["status"] == "completed"
    }
    assert "land_cover" in completed
    assert not completed & set(faulty)


# Each case: the release, the file, and every error expected beside the first.
CASES = {
    "misspelt field": (
        JUNE,
        _renamed((*PROPERTIES, "z"), "zz", FRACTIONS),
        [("field.unknown", "sites[0].properties.zz"), FRACTION_SUM],
    ),
    "older name of the field a rule reports": (
        "2025.11.20",
        _file(
            ((*CONTROL, "tstep"), "5 min"),
            ((*LAND_COVER, "evetr", "lai", "laimax"), {"value": -1.0}),
            release="2025.11.20",
        ),
        [
            ("value.wrong_type", "model.control.tstep"),
            ("value.invalid", "sites[0].properties.land_cover.evetr.lai.laimax"),
        ],
    ),
    "older name of a scheme": (
        "2026.4.3",
        _file(
            ((*PHYSICS, "netradiationmethod"), {"value": 99}),
            FRACTIONS,
            release="2026.4.3",
        ),
        [("value.not_allowed", "model.physics.netradiationmethod.value"), FRACTION_SUM],
    ),
    # Conversion refuses a file without these, or with a value it cannot read.
    "soil depth": (
        "2026.1.28",
        _file(
            ((*LAND_COVER, "grass", "soildepth"), {"value": "deep"}),
            FRACTIONS,
            release="2026.1.28",
        ),
        [
            (
                "value.wrong_type",
                "sites[0].properties.land_cover.grass.soildepth.value",
            ),
            FRACTION_SUM,
        ],
    ),
    "misspelt drainage coefficient": (
        "2026.1.28",
        _renamed(
            (*LAND_COVER, "paved", "storedrainprm", "drain_coef_1"),
            "drain_coef1",
            FRACTIONS,
            release="2026.1.28",
        ),
        [
            (
                "field.unknown",
                "sites[0].properties.land_cover.paved.storedrainprm.drain_coef1",
            ),
            FRACTION_SUM,
        ],
    ),
    # Conversion writes zero for a capacity that is missing; no rule may judge it.
    "misspelt soil store capacity": (
        "2026.4.3",
        _renamed(
            (*LAND_COVER, "dectr", "soilstorecap"), "soilstorcap", release="2026.4.3"
        ),
        [("field.unknown", "sites[0].properties.land_cover.dectr.soilstorcap")],
    ),
    "today's name of the soil depth": (
        "2026.4.3",
        _renamed(
            (*LAND_COVER, "grass", "soildepth"),
            "soil_depth",
            FRACTIONS,
            release="2026.4.3",
        ),
        [
            ("field.unknown", "sites[0].properties.land_cover.grass.soil_depth"),
            FRACTION_SUM,
        ],
        {"soil_depth_capacity": "sites[0].properties.land_cover.grass.soil_depth"},
    ),
    # The model has a default of 0.3 for the field meant, which nobody wrote.
    "misspelt limit of a value that is right": (
        JUNE,
        _renamed(
            (*LAND_COVER, "grass", "alb_max"),
            "alb_maxx",
            ((*LAND_COVER, "grass", "alb_min"), {"value": 0.4}),
            ((*LAND_COVER, "grass", "alb_max"), {"value": 0.5}),
            (("sites", 0, "initial_states", "grass", "alb_id"), {"value": 0.45}),
        ),
        [("field.unknown", "sites[0].properties.land_cover.grass.alb_maxx")],
        {"vegetation_albedo_range": "sites[0].properties.land_cover.grass.alb_maxx"},
    ),
    "time step, and no initial states": (
        JUNE,
        _file(
            ((*CONTROL, "tstep"), "5 min"),
            (("sites", 0, "initial_states"), None),
            FRACTIONS,
        ),
        [
            ("value.wrong_type", "model.control.tstep"),
            ("value.wrong_type", "sites[0].initial_states"),
            FRACTION_SUM,
        ],
    ),
    "unknown key at the root": (
        JUNE,
        _file((("foo",), 1), ((1,), 2), FRACTIONS),
        [("field.unknown", "foo"), ("field.unknown", "1"), FRACTION_SUM],
    ),
    "unknown key that is not ASCII": (
        JUNE,
        _file(((*PROPERTIES, "nam\xe9"), 1), FRACTIONS),
        [("field.unknown", "sites[0].properties.nam\\xe9"), FRACTION_SUM],
    ),
    # The model refuses it at the block that holds it.
    "time zone": (
        JUNE,
        _file(((*PROPERTIES, "timezone"), 3.1), FRACTIONS),
        [("value.invalid", "sites[0].properties.timezone"), FRACTION_SUM],
    ),
}


def _two_sites():
    document = _file(((*PROPERTIES, "z"), {"value": "high"}), release="2026.1.28")
    second = deepcopy(_saved("2026.1.28")["sites"][0])
    second |= {"name": "KCL2", "gridiv": 2}
    second["properties"]["land_cover"]["grass"]["sfr"] = {"value": 0.5}
    second["properties"]["z"] = {"value": 10}
    document["sites"].append(second)
    return document


# Written by an agent that read only the text of gh#3116: the release, the
# file, the other errors, and some of the rules held back with their field.
INDEPENDENT = {
    "faulty input of a sum": (
        "2025.11.20",
        _file(
            ((*LAND_COVER, "bldgs", "sfr"), {"value": "lots"}),
            ((*LAND_COVER, "dectr", "pormin_dec"), {"value": 0.7}),
            ((*LAND_COVER, "dectr", "pormax_dec"), {"value": 0.5}),
            release="2025.11.20",
        ),
        [
            ("value.wrong_type", "sites[0].properties.land_cover.bldgs.sfr.value"),
            ("value.wrong_order", "sites[0].properties.land_cover.dectr.pormin_dec"),
        ],
        {"drainage_coefficients": "sites[0].properties.land_cover.bldgs.sfr"},
    ),
    "two faults stop it and three more are found by rules": (
        "2025.11.20",
        _file(
            ((*PHYSICS, "stabilitymethod"), {"value": "neutral"}),
            ((*LAND_COVER, "bldgs", "bldgh"), {"value": "tall"}),
            ((*LAND_COVER, "paved", "waterdist", "to_runoff"), {"value": 0.5}),
            ((*PROPERTIES, "z0m_in"), {"value": 15}),
            ((*CONTROL, "output_file", "freq"), 1000),
            release="2025.11.20",
        ),
        [
            ("value.wrong_type", "model.physics.stabilitymethod.value"),
            ("value.wrong_type", "sites[0].properties.land_cover.bldgs.bldgh.value"),
            (
                "land_cover.water_routing",
                "sites[0].properties.land_cover.paved.waterdist",
            ),
            ("value.wrong_order", "sites[0].properties.z0m_in"),
            ("output.frequency_timestep", "model.control.output_file.freq"),
        ],
        {"physics_params": "model.physics.stabilitymethod"},
    ),
    "a fault in one site of two": (
        "2026.1.28",
        _two_sites(),
        [
            ("value.wrong_type", "sites[0].properties.z.value"),
            ("land_cover.fraction_sum", "sites[1].properties.land_cover.grass.sfr"),
            ("value.wrong_order", "sites[1].properties.z"),
            ("forcing.height_below_canopy", "sites[1].properties.z"),
        ],
        {"forcing_height_above_roughness": "sites[0].properties.z"},
    ),
    "a scheme that decides whether a rule applies": (
        JUNE,
        _file(
            ((*PHYSICS, "water_use"), "sometimes"),
            ((*PROPERTIES, "snow", "water_holding_capacity_min"), {"value": 0.3}),
            ((*PHYSICS, "snow"), "enabled"),
        ),
        [
            ("scheme.unknown_name", "model.physics.water_use"),
            ("scheme.experimental", "model.physics"),
            ("value.wrong_order", "sites[0].properties.snow"),
        ],
        {"irrigation_weekday_flags": "model.physics.water_use"},
    ),
    "only the rules that need the scheme wait": (
        "2026.1.28",
        _file(
            ((*PHYSICS, "roughlenmommethod"), {"value": "smooth"}),
            ((*PROPERTIES, "z"), {"value": 12}),
            release="2026.1.28",
        ),
        [
            ("value.wrong_type", "model.physics.roughlenmommethod.value"),
            ("forcing.height_below_canopy", "sites[0].properties.z"),
        ],
        {"forcing_height_above_roughness": "model.physics.roughlenmommethod"},
    ),
    "a misspelt limit and half a pair": (
        "2025.11.20",
        _renamed(
            (*LAND_COVER, "dectr", "lai", "laimax"),
            "laimaxx",
            ((*PROPERTIES, "anthropogenic_emissions", "enddls"), None),
            release="2025.11.20",
        ),
        [
            ("field.unknown", "sites[0].properties.land_cover.dectr.lai.laimaxx"),
            ("geography.dls_incomplete", "sites[0].properties.anthropogenic_emissions"),
        ],
        {
            "vegetation_lai_max_positive": "sites[0].properties.land_cover.dectr.lai.laimaxx"
        },
    ),
    "a time step that is text": (
        "2025.11.20",
        _file(
            ((*CONTROL, "tstep"), "five minutes"),
            ((*CONTROL, "output_file", "freq"), 1000),
            ((*LAND_COVER, "water", "sfr"), {"value": 0.5}),
            release="2025.11.20",
        ),
        [
            ("value.wrong_type", "model.control.tstep"),
            ("land_cover.fraction_sum", "sites[0].properties.land_cover.water.sfr"),
        ],
        {"output_frequency_timestep": "model.control.tstep"},
    ),
}


@pytest.mark.parametrize("case", [*CASES, *INDEPENDENT])
def test_every_fault_is_named_once_at_its_place_in_the_file(case):
    release, document, expected, *waiting = (CASES | INDEPENDENT)[case]

    report = _check(document)

    head, *others = _errors(report)
    assert head == ("document.schema_unsupported", "schema_version")
    assert f"converted as release {release}" in report.errors[0].message
    assert sorted(others) == sorted(expected)
    held = _held(report)
    for rule_id, field in (item for fields in waiting for item in fields.items()):
        assert held[rule_id] == {field}


def test_a_field_the_file_lacks_has_the_name_of_its_release():
    entry = ((*PHYSICS, "stabilitymethod"), {"value": "neutral"})
    document = _file(entry, release="2026.4.3")
    del document["model"]["physics"]["rslmethod"]

    report = _check(document)

    missing = {
        issue.yaml_path
        for phase in report.phases
        for issue in phase.issues
        if issue.code == "field.missing"
    }
    assert missing == {"model.physics.rslmethod"}


def test_a_check_that_fails_on_the_copy_does_not_lose_the_refusal(monkeypatch):
    def fail(*args):
        raise KeyError("a check met a value that it cannot read")

    monkeypatch.setattr(engine, "drop_findings_within", fail)

    report = _check(_file(NOT_A_SCHEME))

    _assert_not_run(report)
    assert _errors(report)[1:] == [
        ("scheme.unknown_name", "model.physics.net_radiation")
    ]


def test_the_report_names_what_else_stops_the_conversion():
    entry = ((*PROPERTIES, "anthropogenic_emissions", "startdls"), {"value": 400})

    report = _check(_file(NOT_A_SCHEME, entry))

    _assert_not_run(report)
    assert "startdls has out-of-range" in report.errors[0].message


def test_a_held_rule_names_the_misspelt_field_it_waits_for():
    report = _check(_renamed((*PROPERTIES, "z"), "zz"))

    assert _held(report)["forcing_height_above_roughness"] == {"sites[0].properties.zz"}


def test_a_held_rule_names_a_field_once():
    report = _check(_renamed((*LAND_COVER, "water"), "watr"))

    waiting = [
        record["blocked_by"]
        for phase in report.phases
        for record in phase.rule_evaluations
        if record["rule_id"] == "site_required_scheme_fields"
    ]
    assert waiting == [["sites[0].properties.land_cover.watr"]]


@pytest.mark.parametrize("release", [JUNE, "2026.4.3", "2025.11.20"])
def test_a_suggested_change_names_the_field_as_the_file_has_it(release):
    snow = _saved(release)["sites"][0]["properties"]["snow"]
    path = ("sites", 0, "properties", "snow", next(iter(snow)))
    document = _renamed(path, "misspelt", release=release)

    report = _check(document, science_fixes="suggest")

    changes = [change for issue in report.suggestions for change in issue.changes]
    assert any("alpha_bio" in change["yaml_path"] for change in changes)
    for change in changes:
        place = document
        for step in re.findall(r"[^.\[\]]+", change["yaml_path"]):
            place = place[int(step) if isinstance(place, list) else step]


UNCLEAR = {
    "two releases are equally close": _file(NOT_A_SCHEME, release="2025.10.15")
    | {"model": {**_saved("2025.10.15")["model"], "contrl": 1}},
    "far from every candidate": _file(FRACTIONS) | {"schema_version": "0.1"},
    "the sites are under another name": _renamed(("sites",), "site"),
    # Its one fault is not the only thing that stops the conversion.
    "the rest cannot be converted": _file(
        NOT_A_SCHEME, (("sites", 0, "initial_states", "tstep_prev"), 7)
    ),
}


@pytest.mark.parametrize("case", UNCLEAR)
def test_the_report_says_when_the_other_checks_were_not_run(case):
    report = _check(UNCLEAR[case])

    _assert_not_run(report)
    assert len(report.errors) > 1
    assert not report.is_config_runnable


def test_a_run_that_stops_at_the_first_error_stops_at_the_refusal():
    report = _check(_file(NOT_A_SCHEME, FRACTIONS), continue_on_error=False)

    assert {issue.rule_id for issue in report.errors} == {"schema_version"}
    assert "other checks" not in report.errors[0].message


@pytest.mark.parametrize("fixes", ["suggest", "apply"])
def test_the_file_is_refused_and_no_yaml_is_written(tmp_path, monkeypatch, fixes):
    path = tmp_path / "older.yml"
    text = yaml.safe_dump(_file(NOT_A_SCHEME, FRACTIONS), sort_keys=False)
    path.write_text(text, encoding="utf-8")
    monkeypatch.chdir(tmp_path)

    checked = CliRunner().invoke(cli, ["validate", "--science-fixes", fixes, str(path)])
    converted = CliRunner().invoke(cli, ["convert", "-i", str(path), "-o", "new.yml"])

    assert checked.exit_code == converted.exit_code == 1
    assert (
        "land_cover.fraction_sum sites[0].properties.land_cover.paved.sfr"
        in checked.output
    )
    assert {item.name for item in tmp_path.iterdir()} == {
        "older.yml",
        "report_older.json",
        "report_older.txt",
    }
    assert path.read_text(encoding="utf-8") == text


def test_a_copy_is_made_of_a_file_up_to_the_number_of_places_listed():
    departures = [object()] * NoReleaseFitsError.LISTED

    assert NoReleaseFitsError("", JUNE, departures).release_is_clear
    assert not NoReleaseFitsError("", JUNE, [*departures, object()]).release_is_clear
    assert not NoReleaseFitsError(
        "", JUNE, departures[:1], ["2026.4.3"]
    ).release_is_clear


# Fields that conversion adds; today's place of every other one must be known.
ADDED = {
    ("schema_version",),
    ("model", "control", "forcing"),
    ("model", "physics", "stebbs"),
    (*PROPERTIES, "building_archetype", "fraction_heat_capacity_roof_external"),
}


@pytest.mark.parametrize("release", LABELS)
def test_no_faulty_field_stops_the_conversion_of_the_copy(release):
    document = _file(release=release)
    fields = OlderFields(document)
    blocks = {steps[:end] for steps in fields.nodes for end in range(len(steps) + 1)}
    faults = [
        Departure(path_text(field), "value.wrong_type", "", field)
        for field in fields
        if field not in blocks and field != ("schema_version",)
    ]
    refusal = NoReleaseFitsError("", release, faults)
    refusal.departures, refusal.release_is_clear = faults, True

    copy = read_as_closest_release(document, refusal)

    # Each is held, but for those that have been retired since.
    still_there = [fault for fault in faults if fields.today(fault.steps)]
    assert len(copy.held) >= len(still_there) > 700


@pytest.mark.parametrize("release", LABELS)
def test_todays_place_of_every_older_field_is_known(release):
    """A conversion step that moves a field has to be stated for the paths."""
    document = deepcopy(_saved(release))
    fields = OlderFields(document)
    known = {place for field in fields for place in fields.today(field)}

    converted = OlderFields(to_current_schema(document, from_ver=release).document)

    unknown = {
        field
        for field in converted
        if not any(field[:end] in known for end in range(1, len(field) + 1))
    }
    # Two names of one field, of which the ledger gives the internal one.
    internal = {
        (*PHYSICS, "leaf_area_index"): (*PHYSICS, "laimethod"),
        (*PHYSICS, "snow"): (*PHYSICS, "snow_use"),
    }
    assert {field for field in unknown if internal.get(field) not in known} <= ADDED
