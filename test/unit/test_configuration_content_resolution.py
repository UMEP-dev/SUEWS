"""Trace an older configuration file to the release that wrote it, and convert it from there.

The first releases shared their labels ("0.1" and "2025.12" each stand for two of
them) or wrote none. The converter therefore compares the content with the input
that each release accepted, and refuses to choose between two releases that fit.
"""

from copy import deepcopy
from functools import cache
import itertools
import json
import math
from pathlib import Path
import re

from click.testing import CliRunner
from edited_sample import edit
import numpy as np
import pytest
from quick_yaml import read_yaml
import yaml

from supy.cmd.suews_cli import cli
from supy.data_model.configuration import CURRENT_SCHEMA_VERSION
from supy.data_model.configuration.frozen_schema import matching_releases
from supy.data_model.configuration.migration import (
    SchemaMigrator,
    check_migration_needed,
    migrate_config_file,
)
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.validation.engine import validate_config
from supy.util.converter import convert_to_yaml
from supy.util.converter.soil_forcing import CONFLICT, convert_soil_observation_files
from supy.util.converter.yaml_upgrade import (
    YamlUpgradeError,
    _same_file,  # ruff: ignore[import-private-name]
    migrate_document,
    resolve_document_schema,
    to_current_schema,
    upgrade_yaml,
)

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-MIGRATE", "C-SCHEMA")]

FIXTURES = Path(__file__).resolve().parents[1] / "fixtures"
#: Every release whose input is on record, and the name of its schema.
LINEAGES = {
    "2025.10.15": "2025.10",
    "2025.11.20": "2025.11",
    "2026.1.28": "2026.1",
    "2026.4.3": "2026.4",
    "2026.6.5": "2026.5",
}
ALL = list(LINEAGES)
OCTOBER, NOVEMBER, JANUARY, APRIL, JUNE = ALL


@cache
def _file(name):
    path = FIXTURES / "release_configs" / f"{name}.yml"
    return read_yaml(path.read_text(encoding="utf-8"))


def _sample(release, edits=None, **top):
    """The sample that *release* shipped, without its label and with some fields changed."""
    document = deepcopy(_file(release))
    document.pop("schema_version", None)
    return edit(document, edits or {}) | top


def _write(path, document):
    path.write_text(yaml.safe_dump(document, sort_keys=False), encoding="utf-8")
    return path


# -- Which releases accepted a document ---------------------------------------

REF = {"desc": "measured"}
MASTERS = ("stebbs", "stebbs_method", "stebbsmethod")


def _heat(**block):
    return {"storage_heat": block}


#: Blocks under ``model.physics`` that June 2026.6.5 read.
READ = [
    *(
        _heat(ohm={"include_qf": value})
        for value in ("include", "excluded", "\u2009YeS\t", 1, 0, True)
    ),
    _heat(scheme="ohm", ohm_inc_qf="include"),
    _heat(value=None, ohm_inc_qf=1),
    _heat(ohm={"value": 1.0}, ref=REF, ohmincqf={"value": "include", "ref": REF}),
    _heat(ohm={"value": True}, ohm_inc_qf=0),
    _heat(ohm={"ohm_inc_qf": {"value": "include"}}),
    _heat(ohm={"ohmincqf": {"value": None}}),
    {"storageheatmethod": {"value": 1}, "ohm_inc_qf": 0},
    *(
        {name: value}
        for name in MASTERS
        for value in (0, 2.0, True, " None ", {"value": "provided", "ref": REF})
    ),
    *(
        {"stebbs": {name: "default"}}
        for name in (
            "capacitance",
            "outer_cap_fraction",
            "rcmethod",
            "rc_method",
            "parameters",
            "parameter_source",
        )
    ),
    {"stebbs": 1, "rcmethod": 1, "setpointmethod": 1, "same_albedo_wall": 1},
    {"stebbs": {"value": 1}, "rcmethod": 1},
    {"stebbs": {"capacitance": {"value": None}}},
    *(
        {name: 0}
        for name in ("snow", "snow_use", "snowuse", "stabilitymethod", "water_use")
    ),
    {"net_radiation": {"narp": {"scheme": " FORCING "}}},
    {"net_radiation": {"forcing": {"ref": REF}, "ref": 42}},
    {"net_radiation": True},
    {"net_radiation": {"narp": {"value": True}}},
    {"emissions": {"heat": " OBSERVED ", "ref": REF}},
    {"emissions": {"simple": {"value": True}}},
]
#: Blocks that June 2026.6.5 refused: a value it could not read, an option written
#: twice, or a part it did not know.
REFUSED = [
    *(
        _heat(ohm={"include_qf": value})
        for value in (2, 1.0, 0.5, "sometimes", {}, [], {"value": 1})
    ),
    _heat(ohm={"value": 1.5}),
    _heat(ohm={"value": 1}, ref=42, ohm_inc_qf={"value": 0, "ref": REF}),
    _heat(ohm={"include_qf": 1}) | {"ohmincqf": 0},
    _heat(value=1, ohm_inc_qf=1) | {"ohm_inc_qf": 0},
    *({name: value} for name in MASTERS for value in ({}, {"ref": REF})),
    *({a: True, b: True} for a, b in itertools.combinations(MASTERS, 2)),
    {"stebbs": {"capacitance": 0, "rcmethod": 0}},
    {"stebbs": {"parameters": 1, "parameter_source": 1}},
    {"stebbs": {"enabled": {"value": None}}},
    {"stebbs": {"enabled": True}, "rcmethod": 1},
    {"snow": 0, "snow_use": 0},
    {"snow": 0, "snowuse": 0},
    {"net_radiation": {"narp": {"scheme": "bad"}}},
    {"net_radiation": {"narp": {"ldown": "air", "unknown": 1}}},
    {"net_radiation": {"forcing": {"ref": 42}, "ref": REF}},
    {"net_radiation": {"forcing": {"value": True}}},
    {"emissions": {"heat": "observed", "co2": {"ref": {}}}},
]


def _in_full(wrong):
    """The wrong rows, one to a line: pytest shortens a document that it compares."""
    return "\n".join(map(repr, wrong))


def test_a_physics_block_fits_june_if_that_release_read_it():
    wrong = [
        (block, fits)
        for blocks, expected in ((READ, [JUNE]), (REFUSED, []))
        for block in blocks
        if (fits := matching_releases({"model": {"physics": block}}, "2026.5"))
        != expected
    ]
    assert wrong == [], _in_full(wrong)


DAY = {str(step): 18.0 for step in range(1, 145)}


def _site(**blocks):
    return {"sites": [blocks]}


def _archetype(name, profile):
    return _site(properties={"building_archetype": {name: profile}})


def _steps(**changes):
    return {"working_day": DAY | changes, "holiday": DAY}


def _control(**blocks):
    return {"model": {"control": blocks}}


#: A document, and every release that accepted it.
FITS = [
    ({}, ALL),
    ({"unknown_section": True}, []),
    ({"version": "bogus"}, []),
    ({"config_version": "v1.0"}, []),
    # Keys that the releases before June left in the files they saved.
    ({"_yaml_path": "site.yml", "_auto_generate_annotated": False}, ALL[:4]),
    # One field of one release each.
    (_site(properties={"stebbs": {"ApplianceRating": 1}}), ALL[:3]),
    ({"model": {"physics": {"rcmethod": 0}}}, ALL[1:]),
    (
        {"model": {"physics": {"rcmethod": 0}}}
        | _site(properties={"stebbs": {"ApplianceRating": 1}}),
        [NOVEMBER, JANUARY],
    ),
    (_site(properties={"snow": {"snowalbmax": {"value": 0.8}}}), ALL),
    (_site(properties={"snow": {"snow_albedo_max": {"value": 0.8}}}), [JUNE]),
    (_site(properties={"snow": {"snowalbmax": 0.8, "snow_albedo_max": 0.8}}), []),
    # The setpoint profile was read by another name in every release that had one.
    (_archetype("HeatingSetpointTemperature", {}), [JANUARY]),
    (_archetype("HeatingSetpointTemperatureProfile", {}), [APRIL, JUNE]),
    (_archetype("profile_setpoint_temperature_heating_air", {}), [JUNE]),
    (_archetype("profile_setpoint_temperature_heating_air", _steps()), [JUNE]),
    (
        _archetype("profile_setpoint_temperature_heating_air", {"working_day": DAY}),
        [],
    ),
    *(
        (_archetype("HeatingSetpointTemperature", _steps(**{"1": value})), releases)
        for value, releases in (
            (True, [JANUARY]),
            ("1_0", [JANUARY]),
            (" NaN ", [JANUARY]),
            (None, [JANUARY]),
            ("1__0", []),
        )
    ),
    # Values that every release checked itself, beside its schema.
    (_site(initial_states={"paved": {"temperature": [15.0] * 5}}), ALL),
    (_site(initial_states={"paved": {"temperature": [15.0] * 4}}), []),
    (_site(initial_states={"paved": {"temperature": {"value": [15.0] * 6}}}), []),
    (_site(initial_states={"paved": {"temperature": None}}), []),
    (_site(initial_states={"hdd_id": [13.5]}), ALL),
    (_site(initial_states={"hdd_id": {"value": [0] * 12}}), []),
    *(
        (_site(properties={"timezone": value}), releases)
        for value, releases in (
            (5.5, ALL),
            ({"value": 5.5005}, ALL),
            (5.123, []),
            ({"value": -0.001}, []),
            ("5.123", ALL),
        )
    ),
    *(
        ({"model": {"physics": {"storageheatmethod": value}}}, releases)
        for value, releases in (
            (True, ALL),
            ({"value": 1.0}, ALL),
            (0.5, []),
            ("1", []),
        )
    ),
    # June read the new block and dropped the old name beside it unread.
    (_control(forcing={"file": "ok"}, forcing_file=42), [JUNE]),
    (_control(forcing=42, forcing_file="ok"), [JUNE]),
    (_control(output={}, output_file={"dir": 42}), [JUNE]),
    (_control(output_file={"dir": "ok", "path": 42}), [JUNE]),
    (_control(output_file=42), [JUNE]),
    (_control(output_file={"path": 42}), []),
    (_control(forcing_file=42), []),
]


def test_a_document_fits_the_releases_that_accepted_it():
    wrong = [
        (document, fits, expected)
        for document, expected in FITS
        if (fits := matching_releases(document, None)) != expected
    ]
    assert wrong == [], _in_full(wrong)


@pytest.mark.parametrize(
    "label, releases",
    [
        ("0.1", [OCTOBER, NOVEMBER]),
        ("2025.12", [JANUARY, APRIL]),
        ("2026.5", [JUNE]),
        (2026.5, [JUNE]),
        (None, ALL),
        ("", []),
        (True, []),
        ([], []),
    ],
)
def test_a_label_leaves_the_releases_that_wrote_it(label, releases):
    assert matching_releases({"schema_version": label}) == releases


# -- The schema a file is converted from --------------------------------------

_NOVEMBER_OR_JANUARY = {"model": {"physics": {"rcmethod": 0}}} | _site(
    properties={"stebbs": {"ApplianceRating": 1}}
)

#: A document, the source the user names, and the schema it is converted from.
FOUND = {
    "a label of one release": ({"schema_version": "2026.5.dev3"}, None, "2026.5"),
    "the schema that such a label stands for": (
        {"schema_version": "2026.5.dev3", "unknown_section": True},
        "2026.5",
        "2026.5",
    ),
    "the schema that content without a label has": (
        _site(properties={"snow": {"snow_albedo_max": {"value": 0.8}}}),
        "2026.5",
        "2026.5",
    ),
    "a release tag as the label": ({"schema_version": NOVEMBER}, None, "2025.11"),
    "content under a shared label": (
        _NOVEMBER_OR_JANUARY | {"schema_version": "0.1"},
        None,
        "2025.11",
    ),
    "content under the other label": (
        _NOVEMBER_OR_JANUARY | {"schema_version": 2025.12},
        None,
        "2026.1",
    ),
    "content under a label the user names": (_NOVEMBER_OR_JANUARY, "2025.12", "2026.1"),
    "a release the user names": (
        {"schema_version": "2026.5", "unknown_section": True},
        OCTOBER,
        "2025.10",
    ),
    "a wrapped list that only one step reads": (
        _site(initial_states={"hdd_id": {"value": [13.5]}})
        | {"schema_version": "2026.5"},
        None,
        "2026.5",
    ),
    "the keys before labels": (
        {"version": "2024.1", "config_version": "v1.0"},
        None,
        "0.0",
    ),
}


@pytest.mark.parametrize("case", FOUND)
def test_the_source_of_a_document_is_found(case):
    document, source, schema = FOUND[case]
    before = deepcopy(document)
    assert resolve_document_schema(document, source) == schema
    # "suews schema migrate" hands the schema that it found back as the source.
    assert resolve_document_schema(document, schema) == schema
    assert document == before


#: A document, the source the user names, and what the refusal has to say.
UNRESOLVED = {
    "several releases": (
        {"schema_version": "0.1"},
        None,
        f"label '0.1': several releases fit: {OCTOBER}, {NOVEMBER}.",
    ),
    "no release": (
        {"unknown_section": True},
        None,
        f"no label: no release fits. Candidates: {', '.join(ALL)}.",
    ),
    "no release that wrote the label": (
        {"schema_version": "2025.12", "unknown_section": True},
        None,
        f"no release fits. Candidates: {JANUARY}, {APRIL}.",
    ),
    "a source nobody knows": ({}, "2099.1", "No migration path available for unknown"),
    "a label beside the older keys": (
        {"schema_version": "2026.5", "version": "2024.1"},
        None,
        "Conflicting version metadata: legacy 'version' alongside",
    ),
    "a wrapped list with a wrong reference": (
        _site(initial_states={"hdd_id": {"value": [13.5], "ref": 42}})
        | {"schema_version": "2026.5"},
        None,
        "label '2026.5': no release fits.",
    ),
    "a wrong older key": ({"version": "bogus"}, None, "Unrecognised legacy version"),
    "a number that lost its zero": (
        {"schema_version": 2025.1},
        None,
        "2025.10 reads as 2025.1",
    ),
    "a list as the label": (
        {"schema_version": []},
        None,
        "must be a string or number",
    ),
    "one key as a number and as text": (
        yaml.safe_load("sites: [{1: a, '1': b}]"),
        None,
        "configuration contains colliding mapping keys",
    ),
}


@pytest.mark.parametrize("case", UNRESOLVED)
def test_the_refusal_of_a_source_says_why(case):
    document, source, reason = UNRESOLVED[case]
    before = deepcopy(document)
    with pytest.raises(YamlUpgradeError, match=re.escape(reason)):
        resolve_document_schema(document, source)
    assert document == before


#: The two keys that a document had before there was a label, and those that are refused.
OLDER_KEYS = {
    "as they were": ({"version": "2025.8.1", "config_version": "v1.0"}, []),
    "a program that wrote the label": ({"version": "2025.10.15"}, ["version"]),
    "neither as it was": (
        {"version": "\u00e9t\u00e9", "config_version": "1.0"},
        ["version", "config_version"],
    ),
    "a list": ({"config_version": np.array(["v1.0", "v2.0"])}, ["config_version"]),
    "beside a label": (
        {"schema_version": "2026.5", "version": 10**5000, "config_version": math.nan},
        ["version", "config_version"],
    ),
    "beside an empty label": (
        {"schema_version": None, "config_version": "v1.0"},
        ["config_version"],
    ),
}


@pytest.mark.parametrize("case", OLDER_KEYS)
def test_the_validator_names_each_of_the_older_keys(case):
    document, refused = OLDER_KEYS[case]
    issues = [
        issue
        for issue in validate_config(document).errors
        if issue.rule_id == "schema_version"
    ]
    assert [(issue.code, issue.yaml_path) for issue in issues] == [
        ("document.schema_unsupported", key) for key in refused
    ]
    for issue in issues:
        assert f"remove '{issue.yaml_path}' or" in issue.message
        assert "'schema_version'" in issue.message
        assert issue.message.isascii()


@pytest.mark.parametrize("release", ALL)
def test_the_sample_of_a_release_is_traced_to_it(release):
    """October's sample holds nothing that November did not read as well."""
    saved = _file(f"saved/{release}")
    fits = [OCTOBER, NOVEMBER] if release == OCTOBER else [release]
    assert matching_releases(_sample(release), None) == fits
    assert matching_releases(saved) == fits


# -- Every way in asks the same questions -------------------------------------


def _suews(*args):
    """Run the ``suews`` command and return its exit code and all it printed."""
    result = CliRunner().invoke(cli, [str(arg) for arg in args])
    assert result.exception is None or isinstance(result.exception, SystemExit)
    return result.exit_code, result.output


def _refusal(call):
    with pytest.raises((ValueError, YamlUpgradeError)) as refused:
        call()
    return str(refused.value)


def _failure(*args):
    code, printed = _suews(*args)
    assert code == 1
    return printed


def _without(text, refusals):
    """The refusals that do not hold *text*, by the way in that gave them."""
    return {way: said for way, said in refusals.items() if text not in said}


def _errors(report):
    return "\n".join(issue.message for issue in report.errors)


#: Each way to hand in an older configuration, and how it says no.
WAYS = {
    "from_dict": lambda doc, old, new: _refusal(lambda: SUEWSConfig.from_dict(doc)),
    "from_yaml": lambda doc, old, new: _refusal(lambda: SUEWSConfig.from_yaml(old)),
    "model_validate": lambda doc, old, new: _refusal(
        lambda: SUEWSConfig.model_validate(doc)
    ),
    "validate a mapping": lambda doc, old, new: _errors(validate_config(doc)),
    "validate a file": lambda doc, old, new: _errors(validate_config(old)),
    "upgrade_yaml": lambda doc, old, new: _refusal(lambda: upgrade_yaml(old, new)),
    "migrate": lambda doc, old, new: _refusal(lambda: SchemaMigrator().migrate(doc)),
    "migrate_document": lambda doc, old, new: _refusal(
        lambda: migrate_document(doc, doc["schema_version"])
    ),
    "migrate_config_file": lambda doc, old, new: _refusal(
        lambda: migrate_config_file(str(old), str(new))
    ),
    "suews convert": lambda doc, old, new: _failure("convert", "-i", old, "-o", new),
    "suews convert --json": lambda doc, old, new: json.loads(
        _failure("convert", "-i", old, "-o", new, "--json")
    )["errors"][0]["message"],
    "suews schema migrate": lambda doc, old, new: _failure(
        "schema", "migrate", old, "-o", new
    ),
    "suews schema migrate --format json": lambda doc, old, new: json.loads(
        _failure("schema", "migrate", old, "-o", new, "--format", "json")
    )["errors"][0]["message"],
}


@pytest.mark.parametrize("way", WAYS)
def test_every_way_in_refuses_the_same_files(way, tmp_path):
    """Each says what is wrong, leaves the document as it was and writes no file."""
    hows = [
        "suews convert -f",
        "suews schema migrate --from",
        "from_ver= to upgrade_yaml()",
        "from_version= to SchemaMigrator.migrate()",
    ]
    output = {"output_file": {"path": "old"}, "output": {"dir": "new"}}
    for case, given, said in (
        # The two releases read it differently, so the user has to name one.
        (
            "two releases",
            _sample(OCTOBER, schema_version="0.1"),
            [f"several releases fit: {OCTOBER}, {NOVEMBER}", *hows],
        ),
        ("two names", {"model": {"control": output}}, ["'output_file'", "'output'"]),
        ("a list", {"model": {"physics": []}}, ["model.physics must be a mapping"]),
        ("no sites", {"sites": None}, ["sites", "list"]),
        ("130 levels", {"x": yaml.safe_load("[" * 130 + "]" * 130)}, ["nesting"]),
    ):
        document = {"schema_version": "2026.6.dev24"} | given
        before = deepcopy(document)
        folder = tmp_path / case
        folder.mkdir()
        source = _write(folder / "old.yml", document)
        written = source.read_bytes()

        refusal = WAYS[way](document, source, folder / "new.yml")

        assert [part for part in said if part not in refusal] == [], case
        assert document == before, case
        assert source.read_bytes() == written, case
        assert [path.name for path in folder.iterdir()] == ["old.yml"], case


def test_nothing_else_is_said_about_a_file_that_two_releases_wrote():
    document = _sample(OCTOBER, schema_version="0.1")
    (error,) = validate_config(document).issues
    assert (error.severity, error.rule_id) == ("ERROR", "schema_version")
    assert error.yaml_path == "schema_version"
    refusal = _refusal(lambda: SchemaMigrator().auto_detect_version(document))
    assert "several releases fit" in refusal


def _content(model):
    """What the model holds, without its notes on the file it came from."""
    dumped = model.model_dump(mode="json")
    return {key: value for key, value in dumped.items() if not key.startswith("_")}


@pytest.mark.parametrize("label", ["2025.12", 2025.12])
def test_a_file_that_one_release_wrote_is_converted(label, tmp_path):
    """Loading it, migrating it and saving the migrated file all give the same model."""
    document = _sample(APRIL, schema_version=label)
    source, target = _write(tmp_path / "old.yml", document), tmp_path / "new.yml"

    migrate_config_file(str(source), str(target))
    models = {
        "loaded": SUEWSConfig.model_validate(document),
        "migrated": SUEWSConfig.from_dict(SchemaMigrator().migrate(document)),
        "saved": SUEWSConfig.from_yaml(target),
    }

    expected = _content(SUEWSConfig.from_yaml(source))
    assert expected["model"]["physics"]["net_radiation"]["value"] == 3
    assert [way for way in models if _content(models[way]) != expected] == []
    assert document == _sample(APRIL, schema_version=label)


def test_every_converter_takes_the_release_the_user_names(tmp_path):
    """Two releases wrote the label "0.1"; only October gave the roof the wall's value."""
    document = _archetype("Wallx1", {"value": 0.2}) | {"schema_version": "0.1"}
    source, new = _write(tmp_path / "old.yml", document), tmp_path / "new"
    new.mkdir()

    assert check_migration_needed(str(source), from_version=OCTOBER)
    upgrade_yaml(source, new / "1.yml", from_ver=OCTOBER)
    migrate_config_file(str(source), str(new / "2.yml"), from_version=OCTOBER)
    named = "convert", "-f", OCTOBER, "-i", source, "-o", new / "3.yml"
    _, converted = _suews(*named)
    named = "schema", "migrate", "--from", OCTOBER, source, "-o", new / "4"
    _, migrated = _suews(*named)

    october, november = (
        to_current_schema(document, from_ver=release).document
        for release in (OCTOBER, NOVEMBER)
    )
    written = [read_yaml(content) for content in _on_disk(new).values()]
    assert written == [october] * 4
    roof = "fraction_heat_capacity_roof_external"
    assert [
        read["sites"][0]["properties"]["building_archetype"].get(roof)
        for read in (october, november)
    ] == [{"value": 0.2}, None]
    current = CURRENT_SCHEMA_VERSION
    assert f"Source schema: 2025.10  Target schema: {current}" in converted
    assert f"2025.10 -> {current}" in migrated


def test_the_report_says_once_that_the_file_was_converted(tmp_path):
    source = _write(tmp_path / "old.yml", _sample(APRIL, schema_version="2025.12"))

    report = validate_config(source)

    assert report.verdict == "config_runnable"
    (notice,) = [
        issue for issue in report.issues if issue.rule_id == "schema_converted"
    ]
    assert (notice.severity, notice.yaml_path) == ("WARNING", "schema_version")
    first, *steps = notice.message.splitlines()
    assert first == (
        f"{source} is labelled schema 2025.12; converted in memory to "
        f"{CURRENT_SCHEMA_VERSION}. Run `suews convert` to save the converted file."
    )
    renamed = (
        "  [yaml-upgrade]   soil_moisture_deficit -> soil_moisture; original method 0"
    )
    assert steps.count(renamed) == 1


@pytest.mark.parametrize("label", [{}, {"schema_version": None}])
def test_a_file_without_a_label_is_read_as_a_current_one(label):
    """Guessing its release would hide which of its fields are wrong."""
    document = {"model": {}, "sites": "broken"} | label

    unchanged = to_current_schema(document)

    assert (unchanged.document, unchanged.source_label) == (document, None)
    assert unchanged.document is not document
    refusal = _refusal(lambda: SUEWSConfig.from_dict(document))
    assert "sites" in refusal
    assert "Candidates:" not in refusal


# -- What the conversion makes of the values ----------------------------------


def _convert(label, document):
    """Convert a small document; return it with what the converter had to say."""
    converted = to_current_schema(document | {"schema_version": label})
    return converted.document, converted.advisories


@pytest.mark.parametrize(
    "block",
    [
        {"scheme": "ohm", "ohm_inc_qf": 0},
        {"value": 1, "ohmincqf": 0},
        {"ohm": {"value": 1}, "ohm_inc_qf": 0},
        {"ohm": {"value": 1, "ref": {"desc": "heat"}}, "ohm_inc_qf": 0},
    ],
)
def test_an_option_and_the_choice_inside_it_keep_their_references(block):
    (choice,) = [key for key in block if "inc" in key]
    block |= {choice: {"value": 0, "ref": {"desc": "qf"}}}
    if "ref" not in str(block.get("ohm")):
        block["ref"] = {"desc": "heat"}

    document, _ = _convert("2026.5", {"model": {"physics": {"storage_heat": block}}})

    assert document["model"]["physics"] == {
        "storage_heat": {"value": "ohm", "ref": {"desc": "heat"}},
        "ohm_inc_qf": {"value": "exclude", "ref": {"desc": "qf"}},
    }


def _split(profile, kind="heating"):
    """What January's profile becomes: a constant setpoint, a profile, complaints."""
    old = f"{kind.capitalize()}SetpointTemperature"
    document, said = _convert("2026.1", _archetype(old, profile))
    archetype = document["sites"][0]["properties"]["building_archetype"]
    new = f"setpoint_temperature_{kind}_air"
    complaints = [line for line in said if "cannot seed" in line]
    return archetype[new]["value"], archetype[f"profile_{new}"], complaints


@pytest.mark.parametrize(
    "day, seed",
    [
        ({"10": 23.0, "2": 18.5}, 18.5),
        ({2: 20.0, 1: 22.5}, 22.5),
        ({"01": 22.0, "2": 20.0}, 22.0),
        ({"1": " 23.0 "}, 23.0),
        ({"1": "0"}, 0.0),
        ({"1": 21}, 21.0),
        # An empty one gives the default.
        ({"1": None, "2": 23.0}, 18.0),
        ({"1": " ", "2": 23.0}, 18.0),
    ],
)
def test_the_lowest_bin_gives_the_constant_setpoint(day, seed):
    constant, _, complaints = _split({"working_day": day})
    assert (constant, complaints) == (seed, [])


@pytest.mark.parametrize(
    "value, kept",
    [
        (True, "1.0"),
        (False, "0.0"),
        (float("nan"), "nan"),
        (float("inf"), "inf"),
        ("invalid", "'invalid'"),
    ],
)
def test_a_bin_that_is_no_number_gives_the_default_and_a_warning(value, kept):
    """The profile keeps the bin as January read it, a flag as 1 or 0."""
    day = {"1": value, "2": 23.0}
    seed, profile, (warning,) = _split({"working_day": day})
    assert seed == pytest.approx(18.0)
    assert repr(profile["working_day"]) == f"{{'1': {kept}, '2': 23.0}}"
    assert f"first working-day value {value!r} cannot seed" in warning


def test_the_command_passes_the_warning_on(tmp_path):
    day = (
        "sites[0].properties.building_archetype.HeatingSetpointTemperature.working_day"
    )
    source = _write(tmp_path / "old.yml", _sample(JANUARY, {day: {"1": True}}))
    convert = ["convert", "-i", source, "-o", tmp_path / "new.yml"]
    assert "cannot seed a finite setpoint" in _suews(*convert)[1]
    code, printed = _suews(*convert, "--json")
    said = [line for line in json.loads(printed)["warnings"] if "cannot seed" in line]
    assert (code, len(said)) == (0, 1)


@pytest.mark.parametrize("kind, constant", [("heating", 18.0), ("cooling", 27.0)])
def test_an_empty_profile_of_january_is_filled_with_the_values_it_ran_with(
    kind, constant
):
    day = {str(step): 1 / 144 for step in range(1, 145)}
    assert _split({}, kind) == (constant, {"working_day": day, "holiday": day}, [])


@pytest.mark.parametrize("kind, never", [("Heating", 0.0), ("Cooling", 100.0)])
def test_an_empty_profile_of_april_stays_empty(kind, never):
    """The loader fills it as April did: the room is never heated, or never cooled."""
    old = f"{kind}SetpointTemperatureProfile"
    new = f"profile_setpoint_temperature_{kind.lower()}_air"
    document, _ = _convert(
        "2025.12",
        _archetype(old, {}) | {"model": {"physics": {"stebbsmethod": 1}}},
    )
    assert document["sites"][0]["properties"]["building_archetype"] == {new: {}}
    empty = {f"sites[0].properties.building_archetype.{old}": {}}
    config = SUEWSConfig.from_dict(_sample(APRIL, empty, schema_version="2025.12"))
    profile = getattr(config.sites[0].properties.building_archetype, new)
    day = {str(step): never for step in range(1, 145)}
    assert (profile.working_day, profile.holiday) == (day, day)


@pytest.mark.parametrize(
    "site, advice",
    [
        ({"properties": {"irrigation": {"daywat": {"monday": " 0.0 "}}}}, None),
        ({"properties": {"irrigation": {"daywat": {"monday": False}}}}, "asymmetric"),
        ({"initial_states": {"grass": {"sdd_id": {"value": " 0.0"}}}}, None),
        ({"initial_states": {"grass": {"sdd_id": {"value": "1.5"}}}}, "non-zero"),
    ],
)
def test_advice_reads_a_number_in_quotes_as_that_number(site, advice):
    _, said = _convert("2026.6.dev18", {"sites": [site]})
    assert [advice in line for line in said] == ([True] if advice else [])


def test_notes_with_any_key_that_a_file_can_hold_are_kept():
    notes = yaml.safe_load("{2: two, true: yes, 2026-01-01: new year}")
    document, _ = _convert("2026.6.dev27", {"_metadata": notes})
    assert document["_metadata"] == notes


@pytest.mark.parametrize(
    "wrap",
    [
        list,
        lambda x: {"value": x, "ref": None},
        lambda x: {"value": x, "ref": {"desc": "x"}},
    ],
)
def test_the_memory_of_degree_days_is_complete_or_left_out(wrap):
    def given(values):
        west = {"name": "West", "initial_states": {"hdd_id": wrap(values)}}
        return {"schema_version": "2026.5", "sites": [{"name": "East"}, west]}

    short = r"sites\[1\] \(West\): initial_states.hdd_id requires 12 entries \(received 11\)"
    for convert in (
        lambda document: to_current_schema(document).document,
        SchemaMigrator().migrate,
    ):
        converted = convert(given([0.5] * 12))
        assert converted["sites"][1]["initial_states"]["hdd_id"] == [0.5] * 12
        with pytest.raises(YamlUpgradeError, match=short):
            convert(given([0.5] * 11))


@pytest.mark.parametrize("key", [{"version": "2025.8.1"}, {"config_version": "v1.0"}])
def test_the_keys_before_labels_are_dropped_once_the_user_names_the_release(key):
    document = _sample(JUNE, **key)

    converted = to_current_schema(document, from_ver=JUNE).document

    assert not key.keys() & converted.keys()
    assert converted["schema_version"] == CURRENT_SCHEMA_VERSION
    assert document == _sample(JUNE, **key)


def test_a_section_nobody_knows_is_refused_whatever_release_the_user_names(tmp_path):
    document = _sample(JUNE, version="2025.8.1", unknown_section=True)
    source, target = _write(tmp_path / "old.yml", document), tmp_path / "new.yml"
    refusals = {
        "to_current_schema": _refusal(
            lambda: to_current_schema(document, from_ver=JUNE)
        ),
        "migrate": _refusal(
            lambda: SchemaMigrator().migrate(document, from_version=JUNE)
        ),
        "upgrade_yaml": _refusal(lambda: upgrade_yaml(source, target, from_ver=JUNE)),
        "convert": _failure("convert", "-f", JUNE, "-i", source, "-o", target),
    }
    assert _without("unknown_section", refusals) == {}
    assert not target.exists()


# -- An older schema as the target --------------------------------------------

#: The label that each release wrote into its files.
WRITTEN = dict(zip(ALL, ("2025.10", "0.1", "2025.12", "2025.12", "2026.5")))


def _to(schema, document, source=None):
    with pytest.warns(UserWarning, match="older than"):
        return SchemaMigrator().migrate(document, source, schema)


@pytest.mark.parametrize("release", ALL)
def test_a_file_that_keeps_its_schema_only_gets_the_label(release):
    for label in ({}, {"schema_version": release}):
        document = _sample(release, **label)
        kept = _to(LINEAGES[release], document, release)
        assert kept == document | {"schema_version": WRITTEN[release]}
        assert document == _sample(release, **label)


def test_a_file_that_the_user_calls_current_only_gets_the_label():
    document = {"schema_version": "0.1", "model": {"physics": {}}, "sites": []}
    converted = to_current_schema(document, from_ver=CURRENT_SCHEMA_VERSION)
    assert converted.document == document | {"schema_version": CURRENT_SCHEMA_VERSION}


@pytest.mark.parametrize("release", [OCTOBER, NOVEMBER, JANUARY])
def test_a_file_can_be_converted_to_the_schema_of_april(release):
    converted = _to("2026.4", _sample(release), release)
    assert converted["schema_version"] == "2025.12"
    assert resolve_document_schema(converted) == "2026.4"


def test_a_file_is_written_with_the_schema_the_user_names(tmp_path):
    source = _write(tmp_path / "old.yml", {"schema_version": "2025.10", "name": "x"})
    new = tmp_path / "new"
    new.mkdir()
    options = "--target-version", "2026.4", "-o", new
    with pytest.warns(UserWarning, match="older than"):
        migrate_config_file(str(source), str(new / "1.yml"), to_version="2026.4")
    code, printed = _suews("schema", "migrate", "--format", "json", *options, source)
    answer = json.loads(printed)
    assert (code, answer["data"]["target_version"]) == (0, "2026.4")
    [done] = answer["data"]["results"]
    assert done["migration"] == "2025.10 -> 2026.4"
    [warning] = answer["warnings"]
    assert "older than the current" in warning
    written = [read_yaml(content) for content in _on_disk(new).values()]
    assert written == [{"schema_version": "2026.4", "name": "x"}] * 2


def test_a_schema_that_nobody_knows_is_refused_as_the_target(tmp_path):
    source = _write(tmp_path / "old.yml", {"schema_version": "2025.10", "name": "x"})
    before, new = _on_disk(tmp_path), tmp_path / "new"
    command = "schema", "migrate", "--target-version", "2099.1", source, "-o", new
    refusals = {
        "migrate_config_file": _refusal(
            lambda: migrate_config_file(str(source), str(new), to_version="2099.1")
        ),
        "schema migrate": _failure(*command),
        "schema migrate --format json": json.loads(
            _failure(*command, "--format", "json")
        )["errors"][0]["message"],
    }
    unknown = "No migration path available for unknown schema '2099.1'"
    assert _without(unknown, refusals) == {}
    assert _on_disk(tmp_path) == before


@pytest.mark.parametrize(
    "source, target",
    [
        (JUNE, "2026.4"),
        (NOVEMBER, "2026.1"),
        (OCTOBER, "2025.11"),
        (CURRENT_SCHEMA_VERSION, "2099.1"),
        ("2099.1", "2099.1"),
        ("2099.1", CURRENT_SCHEMA_VERSION),
    ],
)
def test_a_step_that_no_release_took_is_refused(source, target):
    refusal = _refusal(lambda: SchemaMigrator().migrate({"name": "x"}, source, target))
    assert "No migration path" in refusal


def test_a_target_that_two_releases_share_is_checked_against_the_content():
    """The oldest files can become "0.1" if the content shows whose "0.1" it is."""
    metadata = {"version": "2024.1", "config_version": "v1.0"}
    assert _to("0.1", _sample(NOVEMBER, **metadata)) == _sample(
        NOVEMBER, schema_version="0.1"
    )
    refusal = _refusal(lambda: SchemaMigrator().migrate(metadata, to_version="0.1"))
    assert "Cannot verify historical target 0.1" in refusal
    assert "several releases fit" in refusal


def test_a_file_of_another_release_is_not_written_with_an_older_label():
    """Only the releases before April knew this name."""
    document = _site(properties={"stebbs": {"ApplianceRating": 1}})
    refusal = _refusal(lambda: SchemaMigrator().migrate(document, JUNE, "2026.5"))
    assert "Cannot verify historical target 2026.5" in refusal
    assert "no release fits" in refusal


def test_a_migration_step_added_to_one_migrator_belongs_to_it():
    migrator = SchemaMigrator()
    migrator.migration_handlers["1.0", "1.1"] = lambda document: document | {"seen": 1}
    document = {"schema_version": "1.0"}
    with pytest.warns(UserWarning, match="older than"):
        migrated = migrator.migrate(document, "1.0", "1.1")
    assert migrated == {"schema_version": "1.1", "seen": 1}
    assert document == {"schema_version": "1.0"}
    refusal = _refusal(lambda: SchemaMigrator().migrate(document, "1.0", "1.1"))
    assert "No migration path" in refusal


@pytest.mark.parametrize(
    "release, answer",
    [
        (JANUARY, "Compatible"),
        (APRIL, "Compatible"),
        (NOVEMBER, "Incompatible"),
    ],
)
def test_the_version_command_compares_the_content_with_the_label(
    release, answer, tmp_path
):
    source = _write(tmp_path / "old.yml", _sample(release, schema_version="2025.12"))
    _, printed = _suews("schema", "version", source)
    assert re.search(rf"\b{answer}\b", printed), printed


# -- Files that a conversion leaves alone -------------------------------------

OLD = b"# Keep this comment\nschema_version: '2026.6.dev27'\nname: original\n"


def _files(folder, *names, text=OLD):
    """Write *text* to files below *folder*, which is created where needed."""
    paths = [folder / name for name in names]
    for path in paths:
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_bytes(text)
    return paths


def _on_disk(folder):
    return {path: path.read_bytes() for path in folder.rglob("*") if path.is_file()}


@pytest.mark.os_compat
@pytest.mark.parametrize(
    "left, right, same",
    [
        ("a.yml", "a.yml", True),
        ("a.yml", "b.yml", False),
        ("a.yml", "hard.yml", True),
        ("a.yml", "./new/../a.yml", True),
        ("new/a.yml", "other/a.yml", False),
        # Names that a file system may take for one, before either of them exists.
        ("new/caf\u00e9.yml", "new/cafe\u0301.yml", True),
        ("new/Site.yml", "new/site.yml", True),
        ("NEW/site.yml", "new/site.yml", True),
        ("Site.yml", "site.yml", None),
    ],
)
def test_two_paths_are_one_file(left, right, same, tmp_path):
    """None: a file in the folder shows whether capitals make a difference there."""
    (source,) = _files(tmp_path, "a.yml")
    (tmp_path / "hard.yml").hardlink_to(source)
    expected = (tmp_path / "A.YML").exists() if same is None else same
    assert _same_file(tmp_path / left, tmp_path / right) is expected
    assert len(_on_disk(tmp_path)) == 2


def _table_run(folder, name="RunControl.nml", path="./tables/", table="tables/a.txt"):
    """The two files of a table run that the converter looks at first."""
    (control,) = _files(folder, name)
    text = f"&RunControl\n FileInputPath = {path!r}\n/\n"
    control.write_text(text, encoding="utf-8")
    return [control, *_files(folder, table, text=b"a table")]


def _failed_convert(old, new, *options):
    raise YamlUpgradeError(_failure("convert", "-i", old, "-o", new, *options))


@pytest.fixture(params=["hardlink_to", "symlink_to"])
def link(request):
    """Give an existing file a second name, by each of the two kinds of link."""

    def make(new, old):
        try:
            getattr(new, request.param)(old)
        except OSError:
            pytest.skip("this file system has no such links")

    return make


#: Each converter of one file into another.
CONVERTERS = {
    "upgrade_yaml": upgrade_yaml,
    "migrate_config_file": lambda old, new: migrate_config_file(str(old), str(new)),
    "suews convert": _failed_convert,
    "suews convert --json": lambda old, new: _failed_convert(old, new, "--json"),
    "convert_to_yaml": lambda old, new: convert_to_yaml(str(old), str(new)),
}


@pytest.mark.parametrize("way", CONVERTERS)
def test_no_converter_writes_over_its_input(way, link, tmp_path):
    name = "state.csv" if way == "convert_to_yaml" else "old.yml"
    (source,) = _files(tmp_path, name)
    target = tmp_path / "new.yml"
    link(target, source)
    refusal = _refusal(lambda: CONVERTERS[way](source, target))
    assert "Refusing to overwrite input file" in refusal
    assert source.read_bytes() == OLD


@pytest.mark.os_compat
@pytest.mark.parametrize(
    "path, table",
    [
        ("./tables/", "tables/a.txt"),
        (" tables/", "tables/a.txt"),
        (" tables/", " tables/a.txt"),
        ("./tables/", "Input/a.txt"),
        ("./tables/", "a.txt"),
        ("./tables/", "tables/b.nml"),
    ],
)
def test_a_table_conversion_writes_over_none_of_its_tables(path, table, link, tmp_path):
    """The two loaders differ in how they read a path that starts with a space."""
    control, source = _table_run(tmp_path, path=path, table=table)
    target = tmp_path / "new.yml"
    link(target, source)
    refusal = _refusal(lambda: convert_to_yaml(str(control), str(target)))
    assert "Refusing to overwrite input file" in refusal
    assert source.read_bytes() == b"a table"


@pytest.mark.parametrize(
    "names, used, reason",
    [
        (
            ["RunControl.nml", "runcontrol.nml"],
            "RunControl.nml",
            "Conflicting RunControl",
        ),
        (
            ["RunControl.nml", "runcontrol.nml"],
            "runcontrol.nml",
            "Conflicting RunControl",
        ),
        (
            ["RunControl.nml", "other.nml"],
            "other.nml",
            "Use the canonical RunControl.nml",
        ),
        (["other.nml"], "other.nml", "RunControl.nml not found"),
    ],
)
def test_a_table_run_has_one_control_file(names, used, reason, tmp_path):
    _files(tmp_path, *names)
    if len(_on_disk(tmp_path)) < len(names):
        pytest.skip("this file system holds one of the two names")
    source, target = tmp_path / used, tmp_path / "new.yml"
    refusals = {
        "convert_to_yaml": _refusal(lambda: convert_to_yaml(str(source), str(target))),
        "convert": WAYS["suews convert"](None, source, target),
        "convert --json": WAYS["suews convert --json"](None, source, target),
    }
    assert _without(reason, refusals) == {}
    assert len(_on_disk(tmp_path)) == len(names)


def test_a_control_file_without_a_readable_input_path_is_refused(tmp_path):
    control, source = _table_run(tmp_path)
    control.write_text("&RunControl\n FileInputPath = 42\n/\n", encoding="utf-8")
    target = tmp_path / "new.yml"
    target.hardlink_to(source)
    command = ("convert", "-f", "2024a", "-i", control, "-o", target)
    refusals = {
        "convert_to_yaml": _refusal(lambda: convert_to_yaml(str(control), str(target))),
        "convert": _failure(*command),
        "convert --json": json.loads(_failure(*command, "--json"))["errors"][0][
            "message"
        ],
    }
    assert _without("FileInputPath", refusals) == {}


@pytest.mark.parametrize(
    "outputs",
    [
        ("new.yml", "forcing.txt", "n.json"),
        ("new.yml", "new.txt", "earlier.json"),
        ("out/caf\u00e9", "out/cafe\u0301", "n.json"),
    ],
)
def test_a_soil_moisture_conversion_writes_new_files_only(outputs, tmp_path):
    inputs = _files(tmp_path, "in/old.yml", "forcing.txt")
    _files(tmp_path, "earlier.json")
    paths = [*inputs, *(tmp_path / name for name in outputs)]
    refusal = _refusal(lambda: convert_soil_observation_files(*paths))
    assert "must be new, distinct paths" in refusal
    assert list(_on_disk(tmp_path).values()) == [OLD] * 3


@pytest.mark.os_compat
@pytest.mark.parametrize("options", [[], ["--dry-run"]])
@pytest.mark.parametrize(
    "names, output, reason",
    [
        # The last two of three share a name, and the first is not written either.
        (["a/x.yml", "a/site.yml", "b/site.yml"], "out", "same migration output"),
        (["a/caf\u00e9.yml", "b/cafe\u0301.yml"], "out", "same migration output"),
        (["a/Site.yml", "b/site.yml"], "out", "same migration output"),
        (["cfg.yml"], ".", "overwrite an input file"),
        (["cfg.yml", "cfg.migrated.yml"], None, "overwrite an input file"),
    ],
)
def test_a_batch_that_would_lose_a_file_writes_nothing(
    names, output, reason, options, tmp_path
):
    sources = _files(tmp_path, *names)
    where = ["-o", tmp_path / output] if output else []
    printed = _failure("schema", "migrate", *options, *where, *sources)
    assert reason in " ".join(printed.split())
    assert len(_on_disk(tmp_path)) == len(names)


def test_a_dry_run_says_what_would_be_written(tmp_path):
    (source,) = _files(tmp_path, "old.yml")
    dry_run = "schema", "migrate", "--dry-run", source
    code, printed = _suews(*dry_run)
    json_code, document = _suews(*dry_run, "--format", "json")
    assert (code, json_code, "Would migrate" in printed) == (0, 0, True)
    assert json.loads(document)["data"]["results"][0]["status"] == "would_migrate"
    assert _on_disk(tmp_path) == {source: OLD}


def test_a_migrated_file_lands_beside_its_source_and_replaces_nothing(tmp_path):
    (source,) = _files(tmp_path, "old.yaml")
    migrate_config_file(str(source))
    written = _on_disk(tmp_path)
    migrated = tmp_path / "old.migrated.yml"
    assert written.keys() == {source, migrated}
    assert written[source] == OLD
    assert check_migration_needed(str(source))
    assert not check_migration_needed(str(migrated))
    with pytest.raises(FileExistsError):
        migrate_config_file(str(source))
    assert _on_disk(tmp_path) == written


@pytest.mark.parametrize("target", ["2026.5", JUNE, "2026.5.dev14"])
def test_a_file_that_has_the_target_schema_is_not_written_again(target, tmp_path):
    source = _write(tmp_path / "june.yml", _sample(JUNE, schema_version="2026.5"))
    before = _on_disk(tmp_path)
    options = ("--from", JUNE, "--target-version", target, "-o", tmp_path)
    code, printed = _suews("schema", "migrate", *options, source)
    assert (code, "Already at target version" in printed) == (0, True)
    assert _on_disk(tmp_path) == before


def test_a_failed_conversion_leaves_the_earlier_result(tmp_path):
    """June accepted a boolean in a profile; today it is refused at the very end."""
    profile = "profile_setpoint_temperature_cooling_air"
    document = _archetype(profile, _steps(**{"1": True})) | {"model": {}}
    assert resolve_document_schema(document) == "2026.5"
    source = _write(tmp_path / "old.yml", document)
    (target,) = _files(tmp_path, "new.yml", text=b"previous result")
    refusal = _refusal(lambda: migrate_config_file(str(source), str(target)))
    assert f"{profile}.working_day" in refusal
    assert target.read_bytes() == b"previous result"


# -- Files that hold no configuration -----------------------------------------


@pytest.mark.parametrize("text", ["false", "0", "0.0", "", "null", "[]", '""', "text"])
def test_a_file_without_a_mapping_is_refused(text, tmp_path):
    (source,) = _files(tmp_path, "old.yml", text=text.encode())
    assert "mapping" in _refusal(lambda: upgrade_yaml(source, tmp_path / "new.yml"))
    assert list(tmp_path.iterdir()) == [source]


@pytest.mark.parametrize("text", [b"null", b"[]"])
@pytest.mark.parametrize("source", [None, JUNE])
def test_each_converter_refuses_a_file_without_a_mapping(source, text, tmp_path):
    old, forcing = _files(tmp_path, "old.yml", "forcing.txt", text=text)
    new, table, manifest = (tmp_path / name for name in ("n.yml", "n.txt", "n.json"))
    named = ["--from", source] if source else []
    soil = ["--forcing", forcing, "--forcing-output", table, "--manifest", manifest]
    refusals = {
        "migrate_config_file": _refusal(
            lambda: migrate_config_file(str(old), str(new), from_version=source)
        ),
        "check_migration_needed": _refusal(
            lambda: check_migration_needed(str(old), from_version=source)
        ),
        "convert_soil_observation_files": _refusal(
            lambda: convert_soil_observation_files(
                old, forcing, new, table, manifest, from_ver=source
            )
        ),
        "convert": _failure("convert", "-i", old, "-o", new, *named),
        "convert --json": _failure("convert", "-i", old, "-o", new, "--json", *named),
        "convert --forcing": _failure("convert", "-i", old, "-o", new, *soil, *named),
        "schema migrate": _failure("schema", "migrate", old, "-o", new, *named),
    }
    assert _without("mapping", refusals) == {}
    assert _on_disk(tmp_path) == {old: text, forcing: text}


@pytest.mark.parametrize(
    "text, error",
    [
        ("model: null", "model must be a mapping"),
        ("model: {physics: null}", "model.physics must be a mapping"),
        *(
            (f"model: {{physics: {{soil_moisture: 0, {name}: 0}}}}", CONFLICT)
            for name in ("smdmethod", "smd_method", "soil_moisture_deficit")
        ),
        ("model: [", "expected the node content"),
    ],
)
def test_a_dry_run_of_the_soil_moisture_conversion_lists_the_error(
    text, error, tmp_path
):
    inputs = _files(tmp_path, "old.yml", "forcing.txt", text=text.encode())
    outputs = [tmp_path / name for name in ("new.yml", "new.txt", "n.json")]
    report = convert_soil_observation_files(*inputs, *outputs, dry_run=True)
    (said,) = report["errors"]
    assert error in said
    assert report["completed"] is False
    assert len(_on_disk(tmp_path)) == 2


@pytest.mark.parametrize(
    "options, exit_code",
    [(["--json"], 1), (["--json", "--dry-run"], 1), (["--dry-run"], 2)],
)
def test_the_soil_moisture_command_reports_a_broken_file(options, exit_code, tmp_path):
    """A dry run gives its whole report: alone as text, under "data" as JSON."""
    source, forcing = _files(tmp_path, "old.yml", "forcing.txt", text=b"model: [")
    new, table, manifest = (tmp_path / name for name in ("n.yml", "n.txt", "n.json"))
    soil = ["--forcing", forcing, "--forcing-output", table, "--manifest", manifest]
    code, printed = _suews("convert", "-i", source, "-o", new, *soil, *options)
    assert code == exit_code
    report = json.loads(printed)
    if "--json" in options:
        (error,) = report["errors"]
        assert (report["status"], error["code_name"]) == ("error", "INVALID_YAML")
        report = report["data"]
    if "--dry-run" in options:
        (error,) = report["errors"]
        assert "expected the node content" in error
    assert len(_on_disk(tmp_path)) == 2
