"""A file that fits no release is told where it departs from the closest one (gh#3058)."""

from copy import deepcopy
from functools import cache
from pathlib import Path

from click.testing import CliRunner
import pytest
import yaml

from supy.cmd.suews_cli import cli
from supy.data_model.configuration.departures import (
    closest_departures,
    release_departures,
)
from supy.data_model.configuration.frozen_schema import (
    candidate_releases,
    matching_releases,
)
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.validation.engine import validate_config
from supy.util.converter.yaml_upgrade import (
    NoReleaseFitsError,
    resolve_document_schema,
    upgrade_yaml,
)

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-MIGRATE", "C-ERROR")]
FIXTURES = Path(__file__).resolve().parents[1] / "fixtures" / "release_configs"
JUNE = "2026.6.5"
PROPERTIES = "sites[0].properties"
RELEASES = ("2025.10.15", "2025.11.20", "2026.1.28", "2026.4.3", "2026.6.5")


@cache
def _template(release):
    return yaml.safe_load((FIXTURES / f"{release}.yml").read_text(encoding="utf-8"))


def _document(release=JUNE):
    return deepcopy(_template(release))


def _with(path, value, release=JUNE):
    """Return the saved file of a release with one entry set."""
    document = _document(release)
    node = document
    *parents, last = path
    for step in parents:
        node = node[step]
    node[last] = value
    return document


def _site(*path):
    return ("sites", 0, "properties", *path)


def _physics(name):
    return ("model", "physics", name)


HEAT_PROFILE = ("anthropogenic_emissions", "heat", "ahprof_24hr")
SURFACE_TEMPERATURE = ("sites", 0, "initial_states", "paved", "temperature")

# Each case: where a value is set, the value, and the path, problem code and
# part of the text of every departure expected.
CASES = {
    "unknown field": (
        _site("latt"), 1, [(f"{PROPERTIES}.latt", "field.unknown", "nearest known name: 'lat'")]
    ),
    "unknown field without a near name": (
        _site("qqqq"), 1, [(f"{PROPERTIES}.qqqq", "field.unknown", "unknown field")]
    ),
    "unknown key in a value block": (
        _site("z"), {"value": 10, "reff": 1},
        [(f"{PROPERTIES}.z.reff", "field.unknown", "nearest known name: 'ref'")],
    ),
    "misspelt required key is reported once": (
        _site("z"), {"valu": 10},
        [(f"{PROPERTIES}.z.valu", "field.unknown", "nearest known name: 'value'")],
    ),
    "unknown scheme name": (
        _physics("net_radiation"), {"value": "ldown_aire"},
        [("model.physics.net_radiation", "scheme.unknown_name",
          "unknown scheme name 'ldown_aire' (nearest known name: 'ldown_air'); valid names: forcing,")],
    ),
    "unknown scheme name, bare": (
        _physics("snow"), "maybe",
        [("model.physics.snow", "scheme.unknown_name", "valid names: disabled, enabled")],
    ),
    "unknown scheme code": (
        _physics("net_radiation"), {"value": 99},
        [("model.physics.net_radiation.value", "value.not_allowed", "99 is not an allowed value")],
    ),
    "wrong type": (
        _site("z"), {"value": "ten"},
        [(f"{PROPERTIES}.z.value", "value.wrong_type", "expected a number, got 'ten'")],
    ),
    "wrong type, bare": (
        _site("z"), "ten",
        [(f"{PROPERTIES}.z", "value.wrong_type", "expected a mapping or a number, got 'ten'")],
    ),
    "wrong container": (
        ("sites",), {}, [("sites", "value.wrong_type", "expected a list, got a mapping")]
    ),
    "wrong control block": (
        ("model", "control"), 1,
        [("model.control", "value.wrong_type", "expected a mapping, got 1")],
    ),
    "wrong type in a list": (
        SURFACE_TEMPERATURE, {"value": [1, 2, 3, 4, "x"]},
        [("sites[0].initial_states.paved.temperature.value[4]", "value.wrong_type", "got 'x'")],
    ),
    "wrong length": (
        SURFACE_TEMPERATURE, [1, 2],
        [("sites[0].initial_states.paved.temperature", "value.invalid",
          "expected at least 5 entries, got 2")],
    ),
    "timezone": (
        _site("timezone"), 3.1,
        [(f"{PROPERTIES}.timezone", "value.invalid", "expected a known timezone offset, got 3.1")],
    ),
    "timezone in a value block": (
        _site("timezone"), {"value": "UTC", "reff": 1},
        [(f"{PROPERTIES}.timezone.value", "value.invalid", "expected a number, got 'UTC'"),
         (f"{PROPERTIES}.timezone.reff", "field.unknown", "'ref'")],
    ),
    "every bad hour of a profile": (
        _site(*HEAT_PROFILE), {"working_day": {1: "x", 2: "y"}, "holiday": {1: 1}},
        [(f"{PROPERTIES}.{'.'.join(HEAT_PROFILE)}.working_day.{hour}", "value.invalid", "expected a number, got ")
         for hour in (1, 2)],
    ),
    "nested scheme block": (
        _physics("net_radiation"), {"narp": {"ldown": "x"}},
        [("model.physics.net_radiation.narp.ldown", "scheme.unknown_name",
          "valid names: observed, cloud, air")],
    ),
    "field missing from a nested scheme block": (
        _physics("net_radiation"), {"narp": {"cloudy": 1}},
        [("model.physics.net_radiation.narp.cloudy", "field.unknown", "unknown field"),
         ("model.physics.net_radiation.narp.ldown", "field.missing", "required")],
    ),
    "empty scheme block": (
        _physics("storage_heat"), {},
        [("model.physics.storage_heat", "field.missing", "needs one of the fields value, ")],
    ),
    "unknown field of a nested option": (
        _physics("storage_heat"), {"ohm": {"includeqf": True}},
        [("model.physics.storage_heat.ohm.includeqf", "field.unknown", "'include_qf'")],
    ),
    "known names that do not combine": (
        _physics("emissions"),
        {"heat": "j11", "co2": {"anthropogenic": "none", "biogenic": "rectangular"}},
        [("model.physics.emissions.co2.biogenic", "scheme.incompatible", "'rectangular'")],
    ),
    "field missing beside a block": (
        _physics("emissions"), {"co2": {"anthropogenic": "none", "biogenic": "none"}},
        [("model.physics.emissions.heat", "field.missing", "required")],
    ),
    "misspelt field of a block with several forms": (
        _physics("emissions"), {"heat": "j11", "co2": {"antropogenic": "none", "biogenic": "none"}},
        [("model.physics.emissions.co2.antropogenic", "field.unknown", "'anthropogenic'")],
    ),
    "unknown scheme name in a block with several forms": (
        _physics("emissions"),
        {"heat": "j11", "co2": {"anthropogenic": "none", "biogenic": "rectangulr"}},
        [("model.physics.emissions.co2.biogenic", "scheme.unknown_name", "'rectangular'")],
    ),
    "known fields that do not combine": (
        _physics("storage_heat"), {"value": 1, "ohm": {}},
        [("model.physics.storage_heat.ohm", "scheme.incompatible", "'ohm' does not go with")],
    ),
    "field of another scheme": (
        _physics("net_radiation"), {"forcing": {"ldown": "x"}},
        [("model.physics.net_radiation.forcing.ldown", "scheme.incompatible", "'ldown'")],
    ),
    "empty block of a nested option": (
        _physics("storage_heat"), {"ohm": {}},
        [("model.physics.storage_heat.ohm", "field.missing", "needs one of the fields value, ")],
    ),
    "two spellings of one field": (
        _physics("netradiationmethod"), 1,
        [("model.physics.netradiationmethod", "field.spelling_clash", "'net_radiation'")],
    ),
    "older block with the newer field": (
        ("model", "control"), {"output_file": {"dir": 3}},
        [("model.control.output_file.dir", "value.wrong_type", "expected text, got 3")],
    ),
    "nested block under another spelling": (
        ("model", "physics"), {"netradiationmethod": {"narp": {"ldown": "x"}}},
        [("model.physics.netradiationmethod.narp.ldown", "scheme.unknown_name", "observed")],
    ),
    "older spelling keeps its own path": (
        ("model", "control"), {"forcing_file": {"value": [1]}, "output_file": {"path": 3}},
        [("model.control.forcing_file.value[0]", "value.wrong_type", "expected text, got 1"),
         ("model.control.output_file.path", "value.wrong_type", "expected text, got 3")],
    ),
}


@pytest.mark.parametrize("case", CASES)
def test_each_kind_of_departure_is_named_at_its_place(case):
    path, value, expected = CASES[case]
    document = _with(path, value)
    before = deepcopy(document)

    found = release_departures(document, JUNE)

    assert document == before
    assert [(item.path, item.code) for item in found] == [item[:2] for item in expected]
    for item, (*_, text) in zip(found, expected, strict=True):
        assert text in item.detail


@pytest.mark.parametrize("release", RELEASES)
def test_departures_agree_with_the_match(release):
    """A release has no departures exactly when the document fits it."""
    document = _document(release)
    fits = matching_releases(document, None)
    assert release in fits
    for candidate in candidate_releases(None):
        assert (not release_departures(document, candidate)) == (candidate in fits)


def test_the_closest_release_is_the_one_with_fewest_departures():
    document = _with(_site("latt"), 1, release="2025.11.20")

    release, found = closest_departures(document, candidate_releases(None))

    assert release == "2025.11.20"
    assert [item.path for item in found] == [f"{PROPERTIES}.latt"]


def test_the_newest_of_equally_close_releases_is_taken():
    assert closest_departures({"namee": 1}, ["2025.10.15", JUNE, "2026.4.3"])[0] == JUNE


def _faulty_file(tmp_path, label="2026.5"):
    document = _with(_physics("net_radiation"), {"value": "not_a_scheme"})
    site = document["sites"][0]["properties"]
    site["latt"] = site.pop("lat")
    site["timezone"] = 3.1
    site["z"] = {"value": "ten"}
    if label is None:
        del document["schema_version"]
    else:
        document["schema_version"] = label
    path = tmp_path / "older.yml"
    path.write_text(yaml.safe_dump(document, sort_keys=False), encoding="utf-8")
    return path, document


FAULTY_PLACES = [
    ("model.physics.net_radiation", "scheme.unknown_name"),
    (f"{PROPERTIES}.latt", "field.unknown"),
    (f"{PROPERTIES}.timezone", "value.invalid"),
    (f"{PROPERTIES}.z.value", "value.wrong_type"),
]


@pytest.mark.parametrize(
    ("route", "label"),
    [
        ("upgrade_yaml", "2026.5"),
        ("upgrade_yaml", None),
        ("convert", "2026.5"),
        ("migrate", "2026.5"),
        ("load", "2026.5"),
    ],
)
def test_every_converting_route_names_the_same_places(tmp_path, route, label):
    """All faults are named in one run, and the file is still refused."""
    source, _ = _faulty_file(tmp_path, label)
    target = tmp_path / "out" / "new.yml"
    target.parent.mkdir()
    if route == "upgrade_yaml":
        with pytest.raises(NoReleaseFitsError) as caught:
            upgrade_yaml(source, target)
        message = str(caught.value)
    elif route == "load":
        with pytest.raises(ValueError, match="no release fits") as caught:
            SUEWSConfig.from_yaml(str(source))
        message = str(caught.value)
    else:
        args = {
            "convert": ["convert", "-i", str(source), "-o", str(target)],
            "migrate": ["schema", "--quiet", "migrate", "-o", str(target.parent), str(source)],
        }[route]
        result = CliRunner().invoke(cli, args)
        assert result.exit_code == 1
        message = result.output

    assert "no release fits" in message
    assert f"differs from the closest release, {JUNE}, in 4 places" in message
    listed = [line[2:].split(": ")[0] for line in message.splitlines() if line.startswith("- ")]
    assert listed == [path for path, _ in FAULTY_PLACES]
    assert list(target.parent.iterdir()) == []


@pytest.mark.parametrize("source", ["file", "mapping"])
def test_validate_reports_one_finding_for_each_place(tmp_path, source):
    path, document = _faulty_file(tmp_path)

    report = validate_config(path if source == "file" else document)

    head, *places = report.errors
    assert (head.code, head.yaml_path) == ("document.schema_unsupported", "schema_version")
    assert "in 4 places" in head.message
    assert "not_a_scheme" not in head.message
    assert [(issue.yaml_path, issue.code) for issue in places] == FAULTY_PLACES
    assert {issue.rule_id for issue in places} == {"schema_version"}


def test_validate_command_prints_each_place(tmp_path, monkeypatch):
    path, _ = _faulty_file(tmp_path)
    monkeypatch.chdir(tmp_path)

    result = CliRunner().invoke(cli, ["validate", str(path)])

    assert result.exit_code == 1
    for place, _ in FAULTY_PLACES:
        assert f"schema_version: {place}: " in result.output


def test_a_file_far_from_every_candidate_lists_the_first_places():
    """A June file under an October label has hundreds of departures."""
    document = _document()
    document["schema_version"] = "0.1"

    with pytest.raises(NoReleaseFitsError) as caught:
        resolve_document_schema(document)

    listed = [line for line in str(caught.value).splitlines() if line.startswith("- ")]
    assert len(listed) == len(caught.value.departures) == NoReleaseFitsError.LISTED
    assert f"(the first {NoReleaseFitsError.LISTED} are listed)" in caught.value.summary


def test_wrapped_hdd_list_is_not_a_departure():
    """The match accepts a wrapped hdd_id list, so the report does not name it."""
    document = _with(_site("latt"), 1)
    document["sites"][0]["initial_states"]["hdd_id"] = {"value": [0.0] * 12}

    with pytest.raises(NoReleaseFitsError) as caught:
        resolve_document_schema(document)

    assert [item.path for item in caught.value.departures] == [f"{PROPERTIES}.latt"]
