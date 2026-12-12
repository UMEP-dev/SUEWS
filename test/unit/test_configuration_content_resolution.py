"""Resolve release shapes from content without choosing between multiple fits."""

import ast
from copy import deepcopy
import importlib
import inspect
import itertools
from pathlib import Path
from types import MappingProxyType

from click.testing import CliRunner
import pytest
import yaml

import supy
from supy.cmd.suews_cli import cli
from supy.data_model.configuration import CURRENT_SCHEMA_VERSION, frozen_schema
from supy.data_model.configuration.frozen_schema import matching_releases
from supy.data_model.configuration.migration import SchemaMigrator
from supy.data_model.core import field_names as ledger
from supy.data_model.core.config import SUEWSConfig, convert_to_current_schema
from supy.data_model.validation import engine
from supy.data_model.validation.engine import validate_config
from supy.data_model.validation.pipeline.document import deep_freeze
from supy.util.converter import yaml_upgrade
from supy.util.converter.soil_forcing import (
    CONFLICT as SOIL_CONTRACT_CONFLICT,
    convert_soil_observation_files,
)
from supy.util.converter.yaml_upgrade import (
    YamlUpgradeError,
    resolve_document_schema,
    to_current_schema,
    upgrade_yaml,
)

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-MIGRATE", "C-SCHEMA")]
FIXTURES = Path(__file__).resolve().parents[1] / "fixtures" / "release_configs"


def release_document(release):
    return yaml.safe_load((FIXTURES / f"{release}.yml").read_text(encoding="utf-8"))


def test_r12_model_validate_recursive_raw_snapshot():
    raw = {}
    raw["self"] = raw
    with pytest.raises(ValueError, match="recursive alias"):
        SUEWSConfig.model_validate({"_yaml_raw": raw})


def test_unlabelled_library_conversion(tmp_path):
    document = release_document("2026.4.3")
    document.pop("schema_version", None)
    source, target = tmp_path / "source.yml", tmp_path / "target.yml"
    source.write_text(yaml.safe_dump(document), encoding="utf-8")
    upgrade_yaml(source, target)
    assert (
        yaml.safe_load(target.read_text(encoding="utf-8"))["schema_version"]
        == CURRENT_SCHEMA_VERSION
    )


def test_nested_library_conversion_refuses_guess(tmp_path):
    document = release_document("2025.10.15")
    document["schema_version"] = "0.1"
    source, target = tmp_path / "source.yml", tmp_path / "target.yml"
    source.write_text(yaml.safe_dump(document), encoding="utf-8")
    with pytest.raises(
        YamlUpgradeError, match=r"2025.10.15.*2025.11.20.*-f <release tag>"
    ):
        upgrade_yaml(source, target)
    assert not target.exists()


@pytest.mark.parametrize(
    "release", ["2025.10.15", "2025.11.20", "2026.1.28", "2026.4.3", "2026.6.5"]
)
def test_release_sample_fits_own_shape(release):
    document = release_document(release)
    original = deepcopy(document)
    assert release in matching_releases(document)
    assert document == original


@pytest.mark.parametrize(
    "release", ["2025.10.15", "2025.11.20", "2026.1.28", "2026.4.3", "2026.6.5"]
)
def test_release_saved_file_fits_own_shape(release):
    document = yaml.safe_load(
        (FIXTURES / "saved" / f"{release}.yml").read_text(encoding="utf-8")
    )
    assert release in matching_releases(document)


@pytest.mark.parametrize(
    ("release", "expected"),
    [
        ("2025.10.15", {"2025.10.15", "2025.11.20"}),
        ("2025.11.20", {"2025.11.20"}),
    ],
)
def test_r12_saved_release_resolution(release, expected, tmp_path):
    """Both saves carry 0.1, unlike the unlabelled packaged October sample."""

    def check_written(path, expected_roof):
        written = yaml.safe_load(path.read_text(encoding="utf-8"))
        assert written["schema_version"] == CURRENT_SCHEMA_VERSION
        arch = written["sites"][0]["properties"]["building_archetype"]
        roof = arch["fraction_heat_capacity_roof_external"]
        assert (roof["value"] if isinstance(roof, dict) else roof) == expected_roof
        assert SUEWSConfig.from_yaml(path).schema_version == CURRENT_SCHEMA_VERSION

    source = FIXTURES / "saved" / f"{release}.yml"
    document = yaml.safe_load(source.read_text(encoding="utf-8"))
    assert document["schema_version"] == "0.1"
    assert set(matching_releases(document, "0.1")) == expected
    assert set(matching_releases(document)) == expected

    target = tmp_path / "inferred.yml"
    args = ["convert", "-i", str(source), "-o"]
    runner = CliRunner()
    result = runner.invoke(cli, [*args, str(target)])
    if len(expected) > 1:
        message = "several releases fit: 2025.10.15, 2025.11.20"
        with pytest.raises(ValueError) as error:
            SUEWSConfig.from_yaml(source)
        assert message in str(error.value)
        assert result.exit_code == 1
        assert message in result.output
        assert "-f <release tag>" in result.output
        assert not target.exists()
    else:
        assert SUEWSConfig.from_yaml(source).schema_version == CURRENT_SCHEMA_VERSION
        assert result.exit_code == 0, result.output
        check_written(target, 1.0)

    explicit = tmp_path / "explicit.yml"
    result = runner.invoke(cli, [*args, str(explicit), "-f", release])
    assert result.exit_code == 0, result.output
    check_written(explicit, 0.2 if release == "2025.10.15" else 1.0)


@pytest.mark.parametrize("label", [None, "0.1", "2025.12", "2026.5"])
def test_no_fit_names_candidates_and_override(label, tmp_path):
    document = {"unknown_section": True}
    if label is not None:
        document["schema_version"] = label
    source, target = tmp_path / "source.yml", tmp_path / "target.yml"
    source.write_text(yaml.safe_dump(document), encoding="utf-8")
    result = CliRunner().invoke(cli, ["convert", "-i", str(source), "-o", str(target)])
    assert result.exit_code != 0
    assert "no release fits" in result.output
    assert "Candidates:" in result.output
    assert "-f <release tag>" in result.output
    assert not target.exists()


@pytest.mark.parametrize("label", [None, "0.1"])
def test_cli_nested_fit_requires_explicit_release(label, tmp_path):
    document = release_document("2025.10.15")
    document.pop("schema_version", None)
    if label is not None:
        document["schema_version"] = label
    source, target = tmp_path / "source.yml", tmp_path / "target.yml"
    source.write_text(yaml.safe_dump(document), encoding="utf-8")
    result = CliRunner().invoke(cli, ["convert", "-i", str(source), "-o", str(target)])
    assert result.exit_code != 0
    assert "2025.10.15" in result.output
    assert "2025.11.20" in result.output
    assert "-f <release tag>" in result.output
    result = CliRunner().invoke(
        cli, ["convert", "-i", str(source), "-o", str(target), "-f", "2025.10.15"]
    )
    assert result.exit_code == 0, result.output
    assert target.is_file()


@pytest.mark.parametrize("label", ["2025.12"])
def test_library_migrator_and_loader_select_same_release(label):
    document = release_document("2026.4.3")
    if label is not None:
        document["schema_version"] = label
    else:
        document.pop("schema_version", None)
    assert resolve_document_schema(document) == "2026.4"
    migrated = SchemaMigrator().migrate(document)
    loaded = SUEWSConfig.from_dict(document)
    assert loaded.schema_version == migrated["schema_version"] == CURRENT_SCHEMA_VERSION


def test_frozen_input_forms_keep_unknown_keys_closed():
    document = release_document("2026.6.5")
    document["model"]["physics"]["net_radiation"] = {
        "narp": {"ldown": "air", "unknown": 1}
    }
    assert matching_releases(document, "2026.5") == []


def test_frozen_input_forms_accept_readable_wrappers_and_numeric_profiles():
    document = release_document("2026.6.5")
    document["model"]["physics"]["stebbs"]["parameter_source"] = {"value": " DEFAULT "}
    profiles = document["sites"][0]["properties"]["anthropogenic_emissions"]["heat"]
    day = profiles["popprof_24hr"]["working_day"]
    day[next(iter(day))] = "1.25e2"
    assert matching_releases(document, "2026.5") == ["2026.6.5"]


@pytest.mark.parametrize("master", [0, 1, 2, {"value": 1}])
def test_release_accepts_legacy_stebbs_master_value_forms(master):
    document = release_document("2026.6.5")
    document["model"]["physics"]["stebbs"] = master
    assert matching_releases(document, "2026.5") == ["2026.6.5"]


@pytest.mark.parametrize(
    ("label", "release", "lineage"),
    [
        (None, "2026.4.3", "2026.4"),
        ("0.1", "2025.11.20", "2025.12"),
        ("2025.12", "2026.4.3", "2026.4"),
        ("2026.5", "2026.6.5", "2026.5"),
        (0.1, "2025.11.20", "2025.12"),
        (2025.12, "2026.4.3", "2026.4"),
        (2026.5, "2026.6.5", "2026.5"),
    ],
)
def test_unique_fit_converter_routes(label, release, lineage, tmp_path):
    document = release_document(release)
    document.pop("schema_version", None)
    if label is not None:
        document["schema_version"] = label
    migrator = SchemaMigrator()
    assert migrator.auto_detect_version(document) == lineage
    assert migrator.migrate(document)["schema_version"] == CURRENT_SCHEMA_VERSION
    assert (
        migrator.migrate(document, from_version=release)["schema_version"]
        == CURRENT_SCHEMA_VERSION
    )
    source, target = tmp_path / "input.yml", tmp_path / "output.yml"
    source.write_text(yaml.safe_dump(document), encoding="utf-8")
    upgrade_yaml(source, target)
    assert (
        yaml.safe_load(target.read_text(encoding="utf-8"))["schema_version"]
        == CURRENT_SCHEMA_VERSION
    )
    result = CliRunner().invoke(cli, ["convert", "-i", str(source), "-o", str(target)])
    assert result.exit_code == 0, result.output
    upgrade_yaml(source, target, from_ver=release)
    result = CliRunner().invoke(
        cli, ["convert", "-i", str(source), "-o", str(target), "-f", release]
    )
    assert result.exit_code == 0, result.output


@pytest.mark.parametrize("label", [None, "0.1", "2025.12", "2026.5"])
def test_library_no_fit_refusal(label, tmp_path):
    document = {"unknown_section": True}
    if label is not None:
        document["schema_version"] = label
    source = tmp_path / "input.yml"
    source.write_text(yaml.safe_dump(document), encoding="utf-8")
    for operation in (
        lambda: SchemaMigrator().auto_detect_version(document),
        lambda: SchemaMigrator().migrate(document),
        lambda: upgrade_yaml(source, tmp_path / "output.yml"),
    ):
        with pytest.raises(
            YamlUpgradeError, match=r"no release fits.*Candidates:.*from_version"
        ):
            operation()


@pytest.mark.parametrize("label", [None, "0.1"])
def test_nested_migrator_refusal_and_override(label):
    document = release_document("2025.10.15")
    document.pop("schema_version", None)
    if label is not None:
        document["schema_version"] = label
    migrator = SchemaMigrator()
    for operation in (migrator.auto_detect_version, migrator.migrate):
        with pytest.raises(
            YamlUpgradeError, match=r"2025.10.15.*2025.11.20.*-f <release tag>"
        ):
            operation(document)
    assert (
        migrator.migrate(document, from_version="2025.10.15")["schema_version"]
        == CURRENT_SCHEMA_VERSION
    )


@pytest.mark.parametrize(
    ("label", "release"),
    [
        ("0.1", "2025.11.20"),
        ("2025.12", "2026.4.3"),
        ("2026.5", "2026.6.5"),
        (0.1, "2025.11.20"),
        (2025.12, "2026.4.3"),
        (2026.5, "2026.6.5"),
    ],
)
def test_explicit_label_loader_routes(label, release, tmp_path):
    document = release_document(release)
    document["schema_version"] = label
    original = deepcopy(document)
    source = tmp_path / "input.yml"
    source.write_text(yaml.safe_dump(document), encoding="utf-8")
    for loaded in (
        SUEWSConfig.from_dict(document),
        SUEWSConfig.model_validate(document),
        SUEWSConfig.from_yaml(source),
    ):
        assert loaded.schema_version == CURRENT_SCHEMA_VERSION
        assert (
            loaded.model.physics.model_dump(mode="json")["net_radiation"]["value"] == 3
        )
        assert (
            loaded.model.physics.model_dump(mode="json")["storage_heat"]["value"] == 1
        )
        assert (
            loaded.model.physics.model_dump(mode="json")["soil_moisture"]["value"] == 0
        )
    assert document == original
    for value, where in ((document, "configuration"), (source, str(source))):
        converted, source_label, notice = convert_to_current_schema(document, where)
        assert source_label == str(label)
        assert converted["schema_version"] == CURRENT_SCHEMA_VERSION
        assert "soil_moisture_deficit" not in converted["model"]["physics"]
        expected_notice = (
            f"{where} is labelled schema {label}; converted in memory "
            f"to {CURRENT_SCHEMA_VERSION}. Run `suews convert` to save the converted file."
        )
        assert notice.splitlines()[0] == expected_notice
        result = validate_config(value)
        assert result.verdict == "config_runnable"
        assert result.errors == []
        notices = [
            issue
            for issue in result.warnings
            if issue.code.endswith(".SCHEMA_CONVERTED")
        ]
        assert len(notices) == 1
        assert notices[0].message.splitlines()[0] == expected_notice
        expected_advisory = (
            "  [yaml-upgrade]   soil_moisture_deficit -> soil_moisture; "
            "original method 0"
        )
        assert notice.splitlines().count(expected_advisory) == 1
        assert notices[0].message.splitlines().count(expected_advisory) == 1
        assert notices[0].yaml_path == "schema_version"


@pytest.mark.parametrize("route", ["dict", "yaml", "validate", "model"])
def test_explicit_nested_label_loader_refusal(route, tmp_path):
    document = release_document("2025.10.15")
    document["schema_version"] = "0.1"
    source = tmp_path / "input.yml"
    source.write_text(yaml.safe_dump(document), encoding="utf-8")
    if route == "validate":
        result = validate_config(source)
        assert "2025.10.15" in str(result.errors)
        assert "2025.11.20" in str(result.errors)
    else:
        operation = {
            "dict": lambda: SUEWSConfig.from_dict(document),
            "yaml": lambda: SUEWSConfig.from_yaml(source),
            "model": lambda: SUEWSConfig.model_validate(document),
        }[route]
        with pytest.raises(ValueError, match=r"2025.10.15.*2025.11.20"):
            operation()


def test_unlabelled_loader_is_strict_current():
    document = release_document("2026.4.3")
    document.pop("schema_version", None)
    assert to_current_schema(document).document is document
    with pytest.raises(ValueError, match="suews-convert"):
        SUEWSConfig.from_dict(document)
    with pytest.raises(ValueError) as error:
        SUEWSConfig.model_validate({"sites": "broken"})
    assert "Cannot resolve configuration" not in str(error.value)
    assert "sites" in str(error.value)


@pytest.mark.parametrize(
    "route", ["dict", "yaml", "validate_dict", "validate_yaml", "cli"]
)
def test_unlabelled_current_errors_survive(route, tmp_path):
    document = {"model": {}, "sites": "broken"}
    source = tmp_path / "broken.yml"
    source.write_text(yaml.safe_dump(document), encoding="utf-8")
    if route.startswith("validate"):
        report = validate_config(document if route == "validate_dict" else source)
        message = str(report.errors)
        assert report.verdict == "cannot_run"
    elif route == "cli":
        result = CliRunner().invoke(cli, ["validate", str(source), "--format", "json"])
        assert result.exit_code != 0
        message = result.output
    else:
        with pytest.raises(ValueError) as error:
            if route == "dict":
                SUEWSConfig.from_dict(document)
            else:
                SUEWSConfig.from_yaml(source)
        message = str(error.value)
    assert "sites" in message
    assert "Cannot resolve configuration" not in message
    assert "Candidates:" not in message


@pytest.mark.parametrize("label", ["0.1", "2025.12", "2026.5"])
def test_explicit_label_no_fit_loader_and_validator(label, tmp_path):
    document = {"schema_version": label, "unknown_section": True}
    source = tmp_path / "input.yml"
    source.write_text(yaml.safe_dump(document), encoding="utf-8")
    for operation in (
        lambda: SUEWSConfig.from_dict(document),
        lambda: SUEWSConfig.from_yaml(source),
        lambda: SUEWSConfig.model_validate(document),
    ):
        with pytest.raises(
            ValueError, match=r"no release fits.*Candidates:.*from_version"
        ):
            operation()
    for value in (document, source):
        report = validate_config(value)
        assert report.verdict == "cannot_run"
        assert "no release fits" in str(report.errors)
        assert "Candidates:" in str(report.errors)


@pytest.mark.parametrize(
    ("field", "value", "attribute", "expected"),
    [
        ("emissions", {"heat": "observed"}, "emissions", 0),
        ("emissions", {"heat": " OBSERVED "}, "emissions", 0),
        ("storage_heat", {"ohm": {"include_qf": "include"}}, "ohm_inc_qf", 1),
        ("storage_heat", {"ohm": {"include_qf": 1}}, "ohm_inc_qf", 1),
        ("storage_heat", {"ohm": {"include_qf": 0}}, "ohm_inc_qf", 0),
        ("storage_heat", {"ohm": {"include_qf": True}}, "ohm_inc_qf", 1),
        ("storage_heat", {"ohm": {"include_qf": " YES "}}, "ohm_inc_qf", 1),
        ("storage_heat", {"ohm": {"include_qf": "excluded"}}, "ohm_inc_qf", 0),
    ],
)
def test_release_readable_physics_routes(field, value, attribute, expected, tmp_path):
    document = release_document("2026.6.5")
    physics = document["model"]["physics"]
    physics[field] = value
    if field == "storage_heat":
        physics.pop("ohm_inc_qf", None)
        physics.pop("ohmincqf", None)
    assert matching_releases(document, "2026.5") == ["2026.6.5"]
    source, target = tmp_path / "input.yml", tmp_path / "output.yml"
    source.write_text(yaml.safe_dump(document), encoding="utf-8")
    for loaded in (
        SUEWSConfig.from_dict(document),
        SUEWSConfig.from_yaml(source),
        SUEWSConfig.model_validate(document),
    ):
        assert (
            loaded.model.physics.model_dump(mode="json")[attribute]["value"] == expected
        )
    upgrade_yaml(source, target)
    assert (
        SUEWSConfig.from_yaml(target).model.physics.model_dump(mode="json")[attribute][
            "value"
        ]
        == expected
    )
    result = CliRunner().invoke(cli, ["convert", "-i", str(source), "-o", str(target)])
    assert result.exit_code == 0, result.output
    assert (
        SUEWSConfig.from_yaml(target).model.physics.model_dump(mode="json")[attribute][
            "value"
        ]
        == expected
    )


@pytest.mark.parametrize(
    "route", ["dict", "yaml", "model", "validate_dict", "validate_yaml"]
)
def test_null_label_loader_matches_absent(route, tmp_path):
    document = {"schema_version": None, "model": {}, "sites": "broken"}
    assert to_current_schema(document).document is document
    source = tmp_path / "input.yml"
    source.write_text(yaml.safe_dump(document), encoding="utf-8")
    if route.startswith("validate"):
        result = validate_config(document if route == "validate_dict" else source)
        assert result.verdict == "cannot_run"
        message = str(result.errors)
    else:
        operation = {
            "dict": lambda: SUEWSConfig.from_dict(document),
            "yaml": lambda: SUEWSConfig.from_yaml(source),
            "model": lambda: SUEWSConfig.model_validate(document),
        }[route]
        with pytest.raises(ValueError) as error:
            operation()
        message = str(error.value)
    assert "sites" in message
    assert "Cannot resolve configuration" not in message
    assert "schema_version" not in message


def test_null_label_converter_routes(tmp_path):
    document = release_document("2026.4.3")
    document["schema_version"] = None
    migrator = SchemaMigrator()
    assert migrator.auto_detect_version(document) == "2026.4"
    assert migrator.migrate(document)["schema_version"] == CURRENT_SCHEMA_VERSION
    source, target = tmp_path / "input.yml", tmp_path / "output.yml"
    source.write_text(yaml.safe_dump(document), encoding="utf-8")
    upgrade_yaml(source, target)
    assert (
        yaml.safe_load(target.read_text(encoding="utf-8"))["schema_version"]
        == CURRENT_SCHEMA_VERSION
    )
    result = CliRunner().invoke(cli, ["convert", "-i", str(source), "-o", str(target)])
    assert result.exit_code == 0, result.output
    assert (
        yaml.safe_load(target.read_text(encoding="utf-8"))["schema_version"]
        == CURRENT_SCHEMA_VERSION
    )


def test_null_label_current_success_and_legacy_refusal(tmp_path):
    legacy = release_document("2026.4.3")
    legacy["schema_version"] = "2025.12"
    current = to_current_schema(legacy).document
    for document in (current, legacy):
        document["schema_version"] = None
        source = tmp_path / "input.yml"
        source.write_text(yaml.safe_dump(document), encoding="utf-8")
        for operation in (
            lambda document=document: SUEWSConfig.from_dict(document),
            lambda source=source: SUEWSConfig.from_yaml(source),
            lambda document=document: SUEWSConfig.model_validate(document),
        ):
            if document is current:
                assert operation().schema_version == CURRENT_SCHEMA_VERSION
            else:
                with pytest.raises(ValueError, match="suews-convert"):
                    operation()
        for value in (document, source):
            report = validate_config(value)
            assert report.verdict == (
                "config_runnable" if document is current else "cannot_run"
            )
            assert not any(
                issue.code.endswith(".SCHEMA_CONVERTED") for issue in report.warnings
            )


@pytest.mark.parametrize(
    "route", ["dict", "yaml", "model", "validate", "upgrade", "cli", "migrator"]
)
def test_numeric_trailing_zero_hint(route, tmp_path):
    document = {"schema_version": 2025.1, "sites": []}
    source = tmp_path / "input.yml"
    source.write_text(yaml.safe_dump(document), encoding="utf-8")
    if route == "validate":
        result = validate_config(source)
        assert result.verdict == "cannot_run"
        message = str(result.errors)
    elif route == "cli":
        result = CliRunner().invoke(
            cli, ["convert", "-i", str(source), "-o", str(tmp_path / "out.yml")]
        )
        assert result.exit_code != 0
        message = result.output
    else:
        operation = {
            "dict": lambda: SUEWSConfig.from_dict(document),
            "yaml": lambda: SUEWSConfig.from_yaml(source),
            "model": lambda: SUEWSConfig.model_validate(document),
            "upgrade": lambda: upgrade_yaml(source, tmp_path / "out.yml"),
            "migrator": lambda: SchemaMigrator().migrate(document),
        }[route]
        with pytest.raises((ValueError, YamlUpgradeError)) as error:
            operation()
        message = str(error.value)
    assert "Put the label in quotes" in message
    assert "2025.10 reads as 2025.1" in message


@pytest.mark.parametrize("predicate", [2, -1, 0.5, "sometimes", {}, []])
def test_release_rejects_invalid_include_qf(predicate):
    document = release_document("2026.6.5")
    document["model"]["physics"]["storage_heat"] = {"ohm": {"include_qf": predicate}}
    assert matching_releases(document, "2026.5") == []


@pytest.mark.parametrize(
    "value",
    [
        {"scheme": "ohm", "ohm_inc_qf": "include"},
        {"ohm": {"value": 1}, "ohmincqf": {"value": "include"}},
        {"ohm": {"ohm_inc_qf": {"value": "include"}}},
    ],
)
def test_release_legacy_nested_qf_forms(value):
    document = release_document("2026.6.5")
    document["model"]["physics"]["storage_heat"] = value
    assert matching_releases(document, "2026.5") == ["2026.6.5"]
    loaded = SUEWSConfig.from_dict(document)
    assert loaded.model.physics.model_dump(mode="json")["ohm_inc_qf"]["value"] == 1


@pytest.mark.parametrize("release", ["2026.4.3", "2026.6.5"])
@pytest.mark.parametrize("kind, value", [("Heating", "18.0"), ("Cooling", "24.0")])
@pytest.mark.parametrize("day", ["working_day", "holiday"])
def test_inherited_setpoint_profile_numeric_strings(release, kind, value, day):
    document = release_document(release)
    archetype = document["sites"][0]["properties"]["building_archetype"]
    field = (
        f"{kind}SetpointTemperatureProfile" if release == "2026.4.3"
        else f"profile_setpoint_temperature_{kind.lower()}_air"
    )
    profile = archetype[field]
    profile[day][next(iter(profile[day]))] = value
    assert release in matching_releases(document)


@pytest.mark.parametrize("shape", ["nested", "scheme", "value", "family"])
@pytest.mark.parametrize("key", ["ohm_inc_qf", "ohmincqf"])
def test_qf_wrapper_reference_inference_and_preservation(shape, key, tmp_path):
    document = release_document("2026.6.5")
    selector = {"value": "exclude", "ref": {"desc": "measured"}}
    storage = {
        "nested": {"ohm": {key: selector}},
        "scheme": {"scheme": "ohm", key: selector},
        "value": {"value": 1, key: selector},
        "family": {"ohm": {"value": 1}, key: selector},
    }[shape]
    document["model"]["physics"]["storage_heat"] = storage
    assert matching_releases(document, "2026.5") == ["2026.6.5"]
    source = tmp_path / "input.yml"
    source.write_text(yaml.safe_dump(document), encoding="utf-8")
    for loaded in (
        SUEWSConfig.from_dict(document),
        SUEWSConfig.model_validate(document),
        SUEWSConfig.from_yaml(source),
    ):
        qf = loaded.model.physics.model_dump(mode="json")["ohm_inc_qf"]
        assert qf["value"] == 0
        assert qf["ref"]["desc"] == "measured"
    expected_advisory = (
        "  [yaml-upgrade]   soil_moisture_deficit -> soil_moisture; "
        "original method 0"
    )
    for value in (document, source):
        report = validate_config(value)
        assert report.verdict == "config_runnable"
        notices = [
            issue.message for issue in report.warnings
            if issue.code.endswith(".SCHEMA_CONVERTED")
        ]
        assert len(notices) == 1
        assert notices[0].splitlines().count(expected_advisory) == 1
    selector["unknown"] = True
    assert matching_releases(document, "2026.5") == []
    selector.pop("unknown")
    selector["ref"]["unknown"] = True
    assert matching_releases(document, "2026.5") == []


@pytest.mark.parametrize(
    "method, selector", [({"value": "ohm"}, "exclude"), ({"scheme": 1}, 0)]
)
@pytest.mark.parametrize("wrapped", [False, True])
@pytest.mark.parametrize("key", ["ohm_inc_qf", "ohmincqf"])
def test_mixed_nested_qf(method, selector, wrapped, key, tmp_path):
    document = release_document("2026.6.5")
    storage = {**method, key: selector}
    if wrapped:
        storage["ref"] = {"desc": "heat"}
        storage[key] = {"value": selector, "ref": {"desc": "qf"}}
    document["model"]["physics"]["storage_heat"] = storage
    assert matching_releases(document, "2026.5") == ["2026.6.5"]
    source = tmp_path / "input.yml"
    source.write_text(yaml.safe_dump(document), encoding="utf-8")
    for loaded in (
        SUEWSConfig.from_dict(document),
        SUEWSConfig.model_validate(document),
        SUEWSConfig.from_yaml(source),
    ):
        physics = loaded.model.physics.model_dump(mode="json")
        assert physics["storage_heat"]["value"] == 1
        qf = physics["ohm_inc_qf"]
        assert (qf["value"] if isinstance(qf, dict) else qf) == 0
        if wrapped:
            assert physics["storage_heat"]["ref"]["desc"] == "heat"
            assert qf["ref"]["desc"] == "qf"


@pytest.mark.parametrize("release", ["2026.4.3", "2026.6.5"])
@pytest.mark.parametrize("kind, default", [("Heating", 0.0), ("Cooling", 100.0)])
def test_empty_setpoint_defaults(release, kind, default):
    document = release_document(release)
    field = f"profile_setpoint_temperature_{kind.lower()}_air"
    key = f"{kind}SetpointTemperatureProfile" if release == "2026.4.3" else field
    document["sites"][0]["properties"]["building_archetype"][key] = {}
    assert matching_releases(document) == [release]
    if release == "2026.4.3":
        document["schema_version"] = "2025.12"
    loaded = SUEWSConfig.from_dict(document)
    profile = getattr(loaded.sites[0].properties.building_archetype, field)
    expected = {str(i): default for i in range(1, 145)}
    assert profile.working_day == expected
    assert profile.holiday == expected


@pytest.mark.parametrize("key", ["working_day", "holiday", "unknown"])
def test_incomplete_setpoint_rejected(key):
    document = release_document("2026.6.5")
    archetype = document["sites"][0]["properties"]["building_archetype"]
    field = "profile_setpoint_temperature_heating_air"
    archetype[field] = {key: archetype[field]["working_day"]}
    assert not matching_releases(document, "2026.5")


# --- R5 review regressions -------------------------------------------------


@pytest.mark.parametrize(
    "kind, scalar", [("Heating", 18.0), ("Cooling", 27.0)]
)
def test_r5_january_empty_setpoint_profile_materialised(kind, scalar):
    """Release 2026.1.28 read ``{}`` as its default ``TenMinuteProfile``."""
    document = release_document("2026.1.28")
    archetype = document["sites"][0]["properties"]["building_archetype"]
    archetype[f"{kind}SetpointTemperature"] = {}
    assert matching_releases(document) == ["2026.1.28"]
    document["schema_version"] = "2025.12"
    loaded = SUEWSConfig.from_dict(document)
    building = loaded.sites[0].properties.building_archetype
    profile = getattr(building, f"profile_setpoint_temperature_{kind.lower()}_air")
    expected = {str(i): pytest.approx(1.0 / 144.0) for i in range(1, 145)}
    assert profile.working_day == expected
    assert profile.holiday == expected
    fallback = getattr(building, f"setpoint_temperature_{kind.lower()}_air")
    assert fallback.value == scalar
    physics = loaded.model.physics.model_dump(mode="json")
    setpoint = physics["stebbs"]["setpoint"]
    assert (setpoint["value"] if isinstance(setpoint, dict) else setpoint) == 2


def _june_with_stebbs(**spellings):
    document = release_document("2026.6.5")
    stebbs = document["model"]["physics"]["stebbs"]
    stebbs.pop("capacitance")
    stebbs.update(spellings)
    return document


@pytest.mark.parametrize("alias", ["outer_cap_fraction", "rcmethod", "rc_method"])
def test_r5_nested_stebbs_alias_infers_june(alias):
    """June 2026.6.5 renamed nested STEBBS aliases in ``ModelPhysics``."""
    document = _june_with_stebbs(**{alias: "default"})
    assert matching_releases(document, "2026.5") == ["2026.6.5"]
    assert matching_releases(document) == ["2026.6.5"]
    loaded = SUEWSConfig.from_dict(document)
    capacitance = loaded.model.physics.model_dump(mode="json")["stebbs"]["capacitance"]
    assert (capacitance["value"] if isinstance(capacitance, dict) else capacitance) == 0


@pytest.mark.parametrize(
    "first, second",
    [("capacitance", "outer_cap_fraction"), ("outer_cap_fraction", "rcmethod")],
)
def test_r5_nested_stebbs_conflicting_spellings_refused(first, second):
    """The release refused two spellings of one nested switch; so does inference."""
    document = _june_with_stebbs(**{first: "default", second: "default"})
    assert matching_releases(document, "2026.5") == []
    with pytest.raises(ValueError):
        SUEWSConfig.from_dict(document)


# ``0.1`` with ``rcmethod`` fits November 2025 alone; that release's lineage
# label ``2025.12`` would admit three releases if it were resolved again.
NOVEMBER_BY_CONTENT = {"schema_version": "0.1", "model": {"physics": {"rcmethod": 0}}}


def test_r5_schema_migrate_resolves_identified_source_once(tmp_path):
    """``schema migrate`` keeps the release it identified from label and content."""
    document = deepcopy(NOVEMBER_BY_CONTENT)
    assert matching_releases(document, "0.1") == ["2025.11.20"]
    assert len(matching_releases(document, "2025.12")) > 1
    source = tmp_path / "november.yml"
    source.write_text(yaml.safe_dump(document), encoding="utf-8")
    result = CliRunner().invoke(cli, ["schema", "migrate", "--dry-run", str(source)])
    assert result.exit_code == 0, result.output
    assert "Would migrate" in result.output
    assert "2025.12 ->" in result.output
    assert "Error" not in result.output


def test_r5_detected_version_is_not_resolved_again():
    migrator = SchemaMigrator()
    document = deepcopy(NOVEMBER_BY_CONTENT)
    detected = migrator.auto_detect_version(document)
    assert detected == "2025.12"
    migrated = migrator.migrate(document, from_version=detected)
    assert migrated["schema_version"] == CURRENT_SCHEMA_VERSION


def test_r5_read_only_mapping_resolves_reused_label():
    """A ``MappingProxyType`` takes the dictionary route through label resolution."""
    document = release_document("2026.6.5")
    expected = SUEWSConfig.model_validate(deepcopy(document)).model_dump(mode="json")
    loaded = SUEWSConfig.model_validate(MappingProxyType(deepcopy(document)))
    assert loaded.model_dump(mode="json") == expected


def test_r5_ambiguity_names_each_library_parameter(tmp_path):
    document = release_document("2025.10.15")
    document["schema_version"] = "0.1"
    source, target = tmp_path / "source.yml", tmp_path / "target.yml"
    source.write_text(yaml.safe_dump(document), encoding="utf-8")
    with pytest.raises(YamlUpgradeError) as caught:
        upgrade_yaml(source, target)
    message = str(caught.value)
    assert "from_ver= to upgrade_yaml() or convert_soil_observation_files()" in message
    assert "from_version= to SchemaMigrator.migrate()" in message
    assert "from_version in the library" not in message
    assert set(inspect.signature(upgrade_yaml).parameters) >= {"from_ver"}
    assert "from_ver" in inspect.signature(convert_soil_observation_files).parameters
    assert "from_version" in inspect.signature(SchemaMigrator.migrate).parameters


SOIL_FORCING = (
    "iy id it imin qn qh qe qs qf U RH Tair pres rain kdown snow ldown fcld Wuh "
    "xsmd lai kdiff kdir wdir\n"
    "2012 1 0 0 -999 -999 -999 -999 -999 2.0 70.0 10.0 101.0 0.0 0.0 0.0 300.0 "
    "-999 0.0 0.2 -999 -999 -999 -999\n"
)


@pytest.mark.parametrize(
    "document",
    [
        {"schema_version": "2026.5", "model": None, "sites": []},
        {"schema_version": "2026.5", "model": {"physics": None}, "sites": []},
    ],
    ids=["model-null", "physics-null"],
)
def test_r5_soil_conversion_null_section_is_a_dry_run_error(document, tmp_path):
    source, forcing = tmp_path / "in.yml", tmp_path / "forcing.txt"
    source.write_text(yaml.safe_dump(document), encoding="utf-8")
    forcing.write_text(SOIL_FORCING, encoding="utf-8")
    outputs = [tmp_path / name for name in ("out.yml", "out.txt", "manifest.json")]
    report = convert_soil_observation_files(source, forcing, *outputs, dry_run=True)
    assert report["completed"] is False
    assert len(report["errors"]) == 1
    assert "must be a mapping" in report["errors"][0]
    assert not any(path.exists() for path in outputs)


def test_r6_soil_selector_spellings_report_the_contract_conflict(tmp_path):
    """Every ledger spelling of the soil selector conflicts with today's name."""
    older = sorted(
        spelling
        for spelling, name in ledger.old_spellings("ModelPhysics").items()
        if name == "soil_moisture"
    )
    assert older
    forcing = tmp_path / "forcing.txt"
    forcing.write_text(SOIL_FORCING, encoding="utf-8")
    for spelling in older:
        source = tmp_path / f"in-{spelling}.yml"
        document = {
            "schema_version": "2026.5",
            "model": {"physics": {"soil_moisture": 0, spelling: 0}},
            "sites": [],
        }
        source.write_text(yaml.safe_dump(document), encoding="utf-8")
        outputs = [tmp_path / f"out-{spelling}.{n}" for n in ("yml", "txt", "json")]
        assert source not in outputs and forcing not in outputs
        report = convert_soil_observation_files(source, forcing, *outputs, dry_run=True)
        assert report["errors"] == [SOIL_CONTRACT_CONFLICT], spelling
        assert not any(path.exists() for path in outputs), spelling
    tree = ast.parse(
        inspect.getsource(importlib.import_module("supy.util.converter.soil_forcing"))
    )
    literals = {
        node.value
        for node in ast.walk(tree)
        if isinstance(node, ast.Constant) and isinstance(node.value, str)
    }
    assert not literals & set(older)


# --- R6 review regressions -------------------------------------------------

MASTER_SPELLINGS = ("stebbs", "stebbsmethod", "stebbs_method")
BOOLEAN_MASTERS = [False, True, {"value": False}, {"value": True, "ref": {"desc": "r6"}}]


def _june_with_master(key, value):
    document = release_document("2026.6.5")
    physics = document["model"]["physics"]
    physics.pop("stebbs")
    physics[key] = deepcopy(value)
    return document


@pytest.mark.parametrize("value", BOOLEAN_MASTERS, ids=["false", "true", "wrapped-false", "wrapped-true"])
@pytest.mark.parametrize("key", MASTER_SPELLINGS)
def test_r6_boolean_stebbs_master_infers_june(key, value):
    """June 2026.6.5 converted boolean master toggles to integer codes."""
    document = _june_with_master(key, value)
    assert matching_releases(document, "2026.5") == ["2026.6.5"]
    unlabelled = deepcopy(document)
    unlabelled.pop("schema_version")
    assert matching_releases(unlabelled) == ["2026.6.5"]

    flag = value["value"] if isinstance(value, dict) else value
    converted = to_current_schema(deepcopy(document)).document
    enabled = converted["model"]["physics"]["stebbs"]["enabled"]
    assert enabled == ({**value, "value": flag} if isinstance(value, dict) else {"value": flag})

    loaded = SUEWSConfig.from_dict(document)
    dumped = loaded.model.physics.model_dump(mode="json")["stebbs"]["enabled"]
    assert (dumped["value"] if isinstance(dumped, dict) else dumped) is flag


def _june_stebbs_source(**spellings):
    document = release_document("2026.6.5")
    stebbs = document["model"]["physics"]["stebbs"]
    stebbs.pop("parameter_source")
    stebbs.update(spellings)
    return document


@pytest.mark.parametrize("spelling", ["parameters", "parameter_source"])
def test_r6_stebbs_parameter_source_spelling_alone_infers_june(spelling):
    document = _june_stebbs_source(**{spelling: "default"})
    assert matching_releases(document, "2026.5") == ["2026.6.5"]
    SUEWSConfig.from_dict(document)


def test_r6_stebbs_parameters_with_parameter_source_refused():
    """June 2026.6.5 refused ``parameters`` beside ``parameter_source``."""
    document = _june_stebbs_source(parameters="default", parameter_source="default")
    assert matching_releases(document, "2026.5") == []
    unlabelled = deepcopy(document)
    unlabelled.pop("schema_version")
    assert matching_releases(unlabelled) == []
    with pytest.raises(ValueError):
        SUEWSConfig.from_dict(document)


def _frozen(value):
    """Wrap every mapping in ``value``, at any depth, in a ``MappingProxyType``."""
    if isinstance(value, dict):
        return MappingProxyType({key: _frozen(item) for key, item in value.items()})
    if isinstance(value, list):
        return [_frozen(item) for item in value]
    return value


def test_r6_read_only_mappings_take_the_dictionary_route():
    """Nested read-only mappings load and convert as the same dictionaries do."""
    document = release_document("2026.6.5")
    expected = SUEWSConfig.model_validate(deepcopy(document)).model_dump(mode="json")
    assert (
        SUEWSConfig.model_validate(_frozen(deepcopy(document))).model_dump(mode="json")
        == expected
    )
    from_dict = SUEWSConfig.from_dict(deepcopy(document)).model_dump(mode="json")
    assert SUEWSConfig.from_dict(_frozen(deepcopy(document))).model_dump(
        mode="json"
    ) == from_dict

    plain = convert_to_current_schema(deepcopy(document))
    frozen = convert_to_current_schema(_frozen(deepcopy(document)))
    assert plain[1] == "2026.5"
    assert frozen[0] == plain[0]
    assert frozen[1:] == plain[1:]
    assert isinstance(frozen[0], dict)


@pytest.mark.parametrize(
    "spellings",
    [("snow_albedo_max",), ("snowalbmax",), ("snow_albedo_max", "snowalbmax")],
    ids=["current", "legacy", "both"],
)
def test_r6_june_refuses_two_spellings_of_one_snow_field(spellings):
    """Direct aliases are measured in pairs too: June refused both spellings at once."""
    document = release_document("2026.6.5")
    snow = document["sites"][0]["properties"]["snow"]
    value = snow.pop("snow_albedo_max")
    snow.update(dict.fromkeys(spellings, value))
    expected = [] if len(spellings) == 2 else ["2026.6.5"]
    assert matching_releases(document, "2026.5") == expected


@pytest.mark.parametrize("top_level", [False, True])
@pytest.mark.parametrize(
    "route",
    [
        matching_releases,
        resolve_document_schema,
        SchemaMigrator().migrate,
        to_current_schema,
        convert_to_current_schema,
        SUEWSConfig.from_dict,
    ],
)
def test_r7_mapping_proxies(route, top_level):
    original = release_document("2026.6.5")
    data = deepcopy(original)
    physics = MappingProxyType(data["model"]["physics"])
    data["model"]["physics"] = physics
    document = MappingProxyType(data) if top_level else data
    actual = route(document)
    expected = route(deepcopy(original))
    if isinstance(actual, SUEWSConfig):
        assert actual.model_dump(mode="json") == expected.model_dump(mode="json")
    else:
        assert actual == expected
    assert document == original
    assert document["model"]["physics"] is physics


@pytest.mark.parametrize("label", [None, CURRENT_SCHEMA_VERSION])
def test_r7_proxy_fast_path(label):
    original = {"schema_version": label, "model": {"physics": {}}}
    result = to_current_schema(_frozen(original)).document
    assert result == original
    assert type(result) is dict
    assert type(result["model"]["physics"]) is dict


@pytest.mark.parametrize(
    "route",
    [
        SUEWSConfig.from_dict,
        convert_to_current_schema,
        matching_releases,
        resolve_document_schema,
        to_current_schema,
        SchemaMigrator().migrate,
    ],
)
@pytest.mark.parametrize("kind", ["mapping", "list"])
def test_r7_recursive_input(route, kind):
    data = {}
    data["self"] = data if kind == "mapping" else [data]
    with pytest.raises((ValueError, YamlUpgradeError), match="recursive alias"):
        route(data)


@pytest.mark.parametrize("from_file", [True, False])
@pytest.mark.parametrize("recursive", [True, False])
@pytest.mark.timeout(10)
def test_r7_yaml_alias_limits(tmp_path, from_file, recursive):
    if recursive:
        text = "schema_version: '2026.5'\nmodel: &m\n  self: *m\n"
        message = "recursive alias"
    else:
        lines = ["schema_version: '2026.5'", "a0: &a0 [x, x, x, x, x, x, x, x, x, x]"]
        for level in range(1, 10):
            refs = ", ".join([f"*a{level - 1}"] * 10)
            lines.append(f"a{level}: &a{level} [{refs}]")
        text = "\n".join(lines) + "\n"
        message = "aliases expand to more than"
    source = tmp_path / "aliases.yml"
    source.write_text(text, encoding="utf-8")
    with pytest.raises((ValueError, YamlUpgradeError), match=message):
        if from_file:
            SUEWSConfig.from_yaml(source)
        else:
            convert_to_current_schema(yaml.safe_load(text))


@pytest.mark.parametrize(("left", "right"), list(itertools.combinations(MASTER_SPELLINGS, 2)))
def test_r7_master_spelling_pairs(left, right):
    for key, flag in ((left, True), (right, False)):
        document = _june_with_master(key, flag)
        assert matching_releases(document, "2026.5") == ["2026.6.5"]
        result = to_current_schema(document).document
        assert result["model"]["physics"]["stebbs"]["enabled"]["value"] is flag
    document["model"]["physics"][left] = True
    assert matching_releases(document, "2026.5") == []


@pytest.mark.parametrize(
    ("name", "enabled", "parameters"),
    [("none", False, 1), ("default", True, 1), ("provided", True, 2)],
)
def test_r7_readable_master_decomposition(name, enabled, parameters):
    flag, source = yaml_upgrade._decompose_stebbs_master_value(name)
    assert flag["value"] is enabled
    assert type(source["value"]) is int
    assert source["value"] == parameters


@pytest.mark.parametrize(
    "route",
    [SUEWSConfig.from_yaml, SUEWSConfig.from_dict, to_current_schema,
     SchemaMigrator().migrate, convert_to_current_schema, upgrade_yaml],
)
def test_r8_independent_selectors(tmp_path, route):
    text = (FIXTURES / "2026.6.5.yml").read_text(encoding="utf-8")
    text = text.replace("soil_moisture_deficit: modelled", "soil_moisture_deficit: &shared {value: 0}")
    text = text.replace("frontal_area_index: observed", "frontal_area_index: *shared")
    source, target = tmp_path / "input.yml", tmp_path / "output.yml"
    source.write_text(text, encoding="utf-8")
    document = yaml.safe_load(text)
    original = deepcopy(document)
    physics = document["model"]["physics"]
    shared = physics["soil_moisture_deficit"]
    assert shared is physics["frontal_area_index"]
    if route == upgrade_yaml:
        route(source, target)
        result = yaml.safe_load(target.read_text(encoding="utf-8"))
    elif route == SUEWSConfig.from_yaml:
        result = route(source)
    else:
        result = route(document)
    assert document == original
    assert physics["soil_moisture_deficit"] is shared is physics["frontal_area_index"]
    assert source.read_text(encoding="utf-8") == text
    if route == to_current_schema:
        result = result.document
    elif route == convert_to_current_schema:
        result = result[0]
    if not isinstance(result, SUEWSConfig):
        result = SUEWSConfig.from_dict(result)
    selected = result.model.physics.model_dump(mode="json")
    assert selected["soil_moisture"]["value"] == 0  # modelled
    assert selected["frontal_area_index"]["value"] == 0  # observed


@pytest.mark.parametrize("shared", [True, False])
@pytest.mark.parametrize(
    "route",
    [matching_releases, to_current_schema, SchemaMigrator().migrate,
     SUEWSConfig.from_dict, SUEWSConfig.from_yaml, convert_to_current_schema],
)
def test_r8_depth_limit(tmp_path, route, shared):
    if shared:
        data = {"k0": []}
        lines = ["k0: &a0 []"]
        for level in range(1, 1101):
            data[f"k{level}"] = [data[f"k{level - 1}"]]
            lines.append(f"k{level}: &a{level} [*a{level - 1}]")
        text = "\n".join(lines)
    else:
        data = {}
        for _ in range(500):
            data = {"key": data}
        text = "{key: " * 500 + "{}" + "}" * 500
    if route == SUEWSConfig.from_yaml:
        data = tmp_path / "deep.yml"
        data.write_text(text, encoding="utf-8")
    with pytest.raises((ValueError, YamlUpgradeError), match="nesting is too deep"):
        route(data)


def _assert_plain(data):
    assert not isinstance(data, (MappingProxyType, tuple))
    if isinstance(data, (dict, list)):
        for item in data.values() if isinstance(data, dict) else data:
            _assert_plain(item)


@pytest.mark.parametrize("current", [False, True])
@pytest.mark.parametrize(
    "route",
    [matching_releases, to_current_schema, SchemaMigrator().migrate,
     SUEWSConfig.from_dict, convert_to_current_schema],
)
def test_r8_frozen_sequences(route, current):
    original = release_document("2026.6.5")
    if current:
        original = to_current_schema(original).document
    frozen = deep_freeze(original)
    assert isinstance(frozen["sites"], tuple)
    assert isinstance(frozen["sites"][0], MappingProxyType)
    result = route(frozen)
    expected = route(deepcopy(original))
    if isinstance(result, SUEWSConfig):
        assert result.model_dump(mode="json") == expected.model_dump(mode="json")
    else:
        assert result == expected
        if route == to_current_schema:
            result = result.document
        elif route == convert_to_current_schema:
            result = result[0]
        _assert_plain(result)
    assert frozen == deep_freeze(original)


def test_r8_nested_tuple_and_cycle():
    data = {"rows": ((MappingProxyType({"key": 1}),),)}
    assert to_current_schema(data).document == {"rows": [[{"key": 1}]]}
    data["rows"] = ((data,),)
    with pytest.raises(YamlUpgradeError, match="recursive alias"):
        to_current_schema(data)


def _r9_anchor_chain(kind):
    lines = ["k0: &a0 {x: 1}"]
    for level in range(1, 21 if kind == "wide merge" else 129):
        alias = f"*a{level - 1}"
        if kind == "wide merge":
            value = f"{{<<: [{alias}, {alias}]}}"
        elif kind == "deep merge":
            value = f"{{<<: {alias}}}"
        else:
            value = f"[{alias}]"
        lines.append(f"k{level}: &a{level} {value}")
    return "\n".join(lines)


@pytest.mark.parametrize("kind", ["cached", "deep merge", "wide merge"])
@pytest.mark.parametrize("route", [yaml_upgrade.load_yaml_bounded, upgrade_yaml, SUEWSConfig.from_yaml])
def test_r9_before_yaml_construction(tmp_path, monkeypatch, kind, route):
    text = _r9_anchor_chain(kind)
    path = tmp_path / "aliases.yml"
    path.write_text(text, encoding="utf-8")

    def unexpected_construction(*args):
        pytest.fail("YAML construction started before the graph was rejected")

    monkeypatch.setattr(yaml.SafeLoader, "construct_document", unexpected_construction)
    message = "aliases expand" if kind == "wide merge" else "nesting is too deep"
    with pytest.raises((ValueError, YamlUpgradeError), match=message):
        if route is upgrade_yaml:
            route(path, tmp_path / "output.yml")
        elif route is yaml_upgrade.load_yaml_bounded:
            route(text)
        else:
            route(path)


@pytest.mark.parametrize("kind", ["cycle", "depth", "expansion"])
def test_r9_validate_mapping_before_thaw(kind, monkeypatch):
    data = {"k0": []}
    if kind == "cycle":
        data["self"] = data
        message = "recursive alias"
    elif kind == "depth":
        for level in range(1, 1101):
            data[f"k{level}"] = [data[f"k{level - 1}"]]
        message = "nesting is too deep"
    else:
        data["rows"] = [[0] * 2000] * 1000
        message = "aliases expand"

    def unexpected_copy(*args):
        pytest.fail("Validation started copying an unbounded graph")

    monkeypatch.setattr(engine, "thaw_copy", unexpected_copy)
    with pytest.raises(ValueError, match=message):
        supy.validate_config(data)


@pytest.mark.parametrize(
    "route", [validate_config, frozen_schema.plain_mapping_data, to_current_schema]
)
def test_r10_count_first_and_repeated_row_before_copy(route, monkeypatch):
    row = [0] * 500_000

    def unexpected_copy(*args, **kwargs):
        pytest.fail("Copy started before the expansion check")

    monkeypatch.setattr(engine, "thaw_copy", unexpected_copy)
    monkeypatch.setattr(frozen_schema, "_plain_copy", unexpected_copy)
    with pytest.raises((ValueError, YamlUpgradeError), match="aliases expand"):
        route({"rows": [row, row]})


def test_r10_unshared_mapping_counts_keys(monkeypatch):
    monkeypatch.setattr(frozen_schema, "_ALIAS_EXPANSION_LIMIT", 201)
    data = {key: key for key in range(100)}
    assert frozen_schema.plain_mapping_data(data) == data
    data[100] = 100
    with pytest.raises(ValueError, match="aliases expand"):
        frozen_schema.plain_mapping_data(data)


def test_r10_expansion_precedes_depth(monkeypatch):
    monkeypatch.setattr(frozen_schema, "_ALIAS_EXPANSION_LIMIT", 150)
    deep = []
    for _ in range(129):
        deep = [deep]
    with pytest.raises(ValueError, match="aliases expand"):
        frozen_schema.plain_mapping_data([deep, [0] * 20])


@pytest.mark.parametrize("recursive", [True, False])
def test_r9_validate_yaml(tmp_path, recursive):
    path = tmp_path / "validation.yml"
    text = "a: &a [*a]" if recursive else _r9_anchor_chain("deep merge")
    path.write_text(text, encoding="utf-8")
    message = "recursive alias" if recursive else "nesting is too deep"
    with pytest.raises(YamlUpgradeError, match=message):
        supy.validate_config(path)


@pytest.mark.parametrize(
    "route", [matching_releases, to_current_schema, SchemaMigrator().migrate, SUEWSConfig.from_dict]
)
def test_r9_deep_tuple_key(route):
    key = ()
    for _ in range(1100):
        key = (key,)
    with pytest.raises((ValueError, YamlUpgradeError), match="mapping keys must be scalar"):
        route({key: 1})


def test_r9_empty_june_stebbs(tmp_path):
    data = release_document("2026.6.5")
    data["model"]["physics"]["stebbs"] = {}
    assert matching_releases(data, "2026.5") == ["2026.6.5"]
    path = tmp_path / "june.yml"
    path.write_text(yaml.safe_dump(data), encoding="utf-8")
    converted = to_current_schema(data).document
    assert converted["schema_version"] == CURRENT_SCHEMA_VERSION
    target = tmp_path / "current.yml"
    upgrade_yaml(path, target)
    assert yaml.safe_load(target.read_text(encoding="utf-8")) == converted
    assert SUEWSConfig.from_yaml(path).model.physics == SUEWSConfig.from_dict(converted).model.physics


@pytest.mark.parametrize("route", ["dict", "yaml"])
def test_r11_loader_depth_boundary(tmp_path, route):
    document = to_current_schema(release_document("2026.6.5")).document
    nested = 0
    for _ in range(127):  # The document root is the 128th container.
        nested = [nested]
    document["_metadata"] = nested
    if route == "yaml":
        path = tmp_path / "boundary.yml"
        path.write_text(yaml.safe_dump(document), encoding="utf-8")
        loaded = SUEWSConfig.from_yaml(path)
    else:
        loaded = SUEWSConfig.from_dict(document)
    assert loaded._yaml_raw["_metadata"] == nested

    # The same extra level supplied by a caller counts against the limit.
    with pytest.raises(ValueError, match="nesting is too deep"):
        SUEWSConfig.model_validate({"_yaml_raw": document})


def test_r11_loader_counts_retained_data_once(monkeypatch):
    monkeypatch.setattr(frozen_schema, "_ALIAS_EXPANSION_LIMIT", 100_000)
    document = to_current_schema(release_document("2026.6.5")).document
    document["_metadata"] = [0] * 50_000
    loaded = SUEWSConfig.from_dict(document)
    assert loaded._yaml_raw["_metadata"] == document["_metadata"]

    with pytest.raises(ValueError, match="aliases expand"):
        SUEWSConfig.model_validate({**document, "_yaml_raw": document})


def test_r9_yaml_container_boundary():
    # The root and the anchor target each count as a container.
    lines = _r9_anchor_chain("cached").splitlines()
    assert yaml_upgrade.load_yaml_bounded("\n".join(lines[:127]))["k0"] == {"x": 1}
    with pytest.raises(YamlUpgradeError, match="nesting is too deep"):
        yaml_upgrade.load_yaml_bounded("\n".join(lines[:128]))


def test_r9_validation_rejects_indirect_merge_cycle(tmp_path):
    path = tmp_path / "cycle.yml"
    path.write_text("a: &a {<<: {<<: *a}}", encoding="utf-8")
    with pytest.raises(YamlUpgradeError, match="recursive alias"):
        supy.validate_config(path)
