"""Resolve release shapes from content without choosing between multiple fits."""

import ast
from collections import deque
from copy import Error as CopyError, deepcopy
from dataclasses import dataclass, field
from functools import cache
import importlib
from importlib.resources import files
import inspect
import itertools
import json
import os
from pathlib import Path
import shutil
from types import MappingProxyType

from click import ClickException
from click.testing import CliRunner
import numpy as np
from pydantic import ValidationError
import pytest
import yaml

import supy
from supy.cmd.schema_cli import read_yaml_file
from supy.cmd.suews_cli import cli
from supy.data_model.configuration import CURRENT_SCHEMA_VERSION, frozen_schema
from supy.data_model.configuration.frozen_schema import matching_releases
from supy.data_model.configuration.migration import (
    SchemaMigrator,
    check_migration_needed,
    migrate_config_file,
)
from supy.data_model.configuration.publisher import validate_config_against_schema
from supy.data_model.configuration.updater import update_yaml_schema_version
from supy.data_model.core import _yaml_io, field_names as ledger  # ruff: ignore[import-private-name]
from supy.data_model.core._yaml_io import safe_dump_yaml  # ruff: ignore[import-private-name]
from supy.data_model.core.config import (
    SUEWSConfig,
    convert_to_current_schema,
    logger_supy,
)
from supy.data_model.validation import engine
from supy.data_model.validation.engine import validate_config
from supy.data_model.validation.pipeline import orchestrator
from supy.data_model.validation.pipeline.document import deep_freeze
from supy.data_model.validation.pipeline.style_ledger import StyleLedger
from supy.util.converter import convert_to_yaml, yaml_upgrade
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
    return deepcopy(_release_template(release))


@cache
def _release_template(release):
    return yaml.safe_load((FIXTURES / f"{release}.yml").read_text(encoding="utf-8"))


def test_matching_reuses_validators_only_within_one_tree(tmp_path, monkeypatch):
    release = "2026.6.5"
    document = release_document(release)
    monkeypatch.setattr(
        frozen_schema, "candidate_releases", lambda label: {release: "2026.5"}
    )
    assert matching_releases(document) == [release]
    cache = frozen_schema._compiled_input_validator
    hits = cache.cache_info().hits
    assert matching_releases({"unknown_field": True}) == []
    assert cache.cache_info().hits == hits + 1

    monkeypatch.setattr(frozen_schema, "_artefacts_root", lambda: tmp_path)
    with pytest.raises(frozen_schema.FrozenSchemaError, match=r"missing: index\.json"):
        matching_releases(document)


def test_verified_cache_tracks_replacements_and_tree_switches(tmp_path, monkeypatch):
    release = "2026.6.5"

    def write(root, label, key, extra):
        def store(path, data):
            path.parent.mkdir(exist_ok=True, parents=True)
            path.write_text(json.dumps(data), encoding="utf-8")
            return frozen_schema._digest(path.read_bytes())

        leaf = root / "2026.5" / release
        digest = store(leaf / "schema.json", {"properties": {key: {}}, "additionalProperties": False})
        manifest = {"current_schema_version": label, "files": {"schema.json": digest}}
        pin = store(leaf / "manifest.json", manifest)
        store(root / "index.json", {"lineages": {"2026.5": {release: pin}}})
        forms = root / "input_forms"
        supplement = {
            "release": release, "schema_sha256": digest, "bookkeeping": {extra: {}},
            "rules": {"version": 1, "inventory": {}, "enums": {}, "profiles": {},
                      "timezone": None, "nonnull": {}, "folds": {}},
            "properties": {}, "exclusive": {}, "alternatives": {},
        }
        pin = store(forms / f"{release}.json", supplement)
        store(forms / "index.json", {release: pin})

    root = tmp_path / "one"
    monkeypatch.setattr(frozen_schema, "_artefacts_root", lambda: root)
    write(root, "first", "a", "x")
    assert frozen_schema.release_file_labels() == {"first"}
    assert matching_releases({"a": 1, "x": 1}) == [release]
    write(root, "first", "a", "y")
    assert matching_releases({"x": 1}) == []
    assert matching_releases({"y": 1}) == [release]
    for path in (root / "input_forms" / f"{release}.json", root / "2026.5" / release / "schema.json"):
        raw = path.read_bytes()
        path.write_bytes(raw + b" ")
        with pytest.raises(frozen_schema.FrozenSchemaError, match="digest"):
            matching_releases({})
        path.write_bytes(raw)
    index = root / "input_forms" / "index.json"
    raw = index.read_bytes()
    for invalid in (b"[]", b"{", b"\\xff", b'{"other": 1}'):
        index.write_bytes(invalid)
        with pytest.raises(frozen_schema.FrozenSchemaError, match="input_forms/index"):
            matching_releases({})
        with pytest.raises(YamlUpgradeError, match="input_forms/index"):
            resolve_document_schema({"schema_version": "first"})
    index.write_bytes(raw)
    manifest = root / "2026.5" / release / "manifest.json"
    manifest.write_bytes(manifest.read_bytes() + b" ")
    with pytest.raises(YamlUpgradeError, match="manifest digest"):
        resolve_document_schema({"schema_version": "first"})
    root = tmp_path / "two"
    write(root, "second", "b", "z")
    assert frozen_schema.release_file_labels() == {"second"}
    assert matching_releases({"a": 1}) == []
    assert matching_releases({"b": 1}, "second") == [release]


def test_matching_uses_document_label_unless_overridden():
    raw = release_document("2025.11.20")
    assert matching_releases(raw) == ["2025.11.20"]
    raw["schema_version"] = "2025.12"
    assert matching_releases(raw) == []
    assert matching_releases(raw, label=None) == ["2025.11.20"]
    raw["schema_version"] = []
    assert matching_releases(raw) == []


@pytest.mark.parametrize("writer", [None, [], ""])
def test_reindexed_manifest_requires_writer_label(monkeypatch, writer):
    release = "2026.6.5"
    read = frozen_schema._read
    path = ("2026.5", release, "manifest.json")
    manifest = json.loads(read(*path))
    if writer is None:
        del manifest["current_schema_version"]
    else:
        manifest["current_schema_version"] = writer
    data = json.dumps(manifest).encode()
    index = json.loads(read("index.json"))
    index["lineages"]["2026.5"][release] = frozen_schema._digest(data)
    replacements = {path: data, ("index.json",): json.dumps(index).encode()}
    monkeypatch.setattr(
        frozen_schema, "_read",
        lambda *parts: replacements[parts] if parts in replacements else read(*parts),
    )
    with pytest.raises(frozen_schema.FrozenSchemaError, match=release):
        frozen_schema.release_file_labels()


def test_zero_matching_writers_requires_explicit_release():
    raw = release_document("2025.11.20")
    raw["schema_version"] = "2025.12"
    with pytest.raises(
        YamlUpgradeError, match=r"no release fits.*Candidates: 2026\.1\.28, 2026\.4\.3\. .* -f <release tag>"
    ):
        to_current_schema(raw)
    converted = to_current_schema(raw, from_ver="2025.11.20")
    assert converted.source_label == "2025.12"
    assert converted.document["schema_version"] == CURRENT_SCHEMA_VERSION


def test_warm_cache_rejects_invalid_index_entries(monkeypatch):
    release = "2026.6.5"
    read = frozen_schema._read
    index = json.loads(read("input_forms", "index.json"))
    assert matching_releases({}, "2026.5") == [release]
    other = "2025.11.20"
    invalid = (None, "sha256:" + "A" * 64, "sha256:abc", "a" * 64)
    for damaged in (
        *({**index, other: value} for value in invalid),
        {**index, "extra": index[other]}, {release: index[release]},
    ):
        data = json.dumps(damaged).encode()
        monkeypatch.setattr(
            frozen_schema, "_read",
            lambda *parts, data=data: data if parts == ("input_forms", "index.json") else read(*parts),
        )
        with pytest.raises(frozen_schema.FrozenSchemaError, match="input_forms/index"):
            matching_releases({}, "2026.5")


@pytest.mark.parametrize("damage", [
    b"{", b"\xff", b"[]", "release", "schema_sha256",
    {"release": "other"}, {"schema_sha256": "wrong"}, {"properties": []},
    pytest.param({"bookkeeping": {"x": {"type": "not-a-type"}}}, id="bad-type"),
    pytest.param({"bookkeeping": {"x": {"$ref": "#%2F$defs/missing"}}}, id="bad-pointer"),
    {"exclusive": None}, {"alternatives": []}, {"bookkeeping": {"x": None}},
])
def test_warm_cache_rejects_resigned_supplement(monkeypatch, damage):
    release = "2026.6.5"
    read = frozen_schema._read
    assert matching_releases({}, "2026.5") == [release]
    index = json.loads(read("input_forms", "index.json"))
    path = ("input_forms", f"{release}.json")
    forms = json.loads(read(*path))
    if isinstance(damage, str):
        forms.pop(damage)
    elif isinstance(damage, dict):
        forms.update(damage)
    data = damage if isinstance(damage, bytes) else json.dumps(forms).encode()
    index[release] = frozen_schema._digest(data)
    replacements = {path: data, ("input_forms", "index.json"): json.dumps(index).encode()}
    monkeypatch.setattr(
        frozen_schema, "_read",
        lambda *parts: replacements[parts] if parts in replacements else read(*parts),
    )
    with pytest.raises(frozen_schema.FrozenSchemaError):
        matching_releases({}, "2026.5")


def test_r12_model_validate_recursive_raw_snapshot():
    raw = {}
    raw["self"] = raw
    with pytest.raises(ValueError, match="recursive alias"):
        SUEWSConfig.model_validate({"_yaml_raw": raw})


def test_unlabelled_library_conversion(tmp_path):
    document = release_document("2026.4.3")
    document.pop("schema_version", None)
    source, target = tmp_path / "source.yml", tmp_path / "target.yml"
    source.write_text(safe_dump_yaml(document), encoding="utf-8")
    upgrade_yaml(source, target)
    assert (
        yaml.safe_load(target.read_text(encoding="utf-8"))["schema_version"]
        == CURRENT_SCHEMA_VERSION
    )


def test_nested_library_conversion_refuses_guess(tmp_path):
    document = release_document("2025.10.15")
    document["schema_version"] = "0.1"
    source, target = tmp_path / "source.yml", tmp_path / "target.yml"
    source.write_text(safe_dump_yaml(document), encoding="utf-8")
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
        assert "Source schema: 2025.11" in result.output
        check_written(target, 1.0)

    explicit = tmp_path / "explicit.yml"
    result = runner.invoke(cli, [*args, str(explicit), "-f", release])
    assert result.exit_code == 0, result.output
    check_written(explicit, 0.2 if release == "2025.10.15" else 1.0)


@pytest.mark.parametrize(
    ("release", "lineage"),
    [("2026.1.28", "2026.1"), ("2026.4.3", "2026.4"), ("2026.6.5", "2026.5")],
)
def test_r14_saved_conversion(release, lineage, tmp_path):
    source = FIXTURES / "saved" / f"{release}.yml"
    target = tmp_path / "converted.yml"
    result = CliRunner().invoke(cli, ["convert", "-i", str(source), "-o", str(target)])
    assert result.exit_code == 0, result.output
    assert f"Source schema: {lineage}" in result.output
    assert yaml.safe_load(target.read_text(encoding="utf-8"))["schema_version"] == CURRENT_SCHEMA_VERSION
    assert SUEWSConfig.from_yaml(target).schema_version == CURRENT_SCHEMA_VERSION


@pytest.mark.parametrize("label", [None, "0.1", "2025.12", "2026.5"])
def test_no_fit_names_candidates_and_override(label, tmp_path):
    document = {"unknown_section": True}
    if label is not None:
        document["schema_version"] = label
    source, target = tmp_path / "source.yml", tmp_path / "target.yml"
    source.write_text(safe_dump_yaml(document), encoding="utf-8")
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
    source.write_text(safe_dump_yaml(document), encoding="utf-8")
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
        # Complement the loader table so each lineage sees both label types.
        (0.1, "2025.11.20", "2025.11"),
        ("2025.12", "2026.4.3", "2026.4"),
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
    source.write_text(safe_dump_yaml(document), encoding="utf-8")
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
    source.write_text(safe_dump_yaml(document), encoding="utf-8")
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
        (2025.12, "2026.4.3"),
        ("2026.5", "2026.6.5"),
    ],
)
def test_explicit_label_loader_routes(label, release, tmp_path):
    document = release_document(release)
    document["schema_version"] = label
    original = deepcopy(document)
    source = tmp_path / "input.yml"
    source.write_text(safe_dump_yaml(document), encoding="utf-8")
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
            if issue.rule_id == "schema_converted"
            and issue.code == "document.schema_older"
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
    source.write_text(safe_dump_yaml(document), encoding="utf-8")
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
    resolved = to_current_schema(document)
    assert resolved.document == document and resolved.document is not document
    assert resolved.source_label is None and resolved.advisories == []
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
    source.write_text(safe_dump_yaml(document), encoding="utf-8")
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
    source.write_text(safe_dump_yaml(document), encoding="utf-8")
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
    source.write_text(safe_dump_yaml(document), encoding="utf-8")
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
    resolved = to_current_schema(document)
    assert resolved.document == document and resolved.document is not document
    assert resolved.source_label is None and resolved.advisories == []
    source = tmp_path / "input.yml"
    source.write_text(safe_dump_yaml(document), encoding="utf-8")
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
    source.write_text(safe_dump_yaml(document), encoding="utf-8")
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
        source.write_text(safe_dump_yaml(document), encoding="utf-8")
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
                issue.rule_id == "schema_converted"
                or issue.code == "document.schema_older"
                for issue in report.warnings
            )


@pytest.mark.parametrize(
    "route", ["dict", "yaml", "model", "validate", "upgrade", "cli", "migrator"]
)
def test_numeric_trailing_zero_hint(route, tmp_path):
    document = {"schema_version": 2025.1, "sites": []}
    source = tmp_path / "input.yml"
    source.write_text(safe_dump_yaml(document), encoding="utf-8")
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


@pytest.mark.parametrize(
    "shape, key",
    [
        ("nested", "ohm_inc_qf"),
        ("nested", "ohmincqf"),
        ("scheme", "ohm_inc_qf"),
        ("value", "ohmincqf"),
        ("family", "ohm_inc_qf"),
    ],
)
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
    source.write_text(safe_dump_yaml(document), encoding="utf-8")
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
            issue.message
            for issue in report.warnings
            if issue.rule_id == "schema_converted"
            and issue.code == "document.schema_older"
        ]
        assert len(notices) == 1
        assert notices[0].splitlines().count(expected_advisory) == 1
    selector["unknown"] = True
    assert matching_releases(document, "2026.5") == []
    selector.pop("unknown")
    selector["ref"]["unknown"] = True
    assert matching_releases(document, "2026.5") == []


@pytest.mark.parametrize(
    "method, selector, wrapped, key",
    [
        ({"value": "ohm"}, "exclude", False, "ohm_inc_qf"),
        ({"value": "ohm"}, "exclude", True, "ohmincqf"),
        ({"scheme": 1}, 0, False, "ohmincqf"),
        ({"scheme": 1}, 0, True, "ohm_inc_qf"),
    ],
)
def test_mixed_nested_qf(method, selector, wrapped, key, tmp_path):
    document = release_document("2026.6.5")
    storage = {**method, key: selector}
    if wrapped:
        storage["ref"] = {"desc": "heat"}
        storage[key] = {"value": selector, "ref": {"desc": "qf"}}
    document["model"]["physics"]["storage_heat"] = storage
    assert matching_releases(document, "2026.5") == ["2026.6.5"]
    source = tmp_path / "input.yml"
    source.write_text(safe_dump_yaml(document), encoding="utf-8")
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


def test_actual_writer_precedes_retrospective_lineage():
    document = {
        "schema_version": "2025.12",
        "sites": [{"properties": {"stebbs": {"ApplianceRating": 1}}}],
    }
    assert matching_releases(document, "2025.12") == ["2026.1.28"]
    assert resolve_document_schema(document) == "2026.1"


@pytest.mark.parametrize("key", ["version", "config_version"])
def test_june_rejects_extra_version_metadata(key):
    document = release_document("2026.6.5")
    document[key] = "bogus"
    assert matching_releases(document, "2026.5") == []
    with pytest.raises(YamlUpgradeError, match="Conflicting version"):
        resolve_document_schema(document)
    document.pop("schema_version")
    with pytest.raises(YamlUpgradeError, match="Unrecognised legacy"):
        SchemaMigrator().auto_detect_version(document)


# ``0.1`` with ``rcmethod`` fits November 2025 alone; its lineage label is ``2025.11``.
NOVEMBER_BY_CONTENT = {"schema_version": "0.1", "model": {"physics": {"rcmethod": 0}}}


def test_r5_schema_migrate_resolves_identified_source_once(tmp_path):
    """``schema migrate`` keeps the release it identified from label and content."""
    document = deepcopy(NOVEMBER_BY_CONTENT)
    assert matching_releases(document, "0.1") == ["2025.11.20"]
    assert len(matching_releases(document, "2025.12")) > 1
    source = tmp_path / "november.yml"
    source.write_text(safe_dump_yaml(document), encoding="utf-8")
    result = CliRunner().invoke(cli, ["schema", "migrate", "--dry-run", str(source)])
    assert result.exit_code == 0, result.output
    assert "Would migrate" in result.output
    assert "2025.11 ->" in result.output
    assert "Error" not in result.output


def test_r5_detected_version_is_not_resolved_again():
    migrator = SchemaMigrator()
    document = deepcopy(NOVEMBER_BY_CONTENT)
    detected = migrator.auto_detect_version(document)
    assert detected == "2025.11"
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
    source.write_text(safe_dump_yaml(document), encoding="utf-8")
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
    source.write_text(safe_dump_yaml(document), encoding="utf-8")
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
        source.write_text(safe_dump_yaml(document), encoding="utf-8")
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


@pytest.mark.parametrize("key", MASTER_SPELLINGS)
@pytest.mark.parametrize("name", ["none", "default", "provided"])
@pytest.mark.parametrize("wrapped", [False, True])
def test_june_readable_master_aliases(key, name, wrapped):
    document = _june_with_master(key, {"value": name} if wrapped else name)
    assert matching_releases(document, "2026.5") == ["2026.6.5"]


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
    with pytest.raises((ValueError, YamlUpgradeError), match=r"nesting (?:is too deep|depth)"):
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


def test_recursive_slice_bound():
    document = {}
    document["selection"] = slice(None, document)
    with pytest.raises(ValueError, match="recursive alias"):
        frozen_schema.plain_mapping_data(document)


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
@pytest.mark.parametrize(
    "route",
    [
        pytest.param(_yaml_io.load_user_yaml, id="load_user_yaml"),
        yaml_upgrade.load_yaml_bounded, upgrade_yaml, SUEWSConfig.from_yaml,
        read_yaml_file, migrate_config_file, check_migration_needed,
        "validate", "staged", "orchestrator", validate_config_against_schema, StyleLedger.from_yaml_text,
        update_yaml_schema_version, orchestrator._run_phase_a,
        orchestrator._run_phase_b, orchestrator._run_phase_c,
    ],
)
def test_r9_before_yaml_construction(tmp_path, monkeypatch, capsys, kind, route):
    text = _r9_anchor_chain(kind)
    path = tmp_path / "aliases.yml"
    path.write_text(text, encoding="utf-8")

    def unexpected_construction(*args):
        pytest.fail("YAML construction started before the graph was rejected")

    monkeypatch.setattr(yaml.SafeLoader, "construct_document", unexpected_construction)
    if hasattr(yaml, "CSafeLoader"):
        monkeypatch.setattr(yaml.CSafeLoader, "construct_document", unexpected_construction)
    message = "aliases expand" if kind == "wide merge" else "nesting depth"
    output = str(tmp_path / "output.yml")
    report = str(tmp_path / "report.txt")
    phases = {
        orchestrator._run_phase_a: (str(path), None, output, report),
        orchestrator._run_phase_b: (str(path), str(path), None, output, report, None),
        orchestrator._run_phase_c: (str(path), output, report),
    }
    if route in phases:
        result = route(*phases[route], silent=True)
        assert result.has_errors
        assert any(message in issue.message for issue in result.issues)
        return
    if route == "orchestrator":
        conversion = orchestrator._convert_staged_input(
            str(path), orchestrator._PHASE_A_MISSING, first_phase="A"
        )
        assert conversion.error is not None
        assert any(message in issue.message for issue in conversion.error.issues)
        return
    if route is update_yaml_schema_version:
        assert not route(path, auto_current=True)
        assert message in capsys.readouterr().out
        assert path.read_text(encoding="utf-8") == text
        return
    if route in {"validate", "staged"}:
        args = ["--dry-run"] if route == "validate" else []
        result = CliRunner().invoke(cli, ["validate", *args, "--format", "json", str(path)])
        assert result.exit_code != 0
        assert message in result.output
        return
    with pytest.raises((ValueError, YamlUpgradeError, ClickException), match=message):
        if route is upgrade_yaml:
            route(path, tmp_path / "output.yml")
        elif route in {
            yaml_upgrade.load_yaml_bounded, StyleLedger.from_yaml_text,
            _yaml_io.load_user_yaml,
        }:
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
        message = "nesting depth"
    else:
        data["rows"] = [[0] * 2000] * 1000
        message = "aliases expand"

    def unexpected_copy(*args):
        pytest.fail("Validation started copying an unbounded graph")

    monkeypatch.setattr(engine, "thaw_copy", unexpected_copy)
    report = supy.validate_config(data)
    assert report.verdict == "cannot_run"
    assert [i.rule_id for i in report.errors] == ["invalid_document"]
    assert [i.code for i in report.errors] == ["document.invalid"]
    assert message in report.errors[0].message


@pytest.mark.parametrize(
    "route", [validate_config, frozen_schema.plain_mapping_data, to_current_schema]
)
def test_r14_excess_repeats_before_copy(route, monkeypatch):
    row = [0] * 500_000

    def unexpected_copy(*args, **kwargs):
        pytest.fail("Copy started before the expansion check")

    monkeypatch.setattr(engine, "thaw_copy", unexpected_copy)
    monkeypatch.setattr(frozen_schema, "_plain_copy", unexpected_copy)
    if route is validate_config:
        report = route({"rows": [row, row, row]})
        assert report.verdict == "cannot_run"
        assert [i.rule_id for i in report.errors] == ["invalid_document"]
        assert [i.code for i in report.errors] == ["document.invalid"]
        assert "aliases expand" in report.errors[0].message
    else:
        with pytest.raises((ValueError, YamlUpgradeError), match="aliases expand"):
            route({"rows": [row, row, row]})


def test_r14_only_repeated_mapping_counts_keys(monkeypatch):
    monkeypatch.setattr(frozen_schema, "_ALIAS_EXPANSION_LIMIT", 201)
    data = {key: key for key in range(100)}
    assert frozen_schema.plain_mapping_data([data, data]) == [data, data]
    data[100] = 100
    assert frozen_schema.plain_mapping_data(data) is data
    with pytest.raises(ValueError, match="aliases expand"):
        frozen_schema.plain_mapping_data([data, data])


def test_r14_yaml_repeat_boundary(monkeypatch):
    monkeypatch.setattr(yaml_upgrade, "_ALIAS_EXPANSION_LIMIT", 3)
    text = "a: &a {x: 1}\nb: *a\n"
    assert yaml_upgrade.load_yaml_bounded(text) == {"a": {"x": 1}, "b": {"x": 1}}
    with pytest.raises(YamlUpgradeError, match="aliases expand"):
        yaml_upgrade.load_yaml_bounded(text + "c: *a\n")


def test_r14_expansion_precedes_depth(monkeypatch):
    monkeypatch.setattr(frozen_schema, "_ALIAS_EXPANSION_LIMIT", 150)
    deep = []
    for _ in range(129):
        deep = [deep]
    with pytest.raises(ValueError, match="aliases expand"):
        frozen_schema.plain_mapping_data([deep, deep, deep])


@pytest.mark.slow(reason="High peak memory from constructing 160 independent sites")
def test_r14_large_unshared_sites(tmp_path):
    sample = files("supy") / "sample_data" / "sample_config.yml"
    header, site = sample.read_text(encoding="utf-8").split("\nsites:\n")
    original = yaml.safe_load(site)[0]
    document = yaml.safe_load(header)
    document["sites"] = [dict(deepcopy(original), gridiv=i) for i in range(1, 161)]
    assert frozen_schema.plain_mapping_data(document) is document
    assert len(SUEWSConfig.from_dict(document).sites) == 160
    path = tmp_path / "sites.yml"
    path.write_text(
        header + "\nsites:\n" + "".join(
            site.replace("gridiv: 1", f"gridiv: {i}", 1) for i in range(1, 161)
        ),
        encoding="utf-8",
    )
    assert len(SUEWSConfig.from_yaml(path).sites) == 160


@pytest.mark.parametrize("recursive", [True, False])
def test_r9_validate_yaml(tmp_path, recursive):
    path = tmp_path / "validation.yml"
    text = "a: &a [*a]" if recursive else _r9_anchor_chain("deep merge")
    path.write_text(text, encoding="utf-8")
    message = "recursive alias" if recursive else "nesting depth"
    report = supy.validate_config(path)
    assert report.verdict == "cannot_run"
    assert [i.rule_id for i in report.errors] == ["invalid_document"]
    assert [i.code for i in report.errors] == ["document.invalid"]
    assert message in report.errors[0].message


@pytest.mark.parametrize(
    "route", [matching_releases, to_current_schema, SchemaMigrator().migrate, SUEWSConfig.from_dict]
)
def test_r9_deep_tuple_key(route):
    # Tuple keys are allowed within the same depth bound as sequence values.
    key = ()
    for _ in range(1100):
        key = (key,)
    with pytest.raises((ValueError, YamlUpgradeError), match=r"nesting (?:is too deep|depth)"):
        route({key: 1})


@pytest.mark.parametrize("block", [{}, {"ref": {"desc": "x"}}])
def test_r9_empty_june_stebbs(block):
    data = release_document("2026.6.5")
    data["model"]["physics"]["stebbs"] = block
    assert matching_releases(data, "2026.5") == []


def test_empty_stebbs_explicit_conversion(tmp_path):
    data = release_document("2026.6.5")
    data["model"]["physics"]["stebbs"] = {}
    path = tmp_path / "june.yml"
    path.write_text(safe_dump_yaml(data), encoding="utf-8")
    converted = SchemaMigrator().migrate(data, from_version="2026.6.5")
    assert converted["schema_version"] == CURRENT_SCHEMA_VERSION
    target = tmp_path / "current.yml"
    upgrade_yaml(path, target, from_ver="2026.6.5")
    assert yaml.safe_load(target.read_text(encoding="utf-8")) == converted
    assert SUEWSConfig.from_yaml(target).model.physics == SUEWSConfig.from_dict(converted).model.physics


@pytest.mark.parametrize("key", ["version", "config_version"])
@pytest.mark.parametrize("valid", [True, False])
def test_in_memory_legacy_override(key, valid):
    data = release_document("2026.6.5")
    del data["schema_version"]
    data[key] = "2025.8.1" if key == "version" else "v1.0"
    if valid:
        result = to_current_schema(data, from_ver="2026.6.5")
        assert key not in result.document
        assert result.document["schema_version"] == CURRENT_SCHEMA_VERSION
        SUEWSConfig.from_dict(result.document)
    else:
        data["unknown_section"] = True
        with pytest.raises(ValueError, match="unknown_section"):
            to_current_schema(data, from_ver="2026.6.5")
    assert key in data


@pytest.mark.parametrize("metadata", [{"version": "2025.8.1"}, {"config_version": "v1.0"}])
def test_override_cannot_skip_legacy_reload(tmp_path, metadata):
    data = release_document("2026.6.5")
    del data["schema_version"]
    data.update(metadata, unknown_section=True)
    source, target = tmp_path / "old.yml", tmp_path / "new.yml"
    source.write_text(safe_dump_yaml(data), encoding="utf-8")
    with pytest.raises(ValueError, match="unknown_section"):
        SchemaMigrator().migrate(data, from_version="2026.6.5")
    with pytest.raises(ValueError, match="unknown_section"):
        upgrade_yaml(source, target, from_ver="2026.6.5")
    assert not target.exists()
    result = CliRunner().invoke(
        cli, ["convert", "-f", "2026.6.5", "-i", str(source), "-o", str(target)]
    )
    assert result.exit_code != 0
    assert "unknown_section" in result.output
    assert not target.exists()


@pytest.mark.parametrize("route", ["dict", "yaml"])
def test_r11_loader_depth_boundary(tmp_path, route):
    document = to_current_schema(release_document("2026.6.5")).document
    nested = 0
    for _ in range(127):  # The document root is the 128th container.
        nested = [nested]
    document["_metadata"] = nested
    if route == "yaml":
        path = tmp_path / "boundary.yml"
        path.write_text(safe_dump_yaml(document), encoding="utf-8")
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
    document["_metadata"] = [0] * 100_000
    loaded = SUEWSConfig.from_dict(document)
    assert loaded._yaml_raw["_metadata"] == document["_metadata"]

    with pytest.raises(ValueError, match="aliases expand"):
        SUEWSConfig.model_validate({**document, "_yaml_raw": document})


@pytest.mark.parametrize("reader", [_yaml_io.load_user_yaml, yaml_upgrade.load_yaml_bounded])
def test_unanchored_depth_and_undefined_alias(reader):
    # A mapping key contributes to depth even before checking hashability.
    assert reader("[" * 128 + "0" + "]" * 128)
    with pytest.raises(_yaml_io.GraphError, match="nesting depth"):
        reader("? " + "[" * 128 + "0" + "]" * 128 + "\n: value")
    with pytest.raises(yaml.YAMLError, match="undefined alias"):
        reader("missing: *unknown")


def test_r9_yaml_container_boundary():
    # The root and the anchor target each count as a container.
    lines = _r9_anchor_chain("cached").splitlines()
    assert yaml_upgrade.load_yaml_bounded("\n".join(lines[:127]))["k0"] == {"x": 1}
    with pytest.raises(YamlUpgradeError, match="nesting depth"):
        yaml_upgrade.load_yaml_bounded("\n".join(lines[:128]))


def test_r9_validation_rejects_indirect_merge_cycle(tmp_path):
    path = tmp_path / "cycle.yml"
    path.write_text("a: &a {<<: {<<: *a}}", encoding="utf-8")
    report = supy.validate_config(path)
    assert report.verdict == "cannot_run"
    assert [i.rule_id for i in report.errors] == ["invalid_document"]
    assert [i.code for i in report.errors] == ["document.invalid"]
    assert "recursive alias" in report.errors[0].message


@pytest.mark.parametrize("route", ["document", "migrator", "cli"])
def test_r19_historical_writer_round_trip(route, tmp_path):
    data = deepcopy(NOVEMBER_BY_CONTENT)
    data["sites"] = [{"properties": {"stebbs": {"ApplianceRating": 1}}}]
    migrator = SchemaMigrator()
    lineage = migrator.auto_detect_version(data)
    assert lineage == "2025.11"
    assert matching_releases(data) == ["2025.11.20"]

    if route == "cli":
        path = tmp_path / "november.yml"
        path.write_text(safe_dump_yaml(data), encoding="utf-8")
        result = CliRunner().invoke(
            cli, ["schema", "migrate", "--target-version", str(lineage), str(path)]
        )
        assert result.exit_code == 0, result.output
        assert "Already at target version" in result.output
        assert not path.with_suffix(".migrated.yml").exists()
        text = path.read_text(encoding="utf-8")
    else:
        if route == "document":
            migrated = yaml_upgrade.migrate_document(data, lineage, str(lineage))
        else:
            with pytest.warns(UserWarning, match="older than"):
                migrated = migrator.migrate(data, to_version=str(lineage))
        text = safe_dump_yaml(migrated)

    reread = yaml.safe_load(text)
    assert reread == data
    assert matching_releases(reread) == ["2025.11.20"]
    assert migrator.auto_detect_version(reread) == lineage


def test_r19_historical_target_safety_check():
    data = {"sites": [{"properties": {"stebbs": {"ApplianceRating": 1}}}]}
    # 2025.11 no longer collides with 2025.12, so a 2025.11.20 -> 2025.11
    # identity target stamps unambiguous 2025.11 and re-reads cleanly.
    with pytest.warns(UserWarning, match="older than"):
        nov = SchemaMigrator().migrate(data, from_version="2025.11.20", to_version="2025.11")
    assert nov["schema_version"] == "2025.11"
    assert resolve_document_schema(nov) == "2025.11"
    # Targeting a historical writer label whose release does not fit the
    # output is still refused.
    with pytest.raises(YamlUpgradeError, match=r"2026\.5"):
        SchemaMigrator().migrate(data, from_version="2026.6.5", to_version="2026.5")


@pytest.mark.parametrize(("label", "expected"), [
    ("2026.5", ["2026.6.5"]), ("0.1", ["2025.11.20"]),
    ("true", []), ("false", []), ("[]", []), ("{}", []),
])
def test_r19_numeric_writer_labels(label, expected):
    release = "2026.6.5" if label == "2026.5" else "2025.11.20"
    data = release_document(release)
    data.update(yaml.safe_load(f"schema_version: {label}"))
    assert matching_releases(data) == expected
    assert matching_releases(data, label=None) == [release]


@pytest.mark.parametrize("alias", ["stebbsmethod", "stebbs_method"])
def test_r19_nested_master_alias(alias):
    data = release_document("2026.6.5")
    physics = data["model"]["physics"]
    physics[alias] = physics.pop("stebbs")
    assert matching_releases(data) == ["2026.6.5"]
    assert resolve_document_schema(data) == "2026.5"
    for empty in ({}, {"ref": {"desc": "x"}}):
        physics[alias] = empty
        assert matching_releases(data) == []


@pytest.mark.parametrize("pair", [
    {"snow": "disabled", "snow_use": "enabled"},
    {"snow": "disabled", "snowuse": "enabled"},
    {"stabilitymethod": 3, "stability_method": 3},
    {"water_use": 0, "waterusemethod": 0},
    {"rcmethod": 0, "outer_cap_fraction": 0},
])
def test_r19_physics_spelling_controls(pair):
    data = {"schema_version": "2026.5", "model": {}}
    for key, value in pair.items():
        data["model"]["physics"] = {key: value}
        assert matching_releases(data) == ["2026.6.5"]
    data["model"]["physics"] = pair
    assert matching_releases(data) == []


@pytest.mark.parametrize("route", ["schema", "matching"])
def test_r19_non_schema_pointer(monkeypatch, route):
    release = "2026.6.5"
    read = frozen_schema._read
    index = json.loads(read("input_forms", "index.json"))
    path = ("input_forms", f"{release}.json")
    forms = json.loads(read(*path))
    forms["bookkeeping"]["x"] = {"$ref": "#/properties"}
    data = json.dumps(forms).encode()
    index[release] = frozen_schema._digest(data)
    replacements = {path: data, ("input_forms", "index.json"): json.dumps(index).encode()}
    monkeypatch.setattr(
        frozen_schema, "_read",
        lambda *parts: replacements[parts] if parts in replacements else read(*parts),
    )
    with pytest.raises(frozen_schema.FrozenSchemaError, match="schema location"):
        if route == "schema":
            frozen_schema.input_schema(release)
        else:
            matching_releases({}, "2026.5")


def test_r19_input_schema_is_caller_owned():
    frozen_schema.input_schema("2026.6.5")["properties"].clear()
    assert "model" in frozen_schema.input_schema("2026.6.5")["properties"]
    assert matching_releases(release_document("2026.6.5")) == ["2026.6.5"]


@pytest.mark.parametrize("label", ["0.1", None])
def test_r19_current_override_parity(label, tmp_path):
    data = {"model": {"physics": {}}, "sites": []}
    if label is not None:
        data["schema_version"] = label
    original = deepcopy(data)
    source, target = tmp_path / "source.yml", tmp_path / "target.yml"
    source.write_text(safe_dump_yaml(data), encoding="utf-8")
    upgrade_yaml(source, target, from_ver=CURRENT_SCHEMA_VERSION)
    written = yaml.safe_load(target.read_text(encoding="utf-8"))
    converted = to_current_schema(data, from_ver=CURRENT_SCHEMA_VERSION).document
    assert converted == written == SchemaMigrator().migrate(data, from_version=CURRENT_SCHEMA_VERSION)
    assert converted["schema_version"] == CURRENT_SCHEMA_VERSION
    converted["model"]["physics"]["snow_use"] = 0
    assert data == original


def _replace_release_index(monkeypatch, index):
    read = frozen_schema._read
    data = json.dumps(index).encode()
    monkeypatch.setattr(
        frozen_schema, "_read",
        lambda *parts: data if parts == ("index.json",) else read(*parts),
    )


@pytest.mark.parametrize("route", [
    "schema", "input_schema", "matching", "candidates", "resolve", "detect", "migrate",
])
def test_r20_duplicate_release_rejected_before_lookup(monkeypatch, route):
    release = "2025.11.20"
    raw = release_document(release)
    index = json.loads(frozen_schema._read("index.json"))
    index["lineages"]["other"] = dict(index["lineages"]["2025.11"])
    _replace_release_index(monkeypatch, index)
    lookups = {
        "schema": lambda: frozen_schema.schema(release),
        "input_schema": lambda: frozen_schema.input_schema(release),
        "matching": lambda: matching_releases(raw),
        "candidates": lambda: frozen_schema.candidate_releases(None),
    }
    migrations = {
        "resolve": lambda: resolve_document_schema(raw),
        "detect": lambda: SchemaMigrator().auto_detect_version(raw),
        "migrate": lambda: yaml_upgrade.migrate_document(raw, "2025.11", "2025.11"),
    }
    error = frozen_schema.FrozenSchemaError if route in lookups else YamlUpgradeError
    with pytest.raises(error, match=r"duplicate release 2025\.11\.20"):
        (lookups | migrations)[route]()


@pytest.mark.parametrize("field, value", [
    ("release", "2026.1"), ("pending", ["2026.1"]), ("pending", ["2026.1.28"]),
    ("pending", ["next", "next"]), ("pending", [None]),
    ("digest", "sha256:" + "A" * 64), ("digest", "sha256:abc"), ("digest", "a" * 64),
    *((field, bad) for field in ("lineage", "release", "pending")
      for bad in ("", " ", ".", "..", "../x", "a/b", "a\\b")),
])
def test_r20_invalid_release_index(monkeypatch, field, value):
    index = json.loads(frozen_schema._read("index.json"))
    lineages = index["lineages"]
    if field == "lineage":
        lineages[value] = lineages.pop("2025.10")
    elif field == "release":
        releases = lineages["2025.10"]
        releases[value] = releases.pop("2025.10.15")
    elif field == "digest":
        lineages["2025.10"]["2025.10.15"] = value
    else:
        index["pending"] = value if isinstance(value, list) else [value]
    _replace_release_index(monkeypatch, index)
    with pytest.raises(frozen_schema.FrozenSchemaError, match=r"index\.json"):
        frozen_schema.candidate_releases(None)


_HISTORICAL_RELEASES = {
    "2025.10.15": "2025.10", "2025.11.20": "2025.11", "2026.1.28": "2026.1",
    "2026.4.3": "2026.4", "2026.6.5": "2026.5",
}


def _historical_round_trip(data, source, target, route, tmp_path, *, supported=True):
    if route == "cli":
        path = tmp_path / "source.yml"
        path.write_text(safe_dump_yaml(data, sort_keys=False), encoding="utf-8")
        dest = path.with_suffix(".migrated.yml")
        result = CliRunner().invoke(
            cli, ["schema", "migrate", "--target-version", target, str(path)]
        )
        if not supported:
            assert result.exit_code == 1 and "No migration path" in result.output
            assert not dest.exists()
            return None
        assert result.exit_code == 0, result.output
        if not dest.exists():
            assert source == target == resolve_document_schema(data)
            assert data.get("schema_version") is not None
            assert "Already at target version" in result.output
            dest = path
        text = dest.read_text(encoding="utf-8")
    elif route == "document":
        if not supported:
            with pytest.raises(YamlUpgradeError, match="No upgrade handler"):
                yaml_upgrade.migrate_document(data, source, target)
            return None
        text = safe_dump_yaml(yaml_upgrade.migrate_document(data, source, target))
    else:
        migrator = SchemaMigrator()
        if not supported:
            with pytest.raises(ValueError, match="No migration path"):
                migrator.migrate(data, to_version=target)
            return None
        with pytest.warns(UserWarning, match="older than"):
            text = safe_dump_yaml(migrator.migrate(data, to_version=target))
    reread = yaml.safe_load(text)
    assert resolve_document_schema(reread) == target
    return reread


@pytest.mark.parametrize("release, source", _HISTORICAL_RELEASES.items())
@pytest.mark.parametrize("target", _HISTORICAL_RELEASES.values())
def test_r20_historical_migration_matrix(release, source, target, tmp_path):
    """Five identities and three routes to April are the only registered paths."""
    data = release_document(f"saved/{release}")
    if source == "2025.10":
        # October's saved 0.1 also fits November. Select its lineage explicitly.
        data["schema_version"] = source
    assert resolve_document_schema(data) == source
    supported = source == target or (
        target == "2026.4" and source in {"2025.10", "2025.11", "2026.1"}
    )
    outputs = [
        _historical_round_trip(data, source, target, route, tmp_path, supported=supported)
        for route in ("document", "migrator", "cli")
    ]
    assert outputs[0] == outputs[1] == outputs[2]
    if source == target:
        assert outputs[0] == data


@pytest.mark.parametrize("route", ["document", "migrator", "cli"])
def test_r20_unlabelled_november_historical_identity(route, tmp_path):
    raw = release_document("2025.11.20")
    assert "schema_version" not in raw
    assert SchemaMigrator().auto_detect_version(raw) == "2025.11"
    reread = _historical_round_trip(raw, "2025.11", "2025.11", route, tmp_path)
    assert reread == {**raw, "schema_version": "0.1"}
    assert matching_releases(reread) == ["2025.11.20"]


@pytest.mark.parametrize("label", [None, "2025.12", "wrong"])
def test_r20_explicit_november_identity(label):
    raw = release_document("2025.11.20")
    if label is not None:
        raw["schema_version"] = label
    with pytest.warns(UserWarning, match="older than"):
        result = SchemaMigrator().migrate(raw, from_version="2025.11.20", to_version="2025.11")
    assert result["schema_version"] == "0.1"
    assert resolve_document_schema(yaml.safe_load(safe_dump_yaml(result))) == "2025.11"


def test_r20_explicit_november_with_january_fit():
    raw = {"model": {"physics": {"rcmethod": 0}},
           "sites": [{"properties": {"stebbs": {"ApplianceRating": 1}}}]}
    assert matching_releases(raw) == ["2025.11.20", "2026.1.28"]
    assert resolve_document_schema({**raw, "schema_version": "2025.12"}) == "2026.1"
    with pytest.warns(UserWarning, match="older than"):
        result = SchemaMigrator().migrate(raw, from_version="2025.11.20", to_version="2025.11")
    assert resolve_document_schema(yaml.safe_load(safe_dump_yaml(result))) == "2025.11"


@pytest.mark.parametrize("route", ["yaml", "dict", "current", "validate", "match"])
def test_r20_scalar_metadata_keys(route, tmp_path):
    metadata = yaml.safe_load(
        "2026-06-01: calibration\n2026-06-01T10:30:00Z: timestamp\n"
        "!!binary YWJj: binary\ntrue: flag\nnull: missing\n2: integer\n2.5: float\n"
    )
    assert {type(k).__name__ for k in metadata} == {
        "date", "datetime", "bytes", "bool", "NoneType", "int", "float",
    }
    data = to_current_schema(release_document("2026.6.5")).document
    data["_metadata"] = metadata
    if route == "yaml":
        path = tmp_path / "keys.yml"
        path.write_text(safe_dump_yaml(data, sort_keys=False), encoding="utf-8")
        assert SUEWSConfig.from_yaml(path)._yaml_raw["_metadata"] == metadata
        assert not validate_config(path).errors
    elif route == "dict":
        assert SUEWSConfig.from_dict(data)._yaml_raw["_metadata"] == metadata
    elif route == "current":
        assert to_current_schema(data).document["_metadata"] == metadata
    elif route == "validate":
        assert not validate_config(data).errors
    else:
        # Current bookkeeping is outside the frozen release shapes.
        assert matching_releases(data, None) == []
        for key in metadata:
            with pytest.raises(frozen_schema.FrozenSchemaError, match="colliding mapping keys"):
                matching_releases({"nested": {key: 1, str(key): 2}})


def test_r20_tuple_metadata_keys(monkeypatch):
    key = (1, ("nested", None))
    data = to_current_schema(release_document("2026.6.5")).document
    data["_metadata"] = {key: "calibration"}
    assert SUEWSConfig.from_dict(data)._yaml_raw["_metadata"] == data["_metadata"]
    assert to_current_schema(data).document["_metadata"] == data["_metadata"]
    assert not validate_config(data).errors
    assert matching_releases(data, None) == []
    with pytest.raises(frozen_schema.FrozenSchemaError, match="colliding mapping keys"):
        matching_releases({key: 1, str(key): 2})
    # One repeated tuple costs its two containers and three scalar elements.
    monkeypatch.setattr(frozen_schema, "_ALIAS_EXPANSION_LIMIT", 5)
    pairs = [{key: 1}, {key: 2}]
    assert frozen_schema.plain_mapping_data(pairs) == pairs
    monkeypatch.setattr(frozen_schema, "_ALIAS_EXPANSION_LIMIT", 4)
    with pytest.raises(ValueError, match="aliases expand"):
        frozen_schema.plain_mapping_data(pairs)


def test_r20_key_depth_boundary(tmp_path):
    key = ()
    for _ in range(127):
        key = (key,)
    data = {key: 1}
    report = validate_config(data)
    assert report.verdict == "cannot_run"
    assert [i.rule_id for i in report.errors] == ["invalid_document"]
    assert [i.code for i in report.errors] == ["document.invalid"]
    assert "nesting depth" in report.errors[0].message
    for route in (matching_releases, to_current_schema, SUEWSConfig.from_dict):
        with pytest.raises((ValueError, YamlUpgradeError), match=r"nesting (?:is too deep|depth)"):
            route(data)
    path = tmp_path / "deep.yml"
    path.write_text("? " + "[" * 128 + "]" * 128 + "\n: 1\n", encoding="utf-8")
    with pytest.raises((ValueError, YamlUpgradeError), match=r"nesting (?:is too deep|depth)"):
        SUEWSConfig.from_yaml(path)


@pytest.mark.parametrize("value,expected", [
    (21.5, 21.5), ("21.5", 21.5), (" 21.5 ", 21.5), ("0", 0.0), (21, 21.0),
    (True, 18.0), (False, 18.0), ("nan", 18.0), ("inf", 18.0), ("-inf", 18.0),
    ("", 18.0), ("invalid", 18.0), (float("inf"), 18.0), (float("nan"), 18.0),
    (None, 18.0),
])
def test_r20_january_seed_after_yaml_round_trip(value, expected):
    data = release_document("2026.1.28")
    arch = data["sites"][0]["properties"]["building_archetype"]
    day = arch["HeatingSetpointTemperature"]["working_day"]
    day["1"] = value
    arch["CoolingSetpointTemperature"] = {}
    if expected != 18:
        assert matching_releases(data) == ["2026.1.28"]
    # An explicit source also exercises the fallback for invalid schedule bins.
    result = yaml_upgrade.migrate_document(data, "2026.1")
    written = yaml.safe_load(safe_dump_yaml(result))
    building = written["sites"][0]["properties"]["building_archetype"]
    assert building["setpoint_temperature_heating_air"]["value"] == expected
    assert building["setpoint_temperature_cooling_air"]["value"] == 27
    cooling = building["profile_setpoint_temperature_cooling_air"]
    assert cooling["working_day"]["1"] == pytest.approx(1 / 144)


@pytest.mark.parametrize("first,second", [("1", "2"), (1, 2), ("2", "10"), ("01", "2")])
def test_r28_setpoints_follow_bin_number(first, second):
    bins = [(first, "18.0"), (second, "23.0")]
    for order in (bins, bins[::-1]):
        data = release_document("2026.1.28")
        arch = data["sites"][0]["properties"]["building_archetype"]
        for name in ("HeatingSetpointTemperature", "CoolingSetpointTemperature"):
            arch[name]["working_day"] = dict(order)
        source = yaml.safe_load(yaml.safe_dump(data, sort_keys=False))
        result = yaml_upgrade.migrate_document(source, "2026.1")
        written = yaml.safe_load(safe_dump_yaml(result))
        building = written["sites"][0]["properties"]["building_archetype"]
        for kind in ("heating", "cooling"):
            assert building[f"setpoint_temperature_{kind}_air"]["value"] == 18


def test_r28_failed_validation_leaves_input_untouched(monkeypatch, caplog):
    data = {"schema_version": "2026.4", "sites": {}}
    monkeypatch.setattr(logger_supy, "propagate", True)
    with pytest.raises(ValueError, match="sites"):
        SUEWSConfig.model_validate(data)
    assert data == {"schema_version": "2026.4", "sites": {}}
    assert "converted in memory" not in caplog.text
    assert convert_to_current_schema(data) == (data, None, None)


def test_r20_quoted_numeric_advisories(capsys):
    assert not yaml_upgrade._weekly_profile_is_asymmetric({"monday": " 0.0 "})
    assert yaml_upgrade._weekly_profile_is_asymmetric({"monday": False})
    cfg = {"sites": [{"initial_states": {"grass": {"sdd_id": {"value": "1.5"}}}}]}
    yaml_upgrade._advise_lai_daily_increment_phenology(cfg)
    assert "non-zero" in capsys.readouterr().err


@pytest.mark.parametrize("label", ["0.1", None, "2025.11.20"])
def test_r21_detected_lineage_round_trip(label):
    data = release_document("2025.11.20")
    if label:
        data["schema_version"] = label
    migrator = SchemaMigrator()
    detected = migrator.auto_detect_version(data)
    assert type(detected) is str
    assert detected == "2025.11"
    for source in (detected, str(detected), json.loads(json.dumps(detected))):
        with pytest.warns(UserWarning, match="older than"):
            migrated = migrator.migrate(data, from_version=source, to_version="2025.11")
        assert migrated == {**data, "schema_version": "0.1"}
        assert resolve_document_schema(migrated) == detected


def test_r21_schema_cli_retains_tagged_november_source(tmp_path):
    data = {**NOVEMBER_BY_CONTENT, "schema_version": "2025.11.20"}
    data["sites"] = [{"properties": {"stebbs": {"ApplianceRating": 1}}}]
    result = _historical_round_trip(data, "2025.11", "2025.11", "cli", tmp_path)
    assert result == {**data, "schema_version": "0.1"}


def test_r21_november_lineage_survives_january_writer_match():
    data = deepcopy(NOVEMBER_BY_CONTENT)
    data["sites"] = [
        {
            "properties": {
                "lat": 51.5,
                "lng": -0.1,
                "alt": 40.0,
                "timezone": 0,
                "surfacearea": 100.0,
                "z": 40.0,
                "z0m_in": 1.0,
                "zdm_in": 5.0,
                "pipecapacity": 100.0,
                "runofftowater": 0.1,
                "stebbs": {"ApplianceRating": 1},
            }
        }
    ]
    migrator = SchemaMigrator()
    detected = migrator.auto_detect_version(data)
    assert detected == "2025.11"
    for source in (detected, str(detected), json.loads(json.dumps(detected))):
        assert resolve_document_schema(data, source) == "2025.11"
        with pytest.warns(UserWarning, match="older than"):
            assert migrator.migrate(data, from_version=source, to_version="2025.11") == data
    del data["schema_version"]
    with pytest.raises(YamlUpgradeError, match="several releases fit"):
        migrator.auto_detect_version(data)
    # 2025.11 is an unambiguous lineage key (no longer collides with the 2025.12
    # writer label), so an explicit from_version="2025.11" migrates directly.
    migrated = migrator.migrate(data, from_version=detected)
    assert migrated["schema_version"] == CURRENT_SCHEMA_VERSION
    for tag, lineage in [("2026.1.28", "2026.1"), ("2025.11.20", "2025.11")]:
        with pytest.warns(UserWarning, match="older than"):
            result = migrator.migrate(data, from_version=tag, to_version=lineage)
        assert resolve_document_schema(result) == lineage


@pytest.mark.parametrize("release", ["2026.1.28", "2026.4.3"])
def test_r21_historical_2025_12_label_resolves_without_lineage_conflict(release, tmp_path):
    """2025.12 is purely a historical writer label (2026.1.28 / 2026.4.3), never a lineage."""
    data = {**release_document(release), "schema_version": "2025.12"}
    lineage = _HISTORICAL_RELEASES[release]
    assert resolve_document_schema(data) == resolve_document_schema(data, release) == lineage
    assert resolve_document_schema(data, "2025.12") == lineage
    src, dest = tmp_path / "input.yml", tmp_path / "output.yml"
    src.write_text(safe_dump_yaml(data), encoding="utf-8")
    assert yaml_upgrade.migrate_document(data, "2025.12")["schema_version"] == CURRENT_SCHEMA_VERSION
    assert SchemaMigrator().migrate(data, from_version="2025.12")["schema_version"] == CURRENT_SCHEMA_VERSION
    converted = to_current_schema(data, from_ver="2025.12")
    assert converted.source_label == "2025.12"
    assert converted.document["schema_version"] == CURRENT_SCHEMA_VERSION
    upgrade_yaml(src, dest, from_ver="2025.12")
    assert yaml.safe_load(dest.read_text(encoding="utf-8"))["schema_version"] == CURRENT_SCHEMA_VERSION

    cli_result = CliRunner().invoke(cli, ["schema", "version", str(src)])
    assert cli_result.exit_code == 0, cli_result.output
    assert "Compatible" in cli_result.output
    assert "Incompatible" not in cli_result.output


def test_r21_november_2025_refused_with_explicit_2025_12(tmp_path):
    """Unlabelled 2025.11.20 config must be refused under explicit from_version='2025.12'."""
    data = release_document("2025.11.20")
    data.pop("schema_version", None)
    with pytest.raises(YamlUpgradeError, match="no release fits") as exc_info:
        resolve_document_schema(data, "2025.12")
    msg = str(exc_info.value)
    assert "2026.1.28" in msg and "2026.4.3" in msg

    mislabelled = tmp_path / "nov_mislabelled_2025_12.yml"
    mislabelled.write_text(
        safe_dump_yaml({**data, "schema_version": "2025.12"}), encoding="utf-8"
    )
    cli_result = CliRunner().invoke(cli, ["schema", "version", str(mislabelled)])
    assert cli_result.exit_code == 0, cli_result.output
    assert "Incompatible" in cli_result.output


@pytest.mark.parametrize("release, label", [("2025.11.20", "0.1"), ("2026.6.5", "2026.5")])
def test_r21_explicit_writer_label(release, label):
    data = release_document(release)
    lineage = _HISTORICAL_RELEASES[release]
    with pytest.warns(UserWarning, match="older than"):
        output = SchemaMigrator().migrate(data, from_version=label, to_version=lineage)
    assert output["schema_version"] == label
    assert resolve_document_schema(output) == lineage


@pytest.mark.parametrize("route", ["document", "migrator", "cli"])
@pytest.mark.parametrize("release, writer", [
    ("2025.11.20", "0.1"), ("2026.1.28", "2025.12"),
    ("2026.4.3", "2025.12"), ("2026.6.5", "2026.5"),
])
def test_r21_unlabelled_historical_identity(release, writer, route, tmp_path):
    data = release_document(release)
    data.pop("schema_version", None)
    lineage = _HISTORICAL_RELEASES[release]
    assert SchemaMigrator().auto_detect_version(data) == lineage
    reread = _historical_round_trip(data, lineage, lineage, route, tmp_path)
    assert reread == {**data, "schema_version": writer}
    assert SchemaMigrator().auto_detect_version(reread) == lineage


def test_r21_ambiguous_october_writer_falls_back_to_lineage():
    data = release_document("2025.10.15")
    data.pop("schema_version", None)
    assert len(matching_releases(data, "0.1")) == 2
    result = yaml_upgrade.migrate_document(data, "2025.10", "2025.10")
    assert result["schema_version"] == resolve_document_schema(result) == "2025.10"


@pytest.mark.parametrize("path, key", [
    (("index.json",), "2025.11"),
    (("index.json",), "2025.11.20"),
    (("input_forms", "index.json"), "2025.11.20"),
    (("2025.11", "2025.11.20", "manifest.json"), "schema.json"),
    (("input_forms", "2025.11.20.json"), "release"),
])
def test_r21_duplicate_json_members(monkeypatch, path, key):
    # A last-key-wins decoder would see exactly the original pinned object.
    read = frozen_schema._read
    marker = json.dumps(key).encode() + b":"
    raw = read(*path)
    assert marker in raw
    altered = raw.replace(marker, marker + b"null," + marker, 1)
    replacements = {path: altered}
    if path[-1] != "index.json":
        index_path = (*path[:-1], "index.json") if path[0] == "input_forms" else ("index.json",)
        replacements[index_path] = read(*index_path).replace(
            frozen_schema._digest(raw).encode(), frozen_schema._digest(altered).encode()
        )
    monkeypatch.setattr(
        frozen_schema, "_read",
        lambda *parts: replacements[parts] if parts in replacements else read(*parts),
    )
    with pytest.raises(frozen_schema.FrozenSchemaError, match="duplicate JSON key"):
        frozen_schema.input_schema("2025.11.20")
    with pytest.raises(YamlUpgradeError, match="duplicate JSON key"):
        resolve_document_schema(NOVEMBER_BY_CONTENT)


@pytest.mark.parametrize("route", ["plain", "dict", "yaml", "current", "unlabelled"])
def test_r21_set_metadata_detached(route, tmp_path):
    data = to_current_schema(release_document("2026.6.5")).document
    data.update(yaml.safe_load("_metadata: {tags: &tags !!set {a: null, b: null}, other: *tags}"))
    original = data["_metadata"]["tags"]
    if route == "plain":
        result = frozen_schema.plain_mapping_data(data, detach=True)
    elif route == "dict":
        result = SUEWSConfig.from_dict(data)._yaml_raw
    elif route == "yaml":
        path = tmp_path / "tags.yml"
        path.write_text(yaml.safe_dump(data), encoding="utf-8")
        result = SUEWSConfig.from_yaml(path)._yaml_raw
    else:
        if route == "unlabelled":
            data.pop("schema_version")
        result = to_current_schema(data).document
    original.add("mutated")
    metadata = result["_metadata"]
    assert metadata["tags"] == {"a", "b"}
    metadata["tags"].add("local")
    assert metadata["other"] == {"a", "b"}
    assert "local" not in original


@pytest.mark.parametrize("kind", [set, frozenset])
def test_r21_set_graph_bounds(monkeypatch, kind):
    inner = frozenset({("nested",)})
    shared = kind({inner})
    monkeypatch.setattr(frozen_schema, "_ALIAS_EXPANSION_LIMIT", 4)
    assert frozen_schema.plain_mapping_data([shared, shared]) == [shared, shared]
    monkeypatch.setattr(frozen_schema, "_ALIAS_EXPANSION_LIMIT", 3)
    with pytest.raises(ValueError, match="aliases expand"):
        frozen_schema.plain_mapping_data([shared, shared])
    for _ in range(frozen_schema._MAX_CONTAINER_DEPTH):
        inner = frozenset({inner})
    with pytest.raises(YamlUpgradeError, match="nesting depth"):
        to_current_schema({"_metadata": {"tags": kind({inner})}})


def test_r21_set_cycle():
    class HashableSet(set):
        __hash__ = object.__hash__

    tags = HashableSet()
    tags.add(tags)
    with pytest.raises(ValueError, match="recursive alias"):
        frozen_schema.plain_mapping_data({"tags": tags}, detach=True)


@pytest.mark.parametrize("release, lineage", _HISTORICAL_RELEASES.items())
@pytest.mark.parametrize("route", ["document", "migrator", "cli"])
def test_r22_explicit_saved_identity(release, lineage, route, tmp_path):
    data = release_document(f"saved/{release}")
    expected = deepcopy(data)
    if release == "2025.10.15":
        expected["schema_version"] = lineage
    if route == "document":
        migrated = yaml_upgrade.migrate_document(data, release, lineage)
    elif route == "migrator":
        with pytest.warns(UserWarning, match="older than"):
            migrated = SchemaMigrator().migrate(data, from_version=release, to_version=lineage)
    else:
        src = tmp_path / "source.yml"
        src.write_bytes((FIXTURES / "saved" / f"{release}.yml").read_bytes())
        result = CliRunner().invoke(
            cli, ["schema", "migrate", "--from", release, "--target-version", lineage, str(src)]
        )
        assert result.exit_code == 0, result.output
        dest = src.with_suffix(".migrated.yml")
        if data == expected:
            assert not dest.exists()
            assert "Already at target version" in result.output
            dest = src
        migrated = read_yaml_file(dest)[0]
    assert migrated == expected
    assert resolve_document_schema(migrated) == lineage


@pytest.mark.parametrize("route", ["direct", "detected", "string", "cli"])
def test_r22_collapsed_development_label(route, tmp_path):
    data = _june_with_master("stebbs", {})
    data["schema_version"] = "2026.5.dev3"
    migrator = SchemaMigrator()
    detected = migrator.auto_detect_version(data)
    assert detected == "2026.5"
    expected = migrator.migrate(data, from_version="2026.6.5")
    if route == "cli":
        src = tmp_path / "source.yml"
        src.write_text(safe_dump_yaml(data), encoding="utf-8")
        result = CliRunner().invoke(cli, ["schema", "migrate", str(src)])
        assert result.exit_code == 0, result.output
        migrated = read_yaml_file(src.with_suffix(".migrated.yml"))[0]
    elif route == "direct":
        migrated = migrator.migrate(data)
    else:
        source = detected if route == "detected" else str(detected)
        assert resolve_document_schema(data, source) == detected
        migrated = migrator.migrate(data, from_version=source)
    assert migrated == expected
    assert migrated["schema_version"] == CURRENT_SCHEMA_VERSION


def test_r22_boolean_ohm_with_qf(tmp_path):
    data = release_document("2026.6.5")
    data["model"]["physics"]["storage_heat"] = {"ohm": {"value": True}, "ohm_inc_qf": 0}
    assert matching_releases(data) == ["2026.6.5"]
    assert resolve_document_schema(data) == "2026.5"
    src, dest = tmp_path / "source.yml", tmp_path / "current.yml"
    src.write_text(safe_dump_yaml(data), encoding="utf-8")
    upgrade_yaml(src, dest)
    assert read_yaml_file(dest)[0] == to_current_schema(data).document
    physics = SUEWSConfig.from_dict(data).model.physics.model_dump(mode="json")
    assert physics["storage_heat"]["value"] == 1
    qf = physics["ohm_inc_qf"]
    assert (qf["value"] if isinstance(qf, dict) else qf) == 0


@pytest.mark.parametrize("field, off, on", [
    ("storage_heat", "observed", "ohm"),
    ("net_radiation", "forcing", "narp"),
    ("emissions", "observed", "simple"),
])
def test_r22_boolean_family_codes(field, off, on):
    data = {"schema_version": "2026.5", "model": {}}
    for flag, family in [(False, off), (True, on)]:
        for value in (flag, {"value": flag}, {family: {"value": flag}}):
            data["model"]["physics"] = {field: value}
            assert matching_releases(data) == ["2026.6.5"]
        data["model"]["physics"] = {field: {family: {"value": not flag}}}
        assert matching_releases(data) == []


@pytest.mark.parametrize("release, lineage", _HISTORICAL_RELEASES.items())
@pytest.mark.parametrize("wrapped", [False, True])
@pytest.mark.parametrize("length", [4, 5, 6])
def test_r22_paved_temperature_length(release, lineage, wrapped, length, tmp_path):
    data = release_document(f"saved/{release}")
    values = [15.0] * length
    temperature = {"value": values, "ref": {"desc": "measured"}} if wrapped else values
    data["sites"][0]["initial_states"]["paved"]["temperature"] = temperature
    src, dest = tmp_path / "source.yml", tmp_path / "current.yml"
    src.write_text(safe_dump_yaml(data), encoding="utf-8")
    if length != 5:
        assert matching_releases(data) == []
        for route in (resolve_document_schema, to_current_schema):
            with pytest.raises(YamlUpgradeError, match="no release fits"):
                route(data)
        with pytest.raises(ValueError, match="no release fits"):
            SUEWSConfig.from_dict(data)
        with pytest.raises(YamlUpgradeError, match="no release fits"):
            upgrade_yaml(src, dest)
        assert not dest.exists()
        return

    if release == "2025.10.15":
        assert matching_releases(data) == [release, "2025.11.20"]
        with pytest.raises(YamlUpgradeError, match="several releases fit"):
            resolve_document_schema(data)
        # Only the explicit source distinguishes October from November.
        data = yaml_upgrade.migrate_document(data, release, lineage)
        src.write_text(safe_dump_yaml(data), encoding="utf-8")
    else:
        assert matching_releases(data) == [release]
    assert resolve_document_schema(data) == lineage
    upgrade_yaml(src, dest)
    assert read_yaml_file(dest)[0] == to_current_schema(data).document
    loaded = SUEWSConfig.from_dict(data).sites[0].initial_states.paved.temperature
    assert getattr(loaded, "value", loaded) == values


@pytest.mark.parametrize("field", ["storage_heat", "storageheatmethod", "storage_heat_method"])
@pytest.mark.parametrize("flat", ["ohmincqf", "ohm_inc_qf"])
def test_r23_cross_level_qf(field, flat):
    for key in ("include_qf", "ohm_inc_qf", "ohmincqf"):
        forms = [{"ohm": {key: 1}}]
        if key != "include_qf":
            forms.append({"value": 1, key: 1})
        for storage in forms:
            physics = {field: storage}
            data = {"model": {"physics": physics}}
            assert matching_releases(data, "2026.5") == ["2026.6.5"]
            physics[flat] = 0
            assert matching_releases(data, None) == []


@pytest.mark.parametrize("master", MASTER_SPELLINGS)
def test_r23_stebbs_flat_switches(master):
    for switch in ("capacitance", "outer_cap_fraction", "rcmethod", "rc_method",
                   "setpoint", "setpointmethod", "same_albedo_wall", "same_albedo_roof",
                   "same_emissivity_wall", "same_emissivity_roof"):
        physics = {switch: 1}
        for value in (1.0, {"value": 1.0}, {"enabled": True}):
            physics[master] = value
            expected = [] if value == {"enabled": True} else ["2026.6.5"]
            assert matching_releases({"model": {"physics": physics}}, "2026.5") == expected


@pytest.mark.parametrize("field,accepted", [
    ("enabled", False), ("parameters", False), ("parameter_source", False),
    ("capacitance", True), ("setpoint", True),
])
def test_r23_wrapped_null_depends_on_field(field, accepted):
    data = {"model": {"physics": {"stebbs": {field: {"value": None}}}}}
    assert matching_releases(data, None) == (["2026.6.5"] if accepted else [])


@pytest.mark.parametrize("value,accepted", [
    (1.0, False), (0.0, False), (1, True), (True, True), ("\u2009YeS\t", True),
])
def test_r23_include_qf_scalar(value, accepted):
    data = {"model": {"physics": {"storage_heat": {"ohm": {"include_qf": value}}}}}
    assert matching_releases(data, None) == (["2026.6.5"] if accepted else [])


@pytest.mark.parametrize("physics,accepted", [
    ({"storage_heat": {"ohm": {"value": 1.0}}}, True),
    ({"storage_heat": {"ohm": {"ohmincqf": {"value": None}}}}, True),
    ({"storage_heat": {"scheme": None, "ohm_inc_qf": 1}}, True),
    ({"storage_heat": {"value": None, "ohm_inc_qf": 1}}, True),
    ({"storage_heat": {"ohm": {"include_qf": {"value": None}}}}, False),
    ({"storage_heat": {"ohm": {"value": 1.5}}}, False),
    ({"stebbs": {"enabled": 1.0}}, True),
    ({"net_radiation": {"narp": {"scheme": " FORCING "}}}, True),
    ({"net_radiation": {"narp": {"scheme": "bad"}}}, False),
    ({"net_radiation": {"forcing": {"ref": {"desc": "ok"}}, "ref": 42}}, True),
    ({"net_radiation": {"forcing": {"ref": 42}, "ref": {"desc": "ok"}}}, False),
    ({"emissions": {"heat": "observed", "co2": {"ref": {}}}}, False),
    ({"emissions": {"heat": "observed", "ref": {"desc": "ok"}}}, True),
])
def test_r23_orthogonal_and_family_inputs(physics, accepted):
    data = {"model": {"physics": physics}}
    original = deepcopy(data)
    assert matching_releases(data, "2026.5") == (["2026.6.5"] if accepted else [])
    assert data == original


@pytest.mark.parametrize("control", [
    {"forcing": {"file": "ok"}, "forcing_file": 42},
    {"forcing": 42, "forcing_file": "ok"},
    {"output": {}, "output_file": {"dir": 42}},
    {"output_file": {"dir": "ok", "path": 42}},
    {"output_file": 42},
])
def test_r23_control_precedence(control):
    data = {"model": {"control": control}}
    original = deepcopy(data)
    assert matching_releases(data, "2026.5") == ["2026.6.5"]
    assert data == original


@pytest.mark.parametrize("release", _HISTORICAL_RELEASES)
def test_r23_timezone(release):
    data = release_document(release)
    expected = matching_releases(data, None)
    assert release in expected
    for value in (5.5, 5.5005, 5.123, -0.001):
        for zone in (value, {"value": value}):
            data["sites"][0]["properties"]["timezone"] = zone
            assert matching_releases(data, None) == (expected if value in {5.5, 5.5005} else [])


@pytest.mark.parametrize("release", _HISTORICAL_RELEASES)
def test_r23_enum_booleans(release):
    data = release_document(release)
    expected = matching_releases(data, None)
    physics = data["model"]["physics"]
    key = "storage_heat" if release == "2026.6.5" else "storageheatmethod"
    for value in (True, 1, 1.0, {"value": False}, 0.5, "1"):
        physics[key] = value
        assert matching_releases(data, None) == ([] if not isinstance(value, dict) and value in {0.5, "1"} else expected)


@pytest.mark.parametrize("value", ["0.5_7", "1_000", "1e1_0", True, " NaN ", None, "1__0"])
def test_r23_profile_parsing(value):
    data = release_document("2026.1.28")
    arch = data["sites"][0]["properties"]["building_archetype"]
    day = arch["HeatingSetpointTemperature"]["working_day"]
    day[next(iter(day))] = value
    assert matching_releases(data, None) == ([] if value == "1__0" else ["2026.1.28"])


@pytest.mark.parametrize("value", [False, True, "NaN", float("inf")])
def test_r23_profile_split_reports_unused_seed(value, capsys):
    profile = {"working_day": {"1": value}}
    building = {"HeatingSetpointTemperature": profile}
    assert yaml_upgrade._split_profile_fields(building)
    assert building["HeatingSetpointTemperatureProfile"] == profile
    assert building["HeatingSetpointTemperature"] == {"value": 18.0}
    assert "cannot seed" in capsys.readouterr().err


def test_r23_run_recursive_alias(tmp_path):
    path = tmp_path / "recursive.yml"
    path.write_text("_metadata: &loop [*loop]\n", encoding="utf-8")
    result = CliRunner().invoke(cli, ["run", str(path)])
    assert result.exit_code == 1
    assert "recursive alias" in result.output
    assert "Unexpected error" not in result.output


@pytest.mark.parametrize("mode", ["text", "json"])
@pytest.mark.parametrize("dry_run", [False, True])
def test_r23_forcing_yaml_error(tmp_path, mode, dry_run):
    path, forcing = tmp_path / "broken.yml", tmp_path / "forcing.txt"
    path.write_text("model: [\n", encoding="utf-8")
    forcing.write_text("input", encoding="utf-8")
    outputs = [tmp_path / name for name in ("new.yml", "new.txt", "report.json")]
    args = ["convert", "-i", str(path), "-o", str(outputs[0]), "--forcing", str(forcing),
            "--forcing-output", str(outputs[1]), "--manifest", str(outputs[2]), "--format", mode]
    result = CliRunner().invoke(cli, args + (["--dry-run"] if dry_run else []))
    assert isinstance(result.exception, SystemExit)
    assert result.exit_code != 0
    assert "expected" in result.output.lower()
    if mode == "json":
        envelope = json.loads(result.output)
        assert envelope["status"] == "error"
        if dry_run:
            assert envelope["data"]["errors"]
    assert not any(path.exists() for path in outputs)


@pytest.mark.parametrize("key", ["ohm_inc_qf", "ohmincqf"])
@pytest.mark.parametrize("method", [{"scheme": 1}, {"value": 1}, {"ohm": {"value": 1}}])
@pytest.mark.parametrize("outer, predicate, valid", [
    (42, {"desc": "QF"}, False),
    ({"desc": "heat"}, 42, False),
    (None, {"desc": "QF"}, True),
    ({"desc": "heat"}, None, True),
])
def test_r24_independent_heat_and_qf_references(key, method, outer, predicate, valid):
    data = release_document("2026.6.5")
    data["model"]["physics"]["storage_heat"] = {
        **method, "ref": outer, key: {"value": 0, "ref": predicate},
    }
    assert matching_releases(data, "2026.5") == (["2026.6.5"] if valid else [])


@pytest.mark.parametrize("target", ["2026.5", "2026.6.5", "2026.5.dev14"])
def test_r24_skip_release_identity(tmp_path, monkeypatch, target):
    monkeypatch.chdir(tmp_path)
    path = Path("june.yml")
    original = b"# Keep this comment\n" + (FIXTURES / "2026.6.5.yml").read_bytes()
    path.write_bytes(original)
    result = CliRunner().invoke(cli, [
        "schema", "migrate", "-f", "2026.6.5", "--target-version", target, "-o", ".", str(path),
    ])
    assert result.exit_code == 0, result.output
    assert "Already at target version" in result.output
    assert path.read_bytes() == original


_R24_INPUT = b"# Keep this comment\nschema_version: '2026.6.dev27'\nname: original\n"


@pytest.mark.parametrize("dry", [False, True])
@pytest.mark.parametrize("alias", ["dot", "directory", "symlink-dir", "symlink", "hardlink", "other"])
def test_r24_protect_all_inputs(tmp_path, monkeypatch, alias, dry):
    monkeypatch.chdir(tmp_path)
    path = Path("cfg.yml")
    path.write_bytes(_R24_INPUT)
    out = Path("out")
    paths = [path]
    if alias == "dot":
        out = Path(".")
    elif alias == "directory":
        out = tmp_path
    elif alias == "symlink-dir":
        out.symlink_to(tmp_path, target_is_directory=True)
    elif alias == "other":
        paths.append(path.with_suffix(".migrated.yml"))
        paths[1].write_bytes(_R24_INPUT + b"# Second input\n")
    else:
        out.mkdir()
        dest = out / path.name
        if alias == "symlink":
            dest.symlink_to(path.resolve())
        else:
            dest.hardlink_to(path)
    originals = [p.read_bytes() for p in paths]
    options = [] if alias == "other" else ["-o", str(out)]
    if dry:
        options.append("--dry-run")
    result = CliRunner().invoke(cli, ["schema", "migrate", *options, *map(str, paths)])
    assert result.exit_code == 1, result.output
    assert "input" in result.output.lower()
    assert [p.read_bytes() for p in paths] == originals


@pytest.mark.parametrize("dry", [False, True])
@pytest.mark.parametrize("existing", [False, True])
def test_r24_duplicate_destinations(tmp_path, dry, existing):
    paths = [tmp_path / folder / "cfg.yml" for folder in ("a", "b")]
    for path in paths:
        path.parent.mkdir()
        path.write_bytes(_R24_INPUT)
    dest = tmp_path / "out" / "cfg.yml"
    if existing:
        dest.parent.mkdir()
        dest.write_bytes(b"preserve me")
    options = ["--dry-run"] if dry else []
    result = CliRunner().invoke(cli, [
        "schema", "migrate", *options, "-o", str(dest.parent), *map(str, paths),
    ])
    assert result.exit_code == 1, result.output
    assert "same migration output" in result.output.lower()
    if existing:
        assert dest.read_bytes() == b"preserve me"
    else:
        assert not dest.exists()
    assert all(path.read_bytes() == _R24_INPUT for path in paths)


@pytest.mark.parametrize("options", [
    ["-f", "2099.1", "--target-version", "2099.1"],
    ["-f", "2099.1"],
    ["--target-version", "2099.1"],
])
def test_r24_unknown_cli_endpoint(tmp_path, options):
    path = tmp_path / "cfg.yml"
    path.write_bytes(_R24_INPUT)
    dest = tmp_path / "out"
    result = CliRunner().invoke(cli, ["schema", "migrate", *options, "-o", str(dest), str(path)])
    assert result.exit_code == 1, result.output
    assert "2099.1" in result.output and "Needs review" not in result.output
    assert not dest.exists()
    assert path.read_bytes() == _R24_INPUT


@pytest.mark.parametrize("unknown", ["2099.1", "2026.5.dev99", "bogus"])
@pytest.mark.parametrize("route", [
    "resolve", "migrator", "detected", "document", "steps", "raw", "upgrade",
])
def test_r24_unknown_version(tmp_path, route, unknown):
    data = {"schema_version": unknown}
    src, dest = tmp_path / "source.yml", tmp_path / "out.yml"
    src.write_bytes(_R24_INPUT)
    migrator = SchemaMigrator()
    call = {
        "resolve": lambda: resolve_document_schema(data, unknown),
        "migrator": lambda: migrator.migrate(data, unknown, unknown),
        "detected": lambda: migrator.migrate(data, to_version=unknown),
        "document": lambda: yaml_upgrade.migrate_document(data, unknown, unknown),
        "steps": lambda: yaml_upgrade.migrate_document(data, CURRENT_SCHEMA_VERSION, unknown, steps=[]),
        "raw": lambda: migrator._raw_checks(unknown),
        "upgrade": lambda: upgrade_yaml(src, dest, from_ver=unknown),
    }[route]
    with pytest.raises((ValueError, YamlUpgradeError), match="No migration path") as exc:
        call()
    assert unknown in str(exc.value)
    assert not dest.exists()


def test_r24_custom_endpoints_are_instance_local():
    migrator = SchemaMigrator()
    migrator.migration_handlers["1.0", "1.1"] = lambda cfg: {**cfg, "visited": True}
    data = {"schema_version": "1.0"}
    with pytest.warns(UserWarning, match="older than"):
        result = migrator.migrate(data, "1.0", "1.1")
        assert result == {"schema_version": "1.1", "visited": True}
        assert migrator.migrate(result, "1.1", "1.1") == result
    with pytest.raises((ValueError, YamlUpgradeError), match="No migration path"):
        SchemaMigrator().migrate(result, "1.1", "1.1")


@pytest.mark.parametrize("release", ["2026.1.28", "2026.4.3"])
def test_r25_historical_2025_12_identity_target_round_trips(release):
    """Historical writer label 2025.12 resolves to the matching release lineage on identity target."""
    data = {**release_document(release), "schema_version": "2025.12"}
    lineage = _HISTORICAL_RELEASES[release]
    result = yaml_upgrade.migrate_document(data, "2025.12", lineage, steps=[])
    assert resolve_document_schema(result) == lineage


@pytest.mark.parametrize("release", _HISTORICAL_RELEASES)
def test_r25_public_source_resolution(release):
    data = release_document(f"saved/{release}")
    before = deepcopy(data)
    lineage = _HISTORICAL_RELEASES[release]
    result = yaml_upgrade.migrate_document(data, release, lineage)
    assert resolve_document_schema(result) == lineage
    assert yaml_upgrade.migrate_document(result, lineage, lineage) == result
    if release == "2025.10.15":
        with pytest.raises(YamlUpgradeError, match="several releases fit"):
            yaml_upgrade.migrate_document(data, "0.1")
    elif release == "2025.11.20":
        assert yaml_upgrade.migrate_document(data, "0.1", lineage) == result
    assert data == before


def test_r25_direct_custom_handler():
    migrator = SchemaMigrator()
    migrator.migration_handlers["1.0", "1.1"] = lambda cfg: {**cfg, "visited": True}
    data = {"schema_version": "1.0"}
    result = yaml_upgrade.migrate_document(data, "1.0", "1.1", _migrator=migrator)
    assert result == {"schema_version": "1.1", "visited": True}
    assert data == {"schema_version": "1.0"}


_FALSE_ROOTS = ["false\n", "0\n", "0.0\n", "", "null\n", "[]\n", '""\n']


@pytest.mark.parametrize("text", _FALSE_ROOTS)
@pytest.mark.parametrize("explicit", [False, True])
@pytest.mark.parametrize("route", ["upgrade", "file", "check", "soil", "paired"])
def test_r27_invalid_root_api(tmp_path, text, explicit, route):
    src, dest = tmp_path / "old.yml", tmp_path / "new.yml"
    src.write_text(text, encoding="utf-8")
    forcing = tmp_path / "forcing.txt"
    forcing.write_bytes(b"untouched")
    source = "2026.6.dev28"
    override = {"from_version": source} if explicit else {}
    with pytest.raises(YamlUpgradeError, match="mapping"):
        if route == "file":
            migrate_config_file(str(src), str(dest), **override)
        elif route == "check":
            check_migration_needed(str(src), **override)
        elif route == "upgrade":
            upgrade_yaml(src, dest, from_ver=source if explicit else None)
        else:
            convert = (
                convert_soil_observation_files
                if route == "soil" else yaml_upgrade.upgrade_soil_observation
            )
            convert(
                src, forcing, dest, tmp_path / "new.txt", tmp_path / "manifest.json",
                from_ver=source if explicit else None,
            )
    assert set(tmp_path.iterdir()) == {src, forcing}
    assert src.read_bytes() == text.encode()
    assert forcing.read_bytes() == b"untouched"


@pytest.mark.parametrize("text", _FALSE_ROOTS)
@pytest.mark.parametrize("explicit", [False, True])
@pytest.mark.parametrize("route", ["text", "json", "migrate", "soil"])
def test_r27_invalid_root_cli(tmp_path, monkeypatch, text, explicit, route):
    monkeypatch.chdir(tmp_path)
    src = Path("input.yml")
    src.write_text(text, encoding="utf-8")
    args = ["convert", "-i", str(src), "-o", "out/new.yml"]
    if route == "migrate":
        args = ["schema", "migrate", str(src), "-o", "out"]
    elif route == "json":
        args.append("--json")
    elif route == "soil":
        Path("forcing.txt").write_bytes(b"untouched")
        args.extend([
            "--forcing", "forcing.txt", "--forcing-output", "out/new.txt",
            "--manifest", "out/manifest.json",
        ])
    if explicit:
        args.extend(["--from", "2026.6.dev28"])
    before = set(tmp_path.iterdir())
    result = CliRunner().invoke(cli, args)
    assert result.exit_code == 1, result.output
    message = str(json.loads(result.stdout)["errors"]) if route == "json" else result.output
    assert "mapping" in message
    assert set(tmp_path.iterdir()) == before
    assert src.read_bytes() == text.encode()


def test_r27_file_override(tmp_path):
    src = tmp_path / "input.yml"
    src.write_text("name: original\n", encoding="utf-8")
    dest = tmp_path / "new.yml"
    assert check_migration_needed(str(src), from_version="2026.6.dev27")
    migrate_config_file(str(src), str(dest), from_version="2026.6.dev27")
    assert read_yaml_file(dest)[1] == CURRENT_SCHEMA_VERSION


@pytest.mark.parametrize("insensitive", [True, False])
@pytest.mark.parametrize("dry", [False, True])
def test_r27_case_destinations(tmp_path, monkeypatch, insensitive, dry):
    monkeypatch.setattr(
        yaml_upgrade, "_dir_is_case_insensitive", lambda _: insensitive, raising=False
    )
    paths = [tmp_path / "a/Site.yml", tmp_path / "b/site.yml"]
    for path in paths:
        path.parent.mkdir()
        path.write_bytes(_R24_INPUT)
    out = tmp_path / "new_out"
    options = ["--dry-run"] if dry else []
    result = CliRunner().invoke(cli, [
        "schema", "migrate", *options, "-o", str(out), *map(str, paths),
    ])
    if insensitive:
        assert result.exit_code == 1, result.output
        assert "same migration output" in result.output.lower()
    else:
        assert result.exit_code == 0, result.output
    if dry or insensitive:
        assert not out.exists()
    else:
        assert {path.name for path in out.iterdir()} == {"Site.yml", "site.yml"}
    assert all(path.read_bytes() == _R24_INPUT for path in paths)


def test_r27_late_duplicate_precedes_first_write(tmp_path):
    paths = [tmp_path / "first.yml", tmp_path / "a/site.yml", tmp_path / "b/site.yml"]
    for path in paths:
        path.parent.mkdir(exist_ok=True)
        path.write_bytes(_R24_INPUT)
    out = tmp_path / "new_out"
    result = CliRunner().invoke(cli, [
        "schema", "migrate", "-o", str(out), *map(str, paths),
    ])
    assert result.exit_code == 1, result.output
    assert "same migration output" in result.output.lower()
    assert not out.exists()


def test_r27_read_only_probe(tmp_path):
    directory = tmp_path / "Probe"
    directory.mkdir()
    before = set(tmp_path.iterdir())
    assert yaml_upgrade._dir_is_case_insensitive(directory)
    assert set(tmp_path.iterdir()) == before
    assert not list(directory.iterdir())


@pytest.mark.parametrize("insensitive", [True, False])
def test_r28_mount_uses_child_case_rules(tmp_path, monkeypatch, insensitive):
    directory = tmp_path / "USB"
    directory.mkdir()
    marker = directory / "Marker.txt"
    marker.touch()
    stat = os.stat
    probes = []

    def mount_stat(path, *args, **kwargs):
        # Simulate opposite lookup rules on either side of the mount.
        if str(path) == str(tmp_path / "usb"):
            probes.append("parent")
            if insensitive:
                raise FileNotFoundError(path)
            path = directory
        elif str(path) == str(directory / "mARKER.TXT"):
            probes.append("child")
            if not insensitive:
                raise FileNotFoundError(path)
            path = marker
        return stat(path, *args, **kwargs)

    monkeypatch.setattr(os, "stat", mount_stat)
    assert yaml_upgrade._dir_is_case_insensitive(directory) is insensitive
    assert "child" in probes
    assert "parent" not in probes


@pytest.mark.parametrize("state", ["missing", "empty", "numeric", "marker"])
@pytest.mark.parametrize("dry", [False, True])
def test_r28_case_batch_preflight(tmp_path, state, dry):
    paths = [tmp_path / "a/Site.yml", tmp_path / "b/site.yml"]
    for path in paths:
        path.parent.mkdir()
        path.write_bytes(_R24_INPUT.replace(b"original", path.parent.name.encode()))
    out = tmp_path / "USB"
    if state != "missing":
        out.mkdir()
    if state in {"numeric", "marker"}:
        (out / ("123" if state == "numeric" else "keep.txt")).touch()
    sensitive = state == "marker" and not (out / "KEEP.TXT").exists()
    before = {p: p.read_bytes() for p in tmp_path.rglob("*") if p.is_file()}
    options = ["--dry-run"] if dry else []
    result = CliRunner().invoke(cli, [
        "schema", "migrate", *options, "-o", str(out), *map(str, paths),
    ])
    if sensitive:
        assert result.exit_code == 0, result.output
    else:
        assert result.exit_code == 1, result.output
        assert "same migration output" in result.output.lower()
    if dry or not sensitive:
        assert out.exists() == (state != "missing")
        assert {p: p.read_bytes() for p in tmp_path.rglob("*") if p.is_file()} == before
    else:
        for path in paths:
            assert read_yaml_file(out / path.name)[0]["name"] == path.parent.name


@pytest.mark.os_compat
@pytest.mark.parametrize("dry", [False, True])
@pytest.mark.parametrize(
    ("first", "established"),
    [("caf\u00e9.yml", False), ("caf\u00e9.yml", True), ("Caf\u00e9.yml", False)],
)
def test_r29_unicode_batch_destinations(tmp_path, first, established, dry):
    paths = [tmp_path / "a" / first, tmp_path / "b" / "cafe\u0301.yml"]
    for path in paths:
        path.parent.mkdir()
        path.write_bytes(_R24_INPUT.replace(b"original", path.parent.name.encode()))
    out = tmp_path / "out"
    out.mkdir()
    if established:
        (out / "keep.txt").write_bytes(b"preserve")
    before = {p: p.read_bytes() for p in tmp_path.rglob("*") if p.is_file()}
    options = ["--dry-run"] if dry else []
    result = CliRunner().invoke(cli, [
        "schema", "migrate", *options, "-o", str(out), *map(str, paths),
    ])
    assert result.exit_code == 1, result.output
    assert "same migration output" in result.output.lower()
    assert {p: p.read_bytes() for p in tmp_path.rglob("*") if p.is_file()} == before


@pytest.mark.os_compat
@pytest.mark.parametrize("route", ["upgrade", "convert"])
def test_r29_unicode_input_alias(tmp_path, route):
    src = tmp_path / "caf\u00e9.yml"
    dest = tmp_path / "cafe\u0301.yml"
    src.write_bytes(_R24_INPUT)
    reason = "Refusing to overwrite input file"
    if route == "upgrade":
        with pytest.raises(YamlUpgradeError, match=reason):
            upgrade_yaml(src, dest)
    else:
        result = CliRunner().invoke(cli, ["convert", "-i", str(src), "-o", str(dest)])
        assert result.exit_code == 1, result.output
        assert reason in result.output
    assert src.read_bytes() == _R24_INPUT
    assert len(list(tmp_path.iterdir())) == 1


def test_r27_existing_case_variant(tmp_path, monkeypatch):
    old = tmp_path / "Site.yml"
    old.touch()
    monkeypatch.setattr(
        yaml_upgrade, "_dir_is_case_insensitive", lambda _: True, raising=False
    )
    assert yaml_upgrade._same_file(old, tmp_path / "site.yml")
    assert yaml_upgrade._same_file(tmp_path / "OUT/a.yml", tmp_path / "out/A.yml")


@dataclass
class _MutableLeaf:
    data: bytearray = field(default_factory=lambda: bytearray(b"a"))


class _IdentityLeaf:
    def __init__(self):
        self.data = bytearray(b"a")


@pytest.mark.parametrize("route", ["migrate", "document", "current", "dict", "unlabelled"])
def test_r27_detach_mutable_values(route):
    buf = bytearray(b"a")
    objects = np.empty(1, dtype=object)
    objects[0] = bytearray(b"a")
    values = {
        "buf": buf, "view": memoryview(buf), "queue": deque([bytearray(b"a")], maxlen=2),
        "leaf": _MutableLeaf(), "slice": slice(bytearray(b"a"), None),
        "tags": {"alpha"}, "array": np.array([97]), "objects": objects,
    }

    def mutate(cfg):
        items = cfg["_metadata"]
        items["buf"][0] = 98
        items["queue"][0][0] = 98
        items["leaf"].data[0] = 98
        items["slice"].start[0] = 98
        items["tags"].add("mutated")
        items["array"][0] = 98
        items["objects"][0][0] = 98
        return cfg

    if route in {"migrate", "document"}:
        migrator = SchemaMigrator()
        migrator.migration_handlers["1.0", "1.1"] = mutate
        data = {"schema_version": "1.0", "_metadata": values}
        if route == "migrate":
            with pytest.warns(UserWarning, match="older"):
                result = migrator.migrate(data, "1.0", "1.1")
        else:
            result = yaml_upgrade.migrate_document(data, "1.0", "1.1", _migrator=migrator)
    else:
        data = to_current_schema(release_document("2026.6.5")).document
        data["_metadata"] = values
        if route == "unlabelled":
            data.pop("schema_version")
        if route == "dict":
            result = SUEWSConfig.from_dict(data)._yaml_raw
        else:
            result = to_current_schema(data).document
        mutate(result)
    assert values["buf"] == values["queue"][0] == values["leaf"].data == b"a"
    assert values["slice"].start == b"a"
    assert values["tags"] == {"alpha"}
    assert values["array"][0] == 97
    assert values["objects"][0] == b"a"
    buf[0] = 99
    detached = result["_metadata"]
    assert detached["view"] == [97]
    assert detached["buf"] == b"b"
    assert detached["queue"] == [b"b"]

    # An ordinary object is copied like any other value; identity-based keys are refused.
    opaque = _IdentityLeaf()
    if route in {"migrate", "document"}:
        migrator.migration_handlers["1.0", "1.1"] = lambda cfg: cfg
        rejected = {"schema_version": "1.0", "_metadata": {"opaque": opaque}}

        def convert(doc):
            if route == "migrate":
                return migrator.migrate(doc, "1.0", "1.1")
            return yaml_upgrade.migrate_document(doc, "1.0", "1.1", _migrator=migrator)

        copied = convert(rejected)["_metadata"]["opaque"]
        assert type(copied) is _IdentityLeaf
        assert copied is not opaque and copied.data is not opaque.data
    else:
        rejected = to_current_schema(release_document("2026.6.5")).document
        if route == "unlabelled":
            rejected.pop("schema_version")
        convert = SUEWSConfig.from_dict if route == "dict" else to_current_schema
    rejected["_metadata"] = {"tags": frozenset({opaque})}
    with pytest.raises(_yaml_io.GraphError, match="Unsupported identity-based|Cannot safely detach"):
        convert(rejected)


@pytest.mark.parametrize("kind", ["queue", "array"])
def test_r27_recursive_values(kind):
    node = deque([None]) if kind == "queue" else np.empty(1, dtype=object)
    node[0] = node
    with pytest.raises(YamlUpgradeError, match="recursive alias"):
        to_current_schema({"_metadata": node})


def test_r27_structured_array():
    records = np.empty(1, dtype=[("value", object), ("count", int)])
    records["value"][0] = bytearray(b"a")
    records["count"][0] = 2
    result = frozen_schema.plain_mapping_data(records, detach=True)
    records["value"][0][0] = 98
    assert result["value"][0] == b"a"
    assert result["count"][0] == 2
    records["value"][0] = records
    with pytest.raises(ValueError, match="recursive alias"):
        frozen_schema.plain_mapping_data(records, detach=True)


def test_r27_detach_leaf():
    value = bytearray(b"a")
    result = frozen_schema.plain_mapping_data(value, detach=True)
    value[0] = 98
    assert result == b"a"


@pytest.mark.parametrize("error", [RecursionError, TypeError, CopyError])
def test_r27_copy_error(error):
    class BadCopy:
        def __deepcopy__(self, memo):
            raise error("unavailable")

    with pytest.raises(ValueError, match="Cannot detach configuration value of type BadCopy"):
        frozen_schema.plain_mapping_data({"key": BadCopy()}, detach=True)


@pytest.mark.parametrize("merge", ["*model", "[*model, {}]", "&other {<<: *model}"])
@pytest.mark.parametrize("route", ["convert", "migrate"])
def test_r25_merge_commands(tmp_path, merge, route):
    src, dest = tmp_path / "old.yml", tmp_path / "new.yml"
    src.write_text(
        f"schema_version: '2026.6.dev27'\nmodel: &model\n  <<: {merge}\n  control: {{}}\n",
        encoding="utf-8",
    )
    args = ["convert", "-i", str(src), "-o", str(dest)]
    if route == "migrate":
        args = ["schema", "migrate", str(src)]
        dest = src.with_suffix(".migrated.yml")
    result = CliRunner().invoke(cli, args)
    if merge.startswith("&"):
        assert result.exit_code == 1, result.output
        assert "recursive alias" in " ".join(result.output.replace("|", " ").split())
        assert not dest.exists()
    else:
        assert result.exit_code == 0, result.output
        assert yaml.safe_load(dest.read_bytes())["model"]["control"] == {}


def test_r25_merge_sequence_preserves_other_sources():
    text = "m: &m {<<: [*m, {a: 1, b: 2}, {a: 3}], b: 4}"
    for load in (_yaml_io.load_user_yaml,):
        assert load(text) == {"m": {"a": 1, "b": 4}}


@pytest.mark.parametrize("value", ["[*a]", "{x: *a}", "{<<: &b {<<: *a}}"])
def test_r25_reject_recursive_alias(value):
    for load in (_yaml_io.load_user_yaml, yaml_upgrade.load_yaml_bounded):
        with pytest.raises(_yaml_io.GraphError, match="recursive alias"):
            load(f"a: &a {value}")


def _alias_of(src, kind):
    dest = src.with_name("output.yml")
    if kind == "same":
        return src
    if kind == "symlink":
        dest.symlink_to(src)
    else:
        dest.hardlink_to(src)
    return dest


@pytest.mark.parametrize("alias", ["same", "symlink", "hardlink"])
@pytest.mark.parametrize("route", ["upgrade", "file", "text", "json", "format"])
@pytest.mark.parametrize("unlabelled", [True, False])
def test_r25_preserve_input(tmp_path, alias, route, unlabelled):
    src = tmp_path / "old.yml"
    data = release_document("2026.4.3")
    if not unlabelled:
        data["schema_version"] = "2025.12"
    original = b"# preserve this comment\n" + safe_dump_yaml(data).encode()
    src.write_bytes(original)
    dest = _alias_of(src, alias)
    reason = "Refusing to overwrite input file"
    if route in {"upgrade", "file"}:
        convert = upgrade_yaml if route == "upgrade" else migrate_config_file
        with pytest.raises(YamlUpgradeError, match=reason):
            convert(str(src), str(dest))
    else:
        flags = {"text": [], "json": ["--json"], "format": ["--format", "json"]}
        result = CliRunner().invoke(cli, [
            "convert", "-i", str(src), "-o", str(dest), *flags[route],
        ])
        assert result.exit_code == 1, result.output
        message = result.output if route == "text" else str(json.loads(result.stdout)["errors"])
        assert reason in message
    assert src.read_bytes() == dest.read_bytes() == original


@pytest.mark.parametrize("name", ["RunControl.nml", "state.csv"])
def test_r25_table_or_snapshot_input(tmp_path, name):
    src = tmp_path / name
    src.write_bytes(b"original")
    dest = _alias_of(src, "hardlink")
    with pytest.raises(YamlUpgradeError, match="Refusing to overwrite input file"):
        convert_to_yaml(str(src), str(dest))
    assert src.read_bytes() == b"original"


@pytest.mark.parametrize("output", [0, 1, 2])
@pytest.mark.parametrize("source", [0, 1])
def test_r25_soil_hardlink(tmp_path, source, output):
    inputs = [tmp_path / "old.yml", tmp_path / "forcing.txt"]
    outputs = [tmp_path / name for name in ("new.yml", "new.txt", "manifest.json")]
    for path in inputs:
        path.write_bytes(path.name.encode())
    outputs[output].hardlink_to(inputs[source])
    with pytest.raises(YamlUpgradeError, match="new, distinct paths"):
        convert_soil_observation_files(*inputs, *outputs)
    assert all(path.read_bytes() == path.name.encode() for path in inputs)


def test_r25_migrate_file_default_keeps_original(tmp_path):
    src = tmp_path / "old.yaml"
    src.write_bytes(_R24_INPUT)
    migrate_config_file(str(src))
    assert src.read_bytes() == _R24_INPUT
    migrated = yaml.safe_load(src.with_suffix(".migrated.yml").read_bytes())
    assert migrated["schema_version"] == CURRENT_SCHEMA_VERSION


def test_r25_explicit_legacy_source():
    data = release_document("2025.11.20")
    data.pop("schema_version", None)
    data.update(version="2024.1", config_version="v1.0")
    original = deepcopy(data)
    result = yaml_upgrade.migrate_document(data, "0.0", "0.1", _migrator=SchemaMigrator())
    assert result["schema_version"] == "0.1"
    assert "version" not in result and "config_version" not in result
    assert resolve_document_schema(result) == "2025.11"
    assert data == original


@pytest.mark.parametrize("directory", [".", "Input", "tables"])
def test_r25_protect_table_input_directory(tmp_path, directory):
    src = tmp_path / "RunControl.nml"
    src.write_text("&RunControl\n FileInputPath = './tables/'\n/\n", encoding="utf-8")
    tables = tmp_path / directory
    tables.mkdir(exist_ok=True)
    source = tables / "SUEWS_SiteSelect.txt"
    source.write_bytes(b"preserve table")
    dest = tmp_path / "out.yml"
    dest.hardlink_to(source)
    with pytest.raises(YamlUpgradeError, match="Refusing to overwrite input file"):
        convert_to_yaml(str(src), str(dest))
    assert source.read_bytes() == b"preserve table"


@pytest.fixture
def table_run(tmp_path):
    run = shutil.copytree(FIXTURES.parent / "legacy_format" / "2025a", tmp_path / "run")
    (run / "Input").rename(run / "tables")
    control = run / "RunControl.nml"
    text = control.read_text(encoding="utf-8").replace("./Input/", "./tables/")
    control.write_text(text, encoding="utf-8")
    source = run / "tables" / "SUEWS_SiteSelect.txt"
    dest = run / "out.yml"
    dest.hardlink_to(source)
    return control, source, dest


@pytest.mark.os_compat
@pytest.mark.parametrize("literal", [True, False])
def test_r29_padded_fileinputpath_hardlink(table_run, literal):
    control, source, dest = table_run
    if literal:
        source = source.parent.rename(control.parent / " tables") / source.name
    text = control.read_text(encoding="utf-8").replace("./tables/", " tables/")
    control.write_text(text, encoding="utf-8")
    original = source.read_bytes()
    with pytest.raises(YamlUpgradeError, match="Refusing to overwrite input file"):
        convert_to_yaml(str(control), str(dest))
    assert source.read_bytes() == dest.read_bytes() == original


@pytest.mark.parametrize("route", ["library", "text", "json"])
@pytest.mark.parametrize("name", ["RunControl.nml", "runcontrol.nml", "other.nml"])
def test_r26_reject_conflicting_control_before_conversion(table_run, name, route):
    control, source, dest = table_run
    alternate = control.with_name("other.nml" if name == "other.nml" else "runcontrol.nml")
    if alternate.exists():
        pytest.skip("Distinct RunControl case variants require a case-sensitive filesystem")
    alternate.write_text("&RunControl\n FileInputPath = './other/'\n/\n", encoding="utf-8")
    src = control.with_name(name)
    original = source.read_bytes()
    reason = "canonical RunControl.nml" if name == "other.nml" else "Conflicting RunControl.nml"
    if route == "library":
        with pytest.raises(YamlUpgradeError, match=reason):
            convert_to_yaml(str(src), str(dest))
    else:
        flags = ["--json"] if route == "json" else []
        result = CliRunner().invoke(cli, ["convert", "-i", str(src), "-o", str(dest), *flags])
        assert result.exit_code == 1 and "Traceback" not in result.output, result.output
        message = str(json.loads(result.stdout)["errors"]) if flags else result.output
        assert reason in message
    assert source.read_bytes() == dest.read_bytes() == original


def test_r26_single_lowercase_control(table_run):
    control, source, dest = table_run
    lower = control.rename(control.with_name("tmp.nml")).rename(control.with_name("runcontrol.nml"))
    original = source.read_bytes()
    with pytest.raises(YamlUpgradeError, match="Refusing to overwrite input file"):
        convert_to_yaml(str(lower), str(dest))
    separate = dest.with_name("separate.yml")
    convert_to_yaml(str(lower), str(separate))
    assert yaml.safe_load(separate.read_bytes())["sites"]
    assert source.read_bytes() == dest.read_bytes() == original


@pytest.mark.parametrize("release", ["2024a", "2025a"])
def test_r26_cli_detects_single_lowercase_control(tmp_path, release):
    run = shutil.copytree(FIXTURES.parent / "legacy_format" / release, tmp_path / "run")
    control = (run / "RunControl.nml").rename(run / "tmp.nml").rename(run / "runcontrol.nml")
    source = run / "Input" / "SUEWS_SiteSelect.txt"
    original = source.read_bytes()
    alias = run / "alias.yml"
    alias.hardlink_to(source)
    args = ["convert", "--json", "-i", str(control), "-o"]
    result = CliRunner().invoke(cli, [*args, str(alias)])
    assert result.exit_code == 1, result.output
    assert "Refusing to overwrite input file" in str(json.loads(result.stdout)["errors"])
    dest = run / "new.yml"
    result = CliRunner().invoke(cli, [*args, str(dest)])
    assert result.exit_code == 0, result.output
    assert json.loads(result.stdout)["data"]["from_version"] == release
    assert yaml.safe_load(dest.read_bytes())["sites"]
    assert source.read_bytes() == alias.read_bytes() == original


def test_r26_invalid_fileinputpath_cannot_hide_table(table_run):
    control, source, dest = table_run
    original = source.read_bytes()
    control.write_text("&RunControl\n FileInputPath = 42\n/\n", encoding="utf-8")
    with pytest.raises(YamlUpgradeError, match="FileInputPath"):
        convert_to_yaml(str(control), str(dest))
    assert source.read_bytes() == dest.read_bytes() == original


@pytest.mark.parametrize("route", ["migrator", "document", "file", "cli"])
@pytest.mark.parametrize("extra", [{}, {"name": "test"}])
def test_r26_refuse_ambiguous_legacy_target(tmp_path, route, extra):
    data = {"version": "2024.1", "config_version": "v1.0", **extra}
    original = deepcopy(data)
    src = tmp_path / "legacy.yml"
    dest = src.with_suffix(".migrated.yml")
    raw = safe_dump_yaml(data).encode()
    src.write_bytes(raw)
    reason = "Cannot verify historical target 0.1"
    if route == "cli":
        result = CliRunner().invoke(cli, ["schema", "migrate", "--target-version", "0.1", str(src)])
        assert result.exit_code == 1, result.output
        assert reason in " ".join(result.output.split())
    else:
        with pytest.raises(YamlUpgradeError, match=reason + ".*several releases fit"):
            if route == "migrator":
                SchemaMigrator().migrate(data, to_version="0.1")
            elif route == "document":
                yaml_upgrade.migrate_document(data, "0.0", "0.1")
            else:
                migrate_config_file(str(src), to_version="0.1")
    assert data == original and src.read_bytes() == raw
    assert not dest.exists()


def test_r26_unambiguous_legacy_round_trip():
    data = release_document("2025.11.20")
    data.pop("schema_version", None)
    data.update(version="2024.1", config_version="v1.0")
    original = deepcopy(data)
    migrator = SchemaMigrator()
    assert migrator.auto_detect_version(data) == "0.0"
    result = migrator.migrate(data, to_version="0.1")
    assert data == original
    assert "version" not in result and "config_version" not in result
    assert result["schema_version"] == "0.1"
    assert migrator.auto_detect_version(result) == resolve_document_schema(result) == "2025.11"


@pytest.mark.parametrize("damage", ["empty", "main", "forms", "both"])
def test_r26_incomplete_release_indexes(monkeypatch, damage):
    read = frozen_schema._read
    main = json.loads(read("index.json"))
    forms = json.loads(read("input_forms", "index.json"))
    if damage == "empty":
        main["lineages"]["2026.5"] = {}
    if damage in {"main", "both"}:
        del main["lineages"]["2026.5"]
    if damage in {"forms", "both"}:
        del forms["2026.6.5"]
    replacements = {
        ("index.json",): json.dumps(main).encode(),
        ("input_forms", "index.json"): json.dumps(forms).encode(),
    }
    monkeypatch.setattr(
        frozen_schema, "_read",
        lambda *parts: replacements[parts] if parts in replacements else read(*parts),
    )
    data = {"schema_version": "2026.5", "not_a_field": 1}
    reason = {"empty": "index.json", "both": "2026.6.5"}.get(damage, "input_forms/index.json")
    for resolve in (SchemaMigrator().auto_detect_version, resolve_document_schema, to_current_schema):
        with pytest.raises(YamlUpgradeError, match=reason):
            resolve(data)
    if damage == "empty":
        with pytest.raises(frozen_schema.FrozenSchemaError, match=reason):
            frozen_schema.schema("2026.5")
    if damage != "both":
        for lookup in (
            frozen_schema.release_file_labels,
            lambda: frozen_schema.candidate_releases(None),
            lambda: frozen_schema.matching_writer_labels(data, "2026.5"),
            lambda: frozen_schema.input_schema("2025.10.15"),
        ):
            with pytest.raises(frozen_schema.FrozenSchemaError, match=reason):
                lookup()


@pytest.fixture(scope="module")
def june_lineage():
    """Establish the unique release and lineage before changing the input."""
    data = release_document("2026.6.5")
    del data["schema_version"]
    assert matching_releases(data) == ["2026.6.5"]
    return resolve_document_schema(data)


@pytest.mark.parametrize("wrapped", [False, True])
@pytest.mark.parametrize("route", ["infer", "upgrade", "text", "json", "schema"])
def test_r30_short_june_hdd(tmp_path, wrapped, route, june_lineage):
    data = release_document("2026.6.5")
    del data["schema_version"]
    states = data["sites"][0]["initial_states"]
    states["hdd_id"] = {"value": [13.5]} if wrapped else [13.5]
    if route == "infer":
        assert resolve_document_schema(data) == june_lineage == "2026.5"
        assert states["hdd_id"] == ({"value": [13.5]} if wrapped else [13.5])
        return

    src, dest = tmp_path / "june.yml", tmp_path / "current.yml"
    src.write_text(safe_dump_yaml(data), encoding="utf-8")
    if route == "upgrade":
        with pytest.raises(YamlUpgradeError, match=r"sites\[0\].*hdd_id.*12"):
            upgrade_yaml(src, dest)
    else:
        args = ["schema", "migrate"] if route == "schema" else ["convert", "-i"]
        args.extend([str(src), "-o", str(dest)])
        if route == "json":
            args.append("--json")
        result = CliRunner().invoke(cli, args)
        assert result.exit_code == 1, result.output
        message = str(json.loads(result.stdout)["errors"]) if route == "json" else result.output
        assert "sites[0]" in message and "hdd_id" in message and "12" in message, message
    assert not dest.exists()


@pytest.mark.parametrize("wrapper", ["bare", None, {"desc": "test"}])
def test_r30_complete_june_hdd(tmp_path, wrapper):
    data = release_document("2026.6.5")
    values = [13.5] + [0.0] * 11
    data["sites"][0]["initial_states"]["hdd_id"] = values if wrapper == "bare" else {"value": values, "ref": wrapper}
    assert SUEWSConfig.from_dict(deepcopy(data)).sites[0].initial_states.hdd_id.to_list() == values
    del data["schema_version"]
    src, dest = tmp_path / "june.yml", tmp_path / "current.yml"
    src.write_text(safe_dump_yaml(data), encoding="utf-8")
    upgrade_yaml(src, dest)
    assert SUEWSConfig.from_yaml(dest).sites[0].initial_states.hdd_id.to_list() == values


@pytest.mark.parametrize("size", [0, 11])
def test_r30_partial_hdd(size):
    cfg = {"schema_version": CURRENT_SCHEMA_VERSION, "sites": [{}, {"name": "West"}]}
    migrator = SchemaMigrator()
    assert migrator.migrate(cfg) == cfg
    cfg["sites"][1]["initial_states"] = {"hdd_id": [0] * size}
    with pytest.raises(YamlUpgradeError, match=r"sites\[1\].*West.*hdd_id.*12"):
        migrator.migrate(cfg)


@pytest.mark.parametrize("json_mode", [False, True])
def test_r30_setpoint_advisory(tmp_path, json_mode):
    data = release_document("2026.1.28")
    arch = data["sites"][0]["properties"]["building_archetype"]
    arch["HeatingSetpointTemperature"]["working_day"]["1"] = True
    src, dest = tmp_path / "january.yml", tmp_path / "current.yml"
    src.write_text(safe_dump_yaml(data), encoding="utf-8")
    args = ["convert", "-i", str(src), "-o", str(dest)]
    result = CliRunner().invoke(cli, args + (["--json"] if json_mode else []))
    assert result.exit_code == 0, result.output
    warning = "cannot seed a finite setpoint"
    if json_mode:
        messages = json.loads(result.stdout)["warnings"]
        assert sum(warning in message for message in messages) == 1
        assert not any("Applying handler" in m or "Wrote upgraded" in m for m in messages)
    else:
        assert warning in result.stderr
    building = SUEWSConfig.from_yaml(dest).sites[0].properties.building_archetype
    assert building.setpoint_temperature_heating_air.value == pytest.approx(18.0)
    profile = building.profile_setpoint_temperature_heating_air
    assert profile.working_day["1"] == pytest.approx(1.0)


def test_r30_registered_handler_detaches_view():
    buf = bytearray(b"abc")
    data = {"schema_version": "2026.6.dev27", "_metadata": {"view": memoryview(buf)}}
    migrated = SchemaMigrator().migrate(data)
    assert migrated["schema_version"] == CURRENT_SCHEMA_VERSION
    view = migrated["_metadata"]["view"]
    assert view == [97, 98, 99]
    buf[0] = 0
    assert view == [97, 98, 99]
    view.clear()
    migrated["_metadata"].clear()
    assert data["schema_version"] == "2026.6.dev27"
    assert data["_metadata"]["view"].tobytes() == b"\x00bc"


def test_r30_june_boolean_schedule_keeps_destination(tmp_path, june_lineage):
    data = release_document("2026.6.5")
    del data["schema_version"]
    arch = data["sites"][0]["properties"]["building_archetype"]
    arch["profile_setpoint_temperature_cooling_air"]["holiday"]["1"] = True
    assert resolve_document_schema(data) == june_lineage
    src, dest = tmp_path / "june.yml", tmp_path / "existing.yml"
    src.write_text(safe_dump_yaml(data), encoding="utf-8")
    dest.write_bytes(b"previous result")
    with pytest.raises(ValueError, match="profile_setpoint_temperature_cooling_air"):
        migrate_config_file(src, dest)
    assert dest.read_bytes() == b"previous result"


def test_r30_nested_buffers():
    source = bytearray(b"abc")
    nested = {"values": ([memoryview(source), b"xyz"],)}
    result = frozen_schema.plain_mapping_data(nested, detach=True)
    source[0] = 0
    assert result["values"][0].pop().decode() == "xyz"
    assert result["values"][0][0].tobytes() == b"abc"
    assert len(nested["values"][0]) == 2


def test_r31_invalid_hdd_ref_rejected_by_release_inference():
    data = release_document("2026.6.5")
    data["sites"][0]["initial_states"]["hdd_id"] = {
        "value": [13.5, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0],
        "ref": 42,
    }
    with pytest.raises(YamlUpgradeError, match="no release fits"):
        SchemaMigrator().auto_detect_version(data)


def test_r31_explicit_null_sites_raises_validation_error():
    with pytest.raises(ValidationError) as exc_info:
        SUEWSConfig.model_validate({"schema_version": "2026.6.dev8", "sites": None})
    assert any(
        err["loc"] == ("sites",) and err["type"] == "list_type"
        for err in exc_info.value.errors()
    )


def test_r32_implicit_migrate_output_preserves_existing_file(tmp_path):
    src = tmp_path / "old.yaml"
    src.write_bytes(_R24_INPUT)
    existing = src.with_suffix(".migrated.yml")
    existing.write_bytes(b"keep-me")
    with pytest.raises(FileExistsError):
        migrate_config_file(str(src))
    assert existing.read_bytes() == b"keep-me"


def test_r32_schema_migrate_json_unknown_target_envelope(tmp_path):
    src = tmp_path / "old.yaml"
    src.write_bytes(_R24_INPUT)
    result = CliRunner().invoke(cli, ["schema", "migrate", str(src), "--format", "json", "--target-version", "2099.1"])
    assert result.exit_code == 1
    payload = json.loads(result.stdout)
    assert payload["status"] == "error"
    assert "2099.1" in str(payload["errors"])
