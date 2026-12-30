"""Compatibility tests for the configuration-schema namespace."""

from __future__ import annotations

import importlib
import json
import logging
from pathlib import Path
import subprocess
import sys

from click.testing import CliRunner
from jsonschema import Draft202012Validator
import pytest
import yaml

from supy.cmd.suews_cli import cli
from supy.data_model.configuration import export_schema, generate_json_schema

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-API", "C-PARITY")]

_MODULE_EXPORTS: dict[str, tuple[str, ...]] = {
    "": (
        "CURRENT_SCHEMA_VERSION",
        "SCHEMA_VERSIONS",
        "SchemaMigrator",
        "create_schema_bundle",
        "export_schema",
        "generate_json_schema",
        "get_schema_compatibility_message",
        "increment_schema_version",
        "is_schema_compatible",
        "migrate_config_file",
        "save_schema",
        "update_yaml_schema_version",
        "validate_config_against_schema",
        "validate_schema_version",
    ),
    ".version": (
        "CURRENT_SCHEMA_VERSION",
        "SCHEMA_VERSIONS",
        "get_schema_compatibility_message",
        "is_schema_compatible",
        "validate_schema_version",
    ),
    ".migration": (
        "SchemaMigrator",
        "check_migration_needed",
        "migrate_config_file",
    ),
    ".updater": (
        "find_yaml_configs",
        "increment_schema_version",
        "main",
        "update_yaml_schema_version",
    ),
    ".publisher": (
        "create_schema_bundle",
        "generate_json_schema",
        "main",
        "save_schema",
        "validate_config_against_schema",
    ),
    ".exporter": ("BASE_URL", "export_schema", "main"),
    ".registry": ("SchemaRegistry",),
}


@pytest.mark.parametrize(
    ("module_suffix", "export_names"),
    _MODULE_EXPORTS.items(),
)
def test_legacy_exports_delegate_to_canonical_namespace(
    module_suffix: str,
    export_names: tuple[str, ...],
) -> None:
    """Legacy imports expose the canonical implementation objects."""
    canonical = importlib.import_module(f"supy.data_model.configuration{module_suffix}")
    legacy = importlib.import_module(f"supy.data_model.schema{module_suffix}")

    for export_name in export_names:
        canonical_value = getattr(canonical, export_name)
        legacy_value = getattr(legacy, export_name)
        if isinstance(canonical_value, str):
            assert legacy_value == canonical_value
        else:
            assert legacy_value is canonical_value


def test_package_star_exports_remain_unchanged() -> None:
    """The compatibility package preserves the established star-import API."""
    canonical = importlib.import_module("supy.data_model.configuration")
    legacy = importlib.import_module("supy.data_model.schema")

    assert legacy.__all__ == canonical.__all__


@pytest.mark.e2e
@pytest.mark.os_compat
@pytest.mark.parametrize("module_name", ["exporter", "publisher", "updater"])
def test_legacy_executable_modules_forward_help(
    module_name: str,
    tmp_path: Path,
) -> None:
    """Legacy ``python -m`` entry points still invoke the canonical CLI."""
    result = subprocess.run(
        [
            sys.executable,
            "-m",
            f"supy.data_model.schema.{module_name}",
            "--help",
        ],
        check=False,
        cwd=tmp_path,
        capture_output=True,
        text=True,
        timeout=30,
    )

    assert result.returncode == 0, result.stderr
    assert "usage:" in result.stdout.lower()


@pytest.mark.e2e
@pytest.mark.os_compat
def test_legacy_updater_preserves_unsuccessful_exit_code(tmp_path: Path) -> None:
    """The updater wrapper forwards the canonical command's return value."""
    result = subprocess.run(
        [
            sys.executable,
            "-m",
            "supy.data_model.schema.updater",
            "--directory",
            str(tmp_path),
            "--current",
        ],
        check=False,
        cwd=tmp_path,
        capture_output=True,
        text=True,
        timeout=30,
    )

    assert result.returncode == 1, result.stderr
    assert "No files to update" in result.stdout


@pytest.mark.parametrize(
    ("pr_number", "url_prefix", "title_suffix"),
    [(None, "", ""), (1, "/preview/pr-1", " (PR #1 Preview)")],
    ids=["normal", "preview"],
)
def test_export_schema_named_physics_options(
    tmp_path: Path,
    sample_yaml_path: Path,
    pr_number: int | None,
    url_prefix: str,
    title_suffix: str,
) -> None:
    """Both exported files accept the sample's physics options and reject codes."""
    from supy.data_model.configuration import CURRENT_SCHEMA_VERSION, export_schema

    sample = yaml.safe_load(sample_yaml_path.read_text(encoding="utf-8"))
    export_schema(
        output_dir=tmp_path, is_preview=pr_number is not None, pr_number=pr_number
    )

    filename = f"{CURRENT_SCHEMA_VERSION}.json"
    versioned = (tmp_path / filename).read_bytes()
    assert (tmp_path / "latest.json").read_bytes() == versioned
    schema = json.loads(versioned)
    assert schema["$id"] == (
        f"https://suews.io{url_prefix}/schemas/suews-config/{filename}"
    )
    assert schema["title"] == (
        f"SUEWS Configuration Schema v{CURRENT_SCHEMA_VERSION}{title_suffix}"
    )
    physics = schema["$defs"]["ModelPhysics"]["properties"]
    assert physics["evapmethod"]["internal_only"] is True

    validator = Draft202012Validator(schema)
    physics_errors = [
        error
        for error in validator.iter_errors(sample)
        if list(error.path)[:2] == ["model", "physics"]
    ]
    assert not physics_errors

    sample["model"]["physics"]["stability"] = {"value": 3}
    assert any(
        list(error.path) == ["model", "physics", "stability"]
        for error in validator.iter_errors(sample)
    )


@pytest.mark.parametrize("pr_number", [None, 1], ids=["normal", "preview"])
def test_export_schema_hdd_id(
    tmp_path: Path, sample_yaml_path: Path, pr_number: int | None
) -> None:
    """Accept the sample and its converted copy, including the twelve HDD values."""
    converted = tmp_path / "converted.yml"
    result = CliRunner().invoke(
        cli, ["convert", "-i", str(sample_yaml_path), "-o", str(converted)]
    )
    assert result.exit_code == 0, result.output
    export_schema(
        output_dir=tmp_path, is_preview=pr_number is not None, pr_number=pr_number
    )
    schema = json.loads((tmp_path / "latest.json").read_bytes())
    Draft202012Validator.check_schema(schema)
    validator = Draft202012Validator(schema)
    sample = yaml.safe_load(sample_yaml_path.read_text(encoding="utf-8"))
    output = yaml.safe_load(converted.read_text(encoding="utf-8"))
    values = sample["sites"][0]["initial_states"]["hdd_id"]
    assert isinstance(values, list) and len(values) == 12
    assert output["sites"][0]["initial_states"]["hdd_id"] == values
    validator.validate(sample)
    validator.validate(output)
    _check_hdd_id_forms(validator, sample)


def test_generated_schema_hdd_id_forms(sample_yaml_path: Path) -> None:
    """The internal schema accepts the same HDD inputs as the versioned files."""
    validator = Draft202012Validator(generate_json_schema(include_internal=True))
    sample = yaml.safe_load(sample_yaml_path.read_text(encoding="utf-8"))
    validator.validate(sample)
    _check_hdd_id_forms(validator, sample)


def _check_hdd_id_forms(validator: Draft202012Validator, sample: dict) -> None:
    """Check the first twelve positions and retain the named fields' constraints."""
    states = sample["sites"][0]["initial_states"]
    values = list(range(12))
    names = validator.schema["$defs"]["HDD_ID"]["properties"]
    named = dict(zip(names, values, strict=True))
    for valid in (
        values,
        list(range(14)),
        [*values, "ignored"],
        named,
        {"hdd_accum": 1},
    ):
        states["hdd_id"] = valid
        validator.validate(sample)

    for invalid in ([], values[:-1], [*values[:-1], "abc"], {"hdd_accum": "abc"}):
        states["hdd_id"] = invalid
        assert [list(e.path) for e in validator.iter_errors(sample)] == [
            ["sites", 0, "initial_states", "hdd_id"]
        ]


def test_hdd_id_schema_visibility_and_version() -> None:
    """Only internal schemas from dev34 onwards describe the list form."""
    public = generate_json_schema()
    assert "hdd_id" not in public["$defs"]["InitialStates"]["properties"]
    previous = generate_json_schema("2026.6.dev33", include_internal=True)
    original = previous["$defs"]["InitialStates"]["properties"]["hdd_id"]
    assert original["$ref"] == "#/$defs/HDD_ID"

    current = generate_json_schema("2026.6.dev34", include_internal=True)
    field = current["$defs"]["InitialStates"]["properties"]["hdd_id"].copy()
    named, positional = field.pop("anyOf")
    assert named == {"$ref": original["$ref"]}
    assert field | named == original
    properties = current["$defs"]["HDD_ID"]["properties"]
    assert positional["prefixItems"] == list(properties.values())


def test_export_schema_without_template_logs_no_warning(
    tmp_path: Path,
    caplog: pytest.LogCaptureFixture,
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """Writing the built-in index page is the normal path, not a warning (gh#2556)."""
    from supy.data_model.configuration import exporter

    # The lookup also searches the checkout's site/ tree, which a local
    # exporter run can populate; pin the no-template precondition.
    monkeypatch.setattr(exporter, "_find_template", lambda output_dir: None)
    output_dir = tmp_path / "schemas"
    with caplog.at_level(logging.INFO, logger=exporter.__name__):
        exporter.export_schema(output_dir=output_dir)

    assert (output_dir / "latest.json").is_file()
    assert "<html" in (output_dir / "index.html").read_text(encoding="utf-8")
    records = [r for r in caplog.records if r.name == exporter.__name__]
    assert not [r for r in records if r.levelno >= logging.WARNING], records
    assert any("built-in index page" in r.getMessage() for r in records), records


@pytest.mark.e2e
@pytest.mark.os_compat
def test_package_import_leaves_executable_modules_unloaded() -> None:
    """Importing the package loads none of the runnable submodules (gh#2556).

    ``python -m supy.data_model.configuration.<module>`` imports the package
    first; ``runpy`` raises its "found in sys.modules" ``RuntimeWarning``
    exactly when that import has already loaded ``<module>``. A fresh
    interpreter is needed because the test session has imported them.
    """
    code = (
        "import sys\n"
        "import supy.data_model.configuration as c\n"
        "names = ('exporter', 'publisher', 'updater')\n"
        "loaded = [n for n in names if f'{c.__name__}.{n}' in sys.modules]\n"
        "print(','.join(loaded))\n"
        "c.export_schema\n"
        "print(f'{c.__name__}.exporter' in sys.modules)\n"
    )

    result = subprocess.run(
        [sys.executable, "-c", code],
        check=False,
        capture_output=True,
        text=True,
        timeout=60,
    )

    assert result.returncode == 0, result.stderr
    assert result.stdout.splitlines() == ["", "True"]
