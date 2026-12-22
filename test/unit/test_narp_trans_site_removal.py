"""Removal of the unused ``narp_trans_site`` site property (gh#2651).

The kernel only read ``narp_trans_site`` in NARP longwave options 4/5, which no
``net_radiation`` setting selects, so schema ``2026.6.dev26`` drops the field.
These tests pin the user-facing side: the data model no longer carries it,
migrating a YAML removes it with a log line instead of silently (also when the
file is already stamped with the current version), loading an unmigrated YAML
logs a conversion notice (the unchecked loader keeps it as given), and schema exports for older
versions still describe it.
"""

from __future__ import annotations

from copy import deepcopy
from importlib.resources import files
import json
import logging
from pathlib import Path

from click.testing import CliRunner
import jsonschema
import pytest
import yaml

from supy.cmd.schema_cli import validate_file_against_schema
from supy.cmd.suews_cli import cli
from supy.data_model import SUEWSConfig
from supy.data_model.configuration import CURRENT_SCHEMA_VERSION, SchemaMigrator
from supy.data_model.configuration.publisher import generate_json_schema
from supy.data_model.core.site import SiteProperties
from supy.util.converter.yaml_upgrade import YamlUpgradeError, upgrade_yaml

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID", "C-MIGRATE", "C-SCHEMA"),
]


def _load_sample_raw() -> dict:
    text = (
        files("supy")
        .joinpath("sample_data", "sample_config.yml")
        .read_text(encoding="utf-8")
    )
    return yaml.safe_load(text)


def _dev25_with_narp_trans_site() -> dict:
    cfg = _load_sample_raw()
    cfg["schema_version"] = "2026.6.dev25"
    cfg["sites"][0]["properties"]["narp_trans_site"] = {"value": 1.0}
    return cfg


def test_site_properties_no_longer_declare_narp_trans_site() -> None:
    assert "narp_trans_site" not in SiteProperties.model_fields
    assert "narp_trans_site" not in _load_sample_raw()["sites"][0]["properties"]


def test_dev25_to_current_migration_drops_narp_trans_site_with_log(capsys) -> None:
    migrator = SchemaMigrator()
    capsys.readouterr()

    migrated = migrator.migrate(
        deepcopy(_dev25_with_narp_trans_site()), to_version=CURRENT_SCHEMA_VERSION
    )
    err = capsys.readouterr().err

    assert migrated["schema_version"] == CURRENT_SCHEMA_VERSION
    assert "narp_trans_site" not in migrated["sites"][0]["properties"]
    assert "dropped 'narp_trans_site'" in err
    assert "gh#2651" in err
    SUEWSConfig.from_dict(migrated)

    # Migrating an already-current file again changes nothing and logs no drop.
    capsys.readouterr()
    remigrated = migrator.migrate(deepcopy(migrated), to_version=CURRENT_SCHEMA_VERSION)
    assert remigrated == migrated
    assert "narp_trans_site" not in capsys.readouterr().err


def test_older_source_keeps_narp_trans_site_for_dev25_and_drops_it_for_dev26() -> None:
    """Only the dev26 step removes the field; a dev25 target keeps it.

    A dev24 source goes through the re-keyed ``(source, dev25)`` handler for
    the dev25 target and through the wrapped ``(source, dev26)`` handler for
    the current target, so both registrations are exercised.
    """
    cfg = _dev25_with_narp_trans_site()
    cfg["schema_version"] = "2026.6.dev24"

    to_dev25 = SchemaMigrator().migrate(deepcopy(cfg), to_version="2026.6.dev25")
    to_current = SchemaMigrator().migrate(
        deepcopy(cfg), to_version=CURRENT_SCHEMA_VERSION
    )

    assert to_dev25["schema_version"] == "2026.6.dev25"
    assert to_dev25["sites"][0]["properties"]["narp_trans_site"] == {"value": 1.0}
    assert to_current["schema_version"] == CURRENT_SCHEMA_VERSION
    assert "narp_trans_site" not in to_current["sites"][0]["properties"]


def test_migration_drops_narp_trans_site_from_every_site(capsys) -> None:
    cfg = _dev25_with_narp_trans_site()
    second = deepcopy(cfg["sites"][0])
    second["gridiv"] = 2
    second["properties"]["narp_trans_site"] = {"value": 0.2}
    cfg["sites"].append(second)
    # A third site shares the second site's mapping, as a YAML anchor would.
    third = dict(second)
    third["gridiv"] = 3
    cfg["sites"].append(third)
    capsys.readouterr()

    migrated = SchemaMigrator().migrate(cfg, to_version=CURRENT_SCHEMA_VERSION)
    err = capsys.readouterr().err

    for site in migrated["sites"]:
        assert "narp_trans_site" not in site["properties"]
    for index in range(3):
        assert f"sites[{index}]: never read by the model" in err


def test_loading_unmigrated_config_logs_and_drops_narp_trans_site(
    caplog, monkeypatch
) -> None:
    """An older labelled YAML is converted on load, with a notice."""
    cfg = _dev25_with_narp_trans_site()
    supy_logger = logging.getLogger("SuPy")
    monkeypatch.setattr(supy_logger, "propagate", True)

    with caplog.at_level(logging.WARNING, logger="SuPy"):
        config = SUEWSConfig.from_dict(cfg)

    assert "converted in memory" in caplog.text
    assert "narp_trans_site" in caplog.text
    props = config.sites[0].properties
    assert "narp_trans_site" not in props.model_dump()
    assert not hasattr(props, "narp_trans_site")


def test_unchecked_load_keeps_the_raw_narp_trans_site_value(tmp_path: Path) -> None:
    """The unchecked loader skips validation by design, so the key survives."""
    cfg = _load_sample_raw()
    cfg["sites"][0]["properties"]["narp_trans_site"] = {"value": 1.0}
    source = tmp_path / "site.yml"
    source.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")

    config = SUEWSConfig.from_yaml(str(source), use_conditional_validation=False)

    assert config.sites[0]["properties"]["narp_trans_site"] == {"value": 1.0}


def test_same_version_migration_drops_narp_trans_site(capsys) -> None:
    """A file already stamped current but still carrying the key is cleaned too."""
    cfg = _load_sample_raw()
    cfg["sites"][0]["properties"]["narp_trans_site"] = {"value": 1.0}
    before = deepcopy(cfg)
    capsys.readouterr()

    migrated = SchemaMigrator().migrate(cfg, to_version=CURRENT_SCHEMA_VERSION)

    assert cfg == before, "migration must not modify its input in place"
    assert "narp_trans_site" not in migrated["sites"][0]["properties"]
    assert "dropped 'narp_trans_site'" in capsys.readouterr().err


def test_schema_migrate_cli_writes_current_file_without_narp_trans_site(
    tmp_path: Path,
) -> None:
    cfg = _load_sample_raw()
    cfg["sites"][0]["properties"]["narp_trans_site"] = {"value": 1.0}
    source = tmp_path / "site.yml"
    source.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")

    result = CliRunner().invoke(
        cli, ["schema", "--quiet", "migrate", str(source)], terminal_width=240
    )

    assert result.exit_code == 0, result.output
    target = source.with_suffix(".migrated.yml")
    assert target.is_file(), result.output
    written = yaml.safe_load(target.read_text(encoding="utf-8"))
    assert written["schema_version"] == CURRENT_SCHEMA_VERSION
    assert "narp_trans_site" not in written["sites"][0]["properties"]


def _validate_dry_run_json(path: Path) -> tuple[int, dict]:
    result = CliRunner().invoke(
        cli,
        ["validate", "--dry-run", "--format", "json", str(path)],
    )
    return result.exit_code, json.loads(result.stdout)


@pytest.mark.filterwarnings("default::DeprecationWarning")
def test_validate_dry_run_converts_older_file_with_retired_key(
    tmp_path: Path,
) -> None:
    """The validator CLI accepts what the loader accepts.

    An older labelled file is converted on load, so the CLI schema check
    must accept the same migration.
    """
    clean = _load_sample_raw()
    stale = deepcopy(clean)
    stale["schema_version"] = "2026.6.dev25"
    stale["sites"][0]["properties"]["narp_trans_site"] = {"value": 1.0}
    clean_path = tmp_path / "clean.yml"
    stale_path = tmp_path / "stale.yml"
    clean_path.write_text(yaml.safe_dump(clean, sort_keys=False), encoding="utf-8")
    stale_path.write_text(yaml.safe_dump(stale, sort_keys=False), encoding="utf-8")

    clean_code, clean_envelope = _validate_dry_run_json(clean_path)
    stale_code, stale_envelope = _validate_dry_run_json(stale_path)

    assert stale_code == clean_code
    assert stale_envelope["errors"] == clean_envelope["errors"]
    assert stale_envelope["data"]["is_valid"] == clean_envelope["data"]["is_valid"]


def test_schema_exports_keep_narp_trans_site_before_dev26_only(
    tmp_path: Path,
) -> None:
    dev25 = generate_json_schema("2026.6.dev25")
    current = generate_json_schema(CURRENT_SCHEMA_VERSION)

    assert "narp_trans_site" in dev25["$defs"]["SiteProperties"]["properties"]
    assert "narp_trans_site" not in current["$defs"]["SiteProperties"]["properties"]

    # The restored dev25 field accepts both input forms on its own.
    field_schema = {
        "$defs": dev25["$defs"],
        **dev25["$defs"]["SiteProperties"]["properties"]["narp_trans_site"],
    }
    for value in (0.2, {"value": 0.2}):
        jsonschema.Draft202012Validator(field_schema).validate(value)

    # Validating a dev25 file against its own version gives the same
    # diagnostics with and without the key. (The sample trips the exported
    # JSON schema on unrelated structured physics options, so the lists are
    # compared rather than required to be empty.)
    dev25_cfg = _dev25_with_narp_trans_site()
    without_key = deepcopy(dev25_cfg)
    del without_key["sites"][0]["properties"]["narp_trans_site"]
    diagnostics = []
    for name, payload in (("with.yml", dev25_cfg), ("without.yml", without_key)):
        path = tmp_path / name
        path.write_text(yaml.safe_dump(payload, sort_keys=False), encoding="utf-8")
        diagnostics.append(
            validate_file_against_schema(path, schema_version="2026.6.dev25")
        )
    assert diagnostics[0] == diagnostics[1]

    # The current export rejects the key (SiteProperties forbids extra keys).
    current_errors = list(
        jsonschema.Draft7Validator(current).iter_errors({
            **dev25_cfg,
            "schema_version": CURRENT_SCHEMA_VERSION,
        })
    )
    assert any("narp_trans_site" in err.message for err in current_errors)


@pytest.mark.parametrize("label", [None, pytest.param(CURRENT_SCHEMA_VERSION, id="current")])
def test_strict_loader_rejects_retired_key_without_an_older_label(label) -> None:
    cfg = _load_sample_raw()
    if label is None:
        cfg.pop("schema_version")
    cfg["sites"][0]["properties"]["narp_trans_site"] = {"value": 1.0}
    with pytest.raises(ValueError, match="narp_trans_site"):
        SUEWSConfig.from_dict(cfg)


def test_dev25_same_version_migration_preserves_historical_key() -> None:
    cfg = _dev25_with_narp_trans_site()
    migrated = SchemaMigrator().migrate(cfg, to_version="2026.6.dev25")
    assert migrated["sites"][0]["properties"]["narp_trans_site"] == {"value": 1.0}


def _dev25_with_profile_keys(profile: dict[str, float]) -> dict:
    cfg = _dev25_with_narp_trans_site()
    cfg["sites"][0]["properties"]["building_archetype"]["profile_metabolism"][
        "working_day"
    ] = profile
    return cfg


def _migrate_profile_via_api(cfg: dict, api: str, tmp_path: Path) -> dict:
    if api == "SchemaMigrator":
        return SchemaMigrator().migrate(cfg, to_version="2026.6.dev26")
    source = tmp_path / "source.yml"
    target = tmp_path / "upgraded.yml"
    source.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")
    upgrade_yaml(source, target)
    return yaml.safe_load(target.read_text(encoding="utf-8"))


@pytest.mark.parametrize("api", ["SchemaMigrator", "upgrade_yaml"])
def test_dev25_profile_keys_normalised_on_first_api_migration(
    api: str, tmp_path: Path, capsys
) -> None:
    cfg = _dev25_with_profile_keys({"01": 0.5})
    before = deepcopy(cfg)
    capsys.readouterr()

    migrated = _migrate_profile_via_api(cfg, api, tmp_path)
    err = capsys.readouterr().err

    assert cfg == before
    expected_version = (
        "2026.6.dev26" if api == "SchemaMigrator" else CURRENT_SCHEMA_VERSION
    )
    assert migrated["schema_version"] == expected_version
    props = migrated["sites"][0]["properties"]
    assert props["building_archetype"]["profile_metabolism"]["working_day"] == {
        "1": 0.5
    }
    assert "narp_trans_site" not in props
    assert "dropped 'narp_trans_site'" in err
    assert "gh#2651" in err

    remigrated = _migrate_profile_via_api(deepcopy(migrated), api, tmp_path)
    assert remigrated == migrated
    assert "dropped 'narp_trans_site'" not in capsys.readouterr().err


@pytest.mark.parametrize("api", ["SchemaMigrator", "upgrade_yaml"])
def test_dev25_profile_key_collision_rejected_on_first_api_migration(
    api: str, tmp_path: Path
) -> None:
    cfg = _dev25_with_profile_keys({"1": 0.1, "01": 0.2})
    before = deepcopy(cfg)

    with pytest.raises(
        YamlUpgradeError,
        match=r"profile_metabolism\.working_day.*Duplicate 10-minute profile key '1'",
    ):
        _migrate_profile_via_api(cfg, api, tmp_path)

    assert cfg == before
    assert not (tmp_path / "upgraded.yml").exists()


def test_dev25_profile_keys_normalised_on_first_cli_migration(tmp_path: Path) -> None:
    source = tmp_path / "dev25.yml"
    source_text = yaml.safe_dump(_dev25_with_profile_keys({"01": 0.5}), sort_keys=False)
    source.write_text(source_text, encoding="utf-8")
    runner = CliRunner()

    result = runner.invoke(
        cli,
        ["schema", "migrate", "--target-version", "2026.6.dev26", str(source)],
        terminal_width=240,
    )

    assert result.exit_code == 0, result.output
    assert "dropped 'narp_trans_site'" in result.output
    assert "gh#2651" in result.output
    assert source.read_text(encoding="utf-8") == source_text
    target = source.with_suffix(".migrated.yml")
    migrated = yaml.safe_load(target.read_text(encoding="utf-8"))
    assert migrated["schema_version"] == "2026.6.dev26"
    props = migrated["sites"][0]["properties"]
    assert props["building_archetype"]["profile_metabolism"]["working_day"] == {
        "1": 0.5
    }
    assert "narp_trans_site" not in props

    repeated = runner.invoke(
        cli,
        ["schema", "migrate", "--target-version", "2026.6.dev26", str(target)],
        terminal_width=240,
    )
    assert repeated.exit_code == 0, repeated.output
    assert "Skipped" in repeated.output
    assert "dropped 'narp_trans_site'" not in repeated.output
    assert not target.with_suffix(".migrated.yml").exists()
    assert yaml.safe_load(target.read_text(encoding="utf-8")) == migrated


def test_dev25_profile_key_collision_rejected_on_first_cli_migration(
    tmp_path: Path,
) -> None:
    source = tmp_path / "dev25.yml"
    source_text = yaml.safe_dump(
        _dev25_with_profile_keys({"1": 0.1, "01": 0.2}), sort_keys=False
    )
    source.write_text(source_text, encoding="utf-8")

    result = CliRunner().invoke(
        cli,
        [
            "schema",
            "--quiet",
            "migrate",
            "--target-version",
            "2026.6.dev26",
            str(source),
        ],
        terminal_width=240,
    )

    assert result.exit_code == 1, result.output
    assert "profile_metabolism.working_day" in result.output
    assert "Duplicate 10-minute profile key '1'" in result.output
    assert source.read_text(encoding="utf-8") == source_text
    assert not source.with_suffix(".migrated.yml").exists()
