"""Removal of the unused ``narp_trans_site`` site property (gh#2651).

The kernel only read ``narp_trans_site`` in NARP longwave options 4/5, which no
``net_radiation`` setting selects, so schema ``2026.6.dev25`` drops the field.
These tests pin the user-facing side: the data model no longer carries it,
migrating a YAML removes it with a log line instead of silently (also when the
file is already stamped with the current version), loading an unmigrated YAML
warns (the unchecked loader keeps it as given), and schema exports for older
versions still describe it.
"""

from __future__ import annotations

from copy import deepcopy
from importlib.resources import files
import json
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


def _dev24_with_narp_trans_site() -> dict:
    cfg = _load_sample_raw()
    cfg["schema_version"] = "2026.6.dev24"
    cfg["sites"][0]["properties"]["narp_trans_site"] = {"value": 1.0}
    return cfg


def test_site_properties_no_longer_declare_narp_trans_site() -> None:
    assert "narp_trans_site" not in SiteProperties.model_fields
    assert "narp_trans_site" not in _load_sample_raw()["sites"][0]["properties"]


def test_dev24_to_current_migration_drops_narp_trans_site_with_log(capsys) -> None:
    migrator = SchemaMigrator()
    capsys.readouterr()

    migrated = migrator.migrate(
        deepcopy(_dev24_with_narp_trans_site()), to_version=CURRENT_SCHEMA_VERSION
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


def test_older_source_keeps_narp_trans_site_for_dev24_and_drops_it_for_dev25() -> None:
    """Only the dev25 step removes the field; a dev24 target keeps it.

    A dev23 source goes through the re-keyed ``(source, dev24)`` handler for
    the dev24 target and through the wrapped ``(source, dev25)`` handler for
    the current target, so both registrations are exercised.
    """
    cfg = _dev24_with_narp_trans_site()
    cfg["schema_version"] = "2026.6.dev23"

    to_dev24 = SchemaMigrator().migrate(deepcopy(cfg), to_version="2026.6.dev24")
    to_current = SchemaMigrator().migrate(
        deepcopy(cfg), to_version=CURRENT_SCHEMA_VERSION
    )

    assert to_dev24["schema_version"] == "2026.6.dev24"
    assert to_dev24["sites"][0]["properties"]["narp_trans_site"] == {"value": 1.0}
    assert to_current["schema_version"] == CURRENT_SCHEMA_VERSION
    assert "narp_trans_site" not in to_current["sites"][0]["properties"]


def test_migration_drops_narp_trans_site_from_every_site(capsys) -> None:
    cfg = _dev24_with_narp_trans_site()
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


def test_loading_unmigrated_config_warns_and_drops_narp_trans_site() -> None:
    """A current-shape YAML that still carries the key loads, with a warning."""
    cfg = _load_sample_raw()
    cfg["sites"][0]["properties"]["narp_trans_site"] = {"value": 1.0}

    with pytest.warns(DeprecationWarning, match="suews schema migrate") as record:
        config = SUEWSConfig.from_dict(cfg)

    assert any("narp_trans_site" in str(w.message) for w in record)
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
        ["validate", "--pipeline", "C", "--dry-run", "--format", "json", str(path)],
    )
    return result.exit_code, json.loads(result.stdout)


@pytest.mark.filterwarnings("default::DeprecationWarning")
def test_validate_dry_run_treats_current_file_with_retired_key_as_without_it(
    tmp_path: Path,
) -> None:
    """The validator CLI accepts what the loader accepts.

    A current-version file that still carries the key loads with a
    deprecation warning, so the CLI schema check must not turn the same
    file into a hard error.
    """
    clean = _load_sample_raw()
    stale = deepcopy(clean)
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


def test_schema_exports_keep_narp_trans_site_before_dev25_only(
    tmp_path: Path,
) -> None:
    dev24 = generate_json_schema("2026.6.dev24")
    current = generate_json_schema(CURRENT_SCHEMA_VERSION)

    assert "narp_trans_site" in dev24["$defs"]["SiteProperties"]["properties"]
    assert "narp_trans_site" not in current["$defs"]["SiteProperties"]["properties"]

    # The restored dev24 field accepts both input forms on its own.
    field_schema = {
        "$defs": dev24["$defs"],
        **dev24["$defs"]["SiteProperties"]["properties"]["narp_trans_site"],
    }
    for value in (0.2, {"value": 0.2}):
        jsonschema.Draft202012Validator(field_schema).validate(value)

    # Validating a dev24 file against its own version gives the same
    # diagnostics with and without the key. (The sample trips the exported
    # JSON schema on unrelated structured physics options, so the lists are
    # compared rather than required to be empty.)
    dev24_cfg = _dev24_with_narp_trans_site()
    without_key = deepcopy(dev24_cfg)
    del without_key["sites"][0]["properties"]["narp_trans_site"]
    diagnostics = []
    for name, payload in (("with.yml", dev24_cfg), ("without.yml", without_key)):
        path = tmp_path / name
        path.write_text(yaml.safe_dump(payload, sort_keys=False), encoding="utf-8")
        diagnostics.append(
            validate_file_against_schema(path, schema_version="2026.6.dev24")
        )
    assert diagnostics[0] == diagnostics[1]

    # The current export rejects the key (SiteProperties forbids extra keys).
    current_errors = list(
        jsonschema.Draft7Validator(current).iter_errors({
            **dev24_cfg,
            "schema_version": CURRENT_SCHEMA_VERSION,
        })
    )
    assert any("narp_trans_site" in err.message for err in current_errors)
