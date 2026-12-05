"""Removal of the unused ``narp_trans_site`` site property (gh#2651).

The kernel only read ``narp_trans_site`` in NARP longwave options 4/5, which no
``net_radiation`` setting selects, so schema ``2026.6.dev25`` drops the field.
These tests pin the user-facing side: the data model no longer carries it, and
migrating an older YAML removes it with a log line instead of silently.
"""

from __future__ import annotations

from copy import deepcopy
from importlib.resources import files

import pytest
import yaml

from supy.data_model import SUEWSConfig
from supy.data_model.configuration import CURRENT_SCHEMA_VERSION, SchemaMigrator
from supy.data_model.core.site import SiteProperties

pytestmark = [
    pytest.mark.native,
    pytest.mark.cfg,
    pytest.mark.core,
    pytest.mark.contract("C-VALID", "C-MIGRATE"),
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


def test_migration_to_dev24_keeps_narp_trans_site() -> None:
    """Historical targets keep the field: only the dev25 step removes it."""
    migrated = SchemaMigrator().migrate(
        deepcopy(_dev24_with_narp_trans_site()), to_version="2026.6.dev24"
    )
    assert migrated["sites"][0]["properties"]["narp_trans_site"] == {"value": 1.0}


def test_migration_drops_narp_trans_site_from_every_site() -> None:
    cfg = _dev24_with_narp_trans_site()
    second = deepcopy(cfg["sites"][0])
    second["gridiv"] = 2
    second["properties"]["narp_trans_site"] = {"value": 0.2}
    cfg["sites"].append(second)

    migrated = SchemaMigrator().migrate(cfg, to_version=CURRENT_SCHEMA_VERSION)

    for site in migrated["sites"]:
        assert "narp_trans_site" not in site["properties"]
