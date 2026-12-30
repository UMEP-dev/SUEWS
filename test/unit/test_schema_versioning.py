"""Test schema versioning functionality for YAML configs."""

import json

import jsonschema
import pytest
import yaml
import tempfile
from pathlib import Path
import warnings
from unittest.mock import patch, MagicMock
import sys

from click.testing import CliRunner

from supy.cmd.suews_cli import cli
from supy.data_model.configuration.publisher import generate_json_schema
from supy.util.converter.yaml_upgrade import (
    YamlUpgradeError,
    to_current_schema,
    upgrade_yaml,
)

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-MIGRATE", "C-SCHEMA")]

# Add parent directory to path for imports
sys.path.insert(0, str(Path(__file__).parent.parent / "src"))

# Import package resource handling
try:
    from importlib.resources import files
except ImportError:
    # backport for python < 3.9
    from importlib_resources import files


def load_supy_resource(resource_path: str) -> str:
    """
    Load a resource file from the supy package.

    Args:
        resource_path: Path relative to supy package root (e.g., "sample_data/sample_config.yml")

    Returns:
        Content of the resource file as string
    """
    supy_resources = files("supy")
    parts = resource_path.split("/")
    resource = supy_resources
    for part in parts:
        resource = resource / part
    return resource.read_text(encoding="utf-8")


def write_temp_sparse_schema_file(schema_version: str) -> Path:
    """Write the sparse fixture with an explicit schema stamp."""
    sparse_config = Path(__file__).parent.parent / "fixtures" / "sparse_site.yml"
    sparse_text = sparse_config.read_text(encoding="utf-8")

    with tempfile.NamedTemporaryFile(encoding="utf-8", mode="w", suffix=".yml", delete=False) as f:
        f.write(f"schema_version: '{schema_version}'\n{sparse_text}")
        return Path(f.name)


from supy.data_model.core import SUEWSConfig
from supy.cmd.schema_cli import validate_file_against_schema
from supy.data_model.configuration import (
    CURRENT_SCHEMA_VERSION,
    is_schema_compatible,
    get_schema_compatibility_message,
    validate_schema_version,
    SchemaMigrator,
    migrate_config_file,
    increment_schema_version,
    update_yaml_schema_version,
)
from supy.data_model.configuration.migration import get_older_target_warning


class TestSchemaVersioning:
    """Test suite for YAML configuration schema versioning."""

    _MINIMAL_SITE_PROPS = {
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
    }

    def test_config_with_schema_version(self):
        """Accept current labels and refuse unknown labels on construction."""
        config_data = {
            "name": "test_config",
            "schema_version": "1.0",
            "description": "Test configuration",
            "model": {},
            "sites": [
                {
                    "name": "test_site",
                    "gridiv": 1,
                    "properties": dict(self._MINIMAL_SITE_PROPS),
                }
            ],
        }

        with pytest.raises(ValueError, match="no SUEWS release"):
            SUEWSConfig(**config_data)
        config_data["schema_version"] = CURRENT_SCHEMA_VERSION
        assert SUEWSConfig(**config_data).schema_version == CURRENT_SCHEMA_VERSION

    def test_config_without_schema_version_gets_default(self):
        """Test that SUEWSConfig gets default schema version when not specified."""
        config_data = {
            "name": "test_config",
            "description": "Test configuration",
            "model": {},
            "sites": [
                {
                    "name": "test_site",
                    "gridiv": 1,
                    "properties": dict(self._MINIMAL_SITE_PROPS),
                }
            ],
        }

        config = SUEWSConfig(**config_data)
        assert config.schema_version == CURRENT_SCHEMA_VERSION

    def test_schema_compatibility_check(self):
        """Test schema compatibility checking."""
        # Same version - compatible
        assert is_schema_compatible("1.0", "1.0") is True

        # Future: test minor version compatibility
        # assert is_schema_compatible("1.0", "1.1") is True  # 1.1 backward compatible with 1.0

    def test_compatibility_messages(self):
        """Test schema compatibility message generation."""
        # No message for current version
        assert get_schema_compatibility_message(CURRENT_SCHEMA_VERSION) is None

        # No message for None (assumes current)
        assert get_schema_compatibility_message(None) is None

        # Compatible legacy CalVer (registered migration handler 2025.11 -> 2026.4)
        msg = get_schema_compatibility_message("2025.11")
        assert msg is not None
        assert "compatible" in msg

        # Older incompatible version (no migration handler; float-compare fallback)
        msg = get_schema_compatibility_message("0.9")
        assert msg is not None
        assert "older schema" in msg

        # Hypothetical future schema version
        msg = get_schema_compatibility_message("9999.0")
        assert msg is not None
        assert "newer schema" in msg

    def test_validate_schema_version_strict(self):
        """Test strict schema validation."""
        # Current version - no error
        validate_schema_version(CURRENT_SCHEMA_VERSION, strict=True)

        # Incompatible version - raises error in strict mode
        with pytest.raises(ValueError) as exc:
            validate_schema_version("2.0", strict=True)
        assert "incompatible" in str(exc.value).lower()

    def test_schema_cli_validate_rejects_sparse_yaml(self):
        """schema_cli validation should mirror from_yaml() on sparse configs."""
        sparse_config = Path(__file__).parent.parent / "fixtures" / "sparse_site.yml"

        is_valid, errors = validate_file_against_schema(sparse_config)

        assert is_valid is False
        message = "\n".join(errors)
        assert "faibldg" in message
        assert "conductance needs numbers for g_max" in message

    def test_schema_cli_validate_rejects_sparse_yaml_with_compatible_older_stamp(self):
        """Default validation should still mirror from_yaml() for compatible older stamps."""
        sparse_config = write_temp_sparse_schema_file("2026.5.dev5")

        try:
            is_valid, errors = validate_file_against_schema(sparse_config)
        finally:
            sparse_config.unlink()

        assert is_valid is False
        message = "\n".join(errors)
        assert "faibldg" in message
        assert "conductance needs numbers for g_max" in message

    def test_schema_cli_explicit_older_schema_stays_schema_only(self):
        """Explicit old-target validation keeps the historical schema-only contract.

        By default the file is checked against the schema of its own stamp, and loaded.
        """
        sparse_config = write_temp_sparse_schema_file("2026.5.dev5")
        # The schemas of that time describe options by code only.
        document = yaml.safe_load(sparse_config.read_text(encoding="utf-8"))
        document["model"]["physics"] = {
            "net_radiation": {"value": 3},
            "storage_heat": {"value": 1},
        }
        sparse_config.write_text(yaml.safe_dump(document), encoding="utf-8")

        try:
            is_valid, errors = validate_file_against_schema(
                sparse_config, schema_version="2026.5.dev5"
            )
            _, by_default = validate_file_against_schema(sparse_config)
        finally:
            sparse_config.unlink()

        assert is_valid is True
        assert errors == []
        assert [error.partition(":")[0] for error in by_default] == ["Model validation"]

    def test_validate_schema_version_warnings(self):
        """Test schema validation warnings in non-strict mode."""
        with warnings.catch_warnings(record=True) as w:
            warnings.simplefilter("always")
            validate_schema_version("0.9", strict=False)

            # Should issue warning for incompatible version
            assert len(w) > 0
            assert "schema" in str(w[0].message).lower()

    def test_from_yaml_refuses_unknown_schema_version(self):
        """A label no release used is refused, never read as the current schema."""
        with tempfile.NamedTemporaryFile(encoding="utf-8", mode="w", suffix=".yml", delete=False) as f:
            yaml_content = {
                "name": "test_config",
                "schema_version": "1.0",
                "description": "Test configuration",
                "model": {},
                "sites": [{"name": "test_site", "gridiv": 1}],
            }
            yaml.dump(yaml_content, f)
            yaml_path = f.name

        try:
            with pytest.raises(ValueError, match=r"'1\.0' is not one this SUEWS can read"):
                SUEWSConfig.from_yaml(yaml_path)
        finally:
            Path(yaml_path).unlink()


class TestSchemaMigration:
    """Test schema migration functionality."""

    @pytest.mark.medium
    def test_auto_detect_version(self):
        """Test automatic schema version detection."""
        migrator = SchemaMigrator()

        # A reused label without enough content cannot identify a release.
        config = {"schema_version": "0.1"}
        with pytest.raises(YamlUpgradeError, match=r"several releases fit.*-f <release tag>"):
            migrator.auto_detect_version(config)

        # Old dual-version system
        config = {"version": "2025.8.1", "config_version": "v1.0"}
        assert migrator.auto_detect_version(config) == "0.0"

        # No label also requires a unique content fit.
        config = {"name": "test"}
        with pytest.raises(YamlUpgradeError, match=r"several releases fit.*-f <release tag>"):
            migrator.auto_detect_version(config)

    def test_migrate_same_version(self):
        """Test migration when versions are the same."""
        migrator = SchemaMigrator()
        config = {"schema_version": CURRENT_SCHEMA_VERSION, "name": "test"}

        result = migrator.migrate(config, from_version=CURRENT_SCHEMA_VERSION)
        assert result["schema_version"] == CURRENT_SCHEMA_VERSION
        assert result["name"] == "test"

    def test_version_parsing(self):
        """Test version string parsing."""
        migrator = SchemaMigrator()

        assert migrator._parse_version("1.0") == (1, 0)
        assert migrator._parse_version("2.3") == (2, 3)
        assert migrator._parse_version("0.9") == (0, 9)

    def test_migration_path_finding(self):
        """Test finding migration paths between versions."""
        migrator = SchemaMigrator()

        # Direct path from 0.0 to 0.1
        path = migrator._find_migration_path("0.0", "0.1")
        assert path == ["0.1"]

        # No path needed for same version
        path = migrator._find_migration_path("0.1", "0.1")
        assert path is None or path == []

    def test_calver_path_uses_registered_handler(self):
        """CalVer hops resolve to the directly-registered handler, not a
        synthesised numeric-fallback path (gh#1304).
        """
        migrator = SchemaMigrator()

        assert migrator._find_migration_path("2025.11", "2026.4") == ["2026.4"]
        assert migrator._find_migration_path("2026.1", "2026.4") == ["2026.4"]

    def test_intermediate_calver_target_rejected_when_unregistered(self):
        """A CalVer target without a registered handler chain must not
        silently fall through to `_generic_migration` (gh#1304 follow-up).

        Before this guard, `2025.11 -> 2026.1` walked a synthesised
        `[2026.0]` path with no registered handler, the generic fallback
        no-op'd, and the caller got a config stamped with `2026.1` but
        still carrying 2025.11 field names.
        """
        migrator = SchemaMigrator()

        # Path discovery rejects the synthetic hop.
        assert migrator._find_migration_path("2025.11", "2026.1") is None
        assert migrator._find_migration_path("2026.4", "2027.0") is None

        # `migrate()` raises rather than returning a half-migrated dict.
        payload = {
            "schema_version": "2025.11",
            "sites": [
                {
                    "properties": {
                        "building_archetype": {"Wallx1": {"value": 0.25}},
                    }
                }
            ],
        }
        with pytest.raises(ValueError, match="No migration path available"):
            migrator.migrate(payload, from_version="2025.11.20", to_version="2026.1")

    @pytest.mark.medium
    def test_calver_migration_applies_structural_renames(self):
        """Migrating 2025.11 -> 2026.4 applies the registered renames rather
        than falling through to the generic label-only migration (gh#1304).
        """
        migrator = SchemaMigrator()
        payload = {
            "schema_version": "2025.11",
            "sites": [
                {
                    "properties": {
                        "building_archetype": {
                            "Wallx1": {"value": 0.25},
                            "Roofx1": {"value": 0.25},
                        },
                        "stebbs": {
                            "DHWVesselEmissivity": {"value": 0.9},
                        },
                    }
                }
            ],
        }

        migrated = migrator.migrate(
            payload, from_version="2025.11.20", to_version="2026.4"
        )

        arch = migrated["sites"][0]["properties"]["building_archetype"]
        stebbs = migrated["sites"][0]["properties"]["stebbs"]
        assert "Wallx1" not in arch
        assert "Roofx1" not in arch
        assert arch["WallOuterCapFrac"] == {"value": 0.25}
        assert arch["RoofOuterCapFrac"] == {"value": 0.25}
        assert "DHWVesselEmissivity" not in stebbs
        assert migrated["schema_version"] == "2026.4"

    def test_the_2025_10_label_takes_the_2025_11_routes(self):
        """A file labelled 2025.10 upgrades by every route 2025.11 has (gh#2733)."""
        migrator = SchemaMigrator()

        assert migrator._find_migration_path("2025.10", "2026.4") == ["2026.4"]
        assert migrator._find_migration_path(
            "2025.10", CURRENT_SCHEMA_VERSION
        ) == migrator._find_migration_path("2025.11", CURRENT_SCHEMA_VERSION)
        assert migrator._find_migration_path("2025.10", "2025.11") is None

    def test_the_2025_10_label_has_every_2025_11_handler(self):
        """Each upgrade handler registered for 2025.11 serves 2025.10 too (gh#2733)."""
        from supy.util.converter import yaml_upgrade as upgrade

        routes = {
            source: {t: h for (s, t), h in upgrade._HANDLERS.items() if s == source}
            for source in ("2025.10", "2025.11")
        }

        assert routes["2025.11"]
        assert set(routes["2025.10"]) == set(routes["2025.11"])
        assert {
            t: getattr(h, "_base_handler", None) for t, h in routes["2025.10"].items()
        } == routes["2025.11"]

    def test_a_2025_10_wallx1_propagates_to_walls_and_roof_unlike_2025_11(self):
        """Only 2025.10 shares the Wallx1 weighting between walls and roof (gh#2742)."""
        migrator = SchemaMigrator()
        payload = {
            "schema_version": "2025.10",
            "sites": [
                {
                    "properties": {
                        "building_archetype": {"Wallx1": {"value": 0.25}},
                        "stebbs": {"DHWVesselEmissivity": {"value": 0.9}},
                    }
                }
            ],
        }

        migrated = migrator.migrate(
            payload, from_version="2025.10", to_version="2026.4"
        )

        arch = migrated["sites"][0]["properties"]["building_archetype"]
        assert "Wallx1" not in arch
        assert arch["WallOuterCapFrac"] == {"value": 0.25}
        assert arch["RoofOuterCapFrac"] == {"value": 0.25}
        assert migrated["schema_version"] == "2026.4"

        payload["schema_version"] = "2025.11"
        migrated = migrator.migrate(
            payload, from_version="2025.11.20", to_version="2026.4"
        )

        arch = migrated["sites"][0]["properties"]["building_archetype"]
        assert "Wallx1" not in arch
        assert arch["WallOuterCapFrac"] == {"value": 0.25}
        assert "RoofOuterCapFrac" not in arch
        assert migrated["schema_version"] == "2026.4"

    def test_migrate_warns_when_target_version_older_than_current(self):
        """Explicitly targeting a schema older than CURRENT_SCHEMA_VERSION emits a UserWarning."""
        migrator = SchemaMigrator()

        # Cross-version migration to an older historical schema warns.
        cfg_dev17 = {"schema_version": "2026.6.dev17", "name": "site", "sites": []}
        with pytest.warns(
            UserWarning,
            match=rf"Target schema version '2026\.6\.dev18' is older than.*'{CURRENT_SCHEMA_VERSION}'",
        ) as record:
            migrated = migrator.migrate(cfg_dev17, to_version="2026.6.dev18")
        assert migrated["schema_version"] == "2026.6.dev18"
        assert any("--target-version" in str(item.message) for item in record)

        # Same-version migration pinned to an older historical schema also warns.
        cfg_dev18 = {"schema_version": "2026.6.dev18", "name": "site", "sites": []}
        with pytest.warns(
            UserWarning,
            match=rf"Target schema version '2026\.6\.dev18' is older than.*'{CURRENT_SCHEMA_VERSION}'",
        ):
            same = migrator.migrate(cfg_dev18, to_version="2026.6.dev18")
        assert same["schema_version"] == "2026.6.dev18"

        # Failed migration (no registered path) raises without emitting the older-target warning.
        with warnings.catch_warnings(record=True) as caught:
            warnings.simplefilter("always", UserWarning)
            with pytest.raises(ValueError, match="No migration path available"):
                migrator.migrate(
                    {"schema_version": "2025.11"},
                    from_version="2025.11.20",
                    to_version="2026.1",
                )
        assert not [
            w for w in caught if "older than the current installed schema" in str(w.message)
        ]

    def test_migrate_silent_when_target_version_omitted_or_current(self):
        """Omitting to_version or matching CURRENT_SCHEMA_VERSION emits no older-target warning."""
        migrator = SchemaMigrator()
        older_cfg = {"schema_version": "2026.6.dev18", "name": "site", "sites": []}
        current_cfg = {
            "schema_version": CURRENT_SCHEMA_VERSION,
            "name": "site",
            "sites": [],
        }

        with warnings.catch_warnings(record=True) as caught:
            warnings.simplefilter("always", UserWarning)
            upgraded_default = migrator.migrate(older_cfg)
            upgraded_explicit = migrator.migrate(
                older_cfg, to_version=CURRENT_SCHEMA_VERSION
            )
            same_current = migrator.migrate(
                current_cfg, to_version=CURRENT_SCHEMA_VERSION
            )

        assert upgraded_default["schema_version"] == CURRENT_SCHEMA_VERSION
        assert upgraded_explicit["schema_version"] == CURRENT_SCHEMA_VERSION
        assert same_current["schema_version"] == CURRENT_SCHEMA_VERSION
        assert not [
            w for w in caught if "older than the current installed schema" in str(w.message)
        ]

    def test_get_older_target_warning_edge_cases(self):
        """Unparseable, current, and future targets return None; older targets warn."""
        assert get_older_target_warning(CURRENT_SCHEMA_VERSION) is None
        assert get_older_target_warning("9999.1") is None
        assert get_older_target_warning("not-a-version") is None

        msg = get_older_target_warning("2026.4")
        assert msg is not None
        assert "2026.4" in msg
        assert CURRENT_SCHEMA_VERSION in msg


class TestSchemaVersionUtility:
    """Test schema version update utility."""

    def test_increment_schema_version(self):
        """Test schema version incrementing."""
        # Minor increments
        assert increment_schema_version("0.1", "minor") == "0.2"
        assert increment_schema_version("0.9", "minor") == "0.10"

        # Major increments
        assert increment_schema_version("0.5", "major") == "1.0"
        assert increment_schema_version("1.3", "major") == "2.0"

        # Invalid format returns default
        assert increment_schema_version("invalid", "minor") == "0.1"

    def test_update_yaml_schema_version(self):
        """Test updating schema version in YAML file."""
        # Create a temporary YAML file
        with tempfile.NamedTemporaryFile(encoding="utf-8", mode="w", suffix=".yml", delete=False) as f:
            yaml_content = {
                "name": "test_config",
                "description": "Test configuration",
                "model": {},
                "sites": [],
            }
            yaml.dump(yaml_content, f)
            yaml_path = Path(f.name)

        try:
            # Update with specific version
            result = update_yaml_schema_version(yaml_path, schema_version="1.0")
            assert result is True

            # Read back and verify
            with open(yaml_path, "r", encoding="utf-8") as f:
                updated = yaml.safe_load(f)

            assert updated["schema_version"] == "1.0"

            # Try updating to same version - should return False
            result = update_yaml_schema_version(yaml_path, schema_version="1.0")
            assert result is False
        finally:
            yaml_path.unlink()

    @staticmethod
    def test_a_file_that_cannot_be_updated_is_named(tmp_path, capsys):
        """The reason is printed, and the file stays as it was."""
        path, text = tmp_path / "deep.yml", f"x: {'[' * 130}{']' * 130}"
        path.write_text(text, encoding="utf-8")
        assert update_yaml_schema_version(path, schema_version="1.0") is False
        reason = f"Error updating {path}: Configuration nesting depth exceeds"
        assert reason in capsys.readouterr().out
        assert path.read_text(encoding="utf-8") == text

    def test_migrate_from_dual_version(self):
        """Test migration from old dual-version system."""
        # Create a file with old dual-version system
        with tempfile.NamedTemporaryFile(encoding="utf-8", mode="w", suffix=".yml", delete=False) as f:
            yaml_content = {
                "name": "test_config_v1.0",
                "version": "2025.8.1.dev0",
                "config_version": "v1.0",
                "description": "Sample config v1.0 designed for supy version 2025.8.1",
                "model": {},
                "sites": [],
            }
            yaml.dump(yaml_content, f)
            yaml_path = Path(f.name)

        try:
            # Update to new schema version
            result = update_yaml_schema_version(yaml_path, schema_version="1.0")
            assert result is True

            # Read back and verify
            with open(yaml_path, "r", encoding="utf-8") as f:
                updated = yaml.safe_load(f)

            # New field added
            assert updated["schema_version"] == "1.0"

            # Old fields removed
            assert "version" not in updated
            assert "config_version" not in updated

            # Name simplified (version suffix removed)
            assert updated["name"] == "test_config"

            # Description should be kept as-is (cleaning only happens with specific patterns)
            assert (
                updated["description"]
                == "Sample config v1.0 designed for supy version 2025.8.1"
            )
        finally:
            yaml_path.unlink()


class TestSampleConfig:
    """Test that sample config has correct schema version."""

    def test_sample_config_has_schema_version(self):
        """Test that sample_config.yml correctly handles schema_version field."""
        # Use package resources to load sample_config.yml
        # This works regardless of installation method (editable, wheel, etc.)
        config_content = load_supy_resource("sample_data/sample_config.yml")
        config = yaml.safe_load(config_content)

        # Schema version is optional - if omitted, latest version is assumed
        if "schema_version" in config:
            assert config["schema_version"] == CURRENT_SCHEMA_VERSION, (
                "If schema_version is present, it should match "
                f"CURRENT_SCHEMA_VERSION ({CURRENT_SCHEMA_VERSION}), got {config['schema_version']}"
            )
            print(
                f"[OK] sample_config.yml has explicit schema_version: {config['schema_version']}"
            )
        else:
            # Omitting schema_version is valid - system assumes latest version
            print("[OK] sample_config.yml omits schema_version (uses latest by default)")

        # Should not have old version fields
        assert "version" not in config, (
            "sample_config.yml should not have 'version' field"
        )
        assert "config_version" not in config, (
            "sample_config.yml should not have 'config_version' field"
        )


# ---------------------------------------------------------------------------
# Sample-config schema sync guards (formerly test_schema_version_sync.py).
#
# `src/supy/data_model/configuration/version.py::CURRENT_SCHEMA_VERSION` is the
# canonical version label; `src/supy/sample_data/sample_config.yml` ships
# with `schema_version: '<version>'`. The two must agree, otherwise:
#
# * a fresh install reads a sample_config whose signature the validator
#   treats as drifted,
# * the YAML-upgrade path dispatches through a migration handler that
#   doesn't exist (the sample is already at current),
# * the `verify-build` skill's sync check flags a mismatch on every run.
#
# The mismatch that motivated this guard (gh#1304) went undetected for
# several releases because the `verify-build` check is only run on
# demand. Having it as a pytest-collected regression makes every PR fail
# fast when the two diverge.
# ---------------------------------------------------------------------------

SAMPLE_CONFIG = Path(str(files("supy").joinpath("sample_data/sample_config.yml")))


@pytest.mark.cfg
def test_sample_config_schema_version_matches_current():
    """`sample_config.yml::schema_version` must equal CURRENT_SCHEMA_VERSION."""
    # ARRANGE
    assert SAMPLE_CONFIG.exists(), SAMPLE_CONFIG

    # ACT
    payload = yaml.safe_load(SAMPLE_CONFIG.read_text(encoding="utf-8"))

    # ASSERT
    assert payload.get("schema_version") == CURRENT_SCHEMA_VERSION, (
        f"sample_config.yml::schema_version = {payload.get('schema_version')!r} "
        f"but CURRENT_SCHEMA_VERSION = {CURRENT_SCHEMA_VERSION!r}. "
        "Bump one side to match the other — see "
        ".claude/rules/python/schema-versioning.md for when structural "
        "changes require a CURRENT_SCHEMA_VERSION bump."
    )


def _iter_ref_blocks(value, path=""):
    if isinstance(value, dict):
        ref = value.get("ref")
        if isinstance(ref, dict):
            yield f"{path}.ref" if path else "ref", ref
        for key, child in value.items():
            child_path = f"{path}.{key}" if path else str(key)
            yield from _iter_ref_blocks(child, child_path)
    elif isinstance(value, list):
        for index, child in enumerate(value):
            yield from _iter_ref_blocks(child, f"{path}[{index}]")


@pytest.mark.cfg
def test_sample_config_includes_complete_reference_metadata_example():
    """`sample_config.yml` should demonstrate refs at several config levels."""
    assert SAMPLE_CONFIG.exists(), SAMPLE_CONFIG

    payload = yaml.safe_load(SAMPLE_CONFIG.read_text(encoding="utf-8"))
    complete_ref_paths = {
        path
        for path, ref in _iter_ref_blocks(payload)
        if {"desc", "ID", "DOI"}.issubset(ref)
    }

    expected_ref_paths = {
        "model.control.ref",
        "model.physics.ref",
        "sites[0].properties.ref",
        "sites[0].properties.conductance.ref",
        "sites[0].properties.land_cover.ref",
    }

    assert expected_ref_paths.issubset(complete_ref_paths), (
        "sample_config.yml should include complete reference metadata examples "
        f"with desc, ID, and DOI at: {sorted(expected_ref_paths)}"
    )


if __name__ == "__main__":
    pytest.main([__file__, "-v"])


@pytest.mark.parametrize("destination", ["2026.6.dev9", pytest.param(CURRENT_SCHEMA_VERSION, id="current")])
def test_pre_dev9_routes_apply_soil_delta_once(monkeypatch, destination):
    from packaging.version import Version
    from supy.util.converter import yaml_upgrade as upgrade
    from supy.data_model.configuration.migration import SchemaMigrator
    calls = []
    original = upgrade._migrate_2026_6_dev8_to_2026_6_dev9

    def tracked(cfg, *, migration_context=None):
        calls.append(True)
        return original(cfg, migration_context=migration_context)

    monkeypatch.setattr(upgrade, "_migrate_2026_6_dev8_to_2026_6_dev9", tracked)
    monkeypatch.setitem(upgrade._HANDLERS, ("2026.6.dev8", destination), tracked)
    sources = [source for source, target in upgrade._HANDLERS
               if target == CURRENT_SCHEMA_VERSION and Version(source) < Version("2026.6.dev9")]
    assert len(sources) >= 9
    for source in sources:
        calls.clear()
        cfg = {"schema_version": source, "model": {"physics": {"soil_moisture_deficit": 0}}, "sites": []}
        explicit_source = {"2025.11": "2025.11.20", "2026.5": "2026.6.5"}.get(source, source)
        result = SchemaMigrator().migrate(cfg, from_version=explicit_source, to_version=destination)
        assert len(calls) == 1, source
        assert "soil_moisture" in result["model"]["physics"]
        assert "soil_moisture_deficit" not in result["model"]["physics"]


@pytest.mark.parametrize(
    "legacy",
    [
        {"version": "2025.8.1", "config_version": "v1.0"},
        {"version": "2025.8.1"},
        {"config_version": "v1.0"},
    ],
)
def test_dual_version_file_takes_0_0_to_0_1_route(legacy):
    """Files with the pre-0.1 dual-version fields migrate 0.0 -> 0.1."""
    migrator = SchemaMigrator()
    released = yaml.safe_load(
        (RELEASE_CONFIGS / "2025.11.20.yml").read_text(encoding="utf-8")
    )
    config = {**released, **legacy}
    config.pop("schema_version", None)
    assert migrator.auto_detect_version(config) == "0.0"
    result = migrator.migrate(config, to_version="0.1")
    assert result == {**released, "schema_version": "0.1"}
    assert migrator.auto_detect_version(result) == "2025.11"
    assert "schema_version" not in config and legacy.items() <= config.items()


# --- files of older releases -----------------------------------------------

RELEASE_CONFIGS = Path(__file__).resolve().parents[1] / "fixtures" / "release_configs"
STEBBS_REF = {"desc": "readable master toggle", "ID": "note-7"}


def _june_with_master(value):
    document = yaml.safe_load(
        (RELEASE_CONFIGS / "2026.6.5.yml").read_text(encoding="utf-8")
    )
    physics = document["model"]["physics"]
    physics.pop("stebbs")
    physics["stebbs"] = value
    return document


@pytest.mark.parametrize(
    ("name", "enabled"),
    [("none", False), (" Default ", True), ("PROVIDED", True)],
)
@pytest.mark.parametrize("wrapped", [False, True], ids=["bare", "wrapped"])
def test_readable_stebbs_master_names_convert(tmp_path, name, enabled, wrapped):
    """June 2026.6.5 read ``none``/``default``/``provided`` as codes 0/1/2."""
    value = {"value": name, "ref": dict(STEBBS_REF)} if wrapped else name
    expected = {"value": enabled, "ref": STEBBS_REF} if wrapped else {"value": enabled}
    document = _june_with_master(value)

    converted = to_current_schema(document).document
    assert converted["model"]["physics"]["stebbs"]["enabled"] == expected

    source, target = tmp_path / "source.yml", tmp_path / "target.yml"
    source.write_text(yaml.safe_dump(document), encoding="utf-8")
    upgrade_yaml(source, target)
    upgraded = yaml.safe_load(target.read_text(encoding="utf-8"))
    assert upgraded["schema_version"] == CURRENT_SCHEMA_VERSION
    assert upgraded["model"]["physics"]["stebbs"]["enabled"] == expected

    loaded = SUEWSConfig.from_dict(document)
    stebbs = loaded.model.physics.model_dump(mode="json")["stebbs"]
    flag = stebbs["enabled"]
    assert (flag["value"] if isinstance(flag, dict) else flag) is enabled


def test_unknown_stebbs_master_name_is_still_refused(tmp_path):
    """Only the three readable names the release resolved are converted."""
    source = tmp_path / "source.yml"
    source.write_text(yaml.safe_dump(_june_with_master("sometimes")), encoding="utf-8")
    with pytest.raises(ValueError, match="expects integer 0, 1, or 2"):
        upgrade_yaml(source, tmp_path / "target.yml", from_ver="2026.6.5")


def test_ambiguity_names_the_convert_command(tmp_path):
    """Both commands advertise and accept a release tag to resolve ambiguity."""
    document = yaml.safe_load(
        (RELEASE_CONFIGS / "2025.10.15.yml").read_text(encoding="utf-8")
    )
    document["schema_version"] = "0.1"
    source = tmp_path / "source.yml"
    source.write_text(yaml.safe_dump(document), encoding="utf-8")
    with pytest.raises(YamlUpgradeError) as caught:
        upgrade_yaml(source, tmp_path / "target.yml")
    message = str(caught.value)
    assert "'suews convert -f <release tag>'" in message
    assert "from_ver=" in message and "from_version=" in message

    runner = CliRunner()
    assert "--from" in runner.invoke(cli, ["convert", "--help"]).output
    migrate_help = runner.invoke(cli, ["schema", "migrate", "--help"]).output
    assert "-f" in migrate_help and "--from" in migrate_help

    result = runner.invoke(cli, ["schema", "migrate", "--dry-run", str(source)])
    assert result.exit_code == 1
    assert "'suews convert -f <release tag>'" in result.output
    assert "--from" in result.output
    retry = runner.invoke(cli, ["schema", "migrate", "-f", "2025.10.15", "--dry-run", str(source)])
    assert retry.exit_code == 0, retry.output
    assert not source.with_suffix(".migrated.yml").exists()


def test_exported_schema_validates_sample_and_preserves_metadata(
    cli_runner: CliRunner, tmp_path: Path, sample_yaml_path: Path
) -> None:
    """Export a usable JSON Schema and retain metadata for older schemas too."""
    output = tmp_path / "schema.json"
    result = cli_runner.invoke(cli, ["schema", "export", "-o", str(output)])
    assert result.exit_code == 0, result.output
    exported = json.loads(output.read_text(encoding="utf-8"))
    sample = yaml.safe_load(sample_yaml_path.read_text(encoding="utf-8"))

    jsonschema.validate(sample, exported)
    sample["model"]["control"]["tstep"] = "abc"
    with pytest.raises(jsonschema.ValidationError) as caught:
        jsonschema.validate(sample, exported)
    assert list(caught.value.path) == ["model", "control", "tstep"]

    older_version = "2026.5"
    internal = generate_json_schema(older_version, include_internal=True)
    jsonschema.Draft202012Validator.check_schema(internal)
    for schema, version in (
        (exported, CURRENT_SCHEMA_VERSION),
        (internal, older_version),
    ):
        metadata = json.loads(schema["$comment"])
        assert metadata.keys() == {"generator", "suews_version", "schema_version"}
        assert metadata["schema_version"] == schema["version"] == version


def test_dev29_minimal_example_validates_with_suews_config():
    """The current JSON Schema minimal example must load through SUEWSConfig (gh#2856)."""
    schema = generate_json_schema(CURRENT_SCHEMA_VERSION)
    example = schema["examples"][0]
    config = SUEWSConfig.from_dict(example)
    assert config.schema_version == CURRENT_SCHEMA_VERSION


def test_historical_dev16_schema_restores_day_of_year_limits():
    """Published 2026.6.dev16 JSON Schema keeps daylight saving within days 1 to 366."""
    dev16_emissions = generate_json_schema("2026.6.dev16")["$defs"][
        "AnthropogenicEmissions"
    ]
    for name in ("startdls", "enddls"):
        written = dev16_emissions["properties"][name]["anyOf"][0]
        assert (written["ge"], written["le"]) == (1, 366)


@pytest.mark.parametrize("include_internal", [False, True])
def test_an_older_schema_does_not_ask_for_what_came_later(include_internal):
    """Each of three rules on water is written into the schema from its version on."""
    asked = {}
    for version in (f"2026.6.dev{number}" for number in range(11, 16)):
        schema = generate_json_schema(version, include_internal=include_internal)
        assert schema["version"] == schema["examples"][0]["schema_version"] == version
        defs = schema["$defs"]
        fraction = defs["WaterDistribution"]["properties"]["to_runoff"]
        drainage = defs["StorageDrainParams"]["properties"]
        asked[version] = (
            "sfr > 0" in fraction["description"],
            "not" in defs["InitialStates"],
            "Required and finite" in drainage["drain_coef_1"]["description"],
            "Required and finite" in drainage["drain_coef_2"]["description"],
        )
    assert asked == {
        "2026.6.dev11": (False, False, False, False),
        "2026.6.dev12": (True, False, False, False),
        "2026.6.dev13": (True, True, False, False),
        "2026.6.dev14": (True, True, False, False),
        "2026.6.dev15": (True, True, True, True),
    }


def test_historical_dev28_schema_restores_site_scalar_defaults():
    """Published 2026.6.dev28 JSON Schema restores pre-dev29 defaults and non-null types."""
    dev28_props = generate_json_schema("2026.6.dev28")["$defs"]["SiteProperties"][
        "properties"
    ]
    dev29_props = generate_json_schema("2026.6.dev29")["$defs"]["SiteProperties"][
        "properties"
    ]
    expected_dev28_defaults = {
        "lat": 51.5,
        "lng": -0.13,
        "alt": 40.0,
        "timezone": 0.0,
        "surfacearea": 10000.0,
        "z": 10.0,
        "z0m_in": 1.0,
        "zdm_in": 5.0,
        "pipecapacity": 100.0,
        "runofftowater": 0.0,
    }
    for name, expected_default in expected_dev28_defaults.items():
        field28 = dev28_props[name]
        assert field28["default"] == expected_default
        assert {"type": "null"} not in field28.get("anyOf", [])

        field29 = dev29_props[name]
        assert field29["default"] is None
        assert {"type": "null"} in field29.get("anyOf", [])
