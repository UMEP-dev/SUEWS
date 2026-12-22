"""
Schema Migration Framework for SUEWS YAML Configurations

This module provides tools for migrating YAML configurations between
different schema versions. It includes automatic detection, migration
handlers, and validation.
"""

from functools import partial
from importlib import import_module
import logging
from pathlib import Path
from typing import Any, Callable, Dict, Optional
import warnings

from packaging.version import InvalidVersion, Version
import yaml

from .frozen_schema import _is_unquoted_number, plain_mapping_data
from supy.data_model.core._yaml_io import load_user_yaml
from .version import CURRENT_SCHEMA_VERSION, SCHEMA_VERSIONS

logger = logging.getLogger(__name__)


def get_older_target_warning(
    to_version: str, current_version: str = CURRENT_SCHEMA_VERSION
) -> str | None:
    """Return a warning message when ``to_version`` is older than ``current_version``.

    Parameters
    ----------
    to_version : str
        Requested target schema version.
    current_version : str, optional
        Current installed schema version, by default ``CURRENT_SCHEMA_VERSION``.

    Returns
    -------
    str | None
        Warning text if ``to_version`` parses as strictly older than
        ``current_version``, otherwise ``None``.
    """
    if to_version == current_version:
        return None
    try:
        is_older = Version(to_version) < Version(current_version)
    except (InvalidVersion, TypeError):
        return None
    if not is_older:
        return None
    return (
        f"Target schema version '{to_version}' is older than the current installed "
        f"schema '{current_version}'. The migrated configuration uses a historical "
        "schema and may fail current validation or engine load; omit to_version "
        "(or --target-version in the CLI) to migrate to the current schema."
    )


def _unquoted_label_hint(label: int | float) -> str:
    """Explain that an unquoted ``schema_version`` was read as a number.

    YAML drops a trailing zero from an unquoted label (``2025.10`` reads as
    ``2025.1``), so the number may not name the schema the user wrote.
    """
    return (
        ". The file's schema_version is written without quotes, so YAML read "
        f"it as the number {label!r}, which may not be the label you wrote "
        "(an unquoted 2025.10 reads as 2025.1). Put the label in quotes, for "
        'example schema_version: "2025.12", and run the command again.'
    )


class SchemaMigrator:
    """
    Handle schema version migrations for SUEWS configurations.

    This class provides methods to detect schema versions and migrate
    configurations between different schema versions.
    """

    def __init__(self):
        """Initialize the migrator with available migration handlers."""
        # Map of migration paths: {(from_version, to_version): handler_function}
        self.migration_handlers: Dict[tuple, Callable] = {
            # Example future migrations:
            ("0.0", "0.1"): self._migrate_0_0_to_0_1,
            # ("1.0", "1.1"): self._migrate_1_0_to_1_1,
            # ("1.1", "2.0"): self._migrate_1_1_to_2_0,
        }

        # Pull in handlers from the YAML-upgrade registry so the migrator
        # knows about every structural (from, to) pair covered by the CLI.
        # Imported lazily to avoid a circular import at module load time;
        # only ImportError is swallowed (e.g. during a partial import chain
        # while the data_model package is still being built), so a genuine
        # registration bug surfaces instead of silently emptying the table.
        try:
            from ...util.converter.yaml_upgrade import register_with_migrator
        except ImportError:
            pass
        else:
            register_with_migrator(self)

    def auto_detect_version(self, config_dict: Dict[str, Any]) -> str:
        """
        Automatically detect the schema version from configuration structure.

        Args:
            config_dict: Configuration dictionary from YAML

        Returns:
            Schema lineage string suitable for passing back to ``migrate``.
        """
        config_dict = plain_mapping_data(config_dict)
        return self.resolve_source(config_dict)

    def resolve_source(self, config: dict, from_version: str | None = None) -> str:
        """Resolve writer labels with content and honour this instance's routes."""
        # Defer the converter import because its registry imports SchemaMigrator.
        upgrade = import_module("...util.converter.yaml_upgrade", __package__)
        source = upgrade.resolve_document_schema(config, from_version, _migrator=self)
        return upgrade._migration_endpoint(source, self)

    def resolve_target(self, to_version: str) -> str:
        """Resolve a target release or development label without writer inference."""
        upgrade = import_module("...util.converter.yaml_upgrade", __package__)
        return upgrade._migration_endpoint(to_version, self)

    def migrate(
        self,
        config_dict: Dict[str, Any],
        from_version: Optional[str] = None,
        to_version: str = CURRENT_SCHEMA_VERSION,
        *,
        migration_context=None,
    ) -> Dict[str, Any]:
        """
        Migrate a configuration from one schema version to another.

        Args:
            config_dict: Configuration dictionary to migrate
            from_version: Source schema version (auto-detected if None)
            to_version: Target schema version (default: current)

        Returns:
            Migrated configuration dictionary

        Raises:
            ValueError: If migration path is not available
        """
        from ...util.converter.yaml_upgrade import (  # ruff: ignore[import-outside-top-level]
            YamlUpgradeError,
            _detached,
            _migrate_resolved_document,
        )

        # Preserve the converter's graph errors before copying any proxy.
        config = _detached(config_dict)
        if not isinstance(config, dict):
            raise YamlUpgradeError("root must be a mapping")
        if (from_version is not None and not isinstance(from_version, str)) or not isinstance(
            to_version, str
        ):
            raise YamlUpgradeError("schema_version overrides must be strings")

        from_version = self.resolve_source(config, from_version)
        to_version = self.resolve_target(to_version)
        older_warning = get_older_target_warning(to_version)

        # No migration needed if versions match: the document is still
        # checked (one spelling per field) and given the current raw checks.
        if from_version == to_version:
            config = _migrate_resolved_document(
                config,
                from_version,
                to_version,
                steps=[((from_version, to_version), self._raw_checks(to_version))],
                _migrator=self,
                migration_context=migration_context,
            )
            logger.info(f"Configuration already at schema version {to_version}")
            if older_warning is not None:
                warnings.warn(older_warning, UserWarning, stacklevel=2)
            return config

        if from_version == "0.0" and to_version == CURRENT_SCHEMA_VERSION:
            return _migrate_resolved_document(
                config, from_version, to_version, _migrator=self, migration_context=migration_context
            )

        # Find migration path
        migration_path = self._find_migration_path(from_version, to_version)
        if not migration_path:
            message = f"No migration path available from schema {from_version} to {to_version}"
            raw_label = config.get("schema_version")
            if _is_unquoted_number(raw_label) and str(raw_label) == str(from_version):
                message += _unquoted_label_hint(raw_label)
            raise ValueError(message)

        # Apply migrations in sequence; a hop without a registered handler
        # takes the generic migration.
        steps = []
        current_version = from_version
        for next_version in migration_path:
            handler = self.migration_handlers.get((current_version, next_version))
            if handler is None:
                handler = partial(
                    self._generic_migration,
                    from_version=current_version,
                    to_version=next_version,
                )
            steps.append(((current_version, next_version), handler))
            current_version = next_version

        config = _migrate_resolved_document(
            config,
            from_version,
            to_version,
            steps=steps,
            _migrator=self,
            migration_context=migration_context,
            log=lambda step: logger.info(f"Migrating {step}"),
        )

        if older_warning is not None:
            warnings.warn(older_warning, UserWarning, stacklevel=2)

        return config

    def _raw_checks(self, to_version: str) -> Callable[[Dict[str, Any]], Dict[str, Any]]:
        """Return the same-version raw validation/normalisation step for *to_version*."""
        to_version = self.resolve_target(to_version)
        if to_version not in SCHEMA_VERSIONS:
            return lambda cfg: cfg

        from ...util.converter.yaml_upgrade import (  # noqa: PLC0415
            _advise_land_cover_and_dst_policy,
            _check_and_normalise_integer_doys,
            _check_and_normalise_ten_minute_profile_keys,
            _drop_narp_trans_site,
            _drop_stebbs_parameters,
            _migrate_day_night_hourly_profiles,
            _name_option_codes,
            _strip_non_owning_vertical_layer_optical_keys,
            validate_active_soil_depth_raw,
            validate_vegetation_sdd_raw,
        )

        target_ver = Version(to_version)

        def raw_checks(cfg: Dict[str, Any]) -> Dict[str, Any]:
            if target_ver >= Version("2026.6.dev11"):
                validate_active_soil_depth_raw(cfg)
            if target_ver >= Version("2026.6.dev16"):
                validate_vegetation_sdd_raw(cfg)
            if target_ver >= Version("2026.6.dev17"):
                cfg = _check_and_normalise_integer_doys(cfg)
            if target_ver >= Version("2026.6.dev20"):
                cfg = _check_and_normalise_ten_minute_profile_keys(cfg)
            if target_ver >= Version("2026.6.dev21"):
                cfg = _advise_land_cover_and_dst_policy(cfg)
            if target_ver >= Version("2026.6.dev22"):
                cfg = _strip_non_owning_vertical_layer_optical_keys(cfg)
            if target_ver >= Version("2026.6.dev24"):
                cfg = _migrate_day_night_hourly_profiles(cfg)
            if target_ver >= Version("2026.6.dev26"):
                cfg = _drop_narp_trans_site(cfg)
            if target_ver >= Version("2026.6.dev28"):
                cfg = _drop_stebbs_parameters(cfg)
            if target_ver >= Version("2026.6.dev33"):
                _name_option_codes(cfg)
            return cfg

        return raw_checks

    def _find_migration_path(
        self, from_version: str, to_version: str
    ) -> Optional[list]:
        """
        Find the migration path between two schema versions.

        Args:
            from_version: Starting version
            to_version: Target version

        Returns:
            List of intermediate versions, or None if no path exists
        """
        # Prefer a directly-registered handler. The CalVer schema labels
        # (`2025.12`, `2026.1`, `2026.4`) are not contiguous integers, so the
        # generic parse-and-enumerate fallback below invents synthetic hops
        # like `2026.0` / `2026.2` / `2026.3` that no registered handler
        # matches — those runs silently fell through to `_generic_migration`
        # and stamped the new schema label without applying the real renames
        # or drops. Checking the handler table first keeps registered edges
        # authoritative and reserves the numeric fallback for legacy
        # pre-release hops (e.g. `0.0 -> 0.1`) that still use that shape.
        if (from_version, to_version) in self.migration_handlers:
            return [to_version]

        # Parse versions for the numeric-fallback path.
        try:
            from_major, from_minor = self._parse_version(from_version)
            to_major, to_minor = self._parse_version(to_version)
        except ValueError:
            return None

        path = []

        # Handle special case of pre-0.1 versions
        if from_version == "0.9":
            path.append("0.1")
            from_major, from_minor = 0, 1

        # If major versions differ, need breaking change migration
        if from_major < to_major:
            # Add intermediate major versions
            for major in range(from_major + 1, to_major + 1):
                path.append(f"{major}.0")
        elif from_major == to_major and from_minor < to_minor:
            # Add intermediate minor versions
            for minor in range(from_minor + 1, to_minor + 1):
                path.append(f"{from_major}.{minor}")

        if not path:
            return None

        # Reject any synthetic path that contains a hop without a
        # registered handler. The numeric fallback above can invent
        # non-existent CalVer labels (e.g. `2025.12 -> 2026.1` walks
        # through the imaginary `2026.0`), and without this guard the
        # unregistered hop silently drops through to `_generic_migration`
        # — which just stamps `schema_version` without applying any
        # rename or drop. That would hand the caller a "migrated" config
        # that still carries the old field names.
        current = from_version
        for next_version in path:
            if (current, next_version) not in self.migration_handlers:
                return None
            current = next_version
        return path

    def _parse_version(self, version: str) -> tuple:
        """Parse version string into major and minor components."""
        if version == "0.9":  # Special case for pre-release
            return (0, 9)

        parts = version.split(".")
        major = int(parts[0])
        minor = int(parts[1]) if len(parts) > 1 else 0
        return (major, minor)

    def _generic_migration(
        self, config: Dict[str, Any], from_version: str, to_version: str
    ) -> Dict[str, Any]:
        """
        Generic migration for compatible versions.

        This handles minor version bumps that don't require specific migrations.
        """
        # For backward-compatible changes, just update the version
        logger.info(f"Applying generic migration from {from_version} to {to_version}")
        return config

    # Example migration handlers (to be implemented as schema evolves)

    def _migrate_0_0_to_0_1(self, config: Dict[str, Any]) -> Dict[str, Any]:
        """
        Migrate from dual-version system (0.0) to single schema_version (0.1).

        This handles configurations from the previous implementation that had
        both 'version' and 'config_version' fields.
        """
        # The migration steps have already consumed the legacy metadata.
        # Add new schema_version field
        config["schema_version"] = "0.1"

        logger.info("Migrated from dual-version system to schema version 0.1")
        return config

    # Future migration examples:
    # def _migrate_0_1_to_1_0(self, config: Dict[str, Any]) -> Dict[str, Any]:
    #     """Migrate from schema 0.1 to 1.0 (example)."""
    #     # Add new optional field with default value
    #     if "model" in config and "new_field" not in config["model"]:
    #         config["model"]["new_field"] = "default_value"
    #     return config

    # def _migrate_1_1_to_2_0(self, config: Dict[str, Any]) -> Dict[str, Any]:
    #     """Migrate from schema 1.1 to 2.0 (breaking change example)."""
    #     # Rename field
    #     if "old_field_name" in config:
    #         config["new_field_name"] = config.pop("old_field_name")
    #     # Restructure data
    #     if "flat_structure" in config:
    #         config["nested"] = {"structure": config.pop("flat_structure")}
    #     return config


def migrate_config_file(
    input_path: str,
    output_path: Optional[str] = None,
    to_version: str = CURRENT_SCHEMA_VERSION,
    *,
    from_version: str | None = None,
    migration_context=None,
) -> None:
    """
    Migrate a YAML configuration file to a different schema version.

    Args:
        input_path: Path to input YAML file
        output_path: Destination (defaults to a sibling .migrated.yml file)
        to_version: Target schema version
        from_version: Optional source release or schema override
    """
    input_file = Path(input_path)
    if not input_file.exists():
        raise FileNotFoundError(f"Input file not found: {input_path}")

    # Bound the graph here. SchemaMigrator detaches it before dispatch.
    from ...util.converter.yaml_upgrade import _protect_input, load_yaml_bounded  # noqa: PLC0415

    output_file = Path(output_path) if output_path is not None else input_file.with_suffix(".migrated.yml")
    _protect_input(input_file, output_file)
    if output_path is None and output_file.exists():
        raise FileExistsError(f"Default migration output already exists: {output_file}; pass output_path explicitly to overwrite.")

    with open(input_file, "r", encoding="utf-8") as f:
        config = load_yaml_bounded(f)

    # Migrate
    migrator = SchemaMigrator()
    migrated = migrator.migrate(
        config, from_version=from_version, to_version=to_version, migration_context=migration_context
    )

    # Save
    with open(output_file, "x" if output_path is None else "w", encoding="utf-8") as f:
        yaml.dump(migrated, f, default_flow_style=False, sort_keys=False)

    logger.info(f"Migrated configuration saved to {output_file}")


_UNSET = object()


def check_migration_needed(
    config_path: str, *, from_version: str | None = None, _parsed_config: Any = _UNSET
) -> bool:
    """
    Check if a configuration file needs migration.

    Args:
        config_path: Path to YAML configuration file
        from_version: Optional source release or schema override
        _parsed_config: Optional pre-parsed YAML document from the same file
            (internal fast path for callers that already loaded ``config_path``
            via ``load_user_yaml``).

    Returns:
        True if migration is needed, False otherwise
    """
    if _parsed_config is _UNSET:
        with open(config_path, "r", encoding="utf-8") as f:
            config = load_user_yaml(f)
    else:
        config = _parsed_config

    migrator = SchemaMigrator()
    detected_version = migrator.resolve_source(config, from_version)

    return detected_version != CURRENT_SCHEMA_VERSION
