"""
SUEWS Configuration Schema Management Module

This module consolidates all schema-related functionality:
- Version management
- Migration between versions
- Schema publishing to JSON
- Utilities for updating schemas

This provides a single, cohesive interface for schema operations.
"""

# Core version management
from .version import (
    CURRENT_SCHEMA_VERSION,
    SCHEMA_VERSIONS,
    is_schema_compatible,
    get_schema_compatibility_message,
    validate_schema_version,
)

# Migration functionality
from .migration import (
    SchemaMigrator,
    migrate_config_file,
)

from typing import TYPE_CHECKING

if TYPE_CHECKING:
    # Static analysers see the lazily loaded exports with their signatures.
    from .exporter import export_schema
    from .publisher import (
        create_schema_bundle,
        generate_json_schema,
        save_schema,
        validate_config_against_schema,
    )
    from .updater import increment_schema_version, update_yaml_schema_version

# The updater, publisher and exporter submodules are loaded on first use
# (PEP 562) rather than here. Each is runnable as ``python -m
# supy.data_model.configuration.<module>``; importing them while the package
# loads put them in ``sys.modules`` before ``runpy`` executed them, which
# raised a ``RuntimeWarning`` on every such run (gh#2556).
_LAZY_EXPORTS = {
    "increment_schema_version": "updater",
    "update_yaml_schema_version": "updater",
    "generate_json_schema": "publisher",
    "save_schema": "publisher",
    "create_schema_bundle": "publisher",
    "validate_config_against_schema": "publisher",
    "export_schema": "exporter",
}


def __getattr__(name: str) -> object:
    module_name = _LAZY_EXPORTS.get(name)
    if module_name is None:
        raise AttributeError(f"module {__name__!r} has no attribute {name!r}")
    from importlib import import_module

    value = getattr(import_module(f".{module_name}", __name__), name)
    globals()[name] = value
    return value


def __dir__() -> list[str]:
    return sorted(set(globals()) | set(_LAZY_EXPORTS))


__all__ = [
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
]
