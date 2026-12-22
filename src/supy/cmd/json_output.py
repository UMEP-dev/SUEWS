"""Standardized JSON output format for CI/CMD integration.

This module provides consistent JSON output structures for all SUEWS CLI commands,
designed for easy parsing by CI tools and command-line utilities.
"""

from pathlib import Path
from typing import Any, Dict, Optional
from enum import Enum


class ErrorCode(Enum):
    """Machine-readable error codes for CI integration."""

    # Validation errors (1000-1999)
    VALIDATION_FAILED = 1001
    MISSING_REQUIRED_FIELD = 1002
    INVALID_VALUE = 1003
    TYPE_ERROR = 1004
    PHYSICS_INCOMPATIBLE = 1005
    SCIENTIFIC_INVALID = 1006

    # File errors (2000-2999)
    FILE_NOT_FOUND = 2001
    FILE_READ_ERROR = 2002
    FILE_WRITE_ERROR = 2003
    INVALID_YAML = 2004

    # Processing errors (3000-3999)
    PROCESSING_ERROR = 3004

    # Schema errors (4000-4999)
    SCHEMA_VERSION_MISMATCH = 4001
    MIGRATION_FAILED = 4002
    SCHEMA_NOT_FOUND = 4003


class ValidationError:
    """Structured validation error with code, location, and details."""

    def __init__(
        self,
        code: ErrorCode,
        message: str,
        field: Optional[str] = None,
        location: Optional[str] = None,
        details: Optional[Dict[str, Any]] = None,
    ):
        self.code = code
        self.message = message
        self.field = field
        self.location = location
        self.details = details or {}

    def to_dict(self) -> Dict[str, Any]:
        """Convert to dictionary for JSON serialization."""
        result = {
            "code": self.code.value,
            "code_name": self.code.name,
            "severity": "ERROR",
            "path": self.field or self.location,
            "site_gridid": None,
            "message": self.message,
            "suggested_value": self.details.get("suggested_value"),
            "source": self.details.get("source", "suews-validate"),
        }
        if self.field:
            result["field"] = self.field
        if self.location:
            result["location"] = self.location
        if self.details:
            result["details"] = self.details
        return result
