#!/usr/bin/env python3
"""
SUEWS Configuration Validator

A user-friendly CLI tool for validating SUEWS YAML configurations.
"""

import click
import yaml
import sys
import os
from contextlib import nullcontext as _nullcontext, redirect_stdout
import io
import logging
from pathlib import Path
from typing import Any, List, Optional
import json
import jsonschema
from rich import box
from rich.console import Console
from rich.table import Table
from rich.text import Text

from ..data_model.validation.pipeline.report_writer import (
    sync_text_report_stopping_phase,
)

# Import the new JSON output formatter
try:
    from .json_output import JSONOutput, ErrorCode, ValidationError
except ImportError:
    # Fallback if module not available
    JSONOutput = None
    ErrorCode = None
    ValidationError = None

# Canonical SUEWS CLI JSON envelope (gh#1360 / gh#1368).
from ..data_model.validation.problem_codes import INTERNAL_ERROR
from .json_envelope import Envelope, _now_iso, silent_supy_logger

# Orchestrated YAML processor helpers
try:
    from ..data_model.validation.pipeline.orchestrator import (
        validate_input_file as _processor_validate_input_file,
        create_final_user_files as _processor_create_final_user_files,
        copy_report_with_json as _processor_copy_report_with_json,
        move_report_with_json as _processor_move_report_with_json,
        unlink_report_with_json as _processor_unlink_report_with_json,
    )
except Exception:
    _processor_validate_input_file = None
    _processor_create_final_user_files = None
    _processor_copy_report_with_json = None
    _processor_move_report_with_json = None
    _processor_unlink_report_with_json = None

# Import from supy modules
try:
    from ..data_model.core._yaml_io import GraphError, load_user_yaml
    from ..data_model.core.physics_families import flatten_physics_in_config
    from ..data_model.core.physics_orthogonal import SpellingClashError
    from ..data_model.configuration.version import CURRENT_SCHEMA_VERSION
    from ..data_model.configuration.publisher import generate_json_schema
except ImportError:
    # Fallback for direct script execution
    import sys

    sys.path.append(str(Path(__file__).parent.parent.parent))
    from supy.data_model.core._yaml_io import GraphError, load_user_yaml
    from supy.data_model.core.physics_families import flatten_physics_in_config
    from supy.data_model.core.physics_orthogonal import SpellingClashError
    from supy.data_model.configuration.version import CURRENT_SCHEMA_VERSION
    from supy.data_model.configuration.publisher import generate_json_schema

console = Console()


def _console_text(value: str, style: str = "") -> Text:
    """Keep user text literal, escaping every non-ASCII character as ``\\uXXXX``.

    Validator output is ASCII-only (0x00..0x7F) whatever the stream encoding.
    """
    return Text(value.encode("ascii", errors="backslashreplace").decode("ascii"), style=style)


def _status_text(message: str, ok: bool) -> Text:
    marker = "[OK]" if ok else "[X]"
    return _console_text(f"{marker} {message}", "green" if ok else "red")


def _required_error_problem(error, *, parent_path: tuple[str, ...] = ()) -> str:
    """Name the problem of a schema ``required`` error by the field's read condition.

    The missing key is the first required property the instance lacks; its
    path is the error's path with that key appended (gh#2870).
    """
    from ..data_model.validation.problem_codes import FIELD_MISSING  # ruff: ignore[import-outside-top-level]
    from ..data_model.validation.read_conditions import absent_field_code  # ruff: ignore[import-outside-top-level]

    instance = error.instance if isinstance(error.instance, dict) else {}
    required = error.validator_value if error.validator == "required" else ()
    absent = [key for key in required or () if key not in instance]
    if not absent:
        return FIELD_MISSING
    path = ".".join([*parent_path, *(str(part) for part in error.path), str(absent[0])])
    return absent_field_code(path, unresolved=FIELD_MISSING)


def _enum_instance_is_compatible(
    instance, allowed, *, is_physics: bool
) -> bool:
    """Whether *instance* has a type that could plausibly name one of *allowed*."""
    if isinstance(instance, bool):
        return any(isinstance(v, bool) for v in allowed)
    if isinstance(instance, int):
        return any(
            (isinstance(v, int) and not isinstance(v, bool)) or isinstance(v, float)
            for v in allowed
        )
    if isinstance(instance, float):
        if any(isinstance(v, float) for v in allowed):
            return True
        return instance.is_integer() and any(
            isinstance(v, int) and not isinstance(v, bool) for v in allowed
        )
    if isinstance(instance, str):
        return is_physics or any(isinstance(v, str) for v in allowed)
    return False


def _older_schema_error_problem(error, *, parent_path: tuple[str, ...] = ()) -> str:
    """Name the problem of a saved-schema ``jsonschema`` error by keyword (gh#2870)."""
    parts = parent_path + tuple(str(part) for part in error.path)
    validator = error.validator
    if validator == "required":
        return _required_error_problem(error, parent_path=parent_path)
    if validator == "type":
        if error.instance is None and parts:
            from ..data_model.validation.problem_codes import FIELD_MISSING  # ruff: ignore[import-outside-top-level]
            from ..data_model.validation.read_conditions import absent_field_code  # ruff: ignore[import-outside-top-level]

            return absent_field_code(".".join(parts), unresolved=FIELD_MISSING)
        return "value.wrong_type"
    if validator == "additionalProperties":
        return "field.unknown"
    if validator in {
        "minimum",
        "maximum",
        "exclusiveMinimum",
        "exclusiveMaximum",
        "minItems",
        "maxItems",
        "minLength",
        "maxLength",
    }:
        return "value.out_of_range"
    if validator in {"enum", "const"}:
        if error.instance is None and parts:
            from ..data_model.validation.problem_codes import FIELD_MISSING  # ruff: ignore[import-outside-top-level]
            from ..data_model.validation.read_conditions import absent_field_code  # ruff: ignore[import-outside-top-level]

            return absent_field_code(".".join(parts), unresolved=FIELD_MISSING)
        allowed = (
            error.validator_value if validator == "enum" else (error.validator_value,)
        )
        is_physics = len(parts) >= 2 and parts[0] == "model" and parts[1] == "physics"
        if not _enum_instance_is_compatible(
            error.instance, allowed, is_physics=is_physics
        ):
            return "value.wrong_type"
        if is_physics:
            return "scheme.unknown_name"
        return "value.not_allowed"
    if validator in {"anyOf", "oneOf"}:
        if error.instance is None and parts:
            from ..data_model.validation.problem_codes import FIELD_MISSING  # ruff: ignore[import-outside-top-level]
            from ..data_model.validation.read_conditions import absent_field_code  # ruff: ignore[import-outside-top-level]

            return absent_field_code(".".join(parts), unresolved=FIELD_MISSING)
        context = list(getattr(error, "context", ()) or ())
        if isinstance(error.instance, dict):
            for kw in ("additionalProperties", "required"):
                for sub in context:
                    if sub.validator == kw:
                        return _older_schema_error_problem(sub, parent_path=parts)
            # Descend into branches that matched the mapping shape and failed on
            # a nested child (for example RefValue ``value``).
            for sub in context:
                if sub.path:
                    return _older_schema_error_problem(sub, parent_path=parts)
        for kw in (
            "enum",
            "const",
            "minimum",
            "maximum",
            "exclusiveMinimum",
            "exclusiveMaximum",
            "minItems",
            "maxItems",
            "minLength",
            "maxLength",
            "anyOf",
            "oneOf",
        ):
            for sub in context:
                if sub.validator == kw:
                    return _older_schema_error_problem(sub, parent_path=parts)
        sub_validators = {sub.validator for sub in context}
        if sub_validators and sub_validators <= {"type"}:
            return "value.wrong_type"
    return "value.invalid"


def _older_schema_errors(file_path: Path, schema: dict) -> list:
    """Check *file_path* against an explicitly older saved JSON Schema.

    This is a structural check of the file as written, not the engine's
    verdict: the engine reads only the current schema.
    """
    # Phase 1: file admission (existence, extension, full UTF-8 read)
    try:
        if _processor_validate_input_file is not None:
            entry_text: list[str] = []
            try:
                _processor_validate_input_file(str(file_path), text_out=entry_text)
            except ValueError as e:
                return [
                    ValidationError(
                        code=ErrorCode.FILE_READ_ERROR,
                        message=str(e),
                        location=str(file_path),
                        details={
                            "issue_code": "document.unreadable",
                            "rule_id": "read_error",
                        },
                    )
                ]
            text = entry_text[0]
        else:
            if not file_path.exists():
                raise FileNotFoundError(f"Input file not found: {file_path}")
            if not str(file_path).lower().endswith((".yml", ".yaml")):
                return [
                    ValidationError(
                        code=ErrorCode.FILE_READ_ERROR,
                        message=f"Input file must be a YAML file (.yml or .yaml): {file_path}",
                        location=str(file_path),
                        details={
                            "issue_code": "document.unreadable",
                            "rule_id": "read_error",
                        },
                    )
                ]
            text = file_path.read_text(encoding="utf-8")
    except FileNotFoundError:
        return [
            ValidationError(
                code=ErrorCode.FILE_NOT_FOUND,
                message=f"File not found: {file_path}",
                location=str(file_path),
                details={
                    "issue_code": "document.not_found",
                    "rule_id": "file_not_found",
                },
            )
        ]
    except (OSError, UnicodeDecodeError) as e:
        return [
            ValidationError(
                code=ErrorCode.FILE_READ_ERROR,
                message=str(e),
                location=str(file_path),
                details={
                    "issue_code": "document.unreadable",
                    "rule_id": "read_error",
                },
            )
        ]

    # Phase 2: YAML parsing and graph admission
    try:
        config = load_user_yaml(text)
    except yaml.YAMLError as e:
        return [
            ValidationError(
                code=ErrorCode.INVALID_YAML,
                message=str(e),
                field=getattr(e, "path", None),
                location=str(file_path),
                details={
                    "issue_code": "document.yaml_syntax",
                    "rule_id": "yaml_parse_error",
                },
            )
        ]
    except GraphError as exc:
        return [
            ValidationError(
                code=ErrorCode.VALIDATION_FAILED,
                message=str(exc),
                field=None,
                location=str(file_path),
                details={
                    "issue_code": "document.invalid",
                    "rule_id": "invalid_document",
                },
            )
        ]
    except ValueError as e:
        return [
            ValidationError(
                code=ErrorCode.INVALID_YAML,
                message=str(e),
                field=None,
                location=str(file_path),
                details={
                    "issue_code": "document.yaml_syntax",
                    "rule_id": "yaml_parse_error",
                },
            )
        ]
    except Exception as e:
        # Any other loader failure (for example an escape such as
        # "\UFFFFFFFF" raising OverflowError) is the validator's own failure,
        # reported as the current-schema route reports it, never a crash.
        return [
            ValidationError(
                code=ErrorCode.PROCESSING_ERROR,
                message=str(e),
                location=str(file_path),
                details={
                    "issue_code": INTERNAL_ERROR,
                    "rule_id": "older_schema_validation",
                },
            )
        ]

    # Phase 3: physics spelling flattening and saved JSON Schema evaluation
    errors: List = []
    try:
        try:
            flatten_physics_in_config(config)
        except SpellingClashError as e:
            prefix = (
                "model.physics.stebbs"
                if e.class_name == "StebbsPhysics"
                else "model.physics"
            )
            return [
                ValidationError(
                    code=ErrorCode.INVALID_VALUE,
                    message=str(e),
                    field=f"{prefix}.{e.remove}" if e.remove else prefix,
                    location=str(file_path),
                    details={
                        "issue_code": "field.spelling_clash",
                        "rule_id": "spelling_clash",
                    },
                )
            ]
        validator = jsonschema.Draft7Validator(schema)
        for error in validator.iter_errors(config):
            path = " -> ".join(str(p) for p in error.path) if error.path else None
            # Both the problem code and integer envelope code follow from the
            # failing keyword, not from the message text (gh#2870, gh#2874).
            problem = _older_schema_error_problem(error)
            code = _resolve_error_code(problem, "older_schema_validation")
            errors.append(
                ValidationError(
                    code=code,
                    message=error.message,
                    field=path,
                    location=str(file_path),
                    details={
                        "issue_code": problem,
                        "rule_id": "older_schema_validation",
                    },
                )
            )
    except Exception as e:
        errors.append(
            ValidationError(
                code=ErrorCode.PROCESSING_ERROR,
                message=str(e),
                location=str(file_path),
                details={
                    "issue_code": INTERNAL_ERROR,
                    "rule_id": "older_schema_validation",
                },
            )
        )
    return errors


# Canonical mapping from registered ``PROBLEM_CODES`` to integer ``ErrorCode``
# names for every ``suews validate --format json`` envelope (gh#2874).
# Codes not listed here are named in
# ``_PROBLEM_CODES_DEFAULT_VALIDATION_FAILED`` and carry ``VALIDATION_FAILED``.
_PROBLEM_CODE_ENVELOPE_ERRORS: dict[str, str] = {
    "document.not_found": "FILE_NOT_FOUND",
    "document.unreadable": "FILE_READ_ERROR",
    "document.yaml_syntax": "INVALID_YAML",
    "document.not_mapping": "INVALID_YAML",
    "document.invalid": "VALIDATION_FAILED",
    "document.schema_unsupported": "SCHEMA_VERSION_MISMATCH",
    "document.schema_older": "SCHEMA_VERSION_MISMATCH",
    "document.normalisation_failed": "MIGRATION_FAILED",
    "field.missing": "MISSING_REQUIRED_FIELD",
    "field.needed_by_scheme": "MISSING_REQUIRED_FIELD",
    "value.wrong_type": "TYPE_ERROR",
    "value.invalid": "INVALID_VALUE",
    "value.not_allowed": "INVALID_VALUE",
    "value.not_finite": "INVALID_VALUE",
    "value.out_of_range": "INVALID_VALUE",
    "value.wrong_order": "INVALID_VALUE",
    "field.unknown": "INVALID_VALUE",
    "field.legacy_name": "INVALID_VALUE",
    "field.spelling_clash": "INVALID_VALUE",
    "scheme.unknown_name": "INVALID_VALUE",
    "scheme.incompatible": "PHYSICS_INCOMPATIBLE",
    "scheme.experimental": "PHYSICS_INCOMPATIBLE",
    "scheme.section_empty": "PHYSICS_INCOMPATIBLE",
    "validator.cleanup_warning": "FILE_WRITE_ERROR",
    "validator.init_failed": "PROCESSING_ERROR",
    "validator.rule_failed": "PROCESSING_ERROR",
    "validator.internal_error": "PROCESSING_ERROR",
}
# Registered problem codes that deliberately carry ``VALIDATION_FAILED``
# (1001): advisory, rule-specific or summary codes with no more specific
# ``ErrorCode``. Every key of ``PROBLEM_CODES`` sits in exactly one of this
# set and ``_PROBLEM_CODE_ENVELOPE_ERRORS``; a contract test fails when a new
# problem code is registered without choosing one (gh#2874).
_PROBLEM_CODES_DEFAULT_VALIDATION_FAILED: frozenset[str] = frozenset({
        "building.facet_radiation_sum",
        "building.same_value_archetype_differs",
        "building.same_value_layers_differ",
        "building.same_value_no_layers",
        "building.same_value_unchecked",
        "config.invalid_state",
        "config.unavailable",
        "field.omitted",
        "field.unused_value",
        "forcing.height_below_canopy",
        "forcing.height_unchecked",
        "forcing.height_unusual",
        "forcing.invalid",
        "forcing.run_period",
        "forcing.runtime_warning",
        "forcing.sample_lacks_ldown",
        "forcing.timestep_mismatch",
        "geography.dls_incomplete",
        "geography.dls_lookup_unavailable",
        "geography.dls_schedule_mismatch",
        "geography.dls_unsupported_schedule",
        "geography.timezone_mismatch",
        "initial_state.albedo_relaxed_bound",
        "initial_state.computed_at_run",
        "initial_state.seasonal_value",
        "initial_state.soil_dry_start",
        "irrigation.season_unusual",
        "irrigation.window_incomplete",
        "land_cover.all_fractions_zero",
        "land_cover.fraction_drift",
        "land_cover.fraction_sum",
        "land_cover.frontal_area",
        "land_cover.soil_depth_zero",
        "land_cover.surface_inactive",
        "land_cover.water_routing",
        "output.frequency_timestep",
        "output.provisional_groups",
        "output.stream_chunk",
        "output.timestamp_reference",
        "profile.bad_keys",
        "profile.incomplete",
        "run.bounds_invalid",
        "run.season_unknown",
        "runtime.backend_unavailable",
        "runtime.restart_grid_mismatch",
        "runtime.restart_invalid",
        "site.duplicate_gridiv",
        "soil_observation.inconsistent",
        "spartacus.fraction_sum",
        "spartacus.ground_veg_missing",
        "spartacus.height_exceeds_domain",
        "spartacus.lowest_layer_mismatch",
        "spartacus.veg_above_canopy",
        "stebbs.facet_parameters_used",
        "stebbs.metabolism_without_occupants",
        "stebbs.setpoint_unusual",
        "validator.check_passed",
        "validator.fix_oscillation",
        "validator.patch_conflict",
        "validator.summary",
        "vertical_layers.dimension_mismatch",
        "vertical_layers.too_many",
})
_INTERNAL_ERROR_RULE_ENVELOPE_ERRORS: dict[str, str] = {
    "malformed_yaml_header": "INVALID_YAML",
    "missing_yaml": "FILE_NOT_FOUND",
}


def _resolve_error_code(
    issue_code: str | None,
    rule_id: str | None = None,
    *,
    error_code: ErrorCode | None = None,
) -> ErrorCode:
    """Resolve the canonical integer :class:`ErrorCode` for a finding."""
    if error_code is not None:
        return error_code
    name: str | None = None
    if issue_code == INTERNAL_ERROR and rule_id is not None:
        name = _INTERNAL_ERROR_RULE_ENVELOPE_ERRORS.get(rule_id)
    if name is None and issue_code is not None:
        name = _PROBLEM_CODE_ENVELOPE_ERRORS.get(issue_code)
    return ErrorCode[name] if name is not None else ErrorCode.VALIDATION_FAILED


def _issue_from_mapping(mapping: Any):
    """Read a plain-mapping finding into an ``Issue`` (gh#2874).

    A mapping may carry the problem code in ``code``, ``issue_code`` or a
    legacy ``details["issue_code"]``, and may carry retired location keys;
    reading it into an ``Issue`` gives it the canonical finding shape, so the
    entry built from it has every canonical key and none of the retired ones.
    """
    from ..data_model.validation.pipeline.report_schema import (  # ruff: ignore[import-outside-top-level]
        SEVERITY_ERROR,
        Issue,
    )

    raw = dict(mapping)
    details = raw.get("details") if isinstance(raw.get("details"), dict) else {}
    problem = next(
        (
            value
            for value in (raw.get("code"), raw.get("issue_code"), details.get("issue_code"))
            if isinstance(value, str) and value
        ),
        INTERNAL_ERROR,
    )
    return Issue(
        phase="A",
        severity=raw.get("severity") or SEVERITY_ERROR,
        code=problem,
        message=str(raw.get("message") or ""),
        yaml_path=raw.get("yaml_path"),
        site_gridid=raw.get("site_gridid"),
        site_index=raw.get("site_index"),
        category=raw.get("category"),
        suggested_value=raw.get("suggested_value"),
        applied_fix=bool(raw.get("applied_fix")),
        verdict=raw.get("verdict"),
        rule_id=raw.get("rule_id") or details.get("rule_id"),
        _rooted=raw.get("yaml_path") is not None,
    )


def _envelope_entry(
    finding: Any,
    *,
    file: str | Path | None,
    error_code: ErrorCode | None = None,
) -> dict[str, Any]:
    """Build one unified top-level envelope ``errors[]`` or ``warnings[]`` entry.

    Starts from the canonical finding shape (:meth:`Issue.to_finding_dict`) and
    adds ``file``, integer ``code``, ``code_name``, and ``issue_code`` (holding
    the registered problem code from ``PROBLEM_CODES``). Uses ``yaml_path``
    only and never emits ``hint``, ``schema_path``, ``field``, ``path``,
    ``location``, or ``details`` (gh#2874).
    """
    if not hasattr(finding, "to_finding_dict"):
        finding = _issue_from_mapping(finding)
    finding_dict = finding.to_finding_dict()
    problem_code = finding_dict.get("code")
    resolved = _resolve_error_code(
        problem_code if isinstance(problem_code, str) else None,
        finding_dict.get("rule_id"),
        error_code=error_code,
    )
    return {
        **finding_dict,
        "file": str(file) if file is not None else None,
        "code": resolved.value,
        "code_name": resolved.name,
        "issue_code": problem_code,
    }


def _input_file_error_issue(exc: Exception, *, file: str | Path | None = None):
    """Build the canonical refusal ``Issue`` for an unreadable or missing input file."""
    from ..data_model.validation.pipeline.report_schema import (  # ruff: ignore[import-outside-top-level]
        SEVERITY_ERROR,
        Issue,
    )

    if isinstance(exc, FileNotFoundError):
        problem = "document.not_found"
        rule_id = "file_not_found"
        message = str(exc)
    elif isinstance(exc, PermissionError) and file is not None:
        problem = "document.unreadable"
        rule_id = "read_error"
        message = f"Cannot read input file: {file}"
    else:
        problem = "document.unreadable"
        rule_id = "read_error"
        message = str(exc)
    return Issue(
        phase="A",
        severity=SEVERITY_ERROR,
        code=problem,
        message=message,
        yaml_path=None,
        rule_id=rule_id,
    )


def _missing_run_ready_for_issues(
    issues: list,
    *,
    file: str | Path | None,
    forcing: str,
) -> list[dict[str, Any]]:
    """Return ``missing_run_ready_records`` for an early failure before checks ran."""
    from ..data_model.validation.pipeline.report_schema import (  # ruff: ignore[import-outside-top-level]
        PhaseReport,
    )
    from ..data_model.validation.readiness import (  # ruff: ignore[import-outside-top-level]
        missing_run_ready_records,
    )

    phase = PhaseReport(
        phase="A",
        issues=list(issues),
        yaml_in=str(file) if file is not None else None,
    )
    return missing_run_ready_records([phase], forcing=forcing)


def _preflight_refusal_envelope(
    cause: BaseException,
    *,
    file: str | Path,
    command: str,
) -> dict[str, Any] | None:
    """Build the unified dry-run envelope for an in-sandbox preflight refusal.

    Reuses :func:`_input_file_error_issue` for read/decode failures and the
    engine's :func:`_yaml_parse_refusal` for bounded-YAML admission errors so
    MCP preflight preserves ``DuplicateKeyError.path``, ``_rooted=True``, and
    ``GraphError`` finding verdicts identically to ``suews validate --dry-run``
    (gh#2874).
    """
    from ..data_model.validation.engine import (  # ruff: ignore[import-outside-top-level]
        _yaml_parse_refusal,
    )
    from ..data_model.validation.readiness import (  # ruff: ignore[import-outside-top-level]
        missing_run_ready_records,
    )
    from ..util.converter.yaml_upgrade import (  # ruff: ignore[import-outside-top-level]
        YamlUpgradeError,
    )

    if isinstance(cause, FileNotFoundError):
        issues = [_input_file_error_issue(cause)]
        rule_evaluations = _missing_run_ready_for_issues(
            issues, file=file, forcing="off"
        )
    elif not str(file).lower().endswith((".yml", ".yaml")):
        issues = [
            _input_file_error_issue(
                ValueError(f"Input file must be a YAML file (.yml or .yaml): {file}")
            )
        ]
        rule_evaluations = _missing_run_ready_for_issues(
            issues, file=file, forcing="off"
        )
    elif isinstance(cause, (UnicodeDecodeError, OSError)):
        issues = [_input_file_error_issue(cause, file=file)]
        rule_evaluations = _missing_run_ready_for_issues(
            issues, file=file, forcing="off"
        )
    elif isinstance(cause, YamlUpgradeError):
        inner = cause.__cause__ if cause.__cause__ is not None else cause
        phase = _yaml_parse_refusal("A", inner, str(file))
        issues = list(phase.issues)
        rule_evaluations = [
            *phase.rule_evaluations,
            *missing_run_ready_records([phase], forcing="off"),
        ]
    else:
        return None

    entries = [_envelope_entry(issue, file=file) for issue in issues]
    findings = [issue.to_finding_dict() for issue in issues]
    data = {
        "schema_version": None,
        "files": [
            {
                "file": str(file),
                "valid": False,
                "error_count": len(entries),
                "verdict": "cannot_run",
                "findings": findings,
                "rule_evaluations": rule_evaluations,
            }
        ],
        "is_valid": False,
        "verdict": "cannot_run",
    }
    return Envelope.error(
        errors=entries,
        command=command,
        data=data,
    ).to_dict()


def _dry_run_older_schema_init_error_result(
    display_file: str | Path,
    exc: Exception,
    *,
    forcing: str = "off",
) -> dict:
    """Build a dry-run per-file result when constructing an older schema fails."""
    from ..data_model.validation.catalogue.rules_core import (  # ruff: ignore[import-outside-top-level]
        RuleEvaluationRecord,
    )
    from ..data_model.validation.pipeline.report_schema import (  # ruff: ignore[import-outside-top-level]
        SEVERITY_ERROR,
        Issue,
        PhaseReport,
    )
    from ..data_model.validation.readiness import (  # ruff: ignore[import-outside-top-level]
        missing_run_ready_records,
    )

    file_label = str(display_file)
    issue = Issue(
        phase="A",
        severity=SEVERITY_ERROR,
        code=INTERNAL_ERROR,
        message=str(exc),
        yaml_path=None,
        rule_id="older_schema_validation",
    )
    older_rec = RuleEvaluationRecord(
        rule_id="older_schema_validation",
        status="incomplete",
        issue_count=1,
        error=str(exc),
    )
    phase = PhaseReport(
        phase="A",
        issues=[issue],
        yaml_in=file_label,
        extra={"rule_evaluations": [older_rec.to_dict()]},
    )
    rule_evaluations = [
        older_rec.to_dict(),
        *missing_run_ready_records([phase], forcing=forcing),
    ]
    envelope_errors = [_envelope_entry(issue, file=file_label)]
    return {
        "file": file_label,
        "valid": False,
        "verdict": "incomplete",
        "findings": [issue.to_finding_dict()],
        "rule_evaluations": rule_evaluations,
        "errors": envelope_errors,
        "warnings": [],
        "error_count": len(envelope_errors),
    }


def _dry_run_older_schema_result(
    file_path: Path,
    schema: dict,
    *,
    forcing: str = "off",
    display_file: str | Path | None = None,
) -> dict:
    """:func:`_older_schema_errors` in the dry run's per-file shape."""
    from ..data_model.validation.catalogue.rules_core import (  # ruff: ignore[import-outside-top-level]
        RuleEvaluationRecord,
        compute_rule_verdict,
    )
    from ..data_model.validation.pipeline.report_schema import (  # ruff: ignore[import-outside-top-level]
        SEVERITY_ERROR,
        Issue,
        PhaseReport,
    )
    from ..data_model.validation.readiness import (  # ruff: ignore[import-outside-top-level]
        _LOAD_PARSE_FAILURE_CODES,
        missing_run_ready_records,
    )

    file_label = str(display_file) if display_file is not None else str(file_path)
    raw_errors = _older_schema_errors(file_path, schema)
    issues: list[Issue] = []
    for err in raw_errors:
        details = err.details if isinstance(err.details, dict) else {}
        problem = details.get("issue_code") or INTERNAL_ERROR
        rule_id = details.get("rule_id") or "older_schema_validation"
        yaml_path = err.field or None
        issues.append(
            Issue(
                phase="A",
                severity=SEVERITY_ERROR,
                code=problem,
                message=err.message,
                yaml_path=yaml_path,
                verdict=(
                    "needs_input"
                    if problem in {"field.spelling_clash", "document.invalid"}
                    else None
                ),
                rule_id=rule_id,
                _rooted=yaml_path is not None,
            )
        )
    findings = [issue.to_finding_dict() for issue in issues]
    envelope_errors = [_envelope_entry(issue, file=file_label) for issue in issues]
    parse_or_read_failed = any(
        issue.code in _LOAD_PARSE_FAILURE_CODES for issue in issues
    )
    spelling_clash_failed = any(
        issue.code == "field.spelling_clash" for issue in issues
    )
    internal_failed = any(issue.code == INTERNAL_ERROR for issue in issues)
    if parse_or_read_failed:
        verdict = "cannot_run"
        # The schema check never ran; record it as held back for the same
        # reason as the readiness checks, so it is not missing (gh#2874).
        ready_records = _missing_run_ready_for_issues(
            issues, file=file_label, forcing=forcing
        )
        older_rec = RuleEvaluationRecord(
            rule_id="older_schema_validation",
            status="blocked",
            reason=next(
                (rec["reason"] for rec in ready_records if rec.get("reason")),
                "upstream_failed",
            ),
        )
        rule_evaluations = [older_rec.to_dict(), *ready_records]
    elif spelling_clash_failed:
        verdict = "cannot_run"
        older_rec = RuleEvaluationRecord(
            rule_id="older_schema_validation",
            status="blocked",
            reason="upstream_failed",
        )
        phase = PhaseReport(
            phase="A",
            issues=issues,
            yaml_in=file_label,
            extra={"rule_evaluations": [older_rec.to_dict()]},
        )
        rule_evaluations = [
            older_rec.to_dict(),
            *missing_run_ready_records([phase], forcing=forcing),
        ]
    elif internal_failed:
        verdict = "incomplete"
        internal_err_msg = next(
            (issue.message for issue in issues if issue.code == INTERNAL_ERROR),
            None,
        )
        older_rec = RuleEvaluationRecord(
            rule_id="older_schema_validation",
            status="incomplete",
            issue_count=len(issues),
            error=internal_err_msg,
        )
        phase = PhaseReport(
            phase="A",
            issues=issues,
            yaml_in=file_label,
            extra={"rule_evaluations": [older_rec.to_dict()]},
        )
        rule_evaluations = [
            older_rec.to_dict(),
            *missing_run_ready_records([phase], forcing=forcing),
        ]
    else:
        older_rec = RuleEvaluationRecord(
            rule_id="older_schema_validation",
            status="completed",
            verdict=compute_rule_verdict(
                status="completed",
                has_issue=bool(issues),
                fix="none",
                blocks=bool(issues),
            ),
            blocks=bool(issues),
            issue_count=len(issues),
        )
        phase = PhaseReport(
            phase="A",
            issues=issues,
            yaml_in=file_label,
            extra={"rule_evaluations": [older_rec.to_dict()]},
        )
        verdict = "cannot_run" if issues else "partial"
        rule_evaluations = [
            older_rec.to_dict(),
            *missing_run_ready_records([phase], forcing=forcing if issues else "off"),
        ]
    return {
        "file": file_label,
        "valid": not issues,
        "verdict": verdict,
        "findings": findings,
        "rule_evaluations": rule_evaluations,
        "errors": envelope_errors,
        "warnings": [],
        "error_count": len(envelope_errors),
    }


def _dry_run_result(
    file: str,
    *,
    mode: str,
    forcing: str,
    science_fixes: str,
    continue_on_error: bool,
) -> dict:
    """Run the full run's entry and checks on *file* without publishing.

    The file is read once, at the same entry the full run uses; the report
    is the one the full run publishes (``validate_for_publication``), and
    the dry run lists its errors and warnings as they are, with no check,
    merge or filter of its own (gh#2680).
    """
    from ..data_model.validation.engine import validate_for_publication
    from ..data_model.validation.pipeline.report_schema import (
        Issue,
        SEVERITY_ERROR,
    )

    entry_text: list[str] = []
    if _processor_validate_input_file is None:
        init_issue = Issue(
            phase="A",
            severity=SEVERITY_ERROR,
            code="validator.init_failed",
            message=(
                "YAML processor is unavailable. "
                "Ensure supy.data_model.validation.pipeline is present."
            ),
            yaml_path=None,
            rule_id="validation_initialization",
        )
        try:
            init_evals = _missing_run_ready_for_issues(
                [init_issue], file=file, forcing=forcing
            )
        except ImportError:
            init_evals = []
        return {
            "file": str(file),
            "valid": False,
            "verdict": "incomplete",
            "findings": [init_issue.to_finding_dict()],
            "rule_evaluations": init_evals,
            "errors": [
                _envelope_entry(
                    init_issue, file=file, error_code=ErrorCode.PROCESSING_ERROR
                )
            ],
            "warnings": [],
            "error_count": 1,
        }
    try:
        resolved = _processor_validate_input_file(str(file), text_out=entry_text)
    except Exception as exc:
        issue = _input_file_error_issue(exc)
        rule_evaluations = _missing_run_ready_for_issues(
            [issue], file=file, forcing=forcing
        )
        return {
            "file": str(file),
            "valid": False,
            "verdict": "cannot_run",
            "findings": [issue.to_finding_dict()],
            "rule_evaluations": rule_evaluations,
            "errors": [_envelope_entry(issue, file=file)],
            "warnings": [],
            "error_count": 1,
        }
    try:
        report, _ = validate_for_publication(
            resolved,
            mode=mode,
            forcing=forcing,
            science_fixes=science_fixes,
            continue_on_error=continue_on_error,
            source_text=entry_text[0],
        )
    except Exception as exc:
        # An engine exception leaves no report. Keep the other files' results
        # and mark this one incomplete, as the full run does.
        issue = Issue(
            phase="A",
            severity=SEVERITY_ERROR,
            code=INTERNAL_ERROR,
            message=f"Validation could not finish: {exc}",
            yaml_path=None,
            rule_id="pipeline_exception",
        )
        rule_evaluations = _missing_run_ready_for_issues(
            [issue], file=file, forcing=forcing
        )
        return {
            "file": str(file),
            "valid": False,
            "verdict": "incomplete",
            "findings": [issue.to_finding_dict()],
            "rule_evaluations": rule_evaluations,
            "errors": [_envelope_entry(issue, file=file)],
            "warnings": [],
            "error_count": 1,
        }
    valid = not report.has_errors
    # A rule can block below ERROR severity; partition_findings keeps blocking
    # findings with errors and leaves non-blocking advisories in warnings.
    error_issues, warning_issues = report.partition_findings()
    errors = [_envelope_entry(issue, file=file) for issue in error_issues]
    if not valid and not errors:
        # Nothing names the cause: the full run says the same.
        fallback_issue = Issue(
            phase="A",
            severity=SEVERITY_ERROR,
            code=INTERNAL_ERROR,
            message="Pipeline reported errors",
            yaml_path=None,
            rule_id="pipeline_exception",
        )
        errors = [_envelope_entry(fallback_issue, file=file)]
    return {
        "file": str(file),
        "valid": valid,
        "verdict": report.verdict,
        "findings": report.findings,
        "rule_evaluations": report.rule_evaluations,
        "errors": errors,
        "warnings": [_envelope_entry(issue, file=file) for issue in warning_issues],
        "error_count": len(errors),
    }


def validate_single_file(
    file_path: Path,
    schema: dict,
    show_details: bool = True,
    schema_version: Optional[str] = None,
    *,
    run_schema: Optional[bool] = None,
    run_pydantic: Optional[bool] = None,
    run_critical_physics: Optional[bool] = None,
    warnings: Optional[List] = None,
) -> tuple[bool, List]:
    """Validate one configuration file; the library function UMEP calls.

    .. deprecated:: 2026.12
        *run_schema*, *run_pydantic* and *run_critical_physics* are accepted
        and ignored, with a ``FutureWarning``: the engine runs every
        check, and they will be removed in the next formal release.

    For the current schema the verdict is the validation engine's, read
    through the same entry as ``suews validate --dry-run`` (gh#2680), with
    no check of its own: *schema* is not used, forcing is not checked, and
    experimental features are reported as warnings (``--mode dev``), since
    this function has never applied the public-mode policy. An explicitly
    older *schema_version* checks the file as written against *schema*
    only. *show_details* is kept for callers and has no effect. Like
    ``suews validate``, the file must have a ``.yml`` or ``.yaml``
    extension; any other file is refused with ``FILE_READ_ERROR``.

    When *warnings* is a list, each warning is appended to it as the same
    entry dict ``suews validate --format json`` puts in ``warnings[]``: the
    canonical finding fields plus ``file``, integer ``code``, ``code_name``
    and ``issue_code``, with ``yaml_path`` as its only location (gh#2874).

    Returns:
        Tuple of (is_valid, list_of_errors); each error is a
        ``ValidationError`` and the engine's code is in its
        ``details["issue_code"]``.
    """
    del show_details
    ignored = [
        name
        for name, value in (
            ("run_schema", run_schema),
            ("run_pydantic", run_pydantic),
            ("run_critical_physics", run_critical_physics),
        )
        if value is not None
    ]
    if ignored:
        import warnings as warnings_module

        warnings_module.warn(
            f"validate_single_file: {', '.join(ignored)} no longer has an "
            "effect (the validation engine runs every check, gh#2680) and "
            "will be removed in the next formal release",
            FutureWarning,
            stacklevel=2,
        )
    target_is_current = (
        schema_version is None or schema_version == CURRENT_SCHEMA_VERSION
    )
    if not target_is_current:
        errors = _older_schema_errors(Path(file_path), schema)
        return (not errors, errors)

    result = _dry_run_result(
        str(file_path),
        mode="dev",
        forcing="off",
        science_fixes="suggest",
        continue_on_error=True,
    )
    if warnings is not None:
        warnings.extend(result["warnings"])
    errors = [
        ValidationError(
            code=ErrorCode[err["code_name"]],
            message=err["message"],
            field=err.get("yaml_path") or "",
            location=str(file_path),
            details={
                key: err[key]
                for key in ("issue_code", "rule_id", "site_index", "site_gridid")
                if err.get(key) is not None
            },
        )
        for err in result["errors"]
    ]
    return (not errors, errors)


def _validation_issues_text(errors: list[dict | str]) -> Text:
    """Render issue paths and reasons literally, retaining the summary limit."""
    lines = []
    for error in errors[:3]:
        if isinstance(error, dict):
            path = (
                error.get("yaml_path")
                or error.get("path")
                or error.get("schema_path")
                or error.get("field")
                or error.get("location")
            )
            message = error.get("message", "")
            code = (
                error.get("issue_code")
                or (error.get("details") or {}).get("issue_code")
                or error.get("code")
            )
            line = f"{path}: {message}" if path else message
            lines.append(f"{code} {line}" if code else line)
        else:
            lines.append(error)
    if len(errors) > 3:
        lines.append(
            f"... and {len(errors) - 3} more (--format json lists every finding)"
        )
    # Field paths and validator messages can contain brackets. They are data,
    # not Rich markup (for example RefValue[int] or [type=int_parsing]).
    return _console_text("\n".join(lines))


def _emit_validation_envelope(
    results: List[dict],
    schema_version: Optional[str],
    started_at: str,
) -> bool:
    """Emit the canonical Envelope for a list of per-file validation results.

    Each ``results`` entry carries ``file``, ``valid``, ``errors``,
    ``warnings``, ``verdict``, ``findings``, ``rule_evaluations``, and
    ``error_count``. Every top-level ``errors[]`` and ``warnings[]`` entry uses
    the unified :func:`_envelope_entry` shape (gh#2874).

    Returns
    -------
    bool
        ``True`` when every file validated cleanly. Callers use this to
        choose the process exit code.
    """
    from ..data_model.validation.pipeline.report_schema import (  # ruff: ignore[import-outside-top-level]
        SEVERITY_ERROR,
        SEVERITY_WARNING,
        Issue,
    )

    all_valid = all(r["valid"] for r in results)

    list_errors: List[dict] = []
    list_warnings: List[dict] = []
    for record in results:
        for warn in record.get("warnings") or []:
            if isinstance(warn, dict) and "issue_code" in warn and "code_name" in warn:
                list_warnings.append(warn)
            elif isinstance(warn, dict):
                list_warnings.append(_envelope_entry(warn, file=record["file"]))
            else:
                list_warnings.append(
                    _envelope_entry(
                        Issue(
                            phase="A",
                            severity=SEVERITY_WARNING,
                            code=INTERNAL_ERROR,
                            message=str(warn),
                            yaml_path=None,
                            rule_id="pipeline_exception",
                        ),
                        file=record["file"],
                    )
                )
        if record["valid"]:
            continue
        for err in record["errors"]:
            if isinstance(err, dict) and "issue_code" in err and "code_name" in err:
                list_errors.append(err)
            elif isinstance(err, dict):
                list_errors.append(_envelope_entry(err, file=record["file"]))
            else:
                list_errors.append(
                    _envelope_entry(
                        Issue(
                            phase="A",
                            severity=SEVERITY_ERROR,
                            code=INTERNAL_ERROR,
                            message=str(err),
                            yaml_path=None,
                            rule_id="pipeline_exception",
                        ),
                        file=record["file"],
                    )
                )

    from ..data_model.validation.readiness import combine_verdicts

    file_verdicts = [
        record["verdict"]
        for record in results
        if record.get("verdict") is not None
    ]
    overall_verdict = (
        combine_verdicts(file_verdicts)
        if file_verdicts
        else ("config_runnable" if all_valid else "cannot_run")
    )

    data = {
        "schema_version": schema_version,
        "files": [
            {
                "file": record["file"],
                "valid": record["valid"],
                "error_count": record.get("error_count", 0),
                **(
                    {"verdict": record["verdict"]}
                    if record.get("verdict") is not None
                    else {}
                ),
                **(
                    {"findings": record["findings"]}
                    if "findings" in record
                    else {}
                ),
                **(
                    {"rule_evaluations": record["rule_evaluations"]}
                    if "rule_evaluations" in record
                    else {}
                ),
            }
            for record in results
        ],
        "is_valid": all_valid,
        "verdict": overall_verdict,
    }

    command_str = " ".join(sys.argv) if sys.argv else "suews validate"
    if all_valid:
        Envelope.success(
            data=data,
            warnings=list_warnings or None,
            command=command_str,
            started_at=started_at,
        ).emit(ensure_ascii=True)
    else:
        Envelope.error(
            errors=list_errors,
            warnings=list_warnings or None,
            command=command_str,
            data=data,
            started_at=started_at,
        ).emit(ensure_ascii=True)
    return all_valid


@click.command(name="validate")
@click.argument("files", nargs=-1, type=click.Path(exists=True))
@click.option(
    "--mode",
    "-m",
    type=click.Choice(["public", "dev"]),
    default="public",
    show_default=True,
    help="Validation mode",
)
@click.option(
    "--dry-run",
    is_flag=True,
    help="Do not write files; validate one or more .yml/.yaml input(s) only",
)
@click.option(
    "--format",
    "out_format",
    type=click.Choice(["table", "json"]),
    default="table",
    show_default=True,
    help="Output format for validation results",
)
@click.option(
    "--schema-version",
    help=(
        "Schema version to validate against in ``--dry-run``; an older "
        "version checks only the file's structure against that saved schema"
    ),
)
@click.option(
    "--forcing",
    "-f",
    type=click.Choice(["on", "off"]),
    default="on",
    show_default=True,
    help="Enable/disable forcing data validation",
)
@click.option(
    "--science-fixes",
    type=click.Choice(["suggest", "apply", "off"]),
    default="suggest",
    show_default=True,
    help="Handle scientific transformations",
)
@click.option(
    "--continue-on-error/--stop-on-error",
    default=True,
    show_default=True,
    help=(
        "Collect every issue in one run (default), or stop once a group of "
        "checks (structural, scientific or model) has reported a blocking "
        "error; the rest of that group still runs"
    ),
)
@click.pass_context
def cli(
    ctx,
    files,
    mode,
    dry_run,
    out_format,
    schema_version,
    forcing,
    science_fixes,
    continue_on_error,
):
    """SUEWS Configuration Validator.

    Default behaviour: run the complete validation pipeline on one FILE. Use
    ``--dry-run FILES...`` for the same checks without writing files;
    use ``suews schema`` for schema lifecycle operations.
    """
    # Dry-run handler: the full run's entry and checks, without publishing
    # (gh#2680). An explicitly older --schema-version is a structural check
    # of the saved JSON Schema only.
    if dry_run:
        if not files:
            console.print(
                _status_text("Provide one or more YAML files for --dry-run", ok=False)
            )
            ctx.exit(2)

        target_version = schema_version
        target_is_current = (
            target_version is None or target_version == CURRENT_SCHEMA_VERSION
        )
        forcing_source = ctx.get_parameter_source("forcing")
        dry_run_forcing = (
            forcing
            if forcing_source == click.core.ParameterSource.COMMANDLINE
            else "off"
        )
        older_schema = None
        older_schema_exc: Exception | None = None
        if not target_is_current:
            with (
                silent_supy_logger() if out_format == "json" else _nullcontext(),
                redirect_stdout(io.StringIO())
                if out_format == "json"
                else _nullcontext(),
            ):
                try:
                    older_schema = generate_json_schema(version=target_version)
                except Exception as exc:
                    older_schema_exc = exc

        results = []
        for file_path in files:
            with (
                silent_supy_logger() if out_format == "json" else _nullcontext(),
                redirect_stdout(io.StringIO())
                if out_format == "json"
                else _nullcontext(),
            ):
                if older_schema_exc is not None:
                    results.append(
                        _dry_run_older_schema_init_error_result(
                            file_path,
                            older_schema_exc,
                            forcing=dry_run_forcing,
                        )
                    )
                elif older_schema is not None:
                    results.append(
                        _dry_run_older_schema_result(
                            Path(file_path),
                            older_schema,
                            forcing=dry_run_forcing,
                            display_file=file_path,
                        )
                    )
                else:
                    results.append(
                        _dry_run_result(
                            file_path,
                            mode=mode,
                            forcing=dry_run_forcing,
                            science_fixes=science_fixes,
                            continue_on_error=continue_on_error,
                        )
                    )

        all_valid = all(r["valid"] for r in results)
        if out_format == "json":
            all_valid = _emit_validation_envelope(
                results, target_version, _now_iso()
            )
        else:
            from ..data_model.validation.readiness import combine_verdicts

            table = Table(title="Validation Results", box=box.ASCII)
            table.add_column("File", style="cyan")
            table.add_column("Status", justify="center")
            table.add_column("Issues", style="yellow")
            for r in results:
                status = _status_text("Valid" if r["valid"] else "Invalid", r["valid"])
                issues = _validation_issues_text(
                    r["errors"] if not r["valid"] else r.get("warnings", [])
                )
                table.add_row(_console_text(Path(r["file"]).name), status, issues)
            console.print(table)
            overall_verdict = combine_verdicts([r["verdict"] for r in results])
            console.print(
                f"\n[bold]Summary:[/bold] {sum(1 for r in results if r['valid'])}/{len(results)} files valid (readiness: {overall_verdict})"
            )
        ctx.exit(0 if all_valid else 1)

    # Non-dry-run: execute pipeline with file writes
    if len(files) != 1:
        console.print(
            _status_text("Provide exactly one YAML FILE for validation", ok=False)
        )
        ctx.exit(2)
    code = _execute_pipeline(
        file=files[0],
        mode=mode,
        forcing=forcing,
        science_fixes=science_fixes,
        out_format=out_format,
        continue_on_error=continue_on_error,
    )
    ctx.exit(code)


_PRELOADED_YAML_UNSET = object()


def _experimental_features_restriction_with_data(
    user_yaml_file,
    mode,
    source_text: str | None = None,
    *,
    declash: bool = False,
    first_phase: str = "A",
    clash_issues_out: list | None = None,
    prepared_entry_out: list | None = None,
):
    """Return public-mode experimental-feature violations and parsed YAML data.

    *source_text* is the file's text when the caller has already read it;
    the file is then parsed from that text and not opened again (gh#2671).
    With *declash* (the unified run) the violations are judged on the
    document without the duplicates of any value written in two places,
    as the engine judges them, and each such clash is appended as an issue
    to *clash_issues_out* (when given) so a stop here can list it (gh#2671).
    When *prepared_entry_out* is given alongside *declash*, the converted
    document, clash scan, and any blocking policy evaluation are stored
    there so ``validate_for_publication`` reuses them without converting,
    scanning, or re-evaluating policy a second time (gh#2690, gh#2874).

    Consults ``CANONICAL_BLOCKING_TABLE`` via ``blocking_for_profile`` so
    staged CLI execution enforces the exact same blocking profile gate as
    ``ValidationEngine`` and ``--dry-run`` (Decision 35 / Decision 37).

    Returns
    -------
    tuple
        ``(ok, restrictions, read_error, parsed_data)`` where ``parsed_data`` is
        the unmutated parsed YAML document when checked (so a single CLI
        invocation can hand it to Phase A without re-parsing the same file), or
        ``_PRELOADED_YAML_UNSET`` when experimental features do not block in
        *mode*.
    """
    from dataclasses import replace as _replace_dc  # ruff: ignore[import-outside-top-level]
    from ..data_model.validation.engine import (
        PreparedEntry,
        _evaluate_experimental_features_policy,
        _load_source_in_memory,
        _normalise_mode_arg,
        _prepare_validation_entry,
        blocking_for_profile,
        check_public_mode_restrictions,
    )
    from ..data_model.validation.pipeline.report_schema import SEVERITY_ERROR

    if not declash and not blocking_for_profile("experimental_feature", mode):
        return True, [], None, _PRELOADED_YAML_UNSET

    user_yaml_data, _, error = _load_source_in_memory(
        user_yaml_file, first_phase=first_phase, source_text=source_text
    )
    if error is not None:
        graph_error = any(issue.code == "document.invalid" for issue in error.issues)
        if (graph_error and prepared_entry_out is not None) or not blocking_for_profile(
            "experimental_feature", mode
        ):
            if prepared_entry_out is not None:
                prepared_entry_out.append(PreparedEntry(refusal=error))
            return True, [], None, _PRELOADED_YAML_UNSET
        if prepared_entry_out is not None:
            prepared_entry_out.append(PreparedEntry(refusal=error))
        message = error.issues[0].message
        return False, [], f"Error reading YAML file: {message}", _PRELOADED_YAML_UNSET

    if declash:
        prepared = _prepare_validation_entry(
            user_yaml_data, user_yaml_file, Path(user_yaml_file), first_phase=first_phase
        )
        checked_data = prepared.document
        if prepared.refusal is not None:
            if prepared_entry_out is not None:
                prepared_entry_out.append(prepared)
            return True, [], None, user_yaml_data
        clash_issues = prepared.entry_issues(first_phase)
        if clash_issues_out is not None:
            clash_issues_out.extend(clash_issues)
        if not blocking_for_profile("experimental_feature", mode):
            if prepared_entry_out is not None:
                prepared_entry_out.append(prepared)
            return True, [], None, user_yaml_data
        mode_norm = _normalise_mode_arg(mode)
        policy_eval = _evaluate_experimental_features_policy(
            checked_data,
            mode_norm=mode_norm,
            first_phase=first_phase,
            written_paths=prepared.written_switch_paths,
        )
        if prepared_entry_out is not None:
            prepared_entry_out.append(
                _replace_dc(
                    prepared,
                    policy_eval=(mode_norm, first_phase, policy_eval),
                )
            )
        feature_issues, _, _ = policy_eval
        has_blocking_policy = any(
            issue.severity == SEVERITY_ERROR for issue in feature_issues
        )
        if has_blocking_policy:
            return (
                False,
                [issue.message for issue in feature_issues],
                None,
                user_yaml_data,
            )
        return True, [], None, user_yaml_data

    checked_data, clash_issues = user_yaml_data, []
    if clash_issues_out is not None:
        clash_issues_out.extend(clash_issues)
    restrictions_violated = check_public_mode_restrictions(checked_data)
    if restrictions_violated and blocking_for_profile("experimental_feature", mode):
        return False, restrictions_violated, None, user_yaml_data

    return True, [], None, user_yaml_data


def _experimental_features_restriction(user_yaml_file, mode):
    """Return public-mode experimental-feature violations.

    Returns:
        tuple: ``(ok, restrictions, read_error)`` where ``ok`` is false
        when validation should halt.
    """
    ok, restrictions, read_error, _ = _experimental_features_restriction_with_data(
        user_yaml_file, mode
    )
    return ok, restrictions, read_error


def _print_experimental_features_restriction(restrictions_violated, clash_errors=()):
    """Print the legacy table-mode experimental-feature restriction message.

    *clash_errors* (``yaml_path``/``message`` mappings) are values written in two
    places, listed beside the restriction because the run stops here.
    """
    console.print(
        _status_text("Configuration contains experimental features restricted in public mode:", ok=False)
    )
    console.print(_console_text("Readiness: cannot_run"))
    for restriction in restrictions_violated:
        console.print(_console_text(f"  - {restriction}"))
    if clash_errors:
        console.print(_console_text("Values written in two places:"))
        for error in clash_errors:
            console.print(
                _console_text(f"  - {error['code']} {error['yaml_path']}: {error['message']}"),
                soft_wrap=True,
            )
    console.print("\n[yellow]Options to resolve:[/yellow]")
    console.print("  1. Switch to dev mode: [cyan]--mode dev[/cyan]")
    console.print("  2. Disable experimental features in your YAML file and rerun")
    console.print("     Example: Set [cyan]stebbs.enabled: {value: false}[/cyan]")


def _check_experimental_features_restriction(user_yaml_file, mode):
    """Check for experimental features that are restricted in public mode.

    Returns:
        bool: True if validation passes (can proceed), False if should halt
    """
    ok, restrictions_violated, read_error = _experimental_features_restriction(
        user_yaml_file, mode
    )
    if ok:
        return True
    if read_error:
        console.print(_status_text(read_error, ok=False))
        console.print(_console_text("Readiness: cannot_run"))
    else:
        _print_experimental_features_restriction(restrictions_violated)
    return False


def _write_consolidated_sidecar(phases: list, report_path) -> None:
    """Write the consolidated multi-phase ``ValidationReport`` JSON sidecar.

    gh#1467: the CLI sidecar (``<report>.json``) carries the full
    multi-phase ``ValidationReport`` (every phase, every severity) so
    non-error informational messages reach machine consumers, not just
    validation errors. The payload is identical to the stdout
    ``--format json`` envelope's ``data.validation_report``.

    This writes the consolidated ``ValidationReport`` sidecar at the final
    report path. A serialisation or I/O failure is swallowed (with a
    ``SUEWS_DEBUG`` note) so a sidecar problem never breaks validation,
    mirroring ``_sync_report_json_paths``.

    Parameters
    ----------
    phases : list
        The ``PhaseReport`` objects for the phases that ran, in order.
    report_path : str or pathlib.Path
        Final text report path; the sidecar is written beside it with a
        ``.json`` suffix.
    """
    if not report_path:
        return

    from ..data_model.validation.pipeline.report_schema import (
        JSON_REPORT_WRITER,
        ValidationReport,
    )

    json_path = Path(report_path).with_suffix(".json")
    try:
        JSON_REPORT_WRITER.write(json_path, ValidationReport(phases=list(phases)))
    except (OSError, TypeError, ValueError) as exc:
        if os.environ.get("SUEWS_DEBUG", "").lower() in ("1", "true", "yes"):
            print(
                f"[DEBUG] consolidated sidecar write failed for {json_path}: {exc}",
                file=sys.stderr,
            )


def _emit_pipeline_result(
    phases: list,
    report_path,
    yaml_path,
    *,
    out_format: str = "table",
    command: str = "suews validate",
    started_at: Optional[str] = None,
    file: str | Path | None = None,
) -> int:
    """Prepare legacy non-ABC reports, then render the outcome and exit code.

    ABC uses the shared staged publisher and calls the read-only renderer
    directly. Other pipelines retain their existing finalisation here.
    Honours ``out_format``:

    - ``"table"`` (default) — preserves the legacy text output: status
      banner + ``Report:`` / ``Updated YAML:`` lines printed to console.
    - ``"json"`` — emits a single canonical envelope on stdout. ``data``
      carries the structured ``ValidationReport`` (phase by phase) plus
      pointers to ``report_file`` and ``updated_yaml`` so non-MCP
      consumers can tell when full-pipeline output is available without
      parsing the human-readable report.

    Parameters
    ----------
    phases
        List of :class:`PhaseReport` objects in the order they ran. May
        contain a partial set when an early phase failed and the caller
        bailed out before later phases.
    report_path, yaml_path
        Absolute or workspace-relative paths to the consolidated report
        file and updated YAML.
    out_format
        ``"table"`` or ``"json"``.
    command
        CLI command string for envelope provenance.
    started_at
        ISO 8601 start timestamp for envelope provenance.
    """
    # gh#1467: in a consolidated run the per-phase intermediate artefacts
    # (temp_report*_ reports, updated*_ YAMLs) are merged into and deleted in
    # favour of the single final report/YAML. Their in-memory PhaseReport
    # objects still carry the intermediate paths, so normalise each phase's
    # paths to the surviving artefacts before publishing them — otherwise the
    # JSON sidecar and envelope advertise paths to files that no longer exist.
    if report_path:
        final_text_report = str(report_path)
        final_json_report = str(Path(report_path).with_suffix(".json"))
        for phase_report in phases:
            # The consolidated report supersedes the per-phase reports.
            phase_report.text_report_path = final_text_report
            phase_report.json_report_path = final_json_report
            # Per-phase YAML artefacts are intermediate: a phase's input or
            # output may have been consolidated/deleted, or never produced by
            # a failed phase. Clear any path that no longer resolves rather
            # than mislabel another phase's surviving file as this one's.
            # Paths that still exist (the original user YAML, or the final
            # phase's own output) are left intact, so the surviving final
            # YAML is still attributed to the phase that actually produced it.
            if phase_report.yaml_in and not Path(phase_report.yaml_in).exists():
                phase_report.yaml_in = None
            if phase_report.yaml_out and not Path(phase_report.yaml_out).exists():
                phase_report.yaml_out = None

        sync_text_report_stopping_phase(report_path, phases)

    # gh#1467: persist the consolidated multi-phase ValidationReport as the
    # JSON sidecar next to the final text report, in BOTH table and json
    # output modes (the sidecar is a disk artefact, independent of stdout).
    _write_consolidated_sidecar(phases, report_path)

    return _render_pipeline_result(
        phases,
        report_path if out_format == "json" or (report_path and Path(report_path).exists()) else None,
        yaml_path if out_format == "json" or (yaml_path and Path(yaml_path).exists()) else None,
        out_format=out_format,
        command=command,
        started_at=started_at,
        file=file,
    )


def _render_pipeline_result(
    phases: list, report_path, yaml_path, *, out_format: str = "table",
    command: str = "suews validate", started_at: str | None = None,
    evidence_dir: Path | None = None, cleanup_warning: str | None = None,
    file: str | Path | None = None,
) -> int:
    """Render this invocation's result without reading or writing published files."""
    from ..data_model.validation.pipeline.report_schema import (
        SEVERITY_ERROR,
        SEVERITY_WARNING,
        Issue,
        ValidationReport,
    )

    ok = not any(phase.has_errors for phase in phases)
    validation_report = ValidationReport(phases=list(phases))
    verdict = validation_report.verdict
    if out_format == "json":
        resolved_file = (
            file
            if file is not None
            else next((phase.yaml_in for phase in phases if phase.yaml_in), None)
        )
        data = {
            "validation_report": validation_report.to_dict(),
            "findings": validation_report.findings,
            "rule_evaluations": validation_report.rule_evaluations,
            "verdict": verdict,
            "report_file": str(report_path) if report_path else None,
            "updated_yaml": str(yaml_path) if yaml_path else None,
        }
        error_issues, warning_issues = validation_report.partition_findings()
        warnings = [
            _envelope_entry(issue, file=resolved_file)
            for issue in warning_issues
        ]
        if evidence_dir:
            data["evidence_dir"] = str(evidence_dir)
        if cleanup_warning:
            cleanup_issue = Issue(
                phase="C",
                severity=SEVERITY_WARNING,
                code="validator.cleanup_warning",
                message=f"Outputs published; temporary cleanup failed: {cleanup_warning}",
                yaml_path=None,
                rule_id="temporary_cleanup_failed",
            )
            # The warning is listed in data.findings too, as every other
            # envelope entry is (gh#2874).
            data["findings"] = [*data["findings"], cleanup_issue.to_finding_dict()]
            warnings.append(
                _envelope_entry(
                    cleanup_issue,
                    file=resolved_file,
                    error_code=ErrorCode.FILE_WRITE_ERROR,
                )
            )
        if ok:
            Envelope.success(
                data=data,
                command=command,
                warnings=warnings,
                started_at=started_at,
            ).emit(ensure_ascii=True)
        else:
            errors = [
                _envelope_entry(issue, file=resolved_file)
                for issue in error_issues
            ]
            if not errors:
                fallback_issue = Issue(
                    phase="A",
                    severity=SEVERITY_ERROR,
                    code=INTERNAL_ERROR,
                    message="Pipeline reported errors",
                    yaml_path=None,
                    rule_id="pipeline_exception",
                )
                errors = [_envelope_entry(fallback_issue, file=resolved_file)]
            Envelope.error(
                errors=errors,
                warnings=warnings,
                command=command,
                data=data,
                started_at=started_at,
            ).emit(ensure_ascii=True)
        return 0 if ok else 1

    console.print(_status_text("Validation completed" if ok else "Validation failed", ok))
    console.print(_console_text(f"Readiness: {verdict}"))
    for phase in phases:
        for issue in phase.issues:
            if issue.code in {
                "document.invalid",
                "document.schema_unsupported",
                "field.spelling_clash",
            }:
                console.print(_console_text(f"{issue.rule_id}: {issue.message}"), soft_wrap=True)
    if cleanup_warning:
        console.print(_console_text(
            f"Warning: Outputs published; temporary cleanup failed: {cleanup_warning}"
        ))
    if evidence_dir:
        console.print(_console_text(f"Validation evidence: {evidence_dir}"), soft_wrap=True)
    if report_path:
        console.print(_console_text(f"Report: {report_path}"), soft_wrap=True)
    if yaml_path:
        console.print(_console_text(f"Updated YAML: {yaml_path}"), soft_wrap=True)
    return 0 if ok else 1


def _emit_pipeline_startup_error(
    message: str,
    *,
    out_format: str,
    command: str,
    started_at: str | None,
    file: str | Path | None = None,
    error_code: ErrorCode | None = None,
    data: dict[str, Any] | None = None,
    verdict: str = "cannot_run",
    issues: list[Any] | None = None,
    error_entries: list[dict[str, Any]] | None = None,
    warnings: list[Any] | None = None,
    issue_code: str = INTERNAL_ERROR,
    rule_id: str | None = "pipeline_exception",
    findings: list[dict[str, Any]] | None = None,
    rule_evaluations: list[dict[str, Any]] | None = None,
) -> int:
    """Emit an early pipeline or publication error in the unified envelope shape.

    Every entry in ``errors[]`` and ``warnings[]`` uses :func:`_envelope_entry`
    so startup and publication failures match dry-run and full-pipeline runs
    (gh#2874).
    """
    from ..data_model.validation.pipeline.report_schema import (  # ruff: ignore[import-outside-top-level]
        SEVERITY_ERROR,
        Issue,
    )

    payload_data = dict(data) if data else {}
    resolved_file = file if file is not None else payload_data.get("file")
    if resolved_file is not None:
        payload_data["file"] = str(resolved_file)
    payload_data.setdefault("verdict", verdict)

    if error_entries is not None:
        resolved_errors = list(error_entries)
        if findings is None:
            findings = [issue.to_finding_dict() for issue in (issues or ())]
    elif issues:
        resolved_errors = [
            _envelope_entry(issue, file=resolved_file, error_code=error_code)
            for issue in issues
        ]
        if findings is None:
            findings = [issue.to_finding_dict() for issue in issues]
    else:
        primary_issue = Issue(
            phase="A",
            severity=SEVERITY_ERROR,
            code=issue_code,
            message=message,
            yaml_path=None,
            rule_id=rule_id,
        )
        resolved_errors = [
            _envelope_entry(primary_issue, file=resolved_file, error_code=error_code)
        ]
        if findings is None:
            findings = [primary_issue.to_finding_dict()]

    payload_data["findings"] = findings
    if rule_evaluations is not None:
        payload_data["rule_evaluations"] = rule_evaluations

    resolved_warnings = [
        _envelope_entry(warn, file=resolved_file)
        for warn in (warnings or ())
    ]
    if out_format == "json":
        try:
            Envelope.error(
                errors=resolved_errors,
                warnings=resolved_warnings or None,
                command=command,
                data=payload_data,
                started_at=started_at,
            ).emit(ensure_ascii=True)
        except (TypeError, ValueError) as ser_exc:
            fallback_issue = Issue(
                phase="A",
                severity=SEVERITY_ERROR,
                code=issue_code,
                message=f"{message} (envelope serialisation fallback: {ser_exc})",
                yaml_path=None,
                rule_id=rule_id,
            )
            fallback_data: dict[str, Any] = {
                "verdict": "incomplete",
                "findings": [fallback_issue.to_finding_dict()],
            }
            if resolved_file is not None:
                fallback_data["file"] = str(resolved_file)
            if rule_evaluations is not None:
                try:
                    json.dumps(rule_evaluations, ensure_ascii=True)
                    fallback_data["rule_evaluations"] = rule_evaluations
                except (TypeError, ValueError):
                    pass
            Envelope.error(
                errors=[
                    _envelope_entry(
                        fallback_issue,
                        file=resolved_file,
                        error_code=error_code,
                    )
                ],
                command=command,
                data=fallback_data,
                started_at=started_at,
            ).emit(ensure_ascii=True)
    else:
        # Soft wrap keeps long output paths intact for copying.
        console.print(_status_text(message, ok=False), soft_wrap=True)
        console.print(_console_text(f"Readiness: {payload_data['verdict']}"))
        if payload_data.get("evidence_dir"):
            console.print(
                _console_text(f"Validation evidence: {payload_data['evidence_dir']}"),
                soft_wrap=True,
            )
    return 1


def _interrupted_publication_message(exc) -> str:
    """Describe outputs an interrupted publication could not restore."""
    lines = [str(exc)]
    for item in exc.unrestored:
        recovery = (
            f"previous copy kept at {item.backup}" if item.backup
            else "no previous copy existed; delete it"
        )
        lines.append(f"  {item.path}: {item.error} ({recovery})")
    return "\n".join(lines)


def _post_validation_error_payload(
    report: Any | None,
    failure_issue: Any,
    *,
    file: str | Path | None,
    forcing: str,
    error_code: ErrorCode,
) -> tuple[list[dict[str, Any]], list[Any], list[dict[str, Any]], list[dict[str, Any]]]:
    """Combine a post-validation failure with any completed report diagnostics.

    Preserves the completed report's errors (with their original integer
    ``ErrorCode``) and warnings in the top-level arrays, appends the failure
    entry itself, and retains ``report.findings`` and ``report.rule_evaluations``
    (falling back to :func:`_missing_run_ready_for_issues` when ``report`` is
    ``None``).
    """
    failure_entry = _envelope_entry(failure_issue, file=file, error_code=error_code)
    if report is None:
        return (
            [failure_entry],
            [],
            [failure_issue.to_finding_dict()],
            _missing_run_ready_for_issues([failure_issue], file=file, forcing=forcing),
        )
    report_errors, report_warnings = report.partition_findings()
    error_entries = [
        *(_envelope_entry(issue, file=file) for issue in report_errors),
        failure_entry,
    ]
    findings = [*report.findings, failure_issue.to_finding_dict()]
    return error_entries, report_warnings, findings, report.rule_evaluations


def _execute_pipeline(
    file,
    mode,
    forcing="on",
    science_fixes="suggest",
    out_format: str = "table",
    continue_on_error: bool = True,
):
    """Run YAML validation pipeline to validate and generate reports/YAML.

    The validation system runs structure, scientific, and model consistency
    checks and consolidates all findings into a single report and updated YAML
    file.

    When ``out_format == "json"`` the function emits the canonical SUEWS
    envelope on stdout (via :func:`_render_pipeline_result`) instead of the
    legacy text banner; the report file and updated YAML are still
    produced on disk in both modes (gh#1409 follow-up).
    """
    started_at = _now_iso()
    command_str = f"suews validate {file} --format {out_format}"
    debug = os.environ.get("SUEWS_DEBUG", "").lower() in ("1", "true", "yes")
    if debug:
        print(f"[DEBUG] _execute_pipeline called", file=sys.stderr)
        print(f"[DEBUG]   file: {file}", file=sys.stderr)
        print(f"[DEBUG]   mode: {mode}", file=sys.stderr)
        print(f"[DEBUG]   science_fixes: {science_fixes}", file=sys.stderr)

    # Ensure processor is importable
    if not all([
        _processor_validate_input_file,
        _processor_create_final_user_files,
        _processor_copy_report_with_json,
        _processor_move_report_with_json,
        _processor_unlink_report_with_json,
    ]):
        from ..data_model.validation.pipeline.report_schema import (  # ruff: ignore[import-outside-top-level]
            Issue,
            SEVERITY_ERROR,
        )

        init_message = (
            "YAML processor is unavailable. "
            "Ensure supy.data_model.validation.pipeline is present."
        )
        init_issue = Issue(
            phase="A",
            severity=SEVERITY_ERROR,
            code="validator.init_failed",
            message=init_message,
            yaml_path=None,
            rule_id="validation_initialization",
        )
        try:
            init_evals = _missing_run_ready_for_issues(
                [init_issue], file=file, forcing=forcing
            )
        except ImportError:
            init_evals = []
        return _emit_pipeline_startup_error(
            init_message,
            out_format=out_format,
            command=command_str,
            started_at=started_at,
            file=file,
            error_code=ErrorCode.PROCESSING_ERROR,
            issues=[init_issue],
            rule_evaluations=init_evals,
            verdict="incomplete",
        )

    # Validate input and prepare paths
    # The file is read once, here; every later check uses this text.
    entry_text: list[str] = []
    try:
        user_yaml_file = _processor_validate_input_file(file, text_out=entry_text)
    except Exception as e:
        input_issue = _input_file_error_issue(e)
        input_evals = _missing_run_ready_for_issues(
            [input_issue], file=file, forcing=forcing
        )
        return _emit_pipeline_startup_error(
            str(e),
            out_format=out_format,
            command=command_str,
            started_at=started_at,
            file=file,
            issues=[input_issue],
            rule_evaluations=input_evals,
            verdict="cannot_run",
        )
    source_text = entry_text[0] if entry_text else None

    from ..data_model.validation.engine import validate_for_publication
    from ..data_model.validation.pipeline.orchestrator import (
        ABCOutputError,
        ABCPublicationInterrupted,
        publish_validation_outputs,
    )
    from ..data_model.validation.pipeline.report_schema import (
        SEVERITY_ERROR,
        Issue,
    )
    from ..data_model.validation.readiness import missing_run_ready_records

    logger = logging.getLogger("SuPy")
    was_disabled = logger.disabled
    report = None
    display_file = str(file)
    try:
        if out_format == "json":
            # The configured handler may hold the original stdout stream,
            # beyond redirect_stdout. Typed reports carry these diagnostics.
            logger.disabled = True
        gate_clash_issues: list = []
        gate_prepared_entry: list = []
        (
            ok_experimental,
            restrictions_violated,
            read_error,
            _preloaded_user_data,
        ) = _experimental_features_restriction_with_data(
            user_yaml_file,
            mode,
            source_text=source_text,
            declash=True,
            first_phase="A",
            clash_issues_out=gate_clash_issues,
            prepared_entry_out=gate_prepared_entry,
        )

        prepared = gate_prepared_entry[0] if gate_prepared_entry else None
        if not ok_experimental:
            if read_error:
                refusal_issue = (
                    prepared.refusal.issues[0]
                    if prepared and prepared.refusal and prepared.refusal.issues
                    else None
                )
                if refusal_issue is not None:
                    refusal_findings = [refusal_issue.to_finding_dict()]
                    # Keep the canonical finding message so the full CLI,
                    # dry-run and MCP agree; the "Error reading YAML file:"
                    # prefix stays in the table output only.
                    refusal_entry = _envelope_entry(
                        refusal_issue, file=display_file
                    )
                    refusal_evals = [
                        *prepared.refusal.rule_evaluations,
                        *missing_run_ready_records(
                            [prepared.refusal], forcing=forcing
                        ),
                    ]
                else:
                    fallback_read_issue = Issue(
                        phase="A",
                        severity=SEVERITY_ERROR,
                        code="document.unreadable",
                        message=read_error,
                        yaml_path=None,
                        rule_id="read_error",
                    )
                    refusal_findings = [fallback_read_issue.to_finding_dict()]
                    refusal_entry = _envelope_entry(
                        fallback_read_issue, file=display_file
                    )
                    refusal_evals = _missing_run_ready_for_issues(
                        [fallback_read_issue],
                        file=display_file,
                        forcing=forcing,
                    )
                return _emit_pipeline_startup_error(
                    read_error,
                    out_format=out_format,
                    command=command_str,
                    started_at=started_at,
                    file=display_file,
                    error_entries=[refusal_entry],
                    findings=refusal_findings,
                    rule_evaluations=refusal_evals,
                    verdict="cannot_run",
                )
            if not continue_on_error:
                # The run stops here, so each value written in two places is
                # listed beside the policy error, as the library lists it.
                clash_errors = [
                    issue.to_finding_dict() for issue in gate_clash_issues
                ]
                if out_format == "json":
                    # The engine's own early-stop report, as dry-run returns
                    # it, rather than a copy assembled here (gh#2874).
                    with silent_supy_logger(), redirect_stdout(io.StringIO()):
                        early_report, _ = validate_for_publication(
                            user_yaml_file,
                            mode=mode,
                            forcing=forcing,
                            science_fixes=science_fixes,
                            continue_on_error=False,
                            source_text=source_text,
                            _prepared_entry=prepared,
                        )
                    early_error_issues, early_warning_issues = (
                        early_report.partition_findings()
                    )
                    if not early_error_issues:
                        early_error_issues = [
                            Issue(
                                phase="A",
                                severity=SEVERITY_ERROR,
                                code="scheme.experimental",
                                message=(
                                    "Configuration contains experimental features "
                                    "restricted in public mode."
                                ),
                                yaml_path=None,
                                rule_id="experimental_features",
                            )
                        ]
                    return _emit_pipeline_startup_error(
                        "Configuration contains experimental features restricted in public mode.",
                        out_format=out_format,
                        command=command_str,
                        started_at=started_at,
                        file=display_file,
                        issues=early_error_issues,
                        warnings=early_warning_issues,
                        findings=early_report.findings,
                        rule_evaluations=early_report.rule_evaluations,
                        verdict=early_report.verdict,
                        data={
                            "file": display_file,
                            "mode": mode,
                            "restrictions": restrictions_violated,
                        },
                    )
                _print_experimental_features_restriction(
                    restrictions_violated, clash_errors
                )
                return 1

        # Reports carry the diagnostics. Internal progress must never
        # contaminate the one public JSON envelope on stdout.
        with silent_supy_logger(), redirect_stdout(io.StringIO()):
            # One in-memory run; the outputs are written once, at the
            # end. Policy findings come from the engine's own check.
            report, document = validate_for_publication(
                user_yaml_file,
                mode=mode,
                forcing=forcing,
                science_fixes=science_fixes,
                continue_on_error=continue_on_error,
                source_text=source_text,
                _prepared_entry=prepared,
            )
            result = publish_validation_outputs(
                user_yaml_file,
                report.phases,
                document.text if document is not None else None,
                document.phases if document is not None else (),
                mode=mode,
                science_fixes=science_fixes,
            )
    except ABCPublicationInterrupted as exc:
        # Name the outputs left inconsistent before the interrupt
        # propagates; Click would otherwise print only "Aborted!".
        logger.disabled = was_disabled
        pub_message = _interrupted_publication_message(exc)
        pub_issue = Issue(
            phase="C" if report is not None else "A",
            severity=SEVERITY_ERROR,
            code=INTERNAL_ERROR,
            message=pub_message,
            yaml_path=None,
            rule_id="pipeline_exception",
        )
        pub_errors, pub_warnings, pub_findings, pub_evals = (
            _post_validation_error_payload(
                report,
                pub_issue,
                file=display_file,
                forcing=forcing,
                error_code=ErrorCode.FILE_WRITE_ERROR,
            )
        )
        _emit_pipeline_startup_error(
            pub_message,
            out_format=out_format,
            command=command_str,
            started_at=started_at,
            file=display_file,
            error_entries=pub_errors,
            warnings=pub_warnings,
            findings=pub_findings,
            rule_evaluations=pub_evals,
            data={
                "file": display_file,
                "evidence_dir": str(exc.evidence_dir),
                "unrestored_outputs": [
                    {
                        "path": str(item.path),
                        "error": item.error,
                        "backup": str(item.backup) if item.backup else None,
                    }
                    for item in exc.unrestored
                ],
            },
            verdict="incomplete",
        )
        raise
    except ABCOutputError as exc:
        pub_issue = Issue(
            phase="C" if report is not None else "A",
            severity=SEVERITY_ERROR,
            code=INTERNAL_ERROR,
            message=str(exc),
            yaml_path=None,
            rule_id="pipeline_exception",
        )
        pub_errors, pub_warnings, pub_findings, pub_evals = (
            _post_validation_error_payload(
                report,
                pub_issue,
                file=display_file,
                forcing=forcing,
                error_code=ErrorCode.FILE_WRITE_ERROR,
            )
        )
        return _emit_pipeline_startup_error(
            str(exc),
            out_format=out_format,
            command=command_str,
            started_at=started_at,
            file=display_file,
            error_entries=pub_errors,
            warnings=pub_warnings,
            findings=pub_findings,
            rule_evaluations=pub_evals,
            data={
                "file": display_file,
                "evidence_dir": str(exc.evidence_dir),
            },
            verdict="incomplete",
        )
    except Exception as exc:
        # Keep rollback-failure notes a non-OSError publication failure carries.
        notes = [str(note) for note in getattr(exc, "__notes__", ())]
        exc_message = "; ".join([str(exc), *notes])
        exc_issue = Issue(
            phase="C" if report is not None else "A",
            severity=SEVERITY_ERROR,
            code=INTERNAL_ERROR,
            message=exc_message,
            yaml_path=None,
            rule_id="pipeline_exception",
        )
        exc_error_code = (
            ErrorCode.FILE_WRITE_ERROR
            if (report is not None and isinstance(exc, OSError))
            else ErrorCode.PROCESSING_ERROR
        )
        exc_errors, exc_warnings, exc_findings, exc_evals = (
            _post_validation_error_payload(
                report,
                exc_issue,
                file=display_file,
                forcing=forcing,
                error_code=exc_error_code,
            )
        )
        return _emit_pipeline_startup_error(
            exc_message,
            out_format=out_format,
            command=command_str,
            started_at=started_at,
            file=display_file,
            error_entries=exc_errors,
            warnings=exc_warnings,
            findings=exc_findings,
            rule_evaluations=exc_evals,
            data={"file": display_file},
            verdict="incomplete",
        )
    finally:
        logger.disabled = was_disabled

    return _render_pipeline_result(
        result.phases,
        result.report_path,
        result.yaml_path,
        out_format=out_format,
        command=command_str,
        started_at=started_at,
        evidence_dir=result.evidence_dir,
        cleanup_warning=result.cleanup_warning,
        file=display_file,
    )


def main():
    """Main entry point."""
    cli()


if __name__ == "__main__":
    main()
