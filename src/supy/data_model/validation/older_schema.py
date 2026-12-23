"""Check a configuration file as written against an older saved JSON Schema.

This is the structural check that ``validate_single_file`` runs for a schema
version other than the current one. It is not the engine's verdict: the engine
reads only the current schema.
:func:`~supy.data_model.validation.engine.validate` runs it when
``ValidationOptions.structural_schema`` is set.
"""

from __future__ import annotations

from collections.abc import Mapping, Sequence
from functools import cache
from pathlib import Path
from typing import Any

import jsonschema
import yaml

from ..core._yaml_io import GraphError, load_user_yaml
from ..core.physics_families import flatten_physics_in_config
from .catalogue.rules_core import RuleEvaluationRecord, compute_rule_verdict
from .pipeline.report_schema import SEVERITY_ERROR, Issue, PhaseReport
from .problem_codes import FIELD_MISSING, INTERNAL_ERROR
from .read_conditions import absent_field_code
from .readiness import missing_run_ready_records

RULE_ID = "older_schema_validation"

_RANGE_KEYWORDS = frozenset({
    "minimum",
    "maximum",
    "exclusiveMinimum",
    "exclusiveMaximum",
    "minItems",
    "maxItems",
    "minLength",
    "maxLength",
})
#: Keywords looked for, in order, among the branches of a failed
#: ``anyOf``/``oneOf`` whose instance is not a mapping.
_BRANCH_KEYWORDS = ("enum", "const", *sorted(_RANGE_KEYWORDS), "anyOf", "oneOf")


@cache
def schema_for_version(version: str) -> Mapping[str, Any]:
    """Return the saved JSON Schema for *version*, generated once per process.

    A failure to generate it is raised and not cached, so each file checked
    against that version reports it.
    """
    from ..configuration.publisher import generate_json_schema  # ruff: ignore[import-outside-top-level]

    return generate_json_schema(version=version)


def _required_error_problem(error, *, parent_path: tuple[str, ...] = ()) -> str:
    """Name the problem of a schema ``required`` error by the field's read condition.

    The missing key is the first required property the instance lacks; its
    path is the error's path with that key appended (gh#2870).
    """
    instance = error.instance if isinstance(error.instance, dict) else {}
    required = error.validator_value if error.validator == "required" else ()
    absent = [key for key in required or () if key not in instance]
    if not absent:
        return FIELD_MISSING
    path = ".".join([*parent_path, *(str(part) for part in error.path), str(absent[0])])
    return absent_field_code(path, unresolved=FIELD_MISSING)


def _enum_instance_is_compatible(instance, allowed, *, is_physics: bool) -> bool:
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


def _branch_problem(error, parts: tuple[str, ...]) -> str | None:
    """Name the problem of a failed ``anyOf``/``oneOf`` from its branches."""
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
    for kw in _BRANCH_KEYWORDS:
        for sub in context:
            if sub.validator == kw:
                return _older_schema_error_problem(sub, parent_path=parts)
    sub_validators = {sub.validator for sub in context}
    if sub_validators and sub_validators <= {"type"}:
        return "value.wrong_type"
    return None


def _older_schema_error_problem(error, *, parent_path: tuple[str, ...] = ()) -> str:
    """Name the problem of a saved-schema ``jsonschema`` error by keyword (gh#2870)."""
    parts = parent_path + tuple(str(part) for part in error.path)
    validator = error.validator
    if validator == "required":
        return _required_error_problem(error, parent_path=parent_path)
    if validator in {"type", "enum", "const", "anyOf", "oneOf"} and (
        error.instance is None and parts
    ):
        return absent_field_code(".".join(parts), unresolved=FIELD_MISSING)
    if validator == "type":
        return "value.wrong_type"
    if validator == "additionalProperties":
        return "field.unknown"
    if validator in _RANGE_KEYWORDS:
        return "value.out_of_range"
    if validator in {"enum", "const"}:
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
        problem = _branch_problem(error, parts)
        if problem is not None:
            return problem
    return "value.invalid"


def _envelope_class(message: str) -> str:
    """Return the envelope error class the check gave by the error's message."""
    lowered = message.lower()
    if "required" in lowered:
        return "MISSING_REQUIRED_FIELD"
    if "type" in lowered:
        return "TYPE_ERROR"
    return "INVALID_VALUE"


def _yaml_path(parts: Sequence[Any]) -> str | None:
    """Write a ``jsonschema`` error path as a YAML path from the document root."""
    out = ""
    for part in parts:
        if isinstance(part, int) and not isinstance(part, bool):
            out += f"[{part}]"
        else:
            out += f".{part}" if out else str(part)
    return out or None


def _issue(code: str, message: str, rule_id: str, **kwargs: Any) -> Issue:
    return Issue(
        phase="A",
        severity=SEVERITY_ERROR,
        code=code,
        message=message,
        category="PIPELINE",
        rule_id=rule_id,
        **kwargs,
    )


def _schema_issue(error) -> Issue:
    # The integer code keeps its message-based mapping; the problem code is
    # named from the failing keyword, not from the message, which can quote
    # the user's own value (gh#2870).
    return _issue(
        _older_schema_error_problem(error),
        error.message,
        RULE_ID,
        yaml_path=_yaml_path(error.path),
        _rooted=True,
        _envelope_error=_envelope_class(error.message),
    )


def internal_error_issue(message: str) -> Issue:
    """Report that the older-schema check itself failed."""
    return _issue(
        INTERNAL_ERROR,
        f"Validation could not finish: {message}",
        RULE_ID,
        verdict="incomplete",
    )


def _load(path: Path) -> Any:
    """Read *path* as YAML with the loader the check has always used.

    The whole text is decoded before it is parsed: the YAML reader decodes a
    stream block by block, and reports a bad byte after the first block as a
    syntax error.
    """
    text = path.read_text(encoding="utf-8")
    try:
        return load_user_yaml(text)
    except (yaml.YAMLError, GraphError):
        raise
    except ValueError as exc:
        raise yaml.YAMLError(str(exc)) from exc


def _check(path: Path, schema: Mapping[str, Any], issues: list[Issue]) -> str:
    """Check *path* against *schema*, appending findings to *issues*.

    Returns how the check ended: ``"completed"``, or ``"parse_failed"`` when
    the file could not be found, read or parsed as YAML. A file that cannot
    be read is ``read_error``, as on every other route: ``INVALID_YAML``
    when it is not UTF-8 text, else ``FILE_READ_ERROR``. An unexpected error
    is raised, after the findings gathered before it were appended.
    """
    try:
        config = _load(path)
    except GraphError as exc:
        issues.append(_issue("document.invalid", str(exc), "invalid_document"))
        return "parse_failed"
    except yaml.YAMLError as exc:
        # A duplicated key stays pathless here, as it always was.
        issues.append(_issue("document.yaml_syntax", str(exc), "yaml_parse_error"))
        return "parse_failed"
    except FileNotFoundError as exc:
        # Worded as the current-schema routes word it (engine).
        issues.append(
            _issue("document.not_found", f"File not found: {exc}", "file_not_found")
        )
        return "parse_failed"
    except UnicodeDecodeError as exc:
        issues.append(
            _issue(
                "document.unreadable",
                f"File is not valid UTF-8 text: {path} ({exc})",
                "read_error",
                _envelope_error="INVALID_YAML",
            )
        )
        return "parse_failed"
    except (OSError, ValueError) as exc:  # ValueError: a NUL character in the path
        issues.append(
            _issue(
                "document.unreadable",
                str(exc),
                "read_error",
                _envelope_error="FILE_READ_ERROR",
            )
        )
        return "parse_failed"
    flatten_physics_in_config(config)
    for error in jsonschema.Draft7Validator(schema).iter_errors(config):
        issues.append(_schema_issue(error))
    return "completed"


def _record(issues: list[Issue], ended: str, error: str | None) -> dict[str, Any]:
    count = sum(1 for issue in issues if issue.rule_id == RULE_ID)
    if ended == "incomplete":
        record = RuleEvaluationRecord(
            rule_id=RULE_ID, status="incomplete", issue_count=count, error=error
        )
    elif ended == "parse_failed":
        record = RuleEvaluationRecord(
            rule_id=RULE_ID, status="blocked", reason="parse_failed"
        )
    else:
        record = RuleEvaluationRecord(
            rule_id=RULE_ID,
            status="completed",
            verdict=compute_rule_verdict(status="completed", has_issue=bool(count)),
            blocks=bool(count),
            issue_count=count,
        )
    return record.to_dict()


def structural_phase(
    path: Path,
    schema: Mapping[str, Any] | None,
    *,
    generation_error: str | None = None,
    refusal: Issue | None = None,
) -> PhaseReport:
    """Check the file at *path* against an older *schema* as one phase report.

    *refusal* is the finding that refused the file before it was read (a
    name that is not ``.yml`` or ``.yaml``); the check is then blocked.
    *generation_error* says why the schema could not be generated; the file
    is then not read. An unexpected error inside the check is reported as a
    ``validator.internal_error`` finding after the findings gathered before
    it, and the rule's record is ``incomplete``. Forcing and checkpoint are
    not checked: the run-ready records say so.
    """
    issues: list[Issue] = []
    error: str | None = None
    if refusal is not None:
        issues.append(refusal)
        ended = "parse_failed"
    elif generation_error is not None:
        error = generation_error
        issues.append(internal_error_issue(error))
        ended = "incomplete"
    else:
        try:
            ended = _check(path, schema or {}, issues)
        except Exception as exc:
            error = f"{type(exc).__name__}: {exc}" if str(exc) else type(exc).__name__
            issues.append(internal_error_issue(error))
            ended = "incomplete"
    phase = PhaseReport(phase="A", issues=issues, yaml_in=str(path))
    phase.extra["rule_evaluations"] = [
        _record(issues, ended, error),
        *missing_run_ready_records([phase], forcing="off"),
    ]
    return phase
