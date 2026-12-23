"""One validation report as the entries of the ``suews validate`` JSON envelope.

The report comes from :func:`supy.data_model.validation.engine.validate`; this
module only presents it. Each entry is the finding as the report holds it
(:meth:`Issue.to_finding_dict`), with the file it belongs to, the integer
``code`` and ``code_name`` that tools dispatch on, and the finding's problem
code in ``issue_code``.
"""

from __future__ import annotations

from typing import Any

from ..data_model.validation.pipeline.report_schema import (
    SEVERITY_ERROR,
    Issue,
    ValidationReport,
    json_safe,
)
from ..data_model.validation.problem_codes import INTERNAL_ERROR
from .json_output import ErrorCode

# A document finding maps by its problem code; any other finding by the class
# its check stamped on it (``Issue._envelope_error``), else by ``_VALUE_CODES``,
# else VALIDATION_FAILED.
_DOCUMENT_CODES = {
    "document.yaml_syntax": "INVALID_YAML",
    "document.not_mapping": "INVALID_YAML",
    "document.not_found": "FILE_NOT_FOUND",
    "document.schema_unsupported": "SCHEMA_VERSION_MISMATCH",
}
# The model check stamps the class on these two, and does not run where an
# earlier check has stopped the validation (gh#3098).
_VALUE_CODES = {
    "scheme.unknown_name": "INVALID_VALUE",
    "value.wrong_type": "TYPE_ERROR",
}

_NO_CAUSE = "Pipeline reported errors"


def envelope_code(issue: Issue | None = None) -> dict[str, Any]:
    """Return the envelope's ``code`` and ``code_name`` for *issue*.

    A model-check finding carries the class its check reported
    (``TYPE_ERROR``, ``INVALID_VALUE`` or ``MISSING_REQUIRED_FIELD``); a read
    failure carries ``FILE_READ_ERROR`` or ``INVALID_YAML``; a failed write
    of the outputs carries ``FILE_WRITE_ERROR``. A value of the wrong type or
    an unknown scheme name has the same class whichever check found it. With
    no finding, or any other finding, the class is ``VALIDATION_FAILED``.
    """
    name = None
    if issue is not None:
        name = (
            _DOCUMENT_CODES.get(issue.code)
            or issue._envelope_error
            or _VALUE_CODES.get(issue.code)
        )
    code = ErrorCode[name] if name else ErrorCode.VALIDATION_FAILED
    return {"code": code.value, "code_name": code.name}


def entry(issue: Issue, file: str) -> dict[str, Any]:
    """Return *issue*, found in *file*, as one envelope entry."""
    return {
        **issue.to_finding_dict(),
        "file": file,
        **envelope_code(issue),
        "issue_code": issue.code,
    }


def _no_cause_entry(file: str) -> dict[str, Any]:
    """Return an entry for an invalid report whose findings name no cause.

    It is not a finding: the report is left as it is, and no rule is
    claimed.
    """
    return entry(
        Issue(
            phase="A",
            severity=SEVERITY_ERROR,
            code=INTERNAL_ERROR,
            message=_NO_CAUSE,
            category="PIPELINE",
        ),
        file,
    )


def render(
    report: ValidationReport, file: str, publication: Any = None
) -> dict[str, Any]:
    """Present *report* for *file*, and *publication* when the outputs were written.

    On the full command *report* is the publisher's (``publication.report``),
    which holds a failed publication as one of its findings; only the
    warning for a failed clean-up after publishing is taken from
    *publication*.

    Returns
    -------
    dict
        ``record``, the file's entry in the envelope's ``data`` (``file``,
        ``valid``, ``error_count``, ``verdict``, ``findings`` and
        ``rule_evaluations``); ``errors``, the blocking findings; and
        ``warnings``, the warnings and then a failed clean-up after
        publishing. Everything is JSON-safe.
    """
    blocking, warning_issues = report.partition_findings()
    errors = [entry(issue, file) for issue in blocking]
    if not errors and report.has_errors:
        errors.append(_no_cause_entry(file))
    warnings = [entry(issue, file) for issue in warning_issues]
    cleanup = getattr(publication, "cleanup_issue", None)
    if cleanup is not None:
        warnings.append(entry(cleanup, file))
    record = {
        "file": file,
        "valid": not errors,
        "error_count": len(errors),
        "verdict": report.verdict,
        "findings": report.findings,
        "rule_evaluations": report.rule_evaluations,
    }
    return json_safe({"record": record, "errors": errors, "warnings": warnings})
