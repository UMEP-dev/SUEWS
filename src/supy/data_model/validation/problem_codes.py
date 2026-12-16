"""Problem codes carried by validator findings (gh#2870).

A finding says WHERE (``yaml_path``), WHAT problem (``code``) and WHICH rule
found it (``rule_id``). ``code`` is a lowercase ``domain.problem`` name chosen
by the producer that detects the problem. It names the kind of problem, never
the field, the validation stage, the action taken or the rule, and the same
problem carries the same code whichever rule or route reports it.

This module holds the form every code takes and the codes the validator
itself branches on. It imports nothing from the validator, so any module can
use it.
"""

from __future__ import annotations

import re

#: The form of a problem code: two lowercase ASCII segments.
PROBLEM_CODE_RE = re.compile(r"^[a-z][a-z0-9_]*\.[a-z][a-z0-9_]*$")

#: A rule that could not run to completion.
RULE_FAILED = "validator.rule_failed"
#: A rule skipped because a field it reads is invalid.
RULE_SKIPPED = "validator.rule_skipped"
#: A passing check.
CHECK_PASSED = "validator.check_passed"
#: The validator itself failed, rather than finding a problem in the input.
INTERNAL_ERROR = "validator.internal_error"

#: The configuration file could not be read as a YAML document at all.
PARSE_FAILURE_CODES = frozenset({
    "document.yaml_syntax",
    "document.not_mapping",
    "document.not_found",
})


def is_problem_code(code: object) -> bool:
    """Whether *code* has the form of a problem code."""
    return isinstance(code, str) and PROBLEM_CODE_RE.fullmatch(code) is not None
