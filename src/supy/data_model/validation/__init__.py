"""SUEWS Data Model Validation Module.

Provides the unified :class:`ValidationEngine` / :func:`validate_config` API,
shared validation rules, and core validation utilities.
"""

# Re-export package-level utilities for use by submodules
# This avoids deep relative imports like '...._env' in pipeline modules
from ..._env import logger_supy

# Core validation utilities
from .core.utils import (
    check_missing_params,
    validate_only_when_complete,
    warn_missing_params,
)

# Three-valued rule applicability
from .applicability import (
    RuleApplicability,
    decide_catalogue_applicability,
    decide_rule_applicability,
    gating_switches_for_catalogue,
)

# Public validation engine & report schema
from .engine import (
    ValidationEngine,
    ValidationOptions,
    build_experimental_feature_issues,
    check_public_mode_restrictions,
    validate,
    validate_config,
)

# File-handling utilities
from .pipeline.orchestrator import (
    validate_input_file,
)
from .pipeline.patch_normaliser import (
    PatchConflict,
    PatchConflictError,
    detect_patch_conflicts,
)
from .catalogue import (
    CANONICAL_BLOCKING_TABLE,
    RuleEvaluationRecord,
    RuleMetadata,
    STATIC_RULE_CATALOGUE,
    ValidationProfile,
    blocking_for_profile,
    build_recheck_dependency_graph,
    build_rule_dependency_graph,
    compute_config_verdict,
    compute_rule_verdict,
    resolve_rule_execution_order,
)
from .pipeline.report_schema import (
    Issue,
    PhaseReport,
    ValidationReport,
)
from .readiness import (
    RUN_READY_RULE_IDS,
    ReadinessSummary,
    assess_simulation_readiness,
    combine_verdicts,
    evaluate_runtime_readiness_for_config,
    summarise_readiness,
)

__all__ = [
    "CANONICAL_BLOCKING_TABLE",
    "Issue",
    "PatchConflict",
    "PatchConflictError",
    "PhaseReport",
    "RUN_READY_RULE_IDS",
    "ReadinessSummary",
    "RuleApplicability",
    "RuleEvaluationRecord",
    "RuleMetadata",
    "STATIC_RULE_CATALOGUE",
    "ValidationEngine",
    "ValidationOptions",
    "ValidationProfile",
    "ValidationReport",
    "assess_simulation_readiness",
    "blocking_for_profile",
    "build_experimental_feature_issues",
    "build_recheck_dependency_graph",
    "build_rule_dependency_graph",
    "check_missing_params",
    "check_public_mode_restrictions",
    "combine_verdicts",
    "compute_config_verdict",
    "compute_rule_verdict",
    "decide_catalogue_applicability",
    "decide_rule_applicability",
    "detect_patch_conflicts",
    "evaluate_runtime_readiness_for_config",
    "gating_switches_for_catalogue",
    "logger_supy",
    "resolve_rule_execution_order",
    "summarise_readiness",
    "validate",
    "validate_config",
    "validate_input_file",
    "validate_only_when_complete",
    "warn_missing_params",
]
