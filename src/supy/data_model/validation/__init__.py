"""SUEWS Data Model Validation Module.

Provides the unified :class:`ValidationEngine` / :func:`validate_config` API,
shared validation rules, core utilities, and the three-phase validation
pipeline (Phase A, B, C, and orchestrator).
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
    build_experimental_feature_issues,
    check_public_mode_restrictions,
    validate_config,
)

# Pipeline facades (retained for backward compatibility)
from .pipeline.orchestrator import (
    run_phase_a,
    run_phase_b,
    run_phase_c,
    setup_output_paths,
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
from .pipeline.renderers import (
    LEGACY_PHASE_DEPRECATION_MESSAGE,
    PHASE_FAILURE_ERROR_CODES,
    render_phase_compat_dict,
    render_phase_compat_report,
    warn_legacy_phase_deprecation,
)
from .pipeline.report_schema import (
    LEGACY_CODE_ALIASES,
    Issue,
    PhaseReport,
    ValidationReport,
    resolve_legacy_code,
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
    "LEGACY_CODE_ALIASES",
    "LEGACY_PHASE_DEPRECATION_MESSAGE",
    "PHASE_FAILURE_ERROR_CODES",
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
    "render_phase_compat_dict",
    "render_phase_compat_report",
    "resolve_legacy_code",
    "resolve_rule_execution_order",
    "run_phase_a",
    "run_phase_b",
    "run_phase_c",
    "setup_output_paths",
    "summarise_readiness",
    "validate_config",
    "validate_input_file",
    "validate_only_when_complete",
    "warn_legacy_phase_deprecation",
    "warn_missing_params",
]
