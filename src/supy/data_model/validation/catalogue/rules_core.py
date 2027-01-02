"""The rule catalogue: how a validation rule is declared and run.

A rule is one function below one ``RulesRegistry.add_rule`` block in a
``*_rules`` module of this package. The block says what the catalogue needs to
know about the rule, so a new rule needs no entry in any other source file::

    @RulesRegistry.add_rule(
        "building_height_positive",
        title="Building height above zero",  # its heading in the rulebook
        category="LAND_COVER",
        blocking_class="advisory",
        reads=property_paths("land_cover.bldgs.sfr"),
        judges_alone=property_paths("land_cover.bldgs.bldgh"),
        when=_has_buildings,
        when_description="sites where bldgs.sfr > 0",
        codes=("value.out_of_range",),  # codes that exist already
        own_codes={"building.no_height": "The buildings have no height."},
    )
    def validate_building_height(context):
        '''Say in the rulebook's words what the rule asks for.'''
        return [ValidationResult(...)]

:class:`RuleMetadata` explains each argument, and ``catalogue.waiting`` how a
rule says which fields must be usable before it runs. ``context`` is a
:class:`ValidationContext`. It cannot be changed, and the blocks in it are read
only: test for ``Mapping`` (``collections.abc``), not for ``dict``.
"""

from collections.abc import Callable, Collection, Iterable, Mapping, Sequence
from dataclasses import dataclass, field, fields, replace
from functools import lru_cache, partial
import logging
from types import MappingProxyType
from typing import Any, Literal, Optional

from ..applicability import (
    RuleApplicability,
    SwitchInspection,
    canonical_switch_path,
    decide_rule_applicability,
    display_switch_path,
    inspect_switches,
    publish_unconditional_switch_errors,
)
from ...core.field_errors import InvalidFieldValue
from ..problem_codes import (
    CHECK_PASSED,
    HOW_TO_ADD_A_CODE,
    RULE_FAILED,
    SHARED_EXECUTION_CODES,
    declare_problem_codes,
    is_known_problem_code,
)
from ..rules.typed_view import (
    Frozen,
    SiteView,
    TypedConfigView,
    stebbs_switch as _switch,
)
from ..read_conditions import absent_field_code, compile_activation_graph
from ..rules.site_kernels import switch_value_code
from ..pipeline.document import ConfigPatch, deep_freeze, thaw_copy
from ..saved_state import is_saved_number, name_saved_values, with_saved_states
from ..deciding_rules import REPLACED, joined, judge_rules, judged_once, rules_decide
from .field_paths import STEBBS_PARAMETER_PATHS, field_paths, property_paths
from .waiting import WaitsFor, need_part


logger = logging.getLogger("supy.data_model")


VALID_SEVERITIES = {
    "ERROR",
    "WARNING",
    "SUGGESTION",
    "APPLIED_FIX",
    "INFO",
    "PASS",
}

FixKind = Literal["none", "unique", "multiple"]
RuleKind = Literal["check", "diagnostic"]
RuleLevel = Literal["config_runnable", "run_ready"]
EvaluationStatus = Literal["completed", "incomplete", "not_applicable", "blocked"]
EvaluationReason = Literal[
    "inapplicable_physics",
    "disabled",
    "invalid_input",
    "deferred_input",
    "backend_unavailable",
    "parse_failed",
    "upstream_failed",
]
RuleVerdict = Literal[
    "auto_fix",
    "suggest",
    "choose",
    "needs_input",
    "notice",
    "incomplete",
]
ConfigVerdict = Literal[
    "cannot_run",
    "incomplete",
    "partial",
    "config_runnable",
    "run_ready",
]
BlockingClass = Literal[
    "invariant",
    "experimental_feature",
    "inactive_scheme",
    "advisory",
]

VALID_FIX_KINDS: frozenset[str] = frozenset({"none", "unique", "multiple"})
VALID_RULE_KINDS: frozenset[str] = frozenset({"check", "diagnostic"})
VALID_RULE_LEVELS: frozenset[str] = frozenset({"config_runnable", "run_ready"})
VALID_EVALUATION_STATUSES: frozenset[str] = frozenset({
    "completed",
    "incomplete",
    "not_applicable",
    "blocked",
})
VALID_REASONS_BY_STATUS: Mapping[str, frozenset[str]] = MappingProxyType({
    "not_applicable": frozenset({"inapplicable_physics", "disabled"}),
    "blocked": frozenset({
        "invalid_input",
        "deferred_input",
        "backend_unavailable",
        "parse_failed",
        "upstream_failed",
    }),
})
VALID_EVALUATION_REASONS: frozenset[str] = frozenset().union(
    *VALID_REASONS_BY_STATUS.values()
)
VALID_RULE_VERDICTS: frozenset[str] = frozenset({
    "auto_fix",
    "suggest",
    "choose",
    "needs_input",
    "notice",
    "incomplete",
})
VALID_CONFIG_VERDICTS: frozenset[str] = frozenset({
    "cannot_run",
    "incomplete",
    "partial",
    "config_runnable",
    "run_ready",
})
VALID_PROFILES: frozenset[str] = frozenset({"public", "dev"})
VALID_BLOCKING_CLASSES: frozenset[str] = frozenset({
    "invariant",
    "experimental_feature",
    "inactive_scheme",
    "advisory",
})

# Single source of truth for blocking-vs-warning policy across profiles
# (Decision 37 / #2348 Open Decision 5 / #2363):
# - ``invariant``: engine-crashing or invalidating invariants block in all profiles.
# - ``experimental_feature``: using an experimental scheme (STEBBS, snow) blocks
#   in ``public`` and warns in ``dev``. A wrong value in the inputs of an active
#   experimental scheme is an ``invariant``: the model refuses it in every mode.
# - ``inactive_scheme``: parameters belonging to inactive physical schemes are
#   skipped across all profiles (#2363).
# - ``advisory``: Tier-2 scientific guidance never blocks.
CANONICAL_BLOCKING_TABLE: Mapping[str, Mapping[str, bool]] = MappingProxyType({
    "invariant": MappingProxyType({"public": True, "dev": True}),
    "experimental_feature": MappingProxyType({"public": True, "dev": False}),
    "inactive_scheme": MappingProxyType({"public": False, "dev": False}),
    "advisory": MappingProxyType({"public": False, "dev": False}),
})


def blocking_for_profile(
    blocking_class: str,
    profile: str = "public",
) -> bool:
    """Look up blocking policy in :data:`CANONICAL_BLOCKING_TABLE`."""
    if blocking_class not in CANONICAL_BLOCKING_TABLE:
        raise ValueError(
            f"Unknown blocking_class {blocking_class!r}; "
            f"expected one of {sorted(VALID_BLOCKING_CLASSES)}"
        )
    mode = str(profile).lower()
    if mode not in VALID_PROFILES:
        raise ValueError(
            f"Unknown validation profile {profile!r}; "
            f"expected one of {sorted(VALID_PROFILES)}"
        )
    return CANONICAL_BLOCKING_TABLE[blocking_class][mode]


@dataclass(frozen=True, slots=True)
class RuleMetadata:
    """Declarative metadata for one rule in the validator rule catalogue.

    Every rule declares its blocking policy (backed by
    :data:`CANONICAL_BLOCKING_TABLE`), fix cardinality, physics-changing and
    destructive flags, field dependency footprint (``reads`` / ``writes`` /
    ``depends_on``), applicability predicate (``when``), and readiness level.

    ``reads`` names each field the check reads, most easily as
    ``field_paths`` patterns. A block is named only where the check asks
    whether that block is there. ``test_validator_field_reads.py`` compares the
    declaration with what the check reads when it runs.

    ``judges_alone`` and ``judges_together`` name the fields the check can find
    fault with: alone when the finding rests on the field's own value (given,
    of the right type, in range, one of the allowed options), together when it
    rests on how the value compares with other fields or with other sites. A
    field may be in both. They are added to ``reads``, which then only needs to
    name what the check uses without judging: the labels of a site, the scheme
    switches and fractions that decide whether the check applies. A judged
    block whose fields are read one by one is not added to ``reads`` itself.

    ``judges_on_load`` names further fields that are judged under this rule's ID
    outside its own check, while the file is loaded. A diagnostic, which has no
    check, names its fields here too. They are not added to ``reads``: a wrong
    value in one of them does not stop the check.

    The field coverage page of the rulebook lists the judged fields.

    ``waits_for`` says which fields must be usable before the check runs. Left
    out, it is every field in ``reads``. ``catalogue.waiting`` describes the
    other ways to say it. ``reports_itself`` takes a site and the path of a
    refused field below it, and returns whether the check reports that value
    itself, in which case it does not wait for it.

    ``title`` names the rule in the generated rulebook. ``codes`` names every
    problem code the rule can report. A code that the rule introduces is written
    in ``own_codes`` instead, with what it means, and is added to ``codes``.

    ``needs`` names the fields that the check judges only where the run needs
    them, such as those whose absence it reports. Each says in the data model
    when that is (``required_when``, ``core.read_when``), and the check takes it
    from there: it applies where one of them is needed at some site, waits for
    what decides that, and asks ``context.needs`` about each. They are added to
    ``judges_alone``.

    ``description`` is the user-facing explanation rendered in the generated
    validation rulebook (``docs/generate_rulebook_rst.py``). Rules registered
    through ``RulesRegistry.add_rule`` may leave it empty, in which case
    the rulebook uses the rule function's docstring instead; catalogue-only
    entries without a rule function must set it.
    """

    rule_id: str
    category: str = "GENERAL"
    blocking_class: BlockingClass = "invariant"
    fix: FixKind = "none"
    physics: bool = False
    destructive: bool = False
    reads: tuple[str, ...] = ()
    writes: tuple[str, ...] = ()
    depends_on: tuple[str, ...] = ()
    read_when_paths: tuple[str, ...] = ()
    switch_paths: tuple[str, ...] = ()
    when: Callable[[TypedConfigView], bool] | None = None
    when_description: str = "always"
    level: RuleLevel = "config_runnable"
    description: str = ""
    kind: RuleKind = "check"
    codes: tuple[str, ...] = ()
    needs: tuple[str, ...] = ()
    judges_alone: tuple[str, ...] = ()
    judges_together: tuple[str, ...] = ()
    judges_on_load: tuple[str, ...] = ()
    title: str = ""
    own_codes: Mapping[str, str] = field(default_factory=dict)
    waits_for: WaitsFor | None = None
    reports_itself: Callable[[SiteView, tuple[str, ...]], bool] | None = None

    def __post_init__(self) -> None:
        if self.blocking_class not in VALID_BLOCKING_CLASSES:
            raise ValueError(
                f"Rule {self.rule_id!r}: invalid blocking_class {self.blocking_class!r}"
            )
        if self.fix not in VALID_FIX_KINDS:
            raise ValueError(
                f"Rule {self.rule_id!r}: invalid fix kind {self.fix!r}; "
                f"expected one of {sorted(VALID_FIX_KINDS)}"
            )
        if self.level not in VALID_RULE_LEVELS:
            raise ValueError(
                f"Rule {self.rule_id!r}: invalid level {self.level!r}; "
                f"expected one of {sorted(VALID_RULE_LEVELS)}"
            )
        if self.kind not in VALID_RULE_KINDS:
            raise ValueError(
                f"Rule {self.rule_id!r}: invalid kind {self.kind!r}; "
                f"expected one of {sorted(VALID_RULE_KINDS)}"
            )
        if isinstance(self.codes, (str, bytes)):
            raise TypeError(
                f"Rule {self.rule_id!r}: codes must be a sequence of problem codes, "
                f"not {type(self.codes).__name__}"
            )
        codes_tuple = tuple(self.codes)
        unknown_codes = [
            c
            for c in codes_tuple
            if c not in self.own_codes and not is_known_problem_code(c)
        ]
        if unknown_codes:
            raise ValueError(
                f"Rule {self.rule_id!r}: unknown problem code(s) {unknown_codes!r}; "
                f"{HOW_TO_ADD_A_CODE} (gh#2870)."
            )
        if self.own_codes:
            others = (c for c in codes_tuple if c not in self.own_codes)
            codes_tuple = tuple(sorted((*others, *self.own_codes)))
        reserved_codes = [
            c for c in codes_tuple if c in SHARED_EXECUTION_CODES or c == CHECK_PASSED
        ]
        if reserved_codes:
            raise ValueError(
                f"Rule {self.rule_id!r}: codes must contain only the rule's own "
                f"problem codes, not shared lifecycle code(s) {reserved_codes!r}"
            )
        if len(set(codes_tuple)) != len(codes_tuple):
            seen_codes: set[str] = set()
            duplicates: list[str] = []
            for code in codes_tuple:
                if code in seen_codes and code not in duplicates:
                    duplicates.append(code)
                seen_codes.add(code)
            raise ValueError(
                f"Rule {self.rule_id!r}: duplicate problem code(s) {duplicates!r}"
            )
        object.__setattr__(self, "needs", tuple(self.needs))
        judged = dict.fromkeys((*self.judges_alone, *self.needs))
        object.__setattr__(self, "judges_alone", tuple(judged))
        object.__setattr__(self, "judges_together", tuple(self.judges_together))
        object.__setattr__(self, "judges_on_load", tuple(self.judges_on_load))
        named = tuple(
            dict.fromkeys((*self.reads, *self.judges_alone, *self.judges_together))
        )
        object.__setattr__(
            self,
            "reads",
            tuple(
                path
                for path in named
                if path in self.reads
                or not any(other.startswith(f"{path}.") for other in named)
            ),
        )
        object.__setattr__(self, "writes", tuple(self.writes))
        object.__setattr__(self, "depends_on", tuple(self.depends_on))
        object.__setattr__(self, "read_when_paths", tuple(self.read_when_paths))
        object.__setattr__(self, "switch_paths", tuple(self.switch_paths))
        object.__setattr__(self, "codes", codes_tuple)
        if self.needs and self.switch_paths:
            raise ValueError(
                f"Rule {self.rule_id!r}: with needs, switch_paths would let one wrong "
                "option hold back values that it does not decide about; leave it out"
            )
        if self.waits_for is not None and not callable(self.waits_for):
            if not isinstance(self.waits_for, tuple) or not all(
                any(_field_paths_overlap(read, path) for read in self.reads)
                for path in self.waits_for
            ):
                raise ValueError(
                    f"Rule {self.rule_id!r}: waits_for must be a tuple of paths that "
                    f"the rule reads, or of blocks that hold them, not "
                    f"{self.waits_for!r}"
                )
        declare_problem_codes(self.rule_id, self.own_codes, codes_tuple)
        object.__setattr__(self, "own_codes", MappingProxyType(dict(self.own_codes)))

    @property
    def is_conditional(self) -> bool:
        """Return True when this rule is gated by schema read conditions or a guard."""
        return bool(self.read_when_paths or self.needs or self.when is not None)

    def blocks(self, profile: str = "public") -> bool:
        """Return whether an issue emitted by this rule blocks under *profile*."""
        return blocking_for_profile(self.blocking_class, profile)

    def applies(self, view: TypedConfigView) -> bool:
        """Evaluate schema read conditions, switch dependencies, and ``when`` guard."""
        invalid: dict[str, InvalidFieldValue] = {}
        decision = decide_rule_applicability(self, view, invalid_out=invalid)
        if decision.value == "unknown":
            first_path = decision.blocked_by[0]
            raise invalid.get(
                first_path,
                InvalidFieldValue(
                    first_path,
                    f"{first_path} has an invalid value.",
                    code="value.invalid",
                ),
            )
        return decision.value == "applies"

    def requires_consent(self) -> bool:
        """Return True when a fix from this rule requires explicit user consent."""
        return self.fix == "multiple" or (
            self.fix == "unique" and (self.physics or self.destructive)
        )


@dataclass(frozen=True, slots=True)
class RuleEvaluationRecord:
    """Execution status and verdict recorded for one evaluated rule."""

    rule_id: str
    status: EvaluationStatus
    verdict: RuleVerdict | None = None
    blocks: bool = False
    issue_count: int = 0
    error: str | None = None
    blocked_by: tuple[str, ...] = ()
    reason: EvaluationReason | None = None

    def __post_init__(self) -> None:
        if self.status not in VALID_EVALUATION_STATUSES:
            raise ValueError(
                f"Invalid evaluation status {self.status!r}; "
                f"expected one of {sorted(VALID_EVALUATION_STATUSES)}"
            )
        object.__setattr__(self, "blocked_by", tuple(self.blocked_by))
        if self.verdict is not None and self.verdict not in VALID_RULE_VERDICTS:
            raise ValueError(
                f"Invalid rule verdict {self.verdict!r}; "
                f"expected one of {sorted(VALID_RULE_VERDICTS)}"
            )
        if self.status in VALID_REASONS_BY_STATUS:
            allowed = VALID_REASONS_BY_STATUS[self.status]
            if self.reason not in allowed:
                raise ValueError(
                    f"Evaluation status {self.status!r} requires reason in "
                    f"{sorted(allowed)}; got {self.reason!r}"
                )
            if self.status == "not_applicable" and self.blocked_by:
                raise ValueError(
                    "blocked_by is only recorded on a blocked rule"
                )
            if (
                self.status == "blocked"
                and self.reason == "invalid_input"
                and not self.blocked_by
            ):
                raise ValueError(
                    "blocked_by must be non-empty when status='blocked' "
                    "and reason='invalid_input'"
                )
        else:
            if self.reason is not None:
                raise ValueError(
                    f"reason must be None when status={self.status!r}; "
                    f"got {self.reason!r}"
                )
            if self.blocked_by:
                raise ValueError(
                    "blocked_by is only recorded on a blocked rule"
                )
        if self.status == "incomplete":
            object.__setattr__(self, "verdict", "incomplete")
            object.__setattr__(self, "blocks", True)

    def to_dict(self) -> dict[str, Any]:
        """Return a JSON-serialisable dictionary representation.

        ``reason`` is included only when set, and ``blocked_by`` only when
        non-empty on a blocked rule.
        """
        out: dict[str, Any] = {
            "rule_id": self.rule_id,
            "status": self.status,
            "verdict": self.verdict,
            "blocks": self.blocks,
            "issue_count": self.issue_count,
            "error": self.error,
        }
        if self.reason is not None:
            out["reason"] = self.reason
        if self.blocked_by:
            out["blocked_by"] = list(self.blocked_by)
        return out


def compute_rule_verdict(
    *,
    status: str,
    has_issue: bool,
    fix: str = "none",
    physics: bool = False,
    destructive: bool = False,
    blocks: bool = True,
) -> RuleVerdict | None:
    """Compute a rule's Tree-1 verdict separately from whether a fix was applied.

    Decision tree (#2348 Tree 1):
    1. Did the rule finish? If ``status == "incomplete"``, return ``"incomplete"``
       (always blocks; never treated as a pass).
    2. If not applicable, blocked, or no issue found, return ``None``.
    3. Fix cardinality:
       - ``"none"`` -> ``"needs_input"`` if blocking else ``"notice"``.
       - ``"multiple"`` -> ``"choose"``.
       - ``"unique"`` -> ``"suggest"`` if ``physics`` or ``destructive`` else
         ``"auto_fix"``.
    """
    if status == "incomplete":
        return "incomplete"
    if status in {"not_applicable", "blocked"} or not has_issue:
        return None
    if fix == "none":
        return "needs_input" if blocks else "notice"
    if fix == "multiple":
        return "choose"
    if fix == "unique":
        return "suggest" if (physics or destructive) else "auto_fix"
    raise ValueError(f"Unknown fix kind {fix!r}; expected one of {sorted(VALID_FIX_KINDS)}")


_MANDATORY_COMPLETED_CONFIG_RULES: frozenset[str] = frozenset({
    "experimental_features",
    "schema_completeness",
    "pydantic_model",
    "critical_physics_nulls",
    "land_cover_sum_kernel",
})
_MANDATORY_ACCOUNTED_CONFIG_RULES: frozenset[str] = frozenset({
    "vertical_layer_dimensions",
})
_REQUIRED_RUN_READY_RULES: frozenset[str] = frozenset({
    "forcing_data",
    "run_period",
    "restart_readiness",
    "backend_readiness",
})


def _has_full_run_ready_evidence(
    rule_evaluations: Sequence[RuleEvaluationRecord | Mapping[str, Any]],
) -> bool:
    """Return True when all four ``run_ready`` checks completed without blocking."""
    completed_clean: set[str] = set()
    for record in rule_evaluations:
        if isinstance(record, RuleEvaluationRecord):
            rid = record.rule_id
            status = record.status
            blocks = record.blocks
            verdict = record.verdict
        else:
            rid = record.get("rule_id")
            status = record.get("status")
            blocks = bool(record.get("blocks", False))
            verdict = record.get("verdict")
        if (
            isinstance(rid, str)
            and rid in _REQUIRED_RUN_READY_RULES
            and status == "completed"
            and not blocks
            and verdict != "needs_input"
        ):
            completed_clean.add(rid)
    return _REQUIRED_RUN_READY_RULES.issubset(completed_clean)


def _snapshot_required_config_rules() -> tuple[frozenset[str], frozenset[str]]:
    """Return ``(required_completed, required_accounted)`` rule IDs for ``config_runnable``."""
    required_completed = set(_MANDATORY_COMPLETED_CONFIG_RULES)
    required_accounted = set(_MANDATORY_ACCOUNTED_CONFIG_RULES)
    for rid in RulesRegistry.rules:
        meta = RulesRegistry.get_metadata(rid)
        if meta.level != "config_runnable":
            continue
        if not meta.is_conditional:
            required_completed.add(rid)
        else:
            required_accounted.add(rid)
    return frozenset(required_completed), frozenset(required_accounted)


def _has_full_config_completion_evidence(
    rule_evaluations: Sequence[RuleEvaluationRecord | Mapping[str, Any]],
    *,
    required_completed: frozenset[str] | None = None,
    required_accounted: frozenset[str] | None = None,
) -> bool:
    """Return True when evaluations account for all mandatory ``config_runnable`` rules.

    Unconditional checks (Phase A ``experimental_features`` and
    ``schema_completeness``, Phase C ``pydantic_model``,
    ``critical_physics_nulls``, and ``land_cover_sum_kernel``, plus all
    unconditional Phase B validation rules registered on ``RulesRegistry``)
    must have ``status == "completed"``. Conditional checks
    (``vertical_layer_dimensions`` and predicate-gated Phase B validation rules
    with ``when is not None``) must be explicitly accounted for with ``status``
    in ``{"completed", "not_applicable"}``. A rule recorded as ``blocked``
    counts as neither.
    """
    statuses: dict[str, set[str]] = {}
    for record in rule_evaluations:
        if isinstance(record, RuleEvaluationRecord):
            status = record.status
            rid = record.rule_id
        else:
            status = record.get("status")
            rid = record.get("rule_id")
        if isinstance(rid, str) and isinstance(status, str):
            statuses.setdefault(rid, set()).add(status)
    if not statuses:
        return False

    if required_completed is None or required_accounted is None:
        snap_completed, snap_accounted = _snapshot_required_config_rules()
        if required_completed is None:
            required_completed = snap_completed
        if required_accounted is None:
            required_accounted = snap_accounted

    for rid in required_completed:
        if "completed" not in statuses.get(rid, ()):
            return False
    for rid in required_accounted:
        if not (statuses.get(rid, set()) & {"completed", "not_applicable"}):
            return False
    return True


def compute_config_verdict(
    *,
    parse_failed: bool = False,
    rule_evaluations: Sequence[RuleEvaluationRecord | Mapping[str, Any]] = (),
    issues: Sequence[Any] = (),
    config_checked: bool | None = None,
    run_ready_checked: bool = False,
    forcing_checked: bool = False,
    period_checked: bool = False,
    restart_checked: bool = False,
    backend_checked: bool = False,
) -> ConfigVerdict:
    """Compute the whole-configuration Tree-2 verdict (#2348 Tree 2).

    Outcomes in priority order:
    1. Parsing fails -> ``"cannot_run"``.
    2. Any rule failed to run to completion -> ``"incomplete"``.
    3. Any blocking issue remains -> ``"cannot_run"``.
    4. Required configuration phases (A, B, C) did not all run to completion
       (when ``config_checked=False``, or ``config_checked=None`` without
       completed evaluation evidence covering Phases A, B, and C) -> ``"partial"``.
    5. Otherwise -> ``"run_ready"`` only when explicit completion evidence is
       present for all four runtime-readiness checks (forcing, period, restart,
       and backend) or ``run_ready_checked=True`` is explicitly attested by the
       execution runtime; otherwise ``"config_runnable"``.
    """
    if parse_failed:
        return "cannot_run"

    for record in rule_evaluations:
        rec_status = (
            record.status
            if isinstance(record, RuleEvaluationRecord)
            else record.get("status")
        )
        if rec_status == "incomplete":
            return "incomplete"

    for issue in issues:
        verdict = getattr(issue, "verdict", None)
        if verdict == "incomplete" or getattr(issue, "code", None) == RULE_FAILED:
            return "incomplete"

    for record in rule_evaluations:
        if isinstance(record, RuleEvaluationRecord):
            rec_status = record.status
            rec_blocks = record.blocks
            rec_verdict = record.verdict
        else:
            rec_status = record.get("status")
            rec_blocks = bool(record.get("blocks", False))
            rec_verdict = record.get("verdict")
        if rec_status == "completed" and (
            rec_blocks or rec_verdict == "needs_input"
        ):
            return "cannot_run"

    for issue in issues:
        severity = str(getattr(issue, "severity", getattr(issue, "status", "")) or "").upper()
        if severity == "ERROR":
            return "cannot_run"

    config_complete = (
        _has_full_config_completion_evidence(rule_evaluations)
        if config_checked is None
        else bool(config_checked)
    )
    if not config_complete:
        return "partial"

    all_readiness_checked = (
        run_ready_checked
        or (forcing_checked and period_checked and restart_checked and backend_checked)
        or _has_full_run_ready_evidence(rule_evaluations)
    )
    return "run_ready" if all_readiness_checked else "config_runnable"


_COMPACT_SITE_ENTRY_FIELDS: frozenset[str] = frozenset({
    "properties",
    "initial_states",
    "name",
    "gridiv",
})


@lru_cache(maxsize=8192)
def _split_field_path_segments(path: str) -> tuple[str, ...]:
    """Split a dotted/bracketed schema field pattern into non-empty segments.

    Compact site-entry paths that omit the site-index wildcard (for example
    ``sites.properties.land_cover`` or ``sites.initial_states``) are normalised
    to include the ``*`` site wildcard (``sites.*.properties.land_cover``) so
    they align consistently with indexed (``sites[0].properties.*``) and
    explicit-wildcard (``sites.*.properties.*`` / ``sites[*].properties.*``)
    footprints.
    """
    cleaned = path.strip().strip(".")
    if not cleaned:
        return ()
    segments: list[str] = []
    for raw_part in cleaned.split("."):
        if not raw_part:
            continue
        idx = 0
        while idx < len(raw_part):
            open_pos = raw_part.find("[", idx)
            if open_pos == -1:
                tail = raw_part[idx:]
                if tail:
                    segments.append(tail)
                break
            head = raw_part[idx:open_pos]
            if head:
                segments.append(head)
            close_pos = raw_part.find("]", open_pos + 1)
            if close_pos == -1:
                segments.append(raw_part[open_pos:])
                break
            inner = raw_part[open_pos + 1 : close_pos]
            if inner:
                segments.append(inner)
            idx = close_pos + 1
    if (
        len(segments) >= 2
        and segments[0] == "sites"
        and segments[1] in _COMPACT_SITE_ENTRY_FIELDS
    ):
        segments.insert(1, "*")
    return tuple(segments)


def _field_paths_overlap(path_a: str, path_b: str | tuple[str, ...]) -> bool:
    """Return True when two dotted schema field patterns overlap (segment- and wildcard-aware).

    Supports exact segments, single-segment ``*`` wildcards (including ``[*]``
    bracket wildcards), multi-segment ``**`` wildcards, compact ``sites.*``
    aliases (e.g. ``sites.properties.*``), and ancestor/descendant prefix
    containment.
    """
    segs_a = _split_field_path_segments(path_a)
    concrete = isinstance(path_b, tuple)
    segs_b = path_b if concrete else _split_field_path_segments(path_b)
    if not segs_a or not segs_b:
        return False
    if concrete and "**" not in segs_a:
        return all(a in {"*", b} for a, b in zip(segs_a, segs_b, strict=False))

    memo: dict[tuple[int, int], bool] = {}

    def _match(i: int, j: int) -> bool:
        key = (i, j)
        if key in memo:
            return memo[key]
        if i == len(segs_a) or j == len(segs_b):
            memo[key] = True
            return True
        sa = segs_a[i]
        sb = segs_b[j]
        if sa == "**":
            res = _match(i + 1, j) or _match(i, j + 1)
        elif not concrete and sb == "**":
            res = _match(i, j + 1) or _match(i + 1, j)
        elif sa == "*" or (not concrete and sb == "*") or sa == sb:
            res = _match(i + 1, j + 1)
        else:
            res = False
        memo[key] = res
        return res

    return _match(0, 0)


def normalise_field_path(path: str) -> str:
    """Return *path* as a dotted path with bracketed indices folded in.

    ``sites[0].properties.lat`` and ``sites.0.properties.lat`` both become
    ``sites.0.properties.lat``, so paths from different reporters compare.
    """
    return ".".join(_split_field_path_segments(path))


def field_label(segments: tuple[str, ...]) -> str:
    """Format a location for display only, after structural matching."""
    return "".join(
        f"[{part}]" if part.isdecimal() else ("." if i else "") + part
        for i, part in enumerate(segments)
    )


def blocking_field_paths(
    reads: Iterable[str], invalid_paths: Iterable[str | tuple[str, ...]]
) -> tuple[str, ...]:
    """Return the invalid paths a rule's ``reads`` footprint depends on, in order.

    A read and an invalid path match when one is the other, an ancestor of the
    other, or matches it through a ``*`` or ``**`` wildcard
    (:func:`_field_paths_overlap`). So an invalid ``sites.0.properties.irrigation``
    blocks a read of ``sites.*.properties.irrigation.ie_start``, and an
    invalid ``sites.1.properties.lat`` blocks ``sites.*.properties.lat``: a rule
    using concrete paths can evaluate each site independently.
    """
    reads = tuple(reads)
    blocked: list[str] = []
    for path in invalid_paths:
        segments = _split_field_path_segments(path) if isinstance(path, str) else path
        if any(_field_paths_overlap(read, segments) for read in reads):
            label = path if isinstance(path, str) else field_label(segments)
            if label not in blocked:
                blocked.append(label)
    return tuple(blocked)


def _find_unknown_prerequisite_error(
    catalogue: Mapping[str, RuleMetadata],
    root_rid: str,
) -> ValueError | None:
    """Return a ``ValueError`` if *root_rid* (or any reachable prerequisite) references an unknown rule."""
    visited: set[str] = set()
    stack: list[str] = [root_rid]
    while stack:
        rid = stack.pop()
        if rid in visited or rid not in catalogue:
            continue
        visited.add(rid)
        unknown = [dep for dep in catalogue[rid].depends_on if dep not in catalogue]
        if unknown:
            unknown_str = ", ".join(repr(dep) for dep in unknown)
            if rid == root_rid:
                return ValueError(
                    f"Rule {rid!r} declares unknown prerequisite(s) not in "
                    f"catalogue: {unknown_str}"
                )
            return ValueError(
                f"Rule {root_rid!r} depends on {rid!r}, which declares unknown "
                f"prerequisite(s) not in catalogue: {unknown_str}"
            )
        for dep in catalogue[rid].depends_on:
            if dep not in visited:
                stack.append(dep)
    return None


def build_rule_dependency_graph(
    catalogue: Mapping[str, RuleMetadata],
    rule_ids: Sequence[str] | None = None,
) -> dict[str, tuple[str, ...]]:
    """Build explicit + read-after-write execution dependency edges for *catalogue*.

    Rule ``B`` depends on rule ``A`` when:
    - ``A`` is listed in ``B.depends_on``, OR
    - ``A.writes`` overlaps ``B.reads`` (for ``A != B``) and ``B`` is not already
      an explicit prerequisite (direct or transitive ``depends_on`` ancestor) of
      ``A``.

    Raises
    ------
    ValueError
        If any selected rule (or any of its transitive ``depends_on``
        prerequisites) references a rule ID absent from *catalogue*.
    """
    selected = (
        [rid for rid in rule_ids if rid in catalogue]
        if rule_ids is not None
        else list(catalogue.keys())
    )
    selected_set = set(selected)

    for rid in selected:
        err = _find_unknown_prerequisite_error(catalogue, rid)
        if err is not None:
            raise err

    # Precompute transitive explicit depends_on ancestors across the full
    # catalogue so post-fix recheck feedback edges never form cycles with
    # execution dependencies (even when an intermediate rule is outside
    # selected_set).
    explicit_ancestors: dict[str, set[str]] = {}

    def _ancestors_of(rid: str) -> set[str]:
        if rid in explicit_ancestors:
            return explicit_ancestors[rid]
        visited: set[str] = set()
        stack = [
            dep
            for dep in catalogue[rid].depends_on
            if dep in catalogue and dep != rid
        ]
        while stack:
            cur = stack.pop()
            if cur in visited:
                continue
            visited.add(cur)
            stack.extend(
                dep
                for dep in catalogue[cur].depends_on
                if dep in catalogue and dep != cur and dep not in visited
            )
        explicit_ancestors[rid] = visited
        return visited

    for rid in selected:
        _ancestors_of(rid)

    graph: dict[str, tuple[str, ...]] = {}
    for rid in selected:
        meta = catalogue[rid]
        deps: list[str] = []
        seen: set[str] = set()
        for dep in meta.depends_on:
            if dep in selected_set and dep not in seen:
                deps.append(dep)
                seen.add(dep)
        if meta.reads:
            for other_id in selected:
                if other_id == rid or other_id in seen:
                    continue
                if rid in explicit_ancestors[other_id]:
                    continue
                other_meta = catalogue[other_id]
                if not other_meta.writes:
                    continue
                # A post-check fix planner (one with explicit check prerequisites)
                # feeds into recheck rather than preceding pure read-only check
                # rules in initial execution order.
                if other_meta.depends_on and not meta.writes:
                    continue
                # Avoid inferring a mutual cycle when both rules write into the
                # other's reads (those are independent planners sharing a subtree).
                if meta.writes and any(
                    _field_paths_overlap(w_path, r_path)
                    for w_path in meta.writes
                    for r_path in other_meta.reads
                ):
                    continue
                if any(
                    _field_paths_overlap(w_path, r_path)
                    for w_path in other_meta.writes
                    for r_path in meta.reads
                ):
                    deps.append(other_id)
                    seen.add(other_id)
        graph[rid] = tuple(deps)
    return graph


def resolve_rule_execution_order(
    catalogue: Mapping[str, RuleMetadata],
    preferred_order: Sequence[str] | None = None,
    *,
    rule_ids: Sequence[str] | None = None,
) -> tuple[str, ...]:
    """Topologically sort rules respecting dependency edges and *preferred_order* tie-breaks.

    Parameters
    ----------
    catalogue : Mapping[str, RuleMetadata]
        Full rule catalogue used to validate ``depends_on`` references and
        derive execution edges.
    preferred_order : Sequence[str], optional
        Tie-breaking order for independent rules.
    rule_ids : Sequence[str], optional
        Optional subset of rule IDs from *catalogue* to order while validating
        prerequisites against the full *catalogue*.

    Raises
    ------
    ValueError
        If any rule declares an unknown prerequisite or the dependency graph
        contains a cycle.
    """
    allowed = (
        {rid for rid in rule_ids if rid in catalogue}
        if rule_ids is not None
        else set(catalogue)
    )
    ordered_ids: list[str] = []
    seen: set[str] = set()
    for rid in preferred_order or ():
        if rid in allowed and rid not in seen:
            ordered_ids.append(rid)
            seen.add(rid)
    for rid in (rule_ids if rule_ids is not None else catalogue):
        if rid in allowed and rid not in seen:
            ordered_ids.append(rid)
            seen.add(rid)

    graph = build_rule_dependency_graph(catalogue, ordered_ids)
    rank = {rid: idx for idx, rid in enumerate(ordered_ids)}
    indegree = {rid: len(deps) for rid, deps in graph.items()}
    dependents: dict[str, list[str]] = {rid: [] for rid in ordered_ids}
    for rid, deps in graph.items():
        for dep in deps:
            dependents[dep].append(rid)

    ready = sorted((rid for rid, deg in indegree.items() if deg == 0), key=rank.__getitem__)
    result: list[str] = []
    while ready:
        current = ready.pop(0)
        result.append(current)
        for nxt in dependents[current]:
            indegree[nxt] -= 1
            if indegree[nxt] == 0:
                ready.append(nxt)
        ready.sort(key=rank.__getitem__)

    if len(result) != len(ordered_ids):
        cyclic = sorted(rid for rid, deg in indegree.items() if deg > 0)
        raise ValueError(
            f"Rule dependency graph contains a cycle involving: {', '.join(cyclic)}"
        )
    return tuple(result)


def _site_structure_value(yaml_data: Any, site_idx: int | None, param: str) -> Any:
    """Return the value a ``site_structure`` refusal names, ``None`` when null."""
    sites = yaml_data.get("sites") if isinstance(yaml_data, Mapping) else None
    if site_idx is None:
        return sites
    if isinstance(sites, Mapping):
        return list(sites.values())[site_idx]
    if isinstance(sites, (list, tuple)):
        return sites[site_idx]
    return sites


def _when_stebbs_capacitance_default(view: TypedConfigView) -> bool:
    """Guard: STEBBS capacitance selects default mode (``capacitance == 0``)."""
    from ..core.yaml_helpers import read_stebbs_master  # ruff: ignore[import-outside-top-level]

    if view.physics.rejected or read_stebbs_master(view.physics.raw).shape in {"mixed_malformed_block", "unreadable_nested_enabled"}:
        return False
    raw_cap = view.physics.stebbs_block.get("capacitance", 0)
    code = _switch(view, "capacitance")
    if code is None:
        raise InvalidFieldValue(
            "model.physics.stebbs.capacitance",
            f"model.physics.stebbs.capacitance has invalid value {raw_cap!r}.",
            code=switch_value_code(raw_cap, "model.physics.stebbs.capacitance"),
        )
    return code == 0


# Canonical catalogue metadata for built-in structural, forcing,
# model-compatibility, and scientific fix rules.
STATIC_RULE_CATALOGUE: Mapping[str, RuleMetadata] = MappingProxyType({
    "experimental_features": RuleMetadata(
        rule_id="experimental_features",
        title="Experimental schemes in use",
        description=(
            "Checks whether ``model.physics`` enables an experimental scheme "
            "(STEBBS, or snow with ``snow_use: enabled``). Each one is a blocking "
            "error in the ``public`` profile and a non-blocking warning in the "
            "``dev`` profile."
        ),
        category="POLICY",
        blocking_class="experimental_feature",
        fix="none",
        judges_alone=("model.physics.snow_use", "model.physics.stebbs.enabled"),
        switch_paths=("model.physics.stebbs.enabled", "model.physics.snow_use"),
        when_description="always",
        level="config_runnable",
        codes=("scheme.experimental",),
    ),
    "schema_completeness": RuleMetadata(
        rule_id="schema_completeness",
        title="Configuration completeness",
        description=(
            "Compares the configuration with the ``SUEWSConfig`` schema, skipping "
            "parameters of inactive schemes. Missing physics options are blocking "
            "errors; other missing fields without a default, and keys that are not "
            "in the schema, are warnings. A value that the model needs is an "
            "error when the file leaves it out, also when another field in the "
            "same file is refused for an unknown name, an outdated name or a "
            "wrong value. It stays a warning where the refused field may decide "
            "whether the value is needed: a physics option, a surface fraction, "
            "a whole block, or an unknown name that holds a block. "
            "When ``storage_heat`` is left out, only "
            "``storage_heat`` is reported as missing: whether ``ohm_inc_qf`` has to "
            "be written is asked once the storage heat scheme is chosen. When an "
            "unknown key is a unique, "
            "high-confidence typo of a strictly absent sibling key (excluding explicit "
            "nulls, known legacy renames, moved paths, and unknown keys strictly closer "
            "to an already-present valid sibling), it is consolidated with that missing "
            "finding into a single ``field.unknown`` finding with a rename suggestion, "
            "promoting severity to a blocking error when the absorbed missing finding "
            "is an error. Outdated parameter names are not renamed: "
            "they are keys not in the schema, and the model check refuses them as "
            "the loader does. Observed soil "
            "moisture set the legacy way is a blocking error until the "
            "configuration is converted."
        ),
        category="STRUCTURE",
        blocking_class="invariant",
        fix="none",
        reads=("model", "sites"),
        writes=("model", "sites"),
        when_description="always",
        level="config_runnable",
        codes=(
            "config.unavailable",
            "field.legacy_name",
            "field.missing",
            "field.needed_by_scheme",
            "field.unknown",
        ),
    ),
    "vertical_layer_dimensions": RuleMetadata(
        rule_id="vertical_layer_dimensions",
        reports_itself=lambda _site, path: (
            path
            in {
                ("properties", "vertical_layers"),
                ("properties", "vertical_layers", "ndepth"),
            }
        ),
        title="Vertical layer dimensions",
        description=(
            "Applies when vertical layers are in use (EHC storage heat or SPARTACUS "
            "radiation). Each site's ``vertical_layers.nlayer`` must be an integer "
            "from 1 to 15; ``building_frac`` and ``building_scale`` must have "
            "``nlayer`` entries and ``height`` ``nlayer`` + 1. With SPARTACUS, "
            "``veg_frac``, ``veg_scale``, ``veg_ext``, ``roofs``, ``walls`` and the "
            "initial-state ``roofs`` and ``walls`` are checked too. Every length "
            "mismatch is a blocking error; arrays that are too short are padded "
            "with nulls for the user to fill in."
        ),
        category="STRUCTURE",
        blocking_class="invariant",
        fix="none",
        reads=field_paths(
            "sites.*.{name,gridiv}",
            "model.physics.{net_radiation,storage_heat}",
        ),
        judges_alone=property_paths(
            "vertical_layers",
            "vertical_layers.{building_frac,building_scale,height,ndepth,nlayer,"
            "veg_ext,veg_frac,veg_scale}",
            "vertical_layers.roofs.*.{alb,emis,roof_albedo_dir_mult_fact,state_limit,"
            "wet_threshold}",
            "vertical_layers.walls.*.{alb,emis,state_limit,wall_specular_frac,"
            "wet_threshold}",
        ),
        judges_together=(
            *field_paths("sites.*.initial_states.{roofs,walls}"),
            *property_paths(
                "vertical_layers.{building_frac,building_scale,height,nlayer,roofs,"
                "veg_ext,veg_frac,veg_scale,walls}",
            ),
        ),
        read_when_paths=("sites.*.properties.vertical_layers",),
        when_description="vertical_layers active (EHC or SPARTACUS)",
        level="config_runnable",
        codes=(
            "field.missing",
            "field.needed_by_scheme",
            "value.not_allowed",
            "value.not_finite",
            "value.out_of_range",
            "value.wrong_order",
            "value.wrong_type",
            "vertical_layers.dimension_mismatch",
            "vertical_layers.too_many",
        ),
    ),
    "site_gridiv_unique": RuleMetadata(
        rule_id="site_gridiv_unique",
        title="Unique site identifiers",
        description=(
            "In a configuration with two or more sites, every site must have "
            "a distinct effective ``gridiv`` (where an omitted ``gridiv`` "
            "takes the model default of ``1``). Duplicate effective ``gridiv`` "
            "values are rejected at configuration level before forcing checks "
            "run, naming each conflicting ID and all site indices that share "
            "it once. Explicit ``null`` or non-integer ``gridiv`` values are "
            "left to schema/model field validation."
        ),
        category="SITE",
        blocking_class="invariant",
        fix="none",
        judges_together=("sites.*.gridiv",),
        when=lambda view: len(view.sites) > 1,
        when_description="when two or more sites are configured",
        level="config_runnable",
        codes=("site.duplicate_gridiv",),
    ),
    "forcing_data": RuleMetadata(
        rule_id="forcing_data",
        title="Forcing files readable and valid",
        description=(
            "When forcing checks are enabled, each forcing file named in "
            "``model.control.forcing`` must exist, load, and pass the forcing "
            "checks for the selected physics, and the forcing must cover the run "
            "from ``model.control.start_time`` to ``model.control.end_time``. "
            "Failures are blocking errors. With ``SUEWS_VALIDATOR=graph`` a file is "
            "also held against the sun: sunshine in it while it is night at a site is "
            "a warning. A null file entry means forcing is "
            "supplied at run time; it is reported as a warning and the check is "
            "deferred (recorded as ``blocked`` with reason ``deferred_input``)."
        ),
        category="FORCING",
        blocking_class="invariant",
        fix="none",
        reads=field_paths(
            "model.physics.{emissions,laimethod,net_radiation,snow_use,soil_moisture,"
            "storage_heat,water_use}",
        ),
        judges_alone=("model.control.forcing.file",),
        judges_together=field_paths(
            "model.control.forcing.file",
            "model.control.{end_time,start_time,tstep}",
        ),
        when_description="forcing validation enabled",
        level="run_ready",
        codes=(
            "forcing.invalid",
            "forcing.runtime_warning",
            "forcing.sunshine_at_night",
            "forcing.timestep_mismatch",
        ),
    ),
    "run_period": RuleMetadata(
        rule_id="run_period",
        title="Forcing covers the run period",
        description=(
            "Loads the forcing as a run would (resampled to "
            "``model.control.tstep``, with several files merged), cuts it to the "
            "run period between ``model.control.start_time`` and "
            "``model.control.end_time``, and repeats the forcing checks on that "
            "period. Any failure is a blocking error. Runs only when forcing checks "
            "are enabled and ``forcing_data`` passed."
        ),
        category="FORCING",
        blocking_class="invariant",
        fix="none",
        reads=field_paths(
            "model.physics.{emissions,laimethod,net_radiation,snow_use,soil_moisture,"
            "storage_heat,water_use}",
        ),
        judges_together=field_paths(
            "model.control.forcing.file",
            "model.control.{end_time,start_time,tstep}",
        ),
        when_description="forcing validation enabled",
        level="run_ready",
        codes=("forcing.run_period",),
    ),
    "restart_readiness": RuleMetadata(
        rule_id="restart_readiness",
        title="Restart and streaming output settings",
        description=(
            "Checks that site ``gridiv`` values are unique and that the "
            "streaming-output settings under ``model.control.output`` are valid. "
            "When a checkpoint is supplied, it must match the sites' grids, use the "
            "timestep ``model.control.tstep``, continue from the start of the "
            "forcing, and pass the simulation backend's preflight check. A run "
            "can continue from a saved state only if the state has the same "
            "number of vertical layers as the configuration, for every storage "
            "heat method. Each failure is a blocking error."
        ),
        category="RUNTIME",
        blocking_class="invariant",
        fix="none",
        judges_together=field_paths(
            "sites.*.gridiv",
            "model.control.forcing.timestamp_reference",
            "model.control.output.{freq,groups,include_provisional,stream_chunk,"
            "timestamp_reference}",
            "model.control.tstep",
        ),
        when_description="run-ready evaluation enabled",
        level="run_ready",
        codes=(
            "config.unavailable",
            "runtime.restart_grid_mismatch",
            "runtime.restart_invalid",
        ),
    ),
    "backend_readiness": RuleMetadata(
        rule_id="backend_readiness",
        title="Simulation engine available",
        description=(
            "Checks that the compiled simulation backend can be imported and that "
            "its output layout is compatible. When validating a YAML file, a "
            "missing backend marks the check as ``blocked`` "
            "(``backend_unavailable``); when assessing a loaded "
            "simulation, it is a blocking error."
        ),
        category="RUNTIME",
        blocking_class="invariant",
        fix="none",
        reads=(),
        when_description="run-ready evaluation enabled",
        level="run_ready",
        codes=("runtime.backend_unavailable",),
    ),
    "pydantic_model": RuleMetadata(
        rule_id="pydantic_model",
        title="Field types and value limits",
        description=(
            "Builds a ``SUEWSConfig`` from the configuration and reports each "
            "data-model validation error as a blocking error. An unknown key that "
            "is a renamed legacy field is reported with its new name; an unknown key "
            "that uniquely matches a strictly absent sibling typo (excluding explicit "
            "nulls, legacy renames, moved paths, and unknown keys strictly closer to "
            "an already-present valid sibling) is merged with the missing-field finding "
            "into one ``field.unknown`` error carrying a rename suggestion, omitting the "
            "schema-version drift note (which stays attached to unmatched unknown keys). "
            "``vertical_layers.nlayer`` values above 15 are reported as "
            "``vertical_layers.too_many``. Input "
            "rejected while preparing the model, and failures of the final "
            "engine-contract check, are blocking errors too."
        ),
        category="CONFIG_CONSISTENCY",
        blocking_class="invariant",
        fix="none",
        reads=("model", "sites"),
        when_description="always",
        level="config_runnable",
        codes=(
            "config.unavailable",
            "field.missing",
            "field.needed_by_scheme",
            "field.unknown",
            "profile.bad_keys",
            "profile.incomplete",
            "scheme.unknown_name",
            "validator.internal_error",
            "value.invalid",
            "value.not_allowed",
            "value.not_finite",
            "value.out_of_range",
            "value.wrong_type",
            "vertical_layers.too_many",
        ),
    ),
    "critical_physics_nulls": RuleMetadata(
        rule_id="critical_physics_nulls",
        title="Physics options not left empty",
        description=(
            "Checks the required physics options in ``model.physics`` and, when "
            "STEBBS is active, the STEBBS switches under ``model.physics.stebbs`` "
            "(``ohm_inc_qf`` is skipped unless storage heat is ``ohm`` or "
            "``dyohm_building``, which read it). An option set "
            "explicitly to null is a blocking error. An option that is left out "
            "altogether is reported by ``physics_params``."
        ),
        category="CONFIG_CONSISTENCY",
        blocking_class="invariant",
        fix="none",
        judges_alone=field_paths(
            "model.physics.stebbs.{capacitance,enabled,setpoint}",
            "model.physics.{emissions,frontal_area_index,net_radiation,ohm_inc_qf,"
            "roughness_length_heat,roughness_length_momentum,roughness_sublayer,"
            "roughness_sublayer_level,snow_use,soil_moisture,stability,storage_heat,"
            "surface_conductance,water_use}",
        ),
        when_description="always",
        level="config_runnable",
        codes=("field.missing", "field.needed_by_scheme", "value.wrong_type"),
    ),
    "land_cover_sum_kernel": RuleMetadata(
        rule_id="land_cover_sum_kernel",
        title="Surface fractions sum to one",
        description=(
            "The seven surface fractions (``sfr``) of a site must sum to 1. Only a "
            "difference that computer rounding can cause (up to 0.000001) is "
            "accepted. When the difference is no more than 0.0001, the message "
            "gives the corrected value for one surface. All-zero, non-finite or "
            "out-of-range fractions are also blocking errors."
        ),
        category="LAND_COVER",
        blocking_class="invariant",
        fix="none",
        reads=("sites.*.gridiv",),
        judges_alone=property_paths("land_cover.<surface>.sfr"),
        judges_together=property_paths("land_cover.<surface>.sfr"),
        when_description="always",
        level="config_runnable",
        codes=(
            "field.missing",
            "field.needed_by_scheme",
            "land_cover.all_fractions_zero",
            "land_cover.fraction_drift",
            "land_cover.fraction_sum",
            "value.not_finite",
            "value.out_of_range",
            "value.wrong_type",
        ),
    ),
    # Scientific fix planners (consent-gated when physics=True or destructive=True)
    "land_cover_fraction_fix": RuleMetadata(
        rule_id="land_cover_fraction_fix",
        title="Surface fraction rounding fix",
        description=(
            "When a site's surface fractions do not sum to 1.0 but the difference "
            "is no more than 1e-4, proposes adding the remainder to the ``sfr`` of the "
            "largest surface whose adjustment does not cross a building- or "
            "canopy-fraction threshold, so that the fractions sum to exactly 1.0."
        ),
        category="LAND_COVER",
        blocking_class="advisory",
        fix="unique",
        physics=False,
        destructive=False,
        reads=("sites.*.gridiv",),
        judges_together=property_paths("land_cover.<surface>.sfr"),
        writes=("sites.*.properties.land_cover",),
        depends_on=("land_cover",),
        when_description="surface fractions off by no more than 1e-4",
        level="config_runnable",
        codes=("land_cover.fraction_drift", "validator.fix_oscillation"),
    ),
    "initial_state_temperatures": RuleMetadata(
        rule_id="initial_state_temperatures",
        title="Initial temperatures from climate",
        description=(
            "Using the CRU monthly mean air temperature for the site's ``lat`` and "
            "``lng`` in the month of the start date, proposes initial surface "
            "``temperature`` (all layers), ``tsfc`` and ``tin``, including those of "
            "the initial-state ``roofs`` and ``walls``. With STEBBS enabled, also "
            "proposes the initial indoor and outdoor air temperatures and the "
            "monthly and annual air-temperature metrics. Only fields that are "
            "present and differ from the target are changed."
        ),
        category="SEASONAL",
        blocking_class="advisory",
        fix="unique",
        physics=True,
        destructive=False,
        reads=("sites.*.gridiv", "model.physics.stebbs.enabled"),
        judges_together=(
            *field_paths(
                "model.control.start_time",
                "sites.*.initial_states.<surface>.{temperature,tin,tsfc}",
                "sites.*.initial_states.{roofs,walls}.*.{temperature,tin,tsfc}",
            ),
            *property_paths(
                "stebbs.{temperature_air_indoor_initial,"
                "temperature_air_outdoor_initial}",
                "{lat,lng,temperature_air_annual_mean,"
                "temperature_air_month_mean_diffmax}",
            ),
        ),
        writes=(
            "sites.*.initial_states",
            "sites.*.properties.stebbs",
            "sites.*.properties.temperature_air_annual_mean",
            "sites.*.properties.temperature_air_month_mean_diffmax",
        ),
        depends_on=("geographic",),
        switch_paths=("model.physics.stebbs.enabled",),
        when_description="start_date and site coordinates available",
        level="config_runnable",
        codes=("initial_state.seasonal_value", "validator.fix_oscillation"),
    ),
    "seasonal_lai_albedo": RuleMetadata(
        rule_id="seasonal_lai_albedo",
        title="Seasonal initial LAI and albedo",
        description=(
            "Works out the season at the start date from the site latitude. For "
            "active deciduous trees, proposes an initial leaf area index "
            "``lai_id`` (``lai_min`` in winter, ``lai_max`` in summer, their mean "
            "in spring and autumn). For active grass and tree surfaces, proposes "
            "an initial albedo ``alb_id`` from ``alb_min`` and ``alb_max``: the "
            "summer value (``alb_min`` for grass, ``alb_max`` for trees) in summer "
            "and in the tropics, the opposite in winter, and their midpoint in "
            "spring and autumn, where only an ``alb_id`` that is already set is "
            "changed. In summer and in the tropics, proposes removing the initial "
            "snow albedo ``snowalb``."
        ),
        category="SEASONAL",
        blocking_class="advisory",
        fix="unique",
        physics=True,
        destructive=True,
        reads=(
            *field_paths("sites.*.gridiv"),
            *property_paths("land_cover.<vegetated>.sfr"),
        ),
        judges_together=(
            *field_paths(
                "model.control.start_time",
                "sites.*.initial_states.<vegetated>.alb_id",
                "sites.*.initial_states.dectr.lai_id",
                "sites.*.initial_states.snowalb",
            ),
            *property_paths(
                "land_cover.<vegetated>.{alb_max,alb_min}",
                "land_cover.dectr.lai.{lai_max,lai_min}",
                "lat",
            ),
        ),
        writes=("sites.*.initial_states",),
        depends_on=("geographic", "land_cover"),
        when_description="start_date and site latitude available",
        level="config_runnable",
        codes=("initial_state.seasonal_value", "validator.fix_oscillation"),
    ),
    "soilstore_initialisation": RuleMetadata(
        rule_id="soilstore_initialisation",
        title="Initial soil water store",
        description=(
            "For each active non-water surface with a soil-store capacity of at "
            "least 10 mm, inspects the initial ``soilstore``. A null value gets a "
            "proposed value of half the capacity (at least 10 mm); a value above "
            "capacity is reduced to the capacity. An omitted value is reduced to "
            "the capacity only when the 150 mm default would exceed it. A "
            "supplied value from zero to the capacity is kept, including one "
            "below 10 mm, which the ``land_cover`` rule reports as a dry start."
        ),
        category="INITIAL_STATES",
        blocking_class="advisory",
        fix="unique",
        physics=True,
        destructive=False,
        reads=(
            *field_paths("sites.*.gridiv"),
            *property_paths("land_cover.<land>.sfr"),
        ),
        judges_alone=field_paths("sites.*.initial_states.<land>.soilstore"),
        judges_together=(
            *field_paths("sites.*.initial_states.<land>.soilstore"),
            *property_paths("land_cover.<land>.soil_store_capacity"),
        ),
        writes=("sites.*.initial_states",),
        depends_on=("land_cover",),
        when_description="active non-water surfaces with a null or over-capacity soilstore",
        level="config_runnable",
        codes=("field.omitted", "validator.fix_oscillation", "value.out_of_range"),
    ),
    "dls_timezone_fix": RuleMetadata(
        rule_id="dls_timezone_fix",
        title="Site time zone from location",
        description=(
            "From the site's ``lat`` and ``lng`` and the model year, computes the "
            "UTC offset and daylight-saving schedule. Proposes setting ``timezone`` "
            "when it differs from the computed offset. When exactly one of "
            "``startdls`` and ``enddls`` is set under ``anthropogenic_emissions``, "
            "proposes the missing day; a complete pair is never overwritten. Needs "
            "a start date."
        ),
        category="GEOGRAPHY",
        blocking_class="advisory",
        fix="unique",
        physics=True,
        destructive=False,
        judges_together=property_paths(
            "anthropogenic_emissions.{enddls,startdls}",
            "{lat,lng,timezone}",
        ),
        writes=(
            "sites.*.properties.timezone",
            "sites.*.properties.anthropogenic_emissions",
        ),
        depends_on=("geographic",),
        when_description="start date set; timezone differs from the computed offset or DST pair half-specified (never overwrites a full DST pair)",
        level="config_runnable",
        codes=(
            "field.omitted",
            "geography.timezone_mismatch",
            "validator.fix_oscillation",
        ),
    ),
    "rcmethod_capacity_fix": RuleMetadata(
        rule_id="rcmethod_capacity_fix",
        title="External heat capacity fix",
        description=(
            "When STEBBS is active and ``model.physics.stebbs.capacitance`` is "
            "``default``, proposes setting the archetype's external heat-capacity "
            "fractions of "
            "roof and wall, ``fraction_heat_capacity_roof_external`` and "
            "``fraction_heat_capacity_wall_external``, to 0.5."
        ),
        category="MODEL_OPTIONS",
        blocking_class="advisory",
        fix="unique",
        physics=True,
        destructive=False,
        reads=(
            *field_paths(
                "sites.*.gridiv",
                "model.physics.stebbs.{capacitance,enabled}",
            ),
            *property_paths(
                "building_archetype.{fraction_heat_capacity_roof_external,"
                "fraction_heat_capacity_wall_external}",
            ),
        ),
        writes=("sites.*.properties.building_archetype",),
        depends_on=("rcmethod",),
        read_when_paths=("sites.*.properties.building_archetype.archetype_height",),
        switch_paths=("model.physics.stebbs.capacitance",),
        when=_when_stebbs_capacitance_default,
        when_description="STEBBS active and capacitance is default",
        level="config_runnable",
        codes=("field.omitted", "field.unused_value", "validator.fix_oscillation"),
    ),
    "disabled_scheme_nullification": RuleMetadata(
        rule_id="disabled_scheme_nullification",
        title="Unused STEBBS and CO2 inputs",
        description=(
            "When STEBBS is switched off, proposes nulling each site's ``stebbs`` "
            "and ``building_archetype`` blocks, keeping the fields other active "
            "schemes still read. When CO2 emissions are disabled, proposes nulling "
            "``anthropogenic_emissions.co2`` (keeping fields the anthropogenic-heat "
            "calculation reads) and the biogenic CO2 parameters of the vegetated "
            "surfaces."
        ),
        category="MODEL_OPTIONS",
        blocking_class="advisory",
        fix="unique",
        physics=False,
        destructive=True,
        reads=(
            *field_paths(
                "sites.*.gridiv",
                "model.physics.stebbs.enabled",
                "model.physics.{ehc_surface_coupling,emissions,storage_heat}",
            ),
            *property_paths(
                "building_archetype.envelope",
                "anthropogenic_emissions.co2.emission_factor_co2_vehicle.<day>",
                "anthropogenic_emissions.co2.profile_human_activity_24hr.<day>",
                "anthropogenic_emissions.co2.profile_traffic_24hr.<day>",
                "anthropogenic_emissions.co2.traffic_rate.<day>",
                "anthropogenic_emissions.co2.{emission_co2_metabolism_max,"
                "emission_co2_metabolism_min,emission_co2_point_source,"
                "emission_factor_co2_fuel,emission_factor_energy_vehicle,"
                "emission_heat_metabolism_max,emission_heat_metabolism_min,"
                "fraction_fossil_fuel_heating,fraction_fossil_fuel_non_heating,"
                "type_traffic_rate}",
                "land_cover.<vegetated>.{alpha_bio_co2,alpha_enh_bioco2,beta_bio_co2,"
                "beta_enh_bioco2,min_res_bioco2,resp_a,resp_b,theta_bio_co2}",
            ),
            *STEBBS_PARAMETER_PATHS,
        ),
        writes=(
            "sites.*.properties.stebbs",
            "sites.*.properties.building_archetype",
            "sites.*.properties.anthropogenic_emissions.co2",
            "sites.*.properties.land_cover",
        ),
        depends_on=("option_dependencies",),
        switch_paths=(
            "model.physics.stebbs.enabled",
            "model.physics.storage_heat",
            "model.physics.ehc_surface_coupling",
            "model.physics.emissions",
        ),
        when_description="disabled STEBBS or CO2 options with populated unused blocks",
        level="config_runnable",
        codes=("field.unused_value", "validator.fix_oscillation"),
    ),
    "setpoint_cleanup": RuleMetadata(
        rule_id="setpoint_cleanup",
        title="Clear unused setpoint inputs",
        description=(
            "When STEBBS is active, removes the setpoint inputs the selected "
            "``model.physics.stebbs.setpoint`` option does not use: with "
            "``scheduled`` it proposes nulling the scalar "
            "``setpoint_temperature_heating_air`` and "
            "``setpoint_temperature_cooling_air``; with ``constant`` or "
            "``dependent`` it proposes nulling the corresponding "
            "``profile_setpoint_temperature_*`` profiles."
        ),
        category="MODEL_OPTIONS",
        blocking_class="advisory",
        fix="unique",
        physics=False,
        destructive=True,
        reads=(
            *field_paths("sites.*.gridiv", "model.physics.stebbs.{enabled,setpoint}"),
            *property_paths(
                "building_archetype.profile_setpoint_temperature_cooling_air.<day>",
                "building_archetype.profile_setpoint_temperature_heating_air.<day>",
                "building_archetype.{setpoint_temperature_cooling_air,"
                "setpoint_temperature_heating_air}",
            ),
        ),
        writes=("sites.*.properties.building_archetype",),
        depends_on=("setpoint",),
        read_when_paths=("sites.*.properties.building_archetype.archetype_height",),
        switch_paths=("model.physics.stebbs.setpoint",),
        when_description="STEBBS active with unused setpoint scalars or profiles",
        level="config_runnable",
        codes=("field.unused_value", "validator.fix_oscillation"),
    ),
    "wwr_wall_window_cleanup": RuleMetadata(
        rule_id="wwr_wall_window_cleanup",
        title="Unused window or external-wall inputs",
        description=(
            "When STEBBS is active, reads each site's "
            "``building_archetype.ratio_window_to_wall``. At 0 it proposes nulling "
            "the window properties; at 1 it proposes nulling the external-wall "
            "properties, except the wall thickness, density and specific heat "
            "capacity when ``capacitance`` is ``parameterise``, which still reads "
            "them. A ratio of 1 together with ``same_albedo_wall`` or "
            "``same_emissivity_wall`` set to ``enabled`` is a blocking contradiction, and no "
            "fixes are applied."
        ),
        category="MODEL_OPTIONS",
        blocking_class="advisory",
        fix="unique",
        physics=False,
        destructive=True,
        reads=(
            *field_paths(
                "sites.*.gridiv",
                "model.physics.stebbs.{capacitance,enabled}",
            ),
            *property_paths(
                "building_archetype.{absorptivity_wall_external,"
                "absorptivity_window_external,conductivity_wall,conductivity_window,"
                "density_wall,density_window,emissivity_wall_external,"
                "emissivity_wall_internal,emissivity_window_external,"
                "emissivity_window_internal,reflectivity_wall_external,"
                "reflectivity_window_external,specific_heat_capacity_wall,"
                "specific_heat_capacity_window,thickness_wall,thickness_window,"
                "transmissivity_wall_external,transmissivity_window_external}",
                "stebbs.{convection_coefficient_wall_external,"
                "convection_coefficient_wall_internal,"
                "convection_coefficient_window_external,"
                "convection_coefficient_window_internal}",
            ),
        ),
        judges_together=(
            *field_paths(
                "model.physics.stebbs.{same_albedo_wall,same_emissivity_wall}",
            ),
            *property_paths("building_archetype.ratio_window_to_wall"),
        ),
        writes=("sites.*.properties.building_archetype", "sites.*.properties.stebbs"),
        depends_on=("archetype_properties", "same_albedo", "same_emissivity"),
        read_when_paths=("sites.*.properties.building_archetype.archetype_height",),
        switch_paths=(
            "model.physics.stebbs.capacitance",
            "model.physics.stebbs.same_albedo_wall",
            "model.physics.stebbs.same_emissivity_wall",
        ),
        when_description="STEBBS active with WWR == 0 or WWR == 1",
        level="config_runnable",
        codes=("field.unused_value", "validator.fix_oscillation"),
    ),
    # Event-driven entry, intake, model-input, planner, and lifecycle diagnostics.
    # These are emitted only when the corresponding condition occurs rather than
    # being scheduled on every clean configuration.
    "file_not_found": RuleMetadata(
        rule_id="file_not_found",
        title="Configuration file not found",
        description="A configuration given as a path must exist.",
        category="PIPELINE",
        blocking_class="invariant",
        fix="none",
        when_description="the configuration is given as a path",
        level="config_runnable",
        kind="diagnostic",
        codes=("document.not_found",),
    ),
    "read_error": RuleMetadata(
        rule_id="read_error",
        title="Configuration file unreadable",
        description=(
            "The configuration must be a readable UTF-8 file whose name ends "
            "in ``.yml`` or ``.yaml``."
        ),
        category="PIPELINE",
        blocking_class="invariant",
        fix="none",
        when_description=(
            "the configuration is given as a path and something exists there "
            "(a directory, or a link that cannot be followed, counts)"
        ),
        level="config_runnable",
        kind="diagnostic",
        codes=("document.unreadable",),
    ),
    "yaml_parse_error": RuleMetadata(
        rule_id="yaml_parse_error",
        title="Invalid YAML syntax",
        description=(
            "Reports when the configuration text cannot be parsed as valid YAML, "
            "including syntax errors and duplicate mapping keys detected during loading."
        ),
        category="PIPELINE",
        blocking_class="invariant",
        fix="none",
        when_description="YAML parsing fails",
        level="config_runnable",
        kind="diagnostic",
        codes=("document.yaml_syntax",),
    ),
    "yaml_not_mapping": RuleMetadata(
        rule_id="yaml_not_mapping",
        title="YAML top level not a mapping",
        description=(
            "Reports when the top-level YAML document is not a key-value mapping "
            "(for example a list, scalar, or empty file)."
        ),
        category="STRUCTURE",
        blocking_class="invariant",
        fix="none",
        when_description="top-level YAML document is not a mapping",
        level="config_runnable",
        kind="diagnostic",
        codes=("document.not_mapping",),
    ),
    "invalid_document": RuleMetadata(
        rule_id="invalid_document",
        title="Disallowed YAML document features",
        description=(
            "Reports when a YAML document or in-memory configuration violates "
            "document-graph constraints, such as disallowed aliases or aliased "
            "shared containers."
        ),
        category="PIPELINE",
        blocking_class="invariant",
        fix="none",
        when_description="document graph contains disallowed aliases or cycles",
        level="config_runnable",
        kind="diagnostic",
        codes=("document.invalid",),
    ),
    "spelling_clash": RuleMetadata(
        rule_id="spelling_clash",
        title="Conflicting field spellings",
        description=(
            "Reports when a configuration supplies two conflicting spellings or "
            "aliases for the same field within the same mapping (for example both "
            "a canonical field name and a retired legacy alias)."
        ),
        category="PIPELINE",
        blocking_class="invariant",
        fix="none",
        when_description="conflicting field spellings or aliases appear together",
        level="config_runnable",
        kind="diagnostic",
        codes=("field.spelling_clash",),
    ),
    "normalisation_error": RuleMetadata(
        rule_id="normalisation_error",
        title="Configuration form not recognised",
        description=(
            "Reports when the loaded configuration cannot be normalised into the "
            "canonical representation expected by the validator (for example a "
            "malformed physics selector block)."
        ),
        category="STRUCTURE",
        blocking_class="invariant",
        fix="none",
        when_description="configuration normalisation raises an error",
        level="config_runnable",
        kind="diagnostic",
        codes=("document.normalisation_failed",),
    ),
    "schema_version": RuleMetadata(
        rule_id="schema_version",
        title="Unsupported schema version",
        description=(
            "Reports when the configuration declares a ``schema_version`` (or "
            "legacy version metadata) that the validator cannot read or convert. "
            "A configuration saved by an earlier release must fit exactly one "
            "release that wrote its label. When it fits none, the report names "
            "each place where it departs from the closest of those releases, and "
            "what is wrong there. When one release is clearly the closest, the "
            "other checks then read a copy of the file converted as that release; "
            "a check that needs one of the places named is held back. The file "
            "itself stays refused."
        ),
        category="PIPELINE",
        blocking_class="invariant",
        fix="none",
        judges_on_load=("schema_version",),
        when_description=(
            "the declared schema version is unsupported or invalid, or is the "
            "label of an earlier release"
        ),
        level="config_runnable",
        kind="diagnostic",
        codes=(
            "document.schema_unsupported",
            "field.missing",
            "field.spelling_clash",
            "field.unknown",
            "scheme.incompatible",
            "scheme.unknown_name",
            "value.invalid",
            "value.not_allowed",
            "value.wrong_type",
        ),
    ),
    "schema_converted": RuleMetadata(
        rule_id="schema_converted",
        title="Older schema converted",
        description=(
            "Emits a non-blocking warning when an older supported schema version "
            "is converted in memory to the current schema before running checks."
        ),
        category="PIPELINE",
        blocking_class="advisory",
        fix="none",
        when_description="input uses an older supported schema version",
        level="config_runnable",
        kind="diagnostic",
        codes=("document.schema_older",),
    ),
    "older_schema_validation": RuleMetadata(
        rule_id="older_schema_validation",
        title="Errors against an older schema",
        description=(
            "Checked against an older saved schema named by the caller, the "
            "file must match that schema; when the check cannot be done, the "
            "report says so."
        ),
        category="PIPELINE",
        blocking_class="invariant",
        fix="none",
        when_description="``validate_single_file`` names an older schema version",
        level="config_runnable",
        kind="diagnostic",
        codes=(
            "field.missing",
            "field.needed_by_scheme",
            "field.unknown",
            "scheme.unknown_name",
            "validator.internal_error",
            "value.invalid",
            "value.not_allowed",
            "value.out_of_range",
            "value.wrong_type",
        ),
    ),
    "invalid_field_value": RuleMetadata(
        rule_id="invalid_field_value",
        title="Invalid field value",
        description=(
            "Reports when a field's own value cannot be read or resolved (for "
            "example an unknown physics scheme name, wrong type, non-finite "
            "number, or disallowed null). Reported once per field while rules "
            "that depend on that field are marked as ``blocked`` and listed in "
            "``blocked_rules`` on this finding.\n\n"
            "For example, all six irrigation coefficients (``ie_a`` and ``ie_m`` "
            "on evergreen trees, deciduous trees and grass) must be finite when "
            "used. Each vegetation type supplies a term of the same equation, "
            "even when its area is zero."
        ),
        category="VALIDATOR",
        blocking_class="invariant",
        fix="none",
        when_description=(
            "a read or gating field has an invalid value. The finite number "
            "check for irrigation coefficients applies at a site when "
            "``water_use`` is ``modelled`` and at least one ``daywat`` flag is 1"
        ),
        level="config_runnable",
        kind="diagnostic",
        codes=(
            "field.missing",
            "field.needed_by_scheme",
            "field.unknown",
            "scheme.unknown_name",
            "value.invalid",
            "value.not_allowed",
            "value.not_finite",
            "value.out_of_range",
            "value.wrong_type",
        ),
    ),
    "invalid_model_state": RuleMetadata(
        rule_id="invalid_model_state",
        title="Inconsistent in-memory configuration",
        description=(
            "Reports when a live ``SUEWSConfig`` instance fails pre-serialisation "
            "shape checks or cannot be safely snapshotted or serialised for "
            "validation."
        ),
        category="CONFIG_CONSISTENCY",
        blocking_class="invariant",
        fix="none",
        when_description="a live SUEWSConfig cannot be snapshotted or serialised",
        level="config_runnable",
        kind="diagnostic",
        codes=("config.invalid_state",),
    ),
    "site_structure": RuleMetadata(
        rule_id="site_structure",
        title="Malformed sites section",
        description=(
            "Reports when a present ``sites`` section is null or not a list or "
            "mapping, or when an entry in ``sites`` is not a mapping of site "
            "properties."
        ),
        category="STRUCTURE",
        blocking_class="invariant",
        fix="none",
        when_description="sites container or a site entry has the wrong shape",
        level="config_runnable",
        kind="diagnostic",
        codes=("field.missing", "field.needed_by_scheme", "value.wrong_type"),
    ),
    "default_applied": RuleMetadata(
        rule_id="default_applied",
        title="Default value applied",
        description=(
            "Emits an informational notice for each omitted or null scalar field "
            "in a valid configuration that ``SUEWSConfig`` interprets using its "
            "model default value."
        ),
        category="DEFAULTS",
        blocking_class="advisory",
        fix="none",
        when_description="an omitted or null scalar field receives a model default",
        level="config_runnable",
        kind="diagnostic",
        codes=("field.omitted",),
    ),
    "profile_key_error": RuleMetadata(
        rule_id="profile_key_error",
        title="Invalid profile time keys",
        description=(
            "Reports when pre-serialisation validation of a live ``SUEWSConfig`` "
            "detects invalid or colliding diurnal or sub-hourly profile keys "
            "without a more specific structured rule finding."
        ),
        category="CONFIG_CONSISTENCY",
        blocking_class="invariant",
        fix="none",
        when_description="live model profile-key check raises an error",
        level="config_runnable",
        kind="diagnostic",
        codes=(
            "field.missing",
            "field.needed_by_scheme",
            "profile.bad_keys",
            "value.wrong_type",
        ),
    ),
    "senescence_state_error": RuleMetadata(
        rule_id="senescence_state_error",
        title="Invalid leaf senescence state",
        description=(
            "Reports when pre-serialisation validation of a live ``SUEWSConfig`` "
            "detects an invalid vegetation senescence degree-day (``sdd_id``) "
            "value."
        ),
        category="CONFIG_CONSISTENCY",
        blocking_class="invariant",
        fix="none",
        when_description="live model senescence-state check raises an error",
        level="config_runnable",
        kind="diagnostic",
        codes=("value.invalid",),
    ),
    "non_null_value_error": RuleMetadata(
        rule_id="non_null_value_error",
        title="Required value left empty",
        description=(
            "Reports when pre-serialisation validation of a live ``SUEWSConfig`` "
            "detects a null value on a non-optional field without a more specific "
            "structured rule finding."
        ),
        category="CONFIG_CONSISTENCY",
        blocking_class="invariant",
        fix="none",
        when_description="live model non-null reference check raises an error",
        level="config_runnable",
        kind="diagnostic",
        codes=("field.missing", "field.needed_by_scheme", "value.wrong_type"),
    ),
    "simulation_bounds": RuleMetadata(
        rule_id="simulation_bounds",
        title="Invalid start or end time",
        description=(
            "Reports when ``model.control.start_time`` or "
            "``model.control.end_time`` is malformed or unordered, preventing the "
            "scientific checks from reading the simulation period."
        ),
        category="INITIALIZATION",
        blocking_class="invariant",
        fix="none",
        judges_on_load=field_paths("model.control.{end_time,start_time}"),
        when_description="simulation start or end time is malformed or unordered",
        level="config_runnable",
        kind="diagnostic",
        codes=("run.bounds_invalid",),
    ),
    "seasonal_bounds_unavailable": RuleMetadata(
        rule_id="seasonal_bounds_unavailable",
        title="Start season unknown",
        description=(
            "Emits a non-blocking warning when ``model.control.start_time`` is "
            "not set and the forcing bounds cannot be read, so season-dependent "
            "checks and suggestions cannot run."
        ),
        category="SEASONAL",
        blocking_class="advisory",
        fix="none",
        when_description="start_time is unset and forcing bounds are unavailable",
        level="config_runnable",
        kind="diagnostic",
        codes=("run.season_unknown",),
    ),
    "patch_conflict": RuleMetadata(
        rule_id="patch_conflict",
        title="Conflicting automatic fixes",
        description=(
            "Reports when two proposed scientific fixes target the same or "
            "overlapping YAML paths with conflicting values; fix application is "
            "aborted without mutating the configuration."
        ),
        category="PATCH_CONFLICT",
        blocking_class="invariant",
        fix="none",
        when_description="proposed scientific fix patches conflict",
        level="config_runnable",
        kind="diagnostic",
        codes=("validator.patch_conflict",),
    ),
    "fix_oscillation": RuleMetadata(
        rule_id="fix_oscillation",
        title="Automatic fixes repeating",
        description=(
            "Reports when the iterative scientific fix-recheck loop returns to a "
            "previously visited configuration state; fix application is aborted."
        ),
        category="OSCILLATION",
        blocking_class="invariant",
        fix="none",
        when_description="fix-recheck loop repeats a prior state",
        level="config_runnable",
        kind="diagnostic",
        codes=("validator.fix_oscillation",),
    ),
    "fix_round_cap": RuleMetadata(
        rule_id="fix_round_cap",
        title="Automatic fix limit reached",
        description=(
            "Reports when the iterative scientific fix-recheck loop reaches its "
            "maximum round limit without converging; fix application is aborted."
        ),
        category="OSCILLATION",
        blocking_class="invariant",
        fix="none",
        when_description="fix-recheck loop exhausts max_rounds without converging",
        level="config_runnable",
        kind="diagnostic",
        codes=("validator.fix_oscillation",),
    ),
    "apply_patches": RuleMetadata(
        rule_id="apply_patches",
        title="Failure applying fixes",
        description=(
            "Reports an unexpected failure while applying a planned batch of "
            "scientific fix patches. Emits only the shared execution code "
            "``validator.rule_failed``."
        ),
        category="VALIDATOR",
        blocking_class="invariant",
        fix="none",
        when_description="applying scientific fix patches raises an exception",
        level="config_runnable",
        kind="diagnostic",
        codes=(),
    ),
    "accepted_suggestion": RuleMetadata(
        rule_id="accepted_suggestion",
        title="Suggestion to accept not found or not applied",
        description=(
            "Reports a name given to ``--accept`` that no suggestion for this "
            "file has. No suggestion is then applied and no file is written. "
            "It also warns when errors in the file kept the accepted "
            "suggestions from being applied."
        ),
        category="VALIDATOR",
        blocking_class="invariant",
        fix="none",
        when_description="a suggestion chosen with --accept is not offered or not applied",
        level="config_runnable",
        kind="diagnostic",
        codes=("validator.suggestion_not_applied", "validator.suggestion_not_offered"),
    ),
    "fix_loop_fingerprint": RuleMetadata(
        rule_id="fix_loop_fingerprint",
        title="Failure tracking fix progress",
        description=(
            "Reports an unexpected failure while computing a canonical state "
            "fingerprint inside the fix-recheck loop. Emits only the shared "
            "execution code ``validator.rule_failed``."
        ),
        category="VALIDATOR",
        blocking_class="invariant",
        fix="none",
        when_description="computing the fix-loop state fingerprint raises an exception",
        level="config_runnable",
        kind="diagnostic",
        codes=(),
    ),
    "validation_initialization": RuleMetadata(
        rule_id="validation_initialization",
        title="Checks could not start",
        description=(
            "Reports when the scientific checks cannot initialise from the "
            "supplied configuration input."
        ),
        category="INITIALIZATION",
        blocking_class="invariant",
        fix="none",
        when_description="scientific-check initialisation raises an error",
        level="config_runnable",
        kind="diagnostic",
        codes=("validator.init_failed",),
    ),
    "validation_summary": RuleMetadata(
        rule_id="validation_summary",
        title="Validation summary message",
        description=(
            "Emits informational summary messages attached to a validated "
            "``SUEWSConfig`` once consistency checks finish with no errors."
        ),
        category="CONFIG_CONSISTENCY",
        blocking_class="advisory",
        fix="none",
        when_description="validated model attaches summary info messages",
        level="config_runnable",
        kind="diagnostic",
        codes=("validator.summary",),
    ),
    "cleanup_warning": RuleMetadata(
        rule_id="cleanup_warning",
        title="Temporary files not removed",
        description=(
            "Emits a non-blocking warning when the validator cannot remove its "
            "temporary working directory after publishing outputs."
        ),
        category="PIPELINE",
        blocking_class="advisory",
        fix="none",
        when_description="the temporary working files cannot be removed",
        level="config_runnable",
        kind="diagnostic",
        codes=("validator.cleanup_warning",),
    ),
    "pipeline_exception": RuleMetadata(
        rule_id="pipeline_exception",
        title="Unexpected validator error",
        description=(
            "When a check, or publishing the outputs, fails unexpectedly, the "
            "report says validation could not finish and gives the error."
        ),
        category="PIPELINE",
        blocking_class="invariant",
        fix="none",
        when_description=(
            "an exception that no check handles escapes a validation run, or "
            "writing the updated configuration and reports fails on the full "
            "command"
        ),
        level="config_runnable",
        kind="diagnostic",
        codes=("validator.internal_error",),
    ),
})


@dataclass
class ValidationResult:
    """Structured result from scientific validation checks.

    ``code`` names the problem (a lowercase ``domain.problem`` code, gh#2870)
    and is required: the producer that detects the problem chooses it.
    ``rule_id`` names the rule.
    """

    status: str  # 'ERROR', 'WARNING', 'SUGGESTION', 'APPLIED_FIX', 'INFO', 'PASS'
    category: str  # 'PHYSICS', 'GEOGRAPHY', 'SEASONAL', 'LAND_COVER', 'MODEL_OPTIONS'
    parameter: str
    site_index: Optional[int] = None  # Array index (for internal use)
    site_gridid: Optional[int] = None  # GRIDID value (for display)
    message: str = ""
    suggested_value: Any = None
    applied_fix: bool = False
    code: Optional[str] = None
    severity: Optional[str] = None
    path: Optional[str] = None
    source: str = "phase_b"
    verdict: Optional[str] = None
    rule_id: Optional[str] = None
    covered_switches: tuple[str, ...] = ()
    #: The writes of apply mode that resolve this finding, when *source* says
    #: where their values come from.
    patches: tuple[ConfigPatch, ...] = ()
    #: Carried to ``Issue._layer_check`` (see there).
    _layer_check: Optional[str] = field(default=None, repr=False, compare=False)

    def __setattr__(self, name, value):
        if (
            name == "code"
            and self.__dict__.get("_initialized", False)
            and not is_known_problem_code(value)
        ):
            raise ValueError(
                f"Unknown problem code {value!r} for {self.parameter!r}; "
                f"{HOW_TO_ADD_A_CODE} (gh#2870)."
            )
        if name in {"status", "severity"} and isinstance(value, str):
            norm = value.upper()
            if self.__dict__.get("_initialized", False) and norm not in VALID_SEVERITIES:
                raise ValueError(
                    f"Invalid validation {name} '{norm}'. "
                    f"Expected one of {sorted(VALID_SEVERITIES)}."
                )
            object.__setattr__(self, name, norm)
            if name == "status" and self.__dict__.get("_initialized", False):
                object.__setattr__(self, "severity", norm)
            return
        object.__setattr__(self, name, value)

    def __post_init__(self):
        status_norm = (self.status or "INFO").upper()
        severity_norm = (self.severity or status_norm).upper()
        if status_norm not in VALID_SEVERITIES:
            raise ValueError(
                f"Invalid validation status '{status_norm}'. "
                f"Expected one of {sorted(VALID_SEVERITIES)}."
            )
        if severity_norm not in VALID_SEVERITIES:
            raise ValueError(
                f"Invalid validation severity '{severity_norm}'. "
                f"Expected one of {sorted(VALID_SEVERITIES)}."
            )
        object.__setattr__(self, "status", status_norm)
        object.__setattr__(self, "severity", severity_norm)
        if not self.code:
            raise ValueError(
                f"ValidationResult for {self.parameter!r} needs a problem code "
                "chosen by its producer (gh#2870)."
            )
        if not is_known_problem_code(self.code):
            raise ValueError(
                f"Unknown problem code {self.code!r} for {self.parameter!r}; "
                f"{HOW_TO_ADD_A_CODE} (gh#2870)."
            )
        if self.path is None:
            object.__setattr__(self, "path", self.parameter)
        if self.verdict is not None and self.verdict not in VALID_RULE_VERDICTS:
            raise ValueError(
                f"Invalid rule verdict {self.verdict!r}; "
                f"expected one of {sorted(VALID_RULE_VERDICTS)}."
            )
        object.__setattr__(self, "_initialized", True)

    def to_dict(self) -> dict:
        """Return a stable serialisable representation for reports and JSON."""
        return {
            f.name: thaw_copy(getattr(self, f.name))
            for f in fields(self)
            if not f.name.startswith("_")
        }

    @classmethod
    def from_violation(cls, violation) -> "ValidationResult":
        """Build a Phase B ERROR ``ValidationResult`` from a shared ``InvariantViolation``."""
        return cls(
            status="ERROR",
            category=violation.category,
            parameter=violation.parameter,
            path=violation.path,
            site_index=violation.site_index,
            site_gridid=violation.site_gridid,
            message=violation.message,
            suggested_value=violation.suggested_value,
            code=violation.code,
            verdict="needs_input",
        )

    @classmethod
    def from_advisory(cls, finding) -> "ValidationResult":
        """Build a Phase B WARNING/INFO ``ValidationResult`` from an ``AdvisoryFinding``."""
        return cls(
            status=finding.status,
            category=finding.category,
            parameter=finding.parameter,
            path=finding.path,
            site_index=finding.site_index,
            site_gridid=finding.site_gridid,
            message=finding.message,
            suggested_value=finding.suggested_value,
            code=finding.code,
            verdict="notice",
        )

    def to_issue(self):
        """Adapt this Phase B result to the canonical ``Issue`` schema.

        Imported lazily to keep ``rules_core`` independent of the
        ``report_schema`` module's import order.
        """
        from ..pipeline.report_schema import Issue, SEVERITY_INFO
        from ..pipeline.science_checks import patch_proposal  # ruff: ignore[import-outside-top-level]

        severity = (self.severity or self.status or SEVERITY_INFO).upper()
        # A passing check reports no fault in any one field, and its path
        # often defaults to a label such as ``geographic_coordinates``; it
        # carries no path (gh#2871).
        source_path = self.path or self.parameter
        yaml_path = None if severity == "PASS" else source_path
        return Issue(
            phase="B",
            severity=severity,
            code=self.code,
            message=self.message,
            yaml_path=yaml_path,
            site_gridid=self.site_gridid,
            site_index=self.site_index,
            category=self.category,
            source=self.source if self.patches else None,
            applied_fix=bool(self.applied_fix),
            verdict=self.verdict,
            rule_id=self.rule_id,
            _source_path=source_path,
            _layer_check=self._layer_check,
            _covered_switches=self.covered_switches,
            **patch_proposal(self.patches, self.site_index, self.suggested_value),
        )


@dataclass(frozen=True, slots=True)
class ValidationContext:
    """Immutable context for validation rules carrying a pre-built read-only view."""

    yaml_data: dict
    start_date: Optional[str] = None
    model_year: Optional[int] = None
    effective_fixes: str = "suggest"
    profile: str = "public"
    written_switch_paths: Mapping[str, str] | None = None
    # Paths the user set, as the resolution step records them; None if unknown.
    user_set_paths: frozenset[str] | None = None
    blocked_instances: tuple[tuple[int, str], ...] = ()
    # The built model that ``yaml_data`` was dumped from, when it asks about
    # itself (``..model_judge``). Its switches are then read as typed, it is not
    # built again, and its values are judged as they are: nothing will convert
    # the text "0.3" to a number, as the loader does for a document.
    model: Any = None
    # A document whose values left out are known to be needed or not, as those
    # of a model are (``..pipeline.refused_fields``).
    gaps_are_missing: bool = False
    # The starting values of the state the run continues from, by grid. The
    # rules read them in place of ``initial_states`` (``..saved_state``). Empty
    # where the state cannot be used; None where the run starts afresh.
    saved_states: Mapping[int, Mapping[str, Any]] | None = None
    # The file of that state as it was named; None where it was no file.
    saved_file: str | None = None
    # The configuration without the values of that state in it.
    written: Mapping[str, Any] = field(init=False, repr=False, compare=False)
    _cached_view: TypedConfigView = field(init=False, repr=False, compare=False)
    # What the conditions of the fields are asked about; built when first asked.
    _switches: SwitchInspection | None = field(
        init=False, repr=False, compare=False, default=None
    )

    def __post_init__(self):
        as_written = self.yaml_data
        object.__setattr__(
            self, "yaml_data", with_saved_states(self.yaml_data, self.saved_states)
        )
        for f in fields(self):
            if not f.init:
                continue
            value = getattr(self, f.name)
            if f.name == "profile":
                norm = str(value or "public").lower()
                if norm not in VALID_PROFILES:
                    raise ValueError(
                        f"Unknown validation profile {value!r}; "
                        f"expected one of {sorted(VALID_PROFILES)}"
                    )
                object.__setattr__(self, f.name, norm)
            elif f.name != "model":
                object.__setattr__(self, f.name, self._deep_freeze(value))
        starts_afresh = self.saved_states is None
        written = self.yaml_data if starts_afresh else self._deep_freeze(as_written)
        object.__setattr__(self, "written", written)
        view = TypedConfigView.from_mapping(
            Frozen(self.yaml_data), live=self.model is not None
        )
        excluded = {i for i, branch in self.blocked_instances if branch == "site"}
        if excluded:
            # Retain the original document indices for diagnostics and graph reads.
            view = replace(
                view,
                raw=Frozen(view.raw),
                sites=tuple(s for s in view.sites if s.index not in excluded),
            )
        object.__setattr__(self, "_cached_view", view)

    def _deep_freeze(self, value):
        return deep_freeze(value)

    @property
    def fixes_starting_values(self) -> bool:
        """Whether the scientific fixes change the values the run starts from."""
        return (
            str(self.effective_fixes).lower() == "apply" and self.saved_states is None
        )

    def judges_saved(self, site: Any) -> bool:
        """Whether the starting values of *site* are those of a saved state."""
        return site.model_gridiv in (self.saved_states or {})

    @property
    def view(self) -> TypedConfigView:
        """Return the pre-built deeply immutable :class:`TypedConfigView`."""
        return object.__getattribute__(self, "_cached_view")

    @property
    def switches(self) -> SwitchInspection:
        """Return the options and fractions as the model reads them."""
        if self._switches is None:
            found = (
                inspect_switches(self.view.raw, written_paths=self.written_switch_paths)
                if self.model is None
                else SwitchInspection.of_model(self.model)
            )
            object.__setattr__(self, "_switches", found)
        return self._switches

    def needs(self, path: str, *, apart_from: Collection[str] = ()) -> bool:
        """Return whether the run needs a value at *path*, as its field says.

        False where a wrong value leaves that open. For a rule that declares
        ``needs``, or that waits for all options that decide about *path*.
        *apart_from* names options whose needs another rule reports.
        """
        if any(
            (index, part) == need_part(index, path.replace(f"[{index}]", ".*", 1))
            for index, part in self.blocked_instances
        ):
            return False
        return (
            compile_activation_graph().is_required(
                self.switches.src_view, path, apart_from=apart_from
            )
            is True
        )

    def reads(self, path: str) -> bool:
        """Return whether the run reads the value at *path*, as its field says.

        A run can read a value that it does not need. False where a wrong option
        leaves that open.
        """
        graph = compile_activation_graph()
        return graph.is_read(self.switches.src_view, path) is True

    def is_refused(self, path: str) -> bool:
        """Return whether the model check already refuses the value at *path*.

        For a field that the rule names as ``usable`` (``waiting.what_decides``).
        """
        return any(
            path == name.replace("sites.*.", f"sites[{index}].", 1)
            for index, name in self.blocked_instances
        )


# Rule levels the science checks (the main pass) run. ``run_ready`` rules are
# engine-contract checks, run beside other model errors (gh#2670).
MAIN_PASS_LEVELS: tuple[str, ...] = ("config_runnable",)


class RulesRegistry:

    rules: dict[str, Callable[[ValidationContext], Sequence[ValidationResult]]] = {}
    rule_metadata: dict[str, RuleMetadata] = {}

    def __init__(
        self,
        context: ValidationContext = None,
        rule_order=None,
        *,
        levels: Collection[str] | None = None,
        rule_ids: Collection[str] | None = None,
    ):
        self.context = context
        self.rule_ids = frozenset(rule_ids) if rule_ids is not None else None
        unknown = (self.rule_ids or frozenset()).difference(self.rules)
        if unknown:
            raise ValueError(f"No such validation rule: {', '.join(sorted(unknown))}")
        self.rule_order = tuple(rule_order) if rule_order is not None else None
        self.levels = frozenset(levels) if levels is not None else None

    def selected_rule_ids(self) -> tuple[str, ...]:
        """Return the registered rules at the levels this registry runs.

        With no ``levels`` every registered rule is selected. The science
        checks select :data:`MAIN_PASS_LEVELS`; a registered ``run_ready``
        rule is an engine-contract check, run by the readiness stage
        (:mod:`..engine_contract`) beside other model errors. ``rule_ids``
        narrows the selection to the named rules.
        """
        return tuple(
            rid
            for rid in self.rules
            if (self.rule_ids is None or rid in self.rule_ids)
            and (self.levels is None or self.get_metadata(rid).level in self.levels)
        )

    def __getitem__(self, item):
        return self.rules[item]

    def get(self, key):
        return self.rules.get(key)

    @classmethod
    def get_metadata(cls, rule_id: str) -> RuleMetadata:
        """Return declared :class:`RuleMetadata` for *rule_id* (or a safe default)."""
        if rule_id in cls.rule_metadata:
            return cls.rule_metadata[rule_id]
        if rule_id in STATIC_RULE_CATALOGUE:
            return STATIC_RULE_CATALOGUE[rule_id]
        return RuleMetadata(rule_id=rule_id)

    @classmethod
    def catalogue(cls) -> Mapping[str, RuleMetadata]:
        """Return the unified rule catalogue (static + dynamically registered rules)."""
        merged: dict[str, RuleMetadata] = dict(STATIC_RULE_CATALOGUE)
        merged.update(cls.rule_metadata)
        for rule_id in cls.rules:
            if rule_id not in merged:
                merged[rule_id] = RuleMetadata(rule_id=rule_id)
        return MappingProxyType(merged)

    def ordered_rule_items(self):
        rule_order = self.rule_order
        if rule_order is None:
            from . import DEFAULT_RULE_ORDER

            rule_order = DEFAULT_RULE_ORDER

        full_catalogue = self.catalogue()
        topo_order = resolve_rule_execution_order(
            full_catalogue,
            preferred_order=rule_order,
            rule_ids=self.selected_rule_ids(),
        )

        for rule_id in topo_order:
            rule_fn = self.rules.get(rule_id)
            if rule_fn is not None:
                yield rule_id, rule_fn

    @classmethod
    def add_rule(
        cls,
        rule_id: str,
        *,
        metadata: RuleMetadata | None = None,
        title: str = "",
        category: str = "GENERAL",
        blocking_class: BlockingClass = "invariant",
        fix: FixKind = "none",
        physics: bool = False,
        destructive: bool = False,
        reads: Sequence[str] = (),
        needs: Sequence[str] = (),
        judges_alone: Sequence[str] = (),
        judges_together: Sequence[str] = (),
        judges_on_load: Sequence[str] = (),
        waits_for: WaitsFor | None = None,
        reports_itself: Callable[[SiteView, tuple[str, ...]], bool] | None = None,
        writes: Sequence[str] = (),
        depends_on: Sequence[str] = (),
        read_when_paths: Sequence[str] = (),
        switch_paths: Sequence[str] = (),
        when: Callable[[TypedConfigView], bool] | None = None,
        when_description: str = "always",
        level: RuleLevel = "config_runnable",
        kind: RuleKind = "check",
        codes: Sequence[str] = (),
        own_codes: Mapping[str, str] = MappingProxyType({}),
    ):
        meta = metadata or RuleMetadata(
            rule_id=rule_id,
            title=title,
            category=category,
            blocking_class=blocking_class,
            fix=fix,
            physics=physics,
            destructive=destructive,
            reads=tuple(reads),
            needs=tuple(needs),
            judges_alone=tuple(judges_alone),
            judges_together=tuple(judges_together),
            judges_on_load=tuple(judges_on_load),
            waits_for=waits_for,
            reports_itself=reports_itself,
            writes=tuple(writes),
            depends_on=tuple(depends_on),
            read_when_paths=tuple(read_when_paths),
            switch_paths=tuple(switch_paths),
            when=when,
            when_description=when_description,
            level=level,
            kind=kind,
            codes=codes if isinstance(codes, (str, bytes)) else tuple(codes),
            own_codes=own_codes,
        )

        def decorator(rule_fn):
            cls.rules[rule_id] = rule_fn
            cls.rule_metadata[rule_id] = meta
            return rule_fn

        return decorator

    def _plan_instances(self, items, context, view, invalid_paths):
        from ..engine_contract import plan_instances  # ruff: ignore[import-outside-top-level]

        inspection = context.switches
        return inspection, plan_instances(
            items,
            view,
            inspection,
            self.get_metadata,
            self.levels,
            invalid_paths,
            build_model=context.model is None,
            unlimited=partial(is_saved_number, context=context),
        )

    def run_validation_with_records(
        self,
        context: ValidationContext | None = None,
        *,
        profile: str | None = None,
        invalid_paths: Iterable[str] = (),
    ) -> tuple[list[ValidationResult], list[RuleEvaluationRecord]]:
        """Execute the selected rules, returning ``(results, evaluation_records)``.

        Invalid inputs hold back only the instances that read them. A partial
        evaluation records ``status="blocked"`` with ``reason="invalid_input"``
        and ``blocked_by`` while retaining the surviving findings and their
        count. A fully blocked rule records the invalid fields in ``blocked_by``
        with ``issue_count=0``.
        """
        validation_results: list[ValidationResult] = []
        evaluation_records: list[RuleEvaluationRecord] = []

        if context is None:
            if self.context is None:
                raise ValueError(
                    "Must provide context of type ValidationContext to run validation registry."
                )
            context = self.context

        active_profile = (
            profile
            if profile is not None
            else getattr(context, "profile", "public")
        )

        view = getattr(context, "view", None)
        if view is None:
            view = TypedConfigView.from_mapping(context.yaml_data)

        for site_idx, param, message in view.site_structure_errors:
            refused = _site_structure_value(context.yaml_data, site_idx, param)
            validation_results.append(
                ValidationResult(
                    status="ERROR",
                    category="STRUCTURE",
                    parameter=param,
                    site_index=site_idx,
                    # Each refusal is a value of the wrong type (``sites`` not
                    # a list or mapping, an entry not a mapping), or a null,
                    # named as the model check names it (gh#2870).
                    code=(
                        absent_field_code(param)
                        if refused is None
                        else "value.wrong_type"
                    ),
                    message=message,
                    suggested_value=(
                        "Provide a mapping of site properties for each entry in 'sites'."
                    ),
                    verdict="needs_input",
                    rule_id="site_structure",
                )
            )

        rule_order = self.rule_order
        if rule_order is None:
            from . import DEFAULT_RULE_ORDER

            rule_order = DEFAULT_RULE_ORDER
        full_catalogue = self.catalogue()
        unresolved_rule_errors: list[tuple[str, ValueError]] = []
        try:
            # Materialised first, so an ordering error holds nothing back.
            ordered_items = list(self.ordered_rule_items())
        except ValueError as exc:
            # Surface any unknown prerequisite or dependency-graph cycle as
            # blocking incomplete evaluations for the affected rules rather
            # than silently running them out of order or crashing unrelated rules.
            pref_rank = {rid: idx for idx, rid in enumerate(rule_order)}

            def _rank(rid: str) -> tuple[int, str]:
                return (pref_rank.get(rid, len(pref_rank)), rid)

            unknown_errors: dict[str, ValueError] = {}
            valid_rule_ids: list[str] = []
            for rid in self.selected_rule_ids():
                err = _find_unknown_prerequisite_error(full_catalogue, rid)
                if err is not None:
                    unknown_errors[rid] = err
                else:
                    valid_rule_ids.append(rid)

            graph = build_rule_dependency_graph(full_catalogue, valid_rule_ids)
            in_deg = {rid: len(deps) for rid, deps in graph.items()}
            dependents: dict[str, list[str]] = {rid: [] for rid in graph}
            for rid, deps in graph.items():
                for dep in deps:
                    dependents[dep].append(rid)
            ready = sorted((rid for rid, deg in in_deg.items() if deg == 0), key=_rank)
            acyclic_ids: list[str] = []
            while ready:
                cur = ready.pop(0)
                acyclic_ids.append(cur)
                for nxt in dependents[cur]:
                    in_deg[nxt] -= 1
                    if in_deg[nxt] == 0:
                        ready.append(nxt)
                        ready.sort(key=_rank)
            cyclic_rule_ids = sorted(
                (rid for rid in graph if rid not in set(acyclic_ids)), key=_rank
            )
            if cyclic_rule_ids:
                cycle_exc = ValueError(
                    "Rule dependency graph contains a cycle involving: "
                    + ", ".join(sorted(cyclic_rule_ids))
                )
            else:
                cycle_exc = exc
            for rid in sorted(unknown_errors, key=_rank):
                unresolved_rule_errors.append((rid, unknown_errors[rid]))
            for rid in cyclic_rule_ids:
                unresolved_rule_errors.append((rid, cycle_exc))
            ordered_items = [
                (rid, self.rules[rid]) for rid in acyclic_ids if rid in self.rules
            ]

        # Decide three-valued applicability for every rule BEFORE any rule body runs.
        inspection, planned_items = self._plan_instances(
            ordered_items, context, view, invalid_paths
        )
        invalid_fields: dict[str, InvalidFieldValue] = {}
        publish_unconditional_switch_errors(inspection, invalid_fields)
        covered_switches: set[str] = set()
        applicability_map: dict[str, RuleApplicability] = {}
        predicate_crashes: dict[str, BaseException] = {}
        has_start_date = getattr(context, "start_date", None) is not None
        for rule_id, _, scope in planned_items:
            meta = self.get_metadata(rule_id)
            try:
                decision = decide_rule_applicability(
                    meta,
                    view,
                    inspection=inspection,
                    has_start_date=has_start_date,
                    invalid_out=invalid_fields,
                )
                applicability_map[rule_id] = scope.decision(decision)
            except Exception as exc:
                predicate_crashes[rule_id] = exc

        deciding = None
        replaced: Collection[str] = ()
        by_rules = rules_decide()  # A setting that is no choice is no fault in here.
        try:
            if by_rules:
                planned_ids = {rule_id for rule_id, _, _ in planned_items}
                deciding = judge_rules(context, planned_ids)
                # Asked for by name, or on a model, each function speaks for itself.
                if judged_once() and self.rule_ids is None and context.model is None:
                    replaced = deciding.replaced() if deciding else REPLACED
        except Exception as exc:
            # The functions still speak, but nothing passes without the rules.
            logger.debug("The check of the rules kept as data failed", exc_info=True)
            what = "check of the rules kept as data"
            validation_results.append(rule_crash_result(what, "pipeline_exception", exc))

        for rule_id, rule_fn, scope in planned_items:
            meta = self.get_metadata(rule_id)
            if rule_id in predicate_crashes:
                exc = predicate_crashes[rule_id]
                logger.debug("Rule %r predicate failed", rule_id, exc_info=True)
                crash = rule_crash_result(f"rule '{rule_id}'", rule_id, exc)
                validation_results.append(crash)
                evaluation_records.append(
                    RuleEvaluationRecord(
                        rule_id=rule_id,
                        status="incomplete",
                        verdict="incomplete",
                        blocks=True,
                        issue_count=1,
                        error=f"{type(exc).__name__}: {exc}",
                    )
                )
                continue

            if rule_id == "saved_state_values" and context.saved_states == {}:
                evaluation_records.append(
                    RuleEvaluationRecord(
                        rule_id=rule_id, status="blocked", reason="upstream_failed"
                    )
                )
                continue

            decision = applicability_map[rule_id]
            if decision.value == "unknown":
                evaluation_records.append(
                    RuleEvaluationRecord(
                        rule_id=rule_id,
                        status="blocked",
                        reason="invalid_input",
                        issue_count=0,
                        blocked_by=decision.blocked_by,
                    )
                )
                continue

            applies = decision.value != "does_not_apply"
            if not applies and not (deciding and deciding.speaks_beside(rule_id)):
                evaluation_records.append(
                    RuleEvaluationRecord(
                        rule_id=rule_id,
                        status="not_applicable",
                        reason="inapplicable_physics",
                        verdict=None,
                        blocks=False,
                        issue_count=0,
                    )
                )
                continue

            rule_outputs: list[ValidationResult] = []
            rule_blocks_profile = meta.blocks(active_profile)
            try:
                speaks = applies and rule_id not in replaced
                raw_results = name_saved_values(
                    scope.run(rule_id, rule_fn, context) if speaks else (),
                    context,
                    context.saved_file if by_rules else None,
                )
                if deciding is not None:  # The rules name the saved values themselves.
                    raw_results = deciding.decide(rule_id, raw_results)
                for raw_result in raw_results:
                    result = ValidationResult(
                        status=raw_result.status,
                        category=raw_result.category,
                        parameter=raw_result.parameter,
                        site_index=raw_result.site_index,
                        site_gridid=raw_result.site_gridid,
                        message=raw_result.message,
                        suggested_value=thaw_copy(raw_result.suggested_value),
                        applied_fix=raw_result.applied_fix,
                        code=raw_result.code,
                        severity=raw_result.severity,
                        path=raw_result.path,
                        source=raw_result.source,
                        verdict=raw_result.verdict,
                        rule_id=(
                            raw_result.rule_id
                            if raw_result.rule_id is not None
                            else rule_id
                        ),
                        covered_switches=raw_result.covered_switches,
                        patches=raw_result.patches,
                        _layer_check=raw_result._layer_check,
                    )
                    # Canonical blocking policy controls actual blocking across
                    # records, issues, and reports (Decision 37): an ERROR or
                    # needs_input verdict emitted by a rule whose blocking_class
                    # does not block in active_profile (e.g. experimental_feature
                    # in dev) is downgraded to WARNING / notice, while incomplete
                    # stays unconditionally blocking.
                    if result.status == "ERROR" and not rule_blocks_profile:
                        result.status = "WARNING"
                        result.severity = "WARNING"
                    if not rule_blocks_profile and result.verdict == "needs_input":
                        result.verdict = "notice"
                    if result.verdict is None and result.status not in {"PASS"}:
                        issue_blocks = result.status == "ERROR" and rule_blocks_profile
                        result.verdict = compute_rule_verdict(
                            status="completed",
                            has_issue=True,
                            fix=meta.fix,
                            physics=meta.physics,
                            destructive=meta.destructive,
                            blocks=issue_blocks,
                        )
                    if result.status == "ERROR":
                        covered_switches.update(raw_result.covered_switches)
                    rule_outputs.append(result)
                    validation_results.append(result)
            except InvalidFieldValue as exc:
                # The rule read a field whose own value is invalid: it cannot
                # judge anything that depends on it. Findings it had already
                # made stand; the field itself is reported once, below.
                written_path = display_switch_path(exc.path, inspection.written_paths)
                rewritten = (
                    exc
                    if written_path == exc.path
                    else InvalidFieldValue(written_path, str(exc), code=exc.code)
                )
                canonical_key = canonical_switch_path(rewritten.path)
                if not any(
                    canonical_switch_path(existing) == canonical_key
                    for existing in invalid_fields
                ):
                    invalid_fields[rewritten.path] = rewritten
                non_pass, has_blocking, rec_verdict = _summarise_rule_outputs(
                    rule_outputs, meta, rule_blocks_profile
                )
                blocked_paths = tuple(dict.fromkeys((*scope.paths, rewritten.path)))
                evaluation_records.append(
                    RuleEvaluationRecord(
                        rule_id=rule_id,
                        status="blocked",
                        reason="invalid_input",
                        verdict=rec_verdict,
                        blocks=has_blocking,
                        issue_count=len(non_pass),
                        blocked_by=blocked_paths,
                    )
                )
                continue
            except Exception as exc:
                # One faulty rule must not hide the findings of the others (or
                # items this rule already yielded): report the crash as a single
                # blocking incomplete ERROR naming the rule and carry on.
                logger.debug("Phase B rule %r failed", rule_id, exc_info=True)
                crash = rule_crash_result(f"rule '{rule_id}'", rule_id, exc)
                validation_results.append(crash)
                evaluation_records.append(
                    RuleEvaluationRecord(
                        rule_id=rule_id,
                        status="incomplete",
                        verdict="incomplete",
                        blocks=True,
                        issue_count=(
                            sum(1 for r in rule_outputs if r.status != "PASS") + 1
                        ),
                        error=f"{type(exc).__name__}: {exc}",
                    )
                )
                continue

            non_pass, has_blocking, rec_verdict = _summarise_rule_outputs(
                rule_outputs, meta, rule_blocks_profile
            )
            if scope.paths:
                evaluation_records.append(
                    RuleEvaluationRecord(
                        rule_id=rule_id,
                        status="blocked",
                        reason="invalid_input",
                        verdict=rec_verdict,
                        blocks=has_blocking,
                        issue_count=len(non_pass),
                        blocked_by=scope.paths,
                    )
                )
            else:
                evaluation_records.append(
                    RuleEvaluationRecord(
                        rule_id=rule_id,
                        status="completed",
                        verdict=rec_verdict,
                        blocks=has_blocking,
                        issue_count=len(non_pass),
                    )
                )

        # Keep unknown applicability, but report a refused switch only once.
        # Only a blocking result covering that exact path replaces the generic error.
        validation_results.extend(
            invalid_field_result(exc)
            for exc in invalid_fields.values()
            if exc.path not in covered_switches
        )

        # Asked for a few functions, the registry answers for these alone.
        if deciding is not None and self.rule_ids is None:
            found, how_judged = deciding.alone()
            validation_results.extend(found)
            evaluation_records = joined(evaluation_records, how_judged)
            validation_results.extend(deciding.on_values(validation_results))

        for rid, graph_exc in unresolved_rule_errors:
            crash = rule_crash_result(f"rule '{rid}'", rid, graph_exc)
            validation_results.append(crash)
            evaluation_records.append(
                RuleEvaluationRecord(
                    rule_id=rid,
                    status="incomplete",
                    verdict="incomplete",
                    blocks=True,
                    issue_count=1,
                    error=f"{type(graph_exc).__name__}: {graph_exc}",
                )
            )

        return validation_results, evaluation_records


_VERDICT_PRIORITY: Mapping[str, int] = MappingProxyType({
    "incomplete": 6,
    "needs_input": 5,
    "choose": 4,
    "suggest": 3,
    "auto_fix": 2,
    "notice": 1,
})


def _summarise_rule_outputs(
    rule_outputs: Sequence[ValidationResult],
    meta: RuleMetadata,
    rule_blocks_profile: bool,
) -> tuple[list[ValidationResult], bool, RuleVerdict | None]:
    """Return ``(non_pass, has_blocking, verdict)`` for a rule's emitted findings."""
    non_pass = [r for r in rule_outputs if r.status != "PASS"]
    has_blocking = any(r.status == "ERROR" for r in non_pass) and rule_blocks_profile
    explicit_verdicts = [
        r.verdict for r in non_pass if r.verdict in _VERDICT_PRIORITY
    ]
    if explicit_verdicts:
        rec_verdict: RuleVerdict | None = max(
            explicit_verdicts, key=lambda v: _VERDICT_PRIORITY[v]
        )
    else:
        rec_verdict = compute_rule_verdict(
            status="completed",
            has_issue=bool(non_pass),
            fix=meta.fix,
            physics=meta.physics,
            destructive=meta.destructive,
            blocks=has_blocking,
        )
    return non_pass, has_blocking, rec_verdict


def invalid_field_result(exc: InvalidFieldValue) -> ValidationResult:
    """Build the blocking error for a field the rules found invalid.

    Reported once per field, however many rules depended on it. The model
    check, when it runs, reports the same field in its own terms.
    """
    return ValidationResult(
        status="ERROR",
        category="VALIDATOR",
        parameter=exc.path,
        code=exc.code,
        message=f"{exc.path}: {exc}",
        suggested_value=None,
        severity="ERROR",
        path=exc.path,
        verdict="needs_input",
        rule_id=exc.rule_id,
    )


def start_failure_message(rule_id: str | None, detail: object) -> str:
    """Return the message for a check that could not start (gh#2872).

    Unreadable simulation bounds get their own wording, so the same input
    reads the same whichever route reported it; names no validation stage.
    """
    if rule_id == "simulation_bounds":
        return f"Could not read the simulation period: {detail}"
    return f"The scientific checks could not start: {detail}"


def rule_crash_result(label: str, rule_id: str, exc: BaseException) -> ValidationResult:
    """Build the blocking ``incomplete`` ERROR result reported when a rule crashes."""
    return ValidationResult(
        status="ERROR",
        category="VALIDATOR",
        parameter=str(rule_id),
        code=RULE_FAILED,
        message=(
            f"The validator's {label} failed with {type(exc).__name__}: {exc}. "
            "The remaining checks still ran. This is a validator fault rather "
            "than a configuration error; please report it with the YAML file."
        ),
        suggested_value=None,
        verdict="incomplete",
        rule_id=str(rule_id),
    )
