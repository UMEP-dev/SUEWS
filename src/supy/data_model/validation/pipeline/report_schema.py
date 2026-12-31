"""Canonical machine-readable schema for unified validator output.

Each internal stage of the validation pipeline (structure, science, and
Pydantic consistency) emits issues that conform to ``Issue``.
The engine aggregates internal ``PhaseReport`` objects into a single
``ValidationReport`` whose serialised form exposes phase-free ``findings``
and ``rule_evaluations`` (gh#2681, gh#2624).

Severity vocabulary matches the ``ValidationResult`` used by the rule
catalogue (see ``catalogue/rules_core.py``); both share the same
``Issue.severity`` strings so consumers do not need to special-case
which stage produced the issue.

The text reports retain their existing action sections and, when later checks
never ran, say so in one header line that names no stage. This
module also writes a JSON sidecar (``<report>.json``) next to every
``<report>.txt`` so downstream tooling (MCP, agents, CI) can consume the
validator output without parsing the human-readable form. The sidecar payload
(``{overall_status, verdict, findings, rule_evaluations}``) is identical to
the stdout ``--format json`` envelope's ``data.validation_report``.
"""

from __future__ import annotations

from collections import Counter
from collections.abc import Iterable, Mapping, Sequence
from dataclasses import dataclass, field
import difflib
from functools import lru_cache
import json
from pathlib import Path
import re
from typing import TYPE_CHECKING, Any, List, Literal, Optional, Union

from ..catalogue.required_input_rules import REQUIRED_INPUT_RULES
from ..deciding_rules import ON_VALUES, Told, is_told
from ..problem_codes import (
    ABSENT_FIELD_CODES,
    HOW_TO_ADD_A_CODE,
    LAYER_LENGTH,
    PARSE_FAILURE_CODES,
    RULE_FAILED,
    is_known_problem_code,
)

if TYPE_CHECKING:  # pragma: no cover - import only for annotations (cycle at runtime)
    from ...core.resolution import ResolutionReport
    from ..engine import PublishedDocument
    from ..readiness import ReadinessSummary

PathLike = Union[str, Path]

#: Why a run ended before its checks (``ValidationReport._stop``).
StopReason = Literal["unread", "refused", "policy", "selection", "internal"]

SEVERITY_ERROR = "ERROR"
SEVERITY_WARNING = "WARNING"
SEVERITY_INFO = "INFO"
SEVERITY_SUGGESTION = "SUGGESTION"
SEVERITY_APPLIED_FIX = "APPLIED_FIX"
SEVERITY_PASS = "PASS"

VALID_SEVERITIES = frozenset({
    SEVERITY_ERROR,
    SEVERITY_WARNING,
    SEVERITY_INFO,
    SEVERITY_SUGGESTION,
    SEVERITY_APPLIED_FIX,
    SEVERITY_PASS,
})

VALID_PHASES = frozenset({"A", "B", "C"})


def is_invalid_field_finding(finding: Any) -> bool:
    """Whether *finding* is an ``invalid_field_value`` report with catalogue category ``VALIDATOR``.

    Matches both the rule runner's ``invalid_field_result`` and Phase C
    model-check ``Issue`` instances whose ``rule_id`` is ``invalid_field_value``
    (now that ``Issue.category`` is resolved from the rule catalogue, gh#2875).
    Works on an ``Issue`` and on a ``ValidationResult``; callers that need to
    separate the rule runner from Phase C inspect ``phase``.
    """
    return (
        getattr(finding, "rule_id", None) == "invalid_field_value"
        and getattr(finding, "category", None) == "VALIDATOR"
    )


_SITE_HEAD_RE = re.compile(r"^sites(?:\.(\d+)|\[(\d+)\])(?=$|[.\[])")
#: A path a rule wrote relative to a site: field names, list indices in
#: brackets, and all-digit mapping keys after a dot (a profile slot such as
#: ``working_day.1``).
_PATH_FORM_RE = re.compile(
    r"[A-Za-z_][A-Za-z0-9_]*(?:\.[A-Za-z0-9_]+|\[\d+\])*"
)
#: A rule label rather than a path: option names joined by ``-`` or ``,``
#: (``storageheatmethod-ohmincqf``, ``startdls,enddls``) or prose.
_LABEL_RE = re.compile(r"[-,\s]")
#: Where under a site a path written relative to that site can sit, nearest
#: first. ``public_yaml_path`` keeps the one place the schema declares.
_SITE_RELATIVE_ROOTS = ("", "properties.", "properties.land_cover.", "initial_states.")


@lru_cache(maxsize=1)
def _document_root_keys() -> tuple[frozenset[str], frozenset[str]]:
    """Return the top-level keys of a configuration and those of a site."""
    from ...core.config import SUEWSConfig  # ruff: ignore[import-outside-top-level]
    from ...core.site import Site  # ruff: ignore[import-outside-top-level]

    return frozenset(SUEWSConfig.model_fields), frozenset(Site.model_fields)


def public_yaml_path(
    yaml_path: str | None, *, site_index: int | None = None, rooted: bool = False
) -> str | None:
    """Return *yaml_path* in the one public form, or ``None`` (gh#2871).

    The public form is a full path from the document root, with list indices
    in brackets: ``sites[0].properties.land_cover.paved.sfr``. A site is
    always named by its position in ``sites``, never by its gridid.

    - A path under ``sites`` keeps its keys as written; only the site is
      renamed to ``sites[<site_index>]``.
    - A path whose first key is a top-level key of the configuration
      (``model.physics.net_radiation``) is kept as written.
    - A path a rule wrote relative to a site (``lat``, ``paved.sfr``,
      ``grass.alb_id``) is rooted at ``sites[<site_index>]`` under the one
      place the configuration schema declares it; it is never guessed.
    - A finding that belongs to no site names a key at the top of the file as
      written (``config_version``, a duplicated key in a file that does not
      parse); that path is kept.
    - A path its producer declares *rooted* is one it read off the document
      as written, from the root, such as a key the schema does not know or a
      duplicated key. Its keys are kept whatever they look like (``lat`` or
      ``my-key`` at the top of the file); only the site is renamed, as above.

    A bare string cannot tell a top-level key the user wrote from a name a
    rule wrote relative to its site, or from a rule label, so without
    *rooted* the last two readings win. A value that is not a path (an empty
    string, a rule label such as ``storageheatmethod-ohmincqf``), a relative
    path the schema places nowhere or in more than one place, or a site field
    with no site gives ``None``: the finding then names no field, and its
    message says what it is about. So does a site key with too many digits to
    be a list index, unless the path is *rooted*, which keeps it as written.
    """
    raw = (yaml_path or "").strip()
    if not raw:
        return None
    head = _SITE_HEAD_RE.match(raw)
    if head is not None:
        index = site_index
        if index is None:
            try:
                index = int(head.group(1) or head.group(2))
            except ValueError:  # Past Python's integer digit limit.
                return raw if rooted else None
        return f"sites[{index}]{raw[head.end():]}"
    if rooted:
        return raw
    first = re.split(r"[.\[]", raw, maxsplit=1)[0]
    root_keys, site_keys = _document_root_keys()
    if first in root_keys and (site_index is None or first not in site_keys):
        return raw
    relative = _PATH_FORM_RE.fullmatch(raw) is not None
    if site_index is None:
        if _LABEL_RE.search(raw) or (relative and _site_places(raw)):
            return None
        return raw
    if not relative:
        return None
    places = _site_places(raw)
    if len(places) != 1:
        return None
    return f"sites[{site_index}].{places[0]}{raw}"


def _site_places(raw: str) -> list[str]:
    """Return where under a site the configuration schema declares *raw*."""
    from ..read_conditions import schema_has_path  # ruff: ignore[import-outside-top-level]

    return [
        root
        for root in _SITE_RELATIVE_ROOTS
        if schema_has_path(f"sites.*.{root}{raw}")
    ]


def catalogue_category(rule_id: str | None) -> str | None:
    """Return the declared rule-catalogue category for *rule_id*, or ``None`` if absent."""
    if not isinstance(rule_id, str):
        return None
    rid = rule_id.strip()
    if not rid:
        return None
    from ..catalogue import (  # ruff: ignore[import-outside-top-level]
        STATIC_RULE_CATALOGUE,
        RulesRegistry,
    )

    meta = RulesRegistry.rule_metadata.get(rid) or STATIC_RULE_CATALOGUE.get(rid)
    if meta is not None:
        return meta.category
    if rid in RulesRegistry.rules:
        return RulesRegistry.get_metadata(rid).category
    return None


@dataclass
class Issue:
    """One discrete validator finding.

    ``code`` names the problem, chosen where the problem is detected, as a
    lowercase ``domain.problem`` code (aiming for one code per problem across
    routes; ``rule_id`` names the rule that found it, gh#2870).
    Serialised dictionaries (``to_dict`` and ``to_finding_dict``) are
    phase-free and omit phase-era compatibility aliases (gh#2624).

    ``changes`` lists the writes that carry out a suggestion, one mapping per
    field, and ``source`` says where the values come from. A suggestion with
    changes is one a tool can apply; any other is guidance (``action_kind``).
    On an applied fix, ``changes`` lists what was written. ``accept_as`` is
    the name that accepts the suggestion on its own.
    """

    phase: str
    severity: str
    code: str
    message: str
    yaml_path: Optional[str] = None
    site_gridid: Optional[int] = None
    site_index: Optional[int] = None
    category: Optional[str] = None
    suggested_value: Any = None
    applied_fix: bool = False
    verdict: Optional[str] = None
    rule_id: Optional[str] = None
    blocked_rules: tuple[str, ...] = ()
    also_reported_by: tuple[str, ...] = field(default=(), kw_only=True)
    source: str | None = field(default=None, kw_only=True)
    changes: tuple[dict[str, Any], ...] = field(default=(), kw_only=True)
    accept_as: str | None = field(default=None, kw_only=True)
    #: The ``ErrorCode`` name the CLI envelope reports when this finding is an
    #: error, for a model-check finding whose envelope code depends on how the
    #: model check refused the input rather than on the problem (``None``: the
    #: envelope code follows from ``code`` and ``rule_id``). A stopgap that
    #: keeps the integer envelope codes unchanged; gh#2874, which gives the
    #: envelope one shape, retires it.
    _envelope_error: Optional[str] = field(default=None, repr=False, compare=False)
    #: The path as the rule wrote it, before ``public_yaml_path``; it keeps
    #: findings that name no field apart in deduplication.
    _source_path: Optional[str] = field(default=None, repr=False, compare=False)
    #: Set by a producer whose path is read off the document as written, from
    #: its root (``public_yaml_path``, *rooted*).
    _rooted: bool = field(default=False, repr=False, compare=False)
    #: What a ``vertical_layer_dimensions`` finding reports (``LAYER_LENGTH``,
    #: ``LAYER_LIMIT`` or ``LAYER_INPUT`` in ``problem_codes``). Deduplication
    #: of the structure and science passes reads it instead of ``code``, so
    #: renaming a code cannot change which findings are dropped.
    _layer_check: Optional[str] = field(default=None, repr=False, compare=False)
    #: Canonical/written switch paths whose ``invalid_field_value`` error was
    #: suppressed by this blocking finding (e.g. ``irrigation_weekday_flags``).
    _covered_switches: tuple[str, ...] = field(default=(), repr=False, compare=False)
    #: Schema-version drift hint attached to an unknown-field finding so
    #: severity promotion and merging keep it without parsing message text.
    _drift_hint: Optional[str] = field(default=None, repr=False, compare=False)
    #: What this finding on a single value took the place of, each with its phase.
    _stands_for: list[tuple[PhaseReport, Issue]] = field(
        default_factory=list, repr=False, compare=False
    )

    def __setattr__(self, name: str, value: Any) -> None:
        if name == "code" and not is_known_problem_code(value):
            raise ValueError(
                f"Unknown problem code {value!r}; {HOW_TO_ADD_A_CODE} (gh#2870)."
            )
        object.__setattr__(self, name, value)

    def __post_init__(self) -> None:
        if self.phase not in VALID_PHASES:
            raise ValueError(
                f"Invalid phase {self.phase!r}; expected one of {sorted(VALID_PHASES)}"
            )
        self.severity = (self.severity or SEVERITY_INFO).upper()
        if self.severity not in VALID_SEVERITIES:
            raise ValueError(
                f"Invalid severity {self.severity!r}; expected one of {sorted(VALID_SEVERITIES)}"
            )
        if not is_known_problem_code(self.code):
            raise ValueError(
                f"Unknown problem code {self.code!r}; {HOW_TO_ADD_A_CODE} (gh#2870)."
            )
        if self.verdict is not None:
            valid_verdicts = {
                "auto_fix",
                "suggest",
                "choose",
                "needs_input",
                "notice",
                "incomplete",
            }
            if self.verdict not in valid_verdicts:
                raise ValueError(
                    f"Invalid verdict {self.verdict!r}; expected one of {sorted(valid_verdicts)}"
                )
        if self._source_path is None:
            self._source_path = self.yaml_path
        self.yaml_path = public_yaml_path(
            self.yaml_path, site_index=self.site_index, rooted=self._rooted
        )
        if isinstance(self.rule_id, str) and self.rule_id.strip():
            self.rule_id = self.rule_id.strip()
        self.also_reported_by = tuple(
            sorted(
                {
                    r.strip()
                    for r in self.also_reported_by
                    if isinstance(r, str) and r.strip() and r.strip() != self.rule_id
                }
            )
        )
        self.blocked_rules = tuple(self.blocked_rules)
        resolved_category = catalogue_category(self.rule_id)
        if resolved_category is not None:
            self.category = resolved_category

    @property
    def action_kind(self) -> str | None:
        """``"tool_apply"``, ``"guidance"``, or ``None`` when nothing is suggested.

        A fix already applied, or a ``default_applied`` finding (which states
        the default in use), leaves nothing to suggest.
        """
        if self.applied_fix or self.rule_id == "default_applied":
            return None
        if self.changes:
            return "tool_apply"
        return None if self.suggested_value is None else "guidance"

    def to_finding_dict(self) -> dict:
        """Return the phase-free unified finding representation (gh#2681, gh#2624)."""
        resolved_category = catalogue_category(self.rule_id)
        category = resolved_category if resolved_category is not None else self.category
        out: dict[str, Any] = {
            "code": self.code,
            "rule_id": self.rule_id,
            "severity": self.severity,
            "message": self.message,
            "yaml_path": self.yaml_path,
            "site_gridid": self.site_gridid,
            "site_index": self.site_index,
            "category": category,
            "suggested_value": self.suggested_value,
            "applied_fix": self.applied_fix,
            "verdict": self.verdict,
        }
        if self.action_kind is not None:
            out["action_kind"] = self.action_kind
        if self.accept_as is not None and self.action_kind == "tool_apply":
            out["accept_as"] = self.accept_as
        if self.source is not None:
            out["source"] = self.source
        if self.changes:
            out["changes"] = list(self.changes)
        if self.also_reported_by:
            out["also_reported_by"] = list(self.also_reported_by)
        if self.blocked_rules:
            out["blocked_rules"] = list(self.blocked_rules)
        return out

    def to_dict(self) -> dict:
        """Return the JSON-serialisable finding representation without phase keys."""
        return self.to_finding_dict()


@dataclass
class PhaseReport:
    """Aggregate of issues produced by one phase of the validator."""

    phase: str
    issues: List[Issue] = field(default_factory=list)
    yaml_in: Optional[str] = None
    yaml_out: Optional[str] = None
    text_report_path: Optional[str] = None
    json_report_path: Optional[str] = None
    extra: dict = field(default_factory=dict)
    #: Rule IDs whose ``ERROR`` finding in this phase was absorbed into another
    #: finding during deduplication, kept so sibling warnings are not promoted
    #: into ``blocking_findings`` when the rule's evaluation remains blocking.
    _absorbed_error_rules: set[str] = field(
        default_factory=set, repr=False, compare=False
    )

    @property
    def rule_evaluations(self) -> list[dict[str, Any]]:
        """Per-rule evaluation status records stored on this phase."""
        raw = self.extra.get("rule_evaluations", [])
        return list(raw) if isinstance(raw, list) else []

    @property
    def incomplete_rules(self) -> list[str]:
        """Rule IDs that failed to run to completion in this phase."""
        found: list[str] = []
        for rec in self.rule_evaluations:
            if isinstance(rec, dict) and rec.get("status") == "incomplete":
                rid = rec.get("rule_id")
                if rid and rid not in found:
                    found.append(str(rid))
        for issue in self.issues:
            if issue.verdict == "incomplete" or issue.code == RULE_FAILED:
                rid = issue.rule_id or issue.yaml_path or issue.code
                if rid and rid not in found:
                    found.append(str(rid))
        return found

    @property
    def has_incomplete(self) -> bool:
        """Whether any rule in this phase failed to run to completion."""
        return bool(self.incomplete_rules)

    @property
    def has_blocking_evaluations(self) -> bool:
        """Whether any completed evaluation record in this phase blocks."""
        for rec in self.rule_evaluations:
            if not isinstance(rec, dict):
                continue
            if rec.get("status") == "completed" and (
                bool(rec.get("blocks", False)) or rec.get("verdict") == "needs_input"
            ):
                return True
        return False

    @property
    def blocking_findings(self) -> List["Issue"]:
        """Findings below ERROR severity that make this phase block.

        A finding blocks below ERROR severity when the finding itself carries
        a blocking verdict (``needs_input`` or ``incomplete``) or a rule-failed
        code, or when a rule blocks through its evaluation record or incomplete
        status without emitting any ERROR finding of its own. Rules that
        already emitted an ERROR finding explain their blocking record through
        that ERROR, so their sibling WARNING/INFO advisories stay out of
        ``blocking_findings``.
        """
        error_rule_ids = set(self._absorbed_error_rules)
        for issue in self.issues:
            if issue.severity == SEVERITY_ERROR:
                if issue.rule_id is not None:
                    error_rule_ids.add(issue.rule_id)
                error_rule_ids.update(issue.also_reported_by)
        warning_rule_ids = {
            issue.rule_id
            for issue in self.issues
            if issue.severity == SEVERITY_WARNING and issue.rule_id is not None
        }
        rule_level_blocking_ids = set(self.incomplete_rules)
        for rec in self.rule_evaluations:
            if (
                isinstance(rec, dict)
                and rec.get("status") == "completed"
                and (
                    bool(rec.get("blocks", False))
                    or rec.get("verdict") == "needs_input"
                )
                and rec.get("rule_id")
            ):
                rule_level_blocking_ids.add(str(rec["rule_id"]))
        rule_level_blocking_ids -= error_rule_ids
        return [
            issue
            for issue in self.issues
            if issue.severity not in {SEVERITY_ERROR, SEVERITY_PASS}
            and (
                issue.verdict in {"needs_input", "incomplete"}
                or issue.code == RULE_FAILED
                or (
                    issue.rule_id is not None
                    and issue.rule_id in rule_level_blocking_ids
                    and (
                        issue.severity == SEVERITY_WARNING
                        or issue.rule_id not in warning_rule_ids
                    )
                )
            )
        ]

    def partition_findings(self) -> tuple[List["Issue"], List["Issue"]]:
        """Partition this phase's issues into blocking errors and non-blocking warnings."""
        blocking = self.blocking_findings
        blocking_obj_ids = {id(issue) for issue in blocking}
        errors = [i for i in self.issues if i.severity == SEVERITY_ERROR] + blocking
        warnings = [
            i
            for i in self.issues
            if i.severity == SEVERITY_WARNING and id(i) not in blocking_obj_ids
        ]
        return errors, warnings

    @property
    def has_errors(self) -> bool:
        return (
            self.has_incomplete
            or self.has_blocking_evaluations
            or any(i.severity == SEVERITY_ERROR for i in self.issues)
        )

    @property
    def has_warnings(self) -> bool:
        return any(i.severity == SEVERITY_WARNING for i in self.issues)

    @property
    def status(self) -> str:
        if self.has_errors:
            return "FAILED"
        if self.has_warnings:
            return "WARNING"
        return "PASSED"

    def to_dict(self) -> dict:
        return {
            "status": self.status,
            "issues": [
                i.to_dict() for i in self.issues if i.severity != SEVERITY_PASS
            ],
            "yaml_in": self.yaml_in,
            "yaml_out": self.yaml_out,
            "text_report_path": self.text_report_path,
            "json_report_path": self.json_report_path,
            "extra": self.extra,
        }


def _loader_issue_counts(phases: Sequence[PhaseReport]) -> dict[str, int]:
    """Count surviving missing inputs against the rules that asked for them.

    Leave the loader's count in place for any error whose rule has no
    completed record.
    """
    errors = [
        issue
        for phase in phases
        if phase.phase == "C"
        for issue in phase.issues
        if issue.severity == SEVERITY_ERROR
    ]
    missing = Counter(
        issue.rule_id
        for issue in errors
        if issue.rule_id in REQUIRED_INPUT_RULES and issue.code in ABSENT_FIELD_CODES
    )
    if not missing:
        return {}
    completed = {
        rec["rule_id"]: rec
        for phase in phases
        for rec in phase.rule_evaluations
        if rec.get("status") == "completed"
    }
    model = completed.get("pydantic_model")
    if not model or not model["blocks"]:
        return {}
    # Some rules count only explicit nulls. The engine contract already
    # counts findings from every phase, so count each surviving finding once.
    owners = missing.keys() & completed.keys()
    counts = Counter(
        issue.rule_id
        for phase in phases
        for issue in phase.issues
        if issue.rule_id in owners and issue.severity != SEVERITY_PASS
    )
    # If the model has errors of its own, _append_engine_contract has
    # already limited its count to those errors.
    if counts and not any(i.rule_id == "pydantic_model" for i in errors):
        moved = sum(missing[rule] for rule in counts)
        counts["pydantic_model"] = max(0, model["issue_count"] - moved)
    return counts


@dataclass
class ValidationReport:
    """Aggregate of every phase run for a single config."""

    phases: List[PhaseReport] = field(default_factory=list)
    _render_mode: str = field(default="public", repr=False, compare=False)
    _render_science_fixes: str = field(default="suggest", repr=False, compare=False)
    _run_ready_checked: bool = field(default=False, repr=False, compare=False)
    _required_completed_rules: frozenset[str] | None = field(
        default=None, repr=False, compare=False
    )
    _required_accounted_rules: frozenset[str] | None = field(
        default=None, repr=False, compare=False
    )
    resolution_report: ResolutionReport | None = field(
        default=None, repr=False, compare=False
    )
    #: What ``orchestrator.publish`` needs to write the outputs, set by
    #: ``engine.validate``. None of it is serialised.
    _source_path: Path | None = field(default=None, repr=False, compare=False)
    _render_requested: bool = field(default=False, repr=False, compare=False)
    _document: PublishedDocument | None = field(
        default=None, repr=False, compare=False
    )
    #: The exception that stopped the updated YAML from being rendered.
    _document_error: Exception | None = field(default=None, repr=False, compare=False)
    #: Why the run ended before its checks, or ``None`` when they ran:
    #: ``"unread"`` (the file could not be read, or parsed as YAML),
    #: ``"refused"`` (the entry refused the document it read), ``"policy"``
    #: (a policy stop), ``"selection"`` (a suggestion to accept is not one of
    #: this file's) or ``"internal"`` (an error inside the validator).
    _stop: StopReason | None = field(default=None, repr=False, compare=False)
    _loader_counts: dict[str, int] = field(init=False, repr=False, compare=False)

    def __post_init__(self) -> None:
        # Account after merging duplicates and typos. The earlier phase's
        # own record still determines whether that phase failed.
        self._loader_counts = _loader_issue_counts(self.phases)
        if (
            self._required_completed_rules is None
            or self._required_accounted_rules is None
        ):
            from ..catalogue.rules_core import _snapshot_required_config_rules

            snap_completed, snap_accounted = _snapshot_required_config_rules()
            if self._required_completed_rules is None:
                self._required_completed_rules = snap_completed
            if self._required_accounted_rules is None:
                self._required_accounted_rules = snap_accounted

    @property
    def rule_evaluations(self) -> list[dict[str, Any]]:
        """Flat list of per-rule evaluation records across all phases."""
        counts = self._loader_counts
        return [
            dict(
                rec,
                issue_count=counts[rec["rule_id"]],
                blocks=True,
                verdict="needs_input",
            )
            if rec.get("rule_id") in counts
            else rec
            for phase in self.phases
            for rec in phase.rule_evaluations
        ]

    @property
    def incomplete_rules(self) -> list[str]:
        """Rule IDs that failed to run to completion across all phases."""
        seen: list[str] = []
        for phase in self.phases:
            for rid in phase.incomplete_rules:
                if rid not in seen:
                    seen.append(rid)
        return seen

    @property
    def has_incomplete(self) -> bool:
        """Return True when any rule failed to run to completion."""
        return bool(self.incomplete_rules)

    @property
    def verdict(self) -> str:
        """Whole-configuration Tree-2 verdict (``cannot_run | incomplete | partial | config_runnable | run_ready``)."""
        from ..catalogue.rules_core import (
            _has_full_config_completion_evidence,
            compute_config_verdict,
        )

        parse_failed = any(
            i.code in PARSE_FAILURE_CODES
            for i in self.issues
            if i.severity == SEVERITY_ERROR
        )
        phases_ran = {p.phase for p in self.phases}
        rule_evals = self.rule_evaluations
        config_checked = {"A", "B", "C"}.issubset(
            phases_ran
        ) and _has_full_config_completion_evidence(
            rule_evals,
            required_completed=self._required_completed_rules,
            required_accounted=self._required_accounted_rules,
        )
        return compute_config_verdict(
            parse_failed=parse_failed,
            rule_evaluations=rule_evals,
            issues=self.issues,
            config_checked=config_checked,
            run_ready_checked=self._run_ready_checked,
        )

    @property
    def is_config_runnable(self) -> bool:
        """Return True when the configuration reached ``config_runnable`` or ``run_ready``."""
        return self.verdict in {"config_runnable", "run_ready"}

    @property
    def is_run_ready(self) -> bool:
        """Return True when config and all four runtime readiness checks passed."""
        return self.verdict == "run_ready"

    @property
    def readiness(self) -> ReadinessSummary:
        """Structured two-level readiness summary (:class:`~supy.data_model.validation.readiness.ReadinessSummary`)."""
        from ..readiness import summarise_readiness  # noqa: PLC0415

        return summarise_readiness(self)

    @property
    def overall_status(self) -> str:
        if any(p.has_errors for p in self.phases):
            return "FAILED"
        if any(p.has_warnings for p in self.phases):
            return "WARNING"
        return "PASSED"

    @property
    def is_valid(self) -> bool:
        """Return True when no phase recorded a blocking error."""
        return not any(p.has_errors for p in self.phases)

    @property
    def has_errors(self) -> bool:
        """Return True when any phase recorded a blocking error."""
        return any(p.has_errors for p in self.phases)

    @property
    def has_warnings(self) -> bool:
        """Return True when any phase recorded a warning."""
        return any(p.has_warnings for p in self.phases)

    @property
    def issues(self) -> List[Issue]:
        """Flat list of every non-PASS issue emitted across all executed phases."""
        return [
            issue
            for phase in self.phases
            for issue in phase.issues
            if issue.severity != SEVERITY_PASS
        ]

    @property
    def errors(self) -> List[Issue]:
        """All blocking ERROR issues across executed phases."""
        return [i for i in self.issues if i.severity == SEVERITY_ERROR]

    @property
    def blocking_findings(self) -> List[Issue]:
        """Findings below ERROR severity that block, across executed phases."""
        return [issue for phase in self.phases for issue in phase.blocking_findings]

    def partition_findings(self) -> tuple[List[Issue], List[Issue]]:
        """Partition findings across executed phases into blocking errors and warnings."""
        errors: List[Issue] = []
        warnings: List[Issue] = []
        for phase in self.phases:
            phase_errors, phase_warnings = phase.partition_findings()
            errors.extend(phase_errors)
            warnings.extend(phase_warnings)
        return errors, warnings

    @property
    def warnings(self) -> List[Issue]:
        """All WARNING issues across executed phases."""
        return [i for i in self.issues if i.severity == SEVERITY_WARNING]

    @property
    def suggestions(self) -> List[Issue]:
        """All Phase B SUGGESTION issues across executed phases."""
        return [i for i in self.issues if i.severity == SEVERITY_SUGGESTION]

    @property
    def applied_fixes(self) -> List[Issue]:
        """All APPLIED_FIX issues across executed phases."""
        return [i for i in self.issues if i.severity == SEVERITY_APPLIED_FIX]

    @property
    def info(self) -> List[Issue]:
        """All INFO issues across executed phases."""
        return [i for i in self.issues if i.severity == SEVERITY_INFO]

    def to_text(
        self,
        *,
        mode: Optional[str] = None,
        science_fixes: Optional[str] = None,
    ) -> str:
        """Render this report into the canonical ASCII text report format."""
        from .renderers import render_text_report

        return render_text_report(
            self,
            mode=self._render_mode if mode is None else mode,
            science_fixes=(
                self._render_science_fixes if science_fixes is None else science_fixes
            ),
        )

    @property
    def findings(self) -> list[dict[str, Any]]:
        """Phase-free unified findings list across all executed checks (gh#2681, gh#2875)."""
        return [issue.to_finding_dict() for issue in self.issues]

    def to_dict(self) -> dict:
        return {
            "overall_status": self.overall_status,
            "verdict": self.verdict,
            "findings": self.findings,
            "rule_evaluations": self.rule_evaluations,
        }


def json_safe(value: Any) -> Any:
    """Return *value* as ``json.loads(json.dumps(value))`` would, without failing.

    Tuples become lists and keys become the strings JSON gives them. A value
    or key that ``json.dumps`` rejects (bytes, or an integer past Python's
    digit limit) becomes ``"<unserialisable TYPE>"``. When two keys come to
    the same string, one that was a string keeps it and each other one gets
    a ``#2``, ``#3`` suffix. ``NaN`` is kept, as ``json.dumps`` keeps it.
    """
    if isinstance(value, dict):
        taken = {key for key in value if isinstance(key, str)}
        out = {}
        for key, item in value.items():
            name = key
            if not isinstance(key, str):
                try:
                    name = base = next(iter(json.loads(json.dumps({key: None}))))
                except (TypeError, ValueError):
                    name = base = f"<unserialisable {type(key).__name__}>"
                count = 1
                while name in taken:
                    count += 1
                    name = f"{base}#{count}"
                taken.add(name)
            out[name] = json_safe(item)
        return out
    if isinstance(value, (list, tuple)):
        return [json_safe(item) for item in value]
    if value is None or isinstance(value, (str, bool, float)):
        return value
    try:
        json.dumps(value)
    except (TypeError, ValueError):
        return f"<unserialisable {type(value).__name__}>"
    return value


@dataclass(frozen=True)
class JSONReportWriter:
    """Writes a ``PhaseReport`` or ``ValidationReport`` to a JSON sidecar file."""

    encoding: str = "utf-8"
    indent: int = 2

    def write(
        self, filepath: PathLike, report: Union[PhaseReport, ValidationReport]
    ) -> None:
        path = Path(filepath)
        text = json.dumps(
            json_safe(report.to_dict()), indent=self.indent, ensure_ascii=True
        )
        with path.open("w", encoding=self.encoding, newline="\n") as handle:
            handle.write(text)
            handle.write("\n")


JSON_REPORT_WRITER = JSONReportWriter()

_SEVERITY_RANK: dict[str, int] = {
    SEVERITY_PASS: 0,
    SEVERITY_INFO: 1,
    SEVERITY_APPLIED_FIX: 2,
    SEVERITY_SUGGESTION: 3,
    SEVERITY_WARNING: 4,
    SEVERITY_ERROR: 5,
}
_BLOCKING_VERDICTS = frozenset({"needs_input", "incomplete"})
_BRACKET_INDEX_RE = re.compile(r"\[(\d+)\]")


def _normalise_identity_path(
    yaml_path: str | None,
    *,
    site_index: int | None = None,
    rooted: bool = False,
) -> str | None:
    """Return a canonical dotted path for ``(path, code)`` deduplication, or ``None``.

    A path is first put in its public form (``public_yaml_path``). Findings
    that name no field return ``None`` so unrelated pathless findings never
    collapse across rules or phases.
    """
    public = public_yaml_path(yaml_path, site_index=site_index, rooted=rooted)
    if public is None:
        return None
    return _BRACKET_INDEX_RE.sub(r".\1", public)


def finding_identity_key(
    issue: Issue,
) -> tuple[str, str] | None:
    """Return the ``(normalised_path, code)`` deduplication key for *issue*, or ``None``."""
    path = _normalise_identity_path(
        issue.yaml_path,
        site_index=issue.site_index,
        rooted=issue._rooted,
    )
    if path is None:
        return None
    return (path, issue.code)


def _match_written_prefix(
    candidate: str,
    norm_entries: Sequence[tuple[str, str]],
) -> tuple[str, str] | None:
    """Return ``(authored, suffix)`` for the longest matching prefix of *candidate*."""
    for norm_canon, authored in norm_entries:
        if candidate == norm_canon or candidate.startswith(norm_canon + "."):
            return authored, candidate[len(norm_canon):]
    return None


def rewrite_path(
    yaml_path: str,
    written_paths: Mapping[str, str],
    *,
    site_index: int | None = None,
) -> str:
    """Map *yaml_path* to the authored public-alias spelling when recorded."""
    if not yaml_path or not written_paths:
        return yaml_path
    direct = written_paths.get(yaml_path)
    if direct is not None:
        return direct

    norm_entries = sorted(
        (
            (_BRACKET_INDEX_RE.sub(r".\1", canonical), authored)
            for canonical, authored in written_paths.items()
        ),
        key=lambda item: len(item[0]),
        reverse=True,
    )

    dotted = _BRACKET_INDEX_RE.sub(r".\1", yaml_path)
    if site_index is not None and not dotted.startswith((
        "model.",
        "schema_version",
        "sites.",
    )):
        rel_prefix = (
            f"sites.{site_index}."
            if dotted.startswith(("properties.", "initial_states."))
            or dotted in {"properties", "initial_states"}
            else f"sites.{site_index}.properties."
        )
        hit = _match_written_prefix(rel_prefix + dotted, norm_entries)
        if hit is None:
            return yaml_path
        authored, suffix = hit
        rewritten_full = _BRACKET_INDEX_RE.sub(r".\1", authored) + suffix
        if rewritten_full.startswith(rel_prefix):
            return rewritten_full[len(rel_prefix):]
        return authored + suffix

    candidate = dotted
    if site_index is not None and dotted.startswith("sites."):
        segs = dotted.split(".")
        if len(segs) >= 2 and segs[1].isdecimal():
            candidate = ".".join(["sites", str(site_index), *segs[2:]])

    hit = _match_written_prefix(candidate, norm_entries)
    if hit is None:
        return yaml_path
    return hit[0] + hit[1]


#: Rules whose findings already carry the path as the user wrote it.
_WRITTEN_PATH_RULES = frozenset({"spelling_clash", "schema_version"})


def drop_findings_within(phases: Sequence[PhaseReport], places: Iterable[str]) -> None:
    """Drop the findings at or below *places*, which are reported already.

    The paths compared are those of the document checked, so this runs before
    :func:`rewrite_written_paths`.
    """
    from ..applicability import (  # ruff: ignore[import-outside-top-level]
        canonical_switch_path,
    )

    def steps(path: str) -> list[str]:
        # The switch of a block, as in ``stebbs.enabled``, has a name of its own.
        path = path.encode("ascii", "backslashreplace").decode("ascii")
        return _BRACKET_INDEX_RE.sub(r".\1", canonical_switch_path(path)).split(".")

    reported = [steps(place) for place in places]
    if not reported:
        return

    def is_reported(issue: Issue) -> bool:
        path = public_yaml_path(issue.yaml_path, site_index=issue.site_index, rooted=issue._rooted)
        if not path or issue.rule_id in _WRITTEN_PATH_RULES:
            return False
        return any(steps(path)[: len(place)] == place for place in reported)

    for phase_rep in phases:
        kept: list[Issue] = []
        dropped: dict[str, int] = {}
        for issue in phase_rep.issues:
            if is_reported(issue):
                rule_id = (issue.rule_id or "").strip()
                dropped[rule_id] = dropped.get(rule_id, 0) + 1
            else:
                kept.append(issue)
        if dropped:
            phase_rep.issues = kept
            _decrement_phase_evaluations(phase_rep, dropped)


def rewrite_written_paths(
    phases: Sequence[PhaseReport],
    written_paths: Mapping[str, str],
) -> None:
    """Rewrite the paths of findings, and of their changes, to those the user wrote."""
    if not written_paths:
        return
    for phase_rep in phases:
        for issue in phase_rep.issues:
            issue.changes = tuple(
                {
                    **change,
                    "yaml_path": rewrite_path(
                        change["yaml_path"], written_paths, site_index=issue.site_index
                    ),
                }
                for change in issue.changes
            )
            if not issue.yaml_path or issue.rule_id in _WRITTEN_PATH_RULES:
                continue
            rewritten = rewrite_path(
                issue.yaml_path,
                written_paths,
                site_index=issue.site_index,
            )
            if rewritten != issue.yaml_path:
                issue.yaml_path = public_yaml_path(
                    rewritten, site_index=issue.site_index, rooted=issue._rooted
                )
        evals = phase_rep.extra.get("rule_evaluations")
        if isinstance(evals, list):
            for rec in evals:
                if not isinstance(rec, dict):
                    continue
                blocked_by = rec.get("blocked_by")
                if not blocked_by:
                    continue
                rewritten_paths = list(
                    dict.fromkeys(
                        rewrite_path(path, written_paths, site_index=None)
                        if isinstance(path, str) and path
                        else path
                        for path in blocked_by
                    )
                )
                if rewritten_paths != list(blocked_by):
                    rec["blocked_by"] = rewritten_paths


def populate_blocked_rules(phases: Sequence[PhaseReport]) -> None:
    """Derive ``Issue.blocked_rules`` solely from ``blocked`` rule evaluations.

    Resets ``blocked_rules`` on every issue first so repeated calls after
    finding merges or runtime-readiness attachment stay idempotent. Matches
    ``blocked_by`` entries against blocking ``ERROR`` findings using
    ``public_yaml_path`` and ``canonical_switch_path``, attaching once to
    ``invalid_field_value`` findings (preferring non-Phase-C when both survive
    deduplication), falling back to matching blocking ``ERROR`` findings on the
    same path or declaring the path in ``_covered_switches``.
    """
    from ..applicability import (  # ruff: ignore[import-outside-top-level]
        canonical_switch_path,
    )

    def _norm(path: str) -> str:
        return canonical_switch_path(public_yaml_path(path) or path)

    for phase_rep in phases:
        for issue in phase_rep.issues:
            issue.blocked_rules = ()

    by_path: dict[str, set[str]] = {}
    for phase_rep in phases:
        for rec in phase_rep.rule_evaluations:
            if not isinstance(rec, Mapping) or rec.get("status") != "blocked":
                continue
            rid = rec.get("rule_id")
            blocked_by = rec.get("blocked_by")
            if not isinstance(rid, str) or not rid or not blocked_by:
                continue
            for path in blocked_by:
                if isinstance(path, str) and path:
                    by_path.setdefault(_norm(path), set()).add(rid)

    if not by_path:
        return

    errors_by_path: dict[str, list[Issue]] = {}
    errors_by_covered: dict[str, list[Issue]] = {}
    for phase_rep in phases:
        for issue in phase_rep.issues:
            if issue.severity != SEVERITY_ERROR:
                continue
            if issue.yaml_path:
                errors_by_path.setdefault(_norm(issue.yaml_path), []).append(issue)
            for covered in issue._covered_switches:
                if covered:
                    errors_by_covered.setdefault(_norm(covered), []).append(issue)

    accum: dict[int, tuple[Issue, set[str]]] = {}
    for cpath, rids in by_path.items():
        matching = errors_by_path.get(cpath)
        if matching:
            invalid_hits = [
                issue
                for issue in matching
                if is_invalid_field_finding(issue)
                or "invalid_field_value" in issue.also_reported_by
            ]
            if invalid_hits:
                targets = [
                    issue for issue in invalid_hits if issue.phase != "C"
                ] or invalid_hits
            else:
                targets = matching
        else:
            targets = errors_by_covered.get(cpath, [])
        for issue in targets:
            slot = accum.get(id(issue))
            if slot is None:
                accum[id(issue)] = (issue, set(rids))
            else:
                slot[1].update(rids)

    for issue, rids in accum.values():
        issue.blocked_rules = tuple(sorted(rids))


def _promote_duplicate_targets(targets: Sequence[Issue], incoming: Issue) -> bool:
    """Promote severity, verdict, metadata, and provenance on surviving findings."""
    incoming_rank = _SEVERITY_RANK.get(incoming.severity, 0)
    incoming_blocks = (
        incoming.severity == SEVERITY_ERROR
        or incoming.verdict in _BLOCKING_VERDICTS
    )
    incoming_rules = {
        r.strip()
        for r in (incoming.rule_id, *incoming.also_reported_by)
        if isinstance(r, str) and r.strip()
    }
    for target in targets:
        promoted_severity = incoming_rank > _SEVERITY_RANK.get(target.severity, 0)
        if promoted_severity:
            target.severity = incoming.severity
        if incoming_blocks and target.verdict not in _BLOCKING_VERDICTS:
            target.verdict = incoming.verdict or "needs_input"
        if target.site_index is None and incoming.site_index is not None:
            target.site_index = incoming.site_index
        if target.site_gridid is None and incoming.site_gridid is not None:
            target.site_gridid = incoming.site_gridid
        if not target.changes and (
            incoming.changes
            or (incoming.suggested_value is not None and target.suggested_value is None)
        ):
            target.suggested_value = incoming.suggested_value
            target.source = incoming.source
            target.changes = incoming.changes
        if incoming._envelope_error is not None and (
            target._envelope_error is None or promoted_severity
        ):
            target._envelope_error = incoming._envelope_error
        if incoming._covered_switches:
            target._covered_switches = tuple(
                dict.fromkeys((*target._covered_switches, *incoming._covered_switches))
            )
        if incoming_rules:
            target_rid = (target.rule_id or "").strip()
            merged_rules = (set(target.also_reported_by) | incoming_rules) - (
                {target_rid} if target_rid else set()
            )
            target.also_reported_by = tuple(sorted(merged_rules))
        if incoming._drift_hint and target._drift_hint is None:
            target._drift_hint = incoming._drift_hint
        if target._drift_hint and target._drift_hint not in target.message:
            target.message = f"{target.message}\n{target._drift_hint}"
    return incoming_blocks


def _decrement_phase_evaluations(
    phase_rep: PhaseReport, dropped_by_rule: Mapping[str, int]
) -> None:
    """Update ``rule_evaluations`` counts after dropping duplicate findings."""
    evals = phase_rep.extra.get("rule_evaluations")
    if not isinstance(evals, list):
        return
    owned_rule_ids = {
        rec.get("rule_id")
        for rec in evals
        if isinstance(rec, dict)
        and rec.get("rule_id")
        and rec.get("rule_id") != "pydantic_model"
    }
    unowned_dropped = sum(
        count for rid, count in dropped_by_rule.items() if rid not in owned_rule_ids
    )

    def count_remaining(rule_id: str) -> int:
        return sum(
            1
            for issue in phase_rep.issues
            if issue.severity != SEVERITY_PASS
            and (issue.rule_id or "").strip() == rule_id
        )

    for rec in evals:
        if not isinstance(rec, dict):
            continue
        rid = rec.get("rule_id")
        if rid == "pydantic_model" and phase_rep.phase == "C":
            if unowned_dropped:
                # The model count can include findings from rules without a
                # record, but the engine may already have excluded those.
                rec["issue_count"] = max(
                    count_remaining(rid),
                    int(rec.get("issue_count", 0)) - unowned_dropped,
                )
        elif rid in dropped_by_rule:
            rec["issue_count"] = count_remaining(rid)


def _hashable_token(value: Any) -> Any:
    """Return a hashable key component for *value* without failing on containers."""
    if value is None or isinstance(value, (str, int, float, bool)):
        return value
    return (type(value).__qualname__, repr(value))


def _should_replace_target(targets: Sequence[Issue], incoming: Issue) -> bool:
    """Return True when *incoming* should take primary ownership from a single *target*.

    Same-rule merges always keep the earlier-phase finding and promote it in
    place. Multi-finding container paths are never replaced by a single finding.
    Across distinct rules, a strictly higher-severity finding owns the fault.
    On equal severity a specific domain rule, which can say what needs the
    value, takes it over from the generic ``schema_completeness`` presence
    check, and from ``pydantic_model`` where a value is missing. A null that
    has the wrong type for the model check stays a missing value.
    """
    if len(targets) != 1:
        return False
    target = targets[0]
    target_rid = (target.rule_id or "").strip()
    incoming_rid = (incoming.rule_id or "").strip()
    if not incoming_rid or incoming_rid == target_rid:
        return False
    if (
        target_rid == "schema_completeness"
        and incoming_rid == "pydantic_model"
        and incoming._envelope_error == "TYPE_ERROR"
        and target.code in ABSENT_FIELD_CODES
    ):
        return False  # Of a null the model check says only that it is no number.
    incoming_rank = _SEVERITY_RANK.get(incoming.severity, 0)
    target_rank = _SEVERITY_RANK.get(target.severity, 0)
    if incoming_rank > target_rank:
        return True
    generic = target_rid == "schema_completeness" or (
        target_rid == "pydantic_model" and target.code in ABSENT_FIELD_CODES
    )
    return (
        incoming_rank == target_rank
        and generic
        and incoming_rid not in {"pydantic_model", "schema_completeness"}
    )


def _group_outranks(
    current_key: tuple[int, str],
    current_issues: Sequence[Issue],
    cand_key: tuple[int, str],
    cand_issues: Sequence[Issue],
) -> bool:
    """Return True when *cand* should take primary ownership over *current*.

    Preserves multi-finding container groups over single-finding groups
    regardless of input order; for single-finding groups of distinct rules,
    prefers strictly higher severity and lets specific domain rules (other
    than ``pydantic_model``) take ownership from ``schema_completeness`` on
    equal severity. Same-rule cross-phase merges always keep the earlier phase.
    """
    _, current_rid = current_key
    _, cand_rid = cand_key
    if cand_rid == current_rid:
        return False
    if (
        len(current_issues) == 1
        and len(cand_issues) > 1
        and cand_rid != "pydantic_model"
        and (
            cand_key[0] == current_key[0]
            or current_rid == "schema_completeness"
            or max(_SEVERITY_RANK.get(i.severity, 0) for i in cand_issues)
            > _SEVERITY_RANK.get(current_issues[0].severity, 0)
        )
    ):
        return True
    if len(current_issues) > 1 or len(cand_issues) > 1:
        return False
    return _should_replace_target(current_issues, cand_issues[0])


def _speak_of_a_refused_value_once(phases: Sequence[PhaseReport]) -> None:
    """Give a value that the model check and a rule refuse one path and one code.

    They then merge into one finding. A rule that refuses the value can say why, so
    its code counts. A rule that calls the value absent could only not read it, unless
    the value is empty: then the words of the model check count.
    """
    errors = [
        (key[0], issue)
        for phase in phases
        for issue in phase.issues
        if issue.severity == SEVERITY_ERROR and (key := finding_identity_key(issue))
    ]
    refused = {
        path: issue
        for path, issue in errors
        if issue.rule_id == "pydantic_model" and issue.code.startswith("value.")
    }
    empty = {
        issue.yaml_path
        for phase in phases
        for issue in phase.issues
        if issue.rule_id == "schema_completeness" and issue.code in ABSENT_FIELD_CODES
    }
    for path, issue in errors:
        if issue.rule_id == "pydantic_model":
            continue
        # The number and the reference of a value lie one level below it.
        own = (path, f"{path}.value", f"{path}.ref")
        model = next((refused[place] for place in own if place in refused), None)
        if model is None:
            continue
        if issue.code.startswith("value.") or issue.rule_id == "invalid_field_value":
            if model is not refused.get(own[2]):
                model.yaml_path, model.code = issue.yaml_path, issue.code
        elif (
            issue.code in ABSENT_FIELD_CODES
            and issue.yaml_path not in empty
            and "schema_completeness" not in issue.also_reported_by
        ):
            for name in ("yaml_path", "code", "message", "suggested_value"):
                setattr(issue, name, getattr(model, name))


def _leave_values_to_the_other_checks(phases: Sequence[PhaseReport]) -> None:
    """Drop what the rules kept as data say on a value that another check refuses.

    They speak only with ``SUEWS_VALIDATOR=graph``. The check of the loaded model
    comes after them, so what it says is known only here. A milder finding that such
    a finding took the place of in an earlier merge comes back when it goes.
    """
    issues = [issue for phase in phases for issue in phase.issues]
    if all(issue.rule_id != ON_VALUES for issue in issues):
        return
    told = [
        Told(issue.yaml_path, issue.message, issue.code)
        for issue in issues
        if issue.severity == SEVERITY_ERROR and issue.rule_id != ON_VALUES
    ]
    seen: set[str | None] = set()
    back: list[tuple[PhaseReport, Issue]] = []
    for phase in phases:
        kept = []
        for issue in phase.issues:
            place = issue.yaml_path
            if issue.rule_id == ON_VALUES:
                if place in seen or is_told(place, issue.code, told):
                    back.extend(issue._stands_for)
                    continue
                seen.add(place)
            kept.append(issue)
        phase.issues = kept
    for phase, issue in back:
        phase.issues.append(issue)


def merge_phase_findings(
    phases: Sequence[PhaseReport],
) -> None:
    """Merge duplicate findings across rules and *phases* by ``(path, code)``.

    A fault found by two rules (in the same phase or across phases) or by the
    same rule across phases is reported once, retaining the stricter severity,
    blocking verdict, and provenance in ``also_reported_by``. Same-rule distinct
    findings are grouped before ownership selection so multi-fault container
    paths survive regardless of input order; across single-finding groups of
    distinct rules, a strictly higher-severity rule (or a non-``pydantic_model``
    domain rule tying with ``schema_completeness``) takes primary ownership and
    records the superseded rule in ``also_reported_by``. Exact duplicates within
    a phase merge severity and metadata before being dropped, and pathless
    findings never collapse across rules or phases.
    """
    _leave_values_to_the_other_checks(phases)
    _speak_of_a_refused_value_once(phases)
    dropped_ids_by_phase: dict[int, set[int]] = {}
    dropped_by_phase_rule: dict[int, dict[str, int]] = {}
    promoted_rules: dict[int, set[str]] = {}
    groups: dict[tuple[str, str], dict[tuple[int, str], list[Issue]]] = {}

    def _mark_dropped(p_idx: int, issue: Issue, *, absorbed_error: bool) -> None:
        dropped_ids_by_phase.setdefault(p_idx, set()).add(id(issue))
        rid = (issue.rule_id or "").strip()
        if rid:
            counts = dropped_by_phase_rule.setdefault(p_idx, {})
            counts[rid] = counts.get(rid, 0) + 1
            if absorbed_error and issue.severity == SEVERITY_ERROR:
                phases[p_idx]._absorbed_error_rules.add(rid)

    for phase_idx, phase_rep in enumerate(phases):
        seen_in_phase: dict[tuple[str, str, int | None, Any, str, str], Issue] = {}
        for issue in phase_rep.issues:
            orig_rule_id = (issue.rule_id or "").strip()
            if not orig_rule_id:
                continue
            key = finding_identity_key(issue)
            loc_token = (
                (issue._source_path or "").strip() if key is None else key[0]
            )
            # These rules miss a value once, however two passes label its site.
            # Others tell several faults at one path apart by the message.
            absent = (
                key is not None
                and orig_rule_id in REQUIRED_INPUT_RULES
                and issue.code in ABSENT_FIELD_CODES
            )
            exact_key = (
                orig_rule_id,
                issue.code,
                issue.site_index,
                None if absent else _hashable_token(issue.site_gridid),
                loc_token,
                "" if absent else issue.message,
            )
            existing_exact = seen_in_phase.get(exact_key)
            if existing_exact is not None:
                if _promote_duplicate_targets([existing_exact], issue):
                    promoted_rules.setdefault(phase_idx, set()).add(orig_rule_id)
                _mark_dropped(phase_idx, issue, absorbed_error=False)
                continue
            seen_in_phase[exact_key] = issue
            if key is not None:
                groups.setdefault(key, {}).setdefault(
                    (phase_idx, orig_rule_id), []
                ).append(issue)

    for sub_groups_map in groups.values():
        if len(sub_groups_map) <= 1:
            continue
        entries = list(sub_groups_map.items())
        has_phase_a_vld = any(
            rid == "vertical_layer_dimensions" and phases[p_idx].phase == "A"
            for (p_idx, rid), _ in entries
        )
        if has_phase_a_vld:
            mergeable: list[tuple[tuple[int, str], list[Issue]]] = []
            for (p_idx, rid), grp_issues in entries:
                if rid == "vertical_layer_dimensions" and phases[p_idx].phase == "B":
                    merge_in = [i for i in grp_issues if i._layer_check == LAYER_LENGTH]
                    if merge_in:
                        mergeable.append(((p_idx, rid), merge_in))
                else:
                    mergeable.append(((p_idx, rid), grp_issues))
            entries = mergeable
            if len(entries) <= 1:
                continue

        winner_key, winner_issues = entries[0]
        for cand_key, cand_issues in entries[1:]:
            if _group_outranks(winner_key, winner_issues, cand_key, cand_issues):
                winner_key, winner_issues = cand_key, cand_issues

        for loser_key, loser_issues in entries:
            if loser_key == winner_key:
                continue
            for issue in loser_issues:
                # A finding that is already as severe takes the duplicate alone;
                # milder ones beside it say something else and stay as they are.
                rank = _SEVERITY_RANK.get(issue.severity, 0)
                matching = [
                    winner
                    for winner in winner_issues
                    if _SEVERITY_RANK.get(winner.severity, 0) >= rank
                ]
                if _promote_duplicate_targets(matching or winner_issues, issue):
                    promoted_rules.setdefault(winner_key[0], set()).add(winner_key[1])
                if winner_key[1] == ON_VALUES and issue.severity != SEVERITY_ERROR:
                    winner_issues[0]._stands_for.append((phases[loser_key[0]], issue))
                _mark_dropped(loser_key[0], issue, absorbed_error=True)

    for phase_idx, dropped_ids in dropped_ids_by_phase.items():
        phase_rep = phases[phase_idx]
        phase_rep.issues = [
            item for item in phase_rep.issues if id(item) not in dropped_ids
        ]
        counts = dropped_by_phase_rule.get(phase_idx)
        if counts:
            _decrement_phase_evaluations(phase_rep, counts)

    for first_phase_idx, rule_ids in promoted_rules.items():
        evals = phases[first_phase_idx].extra.get("rule_evaluations")
        if not isinstance(evals, list):
            continue
        for rec in evals:
            if isinstance(rec, dict) and rec.get("rule_id") in rule_ids:
                rec["blocks"] = True
                if rec.get("verdict") not in _BLOCKING_VERDICTS:
                    rec["verdict"] = "needs_input"


def filter_duplicate_runtime_issues(
    phases: Sequence[PhaseReport],
    runtime_issues: Sequence[Issue],
) -> list[Issue]:
    """Drop *runtime_issues* already reported in *phases* by ``(path, code)``.

    Delegates to :func:`merge_phase_findings` so ownership transfer, severity
    and verdict promotion, provenance (``also_reported_by``), and pathless or
    container-path guards match the main validation pass.
    """
    if not runtime_issues:
        return []
    rt_phase = PhaseReport(phase="C", issues=list(runtime_issues))
    merge_phase_findings([*phases, rt_phase])
    return rt_phase.issues


_TYPO_PATH_PART_RE = re.compile(r"^([^\[\].]+)((?:\[\d+\])*)$")
_TYPO_INDEX_RE = re.compile(r"\[(\d+)\]")


def _split_typo_path(
    yaml_path: str | None,
) -> tuple[tuple[str | int, ...], str, tuple[str | int, ...]] | None:
    """Split a public YAML path into ``(parent_tokens, leaf, full_loc)``.

    Returns ``None`` for empty paths, paths ending in a list index (which
    address a sequence element rather than a mapping key), or paths containing
    overlong bracketed digit sequences.
    """
    if not yaml_path or yaml_path.endswith("]"):
        return None
    tokens: list[str | int] = []
    for part in yaml_path.split("."):
        match = _TYPO_PATH_PART_RE.match(part)
        if not match:
            return None
        tokens.append(match.group(1))
        for idx_str in _TYPO_INDEX_RE.findall(match.group(2)):
            if len(idx_str) > 9:
                return None
            tokens.append(int(idx_str))
    if not tokens or not isinstance(tokens[-1], str):
        return None
    return (tuple(tokens[:-1]), tokens[-1], tuple(tokens))


def _ascii_label(text: str) -> str:
    """Escape non-ASCII or control characters so diagnostics stay printable ASCII."""
    return "".join(
        ch if 0x20 <= ord(ch) <= 0x7E else ch.encode("unicode_escape").decode("ascii")
        for ch in text
    )


def _resolve_parent_mapping(
    raw_data: Mapping[str, Any] | None,
    parent_tokens: tuple[str | int, ...],
) -> Mapping[str, Any] | None:
    """Resolve *parent_tokens* inside *raw_data*, returning the mapping or ``None``."""
    if not isinstance(raw_data, Mapping):
        return None
    cur: Any = raw_data
    for tok in parent_tokens:
        if isinstance(tok, int):
            if (
                isinstance(cur, Sequence)
                and not isinstance(cur, (str, bytes))
                and 0 <= tok < len(cur)
            ):
                cur = cur[tok]
            else:
                return None
        elif isinstance(cur, Mapping) and tok in cur:
            cur = cur[tok]
        else:
            return None
    return cur if isinstance(cur, Mapping) else None


def _osa_distance(a: str, b: str) -> int:
    """Return the optimal string alignment distance between *a* and *b*."""
    if a == b:
        return 0
    la, lb = len(a), len(b)
    if la == 0:
        return lb
    if lb == 0:
        return la
    prev2 = [0] * (lb + 1)
    prev1 = list(range(lb + 1))
    curr = [0] * (lb + 1)
    for i in range(1, la + 1):
        curr[0] = i
        ai = a[i - 1]
        for j in range(1, lb + 1):
            cost = 0 if ai == b[j - 1] else 1
            val = min(
                prev1[j] + 1,
                curr[j - 1] + 1,
                prev1[j - 1] + cost,
            )
            if i > 1 and j > 1 and ai == b[j - 2] and a[i - 2] == b[j - 1]:
                val = min(val, prev2[j - 2] + 1)
            curr[j] = val
        prev2, prev1, curr = prev1, curr, prev2
    return prev1[lb]


def _typo_distance(unknown_leaf: str, missing_leaf: str) -> int | None:
    """Return edit distance when *unknown_leaf* is a high-confidence typo of *missing_leaf*."""
    a = unknown_leaf.casefold()
    b = missing_leaf.casefold()
    if a == b:
        return 0
    if min(len(a), len(b)) < 2 or abs(len(a) - len(b)) > 2:
        return None
    dl = _osa_distance(a, b)
    if dl == 1:
        return 1
    if (
        max(len(a), len(b)) >= 6
        and dl == 2
        and difflib.SequenceMatcher(None, a, b, autojunk=False).ratio() >= 0.80
    ):
        return 2
    return None


def merge_typo_findings(
    phases: Sequence[PhaseReport],
    *,
    raw_data: Mapping[str, Any] | None = None,
) -> None:
    """Merge an unrecognised key with its uniquely matching missing sibling.

    Runs after :func:`merge_phase_findings` and before
    :func:`populate_blocked_rules`. Within each parent mapping, pairs a
    surviving ``field.unknown`` finding with a strictly absent sibling in
    ``ABSENT_FIELD_CODES`` only when:

    - the unknown key is neither a known legacy rename nor a moved input path;
    - when *raw_data* is supplied, the missing key is absent from the resolved
      parent mapping (so an explicit ``null`` is never treated as a typo);
    - the pair passes :func:`_typo_distance` and is strictly 1-to-1 mutually
      unique among qualifying candidates in that parent mapping; and
    - no already-present non-unknown sibling in the parent mapping is strictly
      closer (smaller edit distance) to the unknown key.

    The surviving finding remains anchored at the unknown key with
    ``code="field.unknown"``, promotes severity and blocking verdict, omits any
    schema-version drift hint, records a rename suggestion, merges provenance
    into ``also_reported_by``, appends the missing path to ``_covered_switches``
    so downstream ``blocked_rules`` attach to it, drops the absorbed missing
    finding, and updates ``rule_evaluations`` counts.
    """
    unknown_by_parent: dict[
        tuple[str | int, ...],
        dict[str, tuple[tuple[str | int, ...], list[tuple[int, Issue]]]],
    ] = {}
    missing_by_parent: dict[
        tuple[str | int, ...], dict[str, list[tuple[int, Issue]]]
    ] = {}

    for phase_idx, phase_rep in enumerate(phases):
        for issue in phase_rep.issues:
            if not issue.yaml_path:
                continue
            if issue.code == "field.unknown":
                parsed = _split_typo_path(issue.yaml_path)
                if parsed is None:
                    continue
                parent_tokens, leaf, full_loc = parsed
                bucket = unknown_by_parent.setdefault(parent_tokens, {})
                entry = bucket.get(leaf)
                if entry is None:
                    bucket[leaf] = (full_loc, [(phase_idx, issue)])
                else:
                    entry[1].append((phase_idx, issue))
            elif issue.code in ABSENT_FIELD_CODES:
                parsed = _split_typo_path(issue.yaml_path)
                if parsed is None:
                    continue
                parent_tokens, leaf, _ = parsed
                missing_by_parent.setdefault(parent_tokens, {}).setdefault(
                    leaf, []
                ).append((phase_idx, issue))

    shared_parents = unknown_by_parent.keys() & missing_by_parent.keys()
    if not shared_parents:
        return

    from ...core.config import (  # ruff: ignore[import-outside-top-level]
        _legacy_yaml_key_suggestion,
        _moved_input_location,
    )

    dropped_ids_by_phase: dict[int, set[int]] = {}
    dropped_by_phase_rule: dict[int, dict[str, int]] = {}
    promoted_rules: dict[int, set[str]] = {}

    has_raw_data = isinstance(raw_data, Mapping)
    for parent_tokens in shared_parents:
        raw_unknown = unknown_by_parent[parent_tokens]
        raw_missing = missing_by_parent[parent_tokens]
        all_unknown_leaves = set(raw_unknown)
        parent_map = _resolve_parent_mapping(raw_data, parent_tokens)
        if has_raw_data and parent_map is None:
            continue

        eligible_unknown = {
            leaf: entries
            for leaf, (full_loc, entries) in raw_unknown.items()
            if (parent_map is None or leaf in parent_map)
            and _legacy_yaml_key_suggestion(leaf) is None
            and _moved_input_location(full_loc) is None
        }
        eligible_missing = {
            leaf: entries
            for leaf, entries in raw_missing.items()
            if leaf not in all_unknown_leaves
            and (parent_map is None or leaf not in parent_map)
        }
        if not eligible_unknown or not eligible_missing:
            continue

        u_to_m: dict[str, list[tuple[int, str]]] = {}
        m_to_u: dict[str, list[str]] = {}
        for u_leaf in eligible_unknown:
            for m_leaf in eligible_missing:
                dist = _typo_distance(u_leaf, m_leaf)
                if dist is None:
                    continue
                u_to_m.setdefault(u_leaf, []).append((dist, m_leaf))
                m_to_u.setdefault(m_leaf, []).append(u_leaf)

        if not u_to_m:
            continue

        present_valid_folded: list[str] = []
        if parent_map is not None:
            present_valid_folded = [
                k.casefold()
                for k in parent_map
                if isinstance(k, str)
                and k not in all_unknown_leaves
                and not k.startswith("_")
            ]

        for u_leaf, partners in u_to_m.items():
            if len(partners) != 1:
                continue
            dist, m_leaf = partners[0]
            if len(m_to_u.get(m_leaf, ())) != 1:
                continue
            if dist > 0 and present_valid_folded:
                u_folded = u_leaf.casefold()
                if any(
                    abs(len(u_folded) - len(k_folded)) < dist
                    and _osa_distance(u_folded, k_folded) < dist
                    for k_folded in present_valid_folded
                ):
                    continue

            u_entries = eligible_unknown[u_leaf]
            m_entries = eligible_missing[m_leaf]
            u_phase_idx, u_issue = u_entries[0]
            orig_envelope = u_issue._envelope_error
            u_issue._drift_hint = None

            for m_phase_idx, m_issue in m_entries:
                m_blocks = _promote_duplicate_targets([u_issue], m_issue)
                if m_blocks:
                    u_rid = (u_issue.rule_id or "").strip()
                    if u_rid:
                        promoted_rules.setdefault(u_phase_idx, set()).add(u_rid)
                if m_issue.yaml_path:
                    u_issue._covered_switches = tuple(
                        dict.fromkeys((*u_issue._covered_switches, m_issue.yaml_path))
                    )
                dropped_ids_by_phase.setdefault(m_phase_idx, set()).add(id(m_issue))
                m_rid = (m_issue.rule_id or "").strip()
                if m_rid:
                    counts = dropped_by_phase_rule.setdefault(m_phase_idx, {})
                    counts[m_rid] = counts.get(m_rid, 0) + 1
                    if m_issue.severity == SEVERITY_ERROR:
                        phases[m_phase_idx]._absorbed_error_rules.add(m_rid)

            if orig_envelope is not None:
                u_issue._envelope_error = orig_envelope
            u_issue._drift_hint = None
            u_label = _ascii_label(u_leaf)
            m_label = _ascii_label(m_leaf)
            path_label = _ascii_label(u_issue.yaml_path or "")
            u_issue.message = (
                f"Unknown parameter '{u_label}' at {path_label}; "
                f"did you mean '{m_label}'? Rename '{u_label}' to '{m_label}'."
            )
            u_issue.suggested_value = f"Rename '{u_label}' to '{m_label}'"

    for phase_idx, dropped_ids in dropped_ids_by_phase.items():
        phase_rep = phases[phase_idx]
        phase_rep.issues = [
            item for item in phase_rep.issues if id(item) not in dropped_ids
        ]
        counts = dropped_by_phase_rule.get(phase_idx)
        if counts:
            _decrement_phase_evaluations(phase_rep, counts)

    for u_phase_idx, rule_ids in promoted_rules.items():
        evals = phases[u_phase_idx].extra.get("rule_evaluations")
        if not isinstance(evals, list):
            continue
        for rec in evals:
            if isinstance(rec, dict) and rec.get("rule_id") in rule_ids:
                rec["blocks"] = True
                if rec.get("verdict") not in _BLOCKING_VERDICTS:
                    rec["verdict"] = "needs_input"
