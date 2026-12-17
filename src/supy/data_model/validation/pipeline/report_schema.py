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

import json
import re
from collections.abc import Mapping, Sequence
from dataclasses import dataclass, field
from functools import lru_cache
from pathlib import Path
from typing import TYPE_CHECKING, Any, List, Optional, Union

from ..problem_codes import (
    LAYER_LENGTH,
    PARSE_FAILURE_CODES,
    RULE_FAILED,
    is_known_problem_code,
)

if TYPE_CHECKING:  # pragma: no cover - import only for annotations (cycle at runtime)
    from ..readiness import ReadinessSummary

PathLike = Union[str, Path]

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
    message says what it is about.
    """
    raw = (yaml_path or "").strip()
    if not raw:
        return None
    head = _SITE_HEAD_RE.match(raw)
    if head is not None:
        written = int(head.group(1) or head.group(2))
        index = site_index if site_index is not None else written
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

    def __setattr__(self, name: str, value: Any) -> None:
        if name == "code" and not is_known_problem_code(value):
            raise ValueError(
                f"Unknown problem code {value!r}; register it in "
                "supy.data_model.validation.problem_codes.PROBLEM_CODES (gh#2870)."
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
                f"Unknown problem code {self.code!r}; register it in "
                "supy.data_model.validation.problem_codes.PROBLEM_CODES (gh#2870)."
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
        self.blocked_rules = tuple(self.blocked_rules)
        resolved_category = catalogue_category(self.rule_id)
        if resolved_category is not None:
            self.category = resolved_category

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
        error_rule_ids = {
            issue.rule_id
            for issue in self.issues
            if issue.severity == SEVERITY_ERROR and issue.rule_id is not None
        }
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

    def __post_init__(self) -> None:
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
        return [
            rec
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


@dataclass(frozen=True)
class JSONReportWriter:
    """Writes a ``PhaseReport`` or ``ValidationReport`` to a JSON sidecar file."""

    encoding: str = "utf-8"
    indent: int = 2

    def write(
        self, filepath: PathLike, report: Union[PhaseReport, ValidationReport]
    ) -> None:
        path = Path(filepath)
        text = json.dumps(report.to_dict(), indent=self.indent, ensure_ascii=False)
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
    source_path: str | None = None,
    rooted: bool = False,
) -> str:
    """Return a canonical dotted path for ``(rule_id, path)`` deduplication.

    A path is first put in its public form (``public_yaml_path``). A finding
    that names no field is keyed by the text its rule wrote (*source_path*)
    under its site, so two such findings of one rule stay apart.
    """
    public = public_yaml_path(yaml_path, site_index=site_index, rooted=rooted)
    if public is None:
        label = (source_path or "").strip()
        parts = [p for p in ("" if site_index is None else f"sites.{site_index}", label) if p]
        return ".".join(parts)
    return _BRACKET_INDEX_RE.sub(r".\1", public)


_IDENTITY_RULE_ALIASES: Mapping[str, str] = {
    # Phase C's static kernel rule checks the same fraction-sum invariant as
    # Phase B's ``land_cover`` rule on the same ``paved.sfr`` path (gh#2681).
    "land_cover_sum_kernel": "land_cover",
}


def finding_identity_key(
    issue: Issue,
) -> tuple[str, str]:
    """Return the ``(rule_id, normalised_path)`` deduplication key for *issue*."""
    rule_id = (issue.rule_id or "").strip()
    rule_id = _IDENTITY_RULE_ALIASES.get(rule_id, rule_id)
    path = _normalise_identity_path(
        issue.yaml_path,
        site_index=issue.site_index,
        source_path=issue._source_path,
        rooted=issue._rooted,
    )
    return (rule_id, path)


def _match_written_prefix(
    candidate: str,
    norm_entries: Sequence[tuple[str, str]],
) -> tuple[str, str] | None:
    """Return ``(authored, suffix)`` for the longest matching prefix of *candidate*."""
    for norm_canon, authored in norm_entries:
        if candidate == norm_canon or candidate.startswith(norm_canon + "."):
            return authored, candidate[len(norm_canon):]
    return None


def _rewrite_one_path(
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


def rewrite_written_paths(
    phases: Sequence[PhaseReport],
    written_paths: Mapping[str, str],
) -> None:
    """Rewrite finding paths in *phases* to the user's authored public aliases."""
    if not written_paths:
        return
    for phase_rep in phases:
        for issue in phase_rep.issues:
            if not issue.yaml_path or issue.rule_id == "spelling_clash":
                continue
            rewritten = _rewrite_one_path(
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
                rewritten_paths = [
                    _rewrite_one_path(path, written_paths, site_index=None)
                    if isinstance(path, str) and path
                    else path
                    for path in blocked_by
                ]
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
                issue for issue in matching if is_invalid_field_finding(issue)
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
    """Promote severity, verdict, and site metadata on surviving findings."""
    incoming_rank = _SEVERITY_RANK.get(incoming.severity, 0)
    incoming_blocks = (
        incoming.severity == SEVERITY_ERROR
        or incoming.verdict in _BLOCKING_VERDICTS
    )
    for target in targets:
        if incoming_rank > _SEVERITY_RANK.get(target.severity, 0):
            target.severity = incoming.severity
        if incoming_blocks and target.verdict not in _BLOCKING_VERDICTS:
            target.verdict = incoming.verdict or "needs_input"
        if target.site_index is None and incoming.site_index is not None:
            target.site_index = incoming.site_index
        if target.site_gridid is None and incoming.site_gridid is not None:
            target.site_gridid = incoming.site_gridid
    return incoming_blocks


def _decrement_phase_evaluations(
    phase_rep: PhaseReport, dropped_by_rule: Mapping[str, int]
) -> None:
    """Update ``rule_evaluations`` counts after dropping duplicate findings."""
    evals = phase_rep.extra.get("rule_evaluations")
    if not isinstance(evals, list):
        return
    total_dropped = sum(dropped_by_rule.values())
    for rec in evals:
        if not isinstance(rec, dict):
            continue
        rid = rec.get("rule_id")
        if rid in dropped_by_rule:
            rec["issue_count"] = max(
                0, int(rec.get("issue_count", 0)) - dropped_by_rule[rid]
            )
        elif rid == "pydantic_model" and phase_rep.phase == "C":
            rec["issue_count"] = max(
                0, int(rec.get("issue_count", 0)) - total_dropped
            )


def _hashable_token(value: Any) -> Any:
    """Return a hashable key component for *value* without failing on containers."""
    if value is None or isinstance(value, (str, int, float, bool)):
        return value
    return (type(value).__qualname__, repr(value))


def merge_phase_findings(
    phases: Sequence[PhaseReport],
) -> None:
    """Merge duplicate findings across *phases* by ``(rule_id, path)``.

    A fault found by both a catalogue rule and the model check (or two routes)
    is reported once, retaining the stricter severity and blocking verdict.
    Within a single phase, distinct messages on a container path are preserved
    while exact duplicates are dropped.
    """
    seen_cross_phase: dict[tuple[str, str], tuple[int, list[Issue]]] = {}
    promoted_rules: dict[int, set[str]] = {}

    for phase_idx, phase_rep in enumerate(phases):
        kept: list[Issue] = []
        seen_in_phase: set[tuple[str, str, int | None, Any, str]] = set()
        dropped_by_rule: dict[str, int] = {}

        for issue in phase_rep.issues:
            orig_rule_id = (issue.rule_id or "").strip()
            key = finding_identity_key(issue)
            rule_id = key[0]
            if not rule_id:
                kept.append(issue)
                continue

            raw_path = key[1]
            exact_key = (
                rule_id,
                raw_path,
                issue.site_index,
                _hashable_token(issue.site_gridid),
                issue.message,
            )
            if exact_key in seen_in_phase:
                dropped_by_rule[orig_rule_id] = (
                    dropped_by_rule.get(orig_rule_id, 0) + 1
                )
                continue

            existing = seen_cross_phase.get(key)
            if (
                existing is not None
                and existing[0] != phase_idx
                and not (
                    rule_id == "vertical_layer_dimensions"
                    and phases[existing[0]].phase == "A"
                    and phase_rep.phase == "B"
                    and issue._layer_check != LAYER_LENGTH
                )
            ):
                if _promote_duplicate_targets(existing[1], issue):
                    target_rules = promoted_rules.setdefault(existing[0], set())
                    target_rules.add(rule_id)
                    for target in existing[1]:
                        if target.rule_id:
                            target_rules.add(target.rule_id.strip())
                dropped_by_rule[orig_rule_id] = (
                    dropped_by_rule.get(orig_rule_id, 0) + 1
                )
                continue

            seen_in_phase.add(exact_key)
            kept.append(issue)
            if existing is None:
                seen_cross_phase[key] = (phase_idx, [issue])
            else:
                existing[1].append(issue)

        if dropped_by_rule:
            phase_rep.issues = kept
            _decrement_phase_evaluations(phase_rep, dropped_by_rule)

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
    """Drop *runtime_issues* already reported in *phases* by ``(rule_id, path)``.

    Promotes severity and blocking verdict on the surviving finding(s) in
    *phases*, including their ``rule_evaluations`` entries, while preserving
    multiple distinct messages emitted together inside *runtime_issues*.
    """
    existing_by_key: dict[tuple[str, str], tuple[int, list[Issue]]] = {}
    for phase_idx, phase_rep in enumerate(phases):
        for issue in phase_rep.issues:
            key = finding_identity_key(issue)
            if not key[0]:
                continue
            entry = existing_by_key.get(key)
            if entry is None:
                existing_by_key[key] = (phase_idx, [issue])
            else:
                entry[1].append(issue)

    kept: list[Issue] = []
    seen_runtime: set[tuple[str, str, int | None, Any, str]] = set()
    promoted_rules: dict[int, set[str]] = {}
    for issue in runtime_issues:
        key = finding_identity_key(issue)
        rule_id = key[0]
        if not rule_id:
            kept.append(issue)
            continue
        raw_path = key[1]
        exact_key = (
            rule_id,
            raw_path,
            issue.site_index,
            _hashable_token(issue.site_gridid),
            issue.message,
        )
        if exact_key in seen_runtime:
            continue
        existing = existing_by_key.get(key)
        if existing is not None:
            if _promote_duplicate_targets(existing[1], issue):
                target_rules = promoted_rules.setdefault(existing[0], set())
                target_rules.add(rule_id)
                for target in existing[1]:
                    if target.rule_id:
                        target_rules.add(target.rule_id.strip())
            continue
        seen_runtime.add(exact_key)
        kept.append(issue)

    for first_phase_idx, rule_ids in promoted_rules.items():
        evals = phases[first_phase_idx].extra.get("rule_evaluations")
        if not isinstance(evals, list):
            continue
        for rec in evals:
            if isinstance(rec, dict) and rec.get("rule_id") in rule_ids:
                rec["blocks"] = True
                if rec.get("verdict") not in _BLOCKING_VERDICTS:
                    rec["verdict"] = "needs_input"
    return kept
