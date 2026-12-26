"""Engine-contract checks reported beside other model errors (gh#2670).

When collect-all validation has already found an error, the configuration may
not build, and ``SUEWSConfig.validate_for_engine()`` stops at its first
failing check, so engine-contract findings independent of that error were
lost. Here the engine-contract (``run_ready``) catalogue rules run on the
document itself:

- a rule whose inputs are valid runs and reports under its own ``rule_id``;
- a rule that reads a field the model check found invalid is held back and
  reported as skipped, naming that field; no default is put in its place;
- a rule that would read a schema default because the field is there only
  under a misspelt key is held back in the same way, naming that key.

When the configuration does build, ``validate_for_engine()`` still runs as a
backstop, and only the findings not already reported are kept.
"""

from __future__ import annotations

from collections import deque
from collections.abc import Iterable, Mapping, Sequence
from copy import deepcopy
import dataclasses
from typing import Any, get_args

from pydantic import BaseModel, ValidationError
from pydantic_core import SchemaValidator, core_schema

from ..core.field_names import spellings_of
from ..core.surface import strip_vertical_layer_cross_facet_keys_in_raw_config
from .applicability import RuleApplicability, thaw_for_source_view
from .catalogue.rules_core import (
    MAIN_PASS_LEVELS,
    RuleEvaluationRecord,
    RulesRegistry,
    ValidationContext,
    ValidationResult,
    blocking_field_paths,
    field_label,
    normalise_field_path,
)
from .catalogue.waiting import Need, parts_of, water_use_observed
from .pipeline.document import is_ref_wrapper, read_raw_tokens
from .pipeline.report_schema import (
    Issue,
    _typo_distance,
    finding_identity_key,
    is_invalid_field_finding,
)
from .read_conditions import compile_activation_graph
from .rules.typed_view import (
    lax_integer,
    model_integer,
)

# Pydantic appends the member of a union or a validator wrapper to the
# location of a field error (``sfr.RefValue[float].value``, ``tstep.int``).
# These segments are not fields: the path stops before the first of them.
_TYPE_TAGS = frozenset({
    "bool",
    "bytes",
    "date",
    "datetime",
    "decimal",
    "dict",
    "float",
    "int",
    "list",
    "none",
    "set",
    "str",
    "tuple",
})

ENGINE_CONTRACT_LEVELS: tuple[str, ...] = ("run_ready",)

def _is_daywat_switch_path(path: Any) -> bool:
    norm = tuple(normalise_field_path(path).split("."))
    return (
        len(norm) >= 5
        and norm[0] == "sites"
        and norm[2:5] == ("properties", "irrigation", "daywat")
    )


@dataclasses.dataclass(frozen=True)
class _Scope:
    blocked: tuple[tuple[int, str], ...] = ()
    paths: tuple[str, ...] = ()
    runnable: bool = True
    activity_unknown: bool = False

    def decision(self, original):
        """Keep independent branches runnable when a switch is refused."""
        if not self.paths:
            return original
        if original.value == "does_not_apply" and not self.activity_unknown:
            return original
        if self.runnable and original.value != "does_not_apply":
            return RuleApplicability("applies")
        if original.value == "unknown" and original.blocked_by:
            return original
        return RuleApplicability("unknown", blocked_by=self.paths)

    def run(self, rule_id, rule_fn, context):
        if self.paths:
            context = dataclasses.replace(context, blocked_instances=self.blocked)
        yield from rule_fn(context)


def _unreadable_intervals(view):
    """Catch malformed control values even when an earlier validator failed."""
    control = view.control.raw
    if model_integer(control.get("tstep", 300)) is None:
        yield "model.control.tstep"
    output = control.get("output")
    if isinstance(output, Mapping):
        freq = output.get("freq")
        if freq is not None and lax_integer(freq) is None:
            yield "model.control.output.freq"


def plan_instances(
    items, view, inspection, metadata, levels, invalid_paths, *, build_model=True
):
    """Plan before execution, independently of how refused switches are reported."""
    supplied = tuple(invalid_paths)
    model_invalid = ()
    if build_model and (
        levels is None or set(MAIN_PASS_LEVELS).intersection(levels)
    ):
        _, model_invalid = _build_model(thaw_for_source_view(view.raw))
    # The canonical switch keys include those covered by domain-specific
    # errors. Keep the original spelling of any more specific model error.
    switches = (*inspection.switch_errors, *inspection.null_switch_errors)
    if water_use_observed(view):
        switches = tuple(path for path in switches if not _is_daywat_switch_path(path))
    invalid = (
        *supplied,
        *model_invalid,
        *(normalise_field_path(p) for p in switches),
        *_unreadable_intervals(view),
    )
    source = inspection.src_view
    return [
        (rid, fn, _scope(metadata(rid), view, source, invalid)) for rid, fn in items
    ]


def _reports_itself(meta, path, view):
    """Return whether the check of *meta* reports the refused value at *path*."""
    if (
        meta.reports_itself is None
        or not isinstance(path, tuple)
        or len(path) < 2
        or path[0] != "sites"
    ):
        return False
    site = next((site for site in view.sites if str(site.index) == path[1]), None)
    return site is not None and meta.reports_itself(site, path[2:])


class _ShadowedField(tuple):
    """Location of a field left out of the file because its key is misspelt.

    ``written`` is where the misspelt key stands, for display.
    """

    written: str


def _scope(meta, view, source, invalid):
    """Return blocked instances, the invalid fields and whether any can run."""
    if not invalid:
        return _Scope()
    shadowed = [path for path in invalid if isinstance(path, _ShadowedField)]
    plain = [
        path
        for path in invalid
        if not isinstance(path, _ShadowedField)
        and not _reports_itself(meta, path, view)
    ]
    blocked = []
    paths = {}
    runnable = False
    graph = compile_activation_graph()

    def wrong(*reads):
        return (
            *blocking_field_paths(reads, plain),
            *(f.written for f in shadowed if blocking_field_paths(reads, (f,))),
        )

    for key, reads in parts_of(meta, view):
        if isinstance(reads, Need):
            path, apart_from = reads.path, reads.apart_from
            held = graph.left_open_by(source, path, wrong, apart_from=apart_from)
            if not held and graph.is_required(source, path, apart_from=apart_from):
                held = wrong(*reads.looks_at)
        else:
            held = wrong(*reads)
        if held:
            blocked.append(key)
            for path in held:
                paths.setdefault(normalise_field_path(path), path)
        else:
            runnable = True
    # A false surface guard is inconclusive if the fraction itself is
    # unreadable. A definitive scheme decision always takes precedence.
    activity_unknown = getattr(meta.waits_for, "need_the_fraction", False) and bool(
        blocking_field_paths(
            (f"sites.{i}.properties.land_cover.{name}.sfr" for i, name in blocked),
            (*plain, *shadowed),
        )
    )
    return _Scope(tuple(blocked), tuple(paths.values()), runnable, activity_unknown)


def _is_type_tag(segment: Any) -> bool:
    return isinstance(segment, str) and (
        "[" in segment or "-" in segment or segment in _TYPE_TAGS
    )


def _location_segments(
    loc: Sequence[Any], raw: Any = None, error: Mapping[str, Any] | None = None
) -> tuple[str, ...]:
    """Drop validator and union tags without splitting literal mapping keys."""
    segments: list[str] = []
    error = error or {}
    for index, segment in enumerate(loc):
        literal = isinstance(raw, Mapping) and segment in raw
        extra = index == len(loc) - 1 and error.get("type") == "extra_forbidden"
        if not literal and not extra and _is_type_tag(segment):
            continue
        if isinstance(segment, int) and segments:
            segments.append(str(segment))
            raw = (
                raw[segment]
                if isinstance(raw, (list, tuple)) and 0 <= segment < len(raw)
                else None
            )
        else:
            segments.append(str(segment))
            raw = raw[segment] if literal else None
    if (
        error.get("type") == "value_error"
        and isinstance(raw, Mapping)
        and isinstance(error.get("input", raw), Mapping)
        and not is_ref_wrapper(raw)
    ):
        if (
            segments[-1:] == ["properties"]
            and "timezone" in error.get("msg", "").lower()
        ):
            segments.append("timezone")
        else:
            # A validator on a well-shaped model does not identify a bad child.
            return ()
    if (
        len(segments) > 1
        and segments[-1] == "value"
        and error.get("type") != "extra_forbidden"
    ):
        segments.pop()
    return tuple(segments)


def _validation_errors(exc: BaseException) -> list[dict[str, Any]]:
    """Return the Pydantic errors behind *exc*, following the exception chain.

    The loader re-raises a Pydantic ``ValidationError`` as a ``ValueError``
    with a formatted message; the structured errors stay on the original.
    """
    seen: set[int] = set()
    current: BaseException | None = exc
    while current is not None and id(current) not in seen:
        seen.add(id(current))
        errors = getattr(current, "errors", None)
        if callable(errors):
            try:
                return list(errors())
            except Exception:
                return []
        current = current.__cause__ or current.__context__
    return []


def _model_at(root, loc):
    """Return the model class that describes the block at *loc*, or ``None``."""
    model = root
    for part in loc:
        if isinstance(part, int) or part.isdecimal():
            model = next(iter(get_args(model)), None)
        elif (
            isinstance(model, type)
            and issubclass(model, BaseModel)
            and part in model.model_fields
        ):
            model = model.model_fields[part].annotation
        else:
            return None
        if type(None) in get_args(model):
            model = next(t for t in get_args(model) if t is not type(None))
    if isinstance(model, type) and issubclass(model, BaseModel):
        return model
    return None


def _shadowed_fields(root, path, data):
    """Yield the fields that the unknown key at *path* looks like a misspelling of.

    The value under a misspelt key never reaches a rule, which would judge the
    schema default instead and report a value the user did not write. Only a
    field with a default is returned: one without is simply missing, and its
    rules say so. A key from an older schema is a rename, not a misspelling.
    """
    from ..core.config import (  # ruff: ignore[import-outside-top-level]
        _legacy_yaml_key_suggestion,
    )

    *parent, key = path
    model = _model_at(root, parent)
    tokens = [int(part) if part.isdecimal() else part for part in parent]
    block = read_raw_tokens(data, tokens)
    if model is None or not isinstance(block, Mapping):
        return
    for name, field in model.model_fields.items():
        if (
            _typo_distance(key, name) is None
            or any(spelling in block for spelling in spellings_of(None, name))
            or field.is_required()
            or field.get_default(call_default_factory=True) is None
            or _legacy_yaml_key_suggestion(key) is not None
        ):
            continue
        shadowed = _ShadowedField((*parent, name))
        shadowed.written = field_label(path)
        yield shadowed


def _child_errors(root, loc, data):
    """Check children independently when a mapping validator stops descent."""
    model = _model_at(root, loc)
    if model is None:
        return
    # Keep the owner's field validators, configuration and sibling data. Only
    # bypass the model validators which stopped descent in the first place.
    node = model.__pydantic_core_schema__
    definitions = []
    config = None
    while node["type"] != "model-fields":
        if node["type"] == "definitions":
            definitions.extend(node["definitions"])
        if node["type"] == "model":
            config = node.get("config")
        node = node["schema"]
    fields = {k: v for k, v in node["fields"].items() if k in data}
    schema = {**node, "fields": fields}
    if definitions:
        schema = core_schema.definitions_schema(schema, definitions)
    try:
        SchemaValidator(schema, config).validate_python(
            deepcopy({k: data[k] for k in fields}), extra="forbid"
        )
    except ValidationError as exc:
        for error in exc.errors():
            yield {**error, "loc": (*loc, *error["loc"])}
    except OverflowError:
        return


def _recovery_errors(model, data, errors):
    """Recover dependencies missed by loader, subtree or parent refusals."""
    # The loader checks model and sites before constructing the root. A
    # plain loader refusal can precede both, leaving no locations at all.
    pending = deque(errors)
    root = {k: v for k, v in data.items() if not errors or k not in {"model", "sites"}}
    # Recovery bypasses loader preparation. Discard the same obsolete facet
    # keys as the layer model before replaying the supplied site fields.
    root, _ = strip_vertical_layer_cross_facet_keys_in_raw_config(root)
    pending.extend(_child_errors(model, (), root))
    while pending:
        error = pending.popleft()
        yield error
        value = error.get("input")
        loc = error.get("loc", ())
        if (
            loc
            and error["type"] == "value_error"
            and isinstance(value, Mapping)
            and not is_ref_wrapper(value)
        ):
            pending.extend(_child_errors(model, loc, value))


def _build_model(
    cfg_data: Mapping[str, Any],
) -> tuple[Any | None, tuple[tuple[str, ...], ...]]:
    """Build the model, retaining structural locations until after matching."""
    from ..core.config import SUEWSConfig  # ruff: ignore[import-outside-top-level]

    try:
        return SUEWSConfig._from_dict_impl(dict(cfg_data), _entry_prepared=True), ()
    except Exception as exc:
        errors = _validation_errors(exc)
        # The loader wraps spelling-fold TypeErrors as schema drift. Replaying
        # that same fold cannot recover the model. Still check the sites and
        # root settings independently of the unreadable physics block.
        paths = {}
        raw_model = cfg_data.get("model")
        if (
            not errors
            and isinstance(exc.__context__, TypeError)
            and isinstance(raw_model, Mapping)
            and "physics" in raw_model
        ):
            other = {k: v for k, v in raw_model.items() if k != "physics"}
            cfg_data = {**cfg_data, "model": other}
            paths["model", "physics"] = None
    with SUEWSConfig._scheme_validation_context(
        **SUEWSConfig._resolve_scheme_context_kwargs(cfg_data)
    ):
        for error in _recovery_errors(SUEWSConfig, cfg_data, errors):
            path = _location_segments(error.get("loc", ()), cfg_data, error)
            if path:
                paths[path] = None
            if path and error.get("type") == "extra_forbidden":
                paths |= dict.fromkeys(_shadowed_fields(SUEWSConfig, path, cfg_data))
    return None, tuple(paths)


def _as_issue(result: ValidationResult) -> Issue:
    return dataclasses.replace(result.to_issue(), phase="C")


def evaluate_engine_contract_alongside_errors(
    cfg_data: Any,
    *,
    reported_messages: Iterable[str] = (),
    reported_keys: Iterable[tuple[str, str]] = (),
    invalid_paths: Iterable[str] = (),
    reported_rule_ids: Iterable[str] = (),
    profile: str = "public",
    raw_issues_out: list[Issue] | None = None,
) -> tuple[list[Issue], list[RuleEvaluationRecord]]:
    """Run the engine-contract rules on a document that has other errors.

    Parameters
    ----------
    cfg_data : Mapping
        The configuration document as validated.
    reported_messages : iterable of str
        Deprecated unused parameter kept for signature compatibility;
        deduplication uses *reported_keys* (``(normalised_path, code)``).
    reported_keys : iterable of (str, str)
        ``(normalised_path, code)`` keys of findings already reported;
        matching findings are not repeated.
    invalid_paths : iterable of str
        Fields already found invalid, in addition to those the model check
        finds here.
    reported_rule_ids : iterable of str
        Rules whose findings are already in the report; their findings are
        not repeated.
    profile : str
        Validation profile.

    Returns
    -------
    tuple of (list of Issue, list of RuleEvaluationRecord)
        Issues to report and one evaluation record per engine-contract rule.
    """
    from .readiness import (  # ruff: ignore[import-outside-top-level]
        _check_config_engine_contract,
    )

    _ = reported_messages
    if not isinstance(cfg_data, Mapping):
        return [], []
    config_obj, model_invalid = _build_model(cfg_data)
    held = tuple(dict.fromkeys([*model_invalid, *invalid_paths]))
    external_keys: set[tuple[str, str]] = {k for k in reported_keys if k is not None}
    model_rule_keys: set[tuple[str, tuple[str, str]]] = set()
    reported_rule_ids = set(reported_rule_ids)

    registry = RulesRegistry(
        context=ValidationContext(yaml_data=dict(cfg_data), profile=profile),
        levels=ENGINE_CONTRACT_LEVELS,
    )
    rule_ids = set(registry.selected_rule_ids())
    results, records = registry.run_validation_with_records(
        profile=profile, invalid_paths=held
    )

    issues: list[Issue] = []
    if config_obj is not None:
        # When the model builds, ``validate_for_engine`` is the reference: its
        # findings are kept when not already reported under the same
        # ``(path, code)`` key, and the rules below add only what its
        # stop-at-first pass did not reach.
        for issue in _check_config_engine_contract(config_obj, None):
            if raw_issues_out is not None:
                raw_issues_out.append(issue)
            key = finding_identity_key(issue)
            if key is not None and key in external_keys:
                continue
            issues.append(issue)
            if key is not None and issue.rule_id:
                model_rule_keys.add((issue.rule_id, key))
    for result in results:
        if (
            result.rule_id not in rule_ids
            or is_invalid_field_finding(result)
            or (result.severity or result.status or "").upper() == "PASS"
        ):
            # Structure errors and refused switches are the main pass's to report.
            continue
        issue = _as_issue(result)
        if raw_issues_out is not None:
            raw_issues_out.append(issue)
        key = finding_identity_key(issue)
        if result.rule_id in reported_rule_ids or (
            key is not None
            and (key in external_keys or (result.rule_id, key) in model_rule_keys)
        ):
            continue
        issues.append(issue)

    # Records describe the findings retained under that rule's own ID.
    return issues, _reconciled_records(records, issues, rule_ids)


def _reconciled_records(records, issues, rule_ids):
    reconciled = []
    for rec in records:
        if rec.rule_id not in rule_ids:
            continue
        kept = [issue for issue in issues if issue.rule_id == rec.rule_id]
        if len(kept) != rec.issue_count:
            blocking = any(issue.severity == "ERROR" for issue in kept)
            reconciled.append(
                dataclasses.replace(
                    rec,
                    issue_count=len(kept),
                    blocks=blocking,
                    verdict=rec.verdict if blocking else ("notice" if kept else None),
                )
            )
        else:
            reconciled.append(rec)
    return reconciled


def engine_contract_rule_ids() -> tuple[str, ...]:
    """Return the ids of the registered engine-contract (``run_ready``) rules."""
    return RulesRegistry(levels=ENGINE_CONTRACT_LEVELS).selected_rule_ids()


def not_evaluated_records() -> list[RuleEvaluationRecord]:
    """Return a ``not_applicable`` (``disabled``) record for each engine-contract rule not run.

    The engine-contract rules run only beside other errors; on a clean
    configuration ``validate_for_engine()`` judges the same contract.
    """
    return [
        RuleEvaluationRecord(
            rule_id=rule_id, status="not_applicable", reason="disabled"
        )
        for rule_id in engine_contract_rule_ids()
    ]
