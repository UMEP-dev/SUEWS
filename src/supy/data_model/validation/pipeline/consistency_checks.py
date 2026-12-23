"""Phase C validation and report generation for configuration consistency."""

from __future__ import annotations

from collections.abc import Collection, Mapping, Sequence
from dataclasses import dataclass, field
import logging
import numbers
import re
from typing import Any

from pydantic import BaseModel, ValidationError
import yaml

from ...core._yaml_io import (
    check_graph,
    check_renderable_int_values,
    detached_copy,
    is_graph_refusal,
    load_user_yaml,
)
from ...core.field_names import folded_leaves
from ...core.model import REQUIRED_PHYSICS_OPTIONS, REQUIRED_STEBBS_SWITCHES
from ...core.physics_families import read_physics_key, read_renamed_key
from ...core.type import (
    is_non_finite_value,
    is_ohm_inc_qf_read,
)
from ..applicability import canonical_switch_path
from ..catalogue.rules_core import (
    RuleEvaluationRecord,
    compute_rule_verdict,
)
from ..core.yaml_helpers import read_section, stebbs_requires_switches
from ..problem_codes import ABSENT_FIELD_CODES, FIELD_MISSING, INTERNAL_ERROR
from ..read_conditions import absent_field_code
from ..rules.hard_invariants import (
    CRITICAL_PHYSICS_MISSING,
    check_land_cover_fraction_sum,
    critical_physics_null_message,
    find_critical_physics_nulls,
)
from ..rules.site_kernels import switch_value_code
from ..rules.typed_view import classify_entry, read_selector, selector_tree_valid
from .document import (
    format_pydantic_loc,
    site_gridid_map,
    unwrap_entry,
)
from .report_schema import (
    SEVERITY_ERROR,
    SEVERITY_INFO,
    SEVERITY_WARNING,
    Issue,
    _resolve_parent_mapping,
    _split_typo_path,
)

logger_supy = logging.getLogger("SuPy.data_model.validation")

# Use unified report title for all validation phases
REPORT_TITLE = "SUEWS Validation Report"

_INTERNAL_DEFAULT_SKIP = frozenset({
    "ref",
    "description",
    "version",
    "metadata",
    "comments",
})

_CRITICAL_PHYSICS_PARAMS = REQUIRED_PHYSICS_OPTIONS + REQUIRED_STEBBS_SWITCHES
_STEBBS_LEAF_NAMES = frozenset(
    folded_leaves("ModelPhysics", "stebbs", own_only=True).values()
)


@dataclass
class PhaseCResult:
    """Result of a single-pass Phase C Pydantic validation."""

    config: Any = None
    issues: list[Issue] = field(default_factory=list)
    raw_data: dict[str, Any] | None = None
    had_signature: bool = True
    exception: Exception | None = None
    rule_evaluations: list[RuleEvaluationRecord] = field(default_factory=list)

    @property
    def has_errors(self) -> bool:
        """Whether Phase C produced any blocking ERROR issue."""
        return any(issue.severity == SEVERITY_ERROR for issue in self.issues)


_PHYSICS_KEY_MISSING = object()


def critical_physics_findings(
    raw_data: Mapping[str, Any],
) -> list[tuple[str, str, str]]:
    """Read required switches once for the catalogue and Phase C adapters."""
    physics_dict = read_section(raw_data, "model", "physics").or_default()
    if physics_dict is None:
        return []

    from ..normalise import normalise_config  # ruff: ignore[import-outside-top-level]

    normalised_cfg = normalise_config({"model": {"physics": physics_dict}}).data
    physics = normalised_cfg.get("model", {}).get("physics", {})
    if not isinstance(physics, dict):
        physics = {}
    # normalise_config has already folded the current readable physics forms
    # (as the loader does); older flat STEBBS switches are not folded here,
    # because the loader refuses them in a current file (gh#2671).
    stebbs_block = physics.get("stebbs")
    if not isinstance(stebbs_block, dict):
        stebbs_block = {}

    sh_code = read_selector(physics_dict, "storage_heat", 1)
    ohm_active = sh_code is not None and is_ohm_inc_qf_read(sh_code)
    stebbs_active = stebbs_requires_switches(physics_dict)

    entries: dict[str, Any] = {}
    malformed = set()
    for param in _CRITICAL_PHYSICS_PARAMS:
        container = stebbs_block if param in _STEBBS_LEAF_NAMES else physics
        entry = read_renamed_key(container, param, default=_PHYSICS_KEY_MISSING)
        if entry is _PHYSICS_KEY_MISSING:
            continue
        # The normaliser only folds current names. An older spelling can
        # still carry a readable family, but must not hide invalid metadata.
        if param not in container and selector_tree_valid(entry):
            entry = read_physics_key(container, param, default=entry)
        field = classify_entry(entry)
        if field.state == "malformed":
            malformed.add(param)
        entries[param] = (
            None if isinstance(field.value, str) and not field.value else field.value
        )

    findings = []
    for param, kind in find_critical_physics_nulls(
        entries,
        physics_params=REQUIRED_PHYSICS_OPTIONS,
        stebbs_params=REQUIRED_STEBBS_SWITCHES,
        ohm_active=ohm_active,
        stebbs_active=stebbs_active,
        missing=_PHYSICS_KEY_MISSING,
    ):
        field_path = (
            f"model.physics.stebbs.{param}"
            if param in _STEBBS_LEAF_NAMES
            else f"model.physics.{param}"
        )
        findings.append((
            field_path,
            param,
            "malformed" if param in malformed else kind,
        ))
    return findings


_PYDANTIC_RANGE_TYPES = frozenset({
    "greater_than",
    "greater_than_equal",
    "less_than",
    "less_than_equal",
})


_NO_INPUT = object()

#: Error types pydantic raises for a value outside a selector's options.
_SELECTOR_ERROR_TYPES = frozenset({"enum", "literal_error"})


def selector_error_paths(errors: Sequence[tuple[Any, str]]) -> set[str]:
    """Return the paths of option selectors refused by an enum or literal error.

    *errors* pairs each pydantic error type with its formatted path. A
    selector written bare is refused by every branch of its union type (the
    options, and the ``{value: ...}`` wrapper); every error at such a path
    reports the same written value, so it gets the code the selector's own
    error gets (gh#2870).
    """
    return {
        _selector_key(path)
        for kind, path in errors
        if str(kind) in _SELECTOR_ERROR_TYPES and path
    }


def _selector_key(path: str | None) -> str:
    """Name the selector *path* belongs to, dropping a trailing ``value`` key."""
    path = str(path or "")
    return path[: -len(".value")] if path.endswith(".value") else path


def _is_nlayer_above_limit(yaml_path: str | None, value: Any) -> bool:
    """Return True when *yaml_path* is ``vertical_layers.nlayer`` and *value* > 15."""
    base = _selector_key(yaml_path)
    if base != "vertical_layers.nlayer" and not base.endswith(
        ".vertical_layers.nlayer"
    ):
        return False
    if isinstance(value, bool) or value is _NO_INPUT or value is None:
        return False
    if isinstance(value, numbers.Real):
        return bool(value > 15)
    if isinstance(value, str):
        try:
            return float(value) > 15
        except ValueError:
            return False
    return False


def pydantic_problem_code(
    err_type: Any, yaml_path: str | None, value: Any = _NO_INPUT
) -> str:
    """Name the problem a raw pydantic error *err_type* reports at *yaml_path*.

    An unknown key is ``field.unknown`` whatever it holds. Otherwise the
    input *value* decides first (gh#2870): a null is named by the field's
    read condition (:func:`~..read_conditions.absent_field_code`), as a
    missing field is, and a non-finite float is ``value.not_finite``, whatever
    the error type. Otherwise the error type decides; an enum or literal
    error is named by :func:`~..rules.site_kernels.switch_value_code` (a
    value that selects nothing, or one that cannot name an option at all).
    """
    kind = str(err_type)
    if (
        isinstance(value, Mapping)
        and "value" in value
        and set(value) <= {"value", "ref"}
    ):
        value = value["value"]
    if kind == "missing":
        return absent_field_code(yaml_path or "", unresolved=FIELD_MISSING)
    if kind == "extra_forbidden":
        # The key itself is the problem, whatever value it holds.
        return "field.unknown"
    if value is None:
        return absent_field_code(yaml_path or "")
    if is_non_finite_value(value):
        # As the catalogue classifier names it: NaN, an infinity, or an
        # integer too large for a float.
        return "value.not_finite"
    if kind == "finite_number":
        return "value.not_finite"
    if kind in _PYDANTIC_RANGE_TYPES:
        if kind == "less_than_equal" and _is_nlayer_above_limit(yaml_path, value):
            return "vertical_layers.too_many"
        return "value.out_of_range"
    if kind in _SELECTOR_ERROR_TYPES:
        return switch_value_code(value, yaml_path or "")
    if kind.endswith(("_type", "_parsing")) or kind == "int_from_float":
        return "value.wrong_type"
    return "value.invalid"


def validation_error_code(
    exc: BaseException, path: str, *, value: Any = _NO_INPUT, nested: bool = False
) -> str:
    """Name the problem of a model check that refused one written value (gh#2870).

    A ``ValidationError`` is named as the model check names its errors
    (:func:`pydantic_problem_code`), from its first error, or from a selector's
    enum or literal error when there is one, so a value refused by several
    branches of its type gets one code. *path* names the field, or with
    *nested* the block whose field the first error's location names; *value*
    overrides the error's own input. A ``WrongTypeError`` keeps its code, and
    so does the ``InvalidFieldValue`` a field check raised; any other refusal
    is ``value.invalid``.
    """
    from ...core.field_errors import (  # ruff: ignore[import-outside-top-level]
        InvalidFieldValue,
        WrongTypeError,
    )

    if isinstance(exc, WrongTypeError):
        return exc.code
    errors = exc.errors() if isinstance(exc, ValidationError) else []
    if not errors:
        return "value.invalid"
    selector = next(
        (err for err in errors if err["type"] in _SELECTOR_ERROR_TYPES), None
    )
    first = selector or errors[0]
    cause = (first.get("ctx") or {}).get("error")
    if isinstance(cause, InvalidFieldValue):
        return cause.code
    if nested and first.get("loc"):
        path = f"{path}.{first['loc'][0]}"
    return pydantic_problem_code(
        first["type"],
        path,
        first.get("input", _NO_INPUT) if value is _NO_INPUT else value,
    )


def pydantic_envelope_error(err_type: Any) -> str:
    """Return the CLI envelope's ``ErrorCode`` name for model-check error *err_type*.

    A missing field is ``MISSING_REQUIRED_FIELD``, a type error (``*_type``)
    ``TYPE_ERROR`` and any other refusal ``INVALID_VALUE``, as the dry run's
    own model check reported them before gh#2680.
    """
    slug = str(err_type).upper().replace(".", "_")
    if slug == "MISSING":
        return "MISSING_REQUIRED_FIELD"
    if slug.endswith("_TYPE"):
        return "TYPE_ERROR"
    return "INVALID_VALUE"


def collect_critical_physics_issues(
    raw_data: Mapping[str, Any],
    *,
    check_missing: bool = True,
) -> list[Issue]:
    """Detect missing or null critical physics parameters in raw config data.

    Folds the current readable physics forms onto a copy, as the loader does,
    so omitted or explicitly null choices are reported identically across the
    Python and CLI entry points and CLI ``--dry-run``. Older spellings and
    flat STEBBS switches are not folded: the loader refuses them in a current
    file and validate gives the same verdict (gh#2671).
    """
    issues: list[Issue] = []
    for field_path, param, kind in critical_physics_findings(raw_data):
        if kind == CRITICAL_PHYSICS_MISSING:
            if not check_missing:
                continue
            issues.append(
                Issue(
                    phase="C",
                    severity=SEVERITY_ERROR,
                    code=absent_field_code(field_path),
                    _envelope_error="MISSING_REQUIRED_FIELD",
                    message=(
                        f"{field_path}: required physics parameter is missing "
                        "from the input YAML; runtime requires an explicit "
                        "choice rather than the Pydantic default"
                    ),
                    yaml_path=field_path,
                    category="CONFIG_CONSISTENCY",
                    suggested_value=(
                        "Set explicitly to an appropriate non-null value - see "
                        "documentation at https://docs.suews.io/stable"
                    ),
                    verdict="needs_input",
                    rule_id="critical_physics_nulls",
                )
            )
            continue
        issues.append(
            Issue(
                phase="C",
                severity=SEVERITY_ERROR,
                code=(
                    "value.wrong_type"
                    if kind == "malformed"
                    else absent_field_code(field_path)
                ),
                message=(
                    f"{field_path}: required physics parameter is malformed"
                    if kind == "malformed"
                    else critical_physics_null_message(param)
                ),
                yaml_path=field_path,
                category="CONFIG_CONSISTENCY",
                suggested_value=(
                    "Set to appropriate non-null value - see documentation at "
                    "https://docs.suews.io/stable"
                ),
                verdict="needs_input",
                rule_id="critical_physics_nulls",
            )
        )
    return issues


def _unwrap_model_scalar(value: Any) -> Any:
    """Return a display-friendly scalar from a RefValue, Enum, or primitive."""
    if hasattr(value, "value") and not isinstance(value, (dict, list, str, bytes)):
        inner = value.value
        if hasattr(inner, "value") and not isinstance(inner, (dict, list, str, bytes)):
            return inner.value
        return inner
    return value


def _collect_model_defaults(
    config: BaseModel,
    raw_data: Mapping[str, Any],
    *,
    had_signature: bool,
    gridid_map: Mapping[int, Any],
) -> list[Issue]:
    """Emit structured ``INFO`` issues for Pydantic-applied defaults via ``model_fields_set``.

    Walks only user-authored containers (never expanding omitted optional
    sub-models) and skips internal/private fields so compact configs are not
    flooded with inactive defaults while omitted user-level defaults such as
    ``schema_version`` are reported accurately without loading
    ``sample_config.yml``.
    """
    issues: list[Issue] = []

    if not had_signature and getattr(config, "schema_version", None) is not None:
        default_val = config.schema_version
        issues.append(
            Issue(
                phase="C",
                severity=SEVERITY_INFO,
                code="field.omitted",
                message=(
                    "schema_version found missing in user YAML at level schema_version. "
                    f"The validation system will interpret that as default value: "
                    f"{default_val} - check doc for info on this parameter: "
                    "https://docs.suews.io/stable"
                ),
                yaml_path="schema_version",
                category="DEFAULTS",
                suggested_value=default_val,
                rule_id="default_applied",
            )
        )

    def _walk(
        model_obj: BaseModel,
        raw_map: Mapping[str, Any],
        prefix: str,
        *,
        site_index: int | None = None,
    ) -> None:
        fields_set = getattr(model_obj, "model_fields_set", set())
        for field_name in type(model_obj).model_fields:
            if field_name.startswith("_") or field_name in _INTERNAL_DEFAULT_SKIP:
                continue
            if field_name == "schema_version" and not prefix:
                continue

            val = getattr(model_obj, field_name, None)
            current_path = f"{prefix}.{field_name}" if prefix else field_name

            if field_name not in raw_map:
                if field_name in fields_set or val is None:
                    continue
                if isinstance(val, BaseModel) and not hasattr(val, "value"):
                    # Do not dump large omitted nested sub-models as scalar defaults.
                    continue
                if isinstance(val, (list, dict)):
                    continue
                display_val = _unwrap_model_scalar(val)
                if display_val is None:
                    continue
                issues.append(
                    Issue(
                        phase="C",
                        severity=SEVERITY_INFO,
                        code="field.omitted",
                        message=(
                            f"{field_name} found missing in user YAML at level "
                            f"{current_path}. The validation system will interpret "
                            f"that as default value: {display_val} - check doc for "
                            "info on this parameter: https://docs.suews.io/stable"
                        ),
                        yaml_path=current_path,
                        site_index=site_index,
                        category="DEFAULTS",
                        suggested_value=display_val,
                        rule_id="default_applied",
                    )
                )
                continue

            raw_child = raw_map[field_name]
            if isinstance(val, BaseModel) and not hasattr(val, "value"):
                if isinstance(raw_child, Mapping):
                    _walk(val, raw_child, current_path, site_index=site_index)
            elif isinstance(val, list) and isinstance(raw_child, list):
                for idx, (raw_item, model_item) in enumerate(zip(raw_child, val)):
                    if isinstance(model_item, BaseModel) and isinstance(
                        raw_item, Mapping
                    ):
                        if current_path == "sites":
                            item_path = f"sites[{idx}]"
                            child_site_index = idx
                        else:
                            item_path = f"{current_path}[{idx}]"
                            child_site_index = site_index
                        _walk(
                            model_item,
                            raw_item,
                            item_path,
                            site_index=child_site_index,
                        )
            elif val is not None:
                raw_inner = unwrap_entry(raw_child)
                if raw_inner is None:
                    display_val = _unwrap_model_scalar(val)
                    if display_val is not None and not isinstance(
                        display_val, (dict, list, BaseModel)
                    ):
                        issues.append(
                            Issue(
                                phase="C",
                                severity=SEVERITY_INFO,
                                code="field.omitted",
                                message=(
                                    f"{field_name} found null in user YAML at level "
                                    f"{current_path}. The validation system will "
                                    f"interpret that as default value: {display_val} "
                                    "- check doc for info on this parameter: "
                                    "https://docs.suews.io/stable"
                                ),
                                yaml_path=current_path,
                                site_index=site_index,
                                category="DEFAULTS",
                                suggested_value=display_val,
                                rule_id="default_applied",
                            )
                        )

    _walk(config, raw_data, "")
    return issues


def _collect_land_cover_sum_issues(
    config: Any,
    gridid_map: Mapping[int, Any],
) -> list[Issue]:
    """Validate per-site land-cover fraction sums using the shared three-band kernel.

    Raw ``SUEWSConfig`` loading intentionally admits off-sum ``sfr`` values so
    callers can inspect or normalise configurations before engine handoff.
    Phase C enforces the shared kernel here so C-only CLI/API validation and
    Phase C ``--dry-run`` reject ``|sum(sfr) - 1.0| > 1e-4`` consistently with
    Phase B and ``SUEWSConfig.validate_for_engine()``.
    """
    issues: list[Issue] = []
    sites = getattr(config, "sites", None) or ()
    for site_idx, site in enumerate(sites):
        props = getattr(site, "properties", None)
        land_cover = getattr(props, "land_cover", None) if props is not None else None
        if land_cover is None:
            continue
        fractions = config._extract_land_cover_fractions(land_cover)
        sum_check = check_land_cover_fraction_sum(fractions)
        if sum_check.band == "pass" or sum_check.violation is None:
            continue
        site_gridid = gridid_map.get(site_idx, getattr(site, "gridiv", None))
        # The path is relative to the site (``paved.sfr``, ``land_cover``);
        # ``Issue`` places it under ``sites[site_idx]`` as the catalogue route
        # does, so the two reports of one fault share a key (gh#2871).
        yaml_path = sum_check.violation.finding_path
        severity = SEVERITY_ERROR if sum_check.band == "error" else SEVERITY_WARNING
        issues.append(
            Issue(
                phase="C",
                severity=severity,
                code=sum_check.violation.code,
                message=sum_check.violation.message,
                yaml_path=yaml_path,
                category=sum_check.violation.category,
                site_index=site_idx,
                site_gridid=site_gridid,
                suggested_value=sum_check.violation.suggested_value,
                verdict="needs_input" if severity == SEVERITY_ERROR else "notice",
                rule_id="land_cover_sum_kernel",
            )
        )
    return issues


def _phase_c_skipped_records() -> list[RuleEvaluationRecord]:
    return [
        RuleEvaluationRecord(rule_id=rid, status="blocked", reason="parse_failed")
        for rid in ("pydantic_model", "critical_physics_nulls", "land_cover_sum_kernel")
    ]


_RAW_MISSING = object()


def _phase_c_input(raw_data, input_yaml_file, prepared):
    """Admit standalone inputs before indexing sites or copying model data."""
    if raw_data is _RAW_MISSING:
        with open(input_yaml_file, encoding="utf-8") as fh:
            return load_user_yaml(fh)
    if prepared:
        return raw_data
    from ...core._yaml_io import snapshot_model  # ruff: ignore[import-outside-top-level]
    from ...core.config import SUEWSConfig  # ruff: ignore[import-outside-top-level]

    if isinstance(raw_data, Mapping):
        result = detached_copy(raw_data)
    elif isinstance(raw_data, SUEWSConfig):
        result = snapshot_model(raw_data)
    else:
        check_graph(raw_data)
        result = raw_data
    check_renderable_int_values(result)
    return result


def _without_refused_fields(
    document: dict[str, Any], errors: Sequence[Mapping[str, Any]]
) -> tuple[dict[str, Any], tuple[str, ...]] | None:
    """Return a copy of *document* without the fields that pydantic refused.

    A field written under an outdated name moves to its current name unless
    both are present, so that its value is not taken for missing. A surface
    that loses its fraction gets the fraction 0, so that the default fraction
    does not stand in for the refused one. The second item names the blocks
    whose values the copy cannot speak for: such a surface, or a site that
    loses its whole land cover. Returns ``None`` when a refused field cannot
    be found.
    """
    from ...core.config import (  # ruff: ignore[import-outside-top-level]
        _legacy_yaml_key_suggestion,
    )

    copy = detached_copy(document)
    undecided: list[str] = []
    for err in errors:
        kind = err.get("type")
        path = format_pydantic_loc(err.get("loc", ()), document, error_type=kind)
        # A refused entry takes its whole list along.
        path = re.sub(r"(\[\d+\])+$", "", _selector_key(path))
        located = _split_typo_path(path)
        if located is None:
            return None
        parent_path, name, _ = located
        parent = _resolve_parent_mapping(copy, parent_path)
        if parent is None:
            # The block that held it was refused too and is already gone.
            continue
        value = parent.pop(name, None)
        if kind == "extra_forbidden":
            current_name = _legacy_yaml_key_suggestion(name)
            if current_name is not None:
                parent.setdefault(current_name, value)
        elif name in {"properties", "land_cover"}:
            undecided.append(path.partition(".")[0])
        elif parent_path[-1:] == ("land_cover",):
            parent[name] = {"sfr": 0.0}
            undecided.append(path)
        if parent_path[-2:-1] == ("land_cover",) and "sfr" not in parent:
            parent["sfr"] = 0.0
            undecided.append(path.rpartition(".")[0])
    return copy, tuple(undecided)


def _missing_values_behind(
    document: dict[str, Any],
    refusal: ValidationError,
    missing_paths: Collection[str],
    *,
    yaml_path: str | None,
    entry_prepared: bool,
) -> list[Issue]:
    """Return the missing-value errors that a refused field kept back.

    The model asks which values a site needs only once every field reads. One
    refused field, such as an unknown name in an unrelated block, therefore
    hides the errors for missing values, and only the structure check's
    warnings were left (gh#3158). The model is built once more from a copy
    without the refused fields. Leaving a field out can itself make another
    value look missing, so only the *missing_paths* that the structure check
    named in the document as written are kept.
    """
    from ...core.config import SUEWSConfig  # ruff: ignore[import-outside-top-level]
    from ...core.field_errors import (  # ruff: ignore[import-outside-top-level]
        StructuredRuleError,
    )
    from ..readiness import (  # ruff: ignore[import-outside-top-level]
        _check_config_engine_contract,
    )

    def rule_findings(err: Mapping[str, Any]) -> Sequence[Any]:
        cause = err.get("ctx", {}).get("error")
        return cause.findings if isinstance(cause, StructuredRuleError) else ()

    refused = [err for err in refusal.errors() if not rule_findings(err)]
    if not missing_paths or not refused:
        return []
    readable = _without_refused_fields(document, refused)
    if readable is None:
        return []
    copy, undecided = readable
    try:
        prepared, _ = SUEWSConfig._prepare_raw_input(
            copy, yaml_path=yaml_path, _entry_prepared=entry_prepared
        )
        # Loading asks for some of the values, the handoff to the engine for
        # the others.
        found = _check_config_engine_contract(
            SUEWSConfig._validate_raw_mapping(prepared), None
        )
    except ValidationError as exc:
        found = [
            Issue(
                phase="C",
                severity=SEVERITY_ERROR,
                code=finding.code,
                _envelope_error=pydantic_envelope_error(err["type"]),
                message=finding.message,
                yaml_path=finding.path,
                site_index=finding.site_index,
                category="CONFIG_CONSISTENCY",
                verdict="needs_input",
                rule_id=finding.rule_id,
            )
            for err in exc.errors()
            for finding in rule_findings(err)
        ]
    except (ValueError, TypeError, AttributeError):
        # The document is refused already; the copy only adds to that report.
        logger_supy.debug(
            "The copy without refused fields did not build", exc_info=True
        )
        found = []
    return [
        issue
        for issue in found
        if issue.code in ABSENT_FIELD_CODES
        and issue.yaml_path in missing_paths
        and not issue.yaml_path.startswith(tuple(f"{block}." for block in undecided))
    ]


def validate_phase_c(
    input_yaml_file: str | None = None,
    *,
    raw_data: Any = _RAW_MISSING,
    check_missing_critical_physics: bool = False,
    source_label: str | None = None,
    _entry_prepared: bool = False,
    _written_switch_paths: Mapping[str, str] | None = None,
    _missing_paths: Collection[str] = (),
) -> PhaseCResult:
    """Run a single-pass Phase C Pydantic validation and collect structured issues.

    Calls ``SUEWSConfig._prepare_raw_input`` and ``SUEWSConfig._validate_raw_mapping``
    once so site-completeness checks (``_yaml_raw``) and structured
    ``ValidationError.errors()`` are both preserved without running Pydantic twice
    or loading ``sample_config.yml``.

    *source_label* is the label the validator's entry converted the input
    from (gh#2671). The model check then sees it as the loader does after its
    own conversion, so a refusal names the label the user wrote.
    """
    issues: list[Issue] = []

    try:
        from supy.data_model import SUEWSConfig
        from supy.data_model.core.config import _legacy_yaml_key_suggestion
    except ImportError as exc:
        issues.append(
            Issue(
                phase="C",
                severity=SEVERITY_ERROR,
                code=INTERNAL_ERROR,
                message=f"Cannot import SUEWSConfig: {exc}",
                category="PIPELINE",
                verdict="incomplete",
                rule_id="pydantic_model",
            )
        )
        return PhaseCResult(
            issues=issues,
            exception=exc,
            rule_evaluations=[
                RuleEvaluationRecord(
                    rule_id="pydantic_model",
                    status="incomplete",
                    error=f"{type(exc).__name__}: {exc}",
                ),
                RuleEvaluationRecord(
                    rule_id="critical_physics_nulls",
                    status="blocked",
                    reason="upstream_failed",
                ),
                RuleEvaluationRecord(
                    rule_id="land_cover_sum_kernel",
                    status="blocked",
                    reason="upstream_failed",
                ),
            ],
        )

    try:
        loaded = _phase_c_input(raw_data, input_yaml_file, _entry_prepared)
    except (OSError, yaml.YAMLError, ValueError, TypeError) as exc:
        category = "PIPELINE"
        code = "document.invalid" if is_graph_refusal(exc) else "document.yaml_syntax"
        rule_id = "invalid_document" if is_graph_refusal(exc) else "yaml_parse_error"
        if isinstance(exc, TypeError):
            category = "CONFIG_CONSISTENCY"
            code = "config.invalid_state"
            rule_id = "invalid_model_state"
        issues.append(
            Issue(
                phase="C",
                severity=SEVERITY_ERROR,
                code=code,
                message=str(exc),
                category=category,
                verdict="needs_input",
                rule_id=rule_id,
            )
        )
        return PhaseCResult(
            issues=issues,
            exception=exc,
            rule_evaluations=_phase_c_skipped_records(),
        )

    if not isinstance(loaded, dict):
        issues.append(
            Issue(
                phase="C",
                severity=SEVERITY_ERROR,
                code="document.not_mapping",
                message="YAML root is not a mapping",
                category="PIPELINE",
                verdict="needs_input",
                rule_id="yaml_not_mapping",
            )
        )
        return PhaseCResult(
            issues=issues,
            exception=ValueError("YAML root is not a mapping"),
            rule_evaluations=_phase_c_skipped_records(),
        )

    gridid_map = site_gridid_map(loaded)
    supy_logger = logging.getLogger("SuPy")
    original_level = supy_logger.level
    supy_logger.setLevel(logging.CRITICAL)

    prepared: dict[str, Any] | None = None
    had_signature = "schema_version" in loaded
    model_input = loaded
    if source_label is not None and "_source_schema_version" not in loaded:
        # As the loader records it after converting (core/config.py); the
        # input is copied, so the published document stays without the key.
        model_input = {**loaded, "_source_schema_version": source_label}
    try:
        prepared, had_signature = SUEWSConfig._prepare_raw_input(
            model_input, yaml_path=input_yaml_file, _entry_prepared=_entry_prepared
        )
        config = SUEWSConfig._validate_raw_mapping(prepared)
    except ValidationError as exc:
        from ...core.field_errors import InvalidFieldValue, StructuredRuleError

        has_extra_forbidden = False
        pydantic_err_count = 0
        located = []
        for err in exc.errors():
            gridid_path = format_pydantic_loc(
                err.get("loc", ()),
                prepared if prepared is not None else model_input,
                error_type=err.get("type"),
            )
            if _written_switch_paths:
                gridid_path = _written_switch_paths.get(gridid_path, gridid_path)
            located.append((err, gridid_path))
        selector_paths = selector_error_paths(
            [(err.get("type", "value_error"), path) for err, path in located]
        )
        for err, formatted_path in located:
            gridid_path = formatted_path
            loc_tuple = err.get("loc", ())
            err_type = err.get("type", "value_error")
            envelope_error = pydantic_envelope_error(err_type)
            message = err.get("msg", str(err))
            cause = err.get("ctx", {}).get("error") if isinstance(err.get("ctx"), dict) else None

            inferred_site_index = (
                loc_tuple[1]
                if len(loc_tuple) >= 2
                and loc_tuple[0] == "sites"
                and isinstance(loc_tuple[1], int)
                else None
            )

            if isinstance(cause, StructuredRuleError):
                for finding in cause.findings:
                    finding_path = finding.path or gridid_path
                    if finding_path and _written_switch_paths:
                        finding_path = _written_switch_paths.get(
                            finding_path, finding_path
                        )
                    site_idx = (
                        finding.site_index
                        if finding.site_index is not None
                        else inferred_site_index
                    )
                    site_gid = (
                        gridid_map.get(site_idx) if site_idx is not None else None
                    )
                    pydantic_err_count += 1
                    issues.append(
                        Issue(
                            phase="C",
                            severity=SEVERITY_ERROR,
                            code=finding.code,
                            _envelope_error=envelope_error,
                            message=finding.message,
                            yaml_path=finding_path,
                            site_gridid=site_gid,
                            site_index=site_idx,
                            category="CONFIG_CONSISTENCY",
                            verdict="needs_input",
                            rule_id=finding.rule_id,
                        )
                    )
                continue

            if isinstance(cause, InvalidFieldValue):
                finding_path = cause.path or gridid_path
                if finding_path and _written_switch_paths:
                    # The refusal names the option by its public key; the file
                    # may use the other spelling.
                    finding_path = _written_switch_paths.get(
                        canonical_switch_path(finding_path), finding_path
                    )
                invalid_code = cause.code
                raw_input = err.get("input", _NO_INPUT)
                if (
                    invalid_code == "scheme.unknown_name"
                    and raw_input is not _NO_INPUT
                    and switch_value_code(raw_input, finding_path or "")
                    == "value.not_finite"
                ):
                    invalid_code = "value.not_finite"
                pydantic_err_count += 1
                issues.append(
                    Issue(
                        phase="C",
                        severity=SEVERITY_ERROR,
                        code=invalid_code,
                        _envelope_error=envelope_error,
                        message=message,
                        yaml_path=finding_path,
                        category="CONFIG_CONSISTENCY",
                        verdict="needs_input",
                        rule_id=cause.rule_id,
                    )
                )
                continue

            if err_type == "extra_forbidden":
                has_extra_forbidden = True
                if loc_tuple:
                    suggestion = _legacy_yaml_key_suggestion(loc_tuple[-1])
                    if suggestion is not None:
                        message += f"; legacy field was renamed to '{suggestion}'"
            from ...core.field_errors import (  # ruff: ignore[import-outside-top-level]
                ProfileKeyError,
                ProfileSlotValueError,
                WrongTypeError,
            )

            inferred_rule_id = "pydantic_model"
            problem_code = pydantic_problem_code(
                "enum" if _selector_key(gridid_path) in selector_paths else err_type,
                gridid_path,
                err.get("input", _NO_INPUT),
            )
            if isinstance(cause, WrongTypeError):
                problem_code = cause.code
            elif isinstance(cause, (ProfileKeyError, ProfileSlotValueError)):
                inferred_rule_id = cause.rule_id or inferred_rule_id
                problem_code = (
                    cause.code
                    if isinstance(cause, ProfileKeyError)
                    else "profile.incomplete"
                )
                if isinstance(cause, ProfileSlotValueError) and cause.slot and gridid_path:
                    gridid_path = f"{gridid_path}.{cause.slot}"
            elif (
                len(loc_tuple) == 6
                and loc_tuple[0] == "sites"
                and isinstance(loc_tuple[1], int)
                and loc_tuple[2:4] == ("properties", "building_archetype")
                and str(loc_tuple[4]).startswith("profile_setpoint_")
                and loc_tuple[5] in {"working_day", "holiday"}
            ):
                inferred_rule_id = "stebbs_ten_minute_profiles_complete"
            pydantic_err_count += 1
            issues.append(
                Issue(
                    phase="C",
                    severity=SEVERITY_ERROR,
                    code=problem_code,
                    _envelope_error=envelope_error,
                    message=message,
                    yaml_path=gridid_path,
                    # The displayed grid ID can be missing, coerced or repeated.
                    site_index=inferred_site_index,
                    site_gridid=(
                        gridid_map.get(inferred_site_index)
                        if inferred_site_index is not None
                        else None
                    ),
                    category="CONFIG_CONSISTENCY",
                    verdict="needs_input",
                    rule_id=inferred_rule_id,
                )
            )
        reported = {(issue.yaml_path, issue.rule_id) for issue in issues}
        for issue in _missing_values_behind(
            model_input,
            exc,
            _missing_paths,
            yaml_path=input_yaml_file,
            entry_prepared=_entry_prepared,
        ):
            if (issue.yaml_path, issue.rule_id) not in reported:
                issue.site_gridid = gridid_map.get(issue.site_index)
                issues.append(issue)
                pydantic_err_count += 1
        if has_extra_forbidden and prepared is not None:
            drift_hint = SUEWSConfig._drift_hint(
                prepared, had_signature=had_signature, unknown_fields=True
            )
            if drift_hint:
                for issue in issues:
                    if issue.code == "field.unknown":
                        issue._drift_hint = drift_hint
                        if drift_hint not in issue.message:
                            issue.message = f"{issue.message}\n{drift_hint}"
        return PhaseCResult(
            config=None,
            issues=issues,
            raw_data=loaded,
            had_signature=had_signature,
            exception=exc,
            rule_evaluations=[
                RuleEvaluationRecord(
                    rule_id="pydantic_model",
                    status="completed",
                    verdict="needs_input",
                    blocks=True,
                    issue_count=pydantic_err_count,
                ),
                RuleEvaluationRecord(
                    rule_id="critical_physics_nulls",
                    status="blocked",
                    reason="upstream_failed",
                ),
                RuleEvaluationRecord(
                    rule_id="land_cover_sum_kernel",
                    status="blocked",
                    reason="upstream_failed",
                ),
            ],
        )
    except ValueError as exc:
        # Deliberate input-validation rejections raised during _prepare_raw_input()
        # (such as prohibited radiation-memory fields or soil-contract conflicts)
        # are completed user-input errors, not validator execution failures.
        issues.append(
            Issue(
                phase="C",
                severity=SEVERITY_ERROR,
                code="value.invalid",
                _envelope_error="INVALID_VALUE",
                message=str(exc),
                category="CONFIG_CONSISTENCY",
                verdict="needs_input",
                rule_id="pydantic_model",
            )
        )
        return PhaseCResult(
            config=None,
            issues=issues,
            raw_data=loaded,
            had_signature=had_signature,
            exception=exc,
            rule_evaluations=[
                RuleEvaluationRecord(
                    rule_id="pydantic_model",
                    status="completed",
                    verdict="needs_input",
                    blocks=True,
                    issue_count=1,
                ),
                RuleEvaluationRecord(
                    rule_id="critical_physics_nulls",
                    status="blocked",
                    reason="upstream_failed",
                ),
                RuleEvaluationRecord(
                    rule_id="land_cover_sum_kernel",
                    status="blocked",
                    reason="upstream_failed",
                ),
            ],
        )
    except (TypeError, AttributeError) as exc:
        drift_exc = (
            SUEWSConfig._build_drift_error(exc, prepared, had_signature=had_signature)
            if prepared is not None
            else exc
        )
        issues.append(
            Issue(
                phase="C",
                severity=SEVERITY_ERROR,
                code=INTERNAL_ERROR,
                message=str(drift_exc),
                category="PIPELINE",
                verdict="incomplete",
                rule_id="pydantic_model",
            )
        )
        return PhaseCResult(
            config=None,
            issues=issues,
            raw_data=loaded,
            had_signature=had_signature,
            exception=drift_exc,
            rule_evaluations=[
                RuleEvaluationRecord(
                    rule_id="pydantic_model",
                    status="incomplete",
                    error=f"{type(drift_exc).__name__}: {drift_exc}",
                ),
                RuleEvaluationRecord(
                    rule_id="critical_physics_nulls",
                    status="blocked",
                    reason="upstream_failed",
                ),
                RuleEvaluationRecord(
                    rule_id="land_cover_sum_kernel",
                    status="blocked",
                    reason="upstream_failed",
                ),
            ],
        )
    except Exception as exc:
        issues.append(
            Issue(
                phase="C",
                severity=SEVERITY_ERROR,
                code=INTERNAL_ERROR,
                message=str(exc),
                category="PIPELINE",
                verdict="incomplete",
                rule_id="pydantic_model",
            )
        )
        return PhaseCResult(
            config=None,
            issues=issues,
            raw_data=loaded,
            had_signature=had_signature,
            exception=exc,
            rule_evaluations=[
                RuleEvaluationRecord(
                    rule_id="pydantic_model",
                    status="incomplete",
                    error=f"{type(exc).__name__}: {exc}",
                ),
                RuleEvaluationRecord(
                    rule_id="critical_physics_nulls",
                    status="blocked",
                    reason="upstream_failed",
                ),
                RuleEvaluationRecord(
                    rule_id="land_cover_sum_kernel",
                    status="blocked",
                    reason="upstream_failed",
                ),
            ],
        )
    finally:
        supy_logger.setLevel(original_level)

    critical_physics_issues = collect_critical_physics_issues(
        loaded, check_missing=check_missing_critical_physics
    )
    issues.extend(critical_physics_issues)
    land_cover_sum_issues = _collect_land_cover_sum_issues(config, gridid_map)
    issues.extend(land_cover_sum_issues)

    lc_has_error = any(i.severity == SEVERITY_ERROR for i in land_cover_sum_issues)
    phase_c_evals = [
        RuleEvaluationRecord(
            rule_id="pydantic_model",
            status="completed",
            verdict=None,
            blocks=False,
            issue_count=0,
        ),
        RuleEvaluationRecord(
            rule_id="critical_physics_nulls",
            status="completed",
            verdict=compute_rule_verdict(
                status="completed",
                has_issue=bool(critical_physics_issues),
                fix="none",
                blocks=bool(critical_physics_issues),
            ),
            blocks=bool(critical_physics_issues),
            issue_count=len(critical_physics_issues),
        ),
        RuleEvaluationRecord(
            rule_id="land_cover_sum_kernel",
            status="completed",
            verdict=compute_rule_verdict(
                status="completed",
                has_issue=bool(land_cover_sum_issues),
                fix="none",
                blocks=lc_has_error,
            ),
            blocks=lc_has_error,
            issue_count=len(land_cover_sum_issues),
        ),
    ]

    if not any(issue.severity == SEVERITY_ERROR for issue in issues):
        if hasattr(config, "_validation_summary"):
            for msg in config._validation_summary.get("info_messages", []):
                issues.append(
                    Issue(
                        phase="C",
                        severity=SEVERITY_INFO,
                        code="validator.summary",
                        message=str(msg),
                        category="CONFIG_CONSISTENCY",
                        rule_id="validation_summary",
                    )
                )

        # Normalise a shallow copy for default comparison so legacy field
        # spellings authored by the user are not flagged as omitted defaults.
        from ..normalise import (  # ruff: ignore[import-outside-top-level]
            normalise_config,
        )

        normalised_for_defaults = normalise_config(loaded).data
        issues.extend(
            _collect_model_defaults(
                config,
                normalised_for_defaults,
                had_signature=had_signature,
                gridid_map=gridid_map,
            )
        )

    return PhaseCResult(
        config=config,
        issues=issues,
        raw_data=loaded,
        had_signature=had_signature,
        exception=None,
        rule_evaluations=phase_c_evals,
    )
