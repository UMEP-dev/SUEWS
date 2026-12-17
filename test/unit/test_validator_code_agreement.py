"""Pre-merge cross-route problem-code agreement ratchet (gh#2870).

Checks two distinct invariants over a corpus of edited configurations:

1. **Producer agreement (pre-merge):** captures detached copies of findings
   from each producer route (``phase_a``, ``phase_b``, ``phase_c``,
   ``runtime``, ``engine_contract``) *before* ``combine_vertical_checks`` /
   ``merge_phase_findings`` / ``reported_keys`` filtering can drop duplicates,
   and compares them alongside direct ``SUEWSConfig.from_dict`` model
   validation (extracting both ``StructuredRuleError`` findings and raw
   Pydantic error classifications). Every disagreement is compared against
   ``KNOWN_CROSS_ROUTE_DISAGREEMENTS``: a new disagreement fails CI, and a
   resolved disagreement fails CI until it is removed from the ratchet table.
2. **Public contract:** runs unmodified ``supy.validate_config(...)`` on every
   corpus case and verifies that surviving findings carry registered
   ``PROBLEM_CODES``, expected blocking findings/verdicts, and zero unexpected
   ``validator.rule_failed`` crashes.
"""

from __future__ import annotations

from collections.abc import Callable
import copy
from dataclasses import dataclass
from importlib.resources import files
from pathlib import Path
from typing import Any

from pydantic import ValidationError
import pytest
import yaml

from supy.data_model.core import SUEWSConfig
from supy.data_model.core.field_errors import (
    ProfileKeyError,
    ProfileSlotValueError,
    StructuredRuleError,
    WrongTypeError,
)
from supy.data_model.validation import engine_contract as ec_mod, validate_config
from supy.data_model.validation.engine import ValidationEngine
from supy.data_model.validation.pipeline.consistency_checks import (
    pydantic_problem_code,
    validation_error_code,
)
from supy.data_model.validation.pipeline.report_schema import (
    finding_identity_key,
    public_yaml_path,
)
from supy.data_model.validation.problem_codes import (
    PROBLEM_CODES,
    RULE_FAILED,
    RULE_SKIPPED,
)

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

Mutation = Callable[[dict[str, Any]], None]

DisagreementKey = tuple[
    str,
    tuple[tuple[str, Any], ...],
    str,
    str,
    tuple[tuple[str, frozenset[str]], ...],
]


@dataclass(frozen=True)
class AgreementCase:
    """One corpus fault inspected both pre-merge and on the public surface."""

    case_id: str
    fault_id: str
    canonical_path: str
    mutate: Mutation
    required_routes: frozenset[str]
    expected_public_codes: frozenset[str]
    model_fallback_paths: tuple[str | None, ...] = ()
    fallback_message_tokens: tuple[str, ...] = ()
    mode: str = "public"
    science_fixes: str = "suggest"
    continue_on_error: bool = True
    expected_verdict: str = "cannot_run"


def _sample() -> dict[str, Any]:
    sample = files("supy") / "sample_data" / "sample_config.yml"
    return yaml.safe_load(sample.read_text(encoding="utf-8"))


def _canonical_loc_path(loc: tuple[Any, ...]) -> str | None:
    parts: list[str] = []
    for item in loc:
        if isinstance(item, int):
            if parts:
                parts[-1] = f"{parts[-1]}[{item}]"
            else:
                parts.append(f"[{item}]")
            continue
        token = str(item)
        if (
            token == "value"
            or "[" in token
            or "(" in token
            or "-" in token
            or token in {"int", "float", "str", "bool", "dict", "list"}
        ):
            continue
        parts.append(token)
    if not parts:
        return None
    raw = ".".join(parts)
    return public_yaml_path(raw) or raw


def _record_structured_findings(
    records: list[tuple[str, str, str]], findings: Any
) -> None:
    for finding in findings:
        path = (
            public_yaml_path(finding.path, site_index=finding.site_index)
            or finding.path
            or ""
        )
        records.append((path, finding.code, str(finding.message)))


def _record_validation_error(
    records: list[tuple[str, str, str]], exc: ValidationError
) -> None:
    for err in exc.errors():
        cause = (err.get("ctx") or {}).get("error")
        if isinstance(cause, StructuredRuleError):
            _record_structured_findings(records, cause.findings)
            continue
        loc = tuple(err.get("loc") or ())
        path = _canonical_loc_path(loc) or ""
        if isinstance(cause, (WrongTypeError, ProfileKeyError)):
            code = cause.code
        elif isinstance(cause, ProfileSlotValueError):
            code = "profile.incomplete"
            if cause.slot and path:
                path = f"{path}.{cause.slot}"
        elif isinstance(cause, BaseException):
            code = validation_error_code(cause, path, value=err.get("input"))
        else:
            code = pydantic_problem_code(err.get("type"), path, err.get("input"))
        records.append((path, code, str(err.get("msg") or "")))


def _direct_model_findings(doc: dict[str, Any]) -> list[tuple[str, str, str]]:
    """Collect ``(path, code, message)`` tuples from ``SUEWSConfig.from_dict``."""
    records: list[tuple[str, str, str]] = []
    try:
        cfg = SUEWSConfig.from_dict(copy.deepcopy(doc))
    except ValueError as raised:
        exc: BaseException | None = raised
        seen_ids: set[int] = set()
        while exc is not None and id(exc) not in seen_ids:
            seen_ids.add(id(exc))
            if isinstance(exc, ValidationError):
                _record_validation_error(records, exc)
            elif isinstance(exc, StructuredRuleError):
                _record_structured_findings(records, exc.findings)
            exc = exc.__cause__ or exc.__context__
        return records

    try:
        cfg.validate_for_engine()
    except StructuredRuleError as exc:
        _record_structured_findings(records, exc.findings)
    except ValueError as exc:
        records.append(("", "value.invalid", str(exc)))
    return records


def _matches_fallback(
    message: str, tokens: tuple[str, ...]
) -> bool:
    """Return True only when *message* matches every fault discriminator token."""
    if not tokens:
        return False
    lower = message.lower()
    return all(tok.lower() in lower for tok in tokens)


# ---------------------------------------------------------------------------
# Mutations
# ---------------------------------------------------------------------------


def _null_lat(doc: dict[str, Any]) -> None:
    doc["sites"][0]["properties"]["lat"] = None


def _null_net_radiation(doc: dict[str, Any]) -> None:
    doc["model"]["physics"]["net_radiation"] = None


def _null_ohm_threshold(doc: dict[str, Any]) -> None:
    doc["sites"][0]["properties"]["land_cover"]["paved"][
        "ohm_threshold_summer_winter"
    ] = None


def _nan_lat(doc: dict[str, Any]) -> None:
    doc["sites"][0]["properties"]["lat"] = {"value": float("nan")}


def _string_z(doc: dict[str, Any]) -> None:
    doc["sites"][0]["properties"]["z"] = {"value": "tall"}


def _bool_paved_sfr(doc: dict[str, Any]) -> None:
    doc["sites"][0]["properties"]["land_cover"]["paved"]["sfr"] = {"value": True}


def _land_cover_sum_error(doc: dict[str, Any]) -> None:
    doc["sites"][0]["properties"]["land_cover"]["paved"]["sfr"] = {"value": 0.9}


def _multi_site_second_null_lat(doc: dict[str, Any]) -> None:
    second = copy.deepcopy(doc["sites"][0])
    second["name"] = "SecondSite"
    second["gridiv"] = 2
    second["properties"]["lat"] = None
    doc["sites"].append(second)


def _nlayer_above_15(doc: dict[str, Any]) -> None:
    doc["model"]["physics"]["storage_heat"] = 5
    doc["sites"][0]["properties"]["vertical_layers"]["nlayer"] = {"value": 16}


def _output_freq_not_multiple(doc: dict[str, Any]) -> None:
    doc["model"]["control"]["output"] = {"freq": 100}


def _waterdist_bad_sum(doc: dict[str, Any]) -> None:
    doc["sites"][0]["properties"]["land_cover"]["paved"]["waterdist"]["to_bldgs"] = {
        "value": 0.9
    }


def _snow_nonfinite_param(doc: dict[str, Any]) -> None:
    doc["model"]["physics"]["snow"] = "enabled"
    doc["sites"][0]["properties"]["snow"]["water_holding_capacity_min"] = {
        "value": float("nan")
    }


def _hourly_profile_null(doc: dict[str, Any]) -> None:
    doc["sites"][0]["properties"]["anthropogenic_emissions"]["heat"][
        "ahprof_24hr"
    ] = None


# ---------------------------------------------------------------------------
# Corpus
# ---------------------------------------------------------------------------


AGREEMENT_CASES: tuple[AgreementCase, ...] = (
    AgreementCase(
        case_id="null_lat_public_suggest",
        fault_id="null_always_read_lat",
        canonical_path="sites[0].properties.lat",
        mutate=_null_lat,
        required_routes=frozenset({"phase_a", "phase_b", "phase_c", "model_direct"}),
        expected_public_codes=frozenset({"field.missing"}),
        mode="public",
        science_fixes="suggest",
    ),
    AgreementCase(
        case_id="null_lat_dev_off",
        fault_id="null_always_read_lat",
        canonical_path="sites[0].properties.lat",
        mutate=_null_lat,
        required_routes=frozenset({"phase_a", "phase_b", "phase_c", "model_direct"}),
        expected_public_codes=frozenset({"field.missing"}),
        mode="dev",
        science_fixes="off",
    ),
    AgreementCase(
        case_id="null_net_radiation",
        fault_id="null_physics_switch",
        canonical_path="model.physics.net_radiation",
        mutate=_null_net_radiation,
        required_routes=frozenset({"phase_a", "phase_b", "phase_c", "model_direct"}),
        expected_public_codes=frozenset({"field.missing"}),
    ),
    AgreementCase(
        case_id="null_ohm_threshold",
        fault_id="null_scheme_gated_ohm",
        canonical_path="sites[0].properties.land_cover.paved.ohm_threshold_summer_winter",
        mutate=_null_ohm_threshold,
        required_routes=frozenset({"phase_b", "phase_c", "model_direct"}),
        expected_public_codes=frozenset({"field.needed_by_scheme"}),
    ),
    AgreementCase(
        case_id="nan_lat",
        fault_id="non_finite_lat",
        canonical_path="sites[0].properties.lat",
        mutate=_nan_lat,
        required_routes=frozenset({"phase_b", "phase_c", "model_direct"}),
        expected_public_codes=frozenset({"value.not_finite"}),
    ),
    AgreementCase(
        case_id="string_z",
        fault_id="mistyped_z",
        canonical_path="sites[0].properties.z",
        mutate=_string_z,
        required_routes=frozenset({"phase_b", "phase_c", "model_direct"}),
        expected_public_codes=frozenset({"value.wrong_type"}),
    ),
    AgreementCase(
        case_id="bool_paved_sfr",
        fault_id="bool_surface_fraction",
        canonical_path="sites[0].properties.land_cover.paved.sfr",
        mutate=_bool_paved_sfr,
        required_routes=frozenset({"phase_b", "phase_c", "model_direct"}),
        expected_public_codes=frozenset({"value.wrong_type"}),
    ),
    AgreementCase(
        case_id="land_cover_sum_public_suggest",
        fault_id="land_cover_sum_off",
        canonical_path="sites[0].properties.land_cover.paved.sfr",
        mutate=_land_cover_sum_error,
        required_routes=frozenset({"phase_b", "phase_c", "model_direct"}),
        expected_public_codes=frozenset({"land_cover.fraction_sum"}),
        mode="public",
        science_fixes="suggest",
    ),
    AgreementCase(
        case_id="land_cover_sum_dev_apply",
        fault_id="land_cover_sum_off",
        canonical_path="sites[0].properties.land_cover.paved.sfr",
        mutate=_land_cover_sum_error,
        required_routes=frozenset({"phase_b", "phase_c", "model_direct"}),
        expected_public_codes=frozenset({"land_cover.fraction_sum"}),
        mode="dev",
        science_fixes="apply",
    ),
    AgreementCase(
        case_id="multi_site_second_null_lat",
        fault_id="second_site_null_lat",
        canonical_path="sites[1].properties.lat",
        mutate=_multi_site_second_null_lat,
        required_routes=frozenset({"phase_a", "phase_b", "phase_c", "model_direct"}),
        expected_public_codes=frozenset({"field.missing"}),
    ),
    # --- Known cross-route disagreements tracked by the ratchet -------------
    AgreementCase(
        case_id="nlayer_above_15",
        fault_id="nlayer_gt_15",
        canonical_path="sites[0].properties.vertical_layers.nlayer",
        mutate=_nlayer_above_15,
        required_routes=frozenset({"phase_a", "phase_c", "model_direct"}),
        expected_public_codes=frozenset({"vertical_layers.too_many", "value.out_of_range"}),
    ),
    AgreementCase(
        case_id="output_freq_not_multiple",
        fault_id="output_freq_timestep_mismatch",
        canonical_path="model.control.output.freq",
        mutate=_output_freq_not_multiple,
        required_routes=frozenset({"phase_b", "phase_c", "model_direct"}),
        expected_public_codes=frozenset({"output.frequency_timestep"}),
        model_fallback_paths=(None, ""),
        fallback_message_tokens=("output frequency", "multiple of timestep"),
    ),
    AgreementCase(
        case_id="waterdist_bad_sum",
        fault_id="waterdist_sum_not_one",
        canonical_path="sites[0].properties.land_cover.paved.waterdist",
        mutate=_waterdist_bad_sum,
        required_routes=frozenset({"phase_b", "phase_c", "model_direct"}),
        expected_public_codes=frozenset({"land_cover.water_routing"}),
        model_fallback_paths=(None, ""),
        fallback_message_tokens=("water distribution sum must be 1.0", "paved"),
    ),
    AgreementCase(
        case_id="snow_nonfinite_param",
        fault_id="snow_water_holding_capacity_min_nan",
        canonical_path="sites[0].properties.snow",
        mutate=_snow_nonfinite_param,
        required_routes=frozenset({"phase_b", "phase_c", "model_direct"}),
        expected_public_codes=frozenset({"value.not_finite", "value.invalid"}),
    ),
    AgreementCase(
        case_id="hourly_profile_null",
        fault_id="ahprof_24hr_null",
        canonical_path="sites[0].properties.anthropogenic_emissions.heat.ahprof_24hr",
        mutate=_hourly_profile_null,
        required_routes=frozenset({"phase_a", "phase_b", "phase_c", "model_direct"}),
        expected_public_codes=frozenset({"field.needed_by_scheme", "profile.incomplete"}),
    ),
)


# Checked-in disagreement ledger: may only shrink as follow-ups (e.g. #2876)
# align model validators and catalogue rules onto shared codes.
KNOWN_DISAGREEMENT_REASONS: dict[DisagreementKey, str] = {
    (
        "nlayer_above_15",
        (("continue_on_error", True), ("mode", "public"), ("science_fixes", "suggest")),
        "sites[0].properties.vertical_layers.nlayer",
        "nlayer_gt_15",
        (
            ("model_direct", frozenset({"value.out_of_range"})),
            ("phase_a", frozenset({"vertical_layers.too_many"})),
            ("phase_c", frozenset({"value.out_of_range"})),
        ),
    ): "Structure pass uses vertical_layers.too_many while Pydantic le=15 uses value.out_of_range.",
    (
        "output_freq_not_multiple",
        (("continue_on_error", True), ("mode", "public"), ("science_fixes", "suggest")),
        "model.control.output.freq",
        "output_freq_timestep_mismatch",
        (
            ("model_direct", frozenset({"value.invalid"})),
            ("phase_b", frozenset({"output.frequency_timestep"})),
            ("phase_c", frozenset({"value.invalid"})),
        ),
    ): "Output model validator raises plain ValueError (value.invalid) while catalogue reports output.frequency_timestep.",
    (
        "waterdist_bad_sum",
        (("continue_on_error", True), ("mode", "public"), ("science_fixes", "suggest")),
        "sites[0].properties.land_cover.paved.waterdist",
        "waterdist_sum_not_one",
        (
            ("model_direct", frozenset({"value.invalid"})),
            ("phase_b", frozenset({"land_cover.water_routing"})),
            ("phase_c", frozenset({"value.invalid"})),
        ),
    ): "WaterDistribution model validator raises plain ValueError (value.invalid) while catalogue reports land_cover.water_routing.",
    (
        "snow_nonfinite_param",
        (("continue_on_error", True), ("mode", "public"), ("science_fixes", "suggest")),
        "sites[0].properties.snow",
        "snow_water_holding_capacity_min_nan",
        (
            ("model_direct", frozenset({"value.invalid"})),
            ("phase_b", frozenset({"value.not_finite"})),
            ("phase_c", frozenset({"value.invalid"})),
        ),
    ): "Snow model validator raises plain ValueError (value.invalid) while catalogue reports value.not_finite.",
    (
        "hourly_profile_null",
        (("continue_on_error", True), ("mode", "public"), ("science_fixes", "suggest")),
        "sites[0].properties.anthropogenic_emissions.heat.ahprof_24hr",
        "ahprof_24hr_null",
        (
            ("model_direct", frozenset({"field.needed_by_scheme"})),
            ("phase_a", frozenset({"field.needed_by_scheme"})),
            ("phase_b", frozenset({"profile.incomplete"})),
            ("phase_c", frozenset({"field.needed_by_scheme"})),
        ),
    ): "Hourly profile rule reports profile.incomplete on null while schema/Pydantic report field.needed_by_scheme.",
}

KNOWN_CROSS_ROUTE_DISAGREEMENTS: frozenset[DisagreementKey] = frozenset(
    KNOWN_DISAGREEMENT_REASONS
)
# Independent ratchet ceiling: reduce this literal as disagreements are resolved;
# never raise it without maintainer approval.
_MAX_KNOWN_DISAGREEMENTS = 5


def _route_codes_for_case(
    case: AgreementCase,
) -> tuple[dict[str, frozenset[str]], Any]:
    """Run pre-merge capture, direct model validation, and unmodified public API."""
    doc = _sample()
    case.mutate(doc)

    # 1. Pre-merge producer capture via ValidationEngine.
    captured: list[tuple[str, dict[str, Any]]] = []
    ValidationEngine().validate(
        copy.deepcopy(doc),
        mode=case.mode,
        forcing="off",
        science_fixes=case.science_fixes,
        continue_on_error=case.continue_on_error,
        _pre_merge_findings=captured,
    )

    by_route: dict[str, set[str]] = {}
    fallback_paths = set(case.model_fallback_paths)
    for route, finding in captured:
        code = finding["code"]
        assert code in PROBLEM_CODES, (case.case_id, route, finding)
        assert code != RULE_FAILED, (case.case_id, route, finding)
        if code == RULE_SKIPPED:
            continue
        f_path = finding.get("yaml_path")
        if f_path == case.canonical_path or (
            route == "phase_c"
            and finding.get("severity") == "ERROR"
            and f_path in fallback_paths
            and _matches_fallback(
                str(finding.get("message") or ""), case.fallback_message_tokens
            )
        ):
            by_route.setdefault(route, set()).add(code)

    # 2. Direct SUEWSConfig.from_dict route (check ALL findings before path filter).
    direct = _direct_model_findings(doc)
    fallback_str_paths = {p or "" for p in case.model_fallback_paths}
    for path, code, message in direct:
        assert code in PROBLEM_CODES, (case.case_id, "model_direct", path, code)
        assert code != RULE_FAILED, (case.case_id, "model_direct", path, code, message)
        if code == RULE_SKIPPED:
            continue
        if path == case.canonical_path or (
            path in fallback_str_paths
            and _matches_fallback(message, case.fallback_message_tokens)
        ):
            by_route.setdefault("model_direct", set()).add(code)

    # 3. Unmodified public API contract.
    public_report = validate_config(
        copy.deepcopy(doc),
        mode=case.mode,
        forcing="off",
        science_fixes=case.science_fixes,
        continue_on_error=case.continue_on_error,
    )
    for issue in public_report.issues:
        assert issue.code in PROBLEM_CODES, (case.case_id, issue)
        assert issue.code != RULE_FAILED, (case.case_id, issue)
        assert issue.to_finding_dict()["code"] in PROBLEM_CODES, (case.case_id, issue)

    return {k: frozenset(v) for k, v in by_route.items() if v}, public_report


@pytest.mark.medium
def test_pre_merge_cross_route_agreement_ratchet() -> None:
    """Observed cross-route disagreements must match the checked-in ratchet exactly."""
    assert set(KNOWN_DISAGREEMENT_REASONS) == KNOWN_CROSS_ROUTE_DISAGREEMENTS
    assert len(KNOWN_CROSS_ROUTE_DISAGREEMENTS) <= _MAX_KNOWN_DISAGREEMENTS

    observed_disagreements: set[DisagreementKey] = set()

    for case in AGREEMENT_CASES:
        route_codes, public_report = _route_codes_for_case(case)

        # Public contract assertions: expected verdict and blocking finding at target path.
        assert public_report.verdict == case.expected_verdict, (
            case.case_id,
            public_report.verdict,
            public_report.errors,
        )
        blocking_at_path = [
            issue
            for issue in public_report.issues
            if issue.yaml_path == case.canonical_path
            and issue.severity == "ERROR"
            and issue.code != RULE_SKIPPED
        ]
        assert blocking_at_path, (
            case.case_id,
            case.canonical_path,
            [
                (i.yaml_path, i.severity, i.code)
                for i in public_report.issues
                if i.severity == "ERROR"
            ],
        )
        observed_public_codes = {issue.code for issue in blocking_at_path}
        assert observed_public_codes == case.expected_public_codes, (
            case.case_id,
            case.expected_public_codes,
            observed_public_codes,
        )

        # Invariant (a): every required route actually reported at canonical_path.
        missing_routes = case.required_routes - set(route_codes)
        assert not missing_routes, (
            f"{case.case_id}: required routes {sorted(missing_routes)} did not report "
            f"at {case.canonical_path!r}; observed={route_codes}"
        )

        # Compare code sets across all reporting routes.
        distinct_code_sets = set(route_codes.values())
        if len(distinct_code_sets) > 1:
            settings_key = (
                ("continue_on_error", case.continue_on_error),
                ("mode", case.mode),
                ("science_fixes", case.science_fixes),
            )
            route_tuple = tuple(sorted(route_codes.items()))
            observed_disagreements.add(
                (
                    case.case_id,
                    settings_key,
                    case.canonical_path,
                    case.fault_id,
                    route_tuple,
                )
            )

    # Invariant (b): exact equality catches both regressions AND resolved items.
    unexpected = observed_disagreements - KNOWN_CROSS_ROUTE_DISAGREEMENTS
    resolved = KNOWN_CROSS_ROUTE_DISAGREEMENTS - observed_disagreements
    assert not unexpected, f"New cross-route code disagreements detected: {unexpected}"
    assert not resolved, (
        "Previously known cross-route disagreements are now resolved -- remove them "
        f"from KNOWN_DISAGREEMENT_REASONS to tighten the ratchet: {resolved}"
    )


def test_fallback_discriminator_rejects_unrelated_root_errors() -> None:
    """An unrelated or partial pathless ValueError cannot satisfy a fallback discriminator."""
    freq_tokens = ("output frequency", "multiple of timestep")
    assert not _matches_fallback("Unrelated configuration state error", freq_tokens)
    assert not _matches_fallback("Timestep must be positive", freq_tokens)
    assert _matches_fallback(
        "Output frequency (100s) must be a multiple of timestep (300s)",
        freq_tokens,
    )

    wd_tokens = ("water distribution sum must be 1.0", "paved")
    assert not _matches_fallback(
        "Disallowed water distribution field to_paved for paved",
        wd_tokens,
    )
    assert _matches_fallback(
        "KCL: Invalid surface configuration for paved: Water distribution sum must be 1.0, got 1.75",
        wd_tokens,
    )
    assert not _matches_fallback("anything", ())


def test_forcing_readiness_fixture_emits_registered_codes_without_crashes(
    tmp_path: Path,
) -> None:
    """File-backed forcing readiness failures capture ``phase_a`` and preserve public output."""
    doc = _sample()
    doc["model"]["control"]["forcing"] = {"file": "missing_forcing_file.txt"}
    cfg_path = tmp_path / "missing_forcing.yml"
    cfg_path.write_text(
        yaml.safe_dump(doc, default_flow_style=False, sort_keys=False),
        encoding="utf-8",
    )

    report = validate_config(cfg_path, forcing="on", science_fixes="off")
    assert report.verdict == "cannot_run"
    codes = {issue.code for issue in report.issues}
    assert "forcing.invalid" in codes, codes
    assert all(code in PROBLEM_CODES for code in codes), codes
    assert RULE_FAILED not in codes

    captured: list[tuple[str, dict[str, Any]]] = []
    captured_report = ValidationEngine().validate(
        cfg_path,
        forcing="on",
        science_fixes="off",
        _pre_merge_findings=captured,
    )
    assert captured_report.to_dict() == report.to_dict()
    forcing_codes = {
        finding["code"] for route, finding in captured if route == "phase_a"
    }
    assert "forcing.invalid" in forcing_codes, captured
    assert all(finding["code"] in PROBLEM_CODES for _, finding in captured)
    assert all(finding["code"] != RULE_FAILED for _, finding in captured)


def test_runtime_capture_records_restart_readiness_and_preserves_report(
    tmp_path: Path,
) -> None:
    """Runtime readiness capture records ``runtime`` route findings without altering output."""
    doc = _sample()
    missing_checkpoint = tmp_path / "missing_checkpoint.parquet"

    plain_report = validate_config(
        copy.deepcopy(doc),
        forcing="off",
        science_fixes="off",
        checkpoint=missing_checkpoint,
    )
    captured: list[tuple[str, dict[str, Any]]] = []
    captured_report = ValidationEngine().validate(
        copy.deepcopy(doc),
        forcing="off",
        science_fixes="off",
        checkpoint=missing_checkpoint,
        _pre_merge_findings=captured,
    )

    assert captured_report.to_dict() == plain_report.to_dict()
    runtime_codes = {
        finding["code"] for route, finding in captured if route == "runtime"
    }
    assert "runtime.restart_invalid" in runtime_codes, captured
    assert all(finding["code"] in PROBLEM_CODES for _, finding in captured)
    assert all(finding["code"] != RULE_FAILED for _, finding in captured)


def test_engine_contract_capture_runs_once_preserves_report_and_records_duplicates(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """Engine-contract capture runs once, preserves the report, and keeps suppressed duplicates."""
    doc = _sample()
    doc["sites"][0]["properties"]["lat"] = None
    doc["sites"][0]["properties"]["land_cover"]["paved"]["storage_drain_params"] = {}

    plain_report = validate_config(
        copy.deepcopy(doc),
        mode="public",
        forcing="off",
        science_fixes="off",
        continue_on_error=True,
    )

    real_eval = ec_mod.evaluate_engine_contract_alongside_errors
    eval_calls = 0

    def _spy_eval(*args: Any, **kwargs: Any):
        nonlocal eval_calls
        eval_calls += 1
        return real_eval(*args, **kwargs)

    monkeypatch.setattr(
        ec_mod, "evaluate_engine_contract_alongside_errors", _spy_eval
    )

    captured: list[tuple[str, dict[str, Any]]] = []
    captured_report = ValidationEngine().validate(
        copy.deepcopy(doc),
        mode="public",
        forcing="off",
        science_fixes="off",
        continue_on_error=True,
        _pre_merge_findings=captured,
    )

    assert eval_calls == 1
    assert captured_report.to_dict() == plain_report.to_dict()

    ec_captured = [
        finding for route, finding in captured if route == "engine_contract"
    ]
    assert any(
        f.get("rule_id") == "drainage_blocks_present"
        and f["code"] == "field.missing"
        for f in ec_captured
    ), ec_captured
    assert all(finding["code"] in PROBLEM_CODES for _, finding in captured)
    assert all(finding["code"] != RULE_FAILED for _, finding in captured)

    # Also verify directly that a finding suppressed by reported_keys is still
    # captured in raw_issues_out while omitted from returned issues.
    target_issue = next(
        issue
        for issue in plain_report.issues
        if issue.rule_id == "drainage_blocks_present"
    )
    suppressed_key = finding_identity_key(target_issue)
    raw_ec: list[Any] = []
    returned_issues, _ = real_eval(
        copy.deepcopy(doc),
        reported_keys={suppressed_key},
        raw_issues_out=raw_ec,
    )
    returned_no_capture, _ = real_eval(
        copy.deepcopy(doc),
        reported_keys={suppressed_key},
    )
    assert [i.to_finding_dict() for i in returned_issues] == [
        i.to_finding_dict() for i in returned_no_capture
    ]
    assert not any(i.rule_id == "drainage_blocks_present" for i in returned_issues)
    assert any(
        i.rule_id == "drainage_blocks_present" and i.code == "field.missing"
        for i in raw_ec
    )
